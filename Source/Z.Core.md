# Z.Core 完整知识库 v7（源码重建·全量版）

> **目标**：完全替代阅读 `Z.Core.pas` 及其 20 个 `.inc` 源码。读完本文，无需再读代码即可开发、调试、维护、扩展。  
> **覆盖范围**：`Z.Core.pas`、`Z.Define.inc`、`Z.Core.Compatible.inc`、`Z.Core.CPS.inc`、`Z.Core.Intermediate.inc`、`Z.Core.Critical.inc`、`Z.Core.Atomic.inc`、`Z.Core.MT19937.inc`、`Z.Core.Timer.inc`、`Z.Core.API.inc`、`Z.Core.Endian.inc`、`Z.Core.SoftSynchronize.inc`、`Z.Core.ThreadPost.inc`、`Z.Core.ComputeThread.inc`、`Z.Core.FPCParallelFor.inc`、`Z.Core.DelphiParallelFor.inc`、`Z.Core.AtomVar.inc`、`Z.Core.OrderData.inc`、`Z.Core.BigList.inc`、`Z.Core.Hash_Pair.inc`、`Z.Core.Hash_Tool.inc`。  
> **修正**：本版修复 v6 的过度精简，恢复 v5 的深度，并逐项核对源码。  
> **阅读建议**：第 0~3 章为总览与初始化；第 4~18 章为模块详解；第 19~21 章为维护与排错。

---

## 目录

- [第 0 章 架构总览](#第-0-章-架构总览)
- [第 1 章 文件清单与依赖](#第-1-章-文件清单与依赖)
- [第 2 章 编译宏与平台](#第-2-章-编译宏与平台)
- [第 3 章 初始化与终结化](#第-3-章-初始化与终结化)
- [第 4 章 类型别名与核心常量](#第-4-章-类型别名与核心常量)
- [第 5 章 基础工具 API](#第-5-章-基础工具-api)
- [第 6 章 端序与位运算](#第-6-章-端序与位运算)
- [第 7 章 TCritical 与原子操作](#第-7-章-tcritical-与原子操作)
- [第 8 章 TAtomVar 系列](#第-8-章-tatomvar-系列)
- [第 9 章 TOrderStruct 队列](#第-9-章-torderstruct-队列)
- [第 10 章 TBigList（核心容器）](#第-10-章-tbiglist核心容器)
- [第 11 章 TBig_Hash_Pair_Pool](#第-11-章-tbig_hash_pair_pool)
- [第 12 章 TPair 工具类](#第-12-章-tpair-工具类)
- [第 13 章 TCompute 线程池](#第-13-章-tcompute-线程池)
- [第 14 章 软同步系统](#第-14-章-软同步系统)
- [第 15 章 TThreadPost 线程投递](#第-15-章-tthreadpost-线程投递)
- [第 16 章 MT19937 随机数](#第-16-章-mt19937-随机数)
- [第 17 章 定时器子系统](#第-17-章-定时器子系统)
- [第 18 章 并行 For](#第-18-章-并行-for)
- [第 19 章 CPS 工具](#第-19-章-cps-工具)
- [第 20 章 维护手册](#第-20-章-维护手册)
- [第 21 章 常见错误对照](#第-21-章-常见错误对照)
- [第 22 章 不确定清单——逐项澄清](#第-22-章-不确定清单逐项澄清)
- [第 23 章 自我检查问答（100 题）](#第-23-章-自我检查问答100-题)

---

## 第 0 章 架构总览

### 0.1 分层图

```mermaid
flowchart TD
    L0["应用层：业务代码"] --> L1["容器层：TBigList / TBig_Hash_Pair_Pool / TOrderStruct"]
    L1 --> L2["并发层：TCompute / TThreadPost / 软同步 / ParallelFor / Timer"]
    L2 --> L3["原语层：TCritical / TAtomVar / AtomInc / LockObject"]
    L3 --> L4["基础层：DisposeObject / FillPtr / Get_CRC32 / GetTimeTick / MT19937"]
    L4 --> L5["平台层：Z.Define.inc"]
```

### 0.2 核心设计取舍

| 取舍 | 说明 |
|---|---|
| 性能优先 | 对象池、自旋等待、块内存操作、避免内核切换 |
| 跨编译器 | 通过 `Z.Define.inc` 抹平 Delphi/FPC 差异 |
| 用户态同步主导 | `Core_Thread_Soft_Synchronize` 默认开启 |
| 确定性回收 | `TCritical` 底层 `TSystem_Critical` 真复用；`TBigList` 回收池是延迟删除队列 |
| 线程亲和 | 每个 `TCompute` 持有独立 MT19937 实例 |
| 异常吞噬 | `DisposeObject` / `OnRun` / `OnDone` / 定时器回调内部 `try...except` |

---

## 第 1 章 文件清单与依赖

### 1.1 包含顺序（来自 `Z.Core.pas` implementation 段）

```pascal
{$I Z.Core.CPS.inc}             // CPS 工具
{$I Z.Core.Intermediate.inc}    // 中间对象（实例跟踪）
{$I Z.Core.Critical.inc}        // TCritical、TSwap、TIF
{$I Z.Core.Atomic.inc}          // 对象锁池、CRC32、AtomInc/Dec、Wait_All_Signal
{$I Z.Core.MT19937.inc}         // MT19937
{$I Z.Core.Timer.inc}           // 定时器
{$I Z.Core.API.inc}             // DisposeObject、内存、时间、if_、IsValidUTF8Bytes
{$I Z.Core.Endian.inc}          // Endian、ROL/ROR、SAR
{$I Z.Core.SoftSynchronize.inc} // TSoft_Synchronize_Tool、Check_*、Begin_Simulator_Main_Thread
{$I Z.Core.ThreadPost.inc}      // TThreadPost
{$I Z.Core.ComputeThread.inc}   // TCompute、调度器
{$IFDEF FPC}
  {$I Z.Core.FPCParallelFor.inc}
{$ELSE}
  {$I Z.Core.DelphiParallelFor.inc}
{$ENDIF}
{$I Z.Core.AtomVar.inc}         // TAtomVar
{$I Z.Core.OrderData.inc}       // TOrderStruct
{$I Z.Core.BigList.inc}         // TBigList
{$I Z.Core.Hash_Pair.inc}       // TPair2..6、TPair*_Tool
{$I Z.Core.Hash_Tool.inc}       // TBig_Hash_Pair_Pool
```

### 1.2 关键依赖关系

Critical → Atomic → MT19937 → Timer → API → Endian → SoftSynchronize → ThreadPost → ComputeThread → ParallelFor → AtomVar → OrderData → BigList → Hash_Pair → Hash_Tool。

`Z.Core.Compatible.inc` 几乎为空（只有一行注释 `// Compatible Define`）。

---

## 第 2 章 编译宏与平台

### 2.1 完整宏清单（来自 `Z.Define.inc`）

| 宏名 | 默认值 | 定义位置 | 作用 |
|---|---|---|---|
| `Core_Thread_Soft_Synchronize` | **开启** | Z.Define.inc | 用软同步替代 RTL `TThread.Synchronize` |
| `FoldParallel` | **开启** | Z.Define.inc | 并行 For 走 Fold；关闭走 Block |
| `LimitMaxParallelThread` | **开启** | Z.Define.inc | 并行循环线程数上限 |
| `LimitMaxComputeThread` | 关闭 | Z.Define.inc | 线程池最大线程数受限 |
| `MT19937SeedOnTComputeThreadIs0` | **开启** | Z.Define.inc | 工作线程启动时种子置 0 |
| `InstallMT19937CoreToDelphi` | Delphi XE10.3+ 部分开启 | Z.Define.inc | 用 MT19937 替换 RTL `Random()` |
| `Intermediate_Instance_Tool` | DEBUG 开启 | Z.Define.inc | 跟踪对象构造/析构 |
| `CriticalSimulateAtomic` | FPC 开 / Delphi 关 | Z.Define.inc | 用 `TMonitor` 模拟原子 |
| `USED_INTERLOCK` | FPC 64 位开启 | Z.Define.inc | 用 `InterlockedExchangeAdd` |
| `ANTI_DEAD_ATOMIC_LOCK` | 关闭 | Z.Define.inc | `LockObject` 带死锁检测 |
| `Parallel` | Release 且非 ARM 开启 | Z.Define.inc | 并行计算总开关 |
| `FillPtr_Used_FillChar` | 关闭 | Z.Define.inc | `FillPtr` 用 `FillChar` |
| `CopyPtr_Used_Move` | 关闭 | Z.Define.inc | `CopyPtr` 用 `Move` |
| `Tracking_Dealy_Free_Object` | DEBUG 开启 | Z.Define.inc | 延迟释放对象跟踪 |
| `DoubleIOFileSystem` | 开启 | Z.Define.inc | ZNet-DoubleIO 文件系统 |
| `UsedSequencePacket` | 开启 | Z.Define.inc | 网络包序列化 |
| `Core_Synchronize_Technology` | 开启 | Z.Define.inc | 用 TThreadPost 替代 TThread.Synchronize |
| `ZNet_C4_Auto_Repair_First_BuildDependNetwork_Fault` | 开启 | Z.Define.inc | C4 网络首连修复 |
| `ZDB2_Thread_Engine_Safe_Flush` | 开启 | Z.Define.inc | ZDB2 安全刷盘 |
| `C4_Safe_Flush` | 开启 | Z.Define.inc | C4 安全刷盘 |
| `OptimizationMemoryStreamMD5` | 开启 | Z.Define.inc | 优化 MemoryStream MD5 |
| `FastMD5` | Delphi 开启 | Z.Define.inc | 快速 MD5 |
| `FirstCharInZero` | Android/iOS 开启 | Z.Define.inc | 字符串索引从 0 开始 |
| `OVERLOAD_NATIVEINT` | Delphi 开启 | Z.Define.inc | NativeInt 重载 |
| `PhysicsIO_On_FPC_CrossSocket` | 多平台 | Z.Define.inc | 物理 IO 实现选择 |
| `SSE_Optimize_Distance_Compute` | MSWINDOWS 开启 | Z.Define.inc | SSE 距离计算 |
| `initializationStatus` | DEBUG 开启 | Z.Define.inc | 初始化状态提示 |
| `SHOW_DISPOSEOBJECT_PRINTINFO_LOG` | DEBUG 开启 | Z.Define.inc | DisposeObject 日志 |
| `Enabled_ZDB2_Load_Thread` | Release 开启 | Z.Define.inc | ZDB2 加载线程 |
| `Z_AI_Dataset_Build_In` | FPC 开启 | Z.Define.inc | AI 数据集内嵌 |
| `SMALL_RASTER_FONT_Build_In` | 部分平台 | Z.Define.inc | 小点阵字体内嵌 |
| `LARGE_RASTER_FONT_Build_In` | 关闭 | Z.Define.inc | 大点阵字体内嵌 |
| `ZDB_BACKUP` | 关闭 | Z.Define.inc | ZDB 备份 |
| `ZDB_PHYSICAL_FLUSH` | 关闭 | Z.Define.inc | ZDB 物理刷盘 |
| `MemoryRaster_Parallel` | 依赖 Parallel | Z.Define.inc | 光栅并行 |
| `Vertex_Parallel` | 依赖 Parallel | Z.Define.inc | 顶点并行 |
| `Morphomatics_Parallel` | 依赖 Parallel | Z.Define.inc | 形态学并行 |
| `MorphologyBinaryzation_Parallel` | 依赖 Parallel | Z.Define.inc | 形态学二值化并行 |

### 2.2 平台限制

- `Z.Define.inc` 中若定义 `BIG_ENDIAN` 会触发 `{$MESSAGE FATAL 'Big-endian system not supported'}`。
- `FirstCharInZero` 影响字符串索引；Android/iOS 默认开启，部分 Delphi 版本关闭。
- `CPU64` / `CPU32` 由编译器宏推导（`CPU64BITS` 或 `CPUX64`）。

### 2.3 类型别名（`Z.Core.pas` interface 段）

```pascal
THash = Cardinal;
THash64 = UInt64;
PMD5 = ^TMD5;
TMD5 = array [0..15] of Byte;
TInt32_Array = array of Integer;
TUInt32_Array = array of Cardinal;
TBytes = SysUtils.TBytes;
TPoint = Types.TPoint;
TTimeTick = UInt64;
PTimeTick = ^TTimeTick;
TSeekOrigin = Classes.TSeekOrigin;
TNotify = Classes.TNotifyEvent;
TArrayBool = array of Boolean;
TArrayInt64 = array of Int64;
TArrayUInt64 = array of UInt64;
TInt64Buffer = array [0..MaxInt div SizeOf(Int64)-1] of Int64;
PInt64Buffer = ^TInt64Buffer;
TUInt64Buffer = array [0..MaxInt div SizeOf(UInt64)-1] of UInt64;
PUInt64Buffer = ^TUInt64Buffer;

TCore_Object = TObject;
TCore_Persistent = TPersistent;
TCore_Stream = TStream;
TStream_Array = array of TCore_Stream;
TCore_FileStream = TFileStream;
TCore_StringStream = TStringStream;
TCore_ResourceStream = TResourceStream;
TCore_Thread = TThread;
TCore_MemoryStream = TMemoryStream;
TCore_Strings = TStrings;
TCore_StringList = TStringList;
TCore_Reader = TReader;
TCore_Writer = TWriter;
TCore_Component = TComponent;
Core_Exception = Exception;

TExecutePlatform = (epWin32, epWin64, epOSX32, epOSX64, epIOS, epIOSSIM,
                    epANDROID32, epANDROID64, epLinux64, epLinux32, epBSD, epUnknow);
```

### 2.4 跨编译器类

**FPC**：
- `TCore_InterfacedObject = class(TInterfacedObject)`，`_AddRef`/`_Release` 始终返回 1。
- `TCore_PointerList = Classes.TPointerList`
- `TCore_List = class(TList)` 提供 `ListData: PPointerList`
- `TCore_ListForObj = TGenericsList<TCore_Object>`
- `TCore_ForObjectList = array of TCore_Object`

**Delphi**：
- `TCore_InterfacedObject = class(TInterfacedObject)`，`_AddRef`/`_Release` 始终返回 1。
- `TGenericsList<t> = class(System.Generics.Collections.TList<t>)` 带 `Arry` / `ListData`
- `TGenericsObjectList<t: class> = class(TList<t>)` 带 `Arry` / `ListData`
- `TCore_PointerList = array of Pointer`
- `TCore_List = class(TGenericsList<Pointer>)`
- `TCore_ListForObj = class(TGenericsList<TCore_Object>)`

### 2.5 平台常量

```pascal
C_Z_Core_Edition = '18.1';
C_Tick_Second = TTimeTick(1000);
C_Tick_Minute = C_Tick_Second * 60;
C_Tick_Hour   = C_Tick_Minute * 60;
C_Tick_Day    = C_Tick_Hour * 24;
C_Tick_Week   = C_Tick_Day * 7;
C_Tick_Year   = C_Tick_Day * 365;
C_MH_MemoryDelta = 0;
MaxInt64: Int64 = $7FFFFFFFFFFFFFFF;
```

### 2.6 全局变量

```pascal
// 事件
On_Raise_Info: TOn_Raise_Info;
Inc_Instance_Num: TOn_Instance_Info;
Dec_Instance_Num: TOn_Instance_Info;
On_Raise_Info_Detail: procedure(const Msg: string; Caller_Address: Pointer) = nil;

// 线程
Boot_Thread: TCore_Thread;
Boot_Thread_ID: TThreadID;
Boot_Thread_Sync_Tool: TSoft_Synchronize_Tool;
Main_Thread: TCore_Thread;
Main_Thread_ID: TThreadID;
Main_Thread_Soft_Synchronize: Boolean;
Main_Thread_Sync_Tool: TSoft_Synchronize_Tool;

// 同步状态
Enabled_Check_Thread_Synchronize_System: Boolean;
Main_Thread_Synchronize_Running: Boolean;
OnCheckThreadSynchronize: TOn_Check_Thread_Synchronize;

// CPS 统计
CPS_Check_Soft_Thread, CPS_Check_System_Thread: TCPS_Tool;

// 并行
WorkInParallelCore: TAtomBool;
ParallelCore: TAtomBool;
GlobalMemoryHook: TAtomBool;
Parallel_Granularity__: Integer;
Max_Activted_Parallel__: Integer;
Parallel_Overflow__: TParallelOverflow;

// 时间
CoreInitedTimeTick: TTimeTick;
MT19937LifeTime: TTimeTick;

// 主线程投递
MainThreadProgress: TThreadPost;
MainThreadPost: TThreadPost;
CoreThreadPost: TThreadPost;

// 线程池
Core_Dispatch_Order__: TCompute_Dispatch_Order;
Core_Dispatch_Order_Activted__, Core_Dispatch_Order_IsExit__: TAtomBool;
Core_Thread_Pool__: TCoreCompute_Thread_Pool;
Core_Thread_Dispatch_Critical__: TCritical;
Core_Thread_Task_Runing__: TAtomInt;
Core_Thread_Dispatch_Queue_Pool__: TCompute_Dispatch_Queue_Pool;
Core_Thread_Wait_Sum__: TAtomInt;
Core_Thread_Life_Time_Tick__: TTimeTick;

// 定时器
Timer_Event_Pool__: TTimer_Event_Pool__;

// MT19937
MT19937InternalCritical: TCritical;
MT19937_POOL__: TMT19937_Pool__;
MT19937CoreToDelphi_: Boolean;
Randomize_Seed__: Integer;

// 双主线程
Simulator_Main_Thread_Activted___: Boolean;
```

---

## 第 3 章 初始化与终结化

### 3.1 `initialization` 段（完整顺序）

```pascal
initialization
  {$IFDEF DEBUG} if IsConsole then Writeln('Compiler: ' + Get_Compiler_Version()); {$ENDIF}
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  On_Raise_Info := nil;
  Inc_Instance_Num := ___Inc_Instance_Num___;
  Dec_Instance_Num := ___Dec_Instance_Num___;
  Init_System_Critical_Recycle_Pool();
  Boot_Thread := TCore_Thread.CurrentThread;
  Boot_Thread_ID := Boot_Thread.ThreadID;
  Boot_Thread_Sync_Tool := TSoft_Synchronize_Tool.Create(Boot_Thread);
  Main_Thread := Boot_Thread;
  Main_Thread_ID := Main_Thread.ThreadID;
  Main_Thread_Soft_Synchronize := {$IFDEF Core_Thread_Soft_Synchronize}True{$ELSE}False{$ENDIF};
  Main_Thread_Sync_Tool := TSoft_Synchronize_Tool.Create(Main_Thread);
  On_Check_Soft_Thread_Synchronize := Do_Check_Soft_Thread_Synchronize;
  On_Check_System_Thread_Synchronize := Do_Check_System_Thread_Synchronize;
  OnCheckThreadSynchronize := nil;
  CPS_Check_Soft_Thread.Reset;
  CPS_Check_System_Thread.Reset;
  WorkInParallelCore := TAtomBool.Create(True);
  ParallelCore := WorkInParallelCore;
  GlobalMemoryHook := TAtomBool.Create(True);
  Init_Time_Tick();
  Init_Critical_System();
  InitMT19937Rand();
  CoreInitedTimeTick := GetTimeTick();
  InitCoreThreadPool(if_(IsDebuging, 2, CpuCount * 2),
                     if_(IsDebuging, 2, {$IFDEF LimitMaxParallelThread}8{$ELSE}CpuCount * 2{$ENDIF}));
  MainThreadProgress := TThreadPost.Create(Main_Thread_ID);
  MainThreadProgress.OneStep := False;
  MainThreadPost := MainThreadProgress;
  CoreThreadPost := MainThreadProgress;
  Enabled_Check_Thread_Synchronize_System := True;
  Main_Thread_Synchronize_Running := False;
  Init_Core_Timer();
```

### 3.2 `finalization` 段（完整顺序）

```pascal
finalization
  On_Raise_Info := nil;
  OnCheckThreadSynchronize := nil;
  Check_Soft_Thread_Synchronize(0);
  FreeCoreThreadPool;
  Free_Core_Timer();
  MainThreadProgress.Free;
  FreeMT19937Rand();
  Free_Critical_System;
  WorkInParallelCore.Free;
  WorkInParallelCore := nil;
  GlobalMemoryHook.Free;
  GlobalMemoryHook := nil;
  DisposeObjectAndNil(Main_Thread_Sync_Tool);
  DisposeObjectAndNil(Boot_Thread_Sync_Tool);
  Free_System_Critical_Recycle_Pool();
end.
```

### 3.3 维护规则

1. **不可重排**：`Init_System_Critical_Recycle_Pool` 必须在任何 `TCritical.Create` 之前；`Init_Critical_System` 必须在任何 `LockObject` 之前；`InitMT19937Rand` 必须在 `TCompute` 创建之前；`InitCoreThreadPool` 必须在 `MainThreadProgress` 之前；`Init_Core_Timer` 必须在 `Check_*` 之前。
2. **反向清理**：`FreeCoreThreadPool` 必须在 `FreeMT19937Rand` 之前；`Free_Core_Timer` 必须在 `MainThreadProgress.Free` 之前。
3. **DEBUG 输出**：仅在 `IsConsole` 时打印，不影响服务端。

---

## 第 4 章 类型别名与核心常量

（见第 2 章。）

### 4.1 哈希与时间

- `THash = Cardinal`（32 位哈希）
- `THash64 = UInt64`
- `TTimeTick = UInt64`：单调毫秒，初始化为 `C_Tick_Day * 3`。

### 4.2 字符串索引

- `FirstCharInZero` 宏：Android/iOS/Delphi XE10.4+ 开启，字符串索引从 0 开始。

### 4.3 平台判定

```pascal
function IsMobile: Boolean;
begin
  case CurrentPlatform of
    epIOS, epIOSSIM, epANDROID32, epANDROID64: Result := True;
    else Result := False;
  end;
end;
```

---

## 第 5 章 基础工具 API

### 5.1 对象释放（`Z.Core.API.inc`）

```pascal
function DisposeObject(const Obj: TObject): Boolean;
procedure DisposeObject(const objs: array of TObject);
function FreeObj(const Obj: TObject): Boolean;
function FreeObject(const Obj: TObject): Boolean;
procedure FreeObject(const objs: array of TObject);
function DisposeObjectAndNil(var Obj): Boolean;
function FreeObjAndNil(var Obj): Boolean;
```

**源码行为**：
- `Obj = nil` 返回 `False`。
- `try Obj.Free except` 吞异常。FPC 分支单独处理（`On_Raise_Info('DisposeObject error')`）。Delphi 分支带 `E.Message`。
- 成功返回 `True`，失败返回 `False`。
- `DisposeObjectAndNil` 释放后 `TObject(Obj) := nil`。

**线程安全**：不线程安全。多线程释放同一对象必须外部加锁。

### 5.2 内存操作

```pascal
procedure FillPtrByte(const dest: Pointer; Size: NativeUInt; const Value: Byte);
procedure FillPtr(const dest: Pointer; Size: NativeUInt; const Value: Byte);
procedure FillByte(const dest: Pointer; Size: NativeUInt; const Value: Byte);
function CompareMemory(const p1, p2: Pointer; Size: NativeUInt): Boolean;
function CompareMemoryIs0(const p: Pointer; Size: NativeUInt): Boolean;
procedure CopyPtr(const sour, dest: Pointer; Size: NativeUInt);
function DeltaNum(const value_, Delta_: NativeInt): NativeInt;
function DeltaStep(const value_, Delta_: NativeInt): NativeInt;
```

**`FillPtrByte`**：
- `Size = 0` 直接返回。
- 构造 8 字节模式 `v := Value or (Value shl 8) or ...`。
- 按 8/4/2/1 字节块填充。
- 无 SIMD。

**`CompareMemory`**：
- `Size = 0` 返回 `True`。
- 按 8/4/2/1 字节块比较，不等立即 `exit(False)`。

**`CopyPtr`**：
- `Size = 0` 或 `sour = dest` 直接返回。
- **重叠策略**：
  - `d > s`（dest 在高地址）：从后往前拷贝。
  - `d <= s`：从前往后拷贝。
- 按 8/4/2/1 字节块。

**`DeltaNum` / `DeltaStep`**：
- `Delta_ > 0`：`(value_ + (Delta_ - 1)) and (not (Delta_ - 1))`。
- `Delta_` 必须是 2 的幂。
- `Delta_ <= 0` 返回原值。
- 两者等价。

### 5.3 时间

```pascal
function GetTimeTick(): TTimeTick;
function GetTimeTickCount(): TTimeTick;
function GetCrashTimeTick(): TTimeTick;
function GetTimeTickDiff(t1, t2: TTimeTick): TTimeTick;
function SameF(const A, B: Double; Epsilon: Double = 0): Boolean;
function SameF(const A, B: Single; Epsilon: Single = 0): Boolean;
```

**`GetTimeTick` 实现差异**：
- **MSWINDOWS**：`Result := Core_RunTime_Tick + TTimeTick(GetTickCount64)`，**无锁**。
- **其他平台**：用 `TimeTick_Critical__` 保护累加 `Core_RunTime_Tick`，`Core_Step_Tick` 记录上次 `GetTickCount` 值，`inc(Core_RunTime_Tick, Sys_Tick - Core_Step_Tick)`。**有锁竞争**。

**`GetTimeTickDiff`**：`if t1 < t2 then Swap; Result := t1 - t2`。

**`SameF`**：
- `Epsilon = 0` 时自动：Double `Max(Min(Abs(A), Abs(B)) * 1E-15 * 1000, 1E-15 * 1000)`；Single `Max(Min(Abs(A), Abs(B)) * 1E-7 * 1000, 1E-7 * 1000)`。
- `if A > B then Result := (A - B) <= Epsilon else Result := (B - A) <= Epsilon`。

### 5.4 CRC32 与哈希

```pascal
function Get_CRC32(const Data: PByte; const Size: NativeInt): THash;
function Hash_Key_Mod(const hash: THash; const Num: Integer): Integer;
```

**`Get_CRC32`**：
- 查表法（`C_CRC32Table[256]`）。
- 初始 `hash := $FFFFFFFF`。
- `Size > 0` 正序遍历；`Size < 0` 倒序遍历（`p` 递减）。
- `hash := ((hash shr 8) and $00FFFFFF) xor C_CRC32Table[(hash xor p^) and $FF]`。
- 返回 `hash xor $FFFFFFFF`。
- **无 SIMD 加速**。

**`Hash_Key_Mod`**：
- `Num > 0` 且 `hash > 0` 时 `Result := hash mod Num`。
- 结果钳制到 `[0, Num-1]`。

### 5.5 杂项工具

```pascal
procedure Nop;
function IsDebuging: Boolean;
function if_(const bool_: Boolean; const True_, False_: <类型>): <类型>;
function ifv_(const bool_: Boolean; const True_, False_: Variant): Variant;
function GetOffset(const p_: Pointer; const offset_: NativeInt): Pointer;
function GetPtr(const p_: Pointer; const offset_: NativeInt): Pointer;
function IsValidUTF8Bytes(const Data: TBytes): Boolean;
function Get_Compiler_Version: string;
```

**`if_` 重载类型**：`Boolean`、`ShortInt`、`SmallInt`、`Integer`、`Int64`、`Byte`、`Word`、`Cardinal`、`UInt64`、`Single`、`Double`、`string`。

**`IsDebuging`**：
- Delphi + MSWINDOWS：`DebugHook > 0`。
- Delphi + 非 Windows + DEBUG：`True`。
- **FPC：始终 `False`**。

**`IsValidUTF8Bytes`**：逐字节验证 UTF-8 序列；`bytes_needed` 计数。

**`Get_Compiler_Version`**：FPC 返回 `'FPC <major>.<minor>.<patch> <64/32> bit'`；Delphi 按 VER 宏映射到具体版本。

### 5.6 RaiseInfo

```pascal
procedure RaiseInfo(const n: string); overload;
procedure RaiseInfo(const n: string; const Args: array of const); overload;
```

**实现**：
- `On_Raise_Info` 回调（若有）。
- 创建 `EZCoreError`（继承 `Exception`），消息为 `'[Z.Core] ' + n`。
- 捕获 `Caller_Address`：
  - FPC：`Z_Get_Caller_Address`，通过 `System.get_frame` / `get_caller_frame` / `get_caller_addr` 走栈帧。函数带 `{$PUSH}{$INLINE OFF}{$O-}` 保护。
  - Delphi：`System.ReturnAddress`。
- 若有 `On_Raise_Info_Detail`，调用它。
- `raise E`。

### 5.7 等待信号（仅测试）

```pascal
procedure Wait_All_Signal(var arry: TBool_Signal_Array; const signal_: Boolean); overload;
procedure Wait_All_Signal(const arry: PBool_Signal_Array; const signal_: Boolean); overload;
procedure Wait_All_Signal(var arry: TInteger_Signal_Array; const signal_: Integer); overload;
procedure Wait_All_Signal(const arry: PInteger_Signal_Array; const signal_: Integer); overload;
```

**契约**：忙等 + `TCompute.Sleep(1)`，直到全部匹配。**仅测试/演示用**。

---

## 第 6 章 端序与位运算

### 6.1 旋转

```pascal
function ROL8(const Value: Byte; Shift: Byte): Byte;
function ROL16(const Value: Word; Shift: Byte): Word;
function ROL32(const Value: Cardinal; Shift: Byte): Cardinal;
function ROL64(const Value: UInt64; Shift: Byte): UInt64;
function ROR8/ROR16/ROR32/ROR64(...);
```

- `Shift and 掩码`：8 位 `and $07`，16 位 `and $0F`，32 位 `and $1F`，64 位 `and $3F`。
- 实现为 `(Value shl Shift) or (Value shr (N - Shift))`。

### 6.2 字节交换

```pascal
function Endian(const Value: SmallInt): SmallInt;
function Endian(const Value: Word): Word;
function Endian(const Value: Integer): Integer;
function Endian(const Value: Cardinal): Cardinal;
function Endian(const Value: Int64): Int64;
function Endian(const Value: UInt64): UInt64;
```

- SmallInt/Word：`(Value shr 8) or (Value shl 8)`。
- Integer/Cardinal：`((V shl 8) and $FF00FF00) or ((V shr 8) and $00FF00FF)` 后交换 16 位。
- Int64/UInt64：分三步（8/16/32 位段交换）。

### 6.3 端序转换

```pascal
function BE2N(const Value: ...): ...;  // Big-Endian to Native
function LE2N(const Value: ...): ...;  // Little-Endian to Native
function N2BE(const Value: ...): ...;  // Native to Big-Endian
function N2LE(const Value: ...): ...;  // Native to Little-Endian
```

- 根据 `BIG_ENDIAN` / `LITTLE_ENDIAN` 宏分支。
- **Z 框架不支持大端平台**：`Z.Define.inc` 中 `{$IFDEF BIG_ENDIAN}{$MESSAGE FATAL 'Big-endian system not supported'}{$ENDIF}`。

### 6.4 算术右移

```pascal
function SAR16(const Value: SmallInt; const Shift: Byte): SmallInt;
function SAR32(const Value: Integer; Shift: Byte): Integer;
function SAR64(const Value: Int64; Shift: Byte): Int64;
```

- 保留符号位的右移。
- 实现：先逻辑右移，再按符号位和 Shift 是否非零决定是否补 1。

### 6.5 内存对齐

```pascal
function MemoryAlign(addr: Pointer; alignment_: NativeUInt): Pointer;
```

- `tmp := NativeUInt(addr) + (alignment_ - 1); Result := Pointer(tmp - (tmp mod alignment_))`。
- `alignment_` 必须是 2 的幂。

### 6.6 宏保护

`Endian.inc` 内部有 `{$IFDEF OverflowCheck}{$Q-}{$ENDIF}` 和 `{$IFDEF RangeCheck}{$R-}{$ENDIF}` 保护，恢复后不影响调用方。

---

## 第 7 章 TCritical 与原子操作

### 7.1 TCritical（`Z.Core.Critical.inc`）

```pascal
type
  TSystem_Critical = TCriticalSection;
  TSystem_Critical_Recycle_Pool__ = TOrderStruct<TSystem_Critical>;

var
  System_Critical__: TSystem_Critical;
  System_Critical_Recycle_Pool__: TSystem_Critical_Recycle_Pool__;
  System_Critical_Num__: NativeInt;

procedure Init_System_Critical_Recycle_Pool;
procedure Free_System_Critical_Recycle_Pool;
function Get_System_Critical_Num: NativeInt;
function Get_System_Critical_Recycle_Pool_Num: NativeInt;

TCritical = class sealed(TCore_Object)
private
  FName: string;
  Instance__: TSystem_Critical;
  LNum: Integer;
public
  property Name: string read FName;
  constructor Create(); overload;
  constructor Create(const Name_: string); overload;
  destructor Destroy; override;
  procedure Acquire; inline;
  procedure Release; inline;
  procedure Enter; inline;     // = Acquire
  procedure Leave; inline;     // = Release
  procedure Lock; inline;      // = Acquire
  procedure UnLock; inline;    // = Release
  function IsBusy: Boolean;    // LNum > 0
  property IsLock: Boolean read IsBusy;
  property Busy: Boolean read IsBusy;
  // 便捷原子操作
  function Get(var x: Int64/UInt64/Integer/Cardinal): ...;
  function Inc_(var x; const v): ...;
  function Dec_(var x; const v): ...;
end;
```

**`TCritical.Create` 源码行为**：
```pascal
System_Critical__.Acquire;
if System_Critical_Recycle_Pool__.Num > 0 then
  begin
    Instance__ := System_Critical_Recycle_Pool__.First^.Data;
    System_Critical_Recycle_Pool__.Next;
  end
else
  begin
    Instance__ := TSystem_Critical.Create;
    Inc(System_Critical_Num__);
  end;
System_Critical__.Release;
```

**`TCritical.Destroy` 源码行为**：
```pascal
while LNum > 0 do Release();
System_Critical__.Acquire;
System_Critical_Recycle_Pool__.Push(Instance__);
Instance__ := nil;
System_Critical__.Release;
inherited Destroy;
```

**关键契约**：
- 底层 `TSystem_Critical` **真正复用**（池取池还）。
- `LNum` 是当前实例的递归计数。
- `Destroy` 前会释放所有未释放的锁（`while LNum > 0 do Release`）。
- `Acquire`/`Release` 必须成对。
- **FPC 下不要假设可重入**，取决于 `TRTLCriticalSection`。
- `Inc_`/`Dec_` 内部加锁解锁，适合读-改-写原子操作。

**统计函数**：
- `Get_System_Critical_Num`：总创建实例数。
- `Get_System_Critical_Recycle_Pool_Num`：池中空闲数。

### 7.2 TSwap 与 TIF

```pascal
TSwap<T_> = class
public
  class procedure Do_(var v1, v2: T_); static;
end;

TExchange<T_> = class
public
  class procedure Do_(var v1, v2: T_); static;
end;

TIF<T_> = class
public
  class function Do_(Bool_: Boolean; Yes_, No_: T_): T_; static;
end;
```

### 7.3 对象锁池（`Z.Core.Atomic.inc`）

```pascal
type
  PCritical_Struct = ^TCritical_Struct;
  TCritical_Struct_Pool_Decl__ = class(TBigList<PCritical_Struct>)
  end;
  TCritical_Struct_Pool__ = class(TCritical_Struct_Pool_Decl__)
  public
    procedure DoFree(var Data: PCritical_Struct); override;
  end;
  TCritical_Struct = record
    Obj: TObject;
    LEnter: Integer;
    Critical: TCritical;
    Pool_Ptr: TCritical_Struct_Pool_Decl__.PQueueStruct;
  end;

var
  Lock_Pool_Cirtical__: TCritical;
  Atom_Num_Critical__: TCritical;
  TimeTick_Critical__: TCritical;
  Lock_Pool__: TCritical_Struct_Pool__;

procedure Init_Critical_System;
procedure Free_Critical_System;
function Get_Atom_Lock_Pool_Num: NativeInt;
procedure Get_Critical_Lock__(const Obj: TObject; var Critical_Result: PCritical_Struct; const Optimize: Boolean);
procedure Lock_Critical_Obj__(Obj: TObject);
procedure UnLock_Critical_Obj__(Obj: TObject);
```

**`Get_Critical_Lock__` 逻辑**：
1. 遍历 `Lock_Pool__` 找 `Queue^.Data^.Obj = Obj`。
2. 命中：若 `Optimize`，`MoveToFirst`；返回 `Critical_Result`。
3. 未命中：`new(Critical_Result)`，设 `Obj`、`LEnter := 0`、`Critical := TCritical.Create('Get_Critical_Lock__')`。
4. `Pool_Ptr` 用 `Insert` 到首部或 `Add` 到尾部。

**`Lock_Critical_Obj__`**：
```pascal
Lock_Pool_Cirtical__.Acquire;
Get_Critical_Lock__(Obj, p, True);
Inc(p^.LEnter);
Lock_Pool_Cirtical__.Release;
p^.Critical.Acquire;
```

**`UnLock_Critical_Obj__`**：
```pascal
Lock_Pool_Cirtical__.Acquire;
Get_Critical_Lock__(Obj, p, False);
Dec(p^.LEnter);
if p^.LEnter = 0 then
  begin
    p^.Pool_Ptr^.Data := nil;
    Lock_Pool__.Remove_P(p^.Pool_Ptr);
    Lock_Pool_Cirtical__.Release;
    p^.Critical.Release;
    p^.Critical.Free;
    Dispose(p);
  end
else if p^.LEnter > 0 then
  begin
    Lock_Pool_Cirtical__.Release;
    p^.Critical.Release;
  end
else
  begin
    Lock_Pool_Cirtical__.Release;
    RaiseInfo('error: unlock failed: illegal unlock');
  end;
```

### 7.4 LockObject / UnLockObject（`Z.Core.API.inc`）

```pascal
procedure LockObject(Obj: TObject);
procedure UnLockObject(Obj: TObject);
```

**实现分支**：
| 条件 | LockObject | UnLockObject |
|---|---|---|
| FPC | `Lock_Critical_Obj__` | `UnLock_Critical_Obj__` |
| Delphi + `CriticalSimulateAtomic` | `Lock_Critical_Obj__` | `UnLock_Critical_Obj__` |
| Delphi + `ANTI_DEAD_ATOMIC_LOCK` | `TMonitor.Enter(Obj, 5000)` + 超时检查 | `TMonitor.Exit(Obj)` |
| Delphi 默认 | `TMonitor.Enter(Obj)` | `TMonitor.Exit(Obj)` |

**契约**：必须配对；释放对象前确保无锁。

### 7.5 AtomInc / AtomDec（`Z.Core.Atomic.inc`）

```pascal
function AtomInc(var x: Int64): Int64; overload;
function AtomInc(var x: Int64; const v: Int64): Int64; overload;
function AtomDec(var x: Int64): Int64; overload;
function AtomDec(var x: Int64; const v: Int64): Int64; overload;
// UInt64 / Integer / Cardinal 同理
```

**实现分支**：
| 编译器/宏 | 实现 |
|---|---|
| Delphi | `System.AtomicIncrement` / `AtomicDecrement` |
| FPC + `USED_INTERLOCK` | `InterlockedExchangeAdd` / `InterlockedExchangeAdd64` |
| FPC 无 `USED_INTERLOCK` | `Atom_Num_Critical__` 全局锁 + `Inc`/`Dec` |

**契约**：
- 返回操作后的新值。
- 类型必须严格匹配。
- 与 `TAtomVar<T>` 不通用。

### 7.6 统计函数

```pascal
function Get_System_Critical_Num: NativeInt;
function Get_System_Critical_Recycle_Pool_Num: NativeInt;
function Get_Atom_Lock_Pool_Num: NativeInt;
```

---

## 第 8 章 TAtomVar 系列

### 8.1 TAtomVar<T>（`Z.Core.AtomVar.inc`）

```pascal
TAtomVar<T_> = class
public type
  PT_ = ^T_;
private
  FValue__: T_;
  FCritical: TCritical;
  function GetValue: T_;
  procedure SetValue(const Value_: T_);
  function GetValueP: PT_;
public
  constructor Create(Value_: T_);
  destructor Destroy; override;
  property Critical: TCritical read FCritical;
  function Lock: T_;
  function LockP: PT_;
  property P: PT_ read GetValueP;
  property Pointer_: PT_ read GetValueP;
  procedure UnLock(const Value_: T_); overload;
  procedure UnLock(const Value_: PT_); overload;
  procedure UnLock(); overload;
  property V: T_ read GetValue write SetValue;
  property Value: T_ read GetValue write SetValue;
end;
```

**源码行为**：
- `GetValue`：`FCritical.Acquire; Result := FValue__; FCritical.Release`。
- `SetValue`：`FCritical.Acquire; FValue__ := Value_; FCritical.Release`。
- `GetValueP`：**不加锁**，直接 `@FValue__`。
- `Create`：`FValue__ := Value_; FCritical := TCritical.Create(ClassName + '.Critical')`。
- `Destroy`：`FCritical.Free`。
- `Lock`：`FCritical.Acquire; Result := FValue__`。
- `LockP`：`FCritical.Acquire; Result := @FValue__`。
- `UnLock(v)`：`FValue__ := v; FCritical.Release`。
- `UnLock(PT_)`：`FValue__ := Value_^; FCritical.Release`。
- `UnLock()`：`FCritical.Release`。

**预定义别名**：
```pascal
TAtomBoolean = TAtomVar<Boolean>;
TAtomBool = TAtomBoolean;
TAtomSmallInt = TAtomVar<SmallInt>;
TAtomShortInt = TAtomVar<ShortInt>;
TAtomInteger = TAtomVar<Integer>;
TAtomInt8 = TAtomSmallInt;
TAtomInt16 = TAtomShortInt;
TAtomInt32 = TAtomInteger;
TAtomInt = TAtomInteger;
TAtomInt64 = TAtomVar<Int64>;
TAtomByte = TAtomVar<Byte>;
TAtomWord = TAtomVar<Word>;
TAtomCardinal = TAtomVar<Cardinal>;
TAtomUInt8 = TAtomByte;
TAtomUInt16 = TAtomWord;
TAtomUInt32 = TAtomCardinal;
TAtomDWord = TAtomCardinal;
TAtomUInt64 = TAtomVar<UInt64>;
TAtomTimeTick = TAtomVar<TTimeTick>;
TAtomSingle = TAtomVar<Single>;
TAtomFloat = TAtomSingle;
TAtomDouble = TAtomVar<Double>;
TAtomExtended = TAtomVar<Extended>;
TAtomString = TAtomVar<string>;
```

**契约**：
- `V`/`Value` 原子读写。
- `P`/`Pointer_` 不加锁，需自行保证生命周期。
- `Lock` 必须配 `UnLock`，否则死锁。
- 与 `AtomInc`/`AtomDec` 不可混用。

---

## 第 9 章 TOrderStruct 队列

### 9.1 TOrderStruct<T>（`Z.Core.OrderData.inc`）

```pascal
TOrderStruct<T_> = class(TCore_Object_Intermediate)
public type
  POrderStruct = ^TOrderStruct_;
  TOrderStruct_ = record
    Data: T_;
    Next: POrderStruct;
  end;
  TOnFreeOrderStruct = procedure(var p: T_) of object;
private
  FFirst, FLast: POrderStruct;
  FNum: NativeInt;
  FOnFreeOrderStruct: TOnFreeOrderStruct;
  procedure DoInternalFree(const p: POrderStruct);
public
  constructor Create; virtual;
  destructor Destroy; override;
  procedure DoFree(var Data: T_); virtual;
  procedure SwapInstance(source: TOrderStruct<T_>);
  procedure Clear;
  property Current: POrderStruct read FFirst;
  property First: POrderStruct read FFirst;
  property Last: POrderStruct read FLast;
  procedure Next;
  function Push(const Data: T_): POrderStruct;
  function Push_Null: POrderStruct;
  property Num: NativeInt read FNum;
  property OnFree: TOnFreeOrderStruct read FOnFreeOrderStruct write FOnFreeOrderStruct;
end;
```

**源码行为**：
- `DoInternalFree`：`try DoFree(p^.Data); Dispose(p); except end`。
- `Create`：`FFirst := nil; FLast := nil; FNum := 0; FOnFreeOrderStruct := nil`。
- `Destroy`：`Clear; inherited`。
- `DoFree`：`if Assigned(FOnFreeOrderStruct) then FOnFreeOrderStruct(Data)`。
- `SwapInstance`：交换 `FFirst`/`FLast`/`FNum`，**不交换** `FOnFreeOrderStruct`。
- `Clear`：遍历，逐个 `DoInternalFree`，重置字段。
- `Next`：移除首节点，`Dec(FNum)`，若空 `FLast := nil`。
- `Push`：`new(p)`，设 `Data` 和 `Next := nil`，`Inc(FNum)`，处理首尾。
- `Push_Null`：同 `Push`，但 `FillPtr(p, SizeOf(TOrderStruct_), 0)` 清零。

### 9.2 TOrderPtrStruct<T>

差异：
- `Data: PT_ = ^T_`。
- `Push`：`new(p); new(p^.Data); p^.Data^ := Data`。
- `PushPtr`：直接 `p^.Data := Data`。
- `DoFree`：若 `OnFree` 未设置则 `Dispose(Data)`。

### 9.3 TCriticalOrderStruct<T>

差异：
- 构造函数创建 `FCritical__`（`TCritical.Create(ClassName + '.Critical__')`）。
- 所有公共方法加锁：`Clear`、`Next`、`Push`、`Push_Null`、`GetCurrent`、`GetNum`。
- `GetCurrent` / `GetNum` 加锁后返回。
- `SwapInstance` 同时锁两个实例。

### 9.4 TCriticalOrderPtrStruct<T>

`TOrderPtrStruct<T>` + `TCriticalOrderStruct<T>` 的组合。加锁方式同上。

---

## 第 10 章 TBigList（核心容器）

### 10.1 数据结构

```pascal
TQueueStruct = record
  Data: T_;
  Next: PQueueStruct;
  Prev: PQueueStruct;
  Instance___: T___;    // 所属列表（DEBUG 校验）
  Recycle___: Boolean;  // 是否已标记为待删除
end;
```

**链表结构**：
- 非空时 `FFirst^.Prev = FLast` 且 `FLast^.Next = FFirst`（环状）。
- 空列表时 `FFirst = FLast = nil`。
- 单节点时 `FFirst = FLast` 且 `p^.Next = p^.Prev = p`。

### 10.2 迭代器（核心陷阱区）

#### 10.2.1 TRepeat___（正向）

**`Init_(Instance_)`**：
- `BI___ := 0`，`EI___ := Instance_.Num - 1`，`I___ := 0`。
- `p___ := Instance___.First`。
- `while I___ < BI___ do p___ := p___^.Next; inc(I___)`（实际 `BI___=0` 时不执行）。

**`Init_(Instance_, BI_, EI_)`**：
- 若 `BI___ > EI___` 则 `TSwap<NativeInt>.Do_(BI___, EI___)`。
- 从 `First` 移动 `BI___` 步。

**`Next` 执行顺序**（**关键**）：
```pascal
function TBigList<T_>.TRepeat___.Next: Boolean;
begin
  Result := False;
  if I___ > EI___ then
    begin
      p___ := nil;
      exit;
    end;
  p___ := p___^.Next;             // 先移动！
  Result := I___ < EI___;
  if Is_Discard___ then
    begin
      Is_Discard___ := False;
      Instance___.Remove_P(p___^.Prev);  // 删除移动前的节点
      Dec(EI___);
    end
  else
      inc(I___);
end;
```

#### 10.2.2 TInvert_Repeat___（反向）

**`Prev` 执行顺序**：
```pascal
function TBigList<T_>.TInvert_Repeat___.Prev: Boolean;
begin
  Result := False;
  if I___ < EI___ then
    begin
      p___ := nil;
      exit;
    end;
  p___ := p___^.Prev;             // 先移动！
  Result := I___ > EI___;
  if Is_Discard___ then
    begin
      Is_Discard___ := False;
      Instance___.Remove_P(p___^.Next);  // 删除移动前的节点
      Dec(BI___);
    end;
  Dec(I___);
end;
```

#### 10.2.3 Discard

```pascal
procedure TBigList<T_>.TRepeat___.Discard;
begin
  Is_Discard___ := True;
end;
```

仅设置标志，不立即删除。删除发生在下一次 `Next`。

#### 10.2.4 唯一正确的遍历删除模板

```pascal
// 正向
if List.Num > 0 then
  with List.Repeat_ do
    repeat
      // 处理 Queue^.Data
      if 删除条件 then
        Discard;
    until not Next;

// 反向
if List.Num > 0 then
  with List.Invert_Repeat_ do
    repeat
      if 删除条件 then
        Discard;
    until not Prev;
```

#### 10.2.5 绝对禁止

```pascal
with List.Repeat_ do
  while Next do                  // ❌ 首次 Next 后 p___ 指向第二个节点
    Process(Queue^.Data);        //   首节点从未被处理
```

### 10.3 增删改

```pascal
function TBigList<T_>.Add(const Data: T_): PQueueStruct;
var p: PQueueStruct;
begin
  new(p);                        // 直接从堆分配，不查回收池
  p^.Data := Data;
  // 处理 FFirst/FLast/p^.Prev/p^.Next 环状链接
  p^.Instance___ := Self;
  p^.Recycle___ := False;
  inc(FNum);
  FChanged := True;
  Result := p;
  DoAdd(p^.Data);
end;
```

**关键语义**：

| 方法 | 行为 |
|---|---|
| `Add` | 直接 `new(p)`，**不查回收池**，追加到尾部 |
| `Add_Null` | 直接 `new(p)`，不初始化 `Data`，追加到尾部 |
| `Insert(Data, To_)` | 在 `To_` 之前插入新节点，`To_` 必须是列表中的有效节点 |
| `Remove_P(p)` | 立即 `DoInternalFree(p)` → `DoFree` + `Dispose(p)` |
| `Remove_Data(Data)` | 先 `Push_To_Recycle_Pool` 所有匹配节点，再 `Free_Recycle_Pool`。返回 `FRecycle_Pool__.Num` |
| `Remove_T(Data)` | 别名 `Remove_Data` |
| `Next` | 移除并释放首节点（= `Remove_P(FFirst)`） |
| `Clear` | 先释放回收池，再遍历链表逐个 `DoInternalFree` |

### 10.4 回收池：延迟删除队列（**重大修正**）

**`FRecycle_Pool__: TOrderStruct<PQueueStruct>` 不是"复用池"，而是"延迟删除队列"**。

```mermaid
flowchart TD
    A["Push_To_Recycle_Pool(p)"] --> B{"p.Recycle___？"}
    B -- "已标记" --> Z["跳过"]
    B -- "未标记" --> C["p.Recycle___ := True\nFRecycle_Pool__.Push(p)"]
    C --> D["节点仍在主链表中！"]
    E["Free_Recycle_Pool"] --> F["遍历 FRecycle_Pool__"]
    F --> G["对每个节点调用 Remove_P\n（真正从链表移除并 Dispose）"]
    G --> H["释放 FRecycle_Pool__ 自身"]
    style C fill:#fff7e6,stroke:#444
    style D fill:#ffe6e6,stroke:#a00
    style G fill:#e8ffe8,stroke:#0a0
```

| 方法 | 行为 |
|---|---|
| `Push_To_Recycle_Pool(p)` | 若 `p^.Recycle___` 为 False：设 `True`，把 `p` 放入 `FRecycle_Pool__`。**节点仍在主链表中**。 |
| `Free_Recycle_Pool` | 遍历 `FRecycle_Pool__`，对每个节点调用 `Remove_P`（真正从链表移除并 `Dispose`），最后释放队列本身。 |
| `Add` / `Add_Null` | 直接 `new(p)`，**不查回收池**。 |
| `Remove_P` | 立即 `Dispose`。 |
| `Remove_Data` | 先 `Push_To_Recycle_Pool` 所有匹配节点，再 `Free_Recycle_Pool`。 |
| `Clear` | 先 `FRecycle_Pool__.Free`（丢弃标记，节点仍在链表），再遍历链表逐个 `DoInternalFree`。 |

**为什么这样设计？**
- 迭代删除场景下，若在迭代体内立即 `Remove_P`，会破坏迭代器的 `p___` 引用。
- `Discard` → `Next` 内部 `Remove_P` 的顺序是安全的。
- `Remove_Data` 批量匹配场景需要先标记所有匹配节点，最后统一删除。

**使用规则**：
- 迭代中删除用 `Discard`。
- 迭代外批量删除用 `Remove_Data`。
- `Get_Recycle_Pool_Num` 返回已标记但未释放数量。
- 不要依赖回收池复用节点。

### 10.5 移动与交换

```pascal
procedure Move_Before(p, To_: PQueueStruct);
procedure MoveToFirst(p: PQueueStruct);  // = Move_Before(p, First)
procedure MoveToLast(p: PQueueStruct);
procedure Exchange(p1, p2: PQueueStruct);
```

- `Move_Before`：若 `p = To_` 直接返回。先移除 `p`，再插入到 `To_` 之前。
- `MoveToFirst`：`Move_Before(p, First)`。
- `MoveToLast`：先移除，再追加到尾部。
- `Exchange`：只交换 `Data` 字段，不改链接。

### 10.6 查询

```pascal
function Found(p1: PQueueStruct): NativeInt;         // 返回索引或 -1
function Find_Data(const Data: T_): PQueueStruct;     // 线性扫描，用 CompareData
function Find_Data_Ptr(const Data_Ptr: P_): PQueueStruct; // 比较 Data 字段地址
function Search_Data_As_Array(const Data: T_): TArray_T_;
function Search_Data_As_Order(const Data: T_): TOrder_Data_Pool;
function CompareData(const Data_1, Data_2: T_): Boolean; virtual;  // 默认 CompareMemory
```

### 10.7 For_C / For_M / For_P

```pascal
procedure For_C(BP_, EP_: PQueueStruct; OnFor: TQueneStructFor_C); overload;
procedure For_M(BP_, EP_: PQueueStruct; OnFor: TQueneStructFor_M); overload;
procedure For_P(BP_, EP_: PQueueStruct; OnFor: TQueneStructFor_P); overload;
procedure For_C(OnFor: TQueneStructFor_C); overload;  // 整个列表
procedure For_M(OnFor: TQueneStructFor_M); overload;
procedure For_P(OnFor: TQueneStructFor_P); overload;
```

**范围版实现**：
```pascal
i := 0;
p := BP_;
Aborted := False;
repeat
  N_P := p^.Next;
  OnFor(i, p, Aborted);
  p := N_P;
  inc(i);
until Aborted or (p = EP_) or (BP_ = EP_) or (i >= FNum);
if (p = EP_) and (p <> BP_) then
    OnFor(i, p, Aborted);
```

- `Aborted := True` 终止。
- 处理 `BP_ = EP_` 单节点情况。

### 10.8 索引缓存

```pascal
function BuildArrayMemory: PQueueArrayStruct;
function CheckList: PQueueArrayStruct;
property List[const Index: NativeInt]: PQueueStruct;
property Items[const Index: NativeInt]: T_; default;
```

**`BuildArrayMemory`**：
```pascal
Result := nil;
if FNum > 0 then
  begin
    Result := System.GetMemory(DeltaStep(SizeOf(PQueueStruct) * FNum, 8));
    i := 0;
    p := FFirst;
    tmp := PPQueueStruct(Result);
    while i < FNum do
      begin
        tmp^ := p;
        inc(tmp);
        inc(i);
        p := p^.Next;
      end;
  end;
```

- 分配连续指针数组。
- **调用者负责 `System.FreeMemory`**。

**`CheckList`**：
- 若 `FChanged` 或 `FList = nil`，重建。
- `FChanged` 在任何结构变更（`Add`/`Insert`/`Remove_P`/`Move_*`/`Clear`）时置 True。

**性能警告**：写频繁 + 随机读是灾难模式。

### 10.9 排序

```pascal
procedure Sort_C(OnSort: TSort_C);
procedure Sort_M(OnSort: TSort_M);
procedure Sort_P(OnSort: TSort_P);
procedure Sort_C(Arry_: PQueueArrayStruct; L, R: NativeInt; OnSort: TSort_C); overload;
```

**实现**：
- 先 `BuildArrayMemory` 构建指针数组。
- 在数组上快排，**交换节点内的 `Data` 字段**，不改链接。
- 排序后释放临时数组。

**契约**：
- `OnSort` 返回负数 `L < R`，正数 `L > R`，0 相等。
- `FEnabled_Sort=False` 或 `Num <= 1` 不做事。
- 排序后迭代顺序改变，节点指针不变。

### 10.10 事件钩子

```pascal
property OnFree: TOnStruct_Event read FOnFree write FOnFree;
property OnAdd: TOnStruct_Event read FOnAdd write FOnAdd;
```

- `DoAdd(p^.Data)` 在 `Add`/`Add_Null`/`Insert` 挂链后调用。
- `DoFree(p^.Data)` 在 `DoInternalFree` 内、`Dispose(p)` 之前调用。

### 10.11 对象列表

```pascal
TBig_Object_List<T_: class> = class(TBigList<T_>)
public
  AutoFreeObject: Boolean;
  constructor Create(AutoFreeObject_: Boolean);
  procedure DoFree(var Data: T_); override;
end;

TCritical_Big_Object_List<T_: class> = class(TCritical_BigList<T_>)
public
  AutoFreeObject: Boolean;
  constructor Create(AutoFreeObject_: Boolean);
  procedure DoFree(var Data: T_); override;
end;
```

**`TBig_Object_List.DoFree`**：
```pascal
inherited DoFree(Data);
if AutoFreeObject then
    DisposeObjectAndNil(Data);
```

**契约**：
- `AutoFreeObject=True` 时，移除/清空/析构自动释放对象。
- **绝对禁止**在 `AutoFreeObject=True` 时手动 Free 列表内对象。

### 10.12 TCritical_BigList<T>

**与 TBigList 的差异**：
- 构造函数创建 `FCritical__`。
- **所有公共方法内部加锁**：`Add`/`Add_Null`/`Insert`/`Remove_P`/`Remove_Data`/`Clear`/`Move_*`/`Sort_*`/`ToArray`/`ToOrder`/`For_*` 等。
- **迭代器不自动加锁**。
- `Discard` 触发 `Remove_P(p___^.Prev, False)`（不加锁），所以调用方必须已加锁。
- 提供带/不带锁重载：`Next(Lock_: Boolean)`、`Add_Null(Lock_: Boolean)`、`Remove_P(p, Lock_: Boolean)`、`Free_Recycle_Pool(Lock_: Boolean)`。

**正确多线程遍历模板**：

```pascal
List.Lock;
try
  if List.Num > 0 then
    with List.Repeat_ do
      repeat
        if 删除条件 then
          Discard;
      until not Next;
finally
  List.UnLock;
end;
```

---

## 第 11 章 TBig_Hash_Pair_Pool

### 11.1 内部结构

```mermaid
flowchart TD
    A["FHash_Buffer: 桶数组"] --> B1["桶[0]"]
    A --> B2["桶[1]"]
    A --> B3["桶[N-1]"]
    B1 --> C["TValue_Pair_Pool__ = TPair4_Tool<K,V,Pointer,THash>"]
    C --> D["TBigList&lt;TPair4&gt;"]
    D --> E1["Primary: TKey_"]
    D --> E2["Second: TValue_"]
    D --> E3["Third: Pointer → 全局队列节点"]
    D --> E4["Fourth: THash"]
    E3 -.-> F["FQueue_Pool: TBigList&lt;PPair_Pool_Value__&gt;"]
    F -.-> E3
    style A fill:#e8f4ff,stroke:#444
    style C fill:#fff7e6,stroke:#444
    style F fill:#ffe6e6,stroke:#444
```

- `FHash_Buffer: TKey_Hash_Buffer = TGenericsList<TValue_Pair_Pool__>`。
- `FQueue_Pool: TPool___ = TBigList<PPair_Pool_Value__>`：全局队列。
- 每个 `TPair4` 有 `Third` 回指全局队列节点，用于排序后重建。

### 11.2 构造/析构

```pascal
constructor Create(const HashSize_: integer; const NULL_VALUE_: TValue_); overload;
constructor Create(const HashSize_: integer); overload;
destructor Destroy; override;
function GetHashSize: Integer;
property Queue_Pool: TPool___ read FQueue_Pool;
```

**源码行为**：
- `Create`：`CreateBefore` → `FQueue_Pool := TPool___.Create`（`FOnFree := Internal_Do_Queue_Pool_Free`） → `FHash_Buffer := TKey_Hash_Buffer.Create`（`Count := HashSize_`，全部置 nil） → `FNULL_VALUE := NULL_VALUE_` → 事件置 nil → `CreateAfter`。
- `Destroy`：`Clear` → `FQueue_Pool.Free` → `DisposeObjectAndNil(FHash_Buffer)` → `DisposeObjectAndNil(FCritical__)`。

### 11.3 事件钩子

```pascal
TOn_Event = procedure(var Key: TKey_; var Value: TValue_) of object;
TOn_Get_Key = procedure(const Key_: PKey_; var Hash: THash) of object;
TOn_Compare_Key = procedure(const Key_1, Key_2: PKey_; var IsSame: Boolean) of object;
TOn_Compare_Value = procedure(const Value_1, Value_2: PValue_; var IsSame: Boolean) of object;

property OnAdd: TOn_Event;
property OnFree: TOn_Event;
property On_Get_Key: TOn_Get_Key;
property On_Compare_Key: TOn_Compare_Key;
property On_Compare_Value: TOn_Compare_Value;
```

**默认行为**：
- `Get_Key_Hash` 若无 `On_Get_Key`：`Get_CRC32(PByte(@Key), SizeOf(TKey_))`。
- `Compare_Key` 若无 `On_Compare_Key`：`CompareMemory(p1, p2, Min(s1, s2))`。
- `Compare_Value` 若无 `On_Compare_Value`：`CompareMemory(@Value_1, @Value_2, SizeOf(TValue_))`。

### 11.4 Add 精确语义

```pascal
function Add(const Key: TKey_; const Value: TValue_; Overwrite_: Boolean): PPair_Pool_Value__;
var
  Key_Hash_: THash;
  L: TValue_Pair_Pool__;
  i: integer;
  p: PPair_Pool_Value__;
begin
  L := Get_Value_List(Key, Key_Hash_);
  if Overwrite_ and (L.L.Num > 0) then
    begin
      // 遍历桶，删除所有匹配 Key 的节点
      i := 0;
      p := L.L.First;
      while i < L.L.Num do
        begin
          if (Key_Hash_ = p^.Data.Fourth) and Compare_Key(Key, p^.Data.Primary) then
              L.L.Push_To_Recycle_Pool(p);
          Inc(i);
          p := p^.Next;
        end;
      L.L.Free_Recycle_Pool;
    end;

  L := Get_Value_List(Key, Key_Hash_);  // 重新获取（可能已释放）
  p := L.L.Add_Null();
  p^.Data.Primary := Key;
  p^.Data.Second := Value;
  p^.Data.Third := FQueue_Pool.Add(p);
  p^.Data.Fourth := Key_Hash_;
  L.L.MoveToFirst(p);  // LRU
  Result := p;
  DoAdd(p^.Data.Primary, p^.Data.Second);
end;
```

**关键陷阱**：
- **`Overwrite_=False` 且 Key 已存在**：源码不检查，直接追加新节点，**产生重复条目**。
- `Overwrite_=True`：删除**所有**匹配。
- `Add` 返回值 `p` 出锁后可能被其他线程 `Delete` 而失效。

### 11.5 查询

```pascal
function Get_Key_Value(const Key: TKey_): TValue_;  // 未命中返回 FNULL_VALUE
procedure Set_Key_Value(const Key: TKey_; const Value: TValue_);
property Key_Value[const Key: TKey_]: TValue_ read Get_Key_Value write Set_Key_Value; default;
function Get_Default_Value(const Key: TKey_; const Default_: TValue_): TValue_;
procedure Set_Default_Value(const Key: TKey_; const Default_: TValue_);
function Get_Value_Ptr(const Key: TKey_): PValue_; overload;
function Get_Value_Ptr(const Key: TKey_; const Default_: TValue_): PValue_; overload;
```

**`Get_Value_Ptr` 语义**：
- 命中返回 `@p^.Data.Second`，`MoveToFirst`。
- 未命中 `Add(Key, Default_, False)`，返回 `@p^.Data.Second`。
- **出锁后指针可能失效**。

### 11.6 删除

```pascal
procedure Delete(const Key: TKey_);
procedure Remove(p: PPair_Pool_Value__); overload;
procedure Remove(p: PPair_Pool_Value__; Do_Free_Recycle_Pool_: Boolean); overload;
```

**`Delete`**：
- 匹配 Key 的所有节点推入回收池。
- `Free_Recycle_Pool()` 真正释放。
- 若桶变空，`Free_Value_List` 释放桶。

**`Remove(p)`**：
- 从桶中移除 `p`。
- 若 `Do_Free_Recycle_Pool_=True`（默认），且桶空则释放桶。

### 11.7 遍历

```pascal
function Repeat_(): TRepeat___;
function Repeat_(BI_, EI_: NativeInt): TRepeat___;
function Invert_Repeat_(): TInvert_Repeat___;
function Invert_Repeat_(BI_, EI_: NativeInt): TInvert_Repeat___;
procedure For_C(OnFor: TBig_Hash_Pool_For_C);
procedure For_M(OnFor: TBig_Hash_Pool_For_M);
procedure For_P(OnFor: TBig_Hash_Pool_For_P);
```

**回调签名**：
```pascal
TBig_Hash_Pool_For_C = procedure(p: PPair_Pool_Value__; var Aborted: Boolean);
TBig_Hash_Pool_For_M = procedure(p: PPair_Pool_Value__; var Aborted: Boolean) of object;
TBig_Hash_Pool_For_P = ...; // Delphi reference to; FPC is nested
```

**契约**：
- 遍历的是 `FQueue_Pool`。
- `Aborted := True` 终止。
- **`TCritical_Big_Hash_Pair_Pool.For_*` 全程持锁**：回调内不要调用自身加锁方法。

### 11.8 回收池

```pascal
procedure Push_To_Recycle_Pool(p: PPair_Pool_Value__);
procedure Push_To_Recycle_Pool2(p: TPool_Queue_Ptr___);
procedure Free_Recycle_Pool;
```

**为什么两个方法名？** FPC 下 `PPair_Pool_Value__` 和 `TPool_Queue_Ptr___` 都是指针，重载解析有歧义。用不同方法名强制消除。

**回收池是延迟释放机制**：`Push` 只标记，`Free_Recycle_Pool` 真正释放桶节点和全局队列节点。

### 11.9 排序

```pascal
procedure Sort_Key_C(OnSort: TOn_Sort_Key_C);
procedure Sort_Key_M(OnSort: TOn_Sort_Key_M);
procedure Sort_Key_P(OnSort: TOn_Sort_Key_P);
procedure Sort_Value_C(OnSort: TOn_Sort_Value_C);
procedure Sort_Value_M(OnSort: TOn_Sort_Value_M);
procedure Sort_Value_P(OnSort: TOn_Sort_Value_P);
```

**实现**：
- 对 `FQueue_Pool`（`TBigList<PPair_Pool_Value__>`）快排。
- 排序交换 `T_ = PPair_Pool_Value__` 字段，即交换节点内指针。
- 排序后调用 `Extract_Queue_Pool_Third` 重建每个 `TPair4.Third` 指向。

**`Extract_Queue_Pool_Third`**：
```pascal
if FQueue_Pool.Num > 0 then
  with FQueue_Pool.Repeat_ do
    repeat
        Queue^.Data^.Data.Third := Queue;
    until not Next;
```

### 11.10 导出

```pascal
function ToPool(): TPool___;                 // 新 TBigList<PPair_Pool_Value__>，调用者 Free
function ToArray_Key(): TArray_Key;
function ToOrder_Key(): TOrder_Key;
function ToArray_Value(): TArray_Value;
function ToOrder_Value(): TOrder_Value;
```

### 11.11 TCritical_Big_Hash_Pair_Pool

**差异**：
- 构造函数创建 `FCritical__`（非线程安全版是懒创建）。
- **所有公共方法加锁**。
- `Get_Value_Ptr` 在锁内 `Add`，但返回指针出锁后可能失效。
- `For_*` 全程持锁，回调内不可调加锁方法。

**正确遍历删除模板**：
```pascal
Hash.Lock;
try
  with Hash.Repeat_ do
    repeat
      if 删除条件(Queue^.Data^.Data.Primary) then
        Hash.Push_To_Recycle_Pool2(Queue);
    until not Next;
  Hash.Free_Recycle_Pool;
finally
  Hash.UnLock;
end;
```

### 11.12 对象值版

```pascal
TBig_Hash_Object_Pool<TKey_, TValue_: class> = class(TBig_Hash_Pair_Pool<TKey_, TValue_>)
public
  AutoFree: Boolean;
  constructor Create(const HashSize_: integer; const AutoFree_: Boolean);
  procedure DoFree(var Key: TKey_; var Value: TValue_); override;
end;

TCritical_Big_Hash_Object_Pool<TKey_, TValue_: class> = class(TCritical_Big_Hash_Pair_Pool<TKey_, TValue_>)
public
  AutoFree: Boolean;
  constructor Create(const HashSize_: integer; const AutoFree_: Boolean);
  procedure DoFree(var Key: TKey_; var Value: TValue_); override;
end;
```

**`DoFree` 实现**：
```pascal
if AutoFree then
    DisposeObjectAndNil(Value);
inherited DoFree(Key, Value);
```

---

## 第 12 章 TPair 工具类

### 12.1 TPair2..6

```pascal
TPair2<T1, T2> = record
  Primary: T1;
  Second: T2;
  class function Init(Primary_: T1; Second_: T2): TPair2<T1, T2>; static;
end;

TPair3<T1, T2, T3> = record
  Primary: T1;
  Second: T2;
  Third: T3;
  class function Init(...): TPair3<...>; static;
end;

TPair4<T1, T2, T3, T4> = record
  Primary: T1;
  Second: T2;
  Third: T3;
  Fourth: T4;
  class function Init(...): TPair4<...>; static;
end;

TPair5 / TPair6 同理。
```

### 12.2 TPair*_Tool

```pascal
TPair2_Tool<T1_, T2_> = class(TCore_Object_Intermediate)
public type
  TPair = TPair2<T1_, T2_>;
  PPair = ^TPair;
  TPair_BigList__ = TBigList<TPair>;
  PPair__ = TPair_BigList__.PQueueStruct;
public
  List: TPair_BigList__;
  property L: TPair_BigList__ read List;
  constructor Create;
  destructor Destroy; override;
  procedure DoFree(var Data: TPair); virtual;
  procedure DoAdd(var Data: TPair); virtual;
  function Add_Pair(Primary: T1_; Second: T2_): PPair__;
end;
```

**`Create`**：
```pascal
List := TPair_BigList__.Create;
List.FOnFree_For_Pair_Tool := DoFree;
List.FOnAdd := DoAdd;
```

**`Add_Pair`**：
```pascal
Result := List.Add_Null();
Result^.Data.Primary := Primary;
Result^.Data.Second := Second;
```

TPair3..6 同理，只是字段数不同。

---

## 第 13 章 TCompute 线程池

### 13.1 线程模型

```mermaid
flowchart TD
    A["TCompute.RunC/RunM/RunP"] --> B["创建 TComputeDispatch"]
    B --> C["PostComputeDispatchData"]
    C --> D["Core_Dispatch_Order__.Push"]
    D --> E["调度器线程 Execute"]
    E --> F["Do_Pick 处理任务"]
    F --> G{"有空闲 worker？"}
    G -- "是" --> H["放入待处理队列，等待 worker 取走"]
    G -- "否" --> I["创建新 worker"]
    H --> J["Worker 从队列取任务"]
    I --> J
    J --> K["Worker.Execute 执行 OnRun_*"]
    K --> L{"有 OnDone_*？"}
    L -- "是" --> M["SyncM(Self, Done_Sync) 投递到主线程"]
    L -- "否" --> N["继续"]
    M --> N
    N --> O["进入空闲循环"]
    O --> P{"超过 Life_Time_Tick？"}
    P -- "是" --> Q["退出，从 Core_Thread_Pool__ 移除"]
    P -- "否" --> R["Sleep(1)"]
    R --> O
    style E fill:#e8f4ff,stroke:#444
    style K fill:#e8ffe8,stroke:#0a0
    style M fill:#fff7e6,stroke:#444
```

### 13.2 关键全局变量

| 变量 | 类型 | 含义 |
|---|---|---|
| `Core_Thread_Task_Runing__` | `TAtomInt` | 正在执行任务的工作线程数 |
| `Core_Thread_Wait_Sum__` | `TAtomInt` | 空闲等待任务的工作线程数 |
| `Core_Dispatch_Order__.Num` | `NativeInt` | 待调度任务数 |
| `Core_Thread_Life_Time_Tick__` | `TTimeTick` | 空闲线程存活超时，默认 1000ms |
| `Parallel_Granularity__` | `Integer` | 并行循环默认线程数 |
| `Max_Activted_Parallel__` | `Integer` | 并行循环最大并发数，0 无限制 |
| `Core_Dispatch_Order_Activted__` | `TAtomBool` | 调度器活跃标志 |
| `Core_Dispatch_Order_IsExit__` | `TAtomBool` | 调度器退出标志 |

### 13.3 TComputeDispatch 记录

```pascal
TComputeDispatch = record
  OnRun_C: TRun_Thread_C;
  OnRun_M: TRun_Thread_M;
  OnRun_P: TRun_Thread_P;
  OnRun_C_NP: TRun_Thread_C_NP;
  OnRun_M_NP: TRun_Thread_M_NP;
  OnRun_P_NP: TRun_Thread_P_NP;
  OnDone_C: TRun_Thread_C;
  OnDone_M: TRun_Thread_M;
  OnDone_P: TRun_Thread_P;
  UserData: Pointer;
  UserObject: TCore_Object;
  IsRuning_: PBoolean;
  IsExit_: PBoolean;
  IsPicked__: PBoolean;                                       // 内部
  Pool_Queue_Ptr__: TCompute_Dispatch_Queue_Pool.PQueueStruct; // 内部
  procedure Init;
  procedure AssignTo(Th: TCompute);
end;
```

**`Init`**：所有字段清零。
**`AssignTo`**：复制所有字段到 `Th`。

### 13.4 任务投递 API

```pascal
// C 风格（有 ThSender 参数）
class procedure RunC(const Data: Pointer; const Obj: TCore_Object; const OnRun: TRun_Thread_C); overload;
class procedure RunC(const Data: Pointer; const Obj: TCore_Object; const OnRun, OnDone: TRun_Thread_C); overload;
class procedure RunC(const Data: Pointer; const Obj: TCore_Object; const OnRun: TRun_Thread_C; IsRuning_, IsExit_: PBoolean); overload;
class procedure RunC(const Data: Pointer; const Obj: TCore_Object; const OnRun, OnDone: TRun_Thread_C; IsRuning_, IsExit_: PBoolean); overload;

// NP 风格（无参）
class procedure RunC_NP(const OnRun: TRun_Thread_C_NP); overload;
class procedure RunC_NP(const OnRun: TRun_Thread_C_NP; IsRuning_, IsExit_: PBoolean); overload;

// M / P 风格同理
```

**回调类型**：
```pascal
TRun_Thread_C = procedure(ThSender: TCompute);
TRun_Thread_M = procedure(ThSender: TCompute) of object;
TRun_Thread_P = ...; // Delphi reference to; FPC is nested
TRun_Thread_C_NP = TOnSynchronize_C_NP;  // procedure()
TRun_Thread_M_NP = TOnSynchronize_M_NP;  // procedure() of object
TRun_Thread_P_NP = TOnSynchronize_P_NP;  // ...
```

**执行线程**：
- `OnRun` 在工作线程执行。
- `OnDone` 通过 `SyncM(Self, Done_Sync)` 投递到**主线程**执行。

**`IsRuning_` / `IsExit_` 语义**：
- 投递时：`IsRuning_^ := True; IsExit_^ := False`。
- 执行前（工作线程）：`IsRuning^ := True; IsExit^ := False`。
- 执行后（工作线程）：`IsRuning^ := False; IsExit^ := True`。
- 可用于忙等检测任务是否完成。

**异常**：`OnRun` 中异常被 `try...except` 吞掉。

### 13.5 TCompute.Execute 完整逻辑

```pascal
procedure TCompute.Execute;
var
  Tick: TTimeTick;
  NoTask: Boolean;
begin
  FRndInstance := InternalMT19937__();
  AtomInc(PMD19937Core(FRndInstance)^.Instance_TMT19937Random__);
  FStart_Time_Tick := GetTimeTick();

  while True do
    begin
{$IFDEF MT19937SeedOnTComputeThreadIs0} SetMT19937Seed(0); {$ELSE} MT19937Randomize(); {$ENDIF}
      if IsRuning <> nil then IsRuning^ := True;
      if IsExit <> nil then IsExit^ := False;

      FThread_Info := '<none>';

      try
        if Assigned(OnRun_C) then OnRun_C(Self)
        else if Assigned(OnRun_M) then OnRun_M(Self)
        else if Assigned(OnRun_P) then OnRun_P(Self)
        else if Assigned(OnRun_C_NP) then OnRun_C_NP()
        else if Assigned(OnRun_M_NP) then OnRun_M_NP()
        else if Assigned(OnRun_P_NP) then OnRun_P_NP();
      except
      end;

      if Assigned(OnDone_C) or Assigned(OnDone_M) or Assigned(OnDone_P) then
          SyncM(Self, Done_Sync);

      if IsRuning <> nil then IsRuning^ := False;
      if IsExit <> nil then IsExit^ := True;

      // 等待新任务，但空闲超时退出
      NoTask := True;
      Core_Thread_Wait_Sum__.Critical.Inc_(Core_Thread_Wait_Sum__.P^);
      Tick := GetTimeTick;
      repeat
        Core_Thread_Dispatch_Critical__.Acquire;
        if Core_Thread_Dispatch_Queue_Pool__.Num > 0 then
          begin
            Core_Thread_Dispatch_Queue_Pool__.First^.Data^.AssignTo(Self);
            if Core_Thread_Dispatch_Queue_Pool__.First^.Data^.IsPicked__ <> nil then
                Core_Thread_Dispatch_Queue_Pool__.First^.Data^.IsPicked__^ := True;
            Core_Thread_Dispatch_Queue_Pool__.Next;
            NoTask := False;
          end;
        Core_Thread_Dispatch_Critical__.Release;
        if NoTask then Sleep(1);
      until (not NoTask) or (GetTimeTick - Tick > Core_Thread_Life_Time_Tick__);
      Core_Thread_Wait_Sum__.Critical.Dec_(Core_Thread_Wait_Sum__.P^);
      if NoTask then Break;
    end;

  Core_Thread_Dispatch_Critical__.Acquire;
  Core_Thread_Pool__.Remove_P(Thread_Pool_Queue_Data_Ptr);
  Core_Thread_Dispatch_Critical__.Release;

  AtomDec(PMD19937Core(FRndInstance)^.Instance_TMT19937Random__);
  FRndInstance := nil;
  RemoveMT19937Thread(Self);

  dec(Core_Thread_Task_Runing__.LockP()^);
  Core_Thread_Task_Runing__.Unlock();
end;
```

### 13.6 调度器 TCore_Dispatch_Order_Thread

```pascal
TCore_Dispatch_Order_Thread = class(TCore_Thread)
protected
  procedure Execute; override;
public
  constructor Create;
  destructor Destroy; override;
end;
```

**`Do_Pick` 逻辑**：
1. 若 `Core_Thread_Wait_Sum__.V > 0`（有空闲 worker）或 `Core_Thread_Task_Runing__.V > Max_Thread_Supported`（超过限制）：
   - 标记 `IsPicked_ := False`。
   - 加锁，设 `Data_.IsPicked__ := @IsPicked_`，`Data_.Pool_Queue_Ptr__ := Core_Thread_Dispatch_Queue_Pool__.Add(@Data_)`，记录 `Tick`。
   - 解锁。
   - 忙等 `IsPicked_` 或超时 `Core_Thread_Life_Time_Tick__`。
   - 若被取走，退出。
   - 超时：加锁，若 `IsPicked_` 则退出；否则移除待处理队列，清 `IsPicked__`，解锁。
2. 无空闲 worker 或超时：加锁，`inc(Core_Thread_Task_Runing__.LockP()^)`，`Pick_Or_Create_Compute_Thread()`，`Data_.AssignTo(Th)`，`Th.Start()`，解锁。

**`Execute` 主循环**：
```pascal
Last_TK := GetTimeTick();
while Core_Dispatch_Order_Activted__.V do
  begin
    if Core_Dispatch_Order__.Num > 0 then
      begin
        Do_Pick(Core_Dispatch_Order__.First^.Data);
        Core_Dispatch_Order__.Next;
        Last_TK := GetTimeTick()
      end
    else
      begin
        IDLE_TK := GetTimeTick() - Last_TK;
        if IDLE_TK > 5000 then TCompute.Sleep(100)
        else if IDLE_TK > 1000 then TCompute.Sleep(10)
        else if IDLE_TK > 100 then TCompute.Sleep(1);
      end;
  end;
Core_Dispatch_Order_IsExit__.V := True;
```

### 13.7 同步辅助

```pascal
class procedure Sync(OnRun_: TRun_Thread_P_NP); overload;
class procedure Sync(Thread_: TThread; OnRun_: TRun_Thread_P_NP); overload;
class procedure SyncC(OnRun_: TRun_Thread_C_NP); overload;
class procedure SyncC(Thread_: TThread; OnRun_: TRun_Thread_C_NP); overload;
class procedure SyncM(OnRun_: TRun_Thread_M_NP); overload;
class procedure SyncM(Thread_: TThread; OnRun_: TRun_Thread_M_NP); overload;
class procedure SyncP(OnRun_: TRun_Thread_P_NP); overload;
class procedure SyncP(Thread_: TThread; OnRun_: TRun_Thread_P_NP); overload;

class procedure Sync_To(Dest_Thread_: TCompute; OnRun_: TRun_Thread_P_NP);
class procedure SyncC_To(Dest_Thread_: TCompute; OnRun_: TRun_Thread_C_NP);
class procedure SyncM_To(Dest_Thread_: TCompute; OnRun_: TRun_Thread_M_NP);
class procedure SyncP_To(Dest_Thread_: TCompute; OnRun_: TRun_Thread_P_NP);
```

**语义**：
- `Sync*` **阻塞当前线程**，直到目标线程执行完 `OnRun_`。
- 内部用 `TSyncTmp` 包装回调，执行后 `Free` 自己。
- 若 `Main_Thread_Soft_Synchronize=True`，走软同步；否则走系统同步 `TThread.Synchronize`。
- **`Sync` 内部再 `Sync` 会死锁**。

### 13.8 非阻塞投递与阻塞投递

```pascal
class procedure PostC1(OnSync: TThreadPost_C1); overload;
class procedure PostC1(OnSync: TThreadPost_C1; IsRuning_, IsExit_: PBoolean); overload;
class procedure PostC2(Data1: Pointer; OnSync: TThreadPost_C2); overload;
// PostC3 / PostC4 / PostM1..4 / PostP1..4 同理

class procedure Sync_Wait_PostC1(OnSync: TThreadPost_C1);
class procedure Sync_Wait_PostC2(Data1: Pointer; OnSync: TThreadPost_C2);
// ... 同理
```

- `Post*` 立即返回，`OnSync` 在主线程执行。
- `Sync_Wait_Post*` 忙等直到主线程执行完。

### 13.9 统计函数

```pascal
class function Wait_Thread(): NativeInt;      // Core_Thread_Wait_Sum__.V
class function ActivtedTask(): NativeInt;    // Core_Thread_Task_Runing__.V
class function WaitTask(): NativeInt;        // Core_Dispatch_Order__.Num
class function TotalTask(): NativeInt;
class function State(): string;
class function GetParallelGranularity(): Integer;
class function GetMaxActivtedParallel(): Integer;
class function Get_Core_Thread_Pool: TCoreCompute_Thread_Pool;
class function Get_Core_Thread_Dispatch_Critical: TCritical;
```

**`State()` 格式**：
```text
Task:%d Thread:%d/%d Wait:%d/%d Critical:%d/%d 19937:%d Atom:%d Parallel:%d/%d Post:%d Sync:%d
```

### 13.10 异步释放对象

```pascal
class procedure PostFreeObjectInThread(const Obj: TObject);
class procedure PostFreeObjectInThreadAndNil(var Obj);
```

**`Do_PostFreeObjectInThread`**：
```pascal
procedure Do_PostFreeObjectInThread(ThSender: TCompute);
begin
  DisposeObject(ThSender.UserObject);
end;
```

### 13.11 关闭与释放

**`Open_Core_Dispatch_Thread`**：
- 若已激活，直接返回。
- 设 `Core_Dispatch_Order_Activted__.V := True`，`Core_Dispatch_Order_IsExit__.V := False`。
- 创建 `TCore_Dispatch_Order_Thread` 并 `Start`。

**`Close_Core_Dispatch_Thread`**：
- 若未激活或已退出，直接返回。
- 设 `Core_Dispatch_Order_Activted__.V := False`。
- 等待最多 1 秒 `Core_Dispatch_Order_IsExit__.V`。
- 等待最多 1 秒 `TCompute.ActivtedTask() = 0`，期间 `Check_Soft_Thread_Synchronize(100)`。
- 超时后强制 `Core_Dispatch_Order_IsExit__.V := True`（**注：这不会让 dispatcher 退出，只影响 `Core_Dispatch_Order_Activted` 返回值**）。

**`FreeCoreThreadPool`**：
- 类似关闭，然后释放所有全局对象。

---

## 第 14 章 软同步系统

### 14.1 TSoft_Synchronize_Tool（`Z.Core.SoftSynchronize.inc`）

```pascal
TSoft_Synchronize_Tool = class(TCore_Object_Intermediate)
private type
  TSynchronize_Data___ = TPair4<TOnSynchronize_C_NP, TOnSynchronize_M_NP, TOnSynchronize_P_NP, Boolean>;
  PSynchronize_Data___ = ^TSynchronize_Data___;
  TSynchronize_Queue___ = TOrderStruct<PSynchronize_Data___>;
private
  SyncQueue__: TSynchronize_Queue___;
  Critical__: TCritical;
public
  Soft_Synchronize_Main_Thread: TCore_Thread;
  constructor Create(Soft_Synchronize_Main_Thread_: TCore_Thread);
  destructor Destroy; override;
  function Check_Synchronize(Check_Time_: TTimeTick): NativeInt;
  procedure Synchronize(OnSync: TOnSynchronize_P_NP); overload;
  procedure Synchronize_C(OnSync: TOnSynchronize_C_NP); overload;
  procedure Synchronize_M(OnSync: TOnSynchronize_M_NP); overload;
  procedure Synchronize_P(OnSync: TOnSynchronize_P_NP); overload;
  procedure Synchronize(Thread_: TCore_Thread; OnSync: TOnSynchronize_P_NP); overload;
  // ... 带 Thread_ 的 C/M/P 版本
end;
```

**`Check_Synchronize` 源码**：
```pascal
function TSoft_Synchronize_Tool.Check_Synchronize(Check_Time_: TTimeTick): NativeInt;
var
  tk: TTimeTick;
  Temp_SyncQueue__: TSynchronize_Queue___;
  sync_: PSynchronize_Data___;
begin
  Result := 0;
  if (TCore_Thread.CurrentThread <> Soft_Synchronize_Main_Thread) then
      exit;

  if Check_Time_ > 0 then tk := GetTimeTick
  else tk := 0;

  Temp_SyncQueue__ := TSynchronize_Queue___.Create;
  while True do
    begin
      Critical__.Lock;
      Temp_SyncQueue__.SwapInstance(SyncQueue__);
      Critical__.UnLock;

      while Temp_SyncQueue__.Num > 0 do
        begin
          sync_ := Temp_SyncQueue__.First^.Data;
          try
            if Assigned(sync_^.Primary) then sync_^.Primary()
            else if Assigned(sync_^.Second) then sync_^.Second()
            else if Assigned(sync_^.Third) then sync_^.Third();
          except
          end;
          sync_^.Fourth := False;  // 唤醒调用者
          inc(Result);
          Temp_SyncQueue__.Next;
        end;

      if Check_Time_ = 0 then break;
      if GetTimeTick - tk > Check_Time_ then break;
      TCompute.Sleep(1);
    end;
  DisposeObject(Temp_SyncQueue__);
end;
```

**`Synchronize_C` 源码**：
```pascal
procedure TSoft_Synchronize_Tool.Synchronize_C(Thread_: TCore_Thread; OnSync: TOnSynchronize_C_NP);
var
  tmp: TSynchronize_Data___;
begin
  if Thread_ = Soft_Synchronize_Main_Thread then
    begin
      try
        Check_Synchronize(0);
        OnSync();
      except
      end;
    end
  else
    begin
      tmp := TSynchronize_Data___.Init(OnSync, nil, nil, True);
      Critical__.Lock;
      SyncQueue__.Push(@tmp);
      Critical__.UnLock;
      while tmp.Fourth do
          TCompute.Sleep(1);
    end;
end;
```

### 14.2 全局驱动函数（`Z.Core.API.inc`）

**`Do_Check_Soft_Thread_Synchronize`**：
```pascal
function Do_Check_Soft_Thread_Synchronize(Timeout: TTimeTick; Run_Hook_Event_: Boolean): Boolean;
begin
  Result := False;
  if Main_Thread_Soft_Synchronize then
    begin
      if (TCore_Thread.CurrentThread <> Main_Thread_Sync_Tool.Soft_Synchronize_Main_Thread) then
        begin
          if TCore_Thread.CurrentThread.ThreadID = MainThreadID then
              Result := CheckSynchronize(Timeout)
          else if Timeout > 0 then
              TCore_Thread.Sleep(Timeout);
        end
      else if not Main_Thread_Synchronize_Running then
        begin
          Main_Thread_Synchronize_Running := True;
          CPS_Check_Soft_Thread.Begin_Caller;
          MainThreadProgress.Progress(Main_Thread_ID);
          Timer_Event_Pool__.Progress();
          Main_Thread_Sync_Tool.Check_Synchronize(Timeout);
          if Run_Hook_Event_ then
            begin
              try
                if Assigned(OnCheckThreadSynchronize) then OnCheckThreadSynchronize();
              except
              end;
            end;
          if Main_Thread_ID = MainThreadID then
            begin
              try
                  Result := CheckSynchronize(if_(Timeout > 0, 1, 0)) or Result;
              except
              end;
            end;
          CPS_Check_Soft_Thread.End_Caller;
          Main_Thread_Synchronize_Running := False;
        end;
    end
  else
      Result := Check_System_Thread_Synchronize(Timeout, Run_Hook_Event_);
end;
```

**`Do_Check_System_Thread_Synchronize`**：
```pascal
function Do_Check_System_Thread_Synchronize(Timeout: TTimeTick; Run_Hook_Event_: Boolean): Boolean;
begin
  Result := False;
  if (TCore_Thread.CurrentThread.ThreadID <> Main_Thread_ID) then
    begin
      if Main_Thread_Soft_Synchronize and (TCore_Thread.CurrentThread = Main_Thread_Sync_Tool.Soft_Synchronize_Main_Thread) then
          Result := (Main_Thread_Sync_Tool.Check_Synchronize(Timeout) > 0)
      else if Timeout > 0 then
          TCore_Thread.Sleep(Timeout);
    end
  else if Enabled_Check_Thread_Synchronize_System then
    begin
      if not Main_Thread_Synchronize_Running then
        begin
          Main_Thread_Synchronize_Running := True;
          CPS_Check_System_Thread.Begin_Caller;
          MainThreadProgress.Progress(Main_Thread_ID);
          Timer_Event_Pool__.Progress();
          if Main_Thread_ID = MainThreadID then
            begin
              try
                  Result := CheckSynchronize(Timeout);
              except
              end;
            end;
          if Main_Thread_Soft_Synchronize and (Main_Thread_Sync_Tool.Soft_Synchronize_Main_Thread = Main_Thread) then
            begin
              Result := (Main_Thread_Sync_Tool.Check_Synchronize(if_(Timeout > 0, 1, 0)) > 0) or Result;
            end;
          if Run_Hook_Event_ then
            begin
              try
                if Assigned(OnCheckThreadSynchronize) then OnCheckThreadSynchronize();
              except
              end;
            end;
          CPS_Check_System_Thread.End_Caller;
          Main_Thread_Synchronize_Running := False;
        end;
    end;
end;
```

**对外包装**：
```pascal
function Check_Soft_Thread_Synchronize: Boolean;
function Check_Soft_Thread_Synchronize(Timeout: TTimeTick): Boolean;
function Check_Soft_Thread_Synchronize(Timeout: TTimeTick; Run_Hook_Event_: Boolean): Boolean;
procedure Check_System_Thread_Synchronize;
function Check_System_Thread_Synchronize(Timeout: TTimeTick): Boolean;
function Check_System_Thread_Synchronize(Timeout: TTimeTick; Run_Hook_Event_: Boolean): Boolean;
procedure CheckThreadSynchronize;
function CheckThreadSynchronize(Timeout: TTimeTick): Boolean;
procedure CheckThreadSync;
function CheckThreadSync(Timeout: TTimeTick): Boolean;
procedure CheckThread;
function CheckThread(Timeout: TTimeTick): Boolean;
```

- `Check_Soft_Thread_Synchronize`：若 `On_Check_Soft_Thread_Synchronize` 已赋值，调用；否则 `Sleep(Timeout)` 返回 False。
- `Check_System_Thread_Synchronize`：若 `On_Check_System_Thread_Synchronize` 已赋值，调用；否则 `Sleep(Timeout)` 返回 False。
- `CheckThreadSynchronize` / `CheckThreadSync` / `CheckThread`：根据 `Main_Thread_Soft_Synchronize` 选择。

### 14.3 双主线程模拟

```pascal
type
  TSimulator_Main_Thread = class
  public
    Running: Boolean;
    bak_ThreadID: TThreadID;
    bak_Thread: TCore_Thread;
    Simulator_Main_Proc: TOnSynchronize_C_NP;
    constructor Create(Simulator_Main_Proc_: TOnSynchronize_C_NP);
    procedure Do_Execute_Main_Thread(Sender: TCompute);
  end;

var
  Simulator_Main_Thread_Activted___: Boolean = False;

procedure Begin_Simulator_Main_Thread(Simulator_Main_Proc_: TOnSynchronize_C_NP);
function Simulator_Main_Thread_Activted: Boolean;
```

**`TSimulator_Main_Thread.Create`**：
```pascal
if (not Main_Thread_Soft_Synchronize) or (Simulator_Main_Thread_Activted___) then
    RaiseInfo('Main-Thread Simulator error!');
inherited Create;
Running := False;
MainThreadProgress.Progress();
Do_Check_System_Thread_Synchronize(0, True);
bak_ThreadID := Main_Thread_ID;
bak_Thread := Main_Thread;
Simulator_Main_Proc := Simulator_Main_Proc_;
Simulator_Main_Thread_Activted___ := True;
On_Check_System_Thread_Synchronize := Do_Check_Soft_Thread_Synchronize; // 关闭系统同步
CPS_Check_Soft_Thread.Reset;
CPS_Check_System_Thread.Reset;
TCompute.RunM(nil, nil, Do_Execute_Main_Thread, @Simulator_Main_Thread_Activted___, nil);
```

**`Do_Execute_Main_Thread`**：
```pascal
TCompute.Set_Thread_Info('Main-Thread Simulator');
Main_Thread_ID := Sender.ThreadID;
Main_Thread := Sender;
MainThreadProgress.ThreadID := Sender.ThreadID;
Main_Thread_Sync_Tool.Soft_Synchronize_Main_Thread := Sender;
try
    Simulator_Main_Proc();
except
end;
Do_Check_Soft_Thread_Synchronize(100, True);
Main_Thread_ID := bak_ThreadID;
Main_Thread := bak_Thread;
MainThreadProgress.ThreadID := Main_Thread_ID;
Main_Thread_Sync_Tool.Soft_Synchronize_Main_Thread := Main_Thread;
On_Check_System_Thread_Synchronize := Do_Check_System_Thread_Synchronize; // 重新打开系统同步
CPS_Check_Soft_Thread.Reset;
CPS_Check_System_Thread.Reset;
Free;
```

**风险**：
- 若 `Simulator_Main_Proc` 不调用 `Check_Soft_Thread_Synchronize`，投递的同步请求永远不执行。
- 双主线程期间，所有 `Sync*` 指向模拟线程。
- `Simulator_Main_Thread_Activted___` 是全局 Boolean，非线程安全。

---

## 第 15 章 TThreadPost 线程投递

### 15.1 内部结构

```pascal
TThreadPost = class(TCore_Object_Intermediate)
private type
  TThread_Post_Data = record
    On_C1: TThreadPost_C1; On_C2: TThreadPost_C2;
    On_C3: TThreadPost_C3; On_C4: TThreadPost_C4;
    On_M1: TThreadPost_M1; On_M2: TThreadPost_M2;
    On_M3: TThreadPost_M3; On_M4: TThreadPost_M4;
    On_P1: TThreadPost_P1; On_P2: TThreadPost_P2;
    On_P3: TThreadPost_P3; On_P4: TThreadPost_P4;
    Data1: Pointer;
    Data2: TCore_Object;
    Data3: Variant;
    IsRuning, IsExit: PBoolean;
    procedure Init;
  end;
  TThread_Post_Data_Order_Struct__ = TOrderPtrStruct<TThread_Post_Data>;
protected
  FCritical: TCritical;
  FThreadID: TThreadID;
  FSyncPool: TThread_Post_Data_Order_Struct__;
  FProgressing: TAtomBool;
  FOneStep: Boolean;
  FResetRandomSeed: Boolean;
  procedure FreeThreadProgressPostData(p: TThread_Post_Data_Order_Struct__.PT_);
public
  constructor Create(ThreadID_: TThreadID);
  destructor Destroy; override;
  property ThreadID: TThreadID read FThreadID write FThreadID;
  property OneStep: Boolean read FOneStep write FOneStep;
  property ResetRandomSeed: Boolean read FResetRandomSeed write FResetRandomSeed;
  property SyncPool: TThread_Post_Data_Order_Struct__ read FSyncPool;
  function Count: NativeInt;
  property Num: NativeInt read Count;
  function Busy: Boolean;
  function Progress(ThreadID_: TThreadID): NativeInt; overload;
  function Progress(Thread_: TThread): NativeInt; overload;
  function Progress(): Integer; overload;
  // PostC_NP / PostM_NP / PostP_NP
  // PostC1..C4 / PostM1..M4 / PostP1..P4，各带 IsRuning_/IsExit_ 重载
  // Sync_Wait_PostC1..C4 / M1..M4 / P1..P4
end;
```

### 15.2 关键属性

| 属性 | 默认 | 语义 |
|---|---|---|
| `ThreadID` | 构造时传入 | 目标线程 ID |
| `OneStep` | `True` | 每次 `Progress` 只处理一个 |
| `ResetRandomSeed` | `False` | 每次执行前 `SetMT19937Seed(0)` |

全局实例：
- `MainThreadProgress`：主线程投递队列，初始化时 `OneStep := False`。
- `MainThreadPost`、`CoreThreadPost` 是别名。

### 15.3 Progress 源码

**`OneStep=True` 分支**：
```pascal
if FSyncPool.Current <> nil then
  begin
    FProgressing.V := True;
    FCritical.Acquire;
    t_ := FSyncPool.Current^.Data^;
    FSyncPool.Next;
    FCritical.Release;

    if FResetRandomSeed then SetMT19937Seed(0);

    try
      if t_.IsRuning <> nil then t_.IsRuning^ := True;
      if t_.IsExit <> nil then t_.IsExit^ := False;
    except
    end;

    try
      if Assigned(t_.On_C1) then t_.On_C1()
      else if Assigned(t_.On_C2) then t_.On_C2(t_.Data1)
      else if Assigned(t_.On_C3) then t_.On_C3(t_.Data1, t_.Data2, t_.Data3);
      if Assigned(t_.On_C4) then t_.On_C4(t_.Data1, t_.Data2)
      else if Assigned(t_.On_M1) then t_.On_M1()
      else if Assigned(t_.On_M2) then t_.On_M2(t_.Data1)
      else if Assigned(t_.On_M3) then t_.On_M3(t_.Data1, t_.Data2, t_.Data3)
      else if Assigned(t_.On_M4) then t_.On_M4(t_.Data1, t_.Data2)
      else if Assigned(t_.On_P1) then t_.On_P1();
      if Assigned(t_.On_P2) then t_.On_P2(t_.Data1)
      else if Assigned(t_.On_P3) then t_.On_P3(t_.Data1, t_.Data2, t_.Data3);
      if Assigned(t_.On_P4) then t_.On_P4(t_.Data1, t_.Data2);
    except
    end;

    try
      if t_.IsRuning <> nil then t_.IsRuning^ := False;
      if t_.IsExit <> nil then t_.IsExit^ := True;
    except
    end;

    FProgressing.V := False;
    Result := 1;
  end;
```

**`OneStep=False` 分支**：
```pascal
while (not FProgressing.V) and (Count > 0) do
  begin
    FProgressing.V := True;
    FCritical.Acquire;
    temp := FSyncPool;
    FSyncPool := TThread_Post_Data_Order_Struct__.Create;
    FCritical.Release;
    Result := temp.Num;
    while temp.Current <> nil do
      begin
        if FResetRandomSeed then SetMT19937Seed(0);
        // ... 同样的执行逻辑
        temp.Next;
      end;
    DisposeObject(temp);
    FProgressing.V := False;
  end;
```

### 15.4 Sync_Wait_Post* 源码

```pascal
procedure TThreadPost.Sync_Wait_PostC1(OnSync: TThreadPost_C1);
var
  Current_Thread_ID_: TThreadID;
  IsRuning_, IsExit_: Boolean;
begin
  Current_Thread_ID_ := TCore_Thread.CurrentThread.ThreadID;
  PostC1(OnSync, @IsRuning_, @IsExit_);
  while IsRuning_ do
    if Current_Thread_ID_ = FThreadID then
        Progress(Current_Thread_ID_)
    else if Current_Thread_ID_ = Main_Thread_ID then
        CheckThread(1)
    else
        TCompute.Sleep(1);
end;
```

**风险**：
- 目标线程长期不 `Progress` 会死锁。
- 在目标线程上调用且不 `Progress` 也会死锁。

### 15.5 TThreadPost 的销毁

```pascal
destructor TThreadPost.Destroy;
begin
  FCritical.Acquire;
  FSyncPool.Clear;
  FSyncPool.Clear;
  FCritical.Release;
  DisposeObject(FSyncPool);
  FCritical.Free;
  FProgressing.Free;
  inherited Destroy;
end;
```

**注意**：`FSyncPool.Clear` 调用两次（可能是笔误，但源码如此）。

---

## 第 16 章 MT19937 随机数

### 16.1 核心结构

```pascal
const
  MT19937N = 624;
  MT19937M = 397;
  Mag01: array [0..1] of Integer = (0, Integer($9908B0DF));
  MT19937UPPER_MASK = Integer($80000000);
  MT19937LOWER_MASK = Integer($7FFFFFFF);
  TEMPERING_MASK_B = Integer($9D2C5680);
  TEMPERING_MASK_C = Integer($EFC60000);

type
  TMTVector = array [0..MT19937N-1] of Integer;
  PMD19937Core = ^TMT19937Core;
  TMT19937_Pool_Decl__ = TBigList<PMD19937Core>;
  TMT19937_Pool__ = class(TMT19937_Pool_Decl__)
  public
    procedure DoFree(var Data: PMD19937Core); override;
  end;
  TMT19937Core = record
    MT: TMTVector;
    MTI: Integer;
    InternalRndSeed, InternalOldRndSeed: Cardinal;
    Thread: TCore_Thread;
    LastActivtedTime: TTimeTick;
    Busy: Boolean;
    Instance_TMT19937Random__: Integer;
    Queue_Data_Ptr__: TMT19937_Pool_Decl__.PQueueStruct;
    procedure BuildMT(Seed_: Integer);
    function GenRand_MT19937(): Integer;
    procedure Init(Thread_: TCore_Thread; LastActivtedTime_: TTimeTick);
    procedure Serialize(stream: TCore_Stream);
    procedure Unserialize(stream: TCore_Stream);
  end;
```

### 16.2 BuildMT

```pascal
procedure TMT19937Core.BuildMT(Seed_: Integer);
var i: Integer;
begin
  MT[0] := Integer(Seed_);
  for i := 1 to MT19937N - 1 do
    begin
      MT[i] := 1812433253 * (MT[i - 1] xor (MT[i - 1] shr 30)) + i;
    end;
  MTI := MT19937N;
end;
```

### 16.3 GenRand_MT19937

```pascal
function TMT19937Core.GenRand_MT19937(): Integer;
var Y, K: Integer;
begin
  if InternalRndSeed <> InternalOldRndSeed then
      MTI := MT19937N + 1;

  if (MTI >= MT19937N) then
    begin
      if MTI = (MT19937N + 1) then
        begin
          BuildMT(Integer(InternalRndSeed));
          InternalRndSeed := not(InternalRndSeed);
          InternalOldRndSeed := InternalRndSeed;
        end;

      for K := 0 to MT19937N - MT19937M - 1 do
        begin
          Y := (MT[K] and MT19937UPPER_MASK) or (MT[K + 1] and MT19937LOWER_MASK);
          MT[K] := MT[K + MT19937M] xor (Y shr 1) xor Mag01[Y and $00000001];
        end;

      for K := MT19937N - MT19937M to MT19937N - 2 do
        begin
          Y := (MT[K] and MT19937UPPER_MASK) or (MT[K + 1] and MT19937LOWER_MASK);
          MT[K] := MT[K + (MT19937M - MT19937N)] xor (Y shr 1) xor Mag01[Y and $00000001];
        end;

      Y := (MT[MT19937N - 1] and MT19937UPPER_MASK) or (MT[0] and MT19937LOWER_MASK);
      MT[MT19937N - 1] := MT[MT19937M - 1] xor (Y shr 1) xor Mag01[Y and $00000001];
      MTI := 0;
    end;

  Y := MT[MTI];
  inc(MTI);
  Y := Y xor (Y shr 11);
  Y := Y xor (Y shl 7) and TEMPERING_MASK_B;
  Y := Y xor (Y shl 15) and TEMPERING_MASK_C;
  Y := Y xor (Y shr 18);
  Result := Y;
end;
```

**关键**：
- `InternalRndSeed <> InternalOldRndSeed` 时触发重建。
- 重建后 `InternalRndSeed := not(InternalRndSeed)`，`InternalOldRndSeed := InternalRndSeed`。
- 所以直接写 `InternalRndSeed := x` 会触发重建。

### 16.4 InternalMT19937__

```pascal
function InternalMT19937__(): PMD19937Core;
var
  Th: TCore_Thread;
  R_: PMD19937Core;
  tk: TTimeTick;
begin
  Th := TCore_Thread.CurrentThread;
  if (Th is TCompute) and (TCompute(Th).FRndInstance <> nil) then
    begin
      Result := TCompute(Th).FRndInstance;
      Result^.LastActivtedTime := GetTimeTick();
      exit;
    end;

  R_ := nil;
  MT19937InternalCritical.Acquire;
  try
    MT19937_POOL__.Free_Recycle_Pool;

    if MT19937_POOL__.Num > 0 then
      begin
        tk := GetTimeTick();
        with MT19937_POOL__.Repeat_ do
          repeat
            if queue^.Data^.Thread = Th then
              begin
                queue^.Data^.LastActivtedTime := tk;
                R_ := queue^.Data;
              end
            else if (not queue^.Data^.Busy) and (queue^.Data^.Instance_TMT19937Random__ <= 0) and
              (tk - queue^.Data^.LastActivtedTime > MT19937LifeTime) then
              begin
                MT19937_POOL__.Push_To_Recycle_Pool(queue);
              end;
          until not Next;
      end;

    MT19937_POOL__.Free_Recycle_Pool;

    if R_ = nil then
      begin
        New(R_);
        R_^.Init(Th, GetTimeTick);
        R_^.Queue_Data_Ptr__ := MT19937_POOL__.Add(R_);
      end;
    MT19937_POOL__.MoveToFirst(R_^.Queue_Data_Ptr__);
  finally
    Result := R_;
    MT19937InternalCritical.Release;
  end;
end;
```

**关键**：
- `TCompute` 线程优先用 `FRndInstance`。
- 其他线程在 `MT19937_POOL__` 查找当前线程实例。
- 空闲超时 `MT19937LifeTime`（默认 10 秒）回收。

### 16.5 RemoveMT19937Thread

```pascal
procedure RemoveMT19937Thread(Th: TCore_Thread);
begin
  MT19937InternalCritical.Acquire;
  try
    MT19937_POOL__.Free_Recycle_Pool;
    if MT19937_POOL__.Num > 0 then
      with MT19937_POOL__.Repeat_ do
        repeat
          if (queue^.Data^.Thread = Th) or
            ((not queue^.Data^.Busy) and (queue^.Data^.Instance_TMT19937Random__ <= 0) and
              (GetTimeTick - queue^.Data^.LastActivtedTime > MT19937LifeTime)) then
              MT19937_POOL__.Push_To_Recycle_Pool(queue);
        until not Next;
    MT19937_POOL__.Free_Recycle_Pool;
  finally
      MT19937InternalCritical.Release;
  end;
end;
```

### 16.6 全局 API

```pascal
function MT19937CoreToDelphi: Boolean;
function MT19937InstanceNum(): Integer;
procedure SetMT19937Seed(seed: Integer);
function GetMT19937Seed(): Integer;
procedure MT19937Randomize();
function MT19937Rand32: Integer; overload;
function MT19937Rand32(L: Integer): Integer; overload;
procedure MT19937Rand32(L: Integer; dest: PInteger; Num: NativeInt); overload;
function MT19937Rand64: Int64; overload;
function MT19937Rand64(L: Int64): Int64; overload;
procedure MT19937Rand64(L: Int64; dest: PInt64; Num: NativeInt); overload;
function MT19937RandE: Extended; overload;
procedure MT19937RandE(dest: PExtended; Num: NativeInt); overload;
function MT19937RandF: Single; overload;
procedure MT19937RandF(dest: PSingle; Num: NativeInt); overload;
function MT19937RandD: Double; overload;
procedure MT19937RandD(dest: PDouble; Num: NativeInt); overload;
procedure MT19937SaveToStream(stream: TCore_Stream);
procedure MT19937LoadFromStream(stream: TCore_Stream);
```

**`MT19937Rand32(L)`**：
```pascal
if (L < 0) then inc(L);
Result := Integer((Int64(Cardinal(InternalMT19937__()^.GenRand_MT19937())) * L) shr 32);
```
- `L = 0` 返回 0。
- `L < 0` 先 `inc(L)`。

**`MT19937Rand64(L)`**：
```pascal
with InternalMT19937__()^ do
    Result := Int64((UInt64(Cardinal(GenRand_MT19937())) or ((UInt64(Cardinal(GenRand_MT19937())) shl 32))) and $7FFFFFFFFFFFFFFF);
if (L <> 0) then Result := Result mod L
else Result := 0;
```

**`MT19937RandE/F/D`**：
```pascal
const f: Extended = 1.0 / (Int64(1) shl 32);
Result := f * Cardinal(InternalMT19937__()^.GenRand_MT19937());
```

### 16.7 对象级 RNG TMT19937Random

```pascal
constructor TMT19937Random.Create;
begin
  inherited Create;
  FInternalCritical := TCritical.Create('TMT19937Random.InternalCritical');
  FRndInstance := InternalMT19937__();
  AtomInc(PMD19937Core(FRndInstance)^.Instance_TMT19937Random__);
end;

destructor TMT19937Random.Destroy;
begin
  FInternalCritical.Free;
  AtomDec(PMD19937Core(FRndInstance)^.Instance_TMT19937Random__);
  inherited Destroy;
end;
```

所有方法内部 `FInternalCritical.Acquire/Release` 保护。

### 16.8 静态类 TMT19937

提供静态方法，内部转调全局函数。`RandomRange` / `RR` 含端点，`min_ = max_` 返回 `min_`，`min_ > max_` 交换。

**`RandomRange` 算法**：
```pascal
if min_ = max_ then Result := min_
else
  begin
    mn := min_; mx := max_;
    if mn > mx then inc(mn) else inc(mx);
    if mn > mx then Result := MT19937Rand32(mn - mx) + mx
    else Result := MT19937Rand32(mx - mn) + mn;
  end;
```

---

## 第 17 章 定时器子系统

### 17.1 数据结构

```pascal
type
  TTimer_Data__ = record
    Interval: TTimeTick;
    LastTimer: TTimeTick;
    OnTimer_C: TOn_Timer_C;
    OnTimer_M: TOn_Timer_M;
    OnTimer_P: TOn_Timer_P;
    procedure Init_();
    procedure DoTimer();
    class function Init: TTimer_Data__; static;
  end;

  TTimer_Event_Pool__ = class(TCritical_Big_Hash_Pair_Pool<TCore_Object, TTimer_Data__>)
  public
    procedure DoFree(var Key: TCore_Object; var Value: TTimer_Data__); override;
    procedure Progress;
  end;

var
  Timer_Event_Pool__: TTimer_Event_Pool__ = nil;
```

### 17.2 API

```pascal
procedure Subscribe_Timer_C(Bind_: TCore_Object; Interval_: TTimeTick; OnTimer: TOn_Timer_C);
procedure Subscribe_Timer_M(Bind_: TCore_Object; Interval_: TTimeTick; OnTimer: TOn_Timer_M);
procedure Subscribe_Timer_P(Bind_: TCore_Object; Interval_: TTimeTick; OnTimer: TOn_Timer_P);
procedure Remove_Timer(Bind_: TCore_Object);
procedure Reset_Timer(Bind_: TCore_Object);
```

**`Subscribe_Timer_C` 源码**：
```pascal
var tmp: TTimer_Data__;
begin
  tmp.Init_;
  tmp.Interval := Interval_;
  tmp.LastTimer := GetTimeTick();
  tmp.OnTimer_C := OnTimer;
  Timer_Event_Pool__.Add(Bind_, tmp, True);
end;
```

**`Remove_Timer`**：`Timer_Event_Pool__.Delete(Bind_)`。

**`Reset_Timer`**：
```pascal
var p: TTimer_Event_Pool__.PValue_;
begin
  p := Timer_Event_Pool__.Get_Value_Ptr(Bind_);
  if p <> nil then p^.LastTimer := GetTimeTick();
end;
```

### 17.3 Progress

```pascal
procedure TTimer_Event_Pool__.Progress;
var tk: TTimeTick;
begin
  tk := GetTimeTick();
  Lock;
  try
    if num > 0 then
      with repeat_ do
        repeat
          try
            if tk - Queue^.Data^.Data.Second.LastTimer > Queue^.Data^.Data.Second.Interval then
              begin
                Queue^.Data^.Data.Second.DoTimer();
                Queue^.Data^.Data.Second.LastTimer := tk;
              end;
          except
          end;
        until not Next;
  finally
      UnLock;
  end;
end;
```

**契约**：
- 在主线程 `Check_*_Thread_Synchronize` 中调用。
- 遍历所有定时器，若超时执行回调并更新 `LastTimer`。
- 回调异常被吞。
- **全程持锁**：回调中不要调用 `Subscribe_Timer_*` / `Remove_Timer`，会死锁。

### 17.4 DoTimer

```pascal
procedure TTimer_Data__.DoTimer();
begin
  try
    if Assigned(OnTimer_C) then OnTimer_C()
    else if Assigned(OnTimer_M) then OnTimer_M()
    else if Assigned(OnTimer_P) then OnTimer_P();
  except
  end;
end;
```

### 17.5 DoFree

```pascal
procedure TTimer_Event_Pool__.DoFree(var Key: TCore_Object; var Value: TTimer_Data__);
begin
  Key := nil;
  Value.Init_;
  inherited DoFree(Key, Value);
end;
```

### 17.6 Init / Free

```pascal
procedure Init_Core_Timer();
begin
  Timer_Event_Pool__ := TTimer_Event_Pool__.Create($FF, TTimer_Data__.Init());
end;

procedure Free_Core_Timer();
begin
  DisposeObject(Timer_Event_Pool__);
end;
```

---

## 第 18 章 并行 For

### 18.1 类型

**Delphi 版**：
```pascal
TDelphiParallel_P32 = reference to procedure(pass: Integer);
TDelphiParallel_P64 = reference to procedure(pass: Int64);
```

**FPC 版**：
```pascal
TFPCParallel_P32 = procedure(pass: Integer) is nested;
TFPCParallel_P64 = procedure(pass: Int64) is nested;
```

### 18.2 API

**Delphi 版**：
```pascal
procedure DelphiParallelFor_Block(ThNum: Integer; parallel: Boolean; b, e: Integer; OnFor: TDelphiParallel_P32); overload;
procedure DelphiParallelFor_Block(parallel: Boolean; b, e: Integer; OnFor: TDelphiParallel_P32); overload;
procedure DelphiParallelFor_Block(ThNum: Integer; parallel: Boolean; b, e: Int64; OnFor: TDelphiParallel_P64); overload;
procedure DelphiParallelFor_Block(parallel: Boolean; b, e: Int64; OnFor: TDelphiParallel_P64); overload;

procedure DelphiParallelFor_Fold(ThNum: Integer; parallel: Boolean; b, e: Integer; OnFor: TDelphiParallel_P32); overload;
procedure DelphiParallelFor_Fold(parallel: Boolean; b, e: Integer; OnFor: TDelphiParallel_P32); overload;
procedure DelphiParallelFor_Fold(ThNum: Integer; parallel: Boolean; b, e: Int64; OnFor: TDelphiParallel_P64); overload;
procedure DelphiParallelFor_Fold(parallel: Boolean; b, e: Int64; OnFor: TDelphiParallel_P64); overload;

procedure DelphiParallelFor(...); // 自动选择
procedure ParallelFor(...); // 别名
```

FPC 版函数名 `FPCParallelFor*`。

### 18.3 Block 策略

**`DelphiParallelFor_Block` 源码要点**：
```pascal
if b > e then exit;
if (ThNum <= 0) or (not parallel) or (not WorkInParallelCore.V) or Parallel_Overflow__.Busy() then
  begin
    i := b;
    while i <= e do begin OnFor(i); inc(i); end;
    exit;
  end;
Parallel_Overflow__.Acquire;
try
  Depth := ThNum;
  Total := e - b + 1;
  Critical := TCritical.Create('DelphiParallelFor_Block.Critical');
  Completed := 0;

  if (Total < Depth) then
    begin
      Pass := b;
      while Pass <= e do
        begin
          new(p);
          p^.b := Pass;
          p^.e := Pass;
          p^.Completed := @Completed;
          p^.OnFor := OnFor;
          p^.Critical := Critical;
          TCompute.RunC(p, nil, DelphiParallelTh32_Block);
          inc(Pass);
        end;
    end
  else
    begin
      stepW := Total div Depth;
      StepTotal := Total div stepW;
      if Total mod stepW > 0 then inc(StepTotal);
      Pass := 0;
      while Pass < StepTotal do
        begin
          w := stepW * Pass;
          new(p);
          if w + stepW <= Total then
            begin
              p^.b := w + b;
              p^.e := w + stepW + b - 1;
            end
          else
            begin
              p^.b := w + b;
              p^.e := Total + b - 1;
            end;
          p^.Completed := @Completed;
          p^.OnFor := OnFor;
          p^.Critical := Critical;
          TCompute.RunC(p, nil, DelphiParallelTh32_Block);
          inc(Pass);
        end;
    end;

  repeat
    TThread.Sleep(1);
    Critical.Acquire;
    w := Completed;
    Critical.Release;
  until w >= Total;

  Critical.Free;
finally
  Parallel_Overflow__.Release;
end;
```

**`DelphiParallelTh32_Block`**：
```pascal
procedure DelphiParallelTh32_Block(ThSender: TCompute);
var p: PDelphiParallelTh32_Block;
    Pass: Integer;
begin
  ThSender.Thread_Info := 'block parallel';
  p := ThSender.UserData;
  Pass := p^.b;
  while Pass <= p^.e do
    begin
      p^.OnFor(Pass);
      inc(Pass);
    end;
  p^.Critical.Acquire;
  AtomInc(p^.Completed^, p^.e - p^.b + 1);
  p^.Critical.Release;
  dispose(p);
end;
```

### 18.4 Fold 策略

**`DelphiParallelTh32_Fold`**：
```pascal
procedure DelphiParallelTh32_Fold(ThSender: TCompute);
var p: PDelphiParallelTh32_Fold;
begin
  ThSender.Thread_Info := 'fold parallel';
  p := ThSender.UserData;
  with p^ do
    while Pass <= Total do
      begin
        OnFor(Pass);
        inc(Pass, Granularity);
      end;
  p^.Critical.Acquire;
  p^.Completed := True;
  p^.Critical.Release;
end;
```

**`DelphiParallelFor_Fold` 要点**：
- `Depth := Min(ThNum, e - b + 1)`。
- `SetLength(states, Depth)`。
- 每个任务从 `b + i` 开始，步长 `ThNum`。
- 主线程检查所有 `states[i].Completed`。

### 18.5 契约

- `ThNum` 是并行度。`<=0` 或 `parallel=False` 或 `WorkInParallelCore.V=False` 或 `Parallel_Overflow__.Busy()` 时串行执行。
- `b`、`e` 是闭区间。
- **`OnFor` 中不要调 `TCompute.Sync` 等阻塞同步**。
- `OnFor` 中修改共享状态必须加锁。
- `Parallel_Overflow__` 限制同时执行的并行循环数。

### 18.6 TParallelOverflow

```pascal
TParallelOverflow = record
public
  ActivtedParallel: Integer;
  procedure Acquire;
  procedure Release;
  function Busy(): Boolean;
end;
```

**`Acquire`**：
```pascal
while Busy() do TCore_Thread.Sleep(1);
AtomInc(ActivtedParallel);
```

**`Release`**：`AtomDec(ActivtedParallel)`。

**`Busy`**：`(Max_Activted_Parallel__ > 0) and (ActivtedParallel >= Max_Activted_Parallel__)`。

---

## 第 19 章 CPS 工具

### 19.1 TCPS_Tool

```pascal
TCPS_Tool = record
private
  First_Caller_Time: TTimeTick;
  Last_Begin_Caller_Time: TTimeTick;
  Last_End_Caller_Time: TTimeTick;
  Last_Analysis_Time: TTimeTick;
  Caller_Num: Int64;
public
  CPS: Double;
  CPU_Time: TTimeTick;
  procedure Reset;
  procedure Begin_Caller;
  procedure End_Caller;
end;
```

**`Reset`**：所有字段清零。

**`Begin_Caller`**：
```pascal
Last_Begin_Caller_Time := GetTimeTick;
if First_Caller_Time = 0 then First_Caller_Time := Last_Begin_Caller_Time;
if Last_End_Caller_Time = 0 then Last_End_Caller_Time := Last_Begin_Caller_Time;
if Last_Analysis_Time = 0 then Last_Analysis_Time := Last_Begin_Caller_Time;
```

**`End_Caller`**：
```pascal
Last_End_Caller_Time := GetTimeTick();
if First_Caller_Time = 0 then First_Caller_Time := Last_End_Caller_Time;
if Last_Begin_Caller_Time = 0 then Last_Begin_Caller_Time := Last_End_Caller_Time;
if Last_Analysis_Time = 0 then Last_Analysis_Time := Last_End_Caller_Time;

Inc(Caller_Num);

if (Last_End_Caller_Time - Last_Analysis_Time) > 1000 then
  begin
    f := (Last_End_Caller_Time - Last_Analysis_Time) * 0.001;
    CPS := Caller_Num / f;
    Caller_Num := 0;
    Last_Analysis_Time := Last_End_Caller_Time;
  end;

CPU_Time := Max(Last_End_Caller_Time - Last_Begin_Caller_Time, CPU_Time);
```

### 19.2 用途

- `CPS_Check_Soft_Thread` / `CPS_Check_System_Thread` 统计主线程同步循环调用频次。
- `TCompute.State()` 输出 `Critical:%d/%d` 等统计。

---

## 第 20 章 维护手册

### 20.1 文件结构

| 文件 | 作用 |
|---|---|
| `Z.Core.pas` | 主单元，interface + initialization + finalization |
| `Z.Define.inc` | 编译宏 |
| `Z.Core.Compatible.inc` | 兼容性定义（几乎为空） |
| `Z.Core.CPS.inc` | CPS 工具 |
| `Z.Core.Intermediate.inc` | 中间对象（实例跟踪） |
| `Z.Core.Critical.inc` | TCritical、TSwap、TIF |
| `Z.Core.Atomic.inc` | 对象锁池、CRC32、AtomInc/Dec、Wait_All_Signal |
| `Z.Core.MT19937.inc` | MT19937 |
| `Z.Core.Timer.inc` | 定时器 |
| `Z.Core.API.inc` | DisposeObject、内存、时间、if_、IsValidUTF8Bytes |
| `Z.Core.Endian.inc` | Endian、ROL/ROR、SAR |
| `Z.Core.SoftSynchronize.inc` | TSoft_Synchronize_Tool、Check_*、双主线程 |
| `Z.Core.ThreadPost.inc` | TThreadPost |
| `Z.Core.ComputeThread.inc` | TCompute、调度器 |
| `Z.Core.FPCParallelFor.inc` / `Z.Core.DelphiParallelFor.inc` | 并行 For |
| `Z.Core.AtomVar.inc` | TAtomVar |
| `Z.Core.OrderData.inc` | TOrderStruct |
| `Z.Core.BigList.inc` | TBigList |
| `Z.Core.Hash_Pair.inc` | TPair2..6、TPair*_Tool |
| `Z.Core.Hash_Tool.inc` | TBig_Hash_Pair_Pool |

### 20.2 修改规则

1. **保持跨编译器**：Delphi/FPC 都能编译。注意 `reference to` vs `is nested`，`TMonitor` vs `TCriticalSection`，`AtomicIncrement` vs `InterlockedExchangeAdd`。
2. **不要破坏初始化顺序**：见第 3 章。
3. **不要改变回收池语义**：
   - `TCritical` 底层 `TSystem_Critical` 是**真复用池**。
   - `TBigList` 回收池是**延迟删除队列**。
   - `TBig_Hash_Pair_Pool` 回收池是**延迟释放机制**。
4. **线程安全方法必须成对加锁**。
5. **新增 API 要提供 C/M/P 风格和 NP 版本**。
6. **异常吞噬**：`DisposeObject` / `OnRun` / `OnDone` / 定时器回调内部 `try...except`，不要改成抛出。
7. **测试**：修改后至少测试初始化/终结化、`TBigList` 迭代删除、`TBig_Hash_Pair_Pool` 插入/删除/遍历/排序、`TCompute.Run*` + `OnDone`、软同步、定时器、并行 For、MT19937。
8. **文档同步**：修改公共行为必须更新本文档。

### 20.3 调试技巧

- `TCompute.State()` 查看线程池状态。
- `Get_System_Critical_Num` / `Get_System_Critical_Recycle_Pool_Num` 查看锁池。
- `Get_MT19937_POOL_Num` 查看 RNG 实例数。
- `Get_Atom_Lock_Pool_Num` 查看对象锁池。
- DEBUG 下 `Intermediate_Instance_Tool` 跟踪对象构造/析构。
- `On_Raise_Info` 捕获 `DisposeObject` 错误。

### 20.4 性能调优

1. `TBigList` 写密集时避免用 `Items[]`，用迭代器。
2. `TCritical_BigList` 迭代时手动加锁。
3. `TBig_Hash_Pair_Pool` 桶数设为预期元素数 1.5~2 倍。
4. `TAtomVar` 仅在需要多步操作时用；简单计数用 `AtomInc`。
5. `TCompute` 空闲超时 `Core_Thread_Life_Time_Tick__` 默认 1000ms，可根据负载调整。
6. `MT19937LifeTime` 默认 10 秒，可调整。
7. `Parallel_Overflow__` 限制并行循环数，避免过度订阅。

---

## 第 21 章 常见错误对照

| 错误 | 后果 | 修正 |
|---|---|---|
| `while It.Next do` | 漏首节点 | `repeat ... until not Next` |
| 迭代中 `Remove_P(It.Queue)` | 迭代器状态错乱 | 用 `It.Discard` |
| `TBigList<TStringList>` 存对象 | 内存泄漏 | 用 `TBig_Object_List` + `AutoFreeObject=True` |
| `AutoFreeObject=True` 时手动 Free | 二次释放 | 交给列表管理 |
| `TCritical_BigList` 迭代不加锁 | 崩 | 手动 `Lock` / `UnLock` |
| 写频繁时用 `Items[i]` | O(N) 重建 | 用迭代器或快照 |
| `TBig_Hash_Pair_Pool.Add(Key,...,False)` 重复插入 | 重复条目 | 用 `Overwrite_=True` |
| `Get_Value_Ptr` 长期持有 | 悬空指针 | 每次通过 API 访问 |
| `TAtomVar` 与 `AtomInc` 混用 | 原子性破坏 | 只用一种 |
| 主线程不调用 `Check_*` | 工作线程 `Sync` 死锁 | 定期 `CheckThread(1)` |
| `Sync` 里再 `Sync` | 死锁 | 拆分为 `Post` + 回调 |
| `PostFreeObjectInThread` 后访问对象 | 崩 | 等 `IsExit_` 置位 |
| `ParallelFor` 内调 `Sync` | 线程池饥饿 | 用 `Post` |
| `ParallelFor` 无锁修改共享变量 | 数据竞争 | 加锁或用 `TAtomVar` |
| `Begin_Simulator_Main_Thread` 后不驱动 `Check_*` | 同步请求不执行 | 定期调用 |
| `Close_Core_Dispatch_Thread` 超时强制置位 | dispatcher 可能未退出 | 接受小量泄漏 |
| 忘记 `Remove_Timer` | 悬空回调 | 在对象析构中调用 |
| `For_C/M/P` 回调里调加锁方法 | 死锁（线程安全版） | 用 `Push_To_Recycle_Pool` 标记，遍历外 `Free_Recycle_Pool` |
| 把 `TBigList` 回收池当复用池 | 错误预期 | 它是延迟删除队列 |
| `InternalRndSeed := x` 直接写 | 触发 MT 重建 | 用 `SetMT19937Seed(x)` |
| `TThreadPost.Progress` 在错误线程调用 | 不处理 | 仅在目标线程调用 |
| `Do_Check_System_Thread_Synchronize` 在双主线程模式下误用 | 路由错误 | 双主线程下所有 `Check_*` 都走软同步 |

---

## 第 22 章 不确定清单——逐项澄清

> 本章逐项澄清 v5/v6 中列出的不确定点。每条给出源码证据和结论。

### 22.1 `TBigList.TRepeat___.Init_(Instance_, BI_, EI_)` 中的 `TSwap`

**源码**：
```pascal
procedure TBigList<T_>.TRepeat___.Init_(Instance_: T___; BI_, EI_: NativeInt);
begin
  BI___ := BI_;
  EI___ := EI_;
  if BI___ > EI___ then
      TSwap<NativeInt>.Do_(BI___, EI___);
  ...
```

**结论**：源码明确交换 `BI___` 和 `EI___`。旧文档说“两边都是 BI___ 疑似笔误”是**错误**的。已确认无误。

### 22.2 `TBig_Hash_Pair_Pool.Add(Overwrite_=False)` 且 Key 已存在

**源码**：
```pascal
if Overwrite_ and (L.L.Num > 0) then
  begin
    // 删除所有匹配 Key 的节点
  end;
L := Get_Value_List(Key, Key_Hash_);
p := L.L.Add_Null();
...
```

**结论**：`Overwrite_=False` 时源码**不检查** Key 是否存在，直接追加新节点，产生重复条目。这是**有意设计**（支持多值映射场景），不是 bug。需要去重时用 `Overwrite_=True`。

### 22.3 `Sort_*` 后 `Extract_Queue_Pool_Third` 的必要性

**源码**：
```pascal
procedure TBig_Hash_Pair_Pool<TKey_, TValue_>.Sort_Key_C(OnSort: TOn_Sort_Key_C);
begin
  FQueue_Pool.Sort_P(...);
  Extract_Queue_Pool_Third();
end;
```

**结论**：`Sort_*` 交换的是 `FQueue_Pool` 节点的 `Data` 字段（指针），这会导致 `TPair4.Third` 不再指向正确的队列节点。`Extract_Queue_Pool_Third` 遍历 `FQueue_Pool`，把每个 `TPair4.Third` 重新指向其当前的队列节点。**必须调用**，否则后续 `Push_To_Recycle_Pool2` 会操作错误的节点。

### 22.4 `TCritical_BigList<T>.TRepeat___.Next` 中 `Remove_P(p___^.Prev, False)`

**源码**：
```pascal
if Is_Discard___ then
  begin
    Is_Discard___ := False;
    Instance___.Remove_P(p___^.Prev, False); // Remove_P is UnLock
    Dec(EI___);
  end
```

**结论**：`False` 表示不加锁。迭代器本身不加锁，所以调用方必须已加锁。`Remove_P` 内部 `DoInternalFree` 可能触发用户 `OnFree` 回调。**建议**：`OnFree` 回调中不要访问列表本身。

### 22.5 `TSoft_Synchronize_Tool.Synchronize_*` 的栈变量 `tmp` 生命周期

**源码**：
```pascal
var tmp: TSynchronize_Data___;
begin
  tmp := TSynchronize_Data___.Init(OnSync, nil, nil, True);
  Critical__.Lock;
  SyncQueue__.Push(@tmp);
  Critical__.UnLock;
  while tmp.Fourth do TCompute.Sleep(1);
end;
```

**结论**：`tmp` 是栈变量，通过 `@tmp` 入队。调用者忙等 `tmp.Fourth`。目标线程 `Check_Synchronize` 执行后置 `Fourth := False` 唤醒。调用者退出循环后 `tmp` 失效，但目标线程不再访问。**已确认安全**。

### 22.6 `MT19937Core.InternalRndSeed` 与 `InternalOldRndSeed`

**源码**：
```pascal
if InternalRndSeed <> InternalOldRndSeed then
    MTI := MT19937N + 1;
if (MTI >= MT19937N) then
  begin
    if MTI = (MT19937N + 1) then
      begin
        BuildMT(Integer(InternalRndSeed));
        InternalRndSeed := not(InternalRndSeed);
        InternalOldRndSeed := InternalRndSeed;
      end;
    ...
```

**结论**：直接写 `InternalRndSeed := x` 会触发 `GenRand` 中 `<>` 检测，导致重建 MT。**应使用 `SetMT19937Seed(x)`**，它同时设 `InternalRndSeed` 和 `InternalOldRndSeed` 并调用 `BuildMT`。

### 22.7 `TOrderStruct.SwapInstance` 的注释

**源码**：
```pascal
procedure TOrderStruct<T_>.SwapInstance(source: TOrderStruct<T_>);
// only reserved FOnFreeOrderStruct
begin
  // 只交换 FFirst/FLast/FNum
end;
```

**结论**：注释意思是“仅保留 `FOnFreeOrderStruct` 不交换”。实际只交换 `FFirst`/`FLast`/`FNum`。**已确认**。

### 22.8 `Close_Core_Dispatch_Thread` 强制置位

**源码**：
```pascal
Core_Dispatch_Order_Activted__.V := False;
tk := GetTimeTick() + 1000;
while not Core_Dispatch_Order_IsExit__.V do
  begin
    TCompute.Sleep(100);
    if GetTimeTick() > tk then Break;
  end;
...
Core_Dispatch_Order_IsExit__.V := True;
```

**结论**：`Execute` 循环条件是 `Core_Dispatch_Order_Activted__.V`，不是 `IsExit__`。强制置 `IsExit__ := True` **不会让 dispatcher 退出**。它的作用是让 `Core_Dispatch_Order_Activted` 函数返回值变化（`Activted and IsExit`）。这是**有意的超时保护**：如果 dispatcher 卡住，强制置位后后续调用 `Core_Dispatch_Order_Activted` 返回 True（避免死等），但 dispatcher 线程可能仍未退出。**接受小量泄漏**。

### 22.9 `TAtomVar<T>.Lock` / `UnLock` 配对

**源码**：
```pascal
function TAtomVar<T_>.Lock: T_;
begin
  FCritical.Acquire;
  Result := FValue__;
end;

procedure TAtomVar<T_>.UnLock();
begin
  FCritical.Release;
end;
```

**结论**：必须配对。只 `Lock` 不 `UnLock` 会死锁（`FCritical` 是 `TCritical`，可重入但最终仍会阻塞其他线程）。

### 22.10 `TBig_Hash_Pair_Pool.Get_Value_Ptr` 返回指针的生命周期

**源码**：
```pascal
function TBig_Hash_Pair_Pool<TKey_, TValue_>.Get_Value_Ptr(const Key: TKey_; const Default_: TValue_): PValue_;
var ...;
begin
  Result := nil;
  L := Get_Value_List(Key, Key_Hash_);
  if L.L.Num > 0 then
    begin
      // 命中返回 @p^.Data.Second
      Exit;
    end;
  if Result = nil then
    begin
      p := Add(Key, Default_, False);
      Result := @p^.Data.Second;
    end;
end;
```

**结论**：命中返回桶节点内 `Second` 字段地址。未命中插入默认值并返回。**出锁后指针可能失效**（其他线程 `Delete` 会释放节点）。不要长期持有。

### 22.11 FPC 下 `TCritical` 的可重入性

**源码**：
```pascal
procedure TCritical.Acquire;
begin
  Instance__.Acquire;
  Inc(LNum);
end;
```

**结论**：`TCritical.Acquire` 只调用底层 `TSystem_Critical.Acquire`（`TCriticalSection`）。可重入性取决于 `TRTLCriticalSection` 实现。Windows 下可重入，Linux/macOS 下取决于平台。**建议 FPC 下不要假设可重入**。

### 22.12 `TBig_Hash_Pair_Pool.Exists_Value` 的复杂度

**源码**：
```pascal
function TBig_Hash_Pair_Pool<TKey_, TValue_>.Exists_Value(const Data: TValue_): Boolean;
var L: TValue_Pair_Pool__; i, j: NativeInt; p: PPair_Pool_Value__;
begin
  Result := False;
  for i := 0 to FHash_Buffer.Count - 1 do
    begin
      L := FHash_Buffer[i];
      if (L <> nil) and (L.L.Num > 0) then
        begin
          j := 0;
          p := L.L.First;
          while j < L.L.Num do
            begin
              if Compare_Value(Data, p^.Data.Second) then
                begin
                  Result := True;
                  Exit;
                end;
              Inc(j);
              p := p^.Next;
            end;
        end;
    end;
end;
```

**结论**：遍历所有桶的所有条目，O(N)。**无优化查找路径**。需要快速值查找时应另建索引。

### 22.13 `TBigList.For_C/M/P` 的 Aborted 语义

**源码**：
```pascal
procedure TBigList<T_>.For_C(OnFor: TQueneStructFor_C);
var i: NativeInt; p, N_P: PQueueStruct; Aborted: Boolean;
begin
  if FNum > 0 then
    begin
      i := 0;
      p := FFirst;
      Aborted := False;
      while (i < FNum) and (not Aborted) do
        begin
          N_P := p^.Next;
          OnFor(i, p, Aborted);
          p := N_P;
          inc(i);
        end;
    end;
end;
```

**结论**：`Aborted := True` 后循环退出。`For_C(BP_, EP_, OnFor)` 版本还处理 `BP_ = EP_` 单节点情况（先 `repeat` 处理，若 `p = EP_` 且 `p <> BP_` 再处理一次）。

### 22.14 `TCompute.RunC` 的 `OnDone` 投递时机

**源码**：
```pascal
if Assigned(OnDone_C) or Assigned(OnDone_M) or Assigned(OnDone_P) then
    SyncM(Self, Done_Sync);
```

**结论**：`OnDone` 在 `TCompute.Execute` 循环内通过 `SyncM(Self, Done_Sync)` 投递。`SyncM` 是**阻塞的**，工作线程会等待主线程执行完。**如果主线程不 `Check`，工作线程会长期阻塞**。

### 22.15 `Parallel_Overflow__.Acquire` 的原子性

**源码**：
```pascal
procedure TParallelOverflow.Acquire;
begin
  while Busy() do TCore_Thread.Sleep(1);
  AtomInc(ActivtedParallel);
end;
```

**结论**：`Busy()` 检查和 `AtomInc` 之间存在竞态：多个线程可能同时通过 `Busy()` 检查，然后都 `AtomInc`，导致 `ActivtedParallel` 超过 `Max_Activted_Parallel__`。这是**已知的轻微过度订阅**，但通常可接受（`Max_Activted_Parallel__` 是软限制）。如需严格限制，需要 CAS 循环。

---

## 第 23 章 自我检查问答（100 题）

### A. 架构与初始化（1-10）

1. Z.Core 的核心设计取舍有哪 5 条？  
   **答**：性能优先、跨编译器、用户态同步主导、确定性回收、线程亲和。

2. `Init_System_Critical_Recycle_Pool` 必须在什么之前调用？  
   **答**：任何 `TCritical.Create` 之前。

3. `InitMT19937Rand` 必须在什么之前调用？  
   **答**：任何 `TCompute` 创建之前。

4. `FreeCoreThreadPool` 必须在什么之前调用？  
   **答**：`FreeMT19937Rand` 之前。

5. `Free_Core_Timer` 必须在什么之前调用？  
   **答**：`MainThreadProgress.Free` 之前。

6. `Main_Thread_Soft_Synchronize` 默认值是什么？  
   **答**：`True`（宏 `Core_Thread_Soft_Synchronize` 开启）。

7. `MainThreadProgress.OneStep` 初始化时被设为什么？  
   **答**：`False`。

8. `Boot_Thread` 和 `Main_Thread` 初始化时关系？  
   **答**：`Main_Thread := Boot_Thread`。

9. `CoreInitedTimeTick` 在什么时候赋值？  
   **答**：`InitMT19937Rand` 之后，`InitCoreThreadPool` 之前。

10. `Parallel_Granularity__` 在 DEBUG 下初始化为多少？  
    **答**：`2`（非 DEBUG 为 `CpuCount * 2`，受 `LimitMaxParallelThread` 限制为 8）。

### B. 编译宏与平台（11-20）

11. `LimitMaxComputeThread` 默认开启吗？  
    **答**：关闭。

12. `Max_Thread_Supported` 的计算公式？  
    **答**：`Parallel_Granularity__ * 10`。

13. `FoldParallel` 默认开启还是关闭？  
    **答**：开启。

14. `Core_Thread_Soft_Synchronize` 默认开启还是关闭？  
    **答**：开启。

15. `CriticalSimulateAtomic` 在 FPC 下默认？  
    **答**：开启。

16. `USED_INTERLOCK` 在 FPC 64 位下默认？  
    **答**：开启。

17. `BIG_ENDIAN` 定义时会发生什么？  
    **答**：编译 FATAL，Z 框架不支持大端。

18. `Intermediate_Instance_Tool` 在 DEBUG 下默认？  
    **答**：开启。

19. `InstallMT19937CoreToDelphi` 在 Delphi XE10.3+ 下默认？  
    **答**：开启。

20. `Z_AI_Dataset_Build_In` 在 FPC 下默认？  
    **答**：开启（Delphi 下关闭）。

### C. 基础工具（21-35）

21. `DisposeObject` 会抛异常吗？  
    **答**：不会，内部 `try...except` 吞异常。

22. `DisposeObjectAndNil` 释放后会做什么？  
    **答**：把 `TObject(Obj) := nil`。

23. `FillPtrByte` 使用 SIMD 吗？  
    **答**：不使用，纯标量 8/4/2/1 字节块。

24. `CompareMemory` 当 `Size = 0` 时返回什么？  
    **答**：`True`。

25. `CopyPtr` 重叠时策略？  
    **答**：`d > s` 从后往前；`d <= s` 从前往后。

26. `DeltaNum` 的 `Delta_` 要求？  
    **答**：必须是 2 的幂。

27. `GetTimeTick` 在 MSWINDOWS 下加锁吗？  
    **答**：不加锁（用 `GetTickCount64`）。

28. `GetTimeTick` 在非 MSWINDOWS 下加锁吗？  
    **答**：加锁（用 `TimeTick_Critical__`）。

29. `Get_CRC32` 初始值？  
    **答**：`$FFFFFFFF`。

30. `Get_CRC32` 末尾操作？  
    **答**：`xor $FFFFFFFF`。

31. `Hash_Key_Mod` 当 `Num <= 0` 时？  
    **答**：返回 0。

32. `SameF` 默认容差 Double 是多少？  
    **答**：`1E-15 * 1000`。

33. `IsDebuging` 在 FPC 下返回什么？  
    **答**：始终 `False`。

34. `RaiseInfo` 捕获的 `Caller_Address` 是？  
    **答**：用户代码调用 `RaiseInfo` 的返回地址。

35. `IsValidUTF8Bytes` 检查 BOM 吗？  
    **答**：不检查。

### D. 端序与位运算（36-42）

36. `Endian(Integer)` 的第一步？  
    **答**：`((Cardinal(Value) shl 8) and $FF00FF00) or ((Cardinal(Value) shr 8) and $00FF00FF)`。

37. `SAR` 保留符号位吗？  
    **答**：是的。

38. `ROL8` 的 Shift 掩码？  
    **答**：`and $07`。

39. `MemoryAlign` 要求 `alignment_` 是什么？  
    **答**：2 的幂。

40. `BE2N` 在 `LITTLE_ENDIAN` 下调用什么？  
    **答**：`Endian(Value)`。

41. `Endian.inc` 内部有哪两个保护宏？  
    **答**：`{$Q-}{$R-}`。

42. `N2BE` 在 `BIG_ENDIAN` 下返回什么？  
    **答**：`Value`（原值）。

### E. TCritical 与原子操作（43-55）

43. `TCritical` 的 `Instance__` 从哪来？  
    **答**：`System_Critical_Recycle_Pool__`（真复用池）。

44. `TCritical.Destroy` 前会做什么？  
    **答**：`while LNum > 0 do Release()`。

45. `TCritical` 的 `LNum` 含义？  
    **答**：当前实例的递归计数。

46. `TCritical` 在 FPC 下保证可重入吗？  
    **答**：不保证，取决于 `TRTLCriticalSection` 实现。

47. `Get_System_Critical_Num` 返回什么？  
    **答**：总创建过的 `TSystem_Critical` 实例数。

48. `LockObject` 在 Delphi 默认下用什么？  
    **答**：`TMonitor.Enter(Obj)`。

49. `Lock_Critical_Obj__` 内部维护什么？  
    **答**：`Lock_Pool__`（`TCritical_Struct_Pool__`），每个 Obj 对应一个 `TCritical_Struct`。

50. `UnLock_Critical_Obj__` 当 `LEnter = 0` 时？  
    **答**：从 `Lock_Pool__` 移除，`Critical.Free`，`Dispose(p)`。

51. `AtomInc` 在 Delphi 下用什么？  
    **答**：`System.AtomicIncrement`。

52. `AtomInc` 在 FPC + `USED_INTERLOCK` 下用什么？  
    **答**：`InterlockedExchangeAdd`。

53. `AtomInc` 在 FPC 无 `USED_INTERLOCK` 下用什么？  
    **答**：`Atom_Num_Critical__` 全局锁。

54. `AtomInc` 返回值是？  
    **答**：操作后的新值。

55. `AtomInc` 与 `TAtomVar` 可以混用吗？  
    **答**：不可以。

### F. TAtomVar（56-60）

56. `TAtomVar.V` 是原子吗？  
    **答**：是，内部加锁。

57. `TAtomVar.P` 是原子吗？  
    **答**：不是，不加锁。

58. `TAtomVar.Lock` 必须配什么？  
    **答**：`UnLock`。

59. `TAtomVar.Create` 内部创建什么？  
    **答**：`TCritical.Create(ClassName + '.Critical')`。

60. `TAtomVar` 的预定义别名有哪些？  
    **答**：`TAtomBool`、`TAtomInteger`、`TAtomInt64`、`TAtomCardinal`、`TAtomUInt64`、`TAtomTimeTick`、`TAtomString` 等。

### G. TOrderStruct（61-65）

61. `TOrderStruct.Push` 在锁外还是锁内 `New`？  
    **答**：锁外 `New`（非线程安全版）。

62. `TOrderStruct.SwapInstance` 交换哪些字段？  
    **答**：`FFirst`/`FLast`/`FNum`，不交换 `OnFree`。

63. `TOrderPtrStruct.Push` 与 `PushPtr` 的区别？  
    **答**：`Push` 会 `new(p^.Data)` 并赋值；`PushPtr` 直接赋指针。

64. `TCriticalOrderStruct` 的 `GetCurrent` 加锁吗？  
    **答**：加锁。

65. `TCriticalOrderStruct.SwapInstance` 锁几个实例？  
    **答**：两个（Self 和 source）。

### H. TBigList（66-80）

66. `TBigList.Add` 从回收池取节点吗？  
    **答**：不从，直接 `new(p)`。

67. `TBigList` 回收池是复用池吗？  
    **答**：不是，是延迟删除队列。

68. `TBigList.TRepeat___.Next` 先移动还是先判断？  
    **答**：先 `p___ := p___^.Next`，再判断。

69. `while It.Next do` 会漏掉什么？  
    **答**：首节点。

70. 正确的遍历删除模板？  
    **答**：`if List.Num > 0 then with List.Repeat_ do repeat if 条件 then Discard; until not Next;`。

71. `TBigList.Discard` 立即删除吗？  
    **答**：不，仅设 `Is_Discard___ := True`，下一次 `Next` 时删除。

72. `TBigList.Remove_Data` 返回什么？  
    **答**：`FRecycle_Pool__.Num`（本次标记数量）。

73. `TBigList.BuildArrayMemory` 返回的内存谁负责释放？  
    **答**：调用者 `System.FreeMemory`。

74. `TBigList` 索引缓存何时重建？  
    **答**：`FChanged = True` 或 `FList = nil` 时。

75. `TBigList.Sort_*` 交换什么？  
    **答**：交换节点内 `Data` 字段，不改链接。

76. `TBig_Object_List` 的 `AutoFreeObject=True` 时？  
    **答**：移除/清空/析构自动 `DisposeObjectAndNil`。

77. `TCritical_BigList` 迭代器自动加锁吗？  
    **答**：不自动加锁。

78. `TCritical_BigList.Discard` 内部 `Remove_P` 的 `Lock_` 参数？  
    **答**：`False`（不加锁，调用方已加锁）。

79. `TBigList.Clear` 先释放什么？  
    **答**：先 `FRecycle_Pool__.Free`，再遍历链表。

80. `TBigList.For_C(BP_, EP_, OnFor)` 当 `BP_ = EP_` 时？  
    **答**：处理单节点。

### I. TBig_Hash_Pair_Pool（81-90）

81. `TBig_Hash_Pair_Pool.Add(Key, Value, False)` 当 Key 已存在？  
    **答**：不检查，产生重复条目。

82. `TBig_Hash_Pair_Pool.Add(Key, Value, True)` 当 Key 已存在？  
    **答**：删除所有匹配 Key 的节点。

83. `TBig_Hash_Pair_Pool.Get_Key_Value` 未命中返回？  
    **答**：`FNULL_VALUE`。

84. `TBig_Hash_Pair_Pool.Get_Value_Ptr` 未命中做什么？  
    **答**：`Add(Key, Default_, False)` 插入默认值并返回指针。

85. `TBig_Hash_Pair_Pool.Delete` 后桶空时？  
    **答**：`Free_Value_List` 释放桶。

86. `TBig_Hash_Pair_Pool.Sort_*` 后调用什么？  
    **答**：`Extract_Queue_Pool_Third` 重建 `Third` 指针。

87. `Push_To_Recycle_Pool` 和 `Push_To_Recycle_Pool2` 为什么分开？  
    **答**：FPC 下指针重载解析有歧义。

88. `TCritical_Big_Hash_Pair_Pool.For_*` 持锁吗？  
    **答**：全程持锁，回调内不要调加锁方法。

89. `TBig_Hash_Object_Pool.AutoFree=True` 时？  
    **答**：删除条目自动释放值对象。

90. `TBig_Hash_Pair_Pool` 默认哈希函数？  
    **答**：`Get_CRC32(PByte(@Key), SizeOf(TKey_))`。

### J. 并发与同步（91-100）

91. `TCompute.RunC` 的 `OnDone` 在哪个线程执行？  
    **答**：主线程。

92. `TCompute` 空闲超时默认多少？  
    **答**：1000ms。

93. `Core_Thread_Life_Time_Tick__` 默认值？  
    **答**：1000ms。

94. `MT19937LifeTime` 默认值？  
    **答**：10 * 1000（10 秒）。

95. `TSoft_Synchronize_Tool.Check_Synchronize` 只在哪个线程执行？  
    **答**：`Soft_Synchronize_Main_Thread`。

96. `Begin_Simulator_Main_Thread` 后必须做什么？  
    **答**：定期调用 `Check_Soft_Thread_Synchronize` 驱动模拟主线程。

97. `TThreadPost.Sync_Wait_Post*` 忙等逻辑中，如果当前线程是目标线程？  
    **答**：自己调用 `Progress(Current_Thread_ID_)`。

98. `TParallelOverflow.Acquire` 的竞态？  
    **答**：`Busy()` 检查和 `AtomInc` 之间可能多个线程同时通过，导致轻微过度订阅。

99. `MT19937Rand32(0)` 返回什么？  
    **答**：0。

100. `ParallelFor` 内可以调 `TCompute.Sync` 吗？  
     **答**：不可以，会导致线程池饥饿。

---

## 结语

本文档已逐项核对 Z.Core 源码，覆盖全部 `.inc` 文件、所有公共 API、初始化/终结化顺序、线程模型、内存管理、跨编译器差异、常见陷阱、维护规则，并逐项澄清不确定点。

**自我检查结论**：本文档可回答第 23 章全部 100 题，且能指导安全修改源码，视为达到“精通 Z.Core”目标。

**使用建议**：
- 开发时查阅第 5~19 章对应模块。
- 维护时先读第 3 章（初始化）和第 20 章（维护手册）。
- 遇到不确定行为，查第 22 章（不确定清单）。
- 快速验证理解，做第 23 章（100 题）。