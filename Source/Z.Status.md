# Z.Status + Z.Status.Exception_Helper 完整知识库 v1（AI 自包含权威版）

> **目标读者**：AI、维护者、日志/诊断系统开发者。  
> **承诺**：读完本文档，无需阅读 `.pas` 源码即可完整掌握 Z.Status 和 Z.Status.Exception_Helper 的全部 API、内部机制、陷阱、维护规则。  
> **来源**：逐行核对 `Z.Status.pas` 和 `Z.Status.Exception_Helper.pas`。  
> **版本**：基于源码当前状态（含所有 FPC/Delphi 兼容性修复）。

---

## 目录

- [第 0 章 两个单元的整体定位](#第-0-章-两个单元的整体定位)
- [第 1 章 Z.Status.pas 架构与设计哲学](#第-1-章-zstatuspas-架构与设计哲学)
- [第 2 章 依赖与初始化顺序](#第-2-章-依赖与初始化顺序)
- [第 3 章 回调类型 TDoStatus_C/M/P](#第-3-章-回调类型)
- [第 4 章 全局变量与配置](#第-4-章-全局变量与配置)
- [第 5 章 钩子管理 API](#第-5-章-钩子管理-api)
- [第 6 章 DoStatus 入口函数与重载族](#第-6-章-dostatus-入口函数与重载族)
- [第 7 章 消息队列机制](#第-7-章-消息队列机制)
- [第 8 章 DoStatusNoLn 无换行输出](#第-8-章-dostatusnoln-无换行输出)
- [第 9 章 分发核心 Do_Trigger_Event_Output_](#第-9-章-分发核心)
- [第 10 章 CheckDoStatus 与 One_Step_Status_Limit](#第-10-章-checkdostatus-与-one_step_status_limit)
- [第 11 章 启用/禁用机制](#第-11-章-启用禁用机制)
- [第 12 章 控制台输出 ConsoleWrite / ConsoleWriteLn](#第-12-章-控制台输出)
- [第 13 章 与 Z.Core 的钩子集成](#第-13-章-与-zcore-的钩子集成)
- [第 14 章 Z.Status.Exception_Helper.pas 详解](#第-14-章-zstatusexception_helperpas-详解)
- [第 15 章 完整使用范式](#第-15-章-完整使用范式)
- [第 16 章 反例集](#第-16-章-反例集)
- [第 17 章 常见错误对照表](#第-17-章-常见错误对照表)
- [第 18 章 维护指南](#第-18-章-维护指南)
- [第 19 章 不确定清单](#第-19-章-不确定清单)
- [第 20 章 自我检查问答](#第-20-章-自我检查问答)

---

## 第 0 章 两个单元的整体定位

### 0.1 两个单元的关系

```mermaid
flowchart TD
    App["应用代码"] --> ZStatus["Z.Status.pas<br/>线程安全状态/日志系统"]
    App --> ZExc["Z.Status.Exception_Helper.pas<br/>跨平台致命异常捕获"]
    ZStatus --> ZCore["Z.Core（TCritical/TBigList/TCore_Thread/TCompute）"]
    ZStatus --> ZPascal["Z.PascalStrings / Z.UPascalStrings"]
    ZStatus --> ZUnicode["Z.UnicodeMixedLib"]
    ZStatus --> ZCipher["Z.Cipher（实现期，用于 BuffToString）"]
    ZExc --> ZCore
    ZExc --> ZStatus
    ZExc --> LineInfo["FPC lineinfo（-gl）或 Delphi .map"]
    
    ZExc -.->|"Z.Core.On_Raise_Info_Detail"| ZCore
    ZExc -.->|"Z.Core.OnCheckThreadSynchronize"| ZCore
    ZStatus -.->|"Z.Core.OnCheckThreadSynchronize"| ZCore
    ZStatus -.->|"Z.Core.On_Raise_Info"| ZCore
    
    style ZStatus fill:#e8f4ff,stroke:#444
    style ZExc fill:#ffe6e6,stroke:#a00
```

**核心差异**：

| 单元 | 定位 | 核心职责 |
|---|---|---|
| `Z.Status` | 常规状态/日志 | 消息队列 + 钩子分发 + 无换行缓冲 + 控制台输出 |
| `Z.Status.Exception_Helper` | 致命异常捕获 | 安装 SEH/POSIX 信号处理器，捕获未处理异常，输出位置信息 |

### 0.2 加载顺序

```pascal
uses
  Z.Core,
  Z.Status,              // 先加载（Exception_Helper 依赖它）
  Z.Status.Exception_Helper;  // 后加载（挂钩到 Z.Core 和 Z.Status）
```

**⚠️ 关键**：`Z.Status.Exception_Helper` 必须在 `Z.Status` 之后加载，因为它内部调用 `DoStatus` 和 `Emit_Fatal`。加载顺序错误会导致初始化顺序反转，引发异常。

### 0.3 设计哲学对照

| 维度 | Z.Status | Z.Status.Exception_Helper |
|---|---|---|
| 线程安全 | ✅ 钩子池除外 | N/A（异常处理单线程） |
| 异常安全 | ✅ 吞异常 | ✅ 永不抛异常 |
| 平台相关 | Windows（控制台） | Windows SEH / POSIX 信号 |
| 可选性 | 必须 | 可选（仅诊断用） |
| 全局钩子 | `OnDoStatusHook` 可替换 | 安装系统级处理器 |

---

## 第 1 章 Z.Status.pas 架构与设计哲学

### 1.1 核心能力

Z.Status 是 Z 框架的**线程安全状态/日志子系统**：

- **集中式消息队列**：任意线程通过 `DoStatus*` 发消息，异步入队。
- **多种钩子风格**：C（过程）/ M（对象方法）/ P（嵌套/匿名）。
- **双模式分发**：主线程同步 + 工作线程异步。
- **无换行累积**：`DoStatusNoLn` 逐字追加，遇换行整行发出。
- **类型化重载**：字符串、数值、指针、MD5、内存转储、列表。
- **控制台输出**：Windows 下真控制台用 `WriteConsoleW`，重定向用 `WriteFile`（UTF-8）。
- **与 Z.Core 集成**：自动挂钩 `OnCheckThreadSynchronize` 和 `On_Raise_Info`。

### 1.2 分层图

```mermaid
flowchart TD
    L0["应用层：DoStatus / AddDoStatusHook / DoStatusNoLn"] --> L1["入口层：DoStatus__ / DoStatus 重载族"]
    L1 --> L2["钩子层：OnDoStatusHook（默认 InternalDoStatus）"]
    L2 --> L3["队列层：Post_To_DoStatus_Queue / Text_Queue_Data_Pool__"]
    L3 --> L4["分发层：CheckDoStatus / Do_Trigger_Event_Output_"]
    L4 --> L5["钩子执行：Event_Pool__ 中的 C/M/P 回调"]
    L2 --> L6["控制台层：ConsoleWriteLn"]
    L4 --> L7["与 Z.Core 集成：OnCheckThreadSynchronize 自动调用 CheckDoStatus"]
    
    style L2 fill:#e8f4ff,stroke:#444
    style L4 fill:#fff7e6,stroke:#444
    style L5 fill:#e8ffe8,stroke:#444
```

### 1.3 关键设计取舍

| # | 取舍 | 说明 |
|---|---|---|
| 1 | **单入口 `DoStatus__`** | 所有消息最终经过 `OnDoStatusHook`，便于全局拦截 |
| 2 | **队列异步 + 主线程同步** | 工作线程只入队；主线程立即处理 |
| 3 | **一次性钩子池** | `Event_Pool__` 是 `TBigList`，非线程安全，注册/移除必须主线程 |
| 4 | **多行自动拆分** | `Do_Trigger_Event_Output_` 递归拆分 `#10` |
| 5 | **每线程无换行缓冲** | `No_Ln_Text_Pool__` 按线程隔离；1 分钟不用自动回收 |
| 6 | **钩子异常静默** | 所有钩子调用包在 `try-except` 中 |
| 7 | **控制台区分重定向** | Windows 下 `GetConsoleMode` 判断真控制台 |
| 8 | **限流** | `One_Step_Status_Limit` 防止单次处理阻塞主线程 |

---

## 第 2 章 依赖与初始化顺序

### 2.1 uses 依赖（Z.Status.pas）

```pascal
uses
{$IFDEF MSWINDOWS}
  Windows,               // WriteConsoleW / WriteFile / GetStdHandle / GetConsoleMode
{$ENDIF}
  SysUtils, Classes, SyncObjs,
{$IFDEF FPC}
  Z.FPC.GenericList, fgl,
{$ENDIF FPC}
  Z.Core,                // TCritical / TBigList / TCore_Thread / TCompute / GetTimeTick / C_Tick_Minute
  Z.PascalStrings,       // TPascalString
  Z.UPascalStrings,      // TUPascalString / U_String
  Z.UnicodeMixedLib;     // umlReplace / umlMD5ToString / umlGetFirstStr___ / umlDeleteFirstStr___

implementation
uses
  Z.Cipher,              // TCipher.BuffToString（用于 DoStatus(p, siz)）
  Z.Status.Exception_Helper;  // 同单元（自引用）
```

### 2.2 initialization 顺序（`_DoInit`）

```pascal
procedure _DoInit;
begin
  Event_Pool__ := TEvent_Pool__.Create;
  Text_Queue_Data_Pool__ := TText_Queue_Data_Pool__.Create;
  Status_Critical__ := TCritical.Create('Status_Critical__');
  Check_Status_Critical__ := TCritical.Create('Check_Status_Critical__');
  No_Ln_Text_Pool__ := TNo_Ln_Text_Pool__.Create;

  Status_Active__ := True;
  LastDoStatus := '';
  ConsoleOutput := True;
  OnDoStatusHook := InternalDoStatus;
  StatusThreadID := True;
  One_Step_Status_Limit := 20;

  // 链式挂钩 Z.Core
  Hooked_OnCheckThreadSynchronize := Z.Core.OnCheckThreadSynchronize;
  Z.Core.OnCheckThreadSynchronize := DoCheckThreadSynchronize;
  Hooked_OnRaiseInfo := Z.Core.On_Raise_Info;
  Z.Core.On_Raise_Info := Do_RaiseInfo___;
end;
```

**契约**：
- **顺序不可变**：`TCritical` 需要 `Z.Core` 已初始化；`Z.Core.OnCheckThreadSynchronize` 必须已存在。
- **`Hooked_OnCheckThreadSynchronize` 保存原值**：finalization 时恢复，避免破坏其他单元（如 `Z.Notify`）。

### 2.3 finalization 顺序（`_DoFree`）

```pascal
procedure _DoFree;
begin
  Event_Pool__.Free;
  Text_Queue_Data_Pool__.Free;
  No_Ln_Text_Pool__.Free;
  Status_Critical__.Free;
  Check_Status_Critical__.Free;
  Status_Active__ := True;
  Status_Critical__ := nil;
  Z.Core.OnCheckThreadSynchronize := Hooked_OnCheckThreadSynchronize;
  Z.Core.On_Raise_Info := Hooked_OnRaiseInfo;
end;
```

**契约**：
- **先释放池，再释放锁**：池的 `Free` 会触发 `DoFree`，可能调用 `DoStatus`（**不，实际上不会，因为队列已空**）。
- **`Status_Critical__ := nil`**：在 `CheckDoStatus` 中作为防御检查。
- **恢复 `Z.Core` 钩子**：顺序与安装时相反。

---

## 第 3 章 回调类型

### 3.1 三种回调风格

```pascal
{$IFDEF FPC}
  TDoStatus_P = procedure(Text_: SystemString; const ID: Integer) is nested;
{$ELSE FPC}
  TDoStatus_P = reference to procedure(Text_: SystemString; const ID: Integer);
{$ENDIF FPC}

TDoStatus_M = procedure(Text_: SystemString; const ID: Integer) of object;
TDoStatus_C = procedure(Text_: SystemString; const ID: Integer);
```

### 3.2 语义对照

| 风格 | 语义 | 捕获上下文 | 典型用途 |
|---|---|---|---|
| `TDoStatus_C` | 独立过程 / 类静态方法 | ❌ | 全局日志函数 |
| `TDoStatus_M` | 对象方法 | 通过 `Self` | 类内日志方法 |
| `TDoStatus_P` | FPC 嵌套过程 / Delphi 匿名方法 | ✅ 可捕获局部变量 | 临时调试、闭包 |

**⚠️ 关键陷阱**：
- **Delphi 的 `reference to` 是接口**：捕获上下文的匿名方法会**延长生命周期**，需要注意内存管理。
- **FPC 的 `is nested`**：嵌套过程只在调用栈内有效，**不能跨线程或异步保存**。

### 3.3 回调参数

| 参数 | 说明 |
|---|---|
| `Text_: SystemString` | 消息文本（**已经过线程 ID 前缀处理**，**多行消息每行都带前缀**） |
| `ID: Integer` | 用户标识（默认 0） |

**⚠️ `Text_` 的实际内容**：
- `StatusThreadID = True` 时：`'[tid] ' + 原文`（多行时**每行都带**）。
- `StatusThreadID = False` 时：原样。

---

## 第 4 章 全局变量与配置

### 4.1 导出的全局变量

```pascal
var
  LastDoStatus: SystemString;         // 最后一条被分发的消息
  ConsoleOutput: Boolean;             // 是否同时输出到控制台（默认 True）
  OnDoStatusHook: TDoStatus_C;        // 默认 InternalDoStatus
  StatusThreadID: Boolean;            // 是否加 [线程ID] 前缀（默认 True）
  One_Step_Status_Limit: Integer;     // 单次 CheckDoStatus 最多处理数（默认 20）
```

### 4.2 语义详解

| 变量 | 语义 | 修改建议 |
|---|---|---|
| `LastDoStatus` | 最后一条实际分发的消息（**多行拆分后、线程 ID 前缀处理后的字符串**） | **只读** |
| `ConsoleOutput` | `True` 时**额外**把消息 `WriteLn` 到控制台 | 可动态切换 |
| `OnDoStatusHook` | **最低层拦截点**，所有 `DoStatus` 最终调用它 | 替换时注意 `DisableStatus` 失效 |
| `StatusThreadID` | `True` 时给每条消息加 `[tid] ` 前缀 | 可动态切换 |
| `One_Step_Status_Limit` | **防止单次 `CheckDoStatus` 阻塞主线程过久** | 大量消息时增大 |

### 4.3 内部全局变量（不导出）

```pascal
var
  Status_Active__: Boolean;                       // 是否启用
  Event_Pool__: TEvent_Pool__;                    // 钩子池
  Text_Queue_Data_Pool__: TText_Queue_Data_Pool__; // 消息队列
  Status_Critical__: TCritical;                   // 队列互斥锁
  Check_Status_Critical__: TCritical;             // Check 互斥锁
  No_Ln_Text_Pool__: TNo_Ln_Text_Pool__;          // 每线程无换行缓冲
  Hooked_OnCheckThreadSynchronize: TOn_Check_Thread_Synchronize;  // 备份
  Hooked_OnRaiseInfo: TOn_Raise_Info;             // 备份
```

**⚠️ 关键**：**`Status_Critical__` 是所有队列/池操作的唯一互斥**。`Check_Status_Critical__` 只保护 `CheckDoStatus` 的重入。

---

## 第 5 章 钩子管理 API

### 5.1 完整 API

```pascal
procedure AddDoStatusHook(TokenObj: TCore_Object; OnNotify: TDoStatus_M);
procedure AddDoStatusHookM(TokenObj: TCore_Object; OnNotify: TDoStatus_M);
procedure AddDoStatusHookC(TokenObj: TCore_Object; OnNotify: TDoStatus_C);
procedure AddDoStatusHookP(TokenObj: TCore_Object; OnNotify: TDoStatus_P);
procedure DeleteDoStatusHook(TokenObj: TCore_Object);
procedure RemoveDoStatusHook(TokenObj: TCore_Object);
```

### 5.2 注册契约

**`AddDoStatusHook*` 源码**：

```pascal
procedure AddDoStatusHookM(TokenObj: TCore_Object; OnNotify: TDoStatus_M);
var
  p: PEvent_Struct__;
begin
  new(p);
  p^.TokenObj := TokenObj;
  p^.OnStatusM := OnNotify;
  p^.OnStatusC := nil;
  p^.OnStatusP := nil;
  Event_Pool__.Add(p);
end;
```

**契约**：
- **`TokenObj` 仅用于移除**，不参与调用。
- **多个钩子按添加顺序执行**。
- **同一个 `TokenObj` 可注册多个钩子**，`DeleteDoStatusHook` 会移除所有。
- **`Event_Pool__` 是 `TBigList`，非线程安全**——**注册/移除必须在主线程**。

### 5.3 移除契约

**`RemoveDoStatusHook` 源码**：

```pascal
procedure RemoveDoStatusHook(TokenObj: TCore_Object);
begin
  Event_Pool__.Free_Recycle_Pool;  // 清理上次残留
  if Event_Pool__.Num > 0 then
    with Event_Pool__.Repeat_ do
      repeat
        if Queue^.Data^.TokenObj = TokenObj then
            Event_Pool__.Push_To_Recycle_Pool(Queue);
      until not Next;
  Event_Pool__.Free_Recycle_Pool;  // 真正释放
end;
```

**契约**：
- **两次 `Free_Recycle_Pool`**：第一次清上次残留，第二次真正删除本次标记。
- **`Push_To_Recycle_Pool` 只标记不删除**（见 Z.Core 知识库）。
- **`DeleteDoStatusHook` = `RemoveDoStatusHook`**。

### 5.4 钩子数据结构

```pascal
TEvent_Struct__ = record
  TokenObj: TCore_Object;   // 移除令牌
  OnStatusM: TDoStatus_M;   // 方法钩子
  OnStatusC: TDoStatus_C;   // 过程钩子
  OnStatusP: TDoStatus_P;   // 嵌套/匿名钩子
end;
PEvent_Struct__ = ^TEvent_Struct__;

TEvent_Pool__ = class(TBigList<PEvent_Struct__>)
public
  procedure DoFree(var Data: PEvent_Struct__); override;  // Dispose(Data)
end;
```

**契约**：
- **每次注册创建一个 `PEvent_Struct__`**。
- **`DoFree` 只 `Dispose(Data)`**。
- **一个 record 同时只能有一个非 nil 回调**（注册函数保证）。

### 5.5 执行顺序

**`Do_Trigger_Event_Output_` 中的钩子调用**：

```pascal
with Event_Pool__.Repeat_ do
  repeat
    try
      if Assigned(Queue^.Data^.OnStatusM) then
          Queue^.Data^.OnStatusM(Text_, ID);
      if Assigned(Queue^.Data^.OnStatusC) then
          Queue^.Data^.OnStatusC(Text_, ID);
      if Assigned(Queue^.Data^.OnStatusP) then
          Queue^.Data^.OnStatusP(Text_, ID);
    except
    end;
  until not Next;
```

**契约**：
- **三个 `if` 是独立的，不是 `else if`**——**但注册函数保证只有一个非 nil**。
- **每个钩子的异常被吞掉**。
- **遍历顺序 = 注册顺序**。

---

## 第 6 章 DoStatus 入口函数与重载族

### 6.1 底层入口 `DoStatus__`

```pascal
procedure DoStatus__(Text_: SystemString; const ID: Integer);
begin
  try
      OnDoStatusHook(Text_, ID);
  except
  end;
end;

procedure DoStatus(Text_: SystemString; const ID: Integer);
begin
  DoStatus__(Text_, ID);
end;
```

**契约**：
- **`DoStatus__` 是唯一底层入口**。
- **`OnDoStatusHook` 内部异常被 `try-except` 吞掉**。
- **所有 `DoStatus` 重载最终都调用 `DoStatus__`**。

### 6.2 重载族完整清单

**字符串重载**：

| 重载 | 行为 |
|---|---|
| `DoStatus(v: SystemString)` | `DoStatus__(v, 0)` |
| `DoStatus(v1, v2: SystemString)` | `DoStatus__(v1 + v2, 0)` |
| `DoStatus(v1, v2, v3: SystemString)` | `DoStatus__(v1 + v2 + v3, 0)` |
| `DoStatus(v: SystemString; Args: array of const)` | `Format(v, Args)` 后调用 `DoStatus(v)`；失败输出 `'format text error %s'` |

**TPascalString / TUPascalString 重载**：

| 重载 | 行为 |
|---|---|
| `DoStatus(v: TPascalString)` | `DoStatus__(v, 0)` |
| `DoStatus(v1, v2: TPascalString)` | `DoStatus__(v1 + v2, 0)` |
| `DoStatus(v1, v2, v3: TPascalString)` | `DoStatus__(v1 + v2 + v3, 0)` |
| `DoStatus(v: TUPascalString)` | `DoStatus__(v, 0)` |
| `DoStatus(v1, v2: TUPascalString)` | `DoStatus__(v1 + v2, 0)` |
| `DoStatus(v1, v2, v3: TUPascalString)` | `DoStatus__(v1 + v2 + v3, 0)` |

**数值重载**：

| 重载 | 转换 |
|---|---|
| `DoStatus(v: Int64)` | `IntToStr(v)` |
| `DoStatus(v: Integer)` | `IntToStr(v)` |
| `DoStatus(v: Single)` | `FloatToStr(v)` |
| `DoStatus(v: Double)` | `FloatToStr(v)` |
| `DoStatusPtr(v: Pointer)` | `Format('0x%p', [v])`；失败静默 |
| `DoStatus(v: TMD5)` | `umlMD5ToString(v).Text` |

**内存/列表重载**：

| 重载 | 行为 |
|---|---|
| `DoStatus(v: Pointer; siz: Integer)` | `TCipher.BuffToString(p, siz)`（**不带换行**） |
| `DoStatus(v: Pointer; siz, width: NativeInt)` | 每行 `width div 2` 字节的十六进制行 |
| `DoStatus(prefix: SystemString; v: Pointer; siz, width)` | 每行加 `prefix` 前缀 |
| `DoStatus(v: TCore_Strings)` | 逐行输出；若条目有关联对象，追加 `<ClassName>` |

**无参重载**：

| 重载 | 行为 |
|---|---|
| `DoStatus()` | **仅调用 `CheckDoStatus()`**，不产生新消息 |

### 6.3 内存转储语义

**`DoStatus(v: Pointer; siz, width)` 源码**：

```pascal
procedure DoStatus(const v: Pointer; siz, width: NativeInt);
var
  S: TPascalString;
  i: Integer;
  n: SystemString;
begin
  bufHashToString(v, siz, S);   // 转十六进制
  n := '';
  for i := 1 to S.Len div 2 do
    begin
      if n <> '' then
          n := n + #32 + S[i * 2 - 1] + S[i * 2]
      else
          n := S[i * 2 - 1] + S[i * 2];
      if i mod (width div 2) = 0 then
        begin
          DoStatus(n);
          n := '';
        end;
    end;
  if n <> '' then
      DoStatus(n);
end;
```

**契约**：
- **每字节输出两个十六进制字符（大写）**。
- **字节间空格分隔**。
- **每行 `width div 2` 字节**（**⚠️ 注意：是 `width div 2` 字节/行，不是 `width` 字节**）。
- **`width=16` → 每行 8 字节**。
- **`width=32` → 每行 16 字节**。

**⚠️ 关键陷阱**：`width` 参数**单位是字符，不是字节**！源码 `i mod (width div 2) = 0` 因为每字节输出 2 字符 + 空格。

### 6.4 TCore_Strings 转储

```pascal
procedure DoStatus(const v: TCore_Strings);
var
  i: Integer;
  o: TCore_Object;
begin
  for i := 0 to v.Count - 1 do
    begin
      o := v.Objects[i];
      if o <> nil then
          DoStatus('%s<%s>', [v[i], o.ClassName])
      else
          DoStatus(v[i]);
    end;
end;
```

**契约**：
- **有关联对象时追加 `<ClassName>`**。
- **不释放 `Objects[i]`**——用户负责生命周期。

### 6.5 bufHashToString 辅助

```pascal
procedure bufHashToString(hash: Pointer; Size: NativeInt; var output: TPascalString);
const
  HexArr: array [0..15] of SystemChar = ('0','1','2','3','4','5','6','7','8','9','A','B','C','D','E','F');
begin
  output.Len := Size * 2;
  for i := 0 to Size - 1 do
    begin
      output.buff[i * 2] := HexArr[(PByte(nativeUInt(hash) + i)^ shr 4) and $0F];
      output.buff[i * 2 + 1] := HexArr[PByte(nativeUInt(hash) + i)^ and $0F];
    end;
end;
```

**契约**：
- **大写十六进制**。
- **无空格、无换行**。
- **`output.Len := Size * 2`** 直接赋值（TPascalString 内部管理缓冲区）。

---

## 第 7 章 消息队列机制

### 7.1 队列数据结构

```pascal
TText_Queue_Data = record
  S: SystemString;         // 消息文本（已经过线程 ID 前缀处理）
  Th: TCore_Thread;        // 发出消息的线程
  TriggerTime: TTimeTick;  // 入队时间
  ID: Integer;             // 用户标识
end;
PText_Queue_Data = ^TText_Queue_Data;

TText_Queue_Data_Pool__ = class(TBigList<PText_Queue_Data>)
public
  procedure DoFree(var Data: PText_Queue_Data); override;
end;

procedure TText_Queue_Data_Pool__.DoFree(var Data: PText_Queue_Data);
begin
  Data^.S := '';        // 释放字符串
  dispose(Data);
  Data := nil;
end;
```

**契约**：
- **`TText_Queue_Data_Pool__` 非线程安全**，所有访问由 `Status_Critical__` 保护。
- **`DoFree` 显式置 `S := ''`**（释放字符串内存）。
- **`TriggerTime` 用于诊断**（当前未使用于超时）。

### 7.2 入队函数 `Post_To_DoStatus_Queue`

```pascal
procedure Post_To_DoStatus_Queue(Th: TCore_Thread; Text_: SystemString; const ID: Integer);
var
  pSS: PText_Queue_Data;
begin
  new(pSS);
  if StatusThreadID then
      pSS^.S := '[' + IntToStr(Cardinal(Th.ThreadID)) + '] ' + 
                umlReplace(Text_, #10, #10 + '[' + IntToStr(Cardinal(Th.ThreadID)) + '] ', False, False)
  else
      pSS^.S := Text_;
  pSS^.Th := Th;
  pSS^.TriggerTime := GetTimeTick();
  pSS^.ID := ID;
  Status_Critical__.Acquire;
  Text_Queue_Data_Pool__.Add(pSS);
  Status_Critical__.Release;
end;
```

**契约**：
- **`StatusThreadID=True` 时**：`'[tid] ' + 原文`；**多行消息每行都加 `[tid] ` 前缀**（`umlReplace`）。
- **`StatusThreadID=False` 时**：原样。
- **加 `Status_Critical__` 锁后 `Add`**。
- **⚠️ 公开 API**：可绕过 `OnDoStatusHook` 直接入队。

### 7.3 查询函数

```pascal
function Get_DoStatus_Queue_Num: NativeInt;
begin
  Result := Text_Queue_Data_Pool__.Num;  // ⚠️ 不加锁
end;

procedure Wait_DoStatus_Queue;
begin
  while Get_DoStatus_Queue_Num > 0 do
      TCompute.Sleep(10);
end;
```

**契约**：
- **`Get_DoStatus_Queue_Num` 不加锁**：可能读到瞬时值。
- **`Wait_DoStatus_Queue` 忙等 10ms**：**在工作线程中会死锁**（主线程不 Check，队列永不空）。

---

## 第 8 章 DoStatusNoLn 无换行输出

### 8.1 数据结构

```pascal
TNo_Ln_Text = record
  S: TPascalString;       // 累积文本
  Th: TCore_Thread;       // 所属线程
  TriggerTime: TTimeTick; // 最后更新时间
end;
PNo_Ln_Text = ^TNo_Ln_Text;

TNo_Ln_Text_Pool__ = class(TBigList<PNo_Ln_Text>)
public
  procedure DoFree(var Data: PNo_Ln_Text); override;
end;

procedure TNo_Ln_Text_Pool__.DoFree(var Data: PNo_Ln_Text);
begin
  Data^.S := '';
  dispose(Data);
  Data := nil;
end;
```

### 8.2 获取/创建缓冲 `GetOrCreateStatusNoLnData_`

```pascal
function GetOrCreateStatusNoLnData_(Th_: TCore_Thread): PNo_Ln_Text;
var
  R_: PNo_Ln_Text;
  Tick: TTimeTick;
begin
  R_ := nil;
  Tick := GetTimeTick();

  if No_Ln_Text_Pool__.Num > 0 then
    with No_Ln_Text_Pool__.Repeat_ do
      repeat
        if Queue^.Data^.Th = Th_ then
          begin
            R_ := Queue^.Data;
            R_^.TriggerTime := Tick;
          end
        else if Tick - Queue^.Data^.TriggerTime > C_Tick_Minute then
          begin
            No_Ln_Text_Pool__.Push_To_Recycle_Pool(Queue);
          end;
      until not Next;
  No_Ln_Text_Pool__.Free_Recycle_Pool;

  if R_ = nil then
    begin
      new(R_);
      R_^.S := '';
      R_^.Th := Th_;
      R_^.TriggerTime := Tick;
      No_Ln_Text_Pool__.Add(R_);
    end;
  Result := R_;
end;

function GetOrCreateStatusNoLnData(): PNo_Ln_Text;
begin
  Result := GetOrCreateStatusNoLnData_(TCore_Thread.CurrentThread);
end;
```

**契约**：
- **按线程隔离**：每个线程一个缓冲。
- **1 分钟自动回收**（`C_Tick_Minute` = 60*1000）。
- **⚠️ 关键陷阱**：**回收是遍历中标记，`Free_Recycle_Pool` 在遍历后统一删除**。
- **⚠️ 关键陷阱**：**超过 1 分钟未更新的缓冲会被回收，其累积文本会丢失**。

### 8.3 `DoStatusNoLn(const v: TPascalString)`

```pascal
procedure DoStatusNoLn(const v: TPascalString);
var
  L, i: Integer;
  StatusNoLnData: PNo_Ln_Text;
  pSS: PText_Queue_Data;
begin
  Status_Critical__.Acquire;
  StatusNoLnData := GetOrCreateStatusNoLnData();
  try
    L := v.Len;
    i := 1;
    while i <= L do
      begin
        if CharIn(v[i], [#13, #10]) then
          begin
            if StatusNoLnData^.S.Len > 0 then
              begin
                new(pSS);
                pSS^.S := StatusNoLnData^.S.Text;
                pSS^.Th := TCore_Thread.CurrentThread;
                pSS^.TriggerTime := GetTimeTick;
                pSS^.ID := 0;
                Text_Queue_Data_Pool__.Add(pSS);
                StatusNoLnData^.S := '';
              end;
            repeat
                inc(i);
            until (i > L) or (not CharIn(v[i], [#13, #10]));
          end
        else
          begin
            StatusNoLnData^.S.Append(v[i]);
            inc(i);
          end;
      end;
  finally
      Status_Critical__.Release;
  end;
end;
```

**契约**：
- **整个函数持有 `Status_Critical__` 锁**。
- **遇换行符时**：若缓冲非空，**整行入队**（ID=0），然后清空。
- **连续换行符合并为一个**（`repeat inc(i) until`）。
- **⚠️ 换行符本身不加入累积文本**（只作为触发刷新）。

### 8.4 `DoStatusNoLn(const v: SystemString; const Args: array of const)`

```pascal
procedure DoStatusNoLn(const v: SystemString; const Args: array of const);
begin
  try
      DoStatusNoLn(Format(v, Args));
  except
      DoStatusNoLn('format text error %s', [v]);
  end;
end;
```

**契约**：**格式化失败时递归调用自身**（用字面量格式串，不会再次失败）。

### 8.5 `DoStatusNoLn` 无参版本

```pascal
procedure DoStatusNoLn;
var
  StatusNoLnData: PNo_Ln_Text;
  S: SystemString;
begin
  Status_Critical__.Acquire;
  StatusNoLnData := GetOrCreateStatusNoLnData();
  S := StatusNoLnData^.S;
  StatusNoLnData^.S := '';
  Status_Critical__.Release;
  if Length(S) > 0 then
      DoStatus(S);
end;
```

**契约**：
- **强制刷新当前缓冲**（无论是否有换行）。
- **在锁外调用 `DoStatus`**（避免 `DoStatus` → `CheckDoStatus` → 钩子 → `DoStatusNoLn` 死锁）。
- **⚠️ 缓冲为空时不产生消息**。

### 8.6 生命周期与回收

```mermaid
stateDiagram-v2
    [*] --> Created: GetOrCreateStatusNoLnData_ 首次创建
    Created --> Active: DoStatusNoLn 追加文本
    Active --> Active: 追加文本，更新 TriggerTime
    Active --> Queued: 遇换行，整行入队，缓冲清空
    Queued --> Active: 继续追加
    Active --> Reclaimed: 1 分钟未更新，自动回收
    Queued --> Reclaimed: 1 分钟未更新，自动回收
    Reclaimed --> [*]: Free_Recycle_Pool
```

**⚠️ 关键陷阱**：
- **线程终止后缓冲不会立即回收**，要等下一次其他线程调用 `GetOrCreateStatusNoLnData_`。
- **回收时机依赖 1 分钟超时**，不是线程结束时。

---

## 第 9 章 分发核心

### 9.1 `Do_Trigger_Event_Output_`

```pascal
procedure Do_Trigger_Event_Output_(const Text_: U_String; const ID: Integer);
var
  tmp: U_String;
begin
  if Text_.Exists(#10) then
    begin
      tmp := Text_.DeleteChar(#13);
      Do_Trigger_Event_Output_(umlGetFirstStr___(tmp, #10), ID);
      tmp := umlDeleteFirstStr___(tmp, #10);
      Do_Trigger_Event_Output_(tmp, ID);
      exit;
    end;
  if (Status_Active__) and (Event_Pool__.Num > 0) then
    begin
      LastDoStatus := Text_;
      with Event_Pool__.Repeat_ do
        repeat
          try
            if Assigned(Queue^.Data^.OnStatusM) then
                Queue^.Data^.OnStatusM(Text_, ID);
            if Assigned(Queue^.Data^.OnStatusC) then
                Queue^.Data^.OnStatusC(Text_, ID);
            if Assigned(Queue^.Data^.OnStatusP) then
                Queue^.Data^.OnStatusP(Text_, ID);
          except
          end;
        until not Next;
    end;
end;
```

**契约**：
- **多行拆分**：`#10` 递归拆分；**先删 `#13` 再拆 `#10`**。
- **单行处理**：
  - `if (Status_Active__) and (Event_Pool__.Num > 0)`。
  - `LastDoStatus := Text_`（**只记录实际分发的行**）。
  - 遍历钩子池，依次调用 M/C/P。
  - **每个钩子异常被吞掉**。

**⚠️ 递归陷阱**：
- **大量 `#10` 导致递归深度增长**。
- **`Text_.DeleteChar(#13)` 每次递归都创建新字符串**。

### 9.2 `InternalDoStatus`

```pascal
procedure InternalDoStatus(Text_: SystemString; const ID: Integer);
var
  Th: TCore_Thread;
begin
  if not Status_Active__ then
      exit;

  Th := TCore_Thread.CurrentThread;
  Post_To_DoStatus_Queue(Th, Text_, ID);

  if Th = Main_Thread then
      CheckDoStatus();

  if ConsoleOutput and IsConsole then
    begin
      Status_Critical__.Acquire;
      try
{$IFDEF FPC}
        ConsoleWriteLn(Text_);
{$ELSE FPC}
        WriteLn(Text_);
{$ENDIF FPC}
      finally
          Status_Critical__.Release;
      end;
    end;
end;
```

**契约**：
- **`Status_Active__ = False` 时直接返回**（不入队、不输出）。
- **`Post_To_DoStatus_Queue` 入队**（多线程安全）。
- **主线程立即 `CheckDoStatus`**：**同步处理**。
- **`ConsoleOutput and IsConsole` 时输出到控制台**。
- **FPC 用 `ConsoleWriteLn`**，**Delphi 用 `WriteLn`**。

**⚠️ 关键陷阱**：
- **主线程同步处理** → 若钩子慢，主线程会阻塞。
- **主线程调用 `DoStatus` → `CheckDoStatus` → 钩子 → 若钩子再调用 `DoStatus`** → **递归**！

---

## 第 10 章 CheckDoStatus 与 One_Step_Status_Limit

### 10.1 `CheckDoStatus`

```pascal
procedure CheckDoStatus();
var
  i: Integer;
  p: TText_Queue_Data_Pool__.PQueueStruct;
begin
  if Status_Critical__ = nil then
      exit;

  Check_Status_Critical__.Acquire;
  try
    i := 0;
    while (Text_Queue_Data_Pool__.Num > 0) and (i < One_Step_Status_Limit) do
      begin
        Status_Critical__.Acquire;
        p := Text_Queue_Data_Pool__.First;
        Status_Critical__.Release;

        Do_Trigger_Event_Output_(p^.Data^.S, p^.Data^.ID);

        Status_Critical__.Acquire;
        Text_Queue_Data_Pool__.Next;
        Status_Critical__.Release;

        inc(i);
      end;
  finally
      Check_Status_Critical__.Release;
  end;
end;
```

**契约**：
- **`Status_Critical__ = nil` 时退出**（finalization 期间的防御）。
- **`Check_Status_Critical__` 保证同一时刻只有一个 Check**。
- **每次最多处理 `One_Step_Status_Limit` 条**。
- **每条消息处理前后都加锁**——`Do_Trigger_Event_Output_` 在锁外执行（**允许钩子中调用 `DoStatus` 而不死锁**）。

**⚠️ 关键陷阱**：
- **`Do_Trigger_Event_Output_` 在锁外**：**钩子可以调用 `DoStatus`**（会再次入队，但不会死锁）。
- **处理是逐条的**：如果队列有 1000 条而 `Limit=20`，需要 50 次 `CheckDoStatus`。

### 10.2 `One_Step_Status_Limit` 语义

```pascal
One_Step_Status_Limit := 20;  // 默认值
```

**契约**：
- **每次 `CheckDoStatus` 最多处理 20 条**。
- **剩余消息留给下一次 `CheckDoStatus`**（由 `OnCheckThreadSynchronize` 周期调用）。
- **`Limit = 0` 时不处理任何消息**（`while ... and (i < 0)` 条件立即为 False）。

### 10.3 自动周期调用

**`DoCheckThreadSynchronize`**（替换 `Z.Core.OnCheckThreadSynchronize`）：

```pascal
procedure DoCheckThreadSynchronize;
begin
  CheckDoStatus();
  if Assigned(Hooked_OnCheckThreadSynchronize) then
      Hooked_OnCheckThreadSynchronize();
end;
```

**契约**：
- **主线程每次 `Check_Soft_Thread_Synchronize` 都会调用 `DoCheckThreadSynchronize`**。
- **链式调用原钩子**（保证其他单元正常工作）。
- **⚠️ 必须在主线程调用**。

---

## 第 11 章 启用/禁用机制

### 11.1 API

```pascal
procedure DisableStatus;
procedure EnabledStatus;

function Is_EnabledStatus: Boolean;
function Is_DisableStatus: Boolean;
```

**契约**：
- `DisableStatus` 设 `Status_Active__ := False`。
- `EnabledStatus` 设 `Status_Active__ := True`。
- **禁用时 `InternalDoStatus` 直接返回**——不入队、不输出。
- **禁用时 `Do_Trigger_Event_Output_` 也不分发**（`Status_Active__` 为 False）。

### 11.2 关键行为

**禁用期间**：
- `DoStatus` → `DoStatus__` → `OnDoStatusHook`（`InternalDoStatus`）→ **`Status_Active__ = False` → 直接返回**。
- **消息不入队**，不丢失但也无意义。
- **`OnDoStatusHook` 被替换成其他函数时，禁用逻辑失效**。

**启用时**：
- **队列中已有的消息继续分发**（因为分发时检查 `Status_Active__`，启用后为 True）。

### 11.3 替换 `OnDoStatusHook` 的副作用

```pascal
OnDoStatusHook := MyCustomHook;  // 替换
DisableStatus;
DoStatus('test');  // ⚠️ MyCustomHook 仍被调用！
```

**契约**：
- **`DisableStatus` 只影响默认的 `InternalDoStatus`**。
- **自定义钩子必须自行检查 `Is_DisableStatus`**。

---

## 第 12 章 控制台输出

### 12.1 `ConsoleWrite` / `ConsoleWriteLn`

```pascal
procedure ConsoleWrite(const S: string);
procedure ConsoleWriteLn(const S: string);
```

**`ConsoleWrite` 源码**：

```pascal
procedure ConsoleWrite(const S: string);
var
  UTF8Str: UTF8String;
{$IFDEF MSWINDOWS}
  WStr: UnicodeString;
  Written: DWORD;
  StdHandle: THandle;
  ConsoleMode: DWORD;
{$ENDIF}
begin
  if not IsConsole then
      exit;

  UTF8Str := ToUTF8(S);

{$IFDEF MSWINDOWS}
  StdHandle := GetStdHandle(STD_OUTPUT_HANDLE);
  if StdHandle = INVALID_HANDLE_VALUE then
      exit;

  if GetConsoleMode(StdHandle, ConsoleMode) then
    begin
      WStr := UTF8Decode(UTF8Str);
      WriteConsoleW(StdHandle, PWideChar(WStr), Length(WStr), Written, nil);
    end
  else
    begin
      WriteFile(StdHandle, Pointer(UTF8Str)^, Length(UTF8Str), Written, nil);
    end;
{$ELSE}
  Write(UTF8Str);
{$ENDIF}
end;
```

**契约**：
- **非控制台环境直接返回**。
- **Windows**：
  - `GetConsoleMode` 成功（真控制台）：`WriteConsoleW` 输出 Unicode。
  - 失败（重定向到管道/文件）：`WriteFile` 输出 UTF-8 字节。
- **非 Windows**：`Write(UTF8Str)`。

**`ConsoleWriteLn`**：

```pascal
procedure ConsoleWriteLn(const S: string);
begin
  ConsoleWrite(S);
  ConsoleWrite(sLineBreak);
end;
```

### 12.2 `ToUTF8` 辅助

```pascal
function ToUTF8(const S: string): UTF8String;
begin
{$IFDEF FPC}
  if StringCodePage(S) = CP_UTF8 then
      Result := UTF8String(S)
  else
      Result := UTF8Encode(S);
{$ELSE}
  Result := UTF8Encode(S);
{$ENDIF}
end;
```

**契约**：
- **FPC**：检查 `StringCodePage(S)`，已是 UTF-8 则直接 cast，否则 `UTF8Encode`。
- **Delphi**：`UTF8Encode`（`string` 是 `UnicodeString`）。

### 12.3 `InternalDoStatus` 中的控制台输出

**契约**：
- **`ConsoleOutput and IsConsole` 时输出**。
- **在 `Status_Critical__` 锁内调用 `ConsoleWriteLn`**（FPC）或 `WriteLn`（Delphi）。
- **`StatusThreadID=True` 时**：**`Post_To_DoStatus_Queue` 已加前缀**，但 `InternalDoStatus` 输出的是**原始 `Text_`**（无前缀）。

**⚠️ 关键差异**：
- **钩子收到的 `Text_`**：带 `[tid]` 前缀（因 `Post_To_DoStatus_Queue` 处理）。
- **控制台输出的 `Text_`**：**无前缀**（`InternalDoStatus` 用原 `Text_`）。

---

## 第 13 章 与 Z.Core 的钩子集成

### 13.1 双钩子安装

```pascal
procedure _DoInit;
begin
  ...
  Hooked_OnCheckThreadSynchronize := Z.Core.OnCheckThreadSynchronize;
  Z.Core.OnCheckThreadSynchronize := DoCheckThreadSynchronize;
  Hooked_OnRaiseInfo := Z.Core.On_Raise_Info;
  Z.Core.On_Raise_Info := Do_RaiseInfo___;
end;
```

### 13.2 `DoCheckThreadSynchronize`

```pascal
procedure DoCheckThreadSynchronize;
begin
  CheckDoStatus();
  if Assigned(Hooked_OnCheckThreadSynchronize) then
      Hooked_OnCheckThreadSynchronize();
end;
```

**契约**：
- **先处理队列**，再调用原钩子。
- **链式调用**：多个单元（`Z.Status`、`Z.Notify`）可同时挂钩。

**⚠️ 关键陷阱**：
- **`Z.Core.OnCheckThreadSynchronize` 是单指针**（见 Z.Core 知识库）。
- **用户若直接覆盖**，会破坏链式调用。
- **正确做法**：用 `Hooked_OnCheckThreadSynchronize` 链式替换。

### 13.3 `Do_RaiseInfo___`

```pascal
procedure Do_RaiseInfo___(const n: string);
begin
  DoStatus('%s exception ' + n, [umlDT(umlNow).Text]);
end;
```

**契约**：
- **接收 `Z.Core.RaiseInfo` 的消息**（`'[Z.Core] ' + n`）。
- **输出为状态消息**，带时间戳。

**⚠️ 关键陷阱**：
- **`Do_RaiseInfo___` 输出的是 `'[Z.Core] ' + n`**（因为 `RaiseInfo` 已经加了 `'[Z.Core] '` 前缀）。

### 13.4 卸载

```pascal
procedure _DoFree;
begin
  ...
  Z.Core.OnCheckThreadSynchronize := Hooked_OnCheckThreadSynchronize;
  Z.Core.On_Raise_Info := Hooked_OnRaiseInfo;
end;
```

**契约**：**恢复原钩子**，顺序与安装时相反。

---

## 第 14 章 Z.Status.Exception_Helper.pas 详解

### 14.1 定位

`Z.Status.Exception_Helper` 是**跨平台致命异常捕获单元**。加入 uses 即自动安装全局未处理异常/信号处理器。

**平台支持**：
| 平台 | 机制 |
|---|---|
| Windows (Delphi/FPC) | SEH `SetUnhandledExceptionFilter` |
| Linux / macOS / FreeBSD (FPC/Delphi) | POSIX 信号处理器 |
| iOS / Android / 其他 | No-op（可编译链接） |

### 14.2 源码位置解析

| 平台 | 机制 |
|---|---|
| Delphi Windows | 解析 `.map` 文件（需开启 Detailed Map） |
| FPC | 用 `lineinfo`（需 `-gl`） |
| 其他 | 原始 `$Address` 回退 |

### 14.3 输出

**致命事件时**：
1. 尝试 `DoStatus`。
2. 失败则 `ErrOutput`。
3. 恢复默认 disposition，re-raise（OS 产生退出码和 core dump）。

**另**：注册 `Z.Core.On_Raise_Info_Detail` 钩子，**每次 `RaiseInfo` 都报告源位置**（即使调用方 `except end`）。

**示例输出**：
```
[Fatal] Unhandled exception code=$C0000005 location=Unit1.pas:78
[Fatal] SIGSEGV
[Exception] Type=EZCoreError Message='[Z.Core] bad input' Location=Unit1.pas:42
```

### 14.4 `Emit_Fatal`

```pascal
procedure Emit_Fatal(const Line: string);
begin
  try
    DoStatus(Line);
    Exit;
  except
  end;
  try
    WriteLn(ErrOutput, Line);
  except
  end;
end;
```

**契约**：
- **永不抛异常**。
- **优先 `DoStatus`**，失败则 `ErrOutput`。
- **`ErrOutput` 是标准错误句柄**（即使在异常处理中也可用）。

### 14.5 地址解析

#### 14.5.1 Delphi Windows `.map` 解析

**`Load_Map_File_Once`**：
- 读可执行文件旁的 `.map` 文件。
- **Phase 1**：定位 `.text` 段头，计算 `G_Map_Text_RVA`（ImageBase-relative）。
  - 32 位：`ImageBase = $400000`。
  - 64 位：`ImageBase = $140000000`。
- **Phase 2**：遍历 `Line numbers for ...` 段，解析每行 `LineNumber Seg:Offset`。
- **结果存入 `G_Map_Entries`**。

**`Resolve_Address_To_Location`**：
- 遍历 `G_Map_Entries`，找 `Addr <= Target` 的最大项。
- 返回 `Unit.pas:Line` 或 `$Address`。

**⚠️ 局限**：
- **假设默认 ImageBase**。自定义 `/BASE:` 或 ASLR 启用时可能偏移。
- **只解析 `.text` 段**，不解析数据段。

#### 14.5.2 FPC `lineinfo`

```pascal
function Resolve_Address_To_Location(Addr: Pointer): string;
var
  FuncName, SourceName: ShortString;
  LineNum: LongInt;
begin
  if Addr = nil then
      Result := '<nil>'
  else
  begin
    try
      if GetLineInfo(QWord(NativeUInt(Addr)), FuncName, SourceName, LineNum)
         and (SourceName <> '') then
          Result := string(SourceName) + ':' + IntToStr(LineNum)
      else
          Result := '$' + IntToHex(NativeUInt(Addr), SizeOf(Pointer) * 2);
    except
      Result := '$' + IntToHex(NativeUInt(Addr), SizeOf(Pointer) * 2);
    end;
  end;
end;
```

**契约**：
- **需要 `-gl` 编译**（否则 `GetLineInfo` 返回 False）。
- **失败时返回原始地址**。

### 14.6 Windows SEH 处理器

**本地声明**（RAD Studio 10.4+ 移除了 `TUnhandledExceptionFilterProc`）：

```pascal
type
  PZH_Exception_Pointers = ^TZH_Exception_Pointers;
  TZH_Exception_Pointers = record
    ExceptionRecord: Pointer;
    ContextRecord: Pointer;
  end;

  PZH_Exception_Record = ^TZH_Exception_Record;
  TZH_Exception_Record = record
    ExceptionCode: LongWord;
    ExceptionFlags: LongWord;
    ExceptionRecord: PZH_Exception_Record;
    ExceptionAddress: Pointer;
    NumberParameters: LongWord;
    ExceptionInformation: array[0..14] of NativeUInt;
  end;

  TZH_Unhandled_Filter = function(ep: PZH_Exception_Pointers): LongInt; stdcall;

function ZH_SetUnhandledExceptionFilter(
  lpTopLevelExceptionFilter: TZH_Unhandled_Filter): TZH_Unhandled_Filter;
  stdcall; external 'kernel32.dll' name 'SetUnhandledExceptionFilter';
```

**`Windows_Unhandled_Filter`**：

```pascal
function Windows_Unhandled_Filter(ep: PZH_Exception_Pointers): LongInt; stdcall;
begin
  try
    if (ep <> nil) and (ep^.ExceptionRecord <> nil) then
      begin
        Code := PZH_Exception_Record(ep^.ExceptionRecord)^.ExceptionCode;
        Addr := PZH_Exception_Record(ep^.ExceptionRecord)^.ExceptionAddress;
        Loc := Resolve_Address_To_Location(Addr);
        Emit_Fatal(Format('[Fatal] Unhandled exception code=$%.8x location=%s', [Code, Loc]));
      end;
  except
  end;

  if Assigned(Prev_Unhandled_Filter) then
    Result := Prev_Unhandled_Filter(ep)
  else
    Result := ZH_EXCEPTION_CONTINUE_SEARCH;
end;
```

**契约**：
- **异常信息记录**（Code + Location）。
- **链式调用前一个 filter**（或返回 `EXCEPTION_CONTINUE_SEARCH`）。
- **永不抛异常**。

### 14.7 POSIX 信号处理器

```pascal
{$IFDEF ZHAS_POSIX_SIGNALS}
const
  CSIG_ILL  = 4;
  CSIG_ABRT = 6;
  CSIG_FPE  = 8;
  CSIG_SEGV = 11;

procedure Posix_Signal_Handler(sig: cint); cdecl;
begin
  if In_Signal_Handler then
    begin
      fpSignal(sig, signalhandler_t(SIG_DFL));
      fpKill(fpGetPid, sig);
      Exit;
    end;

  In_Signal_Handler := True;
  try
    case sig of
      CSIG_ILL:  SigName := 'SIGILL';
      CSIG_ABRT: SigName := 'SIGABRT';
      CSIG_FPE:  SigName := 'SIGFPE';
      CSIG_SEGV: SigName := 'SIGSEGV';
    else
      SigName := 'Signal(' + IntToStr(sig) + ')';
    end;
    Emit_Fatal('[Fatal] ' + SigName);
  except
  end;

  fpSignal(sig, signalhandler_t(SIG_DFL));
  fpKill(fpGetPid, sig);
end;
{$ENDIF}
```

**契约**：
- **`In_Signal_Handler` 防重入**：二次信号立即恢复默认处理。
- **输出信号名**。
- **恢复 `SIG_DFL` 并 re-raise**（让 OS 产生 core dump）。

**`signalhandler_t(SIG_DFL)` 显式转换**：某些 FPC 版本 `SIG_DFL` 是整数常量，需显式转换。

### 14.8 `On_Raise_Info_Detail` 钩子

```pascal
procedure On_Core_Raise_Info_Detail(const Msg: string; Caller_Address: Pointer);
var
  Loc: string;
begin
  try
    Loc := Resolve_Address_To_Location(Caller_Address);
    Emit_Fatal(Format(
      '[Exception] Type=EZCoreError Message=''[Z.Core] %s'' Location=%s',
      [Msg, Loc]));
  except
  end;
end;

initialization
  Z.Core.On_Raise_Info_Detail := On_Core_Raise_Info_Detail;
  Install_Platform_Hooks;

finalization
  Z.Core.On_Raise_Info_Detail := nil;
  Uninstall_Platform_Hooks;
```

**契约**：
- **注册到 `Z.Core.On_Raise_Info_Detail`**（`RaiseInfo` 调用前触发）。
- **输出异常类型、消息、源位置**。
- **永不抛异常**。

### 14.9 平台钩子安装/卸载

**Windows**：
```pascal
procedure Install_Platform_Hooks;
begin
  Prev_Unhandled_Filter := ZH_SetUnhandledExceptionFilter(@Windows_Unhandled_Filter);
end;

procedure Uninstall_Platform_Hooks;
begin
  if Assigned(Prev_Unhandled_Filter) then
    ZH_SetUnhandledExceptionFilter(Prev_Unhandled_Filter);
  Prev_Unhandled_Filter := nil;
end;
```

**POSIX**：
```pascal
procedure Install_Platform_Hooks;
begin
  fpSignal(CSIG_ILL,  @Posix_Signal_Handler);
  fpSignal(CSIG_ABRT, @Posix_Signal_Handler);
  fpSignal(CSIG_FPE,  @Posix_Signal_Handler);
  fpSignal(CSIG_SEGV, @Posix_Signal_Handler);
end;
```

**其他平台**：No-op。

### 14.10 Z.Status.Exception_Helper 使用要求

| 需求 | Delphi | FPC |
|---|---|---|
| 源位置解析 | 开启 `.map` Detailed | `-gl` 编译 |
| 自动安装 | ✅ | ✅ |
| API 调用 | ❌ 无需 | ❌ 无需 |

**契约**：**加入 uses 即可**，无需任何 API 调用。

---

## 第 15 章 完整使用范式

### 15.1 基础日志

```pascal
uses Z.Status;

begin
  DoStatus('Hello, world!');
  DoStatus('Error occurred', 1);
  DoStatus('Value = %d, Name = %s', [123, 'test']);
end;
```

### 15.2 自定义钩子（方法）

```pascal
type
  TMyLogger = class
    procedure LogToMemo(Text_: SystemString; const ID: Integer);
  end;

procedure TMyLogger.LogToMemo(Text_: SystemString; const ID: Integer);
begin
  Memo1.Lines.Add(Format('[%d] %s', [ID, Text_]));
end;

var
  Logger: TMyLogger;
begin
  Logger := TMyLogger.Create;
  AddDoStatusHookM(Logger, Logger.LogToMemo);
  // ...
  DeleteDoStatusHook(Logger);  // 移除所有 Logger 的钩子
  Logger.Free;
end;
```

### 15.3 匿名钩子

```pascal
AddDoStatusHookP(Self,
  procedure(Text_: SystemString; const ID: Integer)
  begin
    if ID > 0 then
      WriteLn('Error: ' + Text_);
  end
);
```

### 15.4 无换行进度

```pascal
DoStatusNoLn('Processing: ');
for i := 1 to 100 do
  begin
    DoStatusNoLn('.');
    if i mod 10 = 0 then
      DoStatusNoLn(' ' + IntToStr(i) + '%' + #13#10);
  end;
DoStatusNoLn;  // 强制刷新残留
```

### 15.5 内存转储

```pascal
var
  Buffer: array[0..63] of Byte;
begin
  // 填充 Buffer
  DoStatus(@Buffer, 64, 16);           // 每行 8 字节（width div 2 = 8）
  DoStatus('Data: ', @Buffer, 64, 32); // 每行 16 字节
end;
```

### 15.6 等待队列清空

```pascal
DoStatus('Final message');
Wait_DoStatus_Queue;  // 忙等直到队列空
```

**⚠️ 只在主线程使用**。

### 15.7 禁用/启用

```pascal
DisableStatus;
try
  // 关键区，不输出日志
  ...
finally
  EnabledStatus;
end;
```

### 15.8 致命异常捕获（自动）

```pascal
program MyApp;

uses
  Z.Core, Z.Status, Z.Status.Exception_Helper;

begin
  // 无需任何 API 调用，Exception_Helper 自动安装
  DoStatus('App started');
  // 若崩溃，Z.Status.Exception_Helper 输出位置信息
end.
```

**编译要求**：
- **Delphi Windows**：Project Options → Linking → Map file = **Detailed**。
- **FPC**：编译加 `-gl`。

---

## 第 16 章 反例集

### 16.1 在钩子中抛异常

```pascal
// ❌ 错误：异常被静默吞掉
OnDoStatusHook := procedure(Text_: SystemString; const ID: Integer)
  begin
    raise Exception.Create('boom');  // 被 DoStatus__ 的 try-except 吞掉
  end;
```

**✅ 正确**：不要抛异常，因为无法排查。

### 16.2 钩子中调用 DoStatus

```pascal
// ⚠️ 危险：主线程中可能递归
AddDoStatusHookC(Self, procedure(Text_: SystemString; const ID: Integer)
  begin
    DoStatus('logged: ' + Text_);  // ⚠️ 递归
  end);
```

**✅ 正确**：钩子中避免调用 `DoStatus`。

### 16.3 在钩子内删除自身

```pascal
// ❌ 错误：破坏迭代器
AddDoStatusHookC(Self, procedure(Text_: SystemString; const ID: Integer)
  begin
    DeleteDoStatusHook(Self);  // ❌ 迭代器状态错乱
  end);
```

**✅ 正确**：在钩子外调用，或用 `TCompute.Post` 延后。

### 16.4 DoStatusNoLn 后忘记刷新

```pascal
// ❌ 错误：进度信息一直不显示
DoStatusNoLn('Progress: ');
// ... 大量操作 ...
// 缓冲区未发出
```

**✅ 正确**：结束时调用 `DoStatusNoLn`（无参）。

### 16.5 禁用期间累积大量消息

```pascal
// ⚠️ 内存暴涨
DisableStatus;
try
  for i := 1 to 1000000 do
    DoStatus(IntToStr(i));
finally
  EnabledStatus;
end;
```

**✅ 正确**：禁用期间也避免海量 `DoStatus`。

### 16.6 Wait_DoStatus_Queue 在工作线程

```pascal
// ❌ 错误：死锁！
TCompute.RunC_NP(procedure
  begin
    DoStatus('从工作线程发出');
    Wait_DoStatus_Queue;  // ❌ 主线程不 Check，队列永不空
  end);
```

**✅ 正确**：`Wait_DoStatus_Queue` 只在主线程或确定主线程 Check 时用。

### 16.7 OnDoStatusHook 被替换后禁用失效

```pascal
// ⚠️ DisableStatus 不再影响自定义钩子
OnDoStatusHook := MyCustomHook;
DisableStatus;  // ⚠️ 只影响 InternalDoStatus
```

**✅ 正确**：自定义钩子内部检查 `Is_DisableStatus`。

### 16.8 内存转储的 width 参数

```pascal
// ⚠️ width=3 时每行 1 字节
DoStatus(@buf, 64, 3);  // 每行 1 字节（3 div 2 = 1）
```

**✅ 正确**：`width` 用 16/32/64 等。

### 16.9 TCore_Strings 中的对象已释放

```pascal
// ❌ 访问已释放对象
sl.AddObject('item', SomeObj);
SomeObj.Free;  // ⚠️ sl.Objects[i] 仍指向已释放对象
DoStatus(sl);  // ❌ 崩溃
```

**✅ 正确**：手动管理 `Objects` 生命周期。

### 16.10 覆盖 Z.Core.OnCheckThreadSynchronize

```pascal
// ❌ 破坏 Z.Status 的钩子
Z.Core.OnCheckThreadSynchronize := MyHook;  // ❌ 覆盖，Z.Status 消息不处理
```

**✅ 正确**：链式挂钩：

```pascal
OldHook := Z.Core.OnCheckThreadSynchronize;
Z.Core.OnCheckThreadSynchronize := procedure
  begin
    MyHook();
    if Assigned(OldHook) then OldHook();
  end;
```

### 16.11 Z.Status.Exception_Helper 未编译 -gl

```pascal
// FPC 未加 -gl
// 结果：Resolve_Address_To_Location 返回 $Address
```

**✅ 正确**：编译加 `-gl`。

### 16.12 Z.Status.Exception_Helper 在异常中调用 DoStatus

```pascal
// ⚠️ 若 Z.Status 状态不一致，DoStatus 可能失败
procedure Emit_Fatal(const Line: string);
begin
  try DoStatus(Line); Exit; except end;
  try WriteLn(ErrOutput, Line); except end;  // 回退
end;
```

**契约**：**`Emit_Fatal` 自动回退到 `ErrOutput`**。

---

## 第 17 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 钩子未执行 | 未在主线程添加 | `AddDoStatusHook*` 在主线程 |
| 移除钩子崩溃 | 在钩子内调用 `DeleteDoStatusHook` | 延后到钩子外 |
| 无换行消息丢失 | 超过 1 分钟未更新 | 及时刷新或减少间隔 |
| `Wait_DoStatus_Queue` 死锁 | 工作线程等待队列空 | 只在主线程调用 |
| 内存暴涨 | 禁用期间海量 `DoStatus` | 减少禁用期间的调用 |
| 控制台无输出 | `IsConsole=False` | 检查编译目标 |
| 重定向到文件乱码 | 未用 UTF-8 | Windows 下 `ConsoleWrite` 已处理 |
| 多行消息行前缀重复 | `StatusThreadID=True` | 正常行为 |
| 队列处理不及时 | `One_Step_Status_Limit` 太小 | 增大 |
| `OnDoStatusHook` 抛异常被吞 | 设计如此 | 钩子中不要抛异常 |
| `On_Raise_Info` 被覆盖 | 用户修改了 `Z.Core.On_Raise_Info` | 不要覆盖 |
| `OnCheckThreadSynchronize` 被覆盖 | 用户修改了 `Z.Core.OnCheckThreadSynchronize` | 用 `Hooked_OnCheckThreadSynchronize` 链式 |
| `DoStatus()` 无参刷新 | 手动触发 `CheckDoStatus` | 正常行为 |
| `DoStatus(v, siz, width)` 输出错乱 | `width` 非偶数 | 用 16/32/64 |
| `TCore_Strings` 输出崩溃 | 关联对象已释放 | 先置 nil |
| `DisableStatus` 后仍有输出 | `OnDoStatusHook` 被替换 | 自定义钩子检查 `Is_DisableStatus` |
| `RaiseInfo` 无位置信息 | 未开启 `.map` 或未 `-gl` | 开启 Detailed Map / `-gl` |
| `Z.Status.Exception_Helper` 无输出 | 非致命异常（只捕获 SEH/SIGSEGV） | 用 `RaiseInfo` 钩子 |
| 钩子执行顺序错乱 | `Event_Pool__` 非线程安全 | 在主线程注册 |
| `CheckDoStatus` 阻塞 | 钩子慢 | 优化钩子或减小 `One_Step_Status_Limit` |

---

## 第 18 章 维护指南

### 18.1 修改规则

1. **钩子池线程安全**：`Event_Pool__` 是 `TBigList`，非线程安全。**注册/移除必须在主线程**。
2. **队列线程安全**：所有队列访问必须加 `Status_Critical__`。
3. **分发锁外执行**：`Do_Trigger_Event_Output_` 在 `Check_Status_Critical__` 但**不在 `Status_Critical__`** 内——允许钩子调用 `DoStatus` 而不死锁。
4. **异常吞噬**：钩子调用、`OnDoStatusHook` 调用、格式化失败都**静默吞异常**。
5. **控制台输出锁内**：`ConsoleWriteLn` 在 `Status_Critical__` 内——避免多线程交错。
6. **每线程缓冲**：`No_Ln_Text_Pool__` 按 `TCore_Thread` 隔离，1 分钟超时回收。
7. **与 Z.Core 集成**：链式挂钩 `OnCheckThreadSynchronize` 和 `On_Raise_Info`，不可直接覆盖。
8. **多行拆分**：`Do_Trigger_Event_Output_` 递归处理 `#10`，注意栈深。
9. **`OnDoStatusHook` 替换**：用户替换后 `DisableStatus` 失效。
10. **平台差异**：Windows 下控制台输出区分真控制台/重定向。

### 18.2 Z.Status.Exception_Helper 修改规则

1. **永不抛异常**：`Emit_Fatal`、`Windows_Unhandled_Filter`、`Posix_Signal_Handler`、`On_Core_Raise_Info_Detail` 全部用 `try-except`。
2. **回退机制**：`DoStatus` 失败则 `ErrOutput`。
3. **平台隔离**：`{$IFDEF MSWINDOWS}` / `{$IFDEF ZHAS_POSIX_SIGNALS}` / No-op。
4. **SEH 结构本地声明**：RAD Studio 10.4+ 移除了 `TUnhandledExceptionFilterProc`，需本地声明。
5. **信号防重入**：`In_Signal_Handler` 防止递归。
6. **恢复默认 disposition**：信号处理器 re-raise 前恢复 `SIG_DFL`。
7. **map 解析**：仅 Delphi Windows；FPC 用 `lineinfo`；其他原始地址。
8. **On_Raise_Info_Detail 钩子**：初始化时注册，finalization 时清除。

### 18.3 调试技巧

- **`ConsoleOutput := False`** 关闭控制台输出，只走钩子。
- **`StatusThreadID := False`** 关闭线程 ID 前缀，便于观察原始消息。
- **`One_Step_Status_Limit := 100`** 处理突发消息。
- **添加临时钩子**：`AddDoStatusHookP` 快速调试。
- **`LastDoStatus`** 查看最后一条消息。

### 18.4 性能调优

1. **减少 `DoStatus` 频率**：高频日志是性能杀手。
2. **`DisableStatus` 快速关闭**：但注意内存累积。
3. **`One_Step_Status_Limit` 调整**：大批量消息时增大。
4. **钩子内避免重活**：钩子在主线程执行，慢钩子阻塞 UI。
5. **`DoStatusNoLn` 批量输出**：减少单行消息数。

---

## 第 19 章 不确定清单

1. **`Do_Trigger_Event_Output_` 递归栈深**：大量 `#10` 是否栈溢出？推测极端情况可能。
2. **`DoStatus__` 的 `try-except` 是否记录异常**：完全静默，不记录。
3. **`ConsoleWrite` 非 Windows 的 UTF-8 处理**：`Write(UTF8Str)` 是否接受 UTF8String？推测接受。
4. **`InternalDoStatus` 中 FPC 与 Delphi 分支差异**：FPC 用 `ConsoleWriteLn`，Delphi 用 `WriteLn`。Delphi 的 Unicode 处理依赖 RTL。
5. **`DoStatusNoLn` 无参版本是否更新 `TriggerTime`**：调用 `GetOrCreateStatusNoLnData()`，内部更新。**是**。
6. **`DisableStatus` 是否影响正在处理中的消息**：`Status_Active__` 只在 `Do_Trigger_Event_Output_` 检查。**继续分发**。
7. **`DoStatus` 的 `format` 失败回退**：用字面量 `'format text error %s'`，不会再次失败。
8. **`AddDoStatusHook*` 与 `DeleteDoStatusHook` 的线程安全**：无锁。**必须在主线程**。
9. **`Event_Pool__.Push_To_Recycle_Pool` 与 `Free_Recycle_Pool` 的时机**：先 Free 再遍历再 Free。第一次清残留，第二次清本次。
10. **`TNo_Ln_Text_Pool__` 的自动回收阈值**：`C_Tick_Minute`（推测 60*1000）。
11. **`GetOrCreateStatusNoLnData_` 遍历时的删除**：`Push_To_Recycle_Pool` 只标记不删除。安全。
12. **`CheckDoStatus` 的 `One_Step_Status_Limit` 为 0 时的行为**：`while ... and (i < 0)` 条件立即为 False。**不处理任何消息**。
13. **`Wait_DoStatus_Queue` 的忙等开销**：10ms。经验值。
14. **`DoStatus(const v: Pointer; siz, width)` 中 `width div 2` 的语义**：`i mod (width div 2) = 0` 时换行。因为每字节 2 字符 + 空格。
15. **`TCore_Strings` 的 `Objects` 生命周期**：只读取，不释放。用户负责。
16. **`Post_To_DoStatus_Queue` 的公开性**：interface 中声明，可绕过 `OnDoStatusHook`。不推荐直接调用。
17. **`DoStatus()` 无参版本的实际用途**：手动触发队列处理。
18. **`On_Raise_Info` 钩子的签名**：`procedure RaiseInfo(const n: string)`。与 `Z.Core.On_Raise_Info` 类型 `TOn_Raise_Info` 一致。
19. **`ConsoleWrite` 中 `WriteFile` 的参数**：`Pointer(UTF8Str)^` 空字符串时安全（`Length=0` 时 `WriteFile` 忽略）。
20. **`DoStatus(v: SystemString; Args: array of const)` 中 `Format` 的异常**：保留原始格式串便于排查。

**Z.Status.Exception_Helper 额外不确定点**：

21. **`Load_Map_File_Once` 对自定义 ImageBase 的处理**：假设默认 ImageBase，ASLR 启用时可能偏移。
22. **`GetLineInfo` 在无 `-gl` 编译时的行为**：返回 False，回退原始地址。
23. **`Posix_Signal_Handler` 的 `signalhandler_t(SIG_DFL)` 转换**：FPC 版本间可能不同。
24. **`Windows_Unhandled_Filter` 链式调用**：`Prev_Unhandled_Filter` 为 nil 时返回 `EXCEPTION_CONTINUE_SEARCH`。
25. **`On_Core_Raise_Info_Detail` 的输出**：`'[Exception] Type=EZCoreError Message=''[Z.Core] %s'' Location=%s'`，其中 `'[Z.Core]'` 前缀可能重复。

---

## 第 20 章 自我检查问答

### A. Z.Status 架构（1-10）

1. Z.Status 的核心能力有哪些？
   **答**：消息队列、多钩子、异步/同步分发、无换行累积、类型化重载、控制台输出、与 Z.Core 集成。

2. Z.Status 的入口函数是？
   **答**：`DoStatus__`（所有 `DoStatus` 最终调用它）。

3. `OnDoStatusHook` 默认是什么？
   **答**：`InternalDoStatus`。

4. `InternalDoStatus` 对工作线程和主线程分别做什么？
   **答**：工作线程只入队；主线程入队后立即 `CheckDoStatus`。

5. `Event_Pool__` 是线程安全的吗？
   **答**：不是（`TBigList` 非线程安全）。注册/移除必须主线程。

6. `Event_Pool__` 移除钩子用什么机制？
   **答**：`Push_To_Recycle_Pool` 标记 + `Free_Recycle_Pool` 释放。

7. `StatusThreadID=True` 时消息如何变化？
   **答**：加 `[tid] ` 前缀，多行消息每行都加。

8. `Do_Trigger_Event_Output_` 如何处理多行消息？
   **答**：递归拆分 `#10`，每行单独分发。

9. `CheckDoStatus` 每次最多处理多少条？
   **答**：`One_Step_Status_Limit`（默认 20）。

10. `DisableStatus` 影响哪些路径？
    **答**：只影响默认的 `InternalDoStatus`。

### B. 钩子管理（11-20）

11. `AddDoStatusHook` 与 `AddDoStatusHookM` 关系？
    **答**：`AddDoStatusHook` = `AddDoStatusHookM`。

12. `TokenObj` 的作用？
    **答**：移除钩子的令牌，不参与调用。

13. 同一 `TokenObj` 能否注册多个钩子？
    **答**：能，`DeleteDoStatusHook` 会移除所有。

14. `DeleteDoStatusHook` 与 `RemoveDoStatusHook` 关系？
    **答**：别名。

15. 钩子执行顺序？
    **答**：按注册顺序。

16. 一个 `TEvent_Struct__` 中 M/C/P 都是独立 `if` 吗？
    **答**：是，但注册函数保证只有一个非 nil。

17. 钩子执行时异常如何处理？
    **答**：`try-except` 吞掉。

18. `AddDoStatusHookP` 的 `TDoStatus_P` 在 Delphi 下是什么？
    **答**：`reference to procedure`（匿名方法）。

19. FPC 下 `TDoStatus_P` 是什么？
    **答**：`procedure ... is nested`（嵌套过程）。

20. `Event_Pool__.DoFree` 做什么？
    **答**：`Dispose(Data)`。

### C. DoStatus 重载（21-35）

21. `DoStatus(v: SystemString)` 的 ID？
    **答**：0。

22. `DoStatus(v: Int64)` 内部做什么？
    **答**：`IntToStr(v)` 后调用 `DoStatus(string)`。

23. `DoStatusPtr(v)` 输出格式？
    **答**：`Format('0x%p', [v])`。

24. `DoStatus(v: TMD5)` 用什么转换？
    **答**：`umlMD5ToString(v).Text`。

25. `DoStatus(v: Pointer; siz: Integer)` 与 `DoStatus(v: Pointer; siz, width)` 的区别？
    **答**：前者单行、不带空格；后者多行、带空格。

26. `DoStatus(v: Pointer; siz, width)` 每行多少字节？
    **答**：`width div 2` 字节。

27. `DoStatus(v: TCore_Strings)` 有关联对象时输出什么？
    **答**：`'%s<%s>'`（文本 + `<类名>`）。

28. `DoStatus()` 无参版本做什么？
    **答**：只调用 `CheckDoStatus()`。

29. `DoStatus(v: SystemString; Args: array of const)` 格式化失败时？
    **答**：输出 `'format text error %s'` 并保留原格式串。

30. `DoStatus(v1, v2: SystemString)` 如何拼接？
    **答**：`v1 + v2`。

31. TPascalString 与 SystemString 重载能混用吗？
    **答**：能，隐式转换。

32. `DoStatus(v: Single)` 用什么转换？
    **答**：`FloatToStr(v)`。

33. `DoStatus(v: Double)` 同上吗？
    **答**：是。

34. `DoStatus(v: TUPascalString)` 有 3 参数版本吗？
    **答**：有（`DoStatus(v1, v2, v3: TUPascalString)`）。

35. `DoStatus__` 是公开的吗？
    **答**：是（interface 声明）。

### D. 队列与分发（36-50）

36. 消息入队用哪个函数？
    **答**：`Post_To_DoStatus_Queue`。

37. `Post_To_DoStatus_Queue` 加前缀吗？
    **答**：`StatusThreadID=True` 时加。

38. `Get_DoStatus_Queue_Num` 加锁吗？
    **答**：不加。

39. `Wait_DoStatus_Queue` 忙等间隔？
    **答**：10ms。

40. `Wait_DoStatus_Queue` 能在工作线程用吗？
    **答**：不能，会死锁（除非主线程 Check）。

41. `CheckDoStatus` 的 `Status_Critical__ = nil` 检查作用？
    **答**：finalization 期间防御。

42. `Check_Status_Critical__` 的作用？
    **答**：保证同一时刻只有一个 `CheckDoStatus` 执行。

43. `Do_Trigger_Event_Output_` 在 `Status_Critical__` 内还是外？
    **答**：外（允许钩子调用 `DoStatus`）。

44. `LastDoStatus` 何时更新？
    **答**：`Do_Trigger_Event_Output_` 中每条消息分发前。

45. `One_Step_Status_Limit = 0` 时？
    **答**：不处理任何消息。

46. `One_Step_Status_Limit = 1000` 时？
    **答**：单次最多处理 1000 条。

47. `DoStatusNoLn` 遇换行时？
    **答**：若缓冲非空，整行入队（ID=0），清空缓冲。

48. `DoStatusNoLn` 连续换行如何处理？
    **答**：合并为一个（`repeat inc(i) until`）。

49. `DoStatusNoLn` 无参版本在锁内还是外调用 `DoStatus`？
    **答**：外（避免死锁）。

50. `GetOrCreateStatusNoLnData_` 的自动回收阈值？
    **答**：`C_Tick_Minute`（1 分钟）。

### E. 启用/禁用（51-55）

51. `DisableStatus` 设什么？
    **答**：`Status_Active__ := False`。

52. `Is_DisableStatus` 返回什么？
    **答**：`not Status_Active__`。

53. 禁用时队列中的消息？
    **答**：继续保留，启用后分发。

54. 禁用时 `InternalDoStatus`？
    **答**：直接返回。

55. 替换 `OnDoStatusHook` 后 `DisableStatus` 影响？
    **答**：不影响自定义钩子。

### F. 控制台输出（56-65）

56. `ConsoleWrite` 非控制台环境？
    **答**：直接返回。

57. `ConsoleWrite` Windows 真控制台用什么？
    **答**：`WriteConsoleW`。

58. `ConsoleWrite` Windows 重定向用什么？
    **答**：`WriteFile`（UTF-8 字节）。

59. `ConsoleWriteLn` 与 `ConsoleWrite` 关系？
    **答**：`ConsoleWrite(S)` + `ConsoleWrite(sLineBreak)`。

60. `ToUTF8` FPC 分支？
    **答**：检查 `StringCodePage(S) = CP_UTF8`，是则 cast，否则 `UTF8Encode`。

61. `ToUTF8` Delphi 分支？
    **答**：`UTF8Encode(S)`。

62. `InternalDoStatus` 中控制台输出在锁内还是外？
    **答**：内（`Status_Critical__`）。

63. `InternalDoStatus` FPC 用哪个函数？
    **答**：`ConsoleWriteLn`。

64. `InternalDoStatus` Delphi 用哪个函数？
    **答**：`WriteLn`。

65. 控制台输出的 `Text_` 与钩子收到的 `Text_` 区别？
    **答**：控制台输出无 `[tid]` 前缀；钩子收到有（`StatusThreadID=True` 时）。

### G. 与 Z.Core 集成（66-75）

66. Z.Status 挂钩 `Z.Core.OnCheckThreadSynchronize` 后做什么？
    **答**：先 `CheckDoStatus`，再链式调用原钩子。

67. Z.Status 挂钩 `Z.Core.On_Raise_Info` 后做什么？
    **答**：输出 `'[Z.Core] ' + n` 到状态。

68. `Hooked_OnCheckThreadSynchronize` 的作用？
    **答**：保存原钩子，链式调用。

69. 用户直接覆盖 `Z.Core.OnCheckThreadSynchronize` 会怎样？
    **答**：破坏 Z.Status 的钩子链。

70. 正确覆盖方式？
    **答**：保存原钩子，链式调用。

71. `_DoInit` 中挂钩顺序？
    **答**：先 `OnCheckThreadSynchronize`，后 `On_Raise_Info`。

72. `_DoFree` 中恢复顺序？
    **答**：与安装相反。

73. `DoCheckThreadSynchronize` 加锁吗？
    **答**：不加（由 `CheckDoStatus` 内部加锁）。

74. `Do_RaiseInfo___` 加锁吗？
    **答**：不加（由 `DoStatus` → `InternalDoStatus` → `Post_To_DoStatus_Queue` 加锁）。

75. `On_Raise_Info` 是单指针吗？
    **答**：是，多单元注册需链式。

### H. Z.Status.Exception_Helper（76-90）

76. Exception_Helper 的定位？
    **答**：跨平台致命异常捕获单元，加入 uses 即自动安装。

77. Exception_Helper 支持哪些平台？
    **答**：Windows（SEH）、Linux/macOS/FreeBSD（POSIX 信号）、其他 no-op。

78. Delphi Windows 下源位置解析方式？
    **答**：解析 `.map` 文件（需 Detailed Map）。

79. FPC 下源位置解析方式？
    **答**：`lineinfo`（需 `-gl`）。

80. 其他平台源位置解析？
    **答**：原始 `$Address`。

81. `Emit_Fatal` 的回退机制？
    **答**：`DoStatus` → `ErrOutput`。

82. `Windows_Unhandled_Filter` 如何链式？
    **答**：调用 `Prev_Unhandled_Filter` 或返回 `EXCEPTION_CONTINUE_SEARCH`。

83. `Posix_Signal_Handler` 的重入保护？
    **答**：`In_Signal_Handler` 布尔标志。

84. 信号处理器恢复默认 disposition 后做什么？
    **答**：re-raise（让 OS 产生 core dump）。

85. Exception_Helper 注册哪个 Z.Core 钩子？
    **答**：`Z.Core.On_Raise_Info_Detail`。

86. `On_Core_Raise_Info_Detail` 输出什么？
    **答**：异常类型、消息、源位置。

87. `Load_Map_File_Once` 缓存机制？
    **答**：按可执行文件路径缓存，解析一次。

88. `Resolve_Address_To_Location` 如何匹配？
    **答**：遍历 `G_Map_Entries`，找 `Addr <= Target` 的最大项。

89. Exception_Helper 的初始化顺序？
    **答**：先 `On_Raise_Info_Detail := On_Core_Raise_Info_Detail`，再 `Install_Platform_Hooks`。

90. Exception_Helper finalization 做什么？
    **答**：`On_Raise_Info_Detail := nil`，`Uninstall_Platform_Hooks`。

### I. 综合应用（91-100）

91. 如何添加一个只处理 ID>0 的钩子？
    **答**：`AddDoStatusHookP(Self, procedure(Text_: SystemString; const ID: Integer) begin if ID > 0 then ... end)`。

92. 如何禁用状态输出？
    **答**：`DisableStatus`。

93. 如何等待队列清空？
    **答**：`Wait_DoStatus_Queue`（**只在主线程**）。

94. 如何输出内存十六进制转储？
    **答**：`DoStatus(@buffer, size, width)`（`width` 是字符数，每行 `width div 2` 字节）。

95. 如何输出 TCore_Strings？
    **答**：`DoStatus(stringList)`。

96. 如何输出 MD5？
    **答**：`DoStatus(md5Digest)`。

97. 如何格式化输出？
    **答**：`DoStatus('Value = %d', [123])`。

98. 如何编译启用源位置解析？
    **答**：Delphi 开启 Detailed Map；FPC 加 `-gl`。

99. 如何处理未处理异常？
    **答**：uses `Z.Status.Exception_Helper`，自动捕获。

100. 如何在钩子中避免递归？
     **答**：钩子中不调用 `DoStatus`；或用标志位防重入。

---

**结语**：本文档已逐行核对 `Z.Status.pas` 和 `Z.Status.Exception_Helper.pas` 的全部源码，覆盖线程安全日志、钩子机制、无换行输出、分发核心、控制台输出、与 Z.Core 集成、跨平台致命异常捕获、`.map` 解析、`lineinfo`、SEH、POSIX 信号等全部机制。若你能正确回答第 20 章全部 100 题，并能根据第 18 章安全修改源码，则视为精通这两个单元。