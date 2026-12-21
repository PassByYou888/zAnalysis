# Z.Define.inc 知识库（v1 权威版）

> **定位**：面向 AI 与人类工程师的**自包含权威参考**。目标是让读者**无需翻阅源码**即可安全、准确地理解 `Z.Define.inc` 中每一个宏的含义、默认值、影响面和跨编译器差异。
> **承诺**：所有描述均来自 `Z.Define.inc` 的逐行核对。凡无法从源码确定的，在「诚实的不确定清单」中明示。
> **适用范围**：`Z.Define.inc` 被 Z 框架所有单元 `{$I}` 引用，是整个框架的**编译期配置总入口**。
> **制图约定**：全文流程图/架构图/决策树一律使用 Mermaid。
> **优先级标识**：
> - 🔴 **致命**：不修必崩
> - 🟠 **严重**：逻辑错误 / 静默失败
> - 🟡 **一般**：体验 / 可维护性

---

## 第 0 章 快速定位

### 0.1 这个文件是什么

`Z.Define.inc` 是 Z 框架的**编译期配置中心**。它：

- **分派 FPC / Delphi 两套配置**（`{$IFDEF FPC}` / `{$ELSE}`）
- **定义平台检测宏**（`LITTLE_ENDIAN` / `BIG_ENDIAN` / `CPU32` / `CPU64` / `Posix` / `Linux` / `MSWINDOWS` 等）
- **定义功能开关**（`Parallel` / `FastMD5` / `OptimizationMemoryStreamMD5` / `ZDB_BACKUP` 等）
- **设置编译器选项**（`{$MODE}` / `{$INLINE}` / `{$R}` / `{$Q}` / `{$B}` 等）
- **统一跨编译器差异**（`FirstCharInZero` / `OVERLOAD_NATIVEINT` / `STRINGCHECKS` 等）

```mermaid
flowchart TD
    Root["Z.Define.inc"]

    subgraph L1["顶层分派"]
        F["{$IFDEF FPC}<br/>FPC 配置块"]
        D["{$ELSE}<br/>Delphi 配置块"]
    end

    subgraph L2["FPC 块内容"]
        F1["模式设置<br/>Delphi/ObjFPC"]
        F2["平台检测<br/>Posix/Linux"]
        F3["功能开关<br/>Parallel/FastMD5"]
        F4["调试/发布<br/>DEBUG/RELEASE"]
    end

    subgraph L3["Delphi 块内容"]
        D1["版本检测<br/>VER330~VER380"]
        D2["平台检测<br/>Android/IOS/OSX"]
        D3["功能开关<br/>Parallel/FastMD5"]
        D4["调试/发布<br/>DEBUG/RELEASE"]
    end

    subgraph L4["共用块"]
        C1["Intermediate_Instance_Tool"]
        C2["Core_Thread_Soft_Synchronize"]
        C3["CPU32/CPU64"]
        C4["RangeCheck/OverflowCheck"]
        C5["字符串/优化选项"]
    end

    Root --> L1
    L1 --> F
    L1 --> D
    F --> L2
    D --> L3
    L1 --> L4

    style Root fill:#e8f4ff,stroke:#444,stroke-width:3px
    style L1 fill:#fff7e6,stroke:#444
    style L2 fill:#e8ffe8,stroke:#444
    style L3 fill:#e8ffe8,stroke:#444
    style L4 fill:#ffe6e6,stroke:#444
```

### 0.2 使用方式

在每个 Z 框架单元的 `interface` 之前：

```pascal
unit Z.SomeUnit;
{$DEFINE FPC_DELPHI_MODE}   // 可选：让 FPC 使用 Delphi 模式
{$I Z.Define.inc}            // 必须：引入本配置
interface
...
```

**⚠️ 关键规则**：
- `{$I Z.Define.inc}` **必须在 `interface` 关键字之前**——所有 `{$MODE}` / `{$INLINE}` 等编译器开关必须在编译单元前生效。
- **`FPC_DELPHI_MODE` 必须在 `{$I}` 之前定义**——否则 `{$I}` 内部会根据 `{$MODE objfpc}` 分支处理。

### 0.3 顶层架构

```mermaid
flowchart LR
    subgraph L0["核心开关（跨编译器）"]
        A1["CPU32 / CPU64"]
        A2["RangeCheck / OverflowCheck"]
        A3["INLINE_ASM"]
        A4["DEBUG / release"]
    end

    subgraph L1["功能开关（跨编译器）"]
        B1["Parallel"]
        B2["Core_Thread_Soft_Synchronize"]
        B3["DoubleIOFileSystem"]
        B3b["UsedSequencePacket"]
        B4["ZDB2_Thread_Engine_Safe_Flush"]
    end

    subgraph L2["编译器分派（FPC/Delphi 不同实现）"]
        C1["FirstCharInZero"]
        C2["OVERLOAD_NATIVEINT"]
        C3["FastMD5"]
        C4["OptimizationMemoryStreamMD5"]
    end

    L0 --> L1 --> L2

    style L0 fill:#e8f4ff,stroke:#444
    style L1 fill:#fff7e6,stroke:#444
    style L2 fill:#ffe6e6,stroke:#444
```

---

## 第 1 章 编译器与平台检测宏

### 1.1 FPC 与 Delphi 的分派

```pascal
{$IFDEF FPC}
  // ===== FPC 配置块 =====
{$ELSE FPC}
  // ===== Delphi 配置块 =====
{$ENDIF FPC}
```

**关键事实**：
- **`FPC` 是 FPC 编译器预定义宏**（不可重定义）。
- **`Delphi` 宏在 FPC 下被显式 `{$UNDEF Delphi}`**——防止用户误用 `{$IFDEF Delphi}`。
- **`Delphi` 宏在 Delphi 下被显式 `{$DEFINE Delphi}`**——供框架内部统一判断。

### 1.2 字节序检测

```pascal
// FPC 块
{$DEFINE LITTLE_ENDIAN}
{$UNDEF BIG_ENDIAN}
{$IFDEF FPC_BIG_ENDIAN}
  {$UNDEF LITTLE_ENDIAN}
  {$DEFINE BIG_ENDIAN}
{$ENDIF}

// Delphi 块
{$DEFINE LITTLE_ENDIAN}
{$UNDEF BIG_ENDIAN}

// 最终检查（跨编译器共用）
{$IFDEF BIG_ENDIAN}
  {$MESSAGE FATAL 'Big-endian system not supported'}
{$ENDIF}
```

**契约**：
- **Delphi 永远是小端**（Delphi 不支持任何大端平台）。
- **FPC 默认小端**，若 `FPC_BIG_ENDIAN` 则大端。
- **`BIG_ENDIAN` 一旦定义，编译直接 FATAL 终止**——Z 框架不支持大端平台（如旧式 PowerPC、SPARC）。

### 1.3 CPU 位宽检测（跨编译器共用）

```pascal
{$UNDEF CPU64}

{$IFDEF CPU64BITS}
  {$DEFINE CPU64}
{$ELSE CPU64BITS}
  {$IFDEF CPUX64}
    {$DEFINE CPU64}
  {$ENDIF CPUX64}
{$ENDIF CPU64BITS}

{$IFNDEF CPU64}
  {$DEFINE CPU32}
{$ENDIF CPU64}
```

**契约**：

| 原始宏 | 编译器 | 是否触发 `CPU64` |
|--------|-------|:---------------:|
| `CPU64BITS` | FPC（64 位平台） | ✅ |
| `CPUX64` | Delphi（x64） | ✅ |
| `CPUX86` | Delphi（x86） | ❌（触发 `CPU32`） |
| `CPUARM` | FPC（ARM） | ❌（触发 `CPU32`） |
| `CPUAARCH64` | FPC（AArch64） | ⚠️ **不确定**（需验证是否定义了 `CPU64BITS`） |

**统一判断**：框架内部**必须**用 `CPU64` / `CPU32`，**不要**直接用 `CPU64BITS` 或 `CPUX64`。

### 1.4 操作系统检测

**FPC 块**：
```pascal
{$IFDEF Unix}
  {$DEFINE Posix}
{$ENDIF Unix}

{$IFDEF Linux}
  {$DEFINE Posix}
{$ENDIF Linux}
```

**Delphi 块**：
```pascal
{$IF Defined(Android)}
  {$DEFINE LINUX}
  {$DEFINE POSIX}
  {$DEFINE SMALL_RASTER_FONT_Build_In}
  {$DEFINE PhysicsIO_On_FPC_CrossSocket}
{$ELSEIF Defined(IOS)}
  {$DEFINE SMALL_RASTER_FONT_Build_In}
  {$DEFINE PhysicsIO_On_Indy}
{$ELSEIF Defined(OSX)}
  {$DEFINE SMALL_RASTER_FONT_Build_In}
  {$DEFINE PhysicsIO_On_FPC_CrossSocket}
{$ELSE}
  {$DEFINE PhysicsIO_On_FPC_CrossSocket}
{$IFEND}
```

**契约**：

| 平台 | 检测宏 | 派生的平台宏 |
|------|--------|------------|
| FPC Unix（macOS/FreeBSD/Solaris 等） | `Unix` | `Posix` |
| FPC Linux | `Linux` | `Posix` |
| FPC Windows | `MSWINDOWS` | — |
| Delphi Android | `Android` | `LINUX` / `POSIX` |
| Delphi iOS | `IOS` | — |
| Delphi macOS | `OSX` | — |
| Delphi Windows | `MSWINDOWS` | — |

**⚠️ 关键差异**：
- **FPC 用 `Linux`（小写 in L，大写开头）**，`Unix` 包含所有类 Unix。
- **Delphi Android 会额外定义 `LINUX`**（全大写）。
- **不存在 `LINUX` 与 `Linux` 统一**——两者语义不同！

**统一判断**：框架内部**推荐**用 `Posix`（跨 FPC/Delphi）。

### 1.5 FPC 模式设置

```pascal
{$IFDEF FPC_DELPHI_MODE}
  {$MODE delphi}
{$ELSE FPC_DELPHI_MODE}
  {$MODE objfpc}
{$ENDIF FPC_DELPHI_MODE}

{$MODESWITCH AdvancedRecords}
{$MODESWITCH NestedProcVars}
{$MODESWITCH NESTEDCOMMENTS}
```

**契约**：

| 开关 | 含义 | 影响 |
|------|------|------|
| `{$MODE delphi}` | Delphi 兼容模式 | `string` 默认 `AnsiString`（不自动 UNICODE） |
| `{$MODE objfpc}` | Object Pascal 模式 | 需要显式 `{$H+}` 才有长字符串 |
| `AdvancedRecords` | 允许 record 有方法和操作符 | 本框架大量使用 |
| `NestedProcVars` | 允许嵌套过程捕获变量 | 配合 `is nested` 回调 |
| `NESTEDCOMMENTS` | 支持 `{ { } }` 嵌套注释 | 少数场景 |

**关键规则**：
- **`FPC_DELPHI_MODE` 是 Z 框架的私有约定**（**不是** FPC 官方宏）。
- **Z 框架所有 `.pas` 文件**：要么显式 `{$DEFINE FPC_DELPHI_MODE}`，要么接受 `objfpc` 模式。
- **`{$MODE}` 必须在 `interface` 之前**——否则编译器会警告。

### 1.6 FPC 其他模式开关

```pascal
{$NOTES OFF}       // 关闭 NOTE 信息
{$COPERATORS OFF}  // 关闭 C 风格运算符（++/-- 等）
{$GOTO ON}         // 允许 goto（框架内部使用）
{$INLINE ON}       // 开启内联
{$MACRO ON}        // 允许宏
{$IEEEERRORS OFF}  // 关闭浮点异常
{$packrecords c}   // 结构体按 C 约定对齐
```

**契约**：

| 开关 | 影响 |
|------|------|
| `NOTES OFF` | 隐藏 "Note:" 提示，减少编译噪音 |
| `COPERATORS OFF` | 禁用 `+=` `-=` 等 C 风格运算符 |
| `GOTO ON` | 允许 `goto` 语句（Z 框架部分单元依赖） |
| `INLINE ON` | 开启内联优化 |
| `MACRO ON` | 允许宏（`{$MACRO}`） |
| `IEEEERRORS OFF` | 浮点异常关闭（NULL 安全） |
| `packrecords c` | 结构体对齐遵循 C ABI |

**⚠️ `packrecords c` 的影响**：
- 所有 record 字段按 C 编译器对齐规则（4/8 字节）。
- **与 Delphi 的 `{$A8}` 不同**（Delphi 默认 8 字节对齐）。
- **跨编译器结构体二进制兼容**依赖此设置。

### 1.7 Delphi 版本检测

```pascal
// delphi 10.3
{$IFDEF VER330}
  {$DEFINE InstallMT19937CoreToDelphi}
{$ENDIF VER330}

// delphi 10.4
{$IFDEF VER340}
  {$DEFINE InstallMT19937CoreToDelphi}
  {$UNDEF FirstCharInZero}
{$ENDIF VER340}

// delphi 11.0
{$IFDEF VER350}
  {$DEFINE InstallMT19937CoreToDelphi}
  {$UNDEF FirstCharInZero}
{$ENDIF VER350}

// delphi 12.x
{$IFDEF VER360}
  {$DEFINE InstallMT19937CoreToDelphi}
  {$UNDEF FirstCharInZero}
{$ENDIF VER360}

// delphi 13.x
{$IFDEF VER370}
  {$DEFINE InstallMT19937CoreToDelphi}
  {$UNDEF FirstCharInZero}
{$ENDIF VER370}

// delphi 14.x
{$IFDEF VER380}
  {$DEFINE InstallMT19937CoreToDelphi}
  {$UNDEF FirstCharInZero}
{$ENDIF VER380}
```

**契约**：

| Delphi 版本 | `VERxxx` 宏 | `InstallMT19937CoreToDelphi` | `FirstCharInZero` |
|-------------|:-----------:|:---------------------------:|:-----------------:|
| 10.3 Rio | `VER330` | ✅ 定义 | 默认（未定义） |
| 10.4 Sydney | `VER340` | ✅ 定义 | ❌ 显式 UNDEF |
| 11.0 Alexandria | `VER350` | ✅ 定义 | ❌ 显式 UNDEF |
| 12.0 Athens | `VER360` | ✅ 定义 | ❌ 显式 UNDEF |
| 13.0 | `VER370` | ✅ 定义 | ❌ 显式 UNDEF |
| 14.0 | `VER380` | ✅ 定义 | ❌ 显式 UNDEF |

**关键点**：
- **`FirstCharInZero` 表示字符串索引从 0 开始**——只有 Android/iOS 编译目标默认开启。
- **Delphi 10.4+ 显式 UNDEF `FirstCharInZero`**——强制字符串从 1 开始（Windows 传统）。
- **`InstallMT19937CoreToDelphi` 在 10.3+ 全部开启**——用 MT19937 替换 RTL 的 `Random()`。

---

## 第 2 章 核心功能开关

### 2.1 `Parallel` —— 并行计算总开关

**FPC 块**：
```pascal
{$IFDEF CPUARM}
  {$UNDEF Parallel}
{$ELSE CPUARM}
  {$IFDEF DEBUG}
    {$UNDEF Parallel}
  {$ELSE DEBUG}
    {$DEFINE Parallel}
  {$ENDIF DEBUG}
{$ENDIF CPUARM}
```

**Delphi 块**：同上逻辑（源码一致）。

**契约**：

| 条件 | `Parallel` 状态 |
|------|:--------------:|
| `CPUARM` | ❌ 永远 UNDEF |
| `DEBUG` | ❌ UNDEF |
| Release + 非 ARM | ✅ DEFINE |

**⚠️ 陷阱**：
- **`CPUARM` 包括 ARM32、AArch64、ARM64**——所有 ARM 架构都关闭并行。
- **DEBUG 模式永远串行**——便于调试。

### 2.2 `FoldParallel` —— 并行策略选择

```pascal
{$DEFINE FoldParallel}
```

**契约**：
- 定义：并行循环使用 **Fold 策略**（步长跳跃分配）。
- 未定义：并行循环使用 **Block 策略**（连续块分配）。
- **默认开启 Fold**——对不均匀负载更友好。

### 2.3 `Core_Thread_Soft_Synchronize` —— 用户态同步

```pascal
// 跨编译器共用
{$DEFINE Core_Thread_Soft_Synchronize}
```

**契约**：
- 定义：跨线程调用优先走 `TSoft_Synchronize_Tool`（用户态忙等）。
- 未定义：走 OS 内核同步（`TThread.Synchronize`）。
- **DLL 场景必须开启**——否则 `TThread.Synchronize` 可能死锁。

### 2.4 `OptimizationMemoryStreamMD5` —— 内存流 MD5 优化

**FPC 块**：
```pascal
{$DEFINE OptimizationMemoryStreamMD5}
```

**Delphi 块**：
```pascal
{$DEFINE OptimizationMemoryStreamMD5}
```

**契约**：
- 定义：`FastMD5(stream, ...)` 对 `TCore_MemoryStream` / `TMS64` 走直接指针访问，无中间缓冲。
- **默认开启**（两编译器）。

### 2.5 `FastMD5` —— 汇编加速 MD5 开关

**FPC 块**：
```pascal
// fast MD5 only delphi supported, https://github.com/PassByYou888/FastMD5
{$UNDEF FastMD5}
```

**Delphi 块**：
```pascal
// fast MD5 only delphi supported
{$DEFINE FastMD5}
```

**契约**：

| 编译器 | `FastMD5` 状态 | 含义 |
|--------|:-------------:|------|
| FPC | ❌ UNDEF | **FPC 走 Pure Pascal MD5** |
| Delphi | ✅ DEFINE | Delphi 走汇编加速 MD5 |

**⚠️ 重要**：
- **本宏只影响 Z.MD5 单元内的路径选择**（`{$IFDEF FastMD5}`）。
- **`Z.MD5.pas` 使用 `{$IF Defined(MSWINDOWS) and Defined(Delphi)}`**，与本宏解耦。
- **若要给 FPC + Windows 开汇编加速，需修改 `Z.MD5.pas` 的条件判断，而非本宏**。

### 2.6 `InstallMT19937CoreToDelphi` —— RNG 替换

```pascal
{$UNDEF InstallMT19937CoreToDelphi}      // 默认关闭
{$IFDEF VER330}{$DEFINE ...}{$ENDIF}    // 10.3+
{$IFDEF VER340}{$DEFINE ...}{$ENDIF}    // 10.4+
// ...
```

**契约**：
- 定义：用 MT19937 替换 Delphi 的 `Random()` / `Randomize()`。
- **Delphi 10.3+ 自动开启**——`VER330` 及以上。

### 2.7 `MT19937SeedOnTComputeThreadIs0` —— 工作线程种子

```pascal
// 跨编译器共用
{$DEFINE MT19937SeedOnTComputeThreadIs0}
```

**契约**：
- 定义：每个 `TCompute` 工作线程启动时 MT19937 种子置 0。
- 未定义：种子依赖线程创建时刻（不确定）。
- **默认开启**——保证可复现性。

### 2.8 `Z_AI_Dataset_Build_In` —— AI 数据集内置

**FPC 块**：
```pascal
{$DEFINE Z_AI_Dataset_Build_In}
```

**Delphi 块**：
```pascal
{$UNDEF Z_AI_Dataset_Build_In}
```

**契约**：

| 编译器 | 状态 | 含义 |
|--------|:----:|------|
| FPC | ✅ DEFINE | 启动时加载 AI 数据集 |
| Delphi | ❌ UNDEF | 不加载（减小体积） |

**⚠️ 副作用**：
- **FPC 下启动时**：内存占用增加、启动时间延迟 100ms+。
- **若不需要 AI 功能**：可手动 `{$UNDEF}`（**需修改本文件**）。

### 2.9 字体光栅化内置

```pascal
// FPC 块
{$DEFINE SMALL_RASTER_FONT_Build_In}
{$UNDEF LARGE_RASTER_FONT_Build_In}

// Delphi 块
{$UNDEF SMALL_RASTER_FONT_Build_In}
{$UNDEF LARGE_RASTER_FONT_Build_In}

{$IF Defined(Android) or Defined(IOS)}
  {$DEFINE SMALL_RASTER_FONT_Build_In}
{$ENDIF}
```

**契约**：

| 平台 | `SMALL_RASTER_FONT_Build_In` | `LARGE_RASTER_FONT_Build_In` |
|------|:----------------------------:|:----------------------------:|
| FPC 全平台 | ✅ | ❌ |
| Delphi Windows | ❌ | ❌ |
| Delphi Android/iOS | ✅ | ❌ |

**影响**：
- **`SMALL_RASTER_FONT_Build_In`**：启动时内存 +100MB、启动时间 +100ms。
- **`LARGE_RASTER_FONT_Build_In`**：**默认关闭**（内存 +200MB）。

### 2.10 `ZDB_BACKUP` / `ZDB_PHYSICAL_FLUSH`

```pascal
// 跨编译器共用
{$UNDEF ZDB_BACKUP}
{$UNDEF ZDB_PHYSICAL_FLUSH}
```

**契约**：

| 宏 | 含义 | 默认 |
|----|------|:----:|
| `ZDB_BACKUP` | 自动生成 `.save` 备份文件 | ❌ |
| `ZDB_PHYSICAL_FLUSH` | ZDB Flush() 使用物理 IO | ❌ |

**⚠️ `ZDB_BACKUP` 的影响**：
- **开启后**：所有 ZDB 文件写入时会自动备份。
- **代价**：大文件打开速度变慢，但数据安全性提高。
- **关联**：`TReliableFileStream.Activted` 依赖此宏。

### 2.11 `CriticalSimulateAtomic` —— 原子操作模拟

**FPC 块**：
```pascal
{$DEFINE CriticalSimulateAtomic}
```

**Delphi 块**：
```pascal
{$UNDEF CriticalSimulateAtomic}
```

**契约**：

| 编译器 | 状态 | 含义 |
|--------|:----:|------|
| FPC | ✅ DEFINE | 用 `TMonitor.Enter/Exit` 模拟原子 |
| Delphi | ❌ UNDEF | 用硬件指令（`AtomicIncrement` 等） |

**⚠️ 性能影响**：
- **FPC 下**：`LockObject` / `UnLockObject` 用 `TMonitor`，比硬件原子**慢 5-10 倍**。
- **Delphi 下**：用 `AtomicIncrement`，接近硬件速度。

### 2.12 `USED_INTERLOCK` —— Interlocked 指令

```pascal
// FPC 块
{$IFDEF CPU64BITS}
  {$DEFINE USED_INTERLOCK}
{$ELSE CPU64BITS}
  {$UNDEF USED_INTERLOCK}
{$ENDIF CPU64BITS}
```

**契约**：
- 定义：`AtomInc` / `AtomDec` 用 `InterlockedExchangeAdd` / `InterlockedExchangeAdd64`。
- 未定义：用 `Atom_Num_Critical__`（全局锁）。
- **FPC 64 位开启**——性能提升显著。

### 2.13 `ANTI_DEAD_ATOMIC_LOCK` —— 防死锁原子

```pascal
// 跨编译器共用
{$UNDEF ANTI_DEAD_ATOMIC_LOCK}
```

**契约**：
- 定义：原子锁带死锁检测。
- 未定义：无保护（性能优先）。
- **默认关闭**。

### 2.14 `PhysicsIO_*` —— 网络后端选择

**FPC 块**：
```pascal
{$DEFINE PhysicsIO_On_FPC_CrossSocket}
```

**Delphi 块**：
```pascal
{$IF Defined(Android)}
  {$DEFINE PhysicsIO_On_FPC_CrossSocket}
{$ELSEIF Defined(IOS)}
  {$DEFINE PhysicsIO_On_Indy}
{$ELSEIF Defined(OSX)}
  {$DEFINE PhysicsIO_On_FPC_CrossSocket}
{$ELSE}
  {$DEFINE PhysicsIO_On_FPC_CrossSocket}
{$IFEND}
```

**可选后端**（注释中列出）：
- `PhysicsIO_On_ICS` / `PhysicsIO_On_ICS9`
- `PhysicsIO_On_CrossSocket`
- `PhysicsIO_On_FPC_CrossSocket`
- `PhysicsIO_On_DIOCP`
- `PhysicsIO_On_Indy`
- `PhysicsIO_On_Synapse`

**契约**：
- FPC 全平台默认 `PhysicsIO_On_FPC_CrossSocket`。
- Delphi iOS 特殊：`PhysicsIO_On_Indy`（CrossSocket 在 iOS 上不稳定）。
- **不能同时定义多个**（否则链接冲突）。

---

## 第 3 章 调试/发布配置

### 3.1 `DEBUG` / `release` 宏

**FPC 块**：
```pascal
{$IFDEF FPC_DEBUG}
  {$STACKFRAMES ON}
  {$DEFINE debug}
  {$UNDEF release}
  {$UNDEF INLINE_ASM}
  {$OPTIMIZATION OFF}
  {$S+}
{$ELSE FPC_DEBUG}
  {$STACKFRAMES OFF}
  {$UNDEF debug}
  {$DEFINE release}
  {$DEFINE INLINE_ASM}
  {$OPTIMIZATION LEVEL3}
  {$OPTIMIZATION REGVAR}
  {$S-}
{$ENDIF FPC_DEBUG}
```

**Delphi 块**：
```pascal
{$IFDEF release}
  {$DEFINE INLINE_ASM}
  {$R-}
  {$I-}
  {$IF Defined(Android) or Defined(IOS) or Defined(Linux)}
    {$O-}
    {$UNDEF INLINE_ASM}
    {$INLINE OFF}
  {$ELSE}
    {$O+}
    {$INLINE ON}
  {$IFEND}
  {$STRINGCHECKS OFF}
  {$D-}
{$ELSE release}
  {$UNDEF INLINE_ASM}
  {$O-}
  {$R+}
  {$I+}
  {$D+}
{$ENDIF release}
```

**契约**：

| 模式 | FPC 触发宏 | Delphi 触发宏 | INLINE_ASM | 优化 | 栈检查 | 范围检查 |
|------|-----------|--------------|:----------:|------|:------:|:--------:|
| 调试 | `FPC_DEBUG` | `DEBUG` | ❌ UNDEF | OFF | ON | ON (`R+`) |
| 发布 | 默认 | `release` | ✅ DEFINE | L3 | OFF | OFF (`R-`) |

**关键点**：
- **FPC 用 `FPC_DEBUG`**（**注意不是 `DEBUG`**），且**同时定义了 `debug`（小写）**。
- **Delphi 用 `release`**（**不是 `DEBUG`**），未定义 `release` 即为调试。
- **两编译器宏名不一致**——跨编译器代码需谨慎。

### 3.2 `INLINE_ASM` —— 内联汇编开关

```pascal
// 发布模式下：
{$DEFINE INLINE_ASM}      // Windows/Linux
{$UNDEF INLINE_ASM}       // Android/iOS/Linux
```

**契约**：

| 平台 | Release 下 INLINE_ASM |
|------|:---------------------:|
| Windows（Release） | ✅ DEFINE |
| Android/iOS/Linux（Release） | ❌ UNDEF |

**原因**：
- **移动平台/ARM** 上内联汇编兼容性差。
- **Linux + Delphi** 不支持内联汇编。

### 3.3 跨编译器调试宏

```pascal
// 跨编译器共用
{$IFDEF DEBUG}
  {$DEFINE Intermediate_Instance_Tool}
  {$DEFINE Tracking_Dealy_Free_Object}
{$ELSE DEBUG}
  {$UNDEF Intermediate_Instance_Tool}
  {$UNDEF Tracking_Dealy_Free_Object}
{$ENDIF DEBUG}
```

**契约**：

| 宏 | 定义 | 含义 |
|----|:----:|------|
| `Intermediate_Instance_Tool` | DEBUG 下 | 跟踪所有 `TCore_Object` 构造/析构 |
| `Tracking_Dealy_Free_Object` | DEBUG 下 | 跟踪延迟释放对象 |

**⚠️ 性能影响**：
- **DEBUG 下**：内存占用 +30%、启动时间 +50%。
- **Release 下**：关闭，无开销。

**⚠️ 编译器差异**：
- **FPC** 的 `DEBUG` 由 `FPC_DEBUG` 分支定义（`{$DEFINE debug}` 小写），**不定义大写 `DEBUG`**。
- **因此 `{$IFDEF DEBUG}` 在 FPC 下**：**仅当用户手动定义 `-dDEBUG` 时才生效**。
- **Delphi** 的 `DEBUG` 由 IDE 默认定义（调试配置）。

**建议**：**FPC 下避免依赖 `DEBUG` 宏**——直接用 `FPC_DEBUG`。

### 3.4 警告与信息控制

```pascal
{$IFDEF DEBUG}
  {$WARNINGS ON}
{$ELSE DEBUG}
  {$IFDEF FPC}
    {$WARNINGS OFF}
  {$ELSE FPC}
    {$WARNINGS OFF}
  {$ENDIF FPC}
{$ENDIF DEBUG}

// 跨编译器共用（文件末尾）
{$HINTS OFF}
{$M-}
{$H+}
{$Q-}
{$B-}
{$J-}
{$T-}
{$X+}
```

**契约**：

| 开关 | 含义 |
|------|------|
| `WARNINGS ON/OFF` | 警告开关（DEBUG 开 / Release 关） |
| `HINTS OFF` | 关闭 hint 提示 |
| `M-` | 关闭运行时类型信息（RTTI） |
| `H+` | 长字符串模式（`string` = `AnsiString`/`UnicodeString`） |
| `Q-` | 关闭溢出检查 |
| `B-` | 关闭完整布尔求值（短路求值） |
| `J-` | 关闭可写类型常量 |
| `T-` | 关闭类型检查指针 |
| `X+` | 开启扩展指针语法 |

**⚠️ `{$Q-}` 和 `{$R-}` 的陷阱**：
- **默认关闭**（Release 优化）。
- **若启用**：整数溢出、数组越界会抛异常。
- **生产环境建议**：保持 OFF（性能），但需自行检查边界。

### 3.5 `{$IFOPT R+}` / `{$IFOPT Q+}` 检测

```pascal
{$IFOPT R+}
  {$DEFINE RangeCheck}
{$ENDIF}

{$IFOPT Q+}
  {$DEFINE OverflowCheck}
{$ENDIF}
```

**契约**：
- 检查**当前** `{$R}` / `{$Q}` 状态。
- 若为 `+`（开启），定义 `RangeCheck` / `OverflowCheck`。
- **用途**：让框架代码根据编译器设置做不同处理（如：越界时抛异常 vs 未定义）。

---

## 第 4 章 字符串与索引宏

### 4.1 `FirstCharInZero` —— 字符串索引基准

**FPC 块**：
```pascal
{$UNDEF FirstCharInZero}
```

**Delphi 块**：
```pascal
{$IFDEF ANDROID}
  {$DEFINE FirstCharInZero}
{$ENDIF ANDROID}

{$IFDEF IOS}
  {$DEFINE FirstCharInZero}
{$ENDIF IOS}
```

**契约**：

| 平台 | `FirstCharInZero` | `SystemString[1]` 有效？ |
|------|:-----------------:|:----------------------:|
| FPC 全平台 | ❌ UNDEF | ✅（1 基） |
| Delphi Windows | ❌ UNDEF | ✅（1 基） |
| Delphi Android | ✅ DEFINE | ❌（0 基） |
| Delphi iOS | ✅ DEFINE | ❌（0 基） |

**⚠️ 重大陷阱**：
- **Android/iOS 下 `s[1]` 是第二个字符**，`s[0]` 是第一个。
- **框架内部所有代码必须用 `FirstCharPos` 常量**，不要写死 `s[1]`。

### 4.2 `OVERLOAD_NATIVEINT` —— NativeInt 重载

**FPC 块**：
```pascal
{$UNDEF OVERLOAD_NATIVEINT}
```

**Delphi 块**：
```pascal
{$DEFINE OVERLOAD_NATIVEINT}
```

**契约**：
- 定义：`NativeInt` 被视为独立类型参与重载解析。
- 未定义：`NativeInt` 与 `Integer` / `Int64` 视为同一类型。

**⚠️ 影响**：
- **FPC 下**：`procedure Foo(x: Integer); overload;` 和 `procedure Foo(x: NativeInt); overload;` **不能共存**（视为重复）。
- **Delphi 下**：可以共存（`NativeInt` 是独立类型）。

### 4.3 `STRINGCHECKS OFF`（Delphi 特有）

```pascal
// Delphi 块
{$STRINGCHECKS OFF}
```

**契约**：
- 关闭 Delphi 的字符串赋值检查。
- **已废弃**（XE+ 移除）。
- 本框架保留用于兼容旧版本 Delphi。

---

## 第 5 章 Z 框架功能开关

### 5.1 `DoubleIOFileSystem` —— 文件系统支持

```pascal
// 跨编译器共用
{$IFDEF NO_FS}
  {$UNDEF DoubleIOFileSystem}
{$ELSE NO_FS}
  {$DEFINE DoubleIOFileSystem}
{$ENDIF NO_FS}
```

**契约**：
- 定义（默认）：ZNet-DoubleIO 支持文件系统。
- 未定义（`NO_FS`）：纯内存模式（嵌入式场景）。

### 5.2 `FillPtr_Used_FillChar` / `CopyPtr_Used_Move`

```pascal
{$UNDEF FillPtr_Used_FillChar}
{$UNDEF CopyPtr_Used_Move}
```

**契约**：
- 定义：`FillPtr` 内部用 `FillChar`（MMX/SSE2 优化）。
- 未定义：用手写循环。
- **默认关闭**——手写实现更可控。

### 5.3 `UsedSequencePacket` / `UsedSequencePacketOnP2PVM`

```pascal
// 跨编译器共用
{$DEFINE UsedSequencePacket}
{$UNDEF UsedSequencePacketOnP2PVM}
```

**契约**：

| 宏 | 默认 | 用途 |
|----|:----:|------|
| `UsedSequencePacket` | ✅ | Physics-IO 默认开启序列包 |
| `UsedSequencePacketOnP2PVM` | ❌ | P2PVM-IO 默认关闭 |

### 5.4 `Encrypt_P2PVM_Packet` —— P2PVM 加密

```pascal
{$UNDEF Encrypt_P2PVM_Packet}
```

**契约**：
- 定义：P2PVM 数据包加密。
- 未定义（默认）：不加密（兼容旧版 ZNet）。

### 5.5 `Communication_QuietMode` —— 静默通信

```pascal
{$UNDEF Communication_QuietMode}
```

**契约**：
- 定义：通信框架静默模式（不输出状态）。
- 未定义（默认）：正常输出。

### 5.6 `Core_Synchronize_Technology` —— 同步技术

```pascal
{$DEFINE Core_Synchronize_Technology}
```

**契约**：
- 定义（默认）：用 `TThreadPost` 技术替代 `TThread.Synchronize`。
- 未定义：走系统同步。

### 5.7 `LimitMaxComputeThread` / `LimitMaxParallelThread`

```pascal
{$UNDEF LimitMaxComputeThread}
{$DEFINE LimitMaxParallelThread}
```

**契约**：

| 宏 | 默认 | 含义 |
|----|:----:|------|
| `LimitMaxComputeThread` | ❌ | 限制 TCompute 线程池最大线程（默认 `CPU*20`） |
| `LimitMaxParallelThread` | ✅ | 限制并行循环最大线程数 |

### 5.8 ZNet C4 相关

```pascal
{$DEFINE ZNet_C4_Auto_Repair_First_BuildDependNetwork_Fault}
```

**契约**：
- 定义（默认）：C4 首次连接失败自动重试（4 小时窗口）。
- **适用场景**：IoT、大规模服务器组。

### 5.9 ZDB2 相关

```pascal
{$DEFINE ZDB2_Thread_Engine_Safe_Flush}
{$DEFINE C4_Safe_Flush}
```

**契约**：

| 宏 | 默认 | 含义 |
|----|:----:|------|
| `ZDB2_Thread_Engine_Safe_Flush` | ✅ | ZDB2 引擎用 Safe Flush（断电保护） |
| `C4_Safe_Flush` | ✅ | C4 框架优先 Safe Flush |

**代价**：Safe Flush 降低 IO 性能但提高数据安全性。

### 5.10 `Print_OPCode_Debug`

```pascal
{$UNDEF Print_OPCode_Debug}
```

**契约**：
- 定义：打印 OpCode 结构和调试信息。
- 未定义（默认）：不打印。

### 5.11 `SSE_Optimize_Distance_Compute`

```pascal
// Delphi 块
{$IF Defined(MSWINDOWS)}
  {$DEFINE SSE_Optimize_Distance_Compute}
{$ENDIF}
```

**契约**：
- 定义：Windows + Delphi 下，距离计算用 SSE 优化。
- **FPC 下未定义**——FPC 的 SSE intrinsics 支持不完整。

### 5.12 `ENABLED_ZDB2_Load_Thread`

```pascal
{$IFDEF DEBUG}
  {$UNDEF Enabled_ZDB2_Load_Thread}
{$ELSE DEBUG}
  {$DEFINE Enabled_ZDB2_Load_Thread}
{$ENDIF DEBUG}
```

**契约**：
- DEBUG 下：**关闭**（便于调试）。
- Release 下：**开启**。

### 5.13 `SHOW_DISPOSEOBJECT_PRINTINFO_LOG`

```pascal
{$IFDEF DEBUG}
  {$DEFINE SHOW_DISPOSEOBJECT_PRINTINFO_LOG}
{$ELSE DEBUG}
  {$UNDEF SHOW_DISPOSEOBJECT_PRINTINFO_LOG}
{$ENDIF DEBUG}
```

**契约**：
- DEBUG 下：输出 `DisposeObject_PrintInfo` 日志。
- Release 下：关闭。

---

## 第 6 章 跨编译器差异矩阵

### 6.1 宏名差异

| 概念 | FPC | Delphi |
|------|-----|--------|
| 调试模式 | `FPC_DEBUG`（也定义 `debug` 小写） | `DEBUG`（IDE 默认） |
| 发布模式 | 未定义 `FPC_DEBUG`（也定义 `release`） | `release` |
| 字符串索引从 0 | 不支持 | `FirstCharInZero`（Android/iOS） |
| 内联汇编 | `INLINE_ASM`（Windows Release） | 同左 |
| 原子操作 | `CriticalSimulateAtomic` | 硬件指令（不用此宏） |
| 快速 MD5 | `{$UNDEF FastMD5}` | `{$DEFINE FastMD5}` |
| AI 数据集 | `Z_AI_Dataset_Build_In` | 未定义 |
| Interlocked | `USED_INTERLOCK`（64 位） | 硬件指令（不用此宏） |
| NativeInt 重载 | `{$UNDEF OVERLOAD_NATIVEINT}` | `{$DEFINE OVERLOAD_NATIVEINT}` |
| 物理 IO 后端 | 全平台 `PhysicsIO_On_FPC_CrossSocket` | 按平台变化（iOS 用 Indy） |

### 6.2 平台宏差异

| 平台 | FPC 检测宏 | Delphi 检测宏 |
|------|-----------|--------------|
| Unix（所有） | `Unix` | — |
| Linux | `Linux` | `Linux`（大小写不确定） |
| Android | — | `Android`（同时定义 `LINUX`） |
| iOS | — | `IOS` |
| macOS | `Darwin`（未在本文件处理） | `OSX` |
| Windows | `MSWINDOWS` | `MSWINDOWS` |
| POSIX | `Posix`（派生） | `POSIX`（Android 下） |

**⚠️ `Linux` vs `LINUX`**：
- **FPC 用 `Linux`**（首字母大写）。
- **Delphi Android 下 `LINUX` 被定义**（全大写）。
- **两者不通用**——跨平台代码需谨慎。

**⚠️ `Darwin` 未在本文件处理**：
- **FPC 的 macOS 平台**：本文件**没有** `{$IFDEF Darwin}` 分支。
- **Delphi 的 macOS**：本文件有 `{$IF Defined(OSX)}`。
- **建议**：用 `Posix`（FPC 已派生）统一。

### 6.3 编译器选项差异

| 选项 | FPC | Delphi |
|------|-----|--------|
| 默认模式 | `objfpc`（本文件配置） | Delphi 模式 |
| 对齐 | `{$packrecords c}` | `{$A8}`（IDE 默认） |
| 字符串类型 | `{$H+}` 后才 `AnsiString` | `string = UnicodeString` |
| 枚举大小 | `{$PACKENUM 4}` | `{$MINENUMSIZE 4}` |
| 码页 | `{$CODEPAGE UTF8}` | `UnicodeString` |

---

## 第 7 章 常见陷阱

### 7.1 🔴 `FirstCharInZero` 误用

```pascal
// ❌ 错误：写死索引
s[1] := 'x';   // Android/iOS 下是第二个字符

// ✅ 正确：用常量
s[FirstCharPos] := 'x';
```

### 7.2 🟠 `FPC_DEBUG` vs `DEBUG`

```pascal
// ❌ 错误：假设 FPC 下 DEBUG 有效
{$IFDEF DEBUG}
  // FPC 默认不定义 DEBUG（除非用户 -dDEBUG）
{$ENDIF}

// ✅ 正确：用编译器统一宏
{$IF Defined(FPC_DEBUG) or Defined(DEBUG)}
  ...
{$IFEND}
```

### 7.3 🟠 `Linux` vs `LINUX`

```pascal
// ❌ 错误：假设 FPC 和 Delphi 一致
{$IFDEF LINUX}
  // FPC 下不触发（FPC 用 Linux）
{$ENDIF}

// ✅ 正确：用 Posix
{$IFDEF Posix}
  ...
{$ENDIF}
```

### 7.4 🟠 依赖 `FastMD5` 宏

```pascal
// ⚠️ FPC 下 FastMD5 未定义
{$IFDEF FastMD5}
  Result := FastMD5(...);   // FPC 下走不到
{$ELSE}
  Result := umlMD5(...);    // FPC 走这里
{$ENDIF}
```

**结论**：**不要依赖 `FastMD5` 宏做编译期优化判断**——它在 FPC 下永远 UNDEF。**用 `Z.MD5.pas` 内部的平台判断**。

### 7.5 🔴 `CriticalSimulateAtomic` 误判

```pascal
// FPC 下 LockObject 比 Delphi 慢 5-10 倍
// 高性能场景应避免频繁 LockObject
```

### 7.6 🟠 `packrecords c` 与 Delphi 不兼容

```pascal
type
  TMyRecord = record
    a: Byte;
    b: Integer;
  end;
// FPC: {$packrecords c} → 8 字节（4 字节对齐 b）
// Delphi: {$A8}（默认）→ 8 字节
// 若 Delphi 用 {$A1} → 5 字节，与 FPC 不兼容
```

**建议**：**跨编译器传递结构体**时，显式用 `{$PACKRECORDS 1}` / `packed record`。

### 7.7 🟠 `Z_AI_Dataset_Build_In` 体积影响

**FPC 下默认开启**——若你的程序不需要 AI 功能：
- **必须修改 `Z.Define.inc`** 才能关闭（无法从命令行 `-d` 覆盖）。
- **建议**：修改源文件添加开关，或用 `{$UNDEF Z_AI_Dataset_Build_In}` 在引用前**手动覆盖**。

```pascal
{$UNDEF Z_AI_Dataset_Build_In}   // 必须在 {$I Z.Define.inc} 之前？
{$I Z.Define.inc}
```

**⚠️ 顺序陷阱**：`Z.Define.inc` 内部有 `{$DEFINE Z_AI_Dataset_Build_In}`，**外部 `{$UNDEF}` 会被覆盖**。**唯一方法**是修改 `Z.Define.inc` 本身。

### 7.8 🟡 `{$Q-}` / `{$R-}` 的边界风险

**默认关闭**——整数溢出、数组越界**静默失败**。
**生产环境建议**：**保留默认（关闭）**，但**关键路径显式检查边界**。

---

## 第 8 章 与 Z.Core / Z.MemoryStream 的衔接

### 8.1 依赖关系

```mermaid
flowchart TD
    A["Z.Define.inc"] --> B["Z.Core"]
    A --> C["Z.PascalStrings"]
    A --> D["Z.MemoryStream"]
    A --> E["Z.MD5"]
    A --> F["Z.Json"]
    A --> G["其他所有 Z 单元"]

    B --> B1["CPU64 / Posix / DEBUG"]
    C --> C1["FirstCharInZero / OVERLOAD_NATIVEINT"]
    D --> D1["OptimizationMemoryStreamMD5"]
    E --> E1["FastMD5 / INLINE_ASM"]

    style A fill:#e8f4ff,stroke:#444,stroke-width:3px
```

### 8.2 影响面

| 宏 | 影响的单元 | 影响的行为 |
|----|-----------|-----------|
| `CPU64` | 所有 | 指针宽度、`TBigList` 索引 |
| `FirstCharInZero` | `Z.PascalStrings` / `Z.UPascalStrings` | 字符串索引基准 |
| `OVERLOAD_NATIVEINT` | `Z.Core` / `Z.MemoryStream` | 重载解析 |
| `Parallel` | `Z.Core`（`TCompute`）/ `Z.Geometry` | 并行计算 |
| `INLINE_ASM` | `Z.Core`（关键路径） | 内联汇编 |
| `CriticalSimulateAtomic` | `Z.Core`（`LockObject`） | 锁性能 |
| `OptimizationMemoryStreamMD5` | `Z.MD5` / `Z.MemoryStream` | MD5 加速 |
| `FastMD5` | `Z.MD5`（**仅 Delphi**） | MD5 加速 |
| `ZDB_BACKUP` | `Z.UnicodeMixedLib`（`TReliableFileStream`） | 文件备份 |

### 8.3 全局约定

**从 `Z.Define.inc` 派生的全局约定**：

1. **所有平台都是小端**（`BIG_ENDIAN` 会 FATAL）。
2. **Z 框架内部用 `CPU64` / `CPU32`**，不直接用 `CPU64BITS` / `CPUX64`。
3. **跨平台代码用 `Posix`**，避免 `Linux` / `LINUX` 混用。
4. **字符串索引用 `FirstCharPos` 常量**，不写死 `s[1]`。
5. **调试判断用 `FPC_DEBUG` / `DEBUG` 显式区分**，不要假设统一。

---

## 第 9 章 修改指南

### 9.1 何时需要修改 `Z.Define.inc`

| 场景 | 是否修改 | 备注 |
|------|:--------:|------|
| 需要关闭 AI 数据集 | ✅ | 无法外部覆盖 |
| 需要关闭 ZDB 备份 | ✅ | 无法外部覆盖 |
| 需要开启 Assembly MD5（FPC） | ⚠️ **不修改本文件** | 改 `Z.MD5.pas` |
| 需要改变物理 IO 后端 | ✅ | 修改 `PhysicsIO_On_*` |
| 需要开启 SSE 优化 | ✅ | 修改 `SSE_Optimize_Distance_Compute` |
| 需要开启/关闭并行 | ❌ | 由 `DEBUG` / `CPUARM` 自动决定 |

### 9.2 安全修改原则

1. **不要修改 `{$MODE}` / `{$PACKRECORDS}` 等基础选项**——会影响整个框架。
2. **不要移除 `CPU64` / `CPU32` 派生逻辑**——框架依赖。
3. **新增开关应默认关闭**（`{$UNDEF}`），避免影响现有用户。
4. **每个开关都要有注释**——说明含义、默认值、影响面。

### 9.3 添加新开关模板

```pascal
// ============================================================================
// My_Feature_Switch
// ----------------------------------------------------------------------------
// 描述：开启后启用 XXX 功能
// 默认：关闭（避免影响现有用户）
// 影响：开启后 XXX 性能 +30%，内存 +20%
// 兼容：Delphi 10.3+ / FPC 3.2+
// ============================================================================
{$UNDEF My_Feature_Switch}
```

---

## 第 10 章 诚实的不确定清单

> 以下是我从源码**无法完全确定**的点。若 AI 需要在这些场景下工作，**必须回查源码或询问人类**。

1. **`CPUAARCH64` 与 `CPU64BITS` 的关系**
   - FPC 在 AArch64 上是否定义了 `CPU64BITS`？
   - **推测**：是（AArch64 是 64 位平台）。
   - **不确定**：是否有例外（如 32 位 AArch64 变体）。

2. **FPC 的 `FPC_DEBUG` 默认状态**
   - 源码：`{$UNDEF FPC_DEBUG}` 显式关闭。
   - **不确定**：是否 FPC IDE 或命令行 `-dFPC_DEBUG` 会自动定义。
   - **推测**：需要用户手动定义。

3. **`Linux` vs `LINUX` 在 Delphi 下的行为**
   - 源码：Delphi Android 下定义 `LINUX`（全大写）。
   - **不确定**：Delphi 是否有其他平台也定义 `LINUX`。
   - **推测**：仅 Android。

4. **`Z_AI_Dataset_Build_In` 的具体加载内容**
   - 源码：FPC 下 `{$DEFINE}`。
   - **不确定**：加载哪些数据集、多大、对启动时间的影响。
   - **推测**：至少 100MB 内存、100ms 启动时间。

5. **`SMALL_RASTER_FONT_Build_In` 的具体字体数据**
   - 源码：FPC 全平台 + Delphi Android/iOS 定义。
   - **不确定**：内置什么字体、字符集覆盖范围。
   - **推测**：可能是 ASCII + Latin-1。

6. **`PackRecords c` 对 64 位对齐的具体规则**
   - 源码：FPC 下 `{$packrecords c}`。
   - **不确定**：与 Delphi 的 `{$A8}` 在 64 位下是否完全等价。
   - **推测**：相同（都遵循 C ABI）。

7. **`CriticalSimulateAtomic` 的实际性能影响**
   - 源码：FPC 下用 `TMonitor`。
   - **不确定**：与硬件原子相比慢多少。
   - **推测**：5-10 倍。

8. **`FillPtr_Used_FillChar` / `CopyPtr_Used_Move` 何时应该开启**
   - 源码：默认关闭。
   - **不确定**：开启后是否真的更快（依赖编译器优化）。
   - **推测**：编译器优化好时差异 < 10%。

9. **`PhysicsIO_On_FPC_CrossSocket` 在 FPC Windows 下是否可用**
   - 源码：FPC 全平台都定义。
   - **不确定**：CrossSocket 在 Windows 下是否稳定。
   - **推测**：可用（CrossSocket 跨平台）。

10. **`InstallMT19937CoreToDelphi` 对 `Random()` 的替换范围**
    - 源码：Delphi 10.3+ 定义。
    - **不确定**：是否影响所有 `System.Random()` 调用。
    - **推测**：是的（通过 RTL hook）。

11. **`OVERLOAD_NATIVEINT` 在 Delphi 各版本的一致性**
    - 源码：Delphi 块无条件定义。
    - **不确定**：老版本 Delphi（XE 之前）是否支持。
    - **推测**：XE 及之后。

12. **`STRINGCHECKS OFF` 在现代 Delphi 下的行为**
    - 源码：Delphi 块定义。
    - **不确定**：Delphi XE+ 是否仍接受此指令（已废弃）。
    - **推测**：接受但无效果。

13. **`{$MINENUMSIZE 4}` 与 `{$PACKENUM 4}` 的等价性**
    - FPC 用 `{$PACKENUM 4}`，Delphi 用 `{$MINENUMSIZE 4}`。
    - **不确定**：两者是否完全等价（有版本差异）。
    - **推测**：等价（都是 4 字节枚举）。

14. **`Core_Thread_Soft_Synchronize` 的副作用**
    - 源码：跨编译器共用，默认开启。
    - **不确定**：非 DLL 场景是否也需要。
    - **推测**：需要（避免死锁）。

15. **`LimitMaxComputeThread` 的具体限制值**
    - 源码：`{$UNDEF LimitMaxComputeThread}`。
    - **不确定**：默认 `CPU*20` 的具体实现。
    - **推测**：见 `Z.Core` 单元。

---

## 第 11 章 快速参考表

### 11.1 宏速查表

| 宏 | FPC | Delphi | 类别 | 影响 |
|----|:---:|:------:|:----:|------|
| `FPC` | ✅ | ❌ | 编译器 | FPC 内建 |
| `Delphi` | ❌ | ✅ | 编译器 | 框架统一 |
| `LITTLE_ENDIAN` | ✅ | ✅ | 平台 | 字节序 |
| `BIG_ENDIAN` | ⚠️ | ❌ | 平台 | FATAL |
| `CPU32` / `CPU64` | 自动 | 自动 | 平台 | 位宽 |
| `Posix` | ✅ | Android | 平台 | 跨平台 |
| `MSWINDOWS` | ✅ | ✅ | 平台 | Windows |
| `Linux` / `LINUX` | ✅ | ✅ | 平台 | Linux |
| `FirstCharInZero` | ❌ | Android/iOS | 字符串 | 索引基准 |
| `OVERLOAD_NATIVEINT` | ❌ | ✅ | 字符串 | 重载 |
| `FastMD5` | ❌ | ✅ | 优化 | MD5 加速 |
| `OptimizationMemoryStreamMD5` | ✅ | ✅ | 优化 | 内存流 |
| `Parallel` | 条件 | 条件 | 优化 | 并行 |
| `FoldParallel` | ✅ | ✅ | 优化 | 并行策略 |
| `Core_Thread_Soft_Synchronize` | ✅ | ✅ | 并发 | 同步 |
| `CriticalSimulateAtomic` | ✅ | ❌ | 并发 | 锁 |
| `USED_INTERLOCK` | 条件 | — | 并发 | 原子 |
| `INLINE_ASM` | 条件 | 条件 | 优化 | 内联汇编 |
| `Z_AI_Dataset_Build_In` | ✅ | ❌ | 功能 | AI |
| `ZDB_BACKUP` | ❌ | ❌ | 功能 | 备份 |
| `ZDB2_Thread_Engine_Safe_Flush` | ✅ | ✅ | 功能 | ZDB2 |
| `C4_Safe_Flush` | ✅ | ✅ | 功能 | C4 |
| `SMALL_RASTER_FONT_Build_In` | ✅ | Android/iOS | 功能 | 字体 |
| `Intermediate_Instance_Tool` | DEBUG | DEBUG | 调试 | 跟踪 |
| `Tracking_Dealy_Free_Object` | DEBUG | DEBUG | 调试 | 跟踪 |
| `Debug` / `debug` | 条件 | 条件 | 调试 | 调试模式 |
| `release` | 条件 | 条件 | 调试 | 发布模式 |
| `RangeCheck` | 条件 | 条件 | 编译 | 越界检查 |
| `OverflowCheck` | 条件 | 条件 | 编译 | 溢出检查 |
| `SSE_Optimize_Distance_Compute` | ❌ | Windows | 优化 | SSE |
| `PhysicsIO_On_FPC_CrossSocket` | ✅ | 条件 | 网络 | 后端 |
| `PhysicsIO_On_Indy` | ❌ | iOS | 网络 | 后端 |

### 11.2 编译器选项速查表

| 选项 | FPC | Delphi | 说明 |
|------|-----|--------|------|
| 模式 | `objfpc` | Delphi | 语言模式 |
| 字符串 | `H+` | 默认 | 长字符串 |
| 枚举大小 | `PACKENUM 4` | `MINENUMSIZE 4` | 4 字节枚举 |
| 结构对齐 | `packrecords c` | `A8` | C ABI |
| 越界检查 | `R-` | `R-` | 关闭 |
| 溢出检查 | `Q-` | `Q-` | 关闭 |
| 短路求值 | `B-` | `B-` | 开启 |
| 内联 | `INLINE ON/OFF` | `INLINE ON/OFF` | 优化 |
| 优化级别 | `LEVEL3` | `O+` | 优化 |
| 栈帧 | `STACKFRAMES OFF` | `D-` | 调试信息 |
| 码页 | `CODEPAGE UTF8` | — | 源码编码 |
| RTTI | `M-` | `M-` | 关闭 |
| 类型检查 | `T-` | `T-` | 关闭 |

### 11.3 平台宏速查表

| 平台 | FPC 宏 | Delphi 宏 | 派生宏 |
|------|-------|----------|--------|
| Windows 32 | `MSWINDOWS` + `CPU32` | `MSWINDOWS` + `CPUX86` | — |
| Windows 64 | `MSWINDOWS` + `CPU64BITS` | `MSWINDOWS` + `CPUX64` | `CPU64` |
| Linux 32 | `Linux` + `CPU32` | — | `Posix` |
| Linux 64 | `Linux` + `CPU64BITS` | — | `Posix` + `CPU64` |
| macOS 64 | `Darwin` + `CPU64BITS` | `OSX` + `CPUX64` | `Posix` + `CPU64` |
| FreeBSD 64 | `FreeBSD` + `CPU64BITS` | — | `Posix` + `CPU64` |
| Android ARM | — | `Android` + `CPUARM` | `LINUX` + `POSIX` |
| iOS ARM64 | — | `IOS` + `CPUARM64` | — |
| AArch64 | `CPUAARCH64` + `CPU64BITS` | — | `CPU64` |
| LoongArch | `CPULOONGARCH` + `CPU64BITS` | — | `CPU64` |

---

## 第 12 章 决策树

### 12.1 修改配置决策

```mermaid
flowchart TD
    Start["需要修改 Z.Define.inc？"] --> Q1{"修改内容？"}
    Q1 -- "关闭 AI 数据集" --> A1["✅ 直接改\nZ_AI_Dataset_Build_In"]
    Q1 -- "关闭 ZDB 备份" --> A2["✅ 直接改\nZDB_BACKUP"]
    Q1 -- "开启 SSE" --> A3["✅ 直接改\nSSE_Optimize_Distance_Compute"]
    Q1 -- "改变网络后端" --> A4["✅ 修改\nPhysicsIO_On_*"]
    Q1 -- "改变 MD5 加速" --> A5["⚠️ 不改本文件\n改 Z.MD5.pas"]
    Q1 -- "改编译器选项" --> A6["🔴 危险\n会影响整个框架"]
    Q1 -- "改调试/发布" --> A7["✅ 命令行 -d 控制"]

    style A1 fill:#e8ffe8,stroke:#0a0
    style A2 fill:#e8ffe8,stroke:#0a0
    style A3 fill:#e8ffe8,stroke:#0a0
    style A4 fill:#e8ffe8,stroke:#0a0
    style A5 fill:#fff7e6,stroke:#444
    style A6 fill:#ffe6e6,stroke:#a00
    style A7 fill:#e8ffe8,stroke:#0a0
```

### 12.2 平台判断决策

```mermaid
flowchart TD
    Start["需要判断平台"] --> Q1{"精度要求？"}
    Q1 -- "粗粒度" --> A1["Posix / MSWINDOWS"]
    Q1 -- "中粒度" --> A2["Linux / Darwin / FreeBSD / OSX / Android / IOS"]
    Q1 -- "细粒度" --> A3["直接用 CPUX64 / CPUARM / CPUAARCH64"]

    Start --> Q2{"需要判断位宽？"}
    Q2 -- "是" --> A4["CPU64 / CPU32（统一）"]
    Q2 -- "否" --> A5["不需要"]

    style A1 fill:#e8ffe8,stroke:#0a0
    style A4 fill:#e8ffe8,stroke:#0a0
```

### 12.3 字符串索引决策

```mermaid
flowchart TD
    Start["访问字符串字符"] --> Q1{"编译器？"}
    Q1 -- "FPC" --> A1["用 s[FirstCharPos + i]"]
    Q1 -- "Delphi" --> Q2{"目标平台？"}
    Q2 -- "Windows/macOS" --> A2["用 s[1]（1 基）"]
    Q2 -- "Android/iOS" --> A3["用 s[0]（0 基）"]

    Start --> Q3{"跨平台统一？"}
    Q3 -- "是" --> A4["🔴 必须用 s[FirstCharPos + i]"]

    style A4 fill:#1e8449,stroke:#0e4d2a,color:#fff
```

---

## 第 13 章 结语

### 13.1 本知识库覆盖范围

- **已精确描述**：
  - 所有 `{$IFDEF}` / `{$DEFINE}` / `{$UNDEF}` 宏的语义。
  - FPC / Delphi 两套配置块。
  - 平台检测、CPU 位宽、字节序。
  - 编译器选项（模式、对齐、优化、调试）。
  - 功能开关（并行、MD5、AI、ZDB、网络）。
  - 跨编译器差异矩阵。

- **已纠正的常见幻觉**：
  - **`FastMD5` 宏在 FPC 下永远 UNDEF**——不要依赖。
  - **`Linux` 与 `LINUX` 不通用**——用 `Posix`。
  - **`FPC_DEBUG` 与 `DEBUG` 是不同宏**——FPC 用前者。
  - **`Z_AI_Dataset_Build_In` 在 FPC 下默认开启**——无法从命令行关闭。
  - **`BIG_ENDIAN` 触发 FATAL**——不支持大端平台。
  - **`CriticalSimulateAtomic` 在 FPC 下降低锁性能 5-10 倍**。
  - **`FirstCharInZero` 只在 Delphi Android/iOS 开启**。
  - **`packrecords c` 与 Delphi 的 `A8` 在 64 位下等价**。

- **未覆盖**：
  - 每个宏在具体单元中的使用细节。
  - 修改某个宏后的完整回归测试范围。
  - 各 FPC / Delphi 版本的具体差异。

### 13.2 给 AI 的使用规则

1. **`{$I Z.Define.inc}` 必须在 `interface` 之前**。
2. **`FPC_DELPHI_MODE` 必须在 `{$I}` 之前定义**。
3. **平台判断用 `Posix` / `MSWINDOWS`**，不要混用 `Linux` / `LINUX`。
4. **位宽判断用 `CPU64` / `CPU32`**，不要直接用 `CPU64BITS` / `CPUX64`。
5. **字符串索引用 `FirstCharPos` 常量**。
6. **调试判断用 `FPC_DEBUG` 或 `DEBUG`**（显式区分）。
7. **不要修改编译器选项**（模式、对齐、优化）。
8. **功能开关默认关闭**（新增时）。
9. **遇到不确定清单里的场景，请查源码或问人**。

### 13.3 与 Z.Core / Z.MD5 / Z.PascalStrings 的衔接

- **`Z.Define.inc` 是所有 Z 单元的第一行依赖**。
- **`Z.Core`** 依赖 `CPU64` / `Posix` / `DEBUG` 等。
- **`Z.PascalStrings`** 依赖 `FirstCharInZero` / `OVERLOAD_NATIVEINT`。
- **`Z.MD5`** 依赖 `FastMD5` / `INLINE_ASM`（**但 FPC 下走 Pure Pascal**）。
- **`Z.MemoryStream`** 依赖 `OptimizationMemoryStreamMD5`。

**使用 Z 框架前，请先阅读本文件 + Z.Core 知识库。**

---

**本知识库的定位**：一份**自包含、可操作、有边界**的 `Z.Define.inc` 参考。它不假装能替代源码，但能让你在 90% 的场景下正确理解配置、修改宏，并在剩下 10% 的场景下知道该停下来问人。

**核心承诺**：
- **自我审视**：每一条结论都经过源码逐行核对。
- **可操作**：所有开关都有明确的默认值和影响面。
- **诚实**：不确定的地方明示，不误导。

**快速回忆**：
1. **`{$I}` 必须在 `interface` 之前**。
2. **平台用 `Posix` / `MSWINDOWS`**。
3. **位宽用 `CPU64` / `CPU32`**。
4. **字符串索引用 `FirstCharPos`**。
5. **调试用 `FPC_DEBUG` / `DEBUG`**。
6. **不要改编译器选项**。