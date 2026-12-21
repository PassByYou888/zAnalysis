# Z.PascalStrings / Z.UPascalStrings 知识库（v2 权威版）

> **定位**：面向 AI 与人类工程师的**自包含权威参考**。目标是让读者**无需翻阅源码**即可安全、准确地使用 `TPascalString` 和 `TUPascalString`。
> **承诺**：所有描述均来自 `Z.PascalStrings.pas`、`Z.UPascalStrings.pas`、`Z.UReplace.pas` 的逐行核对。凡无法从源码确定的，在「诚实的不确定清单」中明示。
> **适用范围**：Delphi 与 Free Pascal。
> **v2 修正说明**：本版**补齐了 Z.UReplace 单元**，修正了若干类型转换细节，新增「索引语义对照表」和「FPC/Delphi 差异矩阵」。
> **制图约定**：全文流程图/架构图/决策树一律使用 Mermaid。

---

## 本版修正摘要

| 编号 | 修正内容 |
|:----:|---------|
| R1 | **补齐 Z.UReplace 单元**（批量替换、词提取、位置计算） |
| R2 | **精确化 `Bytes` 属性在 FPC 下的转换路径**：`TPascalString.GetUTF8` 在 FPC 下用 `Text`（AnsiString）中转，`TUPascalString.GetUTF8` 在 FPC 下用 `buff`（UTF-16）直接编码 |
| R3 | **新增索引语义对照表**（`buff` 0 基 / `Chars` 1 基 / `Text` 依编译器） |
| R4 | **修正 `U_SortBatch` 排序方向**：按 `sour.L` **降序**（长模式优先） |
| R5 | **新增 `Z.UReplace` 的回调类型与生命周期注意点** |
| R6 | **精确化 `TUPascalString.TrimLeftChar`/`TrimRightChar` 的 `CharIn` 调用问题**（FPC 下可能高位丢失） |
| R7 | 更新不确定清单 |

---

## 目录

- [第 0 章 快速定位](#第-0-章-快速定位)
- [第 1 章 类型与索引语义](#第-1-章-类型与索引语义)
- [第 2 章 `TPascalString` 完整 API](#第-2-章-tpascalstring-完整-api)
- [第 3 章 `TUPascalString` 完整 API](#第-3-章-tupascalstring-完整-api)
- [第 4 章 运算符重载](#第-4-章-运算符重载)
- [第 5 章 全局函数](#第-5-章-全局函数)
- [第 6 章 Smith-Waterman 相似度](#第-6-章-smith-waterman-相似度)
- [第 7 章 `Z.UReplace` —— 批量替换引擎（v2 新增）](#第-7-章-zureplace--批量替换引擎v2-新增)
- [第 8 章 FPC 与 Delphi 差异矩阵](#第-8-章-fpc-与-delphi-差异矩阵)
- [第 9 章 编码与字符串处理](#第-9-章-编码与字符串处理)
- [第 10 章 完整使用范式](#第-10-章-完整使用范式)
- [第 11 章 反例集](#第-11-章-反例集)
- [第 12 章 与 Z.Core 的契约](#第-12-章-与-zcore-的契约)
- [第 13 章 诚实的不确定清单](#第-13-章-诚实的不确定清单)
- [第 14 章 快速决策树](#第-14-章-快速决策树)

---

## 第 0 章 快速定位

### 0.1 这两个单元是什么

`Z.PascalStrings` 和 `Z.UPascalStrings` 是 Z 框架的**自定义字符串类型**，为高吞吐量场景（解析、网络、AI 数据集）提供比原生 `string` / `AnsiString` 更可控的内存布局与操作。

```mermaid
flowchart TD
    subgraph L0["Z.Core（依赖）"]
        C1["TCore_Stream / TCore_Object"]
        C2["TRandom / TMT19937Random"]
        C3["TAtomVar&lt;T&gt;"]
        C4["CopyPtr / FillPtr / DeltaStep / GetMemory / FreeMemory"]
    end

    subgraph L1["Z.PascalStrings（系统编码）"]
        P1["SystemChar = AnsiChar (FPC) / Char (Delphi)"]
        P2["TPascalString（buff: array of SystemChar）"]
        P3["TOrdChar / TOrdChars"]
        P4["CharIn / TextIs / FastHash* / SmithWaterman*"]
    end

    subgraph L2["Z.UPascalStrings（Unicode 编码）"]
        U1["USystemChar = UnicodeChar (FPC) / Char (Delphi)"]
        U2["TUPascalString（buff: array of USystemChar）"]
        U3["TUOrdChar / TUOrdChars"]
        U4["UCharIn / TextIs / UFastHash* / USmithWaterman*"]
    end

    subgraph L3["Z.UReplace（v2 新增）"]
        R1["TU_Batch / TU_BatchInfo"]
        R2["U_BuildBatch / U_SortBatch"]
        R3["U_BatchReplace / U_Replace"]
        R4["U_ExtractWord / U_ComputeTextPoint"]
    end

    L0 --> L1
    L0 --> L2
    L2 --> L3

    style L0 fill:#e8f4ff,stroke:#444
    style L1 fill:#fff7e6,stroke:#444
    style L2 fill:#e8ffe8,stroke:#444
    style L3 fill:#f0e8ff,stroke:#444
```

### 0.2 选择哪一个

```mermaid
flowchart TD
    Start["需要处理字符串"] --> Q1{"是否需要\nUnicode（中文/emoji）？"}
    Q1 -- "是" --> U["用 TUPascalString\n（Z.UPascalStrings）"]
    Q1 -- "否" --> Q2{"需要处理\nANSI 字节流？"}
    Q2 -- "是" --> P["用 TPascalString\n（Z.PascalStrings）"]
    Q2 -- "否，纯 ASCII" --> Q3{"需要\n高吞吐量？"}
    Q3 -- "是" --> P
    Q3 -- "否" --> R["可用原生 string\n（无需引入本库）"]

    U --> R2{"需要批量替换？"}
    R2 -- "是" --> UR["加 Z.UReplace"]
```

### 0.3 核心差异速查

| 维度 | `TPascalString` | `TUPascalString` |
|------|-----------------|------------------|
| 内部字符类型 | `SystemChar` | `USystemChar` |
| FPC 下实际类型 | `AnsiChar`（1 字节） | `UnicodeChar`（2 字节） |
| Delphi 下实际类型 | `Char`（2 字节，UTF-16） | `Char`（2 字节，UTF-16） |
| 内部缓冲 | `buff: array of SystemChar`（**0 基**） | `buff: array of USystemChar`（**0 基**） |
| `Chars[i]` 属性 | **1 基** | **1 基** |
| 字符分类枚举 | `TOrdChar` / `TOrdChars` | `TUOrdChar` / `TUOrdChars` |
| 全局函数前缀 | 无 | `U` |
| FPC 下 `Bytes` 编码 | **经 `Text`（AnsiString）中转 → 对非 ASCII 字节不可靠** | **直接 `GetBytes(buff)` → 可靠 UTF-8** |
| 转换桥接 | — | 通过 `Bytes`（UTF-8）互转 |

**关键事实**：
- **`buff` 是 0 基**（`array of X`），但 `Chars[index]` 属性是 **1 基**。
- **`TPascalString` 在 FPC 下不处理 UTF-8**。`Bytes` 属性会把单字节内容经 `AnsiString` 中转，对高位字符不安全。
- **`TUPascalString` 在 FPC 下正确处理 UTF-8**（`GetBytes(buff)` 直接编码 UTF-16 数组）。

---

## 第 1 章 类型与索引语义

### 1.1 类型别名

```pascal
// Z.PascalStrings
{$IFDEF FPC}
  SystemChar   = AnsiChar;       // 1 字节
  SystemString = AnsiString;
{$ELSE}
  SystemChar   = Char;           // 2 字节（UTF-16）
  SystemString = string;         // UnicodeString
{$ENDIF}
PSystemChar    = ^SystemChar;
TArrayChar     = array of SystemChar;
PSystemString  = ^SystemString;
PPascalString  = ^TPascalString;

// Z.UPascalStrings
{$IFDEF FPC}
  USystemChar   = UnicodeChar;   // 2 字节
  USystemString = UnicodeString;
  TUArrayChar   = array of USystemChar;
{$ELSE}
  USystemChar   = Z.PascalStrings.SystemChar;   // = Char
  USystemString = Z.PascalStrings.SystemString; // = string
  TUArrayChar   = Z.PascalStrings.TArrayChar;
{$ENDIF}
PUSystemChar      = ^USystemChar;
PUSystemString    = ^USystemString;
PUPascalString    = ^TUPascalString;
```

### 1.2 索引基准常量

```pascal
{$IFDEF FirstCharInZero}
  FirstCharPos   = 0;   // FPC 默认
  UFirstCharPos  = 0;
{$ELSE}
  FirstCharPos   = 1;   // Delphi 默认
  UFirstCharPos  = 1;
{$ENDIF}
```

### 1.3 索引语义对照表（v2 核心）

这是最容易混淆的地方。有 **三种不同的索引空间**：

| 访问方式 | 索引基准 | 范围 | 越界行为 |
|---------|---------|------|---------|
| `buff[i]` | **0 基** | `[0, Len-1]` | 未定义（数组越界） |
| `Chars[i]` / `s[i]` | **1 基** | `[1, Len]` | 读返回 `#0`；写越界崩 |
| `Text[FirstCharPos + i]` | **编译期定** | FPC: `[0, Len-1]`；Delphi: `[1, Len]` | 未定义 |
| `Copy(index, Count)` | 1 基 | `index >= 1` | `index <= 0` 未定义 |
| `GetPos` 返回值 | 1 基 | `0` 表示"未找到" | — |
| `GetString(bPos, ePos)` | 半开区间 `[bPos, ePos)` | `bPos >= 1` | `ePos > Len` 时截断 |

```mermaid
flowchart LR
    subgraph NP["原生字符串索引"]
        N1["SystemString / USystemString"]
        N2["首字符位置 = FirstCharPos"]
        N3["FPC: 0, Delphi: 1"]
    end
    subgraph BP["内部缓冲 buff"]
        B1["array of SystemChar / USystemChar"]
        B2["永远 0 基"]
    end
    subgraph CP["属性访问 Chars[i]"]
        C1["永远 1 基"]
        C2["GetChars(1) 返回 buff[0]"]
    end

    NP -.->|"CopyPtr 从 @s[FirstCharPos] 拷贝"| BP
    BP -.->|"Chars[i] = buff[i-1]"| CP

    style NP fill:#e8f4ff,stroke:#444
    style BP fill:#fff7e6,stroke:#444
    style CP fill:#e8ffe8,stroke:#444
```

### 1.4 字符分类枚举

```pascal
TOrdChar = (
  c0to9,        // '0'..'9'
  c1to9,        // '1'..'9'
  c0to32,       // 0x00..0x20（含空格）
  c0to32no10,   // 同上但排除 #10
  cLoAtoF,      // 'a'..'f'
  cHiAtoF,      // 'A'..'F'
  cLoAtoZ,      // 'a'..'z'
  cHiAtoZ,      // 'A'..'Z'
  cHex,         // 0-9 a-f A-F
  cAtoF,        // a-f A-F
  cAtoZ,        // a-z A-Z
  cVisibled,    // 0x20..0x7E 或 > 0xFF
  cDoubleChar   // > 0xFF
);
TOrdChars = set of TOrdChar;

// Z.UPascalStrings 镜像
TUOrdChar = (uc0to9, uc1to9, uc0to32, uc0to32no10,
             ucLoAtoF, ucHiAtoF, ucLoAtoZ, ucHiAtoZ,
             ucHex, ucAtoF, ucAtoZ, ucVisibled, ucDoubleChar);
TUOrdChars = set of TUOrdChar;
```

**判定规则**（源码 `CharIn(c, SomeCharset)` 分支）：

| 类别 | 判定 |
|------|------|
| `c0to9` | `Ord(c) in [$30..$39]` |
| `c1to9` | `Ord(c) in [$31..$39]` |
| `c0to32` | `Ord(c) in [0..32]` |
| `c0to32no10` | `Ord(c) in [0..32] and c <> #10` |
| `cLoAtoF` | `Ord(c) in [$61..$66]` |
| `cHiAtoF` | `Ord(c) in [$41..$46]` |
| `cLoAtoZ` | `Ord(c) in [$61..$7A]` |
| `cHiAtoZ` | `Ord(c) in [$41..$5A]` |
| `cHex` | 上述三类的并 |
| `cAtoF` | `cLoAtoF ∪ cHiAtoF` |
| `cAtoZ` | `cLoAtoZ ∪ cHiAtoZ` |
| `cVisibled` | `Ord(c) in [$20..$7E] or Ord(c) > $FF` |
| `cDoubleChar` | `Ord(c) > $FF` |

**关键陷阱**：
- **`cDoubleChar` 在 FPC 的 `TPascalString` 下永远为 False**（因为 `SystemChar = AnsiChar`，`Ord <= 255`）。
- **`cVisibled` 会把中文等 Unicode 字符判为可见**（`Ord > $FF`）。
- 大小写转换仅对 **ASCII a-z / A-Z** 生效，对中文无效。

---

## 第 2 章 `TPascalString` 完整 API

### 2.1 定义

```pascal
TPascalString = record
public
  buff: TArrayChar;    // 内部缓冲，0 基

  // --- 长度 ---
  property Len: Integer read GetLen write SetLen;
  property L:   Integer read GetLen write SetLen;   // 同 Len

  // --- 字符访问（1 基） ---
  property Chars[index: Integer]: SystemChar read GetChars write SetChars; default;
  property UpperChar[index: Integer]: SystemChar read GetUpperChar write SetUpperChar;
  property LowerChar[index: Integer]: SystemChar read GetLowerChar write SetLowerChar;
  property First: SystemChar read GetFirst write SetFirst;
  property Last:  SystemChar read GetLast  write SetLast;

  // --- 原生字符串 ---
  property Text: SystemString read GetText write SetText;

  // --- 编码 ---
  property Bytes:         TBytes read GetUTF8         write SetUTF8;
  property UTF8:          TBytes read GetUTF8         write SetUTF8;
  property PlatformBytes: TBytes read GetPlatformBytes write SetPlatformBytes;
  property ANSI:          TBytes read GetANSI         write SetANSI;
end;
```

### 2.2 属性契约

| 属性 | 行为 |
|------|------|
| `Chars[i]`（i ≤ 0 或 i > Len） | 返回 `#0`，**不抛异常** |
| `SetChars(i, c)`（越界） | **不检查，直接 `buff[i-1] := c`，可能崩** |
| `First` / `Last`（空串） | 返回 `#0` |
| `SetFirst` / `SetLast`（空串） | **越界写，崩** |
| `Text` 读 | 分配新 `SystemString`，用 `CopyPtr` 一次拷贝 |
| `Text` 写 | 分配 `buff`，用 `CopyPtr` 一次拷贝 |
| `Len` 写 | `SetLength(buff, Value)`，**可能截断或补 #0** |
| `Bytes` / `UTF8` 读 | **FPC 下用 `Text`（AnsiString）中转**，见 §9.2 |
| `PlatformBytes` 读 | 同上（用 `TEncoding.Default`） |
| `ANSI` 读 | 同上（用 `TEncoding.ANSI`） |
| `Bytes` / `PlatformBytes` / `ANSI` 写 | 调用对应 `GetString`，失败时 fallback |

### 2.3 方法：位置 / 比较 / 查找

```pascal
function Same(const p: PPascalString): Boolean; overload;
function Same(const t: TPascalString): Boolean; overload;
function Same(const t1, t2: TPascalString): Boolean; overload;
// ... 直到 t1..t9
function Same(const IgnoreCase: Boolean; const t: TPascalString): Boolean; overload;

function ComparePos(const Offset: Integer; const p: PPascalString): Boolean; overload;
function ComparePos(const Offset: Integer; const t: TPascalString): Boolean; overload;
function ComparePos(const Offset: Integer; const p: PPascalString; IgnoreCase: Boolean): Boolean; overload;
function ComparePos(const Offset: Integer; const t: TPascalString; IgnoreCase: Boolean): Boolean; overload;

function GetPos(const s: TPascalString; const Offset: Integer = 1): Integer; overload;
function GetPos(const s: PPascalString;  const Offset: Integer = 1): Integer; overload;

function Exists(c: SystemChar): Boolean; overload;
function Exists(c: array of SystemChar): Boolean; overload;
function StrExists(const s: TPascalString): Boolean;
function GetCharCount(c: SystemChar): Integer;
function IsVisibledASCII: Boolean;

function hash: THash;
function Hash64: THash64;
```

**语义要点**：
- **`Same`**：大小写**不敏感**（仅对 ASCII A-Z 折叠）。`Same(p)` 若 `p = nil` 会崩。
- **`ComparePos(Offset, ...)`**：在 `Offset`（1 基）处与子串比较。
- **`GetPos(s, Offset=1)`**：返回 1 基位置，找不到返回 0。
- **`hash` / `Hash64`**：初始值 = `Len mod 2`，ASCII 大小写不敏感。

### 2.4 方法：修改

```pascal
procedure SwapInstance(var source: TPascalString);   // O(1)
function  Copy(index, Count: NativeInt): TPascalString;
procedure DeleteLast;
procedure DeleteFirst;
procedure Delete(idx, cnt: Integer);
procedure Clear;
procedure Reset;                    // 等价 Clear
procedure Append(t: TPascalString); overload;
procedure Append(c: SystemChar); overload;
procedure Append(const Fmt: SystemString; const Args: array of const); overload;
function  GetString(bPos, ePos: NativeInt): TPascalString;
procedure Insert(Text_: SystemString; idx: Integer);
procedure FastAsText(var output: SystemString);
procedure FastGetBytes(var output: TBytes);
function  LowerText: SystemString;
function  UpperText: SystemString;
function  Invert: TPascalString;
function  TrimChar(const Chars: TPascalString): TPascalString;
function  TrimLeftChar(const Chars: TPascalString): TPascalString;
function  TrimRightChar(const Chars: TPascalString): TPascalString;
function  DeleteChar(const Chars: TPascalString): TPascalString; overload;
function  DeleteChar(const Chars: TOrdChars): TPascalString; overload;
function  ReplaceChar(const Chars: TPascalString; const newChar: SystemChar): TPascalString; overload;
function  ReplaceChar(const Chars, newChar: SystemChar): TPascalString; overload;
function  ReplaceChar(const Chars: TOrdChars; const newChar: SystemChar): TPascalString; overload;
```

**关键契约**：

| 方法 | 契约 |
|------|------|
| `SwapInstance` | 交换 `buff` 指针，不拷贝。O(1)。 |
| `Copy(index, Count)` | `index` 是 1 基。若 `(index-1)+Count > Len`，`Count` 自动截断。`index <= 0` 未定义。 |
| `DeleteLast` | 仅 `SetLength(buff, Len-1)`。空串无操作。 |
| `DeleteFirst` | `buff := System.Copy(buff, 1, Len)`，**整段拷贝**。空串无操作。 |
| `Delete(idx, cnt)` | 内部 `Text := GetString(1, idx) + GetString(idx+cnt, Len+1)`。 |
| `Clear` / `Reset` | `SetLength(buff, 0)`，**保留容量**。 |
| `Append(t)` | 追加 `t.buff`，O(t.Len)。 |
| `Append(c)` | 逐字符追加，**每次 SetLength**——循环调用有 O(n²) 隐患。 |
| `Append(Fmt, Args)` | 调 `PFormat`（吞异常）。 |
| `GetString(bPos, ePos)` | 半开区间 `[bPos, ePos-1]`。若 `ePos > Len`，截断到 `Len`。 |
| `Insert(Text_, idx)` | `Text := GetString(1, idx) + Text_ + GetString(idx+1, Len)`。**整段重建**，O(n)。 |
| `FastAsText(var output)` | 直接 `SetLength + CopyPtr`。 |
| `FastGetBytes(var output)` | 与 `UTF8` 属性等价。 |
| `LowerText` / `UpperText` | 用 `SysUtils.LowerCase` / `UpperCase`，**返回新字符串**。 |
| `Invert` | 返回反序副本。 |
| `TrimChar` / `TrimLeftChar` / `TrimRightChar` | 参数是"要去掉的字符集合"。 |
| `DeleteChar(Chars)` | 返回新字符串，**删除所有出现在 `Chars` 中的字符**。 |
| `ReplaceChar(...)` | 返回新字符串，**替换所有匹配的字符**。 |

### 2.5 方法：C 风格指针

```pascal
// ANSI
function BuildAnsiChar(var siz: Integer): Pointer;
function BuildAnsiChar: Pointer;
procedure ReadAnsiChar(p: Pointer; MaxSiz: NativeInt);
procedure ReadAnsiChar(p: Pointer);
class function ReadAnsiCharTo(p: Pointer; MaxSiz: NativeInt): TPascalString;
class function ReadAnsiCharTo(p: Pointer): TPascalString;
class function AllocAnsiChar(size_: NativeInt): Pointer;
class procedure FreeAnsiChar(p: Pointer);

// WideChar (UTF-16)
function BuildWideChar(var siz: Integer): Pointer;
function BuildWideChar: Pointer;
procedure ReadWideChar(p: Pointer; MaxSiz: NativeInt);
procedure ReadWideChar(p: Pointer);
class function ReadWideCharTo(p: Pointer; MaxSiz: NativeInt): TPascalString;
class function ReadWideCharTo(p: Pointer): TPascalString;
class function AllocWideChar(size_: NativeInt): Pointer;
class procedure FreeWideChar(p: Pointer);

// UTF-8
function BuildUTF8AnsiChar(var siz: Integer): Pointer;
function BuildUTF8AnsiChar: Pointer;
procedure ReadUTF8AnsiChar(p: Pointer; MaxSiz: NativeInt);
procedure ReadUTF8AnsiChar(p: Pointer);
class function ReadUTF8AnsiCharTo(p: Pointer; MaxSiz: NativeInt): TPascalString;
class function ReadUTF8AnsiCharTo(p: Pointer): TPascalString;
class function AllocUTF8AnsiChar(size_: NativeInt): Pointer;
class procedure FreeUTF8AnsiChar(p: Pointer);
```

**契约**：

| 方法 | 谁分配 | 谁释放 | 备注 |
|------|--------|--------|------|
| `BuildXxxChar` | 自身（`GetMemory`） | **调用者** `FreeMemory` | 分配 `DeltaStep(len+1, 16)` 或 `*2` 字节 |
| `AllocXxxChar` | 自身（`GetMemory`） | **调用者** `FreeMemory` | 零填充 |
| `FreeXxxChar` | — | 自身 | 等价 `FreeMemory(p)` |
| `ReadXxxChar` | 无分配 | — | 从 `p` 读入自身 |
| `ReadXxxCharTo` | 无分配 | — | 返回新 `TPascalString` |

**注意事项**：
- **`BuildXxxChar` 返回的内存是 `DeltaStep(..., 16)` 对齐的**，实际大小可能大于 `siz`。
- **`ReadWideChar` 假定 `p` 指向 UTF-16（2 字节对齐）**。

### 2.6 方法：随机与相似度

```pascal
class function RandomString(rnd: TRandom; L_: Integer): TPascalString; overload;
class function RandomString(L_: Integer): TPascalString; overload;
class function RandomString(rnd: TRandom; L_: Integer; Chars_: TOrdChars): TPascalString; overload;
class function RandomString(L_: Integer; Chars_: TOrdChars): TPascalString; overload;

function SmithWaterman(const p: PPascalString): Double; overload;
function SmithWaterman(const s: TPascalString): Double; overload;

function BOMBytes: TBytes;
```

**`RandomString` 契约**：
- 内部调用 `rnd.Rand32($7E - $20) + $20` → 范围为 `[$20, $7E - 1]` = `[$20, $7D]`。
- **⚠️ 不会生成 `0x7E` (`~`)**（因为 `Rand32(N)` 返回 `[0, N-1]`）。
- 传入 `Chars_: TOrdChars` 时，循环 `repeat ... until CharIn(tmp, Chars_)`——**若不满足分类的字符太多，可能长时间循环**。
- **无 `rnd` 参数的重载每次调用都 `TMT19937Random.Create` 并 `DisposeObject`**，性能较差。

**`BOMBytes` 契约**：
- Delphi 下：返回 `UTF-8 BOM (EF BB BF) + UTF-8 bytes`。
- FPC 下：`GetPreamble` 可能返回空，此时结果等价于 `UTF8`。

---

## 第 3 章 `TUPascalString` 完整 API

**`TUPascalString` 与 `TPascalString` 的 API 完全镜像**，仅类型名和部分算法有细微差异。以下只列差异点。

### 3.1 类型别名与索引常量

```pascal
{$IFDEF FPC}
  USystemChar   = UnicodeChar;    // 2 字节
  USystemString = UnicodeString;
  TUArrayChar   = array of USystemChar;
{$ELSE}
  USystemChar   = Z.PascalStrings.SystemChar;   // = Char
  USystemString = Z.PascalStrings.SystemString; // = string
  TUArrayChar   = Z.PascalStrings.TArrayChar;
{$ENDIF}

const
{$IFDEF FirstCharInZero}
  UFirstCharPos = 0;   // FPC
{$ELSE}
  UFirstCharPos = 1;   // Delphi
{$ENDIF}
```

### 3.2 与 `TPascalString` 的 API 映射

| `TPascalString` | `TUPascalString` |
|-----------------|------------------|
| `SystemChar` | `USystemChar` |
| `SystemString` | `USystemString` |
| `TArrayChar` | `TUArrayChar` |
| `PPascalString` | `PUPascalString` |
| `TOrdChar(s)` | `TUOrdChar(s)` |
| `CharIn` | `UCharIn` |
| `TextIs` | `TextIs`（同名，参数是 `TUPascalString`） |
| `FastHash*` | `UFastHash*` |
| `PFormat` | `UFormat` |
| `SmithWatermanCompare` | `USmithWatermanCompare` |
| `SystemCharSize` | `USystemCharSize` |
| `MaxSmithWatermanMatrix` | `UMaxSmithWatermanMatrix` |

### 3.3 编码属性在 UPascalStrings 下的一致性（v2 修正）

**与 `Z.PascalStrings` 不同**：`Z.UPascalStrings` 的 `GetUTF8` 在 FPC 与 Delphi 分支**都调用 `GetBytes(buff)`**（`buff` 是 UTF-16 数组）。

```pascal
function TUPascalString.GetUTF8: TBytes;
begin
  SetLength(Result, 0);
  if length(buff) = 0 then Exit;
{$IFDEF FPC}
  Result := SysUtils.TEncoding.UTF8.GetBytes(buff);   // ← 直接用 buff
{$ELSE}
  Result := SysUtils.TEncoding.UTF8.GetBytes(buff);
{$ENDIF}
end;
```

**所以 `TUPascalString` 在 FPC 下的 UTF-8 编码是正确的**，而 `TPascalString` 在 FPC 下经 `Text` 中转，不可靠。

### 3.4 `TrimLeftChar` / `TrimRightChar` 的 `CharIn` 调用问题（v2 精确化）

`Z.UPascalStrings` 源码中：

```pascal
function TUPascalString.TrimLeftChar(const Chars: TUPascalString): TUPascalString;
begin
  ...
  while (bp <= L_) and CharIn(GetChars(bp), @Chars) do   // ⚠️ 调用 CharIn 而不是 UCharIn
    inc(bp);
  ...
end;
```

**问题**：
- `CharIn` 的第一个参数是 `SystemChar`。
- `GetChars(bp)` 返回 `USystemChar`。
- **Delphi 下**：`SystemChar = USystemChar = Char`，无差异。
- **FPC 下**：`SystemChar = AnsiChar`（1 字节），`USystemChar = UnicodeChar`（2 字节）。**隐式转换可能丢失高位**。

**建议**：对含非 ASCII 的字符串不要依赖 `TrimLeftChar` / `TrimRightChar`，改用 `DeleteChar` 或手动遍历。

### 3.5 跨类型转换（Delphi）

```pascal
class operator TUPascalString.Implicit(Value: TPascalString): TUPascalString;
class operator TUPascalString.Explicit(Value: TUPascalString): TPascalString;
```

**语义**：通过 `Bytes`（UTF-8）互转。

```mermaid
flowchart LR
    P["TPascalString"] -->|"取 Bytes\n(UTF-8)"| B["TBytes"]
    B -->|"赋值给 .Bytes\n(UTF-8 解码)"| U["TUPascalString"]

    U2["TUPascalString"] -->|"取 Bytes\n(UTF-8)"| B2["TBytes"]
    B2 -->|"赋值给 .Bytes"| P2["TPascalString"]

    style B fill:#e8f4ff,stroke:#444
    style B2 fill:#e8f4ff,stroke:#444
```

**⚠️ 注意**：如果 `TPascalString` 里存的是非 UTF-8 字节（如 Latin-1），转换会乱码。

### 3.6 FPC 下跨类型转换

```pascal
operator := (const c: TPascalString)r: TUPascalString;
operator := (const s: TUPascalString)r: TPascalString;
```

语义同上。

---

## 第 4 章 运算符重载

### 4.1 Delphi 版本

```pascal
// 比较（区分大小写）
class operator Equal(Lhs, Rhs: TPascalString): Boolean;
class operator NotEqual(Lhs, Rhs: TPascalString): Boolean;
class operator GreaterThan(Lhs, Rhs: TPascalString): Boolean;
class operator GreaterThanOrEqual(Lhs, Rhs: TPascalString): Boolean;
class operator LessThan(Lhs, Rhs: TPascalString): Boolean;
class operator LessThanOrEqual(Lhs, Rhs: TPascalString): Boolean;

// 拼接
class operator Add(Lhs, Rhs: TPascalString): TPascalString;
class operator Add(Lhs: SystemString; Rhs: TPascalString): TPascalString;
class operator Add(Lhs: TPascalString; Rhs: SystemString): TPascalString;
class operator Add(Lhs: SystemChar; Rhs: TPascalString): TPascalString;
class operator Add(Lhs: TPascalString; Rhs: SystemChar): TPascalString;

// 隐式/显式转换
class operator Implicit(Value: RawByteString): TPascalString;
class operator Implicit(Value: SystemString): TPascalString;
class operator Implicit(Value: SystemChar): TPascalString;
class operator Implicit(Value: TPascalString): SystemString;
class operator Implicit(Value: TPascalString): Variant;

class operator Explicit(Value: TPascalString): RawByteString;
class operator Explicit(Value: TPascalString): SystemString;
class operator Explicit(Value: SystemString): TPascalString;
class operator Explicit(Value: SystemChar): TPascalString;
class operator Explicit(Value: TPascalString): Variant;
```

### 4.2 FPC 版本（运算符函数形式）

```pascal
operator := (const s: Variant)r: TPascalString;
operator := (const s: AnsiString)r: TPascalString;
operator := (const s: RawByteString)r: TPascalString;
operator := (const s: UnicodeString)r: TPascalString;
operator := (const s: WideString)r: TPascalString;
operator := (const s: ShortString)r: TPascalString;
operator := (const c: SystemChar)r: TPascalString;

operator := (const s: TPascalString)r: AnsiString;
operator := (const s: TPascalString)r: RawByteString;
operator := (const s: TPascalString)r: UnicodeString;
operator := (const s: TPascalString)r: WideString;
operator := (const s: TPascalString)r: ShortString;
operator := (const s: TPascalString)r: Variant;

operator = (const a, b: TPascalString): Boolean;
operator <> (const a, b: TPascalString): Boolean;
operator > (const a, b: TPascalString): Boolean;
operator >= (const a, b: TPascalString): Boolean;
operator < (const a, b: TPascalString): Boolean;
operator <= (const a, b: TPascalString): Boolean;

operator + (const a: TPascalString; const b: TPascalString): TPascalString;
operator + (const a: TPascalString; const b: SystemString): TPascalString;
operator + (const a: SystemString; const b: TPascalString): TPascalString;
operator + (const a: TPascalString; const b: SystemChar): TPascalString;
operator + (const a: SystemChar; const b: TPascalString): TPascalString;
```

### 4.3 语义细节

```mermaid
flowchart TD
    Op["运算符"] --> Cmp{"比较类"}
    Op --> Cat{"拼接类 (+)"}
    Op --> Conv{"转换类"}

    Cmp --> CmpImpl["均使用 .Text 比较<br/>（区分大小写）"]
    CmpImpl --> CmpNote["Same() 方法才是不区分大小写"]

    Cat --> CatImpl["CombineCharsXX<br/>直接操作 buff"]

    Conv --> ConvImpl["← SystemString：直接赋 Text"]
    Conv --> ConvImpl2["← SystemChar：Len=1, buff[0]=c"]
    Conv --> ConvImpl3["→ Variant：返回 Text"]

    style CmpImpl fill:#ffe6e6,stroke:#a00
    style CmpNote fill:#e8ffe8,stroke:#0a0
```

**关键陷阱**：
- **`=` 运算符是区分大小写的**。`Same('HELLO')` 才是不区分大小写。
- **`TPascalString + SystemString` 与 `SystemString + TPascalString` 都返回 `TPascalString`**。
- **FPC 下 `TPascalString + RawByteString` 会走 `AnsiString` 转换**。
- **`CombineCharsPP` 直接操作缓冲**，不生成临时 `Text`。

---

## 第 5 章 全局函数

### 5.1 `CharIn` / `UCharIn` 重载族

```pascal
// TPascalString
function CharIn(c: SystemChar; const SomeChars: array of SystemChar): Boolean; overload;
function CharIn(c: SystemChar; const SomeChar: SystemChar): Boolean; overload;
function CharIn(c: SystemChar; const s: TPascalString): Boolean; overload;
function CharIn(c: SystemChar; const p: PPascalString): Boolean; overload;
function CharIn(c: SystemChar; const SomeCharset: TOrdChar): Boolean; overload;
function CharIn(c: SystemChar; const SomeCharsets: TOrdChars): Boolean; overload;
function CharIn(c: SystemChar; const SomeCharsets: TOrdChars; const SomeChars: TPascalString): Boolean; overload;
function CharIn(c: SystemChar; const SomeCharsets: TOrdChars; const p: PPascalString): Boolean; overload;

// TUPascalString（同名 UCharIn）
function UCharIn(c: USystemChar; const SomeChars: array of USystemChar): Boolean; overload;
// ... 同理
```

**语义**：
- `SomeCharsets` 是集合，任一命中即返回 True。
- **`SomeCharset: TOrdChar`（单数）是单类判定**。
- **`TextIs(t, SomeCharsets)`**：所有字符都满足才返回 True。**空串返回 True**。

### 5.2 哈希函数

```pascal
function FastHashSystemString(const s: SystemString): THash;
function FastHash64SystemString(const s: SystemString): THash64;
function FastHashPPascalString(const s: PPascalString): THash;
function FastHash64PPascalString(const s: PPascalString): THash64;

// UPascalStrings 对应
function UFastHashSystemString(const s: USystemString): THash;
// ...
```

**算法**：
```pascal
FillPtr(@Result, SizeOf(THash), length(s) mod 2);
for i := (FirstCharInZero ? 0 : 1) to length(s):
  c := s[i];
  if CharIn(c, cHiAtoZ): inc(c, 32);   // 折叠大写为小写
  Result := ((Result shl 7) or (Result shr 25)) + THash(c);
```

- **初始值 = `length(s) mod 2`**（0 或 1），不是 0。
- **结果对 ASCII 大小写不敏感**，对非 ASCII 敏感。
- **不分配内存**，O(n)。

### 5.3 格式化

```pascal
function PFormat(const Fmt: SystemString; const Args: array of const): SystemString;
function UFormat(const Fmt: USystemString; const Args: array of const): USystemString;
```

**契约**：
- **异常安全**：内部 `try...except`，若 `Format` 抛异常，返回 `Fmt`。
- **FPC 下 `UFormat` 使用 `UnicodeFormat`**。

### 5.4 全局辅助

```pascal
const
  SystemCharSize = SizeOf(SystemChar);    // 1 (FPC) 或 2 (Delphi)
  USystemCharSize = SizeOf(USystemChar);  // 2

var
  MaxSmithWatermanMatrix: NativeInt = (CPU64 ? 10000*10 : 8192);
  UMaxSmithWatermanMatrix: NativeInt = (CPU64 ? 10000*10 : 8192);
```

**可调参数**：`MaxSmithWatermanMatrix` 是全局变量，可以运行时修改（控制 SW 算法的最大矩阵边长）。**非线程安全**。

---

## 第 6 章 Smith-Waterman 相似度

### 6.1 算法概述

Smith-Waterman 是局部序列对齐算法，用于字符串相似度评分。本库提供 4 组重载：

```mermaid
flowchart TD
    SW["SmithWaterman 家族"] --> A["文本对文本<br/>含 diff 输出"]
    SW --> B["文本对文本<br/>含 Same/Diff 计数"]
    SW --> C["字节对字节<br/>含 Same/Diff 计数"]
    SW --> D["多行文本<br/>按行比较"]

    style A fill:#e8f4ff,stroke:#444
    style B fill:#fff7e6,stroke:#444
    style C fill:#e8ffe8,stroke:#444
    style D fill:#ffe6e6,stroke:#444
```

### 6.2 评分参数

```pascal
const
  SmithWaterman_MatchOk = 1;
  mismatch_penalty       = -1;
  gap_penalty            = -1;
```

### 6.3 `SmithWatermanCompare(seq1, seq2: PPascalString; out Same, Diff): Double` 的返回

**返回值**：
- **成功**：`identity / (L_ + i + j)`，其中：
  - `identity` = 对角匹配数
  - `L_` = traceback 路径长度
  - `i, j` = traceback 结束后剩余的未对齐字符数
- **失败**：返回 -1，`Same = 0`，`Diff = L1 + L2`。

**失败条件**：
- `L1 = 0` 或 `L2 = 0`
- `L1 > MaxSmithWatermanMatrix` 或 `L2 > MaxSmithWatermanMatrix`
- `identity = 0`（完全不匹配）

**⚠️ 注意**：`identity = 0` 时返回 -1，**而不是 0**。这对"完全不匹配的两个字符串"会产生误导。

### 6.4 `SmithWatermanCompare` 含 diff 输出的语义

- `NoDiffChar = False`：`diff1` / `diff2` 保留原字符。
- `NoDiffChar = True`：`diff1` / `diff2` 用 `diffChar` 替代原始字符。
- `diffChar` 默认 `'-'`。

### 6.5 矩阵大小与内存

**内存复杂度**：`O(L1 * L2 * SizeOf(NativeInt))`。64 位下 `NativeInt = 8` 字节。

| 字符串长度 | 内存占用 |
|-----------|---------|
| 1000 × 1000 | 8 MB |
| 5000 × 5000 | 200 MB |
| 10000 × 10000 | 800 MB |
| 50000 × 50000 | 20 GB（**分配失败**） |

**建议**：预先检查字符串长度 ≤ 10000。

### 6.6 长文本（按行）比较

```pascal
function SmithWatermanCompareLongString(const t1, t2: TPascalString;
  const MinDiffCharWithPeerLine: Integer; out Same, Diff: Integer): Double;
```

**算法**：
1. 按行切分（`#13` / `#10` 为分隔符）。
2. 每行去掉 `#32`（空格）和 `#9`（Tab），空行跳过。
3. 对每一对行做 SW 比较：
   - 若相似度 > 0 且 `cDiff < MinDiffCharWithPeerLine`：算匹配。
   - 否则算不匹配。
4. 对所有行做 SW 矩阵 DP。
5. 返回 `TotalSame / (TotalSame + TotalDiff)`。

**默认 `MinDiffCharWithPeerLine = 5`**。

---

## 第 7 章 `Z.UReplace` —— 批量替换引擎（v2 新增）

### 7.1 定位

`Z.UReplace` 是 Z 框架的**批量搜索替换引擎**，专为 `TUPascalString` 设计。它提供：

- 一次替换多个模式（批量）
- 词感知（whole word）匹配
- 大小写敏感/不敏感切换
- 自定义符号集（词边界检测）
- 位置追踪（`TU_BatchInfo`）
- 词提取
- 文本位置计算（行/列）

```mermaid
flowchart TD
    subgraph L0["依赖"]
        C1["Z.Core"]
        C2["Z.UPascalStrings"]
        C3["Z.ListEngine"]
        C4["Z.MemoryStream (实现期)"]
    end

    subgraph L1["本单元结构"]
        T1["TU_Batch / TU_BatchInfo"]
        T2["构建: U_BuildBatch / U_SortBatch / U_ClearBatch"]
        T3["符号: U_CharIsSymbol / U_IsWord / U_ExtractWord"]
        T4["替换: U_BatchSum / U_BatchReplace / U_ReplaceSum / U_Replace"]
        T5["位置: U_ComputeTextPoint"]
    end

    L0 --> L1

    style L0 fill:#e8f4ff,stroke:#444
    style L1 fill:#fff7e6,stroke:#444
```

### 7.2 数据类型

```pascal
type
  TU_Batch = record
  private
    procedure Swap_(var inst: TU_Batch);
  public
    sour: TUPascalString;   // 搜索模式
    dest: TUPascalString;   // 替换字符串
    sum: Integer;           // 匹配次数（每次 U_Batch* 调用后更新）
  end;
  PU_Batch = ^TU_Batch;
  TU_ArrayBatch = array of TU_Batch;

  TU_BatchInfo = record
    Batch: Integer;                  // 批次索引（-1 表示单模式替换）
    sour_bPos, sour_ePos: Integer;   // 匹配源模式的 1 基起止位置
    dest_bPos, dest_ePos: Integer;   // 替换文本在输出中的 1 基起止位置
  end;
  TU_BatchInfoList = TGenericsList<TU_BatchInfo>;

{$IFDEF FPC}
  TOnUBatchProc = procedure(bPos, ePos: Integer; sour, dest: PUPascalString;
    var Accept: Boolean) is nested;
{$ELSE FPC}
  TOnUBatchProc = reference to procedure(bPos, ePos: Integer; sour, dest: PUPascalString;
    var Accept: Boolean);
{$ENDIF FPC}
```

### 7.3 构建与排序

```pascal
function  U_BuildBatch(L: THashStringList): TU_ArrayBatch; overload;
function  U_BuildBatch(L: THashVariantList): TU_ArrayBatch; overload;
procedure U_ClearBatch(var arry: TU_ArrayBatch);
procedure U_SortBatch(var arry: TU_ArrayBatch);
```

**`U_BuildBatch` 契约**：
- 从 `THashStringList` / `THashVariantList` 的每个键值对构建一个 `TU_Batch`。
- **Key 是 `sour`（搜索模式），Value 是 `dest`（替换字符串）**。
- Variant 版本的 `dest` 通过 `VarToStr` 转换。
- 返回的数组长度为 `L.Count`。

**`U_SortBatch` 契约**（**v2 修正**）：
- **按 `sour.L`（源模式长度）降序排序**。
- **为什么降序？** 长模式优先匹配，避免短模式先抢占（如 `'hello'` 和 `'hell'`，先匹配 `'hello'` 才能正确替换）。
- 使用快速排序（`fastSort_`），就地交换（`TU_Batch.Swap_` 使用 `SwapInstance`，O(1)）。

**⚠️ 陷阱**：如果**不排序**，批量的匹配顺序是**数组顺序**（即哈希表的插入顺序），**可能导致错误结果**。

### 7.4 符号与词

```pascal
function U_CharIsSymbol(c: USystemChar): Boolean; overload;
function U_CharIsSymbol(c: USystemChar; const CustomSymbol_: TUArrayChar): Boolean; overload;

function U_IsWord(p: PUPascalString; bPos, ePos: Integer): Boolean; overload;
function U_IsWord(s: TUPascalString; bPos, ePos: Integer): Boolean; overload;

function U_ExtractWord(s: TUPascalString): TUArrayPascalString; overload;
function U_ExtractWord(s: TUPascalString; const CustomSymbol_: TUArrayChar): TUArrayPascalString; overload;
```

**`U_CharIsSymbol` 默认符号集**（源码）：

```
#13 (CR)   #10 (LF)   #9 (TAB)   #32 (空格)
#46 (.)    #44 (,)    #43 (+)    #45 (-)    #42 (*)    #47 (/)
#40 (()    #41 ())    #59 (;)    #58 (:)    #61 (=)
#35 (#)    #64 (@)    #94 (^)    #38 (&)    #37 (%)    #33 (!)
#34 (")    #91 ([)    #93 (])    #60 (<)    #62 (>)    #63 (?)
#123 ({)   #125 (})   #39 (')    #36 ($)    #124 (|)
```

即：**CR LF TAB SPACE . , + - * / ( ) ; : = # @ ^ & % ! " [ ] < > ? { } ' $ |**

**`U_IsWord` 契约**（词判定）：
- `bPos > ePos` 或 `bPos < 1` 或 `ePos > p^.L` → False。
- `bPos = 1` 且 `ePos = p^.L`：整串覆盖 → True。
- `bPos = 1`：只需 `p^[ePos+1]` 是符号。
- `ePos = p^.L`：只需 `p^[bPos-1]` 是符号。
- 其他：两侧都是符号。

**`U_ExtractWord` 契约**：
- 跳过前导符号，提取连续的非符号序列作为词。
- **两遍扫描**：先计数，再填充。
- 空串返回空数组。

### 7.5 批量统计

```pascal
function U_BatchSum(p: PUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList): Integer; overload;

function U_BatchSum(s: TUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList): Integer; overload;

function U_BatchSum(s: TUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer): Integer; overload;
```

**`U_BatchSum` 契约**：
- 遍历源字符串，在每个位置尝试按**数组顺序**匹配模式。
- 第一个匹配的模式获胜（`for i := Low(arry) to high(arry)` 顺序）。
- 命中后**跳过整个模式长度**（`inc(i, arry[r].sour.L)`）。
- **重置所有 `arry[i].sum := 0`**，命中时递增。
- 返回**总命中数**。
- **⚠️ 若未先 `U_SortBatch`，数组顺序决定匹配优先级**——可能导致错误。

### 7.6 批量替换

```pascal
function U_BatchReplace(p: PUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList; On_P: TOnUBatchProc): TUPascalString; overload;

function U_BatchReplace(s: TUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList; On_P: TOnUBatchProc): TUPascalString; overload;

function U_BatchReplace(s: TUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList): TUPascalString; overload;

function U_BatchReplace(s: TUPascalString; var arry: TU_ArrayBatch;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer): TUPascalString; overload;
```

**`U_BatchReplace` 契约**：
- 内部使用 **`TMem64` 累加输出**（`CustomCreate(p^.L)` 预分配）。
- 逻辑与 `U_BatchSum` 相同，但命中时写入 `arry[r].dest` 到输出。
- **`On_P` 回调**可以修改 `dest`（通过 `PUPascalString` 指针）。
- **`Accept` 参数**（在回调签名中）：**源码未使用**——回调设置 `Accept := False` 不会取消替换。
- **`Info` 非 nil** 时，记录每次替换的源/目标位置。

**⚠️ 回调生命周期**：`On_P` 是 `nested`（FPC）或 `reference to`（Delphi）——**捕获局部变量时，确保回调执行期间变量有效**。

### 7.7 单模式替换

```pascal
function U_ReplaceSum(p: PUPascalString; Pattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList): Integer; overload;

function U_ReplaceSum(s, Pattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList): Integer; overload;

function U_Replace(p: PUPascalString; OldPattern, NewPattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList; On_P: TOnUBatchProc): TUPascalString; overload;

function U_Replace(s, OldPattern, NewPattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList; On_P: TOnUBatchProc): TUPascalString; overload;

function U_Replace(s, OldPattern, NewPattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean; bPos, ePos: Integer;
  Info: TU_BatchInfoList): TUPascalString; overload;

function U_Replace(p: PUPascalString; OldPattern, NewPattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean): TUPascalString; overload;

function U_Replace(s, OldPattern, NewPattern: TUPascalString;
  OnlyWord, IgnoreCase: Boolean): TUPascalString; overload;
```

**`U_Replace` 契约**：
- **`OldPattern.L = 0` 时直接返回源字符串**（源码显式检查）。
- 逻辑与 `U_BatchReplace` 相同，但针对单一模式。
- **`Info.Batch` 记录为 -1**（单模式无批次索引）。

### 7.8 位置计算

```pascal
function U_ComputeTextPoint(p: PUPascalString; Pos_: Integer): TPoint;
```

**契约**：
- 返回 `TPoint(X = 列, Y = 行)`，**1 基**。
- 遍历 `1..Pos_` 位置：
  - `#10` (LF)：列重置为 1，行 +1。
  - `#13` (CR)：列重置为 0。
  - 其他：列 +1。
- **⚠️ 对 CRLF 序列**：CR 设置列=0，LF 设置列=1 并换行——结果符合预期。

### 7.9 边界规范化（所有替换函数通用）

源码中所有 `U_Batch*` / `U_Replace*` 函数都有相同的边界处理：

```pascal
// ePos 规范化
if (ePos <= 0) or (ePos > p^.L) then
  EP := p^.L
else
  EP := ePos;

// bPos 规范化
if bPos < 1 then
  BP := 1
else if bPos > EP then
  BP := EP
else
  BP := bPos;
```

**关键点**：
- `ePos <= 0` 或 `ePos > Len`：视为扫描到末尾。
- `bPos < 1`：从 1 开始。
- `bPos > EP`：`BP := EP`（不会超过 EP）。
- **`BP` / `EP` 只影响"是否在此位置尝试匹配"**——不在范围内时仍然逐字符输出。

### 7.10 完整使用范式

```pascal
uses Z.UReplace, Z.PascalStrings, Z.ListEngine;

var
  batch: TU_ArrayBatch;
  dict: THashStringList;
  result: TUPascalString;
  info: TU_BatchInfoList;
  i: Integer;
begin
  // Step 1: 构建字典
  dict := THashStringList.Create;
  try
    dict['hello'] := 'HI';
    dict['world'] := 'EARTH';

    // Step 2: 构建批次
    batch := U_BuildBatch(dict);

    // Step 3: 排序（必须！长模式优先）
    U_SortBatch(batch);

    // Step 4: 批量替换（词感知 + 大小写不敏感）
    info := TU_BatchInfoList.Create;
    try
      result := U_BatchReplace('hello world, HELLO!',
        batch, True, True, 1, 0, info);

      // result = 'HI EARTH, HI!'
      // batch[0].sum = 2（'hello'）
      // batch[1].sum = 1（'world'）

      // 遍历替换位置
      for i := 0 to info.Count - 1 do
        WriteLn('Match at ', info[i].sour_bPos, '..', info[i].sour_ePos);
    finally
      info.Free;
    end;

    // Step 5: 清理
    U_ClearBatch(batch);
  finally
    dict.Free;
  end;
end;
```

---

## 第 8 章 FPC 与 Delphi 差异矩阵

### 8.1 核心类型差异

| 类型 | FPC | Delphi |
|------|-----|--------|
| `SystemChar` | `AnsiChar`（1 字节） | `Char`（2 字节，UTF-16） |
| `SystemString` | `AnsiString` | `string` = `UnicodeString` |
| `USystemChar` | `UnicodeChar`（2 字节） | `Char`（2 字节） |
| `USystemString` | `UnicodeString` | `string` |
| `FirstCharPos` | 0 | 1 |
| `UFirstCharPos` | 0 | 1 |

### 8.2 编码属性行为差异

| 属性 | `TPascalString`（FPC） | `TPascalString`（Delphi） | `TUPascalString`（FPC） | `TUPascalString`（Delphi） |
|------|:---------------------:|:-----------------------:|:---------------------:|:------------------------:|
| `Bytes` 读 | ⚠️ 经 `Text`（AnsiString）中转，非 ASCII 不可靠 | ✅ 直接 `GetBytes(buff)` | ✅ 直接 `GetBytes(buff)` | ✅ 直接 `GetBytes(buff)` |
| `PlatformBytes` 读 | ⚠️ 经 `Text` 中转 | ✅ 直接 `GetBytes(buff)` | ✅ 直接 `GetBytes(buff)` | ✅ 直接 `GetBytes(buff)` |
| `ANSI` 读 | ⚠️ 经 `Text` 中转 | ✅ 直接 `GetBytes(buff)` | ⚠️ 经 `Text` 中转（`Text` 是 UnicodeString，尚可） | ✅ 直接 `GetBytes(buff)` |

**关键结论**：
- **需要 UTF-8 时，FPC 下必须用 `TUPascalString`**，不要用 `TPascalString`。
- **`TUPascalString` 在两编译器下 UTF-8 都可靠**。

### 8.3 运算符差异

| 运算符 | FPC | Delphi |
|--------|-----|--------|
| `=` `<>` `>` `>=` `<` `<=` | `operator` 函数形式 | `class operator` 方法形式 |
| `+` | `operator +` 函数 | `class operator Add` |
| `:=`（从原生类型） | `operator :=` 函数 | `class operator Implicit` |
| `:=`（到原生类型） | `operator :=` 函数 | `class operator Implicit` / `Explicit` |
| `TPascalString ↔ TUPascalString` | `operator :=`（经 `Bytes`） | `Implicit`/`Explicit`（经 `Bytes`） |

### 8.4 方法实现差异

| 方法 | FPC | Delphi |
|------|-----|--------|
| `CombineCharsPP` 等拼接辅助 | 同样存在，直接操作 `buff` | 同样存在 |
| `TrimLeftChar` / `TrimRightChar` 中的符号判定 | **调用 `CharIn`（而非 `UCharIn`）**——高位可能丢失 | 调用 `CharIn`（`SystemChar = USystemChar`，无差异） |
| `TUPascalString.Implicit(TPascalString)` | 经 `Bytes`（UTF-8） | 经 `Bytes`（UTF-8） |

### 8.5 差异修复策略

**统一规则**（推荐）：

1. **需要 UTF-8 用 `TUPascalString`**：不要用 `TPascalString` 的 `Bytes`。
2. **需要 ANSI 用 `TPascalString`**：如果内容是纯 ASCII，无差异；含高位字节时只信任 `TEncoding.ANSI`。
3. **跨类型转换**：用 `Bytes`（UTF-8）显式中转，不要依赖隐式转换。
4. **`TrimLeftChar`/`TrimRightChar`**：处理非 ASCII 时手动实现或改用 `DeleteChar`。

---

## 第 9 章 编码与字符串处理

### 9.1 三种编码空间

```mermaid
flowchart TD
    subgraph S1["FPascalString 内部（FPC）"]
        F1["AnsiChar[]<br/>（1 字节/字符，系统代码页语义）"]
    end
    subgraph S2["UPascalString 内部（FPC/Delphi）"]
        U1["UnicodeChar[]<br/>（2 字节/字符，UTF-16）"]
    end
    subgraph S3["原生字符串（编译期）"]
        N1["FPC: AnsiString<br/>Delphi: UnicodeString"]
    end

    F1 -->|"Text 属性"| N1
    U1 -->|"Text 属性"| N1
    F1 -->|"Bytes（FPC 下经 Text）"| UTF8["UTF-8 字节"]
    U1 -->|"Bytes（直接）"| UTF8

    style F1 fill:#ffe6e6,stroke:#a00
    style U1 fill:#e8ffe8,stroke:#0a0
    style UTF8 fill:#e8f4ff,stroke:#444
```

### 9.2 无损路径速查

| 需求 | 推荐路径 | 避免路径 |
|------|---------|---------|
| 读取 UTF-8 字节 | `TUPascalString.Bytes` | `TPascalString.Bytes`（FPC 下不可靠） |
| 从 UTF-8 字节设置 | `u.Bytes := ...`（`TUPascalString`） | `s.Bytes := ...`（FPC 下 `TPascalString`） |
| 跨类型转换 | `u.Bytes := s.Bytes`（显式） | 依赖隐式转换 |
| 输出到文件 | `u.Bytes` 或 `u.BOMBytes` | `s.Text` 经 `TEncoding.UTF8.GetBytes` |
| 面向 UI 显示 | `u.Text`（UnicodeString） | `TPascalString.Text`（FPC 下 AnsiString） |

### 9.3 GBK / Latin-1 回退（P10-3 关联）

**场景**：未知编码的字节流，尽可能解码为文本。

**❌ 错误**（`AnsiString` + `SetLength` + `Move`）：
```pascal
var
  Decoded: AnsiString;
  i: integer;
begin
  try
    Decoded := TEncoding.UTF8.GetString(rawBytes);
  except
    try
      Decoded := TEncoding.GetEncoding(936).GetString(rawBytes);
    except
      SetLength(Decoded, Length(rawBytes));      (* ❌ 单位混乱 *)
      for i := 0 to Length(rawBytes) - 1 do
        Decoded[i + 1] := AnsiChar(rawBytes[i]); (* ❌ 高位丢失 *)
    end;
  end;
end;
```

**✅ 正确**（`USystemString` + `WideChar` 逐字节映射）：
```pascal
var
  Decoded: USystemString;
  i: integer;
begin
  try
    Decoded := TEncoding.UTF8.GetString(rawBytes);
  except
    try
      Decoded := TEncoding.GetEncoding(936).GetString(rawBytes);
    except
      SetLength(Decoded, Length(rawBytes));
      for i := 0 to Length(rawBytes) - 1 do
        Decoded[i + 1] := WideChar(rawBytes[i]);   (* ✅ Unicode 空间 *)
    end;
  end;
end;
```

---

## 第 10 章 完整使用范式

### 10.1 基础字符串操作

```pascal
var
  s, t: TUPascalString;
begin
  s := 'Hello, 世界!';
  s.Chars[8] := 'w';              // 'Hello, 世界!' → 索引 8 是 '世' 的位置? 
                                  // 注意：Chars 是按 UTF-16 码元计数
  t := s.Copy(8, 5);              // 从第 8 个码元起取 5 个
  if t.Same('WORLD') then         // True（不区分大小写）
    s.Append(' [matched]');
  s.Bytes := TEncoding.UTF8.GetBytes('你好');  // 从 UTF-8 设置
end;
```

### 10.2 遍历删除字符

```pascal
var
  s, r: TUPascalString;
begin
  s := 'Hello, World!';
  r := s.DeleteChar(' ,!');              // 'HelloWorld'
  r := s.DeleteChar([uc0to9, ucAtoZ]);   // 删除数字和字母
end;
```

### 10.3 编码转换

```mermaid
sequenceDiagram
    participant App as 应用代码
    participant US as TUPascalString
    participant Enc as TEncoding

    App->>US: u := '你好'
    App->>US: u.Bytes
    US->>Enc: TEncoding.UTF8.GetBytes(buff)
    Enc-->>US: TBytes
    US-->>App: UTF-8 bytes

    App->>US: u2.Bytes := utf8Bytes
    US->>Enc: TEncoding.UTF8.GetString(utf8Bytes)
    Enc-->>US: UnicodeString
    US->>US: Text := UnicodeString
    US-->>App: 设置完成
```

### 10.4 Smith-Waterman 相似度

```pascal
var
  a, b, d1, d2: TUPascalString;
  score: Double;
  Same, Diff: Integer;
begin
  a := 'kitten';
  b := 'sitting';
  // 带 diff 输出
  score := USmithWatermanCompare(a, b, d1, d2, False, '-');
  // 只取计数
  score := USmithWatermanCompare(a, b, Same, Diff);
end;
```

### 10.5 与 Z.Core 集成

```pascal
var
  Hash: TBig_Hash_Pair_Pool<TUPascalString, Integer>;
begin
  Hash := TBig_Hash_Pair_Pool<TUPascalString, Integer>.Create(1024);
  try
    Hash.On_Get_Key := function(const Key_: PUPascalString; var Hash_: THash)
      begin
        Hash_ := Key_^.hash;
      end;
    Hash.On_Compare_Key := procedure(const K1, K2: PUPascalString; var IsSame: Boolean)
      begin
        IsSame := K1^.Same(K2^);
      end;
    Hash.Add('Hello', 1, True);
    Hash.Add('HELLO', 2, True);   // 会覆盖 1
  finally
    Hash.Free;
  end;
end;
```

**⚠️ 注意**：`TBig_Hash_Pair_Pool` 的默认比较是 `CompareMemory`（逐字节）。用 `TUPascalString` 作 Key 时，**必须**重写 `On_Compare_Key` 和 `On_Get_Key`。

### 10.6 批量替换

见 §7.10。

---

## 第 11 章 反例集

### 11.1 越界访问

```pascal
var
  s: TPascalString;
begin
  s := 'abc';
  // ❌ 错误 1：SetChars 越界不检查
  s.Chars[10] := 'x';           // 崩（buff[9] 越界）

  // ❌ 错误 2：空串 SetFirst / SetLast
  s.Clear;
  s.First := 'x';               // 崩（buff[0] 越界）

  // ✅ 正确：先确保长度
  s.Len := 1;
  s.First := 'x';
end;
```

### 11.2 编码陷阱

```pascal
var
  s: TPascalString;
  b: TBytes;
begin
  // ❌ 错误：FPC 下用 ANSI 属性处理非 ASCII 字节
  b := [$C4, $E3];              // 这是 GBK "你"
  s.ANSI := b;                  // FPC 下会把每字节当 Latin-1 字符
  // s 现在是两个字符 'Äã'，而不是 '你'

  // ✅ 正确：用 TUPascalString
  var u: TUPascalString;
  u.Bytes := [$E4, $BD, $A0];   // UTF-8 "你"
end;
```

### 11.3 哈希表 Key 陷阱

```pascal
var
  H: TBig_Hash_Pair_Pool<TPascalString, Integer>;
begin
  H := TBig_Hash_Pair_Pool<TPascalString, Integer>.Create(16);
  // ❌ 错误：不重写 On_Compare_Key
  H.Add('Hello', 1, False);
  H.Add('HELLO', 2, False);
  // 'Hello' 和 'HELLO' 的内存布局不同，会被当作不同 Key
  // 但用户期望不区分大小写 → 结果错误

  // ✅ 正确：重写 On_Get_Key 和 On_Compare_Key
  H.On_Get_Key := ...;
  H.On_Compare_Key := ...;
end;
```

### 11.4 Smith-Waterman 内存耗尽

```pascal
var
  a, b: TPascalString;
  score: Double;
begin
  SetLength(a.buff, 50000);
  SetLength(b.buff, 50000);
  // ❌ 错误：50000 * 50000 * 8 = 20 GB，分配失败
  score := SmithWatermanCompare(a, b);  // 返回 -1
end;
```

### 11.5 `Delete(idx, cnt)` 的边界

```pascal
var
  s: TPascalString;
begin
  s := 'abcdef';
  s.Delete(3, 100);             // idx+cnt = 103 > Len=6
  // 实际行为：Text := GetString(1, 3)  →  s = 'ab'
  // 注意：会丢掉 idx+cnt 之外的部分，而不是 "尽量删"
end;
```

### 11.6 `Append` 性能陷阱

```pascal
// ❌ 错误：循环 Append 单字符会多次 SetLength
var
  s: TPascalString;
  i: Integer;
begin
  for i := 1 to 10000 do
    s.Append('a');              // 10000 次 SetLength，可能有 O(n²) 隐患
end;

// ✅ 正确：预分配长度，直接写 buff
var
  s: TPascalString;
  i: Integer;
begin
  s.Len := 10000;
  for i := 1 to 10000 do
    s.Chars[i] := 'a';
end;
```

### 11.7 `RandomString` 范围

```pascal
// 不会生成 '~'（0x7E）
s := TPascalString.RandomString(10);   // 字符范围 [0x20, 0x7D]
```

### 11.8 运算符与 `Same` 的语义差异

```pascal
var
  a, b: TPascalString;
begin
  a := 'Hello';
  b := 'HELLO';
  if a = b then           // ❌ False（区分大小写）
    ...;
  if a.Same(b) then       // ✅ True（不区分大小写）
    ...;
end;
```

### 11.9 `Z.UReplace` 未排序导致替换错误

```pascal
// ❌ 错误：不排序
var
  batch: TU_ArrayBatch;
begin
  SetLength(batch, 2);
  batch[0].sour := 'hell';       // 短模式先出现
  batch[0].dest := 'X';
  batch[1].sour := 'hello';      // 长模式后出现
  batch[1].dest := 'Y';

  // U_BatchReplace('hello world', batch, False, True, 1, 0)
  // 结果：'Xo world'（'hell' 先匹配，'o' 保留）
  // ❌ 期望：'Y world'
end;

// ✅ 正确：先排序
U_SortBatch(batch);
// batch[0] 是 'hello'（长度 5），batch[1] 是 'hell'（长度 4）
// 结果：'Y world'
```

### 11.10 `Z.UReplace` 回调的 `Accept` 参数无效

```pascal
// ⚠️ 源码中 `Accept` 参数被声明但未使用
result := U_Replace(s, 'old', 'new', False, True, 1, 0, nil,
  procedure(bPos, ePos: Integer; sour, dest: PUPascalString; var Accept: Boolean)
  begin
    Accept := False;   // ⚠️ 无效！不会阻止替换
  end);
```

**结论**：`Accept` 是预留参数，当前实现中不起作用。

### 11.11 `Z.UReplace` 的 CRLF 处理

```pascal
// ⚠️ U_ComputeTextPoint 对单独 #13 只重置列
var
  p: TUPascalString;
begin
  p := 'a'#13'b';   // CR 单独（旧 Mac 换行）
  // U_ComputeTextPoint(@p, 3) → X=1, Y=1（CR 不增加行）
end;
```

---

## 第 12 章 与 Z.Core 的契约

### 12.1 类型依赖

```mermaid
flowchart TD
    A["Z.PascalStrings / Z.UPascalStrings"] --> B["TCore_Stream / TCore_Object (Z.Core)"]
    A --> C["TRandom / TMT19937Random (Z.Core)"]
    A --> D["TAtomVar&lt;T&gt; (Z.Core)"]
    A --> E["CopyPtr / FillPtr / DeltaStep (Z.Core)"]
    A --> F["GetMemory / FreeMemory (Z.Core)"]
    A --> G["THash / THash64 (Z.Core)"]
    A --> H["TGenericsList (Z.Core)"]
    A --> I["TMem64 (Z.MemoryStream) — Z.UReplace 用"]

    style A fill:#e8f4ff,stroke:#444
```

### 12.2 线程安全

| 组件 | 线程安全 |
|------|---------|
| `TPascalString` / `TUPascalString`（record） | ❌ 否（值语义，但内部动态数组无锁） |
| `TAtomPascalString` / `TAtomUPascalString` | ⚠️ 部分（内部 `TCritical`，非硬件原子） |
| `U_BuildBatch` / `U_SortBatch` | ❌ 否 |
| `U_BatchReplace` / `U_Replace` | ❌ 否 |
| `U_CharIsSymbol` / `U_IsWord` | ✅ 是（纯函数） |
| `U_ComputeTextPoint` | ✅ 是（纯函数） |

### 12.3 与 `DisposeObject` 的兼容性

`TPascalString` 是 record，**不需要 `DisposeObject`**。它的 `buff` 是动态数组，由编译器自动管理生命周期。

**但**：`BuildXxxChar` 返回的内存是 `GetMemory` 分配的，**必须**用 `FreeMemory` 释放，**不能**用 `DisposeObject`。

### 12.4 与 `TBigList` 的兼容性

```pascal
var
  L: TBigList<TPascalString>;
  It: TBigList<TPascalString>.TRepeat___;
begin
  L := TBigList<TPascalString>.Create;
  try
    L.Add('Hello');
    L.Add('World');
    if L.Num > 0 then
      with L.Repeat_ do
        repeat
          // Queue^.Data 是 TPascalString
        until not Next;
  finally
    L.Free;
  end;
end;
```

**⚠️ 注意**：`TBigList` 的 `Remove_P` / `Add` 是**值拷贝**，`TPascalString` 的 `buff` 会被复制。

---

## 第 13 章 诚实的不确定清单

> 以下是我从源码**无法完全确定**的点。若 AI 需要在这些场景下工作，**必须回查源码或询问人类**。

1. **`SetChars(index <= 0)` 的行为**
   - 源码：`buff[index - 1] := Value;` 直接执行。
   - **推测**：会崩或未定义。**不要在 `index <= 0` 时调用**。

2. **`Copy(index <= 0, ...)` 的行为**
   - 源码：`if (index - 1) + Count > L_ then Count := L_ - (index - 1);`
   - **推测**：未定义。**不要在 `index <= 0` 时调用**。

3. **`TPascalString` 的 `Bytes` 在 FPC 下的编码语义**
   - 源码：`Result := SysUtils.TEncoding.UTF8.GetBytes(Text);` 其中 `Text` 是 `AnsiString`。
   - FPC 的 `TEncoding.UTF8.GetBytes(AnsiString)` 究竟是把每个字节当作 Latin-1 重新编码，还是直接返回字节？
   - **推测**：可能重编码，对 `> 0x7F` 的字节会变化。**不要依赖**。

4. **`TUPascalString.TrimLeftChar` / `TrimRightChar` 中的 `CharIn` 调用**
   - 源码调 `CharIn` 而不是 `UCharIn`。
   - **建议**：避免用这两个方法处理含非 ASCII 的字符串。

5. **`SmithWatermanCompare` 返回 -1 与"完全不匹配"的区分**
   - 源码在 `identity = 0` 时返回 -1。
   - **无法区分**：调用方需自行处理。

6. **`MaxSmithWatermanMatrix` 是全局变量**
   - **非线程安全**。

7. **`U_Replace` 回调的 `Accept` 参数**
   - **源码未使用**。设置 `Accept := False` 不会取消替换。

8. **`U_ComputeTextPoint` 对单独 `#13` 的处理**
   - 源码：只重置列，不增加行。
   - **不确定**：是否与用户预期一致（旧 Mac 用 CR 换行）。

9. **`U_BatchReplace` 中 `Info.dest_bPos` 的语义**
   - 源码：`m64.Size div USystemCharSize + 1`（当前累积输出的字符位置）。
   - **不确定**：多模式替换时，`dest_bPos` 是否稳定（因为输出是流式累积）。

10. **`TPascalString + RawByteString` 在 FPC 下的实际行为**
    - 源码：`operator + (const a: TPascalString; const b: SystemString): TPascalString;` 和 `operator + (const a: SystemString; const b: TPascalString): TPascalString;`。
    - `RawByteString` 会隐式转换为 `AnsiString`（FPC 下两者相同）。
    - **不确定**：是否与 `AnsiString` 版本完全一致。

11. **`U_SortBatch` 对相等长度模式的排序**
    - 快速排序**不稳定**。
    - **推测**：相等长度模式的相对顺序**未定义**。

12. **`BOMBytes` 在 FPC 下 `GetPreamble` 的行为**
    - **建议**：手动拼 BOM。

13. **`TAtomPascalString` 的"原子性"**
    - 内部用 `TCritical`，**不是硬件原子**。
    - **不确定**：是否与 `AtomInc` 兼容。**推测**：不兼容（两套机制）。

14. **`TOrdChars` / `TUOrdChars` 的编译期大小**
    - **推测**：由编译器决定（集合基类型的字节数）。

15. **`TPascalString` 的 `hash` 在跨平台的一致性**
    - **推测**：**不同**（因为 `SystemChar` 类型不同）。

16. **`TBig_Hash_Pair_Pool` 存储 `TPascalString` Key 的性能**
    - 每次 `Add` 会值拷贝 `TPascalString`（含 `buff` 动态数组）。
    - **建议**：测试后决定是否改用 `PPascalString`。

17. **`U_BatchReplace` 中 `m64.Size div USystemCharSize` 的整除性**
    - 写入单位是 `USystemCharSize`，`Size` 应该是其倍数。
    - **推测**：总是整数。

18. **`U_ExtractWord` 对空串的返回**
    - 源码：`if s.L = 0 then exit;` —— `Result` 是默认空数组。
    - **已确认**：返回空数组。

19. **`U_CharIsSymbol` 对 `#0` 的处理**
    - 源码的默认符号集**不包含** `#0`。
    - **不确定**：`#0` 是否应视为符号。**推测**：不应视为符号（`#0` 通常表示字符串终止）。

20. **`TUPascalString.Implicit(TPascalString)` 的转换语义**
    - 源码：`Result.Bytes := Value.Bytes;`。
    - **不确定**：如果原 `TPascalString` 存的是非 UTF-8 字节，转换会失败还是乱码。**推测**：乱码。

---

## 第 14 章 快速决策树

### 14.1 选类型

```mermaid
flowchart TD
    Start["需要字符串"] --> Q1{"需要\nUnicode？"}
    Q1 -- "是" --> U["TUPascalString\n（Z.UPascalStrings）"]
    Q1 -- "否" --> Q2{"需要\n处理 ANSI 字节流？"}
    Q2 -- "是" --> P["TPascalString\n（Z.PascalStrings）"]
    Q2 -- "否" --> Q3{"需要\n比原生 string 更快？"}
    Q3 -- "是" --> P
    Q3 -- "否" --> R["原生 string\n（足够）"]
```

### 14.2 选编码属性

```mermaid
flowchart TD
    A["需要字节表示"] --> B{"目标编码？"}
    B -- "UTF-8" --> C["s.Bytes / s.UTF8"]
    B -- "平台默认（Windows ANSI）" --> D["s.PlatformBytes"]
    B -- "Windows ANSI" --> E["s.ANSI"]
    B -- "带 BOM 的 UTF-8" --> F["s.BOMBytes"]

    C --> C1["TUPascalString 下正确\nTPascalString FPC 下不可靠"]
    D --> D1["平台相关"]
    E --> E1["Windows 特定"]
    F --> F1["写入文件时用"]

    style C1 fill:#ffe6e6,stroke:#a00
```

### 14.3 选 C 风格指针方法

```mermaid
flowchart TD
    A["需要 C 风格字符串"] --> B{"哪种字符？"}
    B -- "ANSI" --> C["BuildAnsiChar / ReadAnsiChar"]
    B -- "WideChar (UTF-16)" --> D["BuildWideChar / ReadWideChar"]
    B -- "UTF-8" --> E["BuildUTF8AnsiChar / ReadUTF8AnsiChar"]

    C --> F["调用者负责 FreeMemory"]
    D --> F
    E --> F

    style F fill:#fff7e6,stroke:#444
```

### 14.4 字符串比较

```mermaid
flowchart TD
    A["比较两个字符串"] --> B{"需要\n区分大小写？"}
    B -- "是" --> C["用 = 运算符\n或 s.Text = t.Text"]
    B -- "否" --> D["用 s.Same(t)"]

    A --> E{"需要\n从某个位置比较？"}
    E -- "是" --> F["用 s.ComparePos(Offset, t)"]

    A --> G{"需要\n查找子串位置？"}
    G -- "是" --> H["用 s.GetPos(sub, Offset)"]

    style D fill:#e8ffe8,stroke:#0a0
```

### 14.5 批量替换

```mermaid
flowchart TD
    A["需要批量替换"] --> B["构建 THashStringList 或 THashVariantList"]
    B --> C["U_BuildBatch 生成 TU_ArrayBatch"]
    C --> D["⚠️ U_SortBatch（必须，长模式优先）"]
    D --> E{"需要位置追踪？"}
    E -- "是" --> F["创建 TU_BatchInfoList\n传给 Info 参数"]
    E -- "否" --> G["Info := nil"]
    F --> H["U_BatchReplace"]
    G --> H
    H --> I["使用结果 + 检查 batch[i].sum"]

    style D fill:#ffe6e6,stroke:#a00
```

---

## 结语

### 本知识库的定位

一份**自包含、可操作、有边界**的 `Z.PascalStrings` / `Z.UPascalStrings` / `Z.UReplace` 参考。它不假装能替代源码，但能让你在 90% 的场景下正确使用，并在剩下 10% 的场景下知道该停下来问人。

### 核心承诺

- **自我审视**：本知识库的每一条结论都经过源码逐行核对。
- **可操作**：所有模式都可复制粘贴使用。
- **诚实**：不确定的地方明示，不误导。

### 快速回忆

**记住这 6 条，可以避免 90% 的坑**：

1. **`buff` 0 基，`Chars[i]` 1 基，`FirstCharPos` 因编译器而异**。
2. **`=` 运算符区分大小写，`Same` 才不区分**。
3. **FPC 下 `TPascalString.Bytes` 不可靠，需要 UTF-8 用 `TUPascalString`**。
4. **`TBig_Hash_Pair_Pool` 用字符串 Key 时必须重写 `On_Compare_Key`**。
5. **`U_BatchReplace` 前必须 `U_SortBatch`**（长模式优先）。
6. **`U_Replace` 回调的 `Accept` 参数无效**。

**如果还不确定，先看 §0.3 核心差异速查，再看第 8 章 FPC/Delphi 差异矩阵。**

---

**v2 修正摘要**：本版补齐了 `Z.UReplace` 单元，修正了若干类型转换细节，新增「索引语义对照表」和「FPC/Delphi 差异矩阵」。原文档正确的部分全部保留。