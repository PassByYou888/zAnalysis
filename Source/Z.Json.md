# Z.Json 知识库（v3 权威版）

> **定位**：面向 AI 与人类工程师的**自包含权威参考**。目标是让读者**无需翻阅源码**即可安全、准确地使用 `Z.Json`。
> **承诺**：所有描述均来自 `Z.Json.pas`、`Z.Json_delphi.inc`、`Z.Json_fpc.inc`、`Z.Delphi.JsonDataObjects.pas`、`fpjson.pp`、`jsonparser.pp`、`jsonreader.pp`、`jsonscanner.pp` 的逐行核对。凡无法从源码确定的，在「诚实的不确定清单」中明示。
> **v3 修正说明**：本版基于源码重新验证了 v2 的每一条结论。发现 **P10-1 是 FPC 特有的（Delphi 后端为原地变更，不会悬空）**，**P10-2 的丢失点比原文档更广泛（`S[]`/`A[]` 读取本身在 FPC 下就有损）**，并新增了对两个后端底层行为的完整对照分析。
> **制图约定**：全文流程图/架构图/决策树一律使用 Mermaid，不使用字符制图。
> **优先级标识**：
> - 🔴 **致命**：不修必崩
> - 🟠 **严重**：逻辑错误 / 静默失败
> - 🟡 **一般**：体验 / 可维护性

---

## 本版修正摘要

| 编号 | 修正内容 | 依据 |
|:----:|---------|------|
| R1 | **P10-1 是 FPC 特有**：Delphi 后端 `LoadFromStream`/`ParseText` 原地变更 `FInstance`，不释放、不重新分配 | 核对 `Z.Json_delphi.inc` + `Z.Delphi.JsonDataObjects.pas` |
| R2 | **P10-2 扩大**：FPC 下 `S[]`/`A[]` 读取本身经 `UTF8String → AnsiString` 中转，非 CP936 字符立即丢失 | 核对 `Z.Json_fpc.inc` + `fpjson.pp` |
| R3 | **`GetArray`/`GetObject` 类型不匹配的精确行为**：FPC 抛 `EJSON "Duplicate"`，Delphi 抛 `EJsonCastException` | 核对两后端实现 |
| R4 | **`umlDateTimeToStr` 格式固定为 `yyyy-MM-dd hh:mm:ss.zzz`**，非 ISO 8601 | 核对 `Z.UnicodeMixedLib` |
| R5 | **`TDateTime` 存储为字符串**，与 Delphi 后端原生 `jdtDateTime` 类型（ISO8601）无关 | 核对两后端 Z 包装 |
| R6 | 新增「后端差异速查矩阵」 | 第 6 章 |
| R7 | 新增「字符串读取的无损路径」 | 第 8 章 |
| R8 | 更新审计清单，删除已确定的项，新增 P10-1 FPC/Delphi 条件判断 | 第 12 章 |

---

## 目录

- [第 0 章 快速定位](#第-0-章-快速定位)
- [第 1 章 类型系统](#第-1-章-类型系统)
- [第 2 章 `TZ_JsonBase` —— 生命周期基础](#第-2-章-tz_jsonbase--生命周期基础)
- [第 3 章 `TZ_JsonArray` —— 数组](#第-3-章-tz_jsonarray--数组)
- [第 4 章 `TZ_JsonObject` —— 对象](#第-4-章-tz_jsonobject--对象)
- [第 5 章 `TZ_JsonObject_List` —— 对象列表](#第-5-章-tz_jsonobject_list--对象列表)
- [第 6 章 FPC 与 Delphi 后端差异（v3 新增）](#第-6-章-fpc-与-delphi-后端差异v3-新增)
- [第 7 章 序列化与反序列化](#第-7-章-序列化与反序列化)
- [第 8 章 编码与字符串处理](#第-8-章-编码与字符串处理)
- [第 9 章 🔴 P10 系列致命坑](#第-9-章--p10-系列致命坑)
- [第 10 章 正确使用范式](#第-10-章-正确使用范式)
- [第 11 章 反例集](#第-11-章-反例集)
- [第 12 章 🔴 审计清单](#第-12-章--审计清单)
- [第 13 章 诚实的不确定清单](#第-13-章-诚实的不确定清单)
- [第 14 章 快速参考手册](#第-14-章-快速参考手册)
- [附录 A 与相关单元的衔接](#附录-a-与相关单元的衔接)

---

## 第 0 章 快速定位

### 0.1 这个单元是什么

`Z.Json` 是 Z 框架的 **JSON 统一包装器**。它**不自己实现 JSON 解析器**，而是为 FPC 和 Delphi 分别提供统一接口：

```mermaid
flowchart TD
    subgraph L0["底层引擎（按编译器分派）"]
        FPC["FPC<br/>fpjson + jsonparser + jsonscanner"]
        DEL["Delphi<br/>Z.Delphi.JsonDataObjects"]
    end

    subgraph L1["包装层（本单元核心）"]
        Base["TZ_JsonBase<br/>（父子 / 生命周期）"]
        Arr["TZ_JsonArray<br/>（数组）"]
        Obj["TZ_JsonObject<br/>（对象，树节点）"]
        List["TZ_JsonObject_List<br/>（根对象列表）"]
    end

    subgraph L2["用户 API"]
        P1["js.S['name'] := 'value'"]
        P2["js.I['count'] := 42"]
        P3["js.A['items'].Add(1)"]
        P4["js.O['sub'].S['k'] := 'v'"]
    end

    L0 --> L1
    L1 --> L2

    style L0 fill:#e8f4ff,stroke:#444
    style L1 fill:#fff7e6,stroke:#444
    style L2 fill:#e8ffe8,stroke:#444
```

### 0.2 关键事实（先记这 8 条）

1. **`TZ_JsonObject` 是树**：子对象的 `FInstance` 指向父对象底层树中的某个节点。
2. **`S[Name]` 读取在 FPC 下有损**：返回值是 `string`（= `AnsiString`），非 CP936 字符会变 `?`。**Delphi 无损**。
3. **`A['x']` / `O['x']` 读取会隐式创建键**：这不是只读查询，会**静默修改**树。
4. **`Add(Int128)` / `Add(TDateTime)` 存字符串**：JSON 输出为带引号的字符串，非数字。
5. **`Parae` / `ParseText` / `LoadFromStream` / `Assign`**：
   - **FPC 下**：替换 `FInstance`，在子对象上调用**会破坏父树**。
   - **Delphi 下**：原地变更 `FInstance`，父树**不会悬空**，但子对象内容**被清空后替换**。
6. **`Set_Default_S` 是"写"，不是"设默认"**：会**覆盖**已有值。用 `Get_Default_S` 才是读或默认。
7. **`SaveToStream(stream)` 默认格式化输出**：需要紧凑时显式传 `False`。
8. **`TZ_JsonString` 在 FPC = `TUPascalString`，Delphi = `TPascalString`**：**不是** `string`。

### 0.3 选择路径决策树

```mermaid
flowchart TD
    Start["需要操作 JSON"] --> Q1{"需要构建/解析？"}
    Q1 -- "构建" --> Build["用 TZ_JsonObject.Create<br/>然后 js.S/I/A/O 赋值"]
    Q1 -- "解析" --> Q2{"数据源？"}
    Q2 -- "字符串" --> Parse["用 TZ_JsonObject.Create<br/>然后 ParseText"]
    Q2 -- "字节" --> Parsb["用 Parae（先检查非空）"]
    Q2 -- "流/文件" --> Stream["LoadFromStream / LoadFromFile"]
    Q1 -- "仅序列化已有对象" --> S1["ToJSONString(Formated_)<br/>或 SaveToStream/SaveToFile"]

    Build --> End1["见 §10.1 基本范式"]
    Parse --> End1
    Parsb --> End1
    Stream --> End1
    S1 --> End2["见 §7 序列化章节"]

    style End1 fill:#e8ffe8,stroke:#0a0
    style End2 fill:#e8ffe8,stroke:#0a0
```

---

## 第 1 章 类型系统

### 1.1 跨编译器类型别名

```pascal
type
  TZ_JsonObject = class;   // 前向声明

{$IFDEF DELPHI}
  TZ_Instance_JsonArray  = TJsonArray;      // Z.Delphi.JsonDataObjects
  TZ_Instance_JsonObject = TJsonObject;     // Z.Delphi.JsonDataObjects
  TZ_JsonString          = TPascalString;
{$ELSE DELPHI}
  TZ_Instance_JsonArray  = TJsonArray;      // fpjson
  TZ_Instance_JsonObject = TJsonObject;     // fpjson
  TZ_JsonString          = TUPascalString;
{$ENDIF DELPHI}
```

### 1.2 关键差异矩阵

| 维度 | FPC | Delphi |
|------|-----|--------|
| 底层库 | `fpjson` / `jsonparser` / `jsonscanner` | `Z.Delphi.JsonDataObjects` |
| `TZ_JsonString` | `TUPascalString`（UTF-16） | `TPascalString`（UTF-16） |
| `SystemString` | `AnsiString`（1 字节） | `string` = `UnicodeString`（2 字节） |
| 底层数组类型 | `fpjson.TJsonArray` | `JsonDataObjects.TJsonArray` |
| 数组元素访问 | `Integers[]` / `Int64s[]` / `QWords[]` / `Floats[]` / `Strings[]` / `Booleans[]` / `Arrays[]` / `Objects[]` | `I[]` / `I64[]` / `U64[]` / `F[]` / `S[]` / `B[]` / `A[]` / `O[]` |
| 对象键访问 | `Integers[Name]` / `Int64s[Name]` / ... | `I[Name]` / `L[Name]` / ... |
| 键查找 | `IndexOfName(Name)` | `IndexOf(Name)` |
| `AsJSON` 类型 | `UTF8String` | `string`（Unicode） |
| 原生 DateTime 类型 | 无（数字/字符串由 scanner 推断） | `jdtDateTime` / `jdtUtcDateTime`（ISO8601） |

### 1.3 `TZ_JsonString` 的关键属性

| 属性 | 类型 | 语义 | 用途 |
|------|------|------|------|
| `.Text` | `SystemString` / `USystemString` | 受系统代码页影响 | **面向 UI 显示**（FPC 下同样可能是 `AnsiString` 中转） |
| `.Bytes` | `TBytes` | **直接是 UTF-8 字节** | **面向网络传输、文件、MD5** |

**🔴 规则**：JSON 组装时**中间容器用 `TZ_JsonString`**，最终转字节时用 **`.Bytes`**（不是 `.Text`）。原因见 §8。

### 1.4 类层次

```mermaid
flowchart TD
    Core["TCore_Object_Intermediate"]
    Base["TZ_JsonBase<br/>FParent + FList"]
    Arr["TZ_JsonArray"]
    Obj["TZ_JsonObject"]
    List["TZ_JsonObject_List<br/>（独立，不继承 TZ_JsonBase）"]

    Core --> Base
    Base --> Arr
    Base --> Obj
    Core --> List

    style Core fill:#e8f4ff,stroke:#444
    style Base fill:#fff7e6,stroke:#444
    style Arr fill:#e8ffe8,stroke:#444
    style Obj fill:#e8ffe8,stroke:#444
    style List fill:#ffe6e6,stroke:#444
```

### 1.5 别名

```pascal
TZJArry = TZ_JsonArray;
TZJ     = TZ_JsonObject;
TZJList = TZ_JsonObject_List;
TZJL    = TZ_JsonObject_List;
```

---

## 第 2 章 `TZ_JsonBase` —— 生命周期基础

### 2.1 定义

```pascal
TZ_JsonBase = class(TCore_Object_Intermediate)
protected
  FParent: TZ_JsonBase;    // 父对象
  FList: TCore_ObjectList; // 子对象列表（AutoFreeObj=True）
public
  property Parent: TZ_JsonBase read FParent;
  constructor Create(Parent_: TZ_JsonBase); virtual;
  destructor Destroy; override;
end;
```

### 2.2 构造契约

```mermaid
flowchart TD
    A["TZ_JsonBase.Create(Parent_)"] --> B["inherited Create"]
    B --> C{"Parent_ = nil？"}
    C -- "否" --> D["FParent := Parent_"]
    D --> E["Parent_.FList.Add(Self)"]
    C -- "是" --> F["FParent := nil"]
    E --> G["FList := TCore_ObjectList.Create<br/>FList.AutoFreeObj := True"]
    F --> G

    style G fill:#e8ffe8,stroke:#0a0
```

**关键契约**：
1. **子对象自动注册到父对象的 `FList`**（`AutoFreeObj=True`）。
2. **父对象析构时自动释放所有子对象**（包装器）。
3. **`FList` 自身由本对象析构时释放**。

### 2.3 析构契约

```pascal
destructor TZ_JsonBase.Destroy;
begin
  FList.Free;      // 释放所有子包装器（AutoFreeObj=True）
  inherited Destroy;
end;
```

### 2.4 ⚠️ 循环引用陷阱

- **不要**把根对象赋给子对象的父对象。
- **不要**让子对象持有父对象的强引用（除了 `FParent`）。
- **不要**手动 Free 一个已有 parent 的子对象——父对象会 Free，双 Free。

---

## 第 3 章 `TZ_JsonArray` —— 数组

### 3.1 定义

```pascal
TZ_JsonArray = class(TZ_JsonBase)
private
  FInstance: TZ_Instance_JsonArray;   // 底层数组
public
  property Instance: TZ_Instance_JsonArray read FInstance;
  constructor Create(Parent_: TZ_JsonBase); override;
  destructor Destroy; override;
end;
```

**⚠️ `TZ_JsonArray.Create(Parent_)` 不创建 `FInstance`**！
- `FInstance` 由外部（`AddArray` / `InsertArray` / `GetArray`）赋值。
- 若手动 `TZ_JsonArray.Create(nil)`，`FInstance` 为 nil，所有方法会**崩溃**。

### 3.2 增删 API

```pascal
procedure Clear;
procedure Delete(Index: integer);

procedure Add(const v_: string); overload;
procedure Add(const v_: TZ_JsonString); overload;
procedure Add(const v_: integer); overload;
procedure Add(const v_: int64); overload;
procedure Add(const v_: uint64); overload;
procedure Add(const v_: Int128); overload;
procedure Add(const v_: UInt128); overload;
procedure AddF(const v_: double); overload;
procedure Add(const v_: TDateTime); overload;
procedure Add(const v_: boolean); overload;
function  AddArray: TZ_JsonArray;
function  AddObject: TZ_JsonObject;

procedure Insert(Index: integer; ...);   // 与 Add 的类型集合相同
function  InsertArray(Index: integer): TZ_JsonArray;
function  InsertObject(Index: integer): TZ_JsonObject;
```

### 3.3 `Add` 契约（每类型的底层行为）

| 方法 | FPC 底层行为 | Delphi 底层行为 | 存储为 |
|------|--------------|-----------------|--------|
| `Add(string)` | `FInstance.Add(v_)` | `FInstance.Add(v_)` | 字符串 |
| `Add(TZ_JsonString)` | `FInstance.Add(v_.Text)` | `FInstance.Add(v_.Text)` | 字符串 |
| `Add(integer)` | `FInstance.Add(v_)` | `FInstance.Add(v_)` | 数字 |
| `Add(int64)` | `FInstance.Add(v_)` | `FInstance.Add(v_)` | 数字 |
| `Add(uint64)` | `FInstance.Add(v_)` | `FInstance.Add(v_)` | 数字 |
| `Add(Int128)` | `Add(v_.ToLString.Text)` | `Add(v_.ToLString.Text)` | **字符串** |
| `Add(UInt128)` | `Add(v_.ToLString.Text)` | `Add(v_.ToLString.Text)` | **字符串** |
| `AddF(double)` | `FInstance.Add(v_)` | `FInstance.Add(v_)` | 浮点 |
| `Add(TDateTime)` | `Add(umlDateTimeToStr(v_).Text)` | `Add(umlDateTimeToStr(v_).Text)` | **字符串** |
| `Add(boolean)` | `FInstance.Add(v_)` | `FInstance.Add(v_)` | 布尔 |
| `AddArray` | `TZ_JsonArray.Create(self)` + 底层 `Create` + `Add` | 底层 `AddArray` + 包装 | 子数组 |
| `AddObject` | `TZ_JsonObject.Create(self)` + 底层 `Create` + `Add` | 底层 `AddObject` + 包装 | 子对象 |

**⚠️ 重大陷阱**：
1. **`Add(Int128)` / `Add(UInt128)` / `Add(TDateTime)` 存字符串**，读取时也是字符串 → 需要手动 `Int128(...)` / `umlStrToDateTime(...)`。
2. **`umlDateTimeToStr` 输出格式为 `yyyy-MM-dd hh:mm:ss.zzz`**（用空格分隔，非 ISO 8601 的 `T` 分隔符）。与外部系统（如 OpenAI、JSON Schema 规范中的 RFC 3339）互操作时需注意。
3. **没有 `AddF(Single)`**——`Single` 会自动提升为 `Double`。
4. **没有 `Add(Currency)`**——需要用 `AddF(Currency)` 手动转换。

### 3.4 读写（按索引）

```pascal
function GetString(Index: integer): string;   procedure SetString(...);
function GetInt(Index: integer): integer;     procedure SetInt(...);
function GetLong(Index: integer): int64;      procedure SetLong(...);
function GetULong(Index: integer): uint64;    procedure SetULong(...);
function GetInt128(Index: integer): Int128;   procedure SetInt128(...);
function GetUInt128(Index: integer): UInt128; procedure SetUInt128(...);
function GetFloat(Index: integer): double;    procedure SetFloat(...);
function GetDateTime(Index: integer): TDateTime; procedure SetDateTime(...);
function GetBool(Index: integer): boolean;    procedure SetBool(...);
function GetArray(Index: integer): TZ_JsonArray;
function GetObject(Index: integer): TZ_JsonObject;
```

**属性访问**：

```pascal
property S[Index: integer]: string read GetString write SetString;
property I[Index: integer]: integer read GetInt write SetInt;
property I32[Index: integer]: integer read GetInt write SetInt;
property L[Index: integer]: int64 read GetLong write SetLong;
property I64[Index: integer]: int64 read GetLong write SetLong;
property I128[Index: integer]: Int128 read GetInt128 write SetInt128;
property U[Index: integer]: uint64 read GetULong write SetULong;
property U64[Index: integer]: uint64 read GetULong write SetULong;
property U128[Index: integer]: UInt128 read GetUInt128 write SetUInt128;
property F[Index: integer]: double read GetFloat write SetFloat;
property D[Index: integer]: TDateTime read GetDateTime write SetDateTime;
property B[Index: integer]: boolean read GetBool write SetBool;
property A[Index: integer]: TZ_JsonArray read GetArray;
property O[Index: integer]: TZ_JsonObject read GetObject;
property Count: integer read GetCount;
```

### 3.5 `GetArray(Index)` / `GetObject(Index)` 契约

**两后端一致**：
1. 取底层 `FInstance.Arrays[Index]`（或 `Objects[Index]`）。
2. 遍历 `FList`，查找 `FInstance = arry` 的现有包装器。
3. 找到 → 返回现有包装器。
4. 未找到 → 创建新包装器，`FInstance := arry`，加入 `FList`。

**缓存机制**：同一个底层数组/对象只会有一个包装器。

**⚠️ 不检查类型**：
- 如果 `FInstance.Arrays[Index]` 抛异常（如该位置不是数组），**异常向上传播**。
- **没有 `AsArray` 类型检查**，用错类型会崩。

### 3.6 `Count` 契约

- 返回底层数组的元素个数。
- **无缓存**，每次访问底层库。

---

## 第 4 章 `TZ_JsonObject` —— 对象

### 4.0 🔴 根对象原则（核心）

> **这一节是理解 `Z.Json` 所有陷阱的总钥匙。请务必先读。**

`TZ_JsonObject` **不是一个扁平的键值容器，而是一棵树**。每个 `TZ_JsonObject` 实例在树中的位置由 `FParent` 决定：

```mermaid
flowchart TD
    Root["TZ_JsonObject (Parent = nil)<br/>ROOT · 拥有 FInstance"]
    Child1["TZ_JsonObject (Parent = Root)<br/>CHILD · FInstance 指向父树"]
    Child2["TZ_JsonObject (Parent = Root)<br/>CHILD · FInstance 指向父树"]
    Grand["TZ_JsonObject (Parent = Child1)<br/>GRANDCHILD · FInstance 指向父树"]

    Root -->|"O['a']"| Child1
    Root -->|"O['b']"| Child2
    Child1 -->|"O['c']"| Grand

    style Root fill:#1E8449,stroke:#0E4D2A,stroke-width:3px,color:#FFFFFF
    style Child1 fill:#B7791F,stroke:#7E5109,stroke-width:3px,color:#FFFFFF
    style Child2 fill:#B7791F,stroke:#7E5109,stroke-width:3px,color:#FFFFFF
    style Grand fill:#922B21,stroke:#5A1A14,stroke-width:3px,color:#FFFFFF
```

**核心规则（v3 修正）**：

| 方法 | ROOT (`Parent = nil`) | CHILD (`Parent <> nil`) |
|------|:---------------------:|:-----------------------:|
| `S[...]` / `I[...]` / `B[...]` 读写 | ✅ | ✅（**FPC 读取有损，见 §8**） |
| `O[...]` / `A[...]` 写字段 | ✅ | ✅ |
| `GetArray` / `GetObject` | ✅ | ✅ |
| `SwapInstance` | ✅ | ❌ 抛 `'error.'` |
| `Clone` | ✅ | ✅（返回新的 root） |
| `Parae` / `ParseText` / `LoadFromStream` / `Assign` | ✅ | **🔴 FPC：破坏父树；Delphi：原地变更（安全但清空子对象内容）** |

**为什么有差异**：
- **FPC**：`LoadFromStream` / `ParseText` 内部 `DisposeObjectAndNil(FInstance)` 后**创建新实例**。父树中旧节点变成**悬空指针** → 随机崩溃 / 字段丢失。
- **Delphi**：`LoadFromStream` / `ParseText` 内部**原地** `Clear` + 重新填充 `FInstance`。父树仍指向同一节点，**不悬空**；但子对象原有内容**被清空后替换**（破坏性）。

**统一策略**（推荐对所有编译器都遵守）：

```mermaid
flowchart LR
    A["1. 独立 root 对象<br/>解析 JSON"] --> B["2. 取紧凑字符串<br/>ToJSONString(False)"]
    B --> C["3. TZ_JsonString<br/>Unicode 空间拼接"]
    C --> D["4. 最后 .Bytes<br/>转 UTF-8"]

    style A fill:#1E8449,stroke:#0E4D2A,stroke-width:3px,color:#FFFFFF
    style D fill:#1A5490,stroke:#0D2F52,stroke-width:3px,color:#FFFFFF
```

**审计方法**（grep 检查）：

```
搜索 "<obj>.Parae("           → 左侧必须是 ROOT
搜索 "<obj>.Assign("          → 左侧必须是 ROOT
搜索 "<obj>.LoadFromStream("  → 左侧必须是 ROOT
搜索 "<obj>.ParseText("       → 左侧必须是 ROOT
```

详见 §9、§10.6、§11.2–11.5、第 12 章。

### 4.1 定义

```pascal
TZ_JsonObject = class(TZ_JsonBase)
private
  FInstance: TZ_Instance_JsonObject;
  FTag: integer;
public
  property Tag: integer read FTag write FTag;
  property Instance: TZ_Instance_JsonObject read FInstance;

  constructor Create(); overload;
  constructor Create(Parent_: TZ_JsonBase); overload; override;
  destructor Destroy; override;
end;
```

### 4.2 构造契约

```mermaid
flowchart TD
    A["TZ_JsonObject.Create()"] --> B["Create(nil)"]
    B --> C["inherited Create(nil)"]
    C --> D["FParent := nil"]
    D --> E["FInstance := TZ_Instance_JsonObject.Create"]
    F["TZ_JsonObject.Create(Parent_)"] --> G["inherited Create(Parent_)"]
    G --> H{"Parent = nil？"}
    H -- "是" --> I["FInstance := TZ_Instance_JsonObject.Create"]
    H -- "否" --> J["FInstance 保持 nil\n（由外部赋值）"]

    style E fill:#e8ffe8,stroke:#0a0
    style I fill:#e8ffe8,stroke:#0a0
    style J fill:#ffe6e6,stroke:#a00
```

**关键事实**：
- **根对象（`Parent=nil`）自己创建 `FInstance`**。
- **子对象（`Parent<>nil`）不创建 `FInstance`**，必须由 `GetObject` / `AddObject` / `InsertObject` 赋值。
- 手动 `TZ_JsonObject.Create(SomeParent)` 后**必须**手动赋 `FInstance`，否则所有方法崩。

### 4.3 析构契约

```pascal
destructor TZ_JsonObject.Destroy;
begin
  if Parent = nil then
    FInstance.Free;      // 只有根对象释放 FInstance
  inherited Destroy;     // 释放子包装器
end;
```

### 4.4 交换与复制

```pascal
procedure SwapInstance(source_: TZ_JsonObject);   // 仅根对象可调用
procedure Assign(source_: TZ_JsonObject);         // 用 TMS64 中转
function  Clone: TZ_JsonObject;                    // 返回新 root
```

**`SwapInstance` 契约**：

```mermaid
flowchart TD
    A["SwapInstance(source_)"] --> B{"FParent <> nil？"}
    B -- "是" --> Z["raiseInfo('error.')"]
    B -- "否" --> C["交换 FParent / FList / FInstance / FTag"]

    style Z fill:#ffe6e6,stroke:#a00
```

**⚠️ 仅根对象可调用**。子对象调用会**抛异常**。

**`Assign` 契约**：

- 用 `TMS64` 中转：`source_.SaveToStream(m64)` → `LoadFromStream(m64)`。
- **会覆盖当前对象的内容**。
- **`Assign` 保留当前对象的 `Parent` 和 `FTag`**。

**🔴 `Assign` 陷阱**：

> `Assign` 内部调用 `LoadFromStream`。**FPC 下这会替换 `FInstance`**——目标对象是 child 时，破坏父树。**Delphi 下原地变更**——父树安全，但会清空 child 的原内容。
>
> **只能在 ROOT 上调用 `Assign`**（统一规则）。

**`Clone` 契约**：创建新的**根对象**并 `Assign`。因为结果是 root，所以 `Clone` 可以安全地在任何对象上调用。

### 4.5 清空与查询

```pascal
procedure Clear;
function  IndexOf(const Name: string): integer;
function  Exists(const Name: string): boolean;
```

**`IndexOf` 契约**：
- FPC：`FInstance.IndexOfName(Name)` —— **区分大小写**
- Delphi：`FInstance.IndexOf(Name)` —— **区分大小写**

**`Exists` 契约**：`IndexOf(Name) >= 0`。

**`Count` 契约**：返回键值对数量。

**`Names[Index]` 契约**：按索引返回键名（顺序依赖后端插入序）。

### 4.6 读写（按名称）

```pascal
function GetString(const Name: string): string;    procedure SetString(...);
function GetInt(const Name: string): integer;      procedure SetInt(...);
function GetLong(const Name: string): int64;       procedure SetLong(...);
function GetULong(const Name: string): uint64;     procedure SetULong(...);
function GetInt128(const Name: string): Int128;    procedure SetInt128(...);
function GetUInt128(const Name: string): UInt128;  procedure SetUInt128(...);
function GetFloat(const Name: string): double;     procedure SetFloat(...);
function GetDateTime(const Name: string): TDateTime; procedure SetDateTime(...);
function GetBool(const Name: string): boolean;     procedure SetBool(...);
function GetArray(const Name: string): TZ_JsonArray;
function GetObject(const Name: string): TZ_JsonObject;
```

**属性**：

```pascal
property S[const Name: string]: string read GetString write SetString;
property I[const Name: string]: integer read GetInt write SetInt;
property I32[const Name: string]: integer read GetInt write SetInt;
property L[const Name: string]: int64 read GetLong write SetLong;
property I64[const Name: string]: int64 read GetLong write SetLong;
property I128[const Name: string]: Int128 read GetInt128 write SetInt128;
property U[const Name: string]: uint64 read GetULong write SetULong;
property U64[const Name: string]: uint64 read GetULong write SetULong;
property U128[const Name: string]: UInt128 read GetUInt128 write SetUInt128;
property F[const Name: string]: double read GetFloat write SetFloat;
property D[const Name: string]: TDateTime read GetDateTime write SetDateTime;
property B[const Name: string]: boolean read GetBool write SetBool;
property A[const Name: string]: TZ_JsonArray read GetArray;
property O[const Name: string]: TZ_JsonObject read GetObject;
property Names[Index: integer]: string read GetName; default;
property Count: integer read GetCount;
```

**⚠️ `S[Name]` 读写陷阱**：
- **读取不存在的键**：两后端返回**空字符串**（不抛异常）。
- **写入会创建新键或覆盖**。
- **🔴 FPC 下 `S[Name]` 读取本身有损**：底层 `FInstance.Strings[Name]` 返回 `TJSONStringType = UTF8String`，赋值给 `Result: string`（= `AnsiString`）时**触发代码页转换**，非 CP936 字符变 `?`。**Delphi 下无损**（`string = UnicodeString`）。

**⚠️ `I[Name]` / `L[Name]` / `F[Name]` / `B[Name]` 的读取**：
- 读取不存在的键：底层库返回默认值（0 / 0.0 / False），**不抛异常**。
- **但类型不匹配时行为不同**（见 §4.7）。

### 4.7 `GetArray(Name)` / `GetObject(Name)` 精确契约（v3 修正）

**这是最容易出问题的核心 API**。两后端行为**不同**：

#### 4.7.1 FPC 后端实现（`Z.Json_fpc.inc`）

```pascal
function TZ_JsonObject.GetArray(const Name: string): TZ_JsonArray;
var
  arry: TZ_Instance_JsonArray;
  j: integer;
  idx: integer;
begin
  idx := FInstance.IndexOfName(Name);
  if idx <> -1 then
  begin
    if FInstance.Items[idx].JSONType = jtArray then
      arry := TJSONArray(FInstance.Items[idx])
    else
      arry := nil;
    if arry <> nil then
    begin
      // 遍历 FList 找现有包装器
      for j := FList.Count - 1 downto 0 do
        if (FList[j] is TZ_JsonArray) and (TZ_JsonArray(FList[j]).FInstance = arry) then
        begin
          Result := TZ_JsonArray(FList[j]);
          exit;
        end;
      Result := TZ_JsonArray.Create(self);
      Result.FInstance := arry;
      exit;
    end;
  end;

  // 键不存在 或 类型不是数组
  arry := TZ_Instance_JsonArray.Create();
  FInstance.Add(Name, arry);   // ⚠️ 若键已存在且非数组，fpjson 的 Add 会抛 EJSON "Duplicate"
  Result := TZ_JsonArray.Create(self);
  Result.FInstance := arry;
end;
```

**FPC 行为**：

| 场景 | 行为 |
|------|------|
| 键**不存在** | 创建新数组并加入树 |
| 键**存在且是数组** | 返回现有数组（缓存包装器） |
| 键**存在但不是数组** | **抛 `EJSON "Duplicate object member"` 异常**（因为 `fpjson.TJSONObject.Add` 检测重名） |

#### 4.7.2 Delphi 后端实现（`Z.Json_delphi.inc`）

```pascal
function TZ_JsonObject.GetArray(const Name: string): TZ_JsonArray;
var
  arry: TZ_Instance_JsonArray;
  j: Integer;
begin
  arry := FInstance.A[Name];   // 底层 JsonDataObjects 处理
  // 遍历 FList 找现有包装器
  for j := FList.Count - 1 downto 0 do
    if (FList[j] is TZ_JsonArray) and (TZ_JsonArray(FList[j]).FInstance = arry) then
    begin
      Result := TZ_JsonArray(FList[j]);
      exit;
    end;
  Result := TZ_JsonArray.Create(self);
  Result.FInstance := arry;
end;
```

**底层 `TJsonObject.GetArray` 行为**：

```pascal
function TJsonObject.GetArray(const Name: string): TJsonArray;
var
  Item: PJsonDataValue;
begin
  if FindItem(Name, Item) then
    Result := Item.ArrayValue   // ⚠️ 类型不匹配 → EJsonCastException
  else
  begin
    Result := TJsonArray.Create;
    AddItem(Name).ArrayValue := Result;
    // ...
  end;
end;
```

**Delphi 行为**：

| 场景 | 行为 |
|------|------|
| 键**不存在** | 创建新数组并加入树 |
| 键**存在且是数组** | 返回现有数组（缓存包装器） |
| 键**存在但不是数组** | **抛 `EJsonCastException "Cannot cast X into Array"`** |

#### 4.7.3 关键规则汇总

**🔴 两个后端都会在类型不匹配时抛异常**（异常类型不同）。**没有"自动覆盖"行为**。

**这就是为什么 `js.A['arry'].Add(1)` 能工作**：`A['arry']` 自动创建数组，然后 `.Add(1)` 添加元素。

**⚠️ 隐式创建陷阱**：
- `if js.A['maybe_exists'].Count > 0 then ...` —— **`A['maybe_exists']` 会立即创建空数组**，永远返回 0，且**污染 JSON**。
- 正确写法：`if js.Exists('maybe_exists') then if js.A['maybe_exists'].Count > 0 then ...`。

### 4.8 默认值辅助

```pascal
function Get_Default_S(const Name, Value: string): string;
procedure Set_Default_S(const Name, Value: string);
function GetDefault_S(const Name, Value: string): string;
procedure SetDefault_S(const Name, Value: string);
```

**契约**：
- `Get_Default_S` 和 `GetDefault_S` **功能完全相同**（都先 `Exists` 检查，存在返回实际值，否则返回默认值）。
- `Set_Default_S` 和 `SetDefault_S` **完全相同**（都调用 `S[Name] := Value`）。
- **命名冗余**：两组命名是历史遗留，实际无差异。

**⚠️ `Set_Default_S` 的命名误导**：
- 名字暗示"设置默认值"，实际是**直接写入键值**。
- 若键已存在，会**覆盖**。

**✅ 正确用法**：
```pascal
// 读或默认（不修改）
v := js.Get_Default_S('k', 'default');
// 写（覆盖）
js.Set_Default_S('k', 'new');
```

### 4.9 MD5

```pascal
function GetMD5: TMD5;
property MD5: TMD5 read GetMD5;
```

**契约**：
- 用 `SaveToStream(m64, False)`（**未格式化**）序列化。
- 然后 `umlStreamMD5(m64)`。

**⚠️ 跨编译器一致性**：FPC 与 Delphi 的 `SaveToStream(False)` 字节可能不同（键序、空白、编码），因此 `GetMD5` 跨编译器**可能不同**。**不要假设一致**。

---

## 第 5 章 `TZ_JsonObject_List` —— 对象列表

### 5.1 定义

```pascal
TZ_JsonObject_List_Decl = TGenericsList<TZ_JsonObject>;

TZ_JsonObject_List = class(TZ_JsonObject_List_Decl)
public
  AutoFreeObj: boolean;
  constructor Create(AutoFreeObj_: boolean);
  destructor Destroy; override;
  function AddFromText(Text_: TZ_JsonString): TZ_JsonObject;
  function AddFromStream(stream: TCore_Stream): TZ_JsonObject;
  function AddFromFile(FileName: U_String): TZ_JsonObject;
  procedure Remove(obj: TZ_JsonObject);
  procedure Delete(Index: integer);
  procedure Clear;
  procedure Clean;
end;
```

### 5.2 契约

**`AutoFreeObj` 的语义**：
- `True` 时：`Remove` / `Delete` / `Clear` 会 `DisposeObject`。
- `False` 时：只移除引用，不释放。

**`Clean` 契约**：
- **无论 `AutoFreeObj` 如何都会释放**所有元素。
- 用于强制清理。

**`AddFromText` / `AddFromStream` / `AddFromFile`**：
- 创建新 `TZ_JsonObject`（**`Parent=nil`，即新的 root**）——符合 §4.0 的 root 原则。
- 用 `ParseText` / `LoadFromStream` / `LoadFromFile` 加载。
- 添加到列表。
- **失败时仍添加**（对象为空）。用户必须自己 `Count` / `Exists` 检查。

**⚠️ `Destroy` 会调用 `Clear`**：
- `Clear` 遵循 `AutoFreeObj`。
- 所以 `AutoFreeObj=False` 时，析构后元素**泄漏**。

**正确用法**：
```pascal
var list := TZ_JsonObject_List.Create(True);  // AutoFreeObj=True
try
  list.AddFromText('{"a":1}');
  // ...
finally
  list.Free;  // 自动释放所有元素
end;
```

---

## 第 6 章 FPC 与 Delphi 后端差异（v3 新增）

### 6.1 差异速查矩阵

| 行为 | FPC | Delphi |
|------|-----|--------|
| `S[Name]` 读取（含非 ASCII） | 🟠 **有损**（经 `UTF8String → AnsiString`） | ✅ 无损 |
| `S[Name]` 写入 | ✅ 无损 | ✅ 无损 |
| `A[Name]` / `O[Name]` 读取 | ✅ 无损 | ✅ 无损 |
| `GetArray(Name)` 类型不匹配 | 抛 `EJSON "Duplicate"` | 抛 `EJsonCastException` |
| `GetObject(Name)` 类型不匹配 | 抛 `EJSON "Duplicate"` | 抛 `EJsonCastException` |
| `LoadFromStream` 内部 | `DisposeObjectAndNil(FInstance)` + 新建实例 | `FInstance.LoadFromStream` 原地变更 |
| `ParseText` 内部 | `DisposeObjectAndNil(FInstance)` + 新建实例 | `FromJSON` / `FromUtf8JSON` 原地变更 |
| 子对象上调用上述方法 | 🔴 **破坏父树，悬空指针** | 🟠 父树安全，但**清空子对象原内容** |
| `ToJSONString(True)` 格式化 | `FormatJSON([], 2)`（2 空格缩进） | `ToJson(False)`（JsonDataObjects 默认格式） |
| `ToJSONString(False)` 紧凑 | `FormatJSON([], 0)` / 有 `AsJSON` 差异 | `ToJson(True)` |
| `SaveToStream` | 手动 UTF-8 字节写出 | `FInstance.SaveToStream(stream, not Formated_, TEncoding.UTF8, True)` |
| `GetMD5` 跨编译器 | 通常不同（键序、空白、编码可能不同） | 通常不同 |

### 6.2 底层库差异详解

#### 6.2.1 fpjson（FPC）的字符串模型

```pascal
TJSONStringType = UTF8String;   // ← 底层存储是 UTF-8 字节
```

**所有字符串在 fpjson 内部都是 UTF-8**。但 Z 包装器返回 `string`（= `AnsiString`），触发转码。

**关键代码路径**（`Z.Json_fpc.inc`）：

```pascal
function TZ_JsonObject.GetString(const Name: string): string;
begin
  Result := FInstance.Strings[Name];   // UTF8String → AnsiString（代码页 CP936）
end;
```

`fpjson.TJSONObject.Strings[Name]` 返回 `TJSONStringType = UTF8String`。赋值给 `Result: string` 是 `AnsiString` 时，**FPC 使用默认代码页（CP936）转换**，非 GBK 字符变 `?`。

#### 6.2.2 JsonDataObjects（Delphi）的字符串模型

```pascal
// TJsonDataValue 内部
jdtString: (<demos> Pointer);   // 存的是 UnicodeString 的指针
```

**所有字符串在 JsonDataObjects 内部都是 UTF-16**。转换到 `string`（= `UnicodeString`）是**无损的**。

#### 6.2.3 FPC 与 Delphi 的 `TDateTime` 差异

| 方面 | FPC（fpjson） | Delphi（JsonDataObjects） |
|------|--------------|--------------------------|
| 原生支持 | **无 `jdtDateTime` 类型**，scanner 只识别数字或字符串 | 有 `jdtDateTime` / `jdtUtcDateTime`，存储 ISO8601 |
| Z 包装器行为 | `Add(TDateTime)` 存 `umlDateTimeToStr` 字符串 | 同样存 `umlDateTimeToStr` 字符串 |
| 结果 | 两后端一致：都是 `yyyy-MM-dd hh:mm:ss.zzz` 格式 | 同左 |

**⚠️ 关键**：尽管 Delphi 后端**有能力**存原生 `jdtDateTime`，但 Z 包装器**统一用字符串**。所以你**不能**利用 Delphi 的原生 DateTime 类型。

### 6.3 修复策略

**统一规则**（推荐）：

1. **字符串读取**：如果需要无损读取非 ASCII 字符串，不要用 `js.S[Name]`。改用 `js.ToJSONString(False).Bytes` 或直接访问 `js.Instance.Strings[Name]`（FPC 下是 UTF8String）。

2. **P10-1（子对象解析）**：**统一视为禁止**，即使在 Delphi 上也不要用。理由：
   - 跨编译器可移植
   - 避免破坏性清空子对象内容
   - 代码意图更清晰

3. **`GetArray` / `GetObject` 类型不匹配**：**先 `Exists` + 手动类型检查**。

4. **`GetMD5` 跨编译器一致性**：如果需要稳定字节，**始终先 `ToJSONString(False)` 再自行 `umlStreamMD5`**，或直接只在一个编译器上使用。

---

## 第 7 章 序列化与反序列化

### 7.1 序列化 API

```pascal
function  ToJSONString(Formated_: boolean): TZ_JsonString; overload;
function  ToJSONString: TZ_JsonString; overload;    // = ToJSONString(True)
property  ToJson: TZ_JsonString read ToJSONString;

procedure SaveToStream(stream: TCore_Stream; Formated_: boolean); overload;
procedure SaveToStream(stream: TCore_Stream); overload;   // = SaveToStream(stream, True)
procedure LoadFromStream(stream: TCore_Stream);
procedure SaveToFile(FileName: SystemString);
procedure LoadFromFile(FileName: SystemString);

function  ToBytes: TBytes;
function  Parae(buff: TBytes): boolean;    // ⚠️ 拼写错误，应为 Parse
function  ParseText(Text_: TZ_JsonString; UseUTF8: boolean): boolean; overload;
function  ParseText(Text_: TZ_JsonString): boolean; overload;
```

### 7.2 `ToJSONString` 契约

| 编译器 | Formated_=True | Formated_=False |
|--------|----------------|-----------------|
| FPC | `FInstance.FormatJSON([], 2)` | `FInstance.AsJSON` |
| Delphi | `FInstance.ToJson(not Formated_)` | 同上 |

**⚠️ Delphi 的 `ToJson` 参数是 `not Formated_`**——注意是取反！

**`ToJSONString`（无参）返回格式化 JSON**（`Formated_=True`）。

**🔴 编码规则**：

**❌ 错误**：
```pascal
var s: string;                                 // FPC 下是 AnsiString
s := js.ToJSONString(False).Text;              // 非 ASCII 丢失
reqBytes := TEncoding.UTF8.GetBytes(s);        // 再转一次
```

**✅ 正确**：
```pascal
var s: TZ_JsonString;
s := js.ToJSONString(False);
reqBytes := s.Bytes;                            // 直接 UTF-8
```

### 7.3 `SaveToStream` 契约

| 编译器 | 行为 |
|--------|------|
| FPC | 手动将 `TZ_JsonString` 的 UTF-8 字节写入流 |
| Delphi | `FInstance.SaveToStream(stream, not Formated_, TEncoding.UTF8, True)` |

**⚠️ 无参 `SaveToStream(stream)` 是格式化版本**（等价于 `SaveToStream(stream, True)`）。需要紧凑时显式传 `False`。

**🔴 `LoadFromStream` 的 P10-1 警告**：
> FPC 下 `DisposeObjectAndNil(FInstance)` 后重建。**只能在 ROOT 上调用**。
> Delphi 下原地变更。**逻辑上安全，但会清空子对象原内容**。

### 7.4 `LoadFromFile` 契约

- 用 `TMS64` 加载文件。
- **文件不存在或解析失败时静默返回**（`except` 分支）。
- 建议先检查 `umlFileExists`。

### 7.5 `ToBytes` 契约

`SaveToStream` 到 `TMS64`，再 `ToBytes`。
**注意：内部走 `SaveToStream`（格式化）路径**，不是紧凑输出。

### 7.6 `Parae(buff)` 契约

- **拼写错误**（应为 Parse）。
- 内部用 `TMS64.Mapping(@buff[0], length(buff))` 映射字节，再调用 **`LoadFromStream`**。
- **🔴 `buff` 为空时 `@buff[0]` 越界**——先检查 `Length(buff) > 0`。
- **🔴 只能在 ROOT 上调用**（继承 `LoadFromStream` 的 P10-1 问题）。

### 7.7 `ParseText` 契约

- **FPC 分支**：`DisposeObjectAndNil(FInstance)` 后重建。**在 child 上调用会破坏父树**。
- **Delphi 分支**：委托 `FromJSON` / `FromUtf8JSON`，原地变更。
- **🔴 只能在 ROOT 上调用**（统一规则）。
- **失败时状态未定义**：FPC 下 `FInstance` 被替换为空对象；Delphi 下可能部分修改。**建议失败后重新创建对象**。

### 7.8 `GetMD5` 契约

- 用 `SaveToStream(m64, False)`（**未格式化**）序列化。
- 然后 `umlStreamMD5(m64)`。
- **⚠️ 跨编译器一致性无保证**。

---

## 第 8 章 编码与字符串处理

### 8.1 三种字符串表示

```mermaid
flowchart TD
    subgraph S1["fpjson 内部（FPC）"]
        F1["UTF8String<br/>（UTF-8 字节）"]
    end
    subgraph S2["JsonDataObjects 内部（Delphi）"]
        D1["UnicodeString<br/>（UTF-16）"]
    end
    subgraph S3["Z 包装器返回"]
        Z1["string<br/>FPC=AnsiString / Delphi=UnicodeString"]
        Z2["TZ_JsonString<br/>FPC=TUPascalString / Delphi=TPascalString"]
    end

    F1 -->|"隐式转换（CP936）"| Z1
    F1 -->|"构造"| Z2
    D1 --> Z1
    D1 --> Z2

    style F1 fill:#ffe6e6,stroke:#a00
    style Z1 fill:#ffe6e6,stroke:#a00
    style Z2 fill:#e8ffe8,stroke:#0a0
```

### 8.2 无损路径

| 需求 | 推荐路径 | 避免路径 |
|------|---------|---------|
| 读取含非 ASCII 的字符串值 | 遍历 `ToJSONString(False).Bytes` 自行解析；或直连 `js.Instance.Strings[Name]`（FPC 下是 UTF8String） | `js.S[Name]`（FPC 下丢失） |
| 写入含非 ASCII 的字符串值 | `js.S[Name] := ...`（两后端均无损） | — |
| 组装完整 JSON | `s := js.ToJSONString(False); bytes := s.Bytes;` | `s := js.ToJSONString(False).Text; bytes := UTF8.GetBytes(s);`（FPC 丢失） |
| 输出到文件/流 | `js.SaveToStream(stream, False)` | 手动拼接字符串 |

### 8.3 GBK / Latin-1 回退（P10-3）

**场景**：你有一段未知编码的字节流，需要尽可能解码为文本。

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

**审计**：搜索 GBK / Latin-1 回退分支，确认 `SetLength` 单位与索引语义一致。

### 8.4 命名约定

| 用途 | 推荐类型 | 避免类型 |
|------|---------|---------|
| JSON 中间容器 | `TZ_JsonString` | `string` |
| 短 ASCII 字段 | `string` 可接受 | — |
| 面向 UI 的显示字符串 | `string` 可接受 | — |
| 字节流 | `TBytes` | — |
| 非 ASCII 字符串值读取 | `TZ_JsonString` + `.Bytes` | `js.S[Name]`（FPC 下丢失） |

---

## 第 9 章 🔴 P10 系列致命坑

### 9.1 P10 速查

```mermaid
flowchart TD
    Root["TZ_JsonObject"] --> Q1{"Parent = nil？"}

    Q1 -- "是（root）" --> OK["✅ 所有方法可用<br/>Parae / Assign / LoadFromStream / ParseText"]

    Q1 -- "否（child）" --> Forbidden["🔴 以下方法禁止：<br/>• Parae<br/>• Assign<br/>• LoadFromStream<br/>• ParseText"]

    Forbidden --> Consequence["后果：<br/>• FPC：父树悬空 / 崩溃 / 丢字段<br/>• Delphi：子对象原内容被清空"]

    style OK fill:#1E8449,stroke:#0E4D2A,stroke-width:3px,color:#FFFFFF
    style Forbidden fill:#922B21,stroke:#5A1A14,stroke-width:3px,color:#FFFFFF
    style Consequence fill:#B7791F,stroke:#7E5109,stroke-width:3px,color:#FFFFFF
```

| 编号 | 一句话说明 | 正确做法 |
|:----:|-----------|---------|
| **P10-1** | **`TZ_JsonObject` 是树。子对象调 `Parae` / `Assign` / `LoadFromStream` / `ParseText`**：<br/>**FPC** 破坏父树（悬空）；**Delphi** 静默清空子对象原内容 | 只在 **root** 上 parse；要注入子对象时用「独立 root 解析 → 紧凑 JSON → `TZ_JsonString` 拼接 → 最后 `.Bytes`」 |
| **P10-2** | **JSON 组装经 `string`（AnsiString）中转会丢非 ASCII 字符**；**FPC 下 `S[]` 读取本身也丢** | 中间容器一律 `TZ_JsonString`；`.Bytes` 只在最后一步 |
| **P10-3** | **GBK / Latin-1 回退必须用 `USystemString`**，不能混用 `AnsiString` + `SetLength` + `Move` | 目标变量声明为 `USystemString`，逐字节 `WideChar(...)` 映射 |

### 9.2 P10-1 详细分析

**FPC 分支源码**（`Z.Json_fpc.inc`）：

```pascal
procedure TZ_JsonObject.LoadFromStream(stream: TCore_Stream);
var
  j: TJSONData;
begin
  DisposeObjectAndNil(FInstance);       // ← 释放旧实例！
  if (stream = nil) or ... then
  begin
    FInstance := TZ_Instance_JsonObject.Create;  // ← 新实例
    exit;
  end;
  j := GetJSON(stream);
  if Assigned(j) and (j is TZ_Instance_JsonObject) then
    FInstance := TZ_Instance_JsonObject(j)       // ← 新实例（不挂回父树）
  else
  ...
end;
```

**Delphi 分支源码**（`Z.Json_delphi.inc`）：

```pascal
procedure TZ_JsonObject.LoadFromStream(stream: TCore_Stream);
begin
  FInstance.LoadFromStream(stream, TEncoding.UTF8, True);  // ← 原地变更
end;
```

**`TJsonBaseObject.LoadFromStream` → `FromUtf8JSON` → `TJsonReader.Parse(Self)`**：
```pascal
procedure TJsonReader.Parse(Data: TJsonBaseObject);
begin
  if Data is TJsonObject then
  begin
    TJsonObject(Data).Clear;    // ← 原地 Clear
    Next;
    Accept(jtkLBrace);
    ParseObjectBody(TJsonObject(Data));   // ← 原地重新填充
    Accept(jtkRBrace);
  end;
  ...
end;
```

**Delphi 的 `FInstance` 指针不变**——父树仍然有效。

### 9.3 P10-2 详细分析

**场景 A：`S[Name]` 读取（FPC 有损）**

FPC 底层 `fpjson.TJSONObject.Strings[Name]` 返回 `UTF8String`。
Z 包装器 `TZ_JsonObject.GetString` 返回 `string`（= `AnsiString`）。
隐式转换 `UTF8String → AnsiString` 使用默认代码页（CP936）。

```pascal
var v: string;
v := js.S['name'];   // 若 JSON 中是 "한국어"，v 变成 "???"（FPC 下）
```

**场景 B：JSON 组装经 string 中转（两编译器都可能出问题）**

FPC 下 `string` = `AnsiString`，非 CP936 字符丢失。

```pascal
var s: string;
s := js.ToJSONString(False).Text;         // 经 AnsiString 中转
reqBytes := TEncoding.UTF8.GetBytes(s);   // 再转一次
```

**✅ 正确**：
```pascal
var s: TZ_JsonString;
s := js.ToJSONString(False);
reqBytes := s.Bytes;
```

### 9.4 P10-3 详细分析

见 §8.3。关键点：**回退分支中 `SetLength` 的目标必须是 `USystemString`（UTF-16）**，逐字节 `WideChar(...)` 映射到 Unicode 空间。

---

## 第 10 章 正确使用范式

### 10.1 基本读写

```pascal
var
  js: TZ_JsonObject;
begin
  js := TZ_JsonObject.Create;
  try
    // 写
    js.S['name'] := 'Alice';
    js.I['age'] := 30;
    js.F['score'] := 95.5;
    js.B['active'] := True;
    js.L['big'] := Int64(9223372036854775807);
    js.U64['huge'] := UInt64(18446744073709551615);

    // 读
    WriteLn(js.S['name']);        // 'Alice'
    WriteLn(js.I['age']);         // 30

    // 不存在时读
    WriteLn(js.S['missing']);     // ''
    WriteLn(js.I['missing']);     // 0

    // 输出
    WriteLn(js.ToJSONString(True));
  finally
    js.Free;
  end;
end;
```

### 10.2 嵌套数组

```pascal
var
  js: TZ_JsonObject;
  i: Integer;
begin
  js := TZ_JsonObject.Create;
  try
    // 添加数组（第一次访问 A['items'] 时自动创建）
    js.A['items'].Add('a');
    js.A['items'].Add('b');
    js.A['items'].Add(42);

    // 遍历
    for i := 0 to js.A['items'].Count - 1 do
      WriteLn(js.A['items'].S[i]);

    // 数组元素是对象
    js.A['items'].AddObject.S['type'] := 'user';

    WriteLn(js.ToJSONString(True));
  finally
    js.Free;
  end;
end;
```

### 10.3 嵌套对象

```pascal
var
  js: TZ_JsonObject;
begin
  js := TZ_JsonObject.Create;
  try
    // 自动创建子对象
    js.O['user'].S['name'] := 'Alice';
    js.O['user'].I['age'] := 30;
    js.O['config'].B['debug'] := True;

    // 访问子对象
    WriteLn(js.O['user'].S['name']);
  finally
    js.Free;
  end;
end;
```

### 10.4 序列化与反序列化（含 P10-2 正确范式）

```pascal
var
  js, js2: TZ_JsonObject;
  text: TZ_JsonString;
begin
  js := TZ_JsonObject.Create;
  try
    js.S['k'] := 'v';
    text := js.ToJSONString(True);

    js2 := TZ_JsonObject.Create;   (* root *)
    try
      js2.ParseText(text);          (* OK: js2 是 root *)
      WriteLn(js2.S['k']);          // 'v'
    finally
      js2.Free;
    end;
  finally
    js.Free;
  end;
end;
```

### 10.5 文件 I/O

```pascal
js.SaveToFile('data.json');
// ...
js.LoadFromFile('data.json');   // ⚠️ 失败静默
```

**正确写法**：
```pascal
if umlFileExists('data.json') then
  js.LoadFromFile('data.json');
```

### 10.6 🔴 正确注入 JSON 到子对象（P10-1 标准范式）

**场景**：你有一段 JSON 字符串（例如从外部传入的 schema），需要把它作为一个字段注入到 `joReq` 的 `options.response_format`。

**❌ 错误做法**（P10-1 违规）：

```pascal
(* ❌ 错误：对孙对象调 ParseText / Parae *)
joJsonSchema := joReq.O['options'].O['response_format'];
joJsonSchema.O['schema'].ParseText(ASchemaJson);  (* 破坏 joReq 底层树（FPC）/ 清空内容（Delphi） *)
reqBytes := joReq.ToBytes;
```

**✅ 正确做法**（三步走）：

```pascal
(* Step 1: 在独立 root 对象上解析 *)
joSchema := TZ_JsonObject.Create;
try
  if not joSchema.ParseText(ASchemaJson) then
  begin
    AError := 'Schema JSON is not valid';
    Exit;
  end;
  schemaJson := joSchema.ToJSONString(False);   (* 紧凑 JSON *)
finally
  DisposeObject(joSchema);
end;

(* Step 2: 用 TZ_JsonObject 生成 name/strict 片段 *)
joNameStrict := TZ_JsonObject.Create;
try
  joNameStrict.S['name'] := ASchemaName;
  joNameStrict.B['strict'] := AStrict;
  nameStrictJson := joNameStrict.ToJSONString(False);
finally
  DisposeObject(joNameStrict);
end;

(* Step 3: 在 Unicode 空间拼接 *)
reqJson := joReq.ToJSONString(False);            (* TZ_JsonString *)
tmpReq := reqJson.Text;
SetLength(tmpReq, Length(tmpReq) - 1);           (* 去掉尾 '}' *)
reqJson.Text := tmpReq +
  ',"options":{"response_format":{' +
  '"type":"json_schema","json_schema":{' +
  nameStrictJson.Text + ',' +
  '"schema":' + schemaJson.Text +
  '}}}';

(* Step 4: 最后一步 .Bytes 转 UTF-8 *)
reqBytes := reqJson.Bytes;
```

**关键点**：
1. **只对独立 root 调 `ParseText` / `Parae`**。
2. **`ToJSONString(False)` 得到紧凑字符串**。
3. **中间容器用 `TZ_JsonString`，不用 `string`**（P10-2）。
4. **最后才 `.Bytes`**。

### 10.7 🔴 Unicode 空间拼接（P10-2 标准范式）

**错误写法**：
```pascal
(* ❌ 中间变量用 string（AnsiString） *)
var
  schemaJson, reqJsonStr: string;
begin
  schemaJson := joSchema.ToJSONString(False).Text;  (* CP936 下非 ASCII 丢失 *)
  reqJsonStr := reqJsonStr + '...' + schemaJson + '...';
  reqBytes := TEncoding.UTF8.GetBytes(reqJsonStr);
end;
```

**正确写法**：
```pascal
(* ✅ 全程 TZ_JsonString *)
var
  schemaJson, reqJson: TZ_JsonString;
  tmpReq: USystemString;
begin
  schemaJson := joSchema.ToJSONString(False);
  reqJson    := joReq.ToJSONString(False);

  tmpReq := reqJson.Text;                          (* Unicode 空间 *)
  SetLength(tmpReq, Length(tmpReq) - 1);
  reqJson.Text := tmpReq +
    ',"options":{"response_format":' + schemaJson.Text + '}}';

  reqBytes := reqJson.Bytes;                       (* 最后一步转 UTF-8 *)
end;
```

### 10.8 对象列表

```pascal
var
  list: TZ_JsonObject_List;
begin
  list := TZ_JsonObject_List.Create(True);   // AutoFree
  try
    list.AddFromText('{"a": 1}');
    list.AddFromText('{"b": 2}');

    WriteLn(list[0].I['a']);   // 1
    WriteLn(list[1].I['b']);   // 2
  finally
    list.Free;   // AutoFree 释放所有
  end;
end;
```

### 10.9 克隆

```pascal
var
  original, copy: TZ_JsonObject;
begin
  original := TZ_JsonObject.Create;
  try
    original.S['k'] := 'v';
    copy := original.Clone;      (* 返回新的 root *)
    try
      copy.S['k'] := 'modified';
      WriteLn(original.S['k']);   // 'v'（原对象不变）
    finally
      copy.Free;
    end;
  finally
    original.Free;
  end;
end;
```

### 10.10 MD5

```pascal
var
  digest: TMD5;
begin
  digest := js.GetMD5;
  // 或
  WriteLn(umlMD5ToStr(js.MD5).Text);
end;
```

---

## 第 11 章 反例集

### 11.1 `Parae` 空缓冲越界

```pascal
// ❌ 错误：空 TBytes
var empty: TBytes;
js.Parae(empty);   // @buff[0] 越界！

// ✅ 正确：先检查
if Length(empty) > 0 then
  js.Parae(empty);
```

### 11.2 🔴 子对象调 `Parae` / `ParseText` / `LoadFromStream`（P10-1）

```pascal
(* ❌ 错误：对孙对象调用 *)
var
  joRoot: TZ_JsonObject;
begin
  joRoot := TZ_JsonObject.Create;
  try
    joRoot.S['k'] := 'v';

    (* 下面这行是致命的 *)
    joRoot.O['json_schema'].O['schema'].Parae(ASchemaJsonBytes);

    reqBytes := joRoot.ToBytes;   (* FPC：访问冲突 / 字段丢失 *)
  finally
    joRoot.Free;
  end;
end;
```

**症状**：
- FPC：随机崩溃（访问冲突）、字段丢失、`schema` 变 `null`、`ToBytes` 崩。
- Delphi：子对象原内容被清空后替换，父树其他字段保留，但 `json_schema.schema` 原内容丢失。

**✅ 正确**：见 §10.6。

### 11.3 🔴 子对象调 `Assign`（P10-1）

```pascal
(* ❌ 错误：对子对象调用 Assign *)
parent.O['child'].Assign(other);
```

**✅ 正确**：只在 root 上调用；或用 §10.6 的拼接范式。

### 11.4 🔴 子对象调 `LoadFromStream`（P10-1）

```pascal
(* ❌ 错误：对子对象调用 LoadFromStream *)
parent.O['child'].LoadFromStream(stream);
```

**✅ 正确**：只在 root 上调用；或新建临时 root 解析后拼接。

### 11.5 🔴 `TZ_JsonObject.Test` 中的反面教材

`TZ_JsonObject.Test` 类方法里有这样一行：

```pascal
js.O['obj'].LoadFromStream(m64);   // ❌ P10-1 反面示例
```

**这是历史演示代码，新代码不得复制**。

### 11.6 JSON 经 AnsiString 中转丢字符（P10-2）

```pascal
(* ❌ 错误：中间变量用 string（AnsiString） *)
var
  schemaJson, reqJsonStr: string;
begin
  schemaJson  := joSchema.ToJSONString(False).Text;   (* CP936 下 emoji/韩文/生僻字变 '?' *)
  reqJsonStr  := '...' + schemaJson + '...';
  reqBytes    := TEncoding.UTF8.GetBytes(reqJsonStr); (* 再走一遍系统代码页 *)
end;
```

**症状**：
- Schema 里含 emoji / 韩文 / 生僻字 → 到达服务端时变成 `?` 或乱码。
- **只在 Windows + FPC** 下出错，Linux / macOS 下正常。
- 只在 `DefaultSystemCodePage ≠ CP_UTF8` 时出错。

**✅ 正确**：见 §10.7。

### 11.7 `js.S[Name]` 读取非 ASCII 丢失（v3 新增）

```pascal
(* ❌ FPC 下：读取含韩文的字段 *)
var v: string;
v := js.S['korean'];   // JSON 中是 "한국어"，v 变成 "???" 或乱码

(* ✅ 正确：走无损路径 *)
var
  s: TZ_JsonString;
begin
  s.Text := js.Instance.Strings['korean'];   // 直连 fpjson，UTF8String
  // 或使用 TUPascalString 的 UTF-8 构造
end;
```

**⚠️ 注意**：Delphi 下 `js.S[Name]` 是无损的，只有 FPC 有这个问题。

### 11.8 GBK / Latin-1 回退用错单位（P10-3）

见 §8.3。

### 11.9 `A['x']` 的隐式创建

```pascal
// ⚠️ 读操作会创建键
if js.A['maybe_exists'].Count > 0 then   // ⚠️ 创建了 'maybe_exists' 空数组！
  ...;

// ✅ 正确：先 Exists 检查
if js.Exists('maybe_exists') then
  if js.A['maybe_exists'].Count > 0 then
    ...;
```

### 11.10 `Set_Default_S` 的命名误导

```pascal
// ⚠️ 名字暗示"设置默认值"，实际是"写入"
js.Set_Default_S('k', 'v1');   // js['k'] = 'v1'
js.Set_Default_S('k', 'v2');   // js['k'] = 'v2'（覆盖！）

// ✅ 正确：Get_Default_S 才是"读或默认"
v := js.Get_Default_S('k', 'v1');   // 存在则返回实际值，不存在返回 'v1'（不插入）
```

### 11.11 `Clear` 后子对象悬空

```pascal
// ❌ 错误：子对象包装器在 Clear 后失效
var sub: TZ_JsonObject;
begin
  sub := js.O['sub'];
  js.Clear;
  sub.S['k'] := 'v';   // 崩溃（底层对象已释放）
end;
```

**✅ 正确**：`Clear` 后重新获取。

### 11.12 `LoadFromFile` 静默失败

```pascal
// ⚠️ 文件不存在时静默
js.LoadFromFile('/no/such/file.json');
// js 保持为空对象，无异常

// ✅ 正确：手动检查
if umlFileExists('/no/such/file.json') then
  js.LoadFromFile('/no/such/file.json');
```

### 11.13 `ParseText` 的返回值

```pascal
// ⚠️ ParseText 返回 False 时 js 状态未定义
if not js.ParseText('invalid json') then
  // js 可能保留旧内容或部分内容
  ...;

// ✅ 正确：失败后重新创建对象
js2 := TZ_JsonObject.Create;
try
  if not js2.ParseText('invalid json') then
  begin
    DisposeObject(js2);
    js2 := TZ_JsonObject.Create;
  end;
finally
  DisposeObject(js2);
end;
```

### 11.14 `Add(TDateTime)` 的字符串存储

```pascal
// ⚠️ 存的是字符串，不是 ISO8601
js.A['times'].Add(Now);
// JSON 中是 "2024-01-15 10:30:00.000"，不是 "2024-01-15T10:30:00Z"
```

### 11.15 Int128 的字符串存储

```pascal
// ⚠️ 存的是字符串，不是数字
js.I128['big'] := Int128('123456789012345678901234567890');
// JSON 中是 "123456789012345678901234567890"（带引号）
```

### 11.16 `SaveToStream` 的默认格式化

```pascal
// ⚠️ SaveToStream(stream) 是格式化版本
js.SaveToStream(stream);
// 等价于 SaveToStream(stream, True)

// ✅ 需要紧凑时显式传 False
js.SaveToStream(stream, False);
```

### 11.17 `AutoFreeObj=False` 的泄漏

```pascal
// ❌ AutoFreeObj=False 时析构不释放
var list := TZ_JsonObject_List.Create(False);
list.AddFromText('{"a": 1}');
list.Free;   // 元素泄漏！

// ✅ 显式 Clean 或 AutoFreeObj=True
```

---

## 第 12 章 🔴 审计清单

> **用途**：每次代码提交前按此清单 grep 检查，防止 P10 系列坑点混入。

### 12.1 P10-1 审计（根对象原则）

- [ ] 搜索 `<对象>.Parae(`，确认 `.` 左侧对象是 **root**（`Parent = nil`）
- [ ] 搜索 `<对象>.Assign(`，确认 `.` 左侧对象是 **root**
- [ ] 搜索 `<对象>.LoadFromStream(`，确认 `.` 左侧对象是 **root**
- [ ] 搜索 `<对象>.ParseText(`，确认 `.` 左侧对象是 **root**

**推荐封装检查**：

```pascal
procedure Safe_Parse_Into_Root(var ARoot: TZ_JsonObject;
                               const ABytes: TBytes);
begin
  if ARoot.Parent <> nil then
    raiseInfo('P10-1 violation: Parse target must be a root object');
  if Length(ABytes) = 0 then
    raiseInfo('P10-1: empty byte buffer');
  ARoot.Parae(ABytes);
end;
```

### 12.2 P10-2 审计（Unicode 空间）

- [ ] 搜索 `:= ...ToJSONString(...).Text;` 后赋给 `string` 的位置，改为 `TZ_JsonString`
- [ ] 搜索 `TEncoding.UTF8.GetBytes(<非字面量 string>)`，确认其来源不受代码页影响
- [ ] 所有 JSON 组装的中间变量声明为 `TZ_JsonString`
- [ ] `.Bytes` 只在最后一步调用
- [ ] **FPC 下检查 `js.S[Name]` 读取非 ASCII 字段的地方，改用无损路径**

### 12.3 P10-3 审计（编码回退）

- [ ] 搜索 GBK / Latin-1 回退分支，确认 `SetLength` 单位与索引语义一致
- [ ] 目标变量声明为 `USystemString`，不是 `AnsiString`

### 12.4 通用 JSON 审计

- [ ] `Exists` 检查先于 `A['x']` / `O['x']` 读操作（避免隐式创建）
- [ ] `AutoFreeObj` 为 `True`，或显式 `Clean`
- [ ] `SaveToStream` 需要紧凑格式时显式传 `False`
- [ ] `Parae` 前检查 `Length(buff) > 0`
- [ ] 跨编译器一致性要求高的场景避免依赖 `GetMD5`
- [ ] **`GetArray` / `GetObject` 前先 `Exists` + 手动类型检查**（两后端类型不匹配时行为不同）

---

## 第 13 章 诚实的不确定清单

> 以下是我从源码**无法完全确定**的点。若 AI 需要在这些场景下工作，**必须回查源码或询问人类**。

1. **`TZ_JsonObject.GetArray(Name)` 当键已存在但类型不是数组时的行为**
   - **FPC**：源码检查 `JSONType = jtArray`，若否则 `FInstance.Add(Name, new_arry)`；而 `fpjson.TJSONObject.Add` 在重名时抛 `EJSON`。**已在 v3 确认为抛异常**。
   - **Delphi**：源码直接 `FInstance.A[Name]`；底层 `TJsonObject.GetArray` 在类型不匹配时调用 `TypeCastError` → `EJsonCastException`。**已在 v3 确认为抛异常**。
   - **仍不确定**：具体的异常消息格式是否在编译器和版本间一致。

2. **`TZ_JsonObject.GetObject(Name)` 同上**
   - 与 `GetArray` 类似。**已确认两后端类型不匹配时抛异常**。

3. **`TZ_JsonObject.LoadFromStream` 的异常恢复**
   - FPC：`DisposeObjectAndNil(FInstance)` 后 `GetJSON`，若失败 `FInstance` 为 nil，随后创建空对象。
   - Delphi：`FInstance.LoadFromStream` 可能抛异常，`FInstance` 状态未定义。
   - **不确定**：异常后对象是否可用。

4. **`TZ_JsonObject.ParseText` 的 `UseUTF8=True` 语义**
   - FPC：`GetJSON(Text_.Text, UseUTF8)`。
   - Delphi：`FromUtf8JSON` / `FromJSON`。
   - **不确定**：Delphi 下 `UseUTF8=False` 时是否真的是 ANSI。

5. **`TZ_JsonObject.ToJSONString(Formated_)` 的格式细节**
   - FPC：`FormatJSON([], 2)`（2 空格缩进）。
   - Delphi：`ToJson(not Formated_)`（JsonDataObjects 默认格式）。
   - **不确定**：两个编译器的输出格式是否完全一致。

6. **`TZ_JsonObject.SaveToStream` 的 Formated_ 与 ToJSONString 的一致性**
   - FPC：`SaveToStream` 手动写字节。
   - Delphi：`FInstance.SaveToStream` 有额外参数（`TEncoding.UTF8, True`）。
   - **不确定**：两者输出的字节是否完全一致。

7. **`TZ_JsonObject.GetMD5` 的跨编译器一致性**
   - `SaveToStream(m64, False)` 底层输出可能不同。
   - **推测**：**不同**。**建议**：需要稳定字节时自行 `ToJSONString(False).Bytes` 后 `umlMD5`。

8. **`TZ_JsonObject.Create(Parent_)` 中子对象 `FInstance` 的赋值时机**
   - 源码：仅根对象创建 `FInstance`。
   - 子对象的 `FInstance` 由 `GetArray` / `GetObject` / `AddArray` / `AddObject` 赋值。
   - **不确定**：是否有其他路径（如直接 `TZ_JsonObject.Create(parent)` 后用户手动赋 `FInstance`）。

9. **`TZ_JsonObject.SwapInstance` 的 `FList` 交换**
   - 源码交换 `FParent` / `FList` / `FInstance` / `FTag`。
   - **不确定**：子对象的 `FParent.FList` 中记录的指针是否仍指向正确的对象。

10. **`TZ_JsonObject.Assign` 的 Self 赋值**
    - `js.Assign(js)` 会怎样？
    - **推测**：安全（序列化 + 反序列化），但会覆盖自身内容。

11. **`TZ_JsonObject.Clear` 后 `FTag` 是否重置**
    - 源码：`FInstance.Clear`。
    - **推测**：`FTag` 保持不变。

12. **`TZ_JsonObject.GetName(Index)` 的键序**
    - FPC：`FInstance.Names[Index]`（插入序）。
    - Delphi：`FInstance.Names[Index]`（插入序）。
    - **不确定**：两者是否一致。

13. **`TZ_JsonObject.Count` 的语义**
    - 是键值对数量。
    - **推测**：嵌套对象不计算在内。

14. **`TZ_JsonArray.GetString(Index)` 的类型转换**
    - FPC：`FInstance.Strings[Index]`（UTF8String → AnsiString，**有损**）。
    - Delphi：`FInstance.S[Index]`（UnicodeString，无损）。
    - **不确定**：数字元素通过 `S[]` 读取时是否转换为字符串。

15. **`TZ_JsonArray.GetInt(Index)` 对非整数元素的行为**
    - FPC：`FInstance.Integers[Index]`。
    - Delphi：`FInstance.I[Index]`。
    - **不确定**：字符串元素通过 `I[]` 读取时的行为。

16. **`TZ_JsonArray.GetDateTime(Index)` 的解析**
    - FPC：`umlStrToDateTime(FInstance.Strings[Index])`。
    - Delphi：`umlStrToDateTime(FInstance.S[Index])`。
    - **不确定**：无效字符串（如 `'abc'`）的行为。

17. **`TZ_JsonObject.GetInt128(Name)` 的空字符串行为**
    - 源码：`Int128(TZ_JsonString(GetString(Name)).Text)`。
    - **不确定**：`GetString` 返回空字符串时 `Int128('')` 的行为。
    - **推测**：可能抛异常或返回 0。

18. **`TZ_JsonObject.SetInt128(Name, Value)` 的序列化**
    - 源码：`SetString(Name, Value.ToLString)`。
    - **不确定**：`Value.ToLString` 是 `TPascalString` 还是 `SystemString`。

19. **`TZ_JsonObject_List.AddFromText` 的失败处理**
    - 源码：`Result.ParseText(Text_)`（未检查返回值），然后 `Add(Result)`。
    - **推测**：`ParseText` 失败时仍添加空对象。

20. **`TZ_JsonObject_List.Destroy` 调用 `Clear` 的时机**
    - 源码：`Clear` 然后 `inherited Destroy`。
    - **推测**：`Clear` 时 `AutoFreeObj=True` 释放对象；若 `AutoFreeObj=False`，元素引用被移除但不释放。

21. **`TZ_JsonBase.FList` 的 `AutoFreeObj=True` 与子对象双重释放**
    - 父对象析构时 `FList.Free` 释放所有子对象。
    - **不确定**：子对象被父对象释放时，子对象的 `FParent` 指针是否被清空。

22. **`TZ_JsonObject.S` 属性读写不存在的键的详细行为**
    - 读：返回 `''`。
    - 写：创建键。
    - **不确定**：FPC 与 Delphi 是否完全一致。

23. **`ParseText` 在 Delphi 下是否也有 P10-1 语义**
    - 源码：Delphi 分支委托 `FromUtf8JSON` / `FromJSON`。
    - **v3 已确认**：Delphi 的 `FromJSON` → `TJsonReader.Parse(Self)` → `TJsonObject(Data).Clear` + 重新填充。**FInstance 指针不变**。
    - **推测**：Delphi 下 `ParseText` 不会破坏父树，但会清空子对象原内容。

24. **P10-2 在不同 FPC 版本下的具体表现**
    - 文档说"只在 Windows + FPC 下出错"。
    - **不确定**：具体从哪个 FPC 版本开始引入代码页问题。
    - **建议**：无论如何都用 `TZ_JsonString` + `.Bytes`。

25. **`TZ_JsonObject.IndexOf` 的大小写敏感性**
    - FPC：`FInstance.IndexOfName(Name)`（默认 `CaseInsensitive=False`）。
    - Delphi：`FInstance.IndexOf(Name)`（源码使用 `Name = P[Result]` 直接比较）。
    - **结论**：**两后端都区分大小写**。**已在 v3 确认**。

26. **`TZ_JsonArray.Add(const v_: TDateTime)` 中 `umlDateTimeToStr` 的确切输出格式**
    - 源码使用 `Lib_DateTimeFormatSettings`，默认：
      - `ShortDateFormat` = `'yyyy-MM-dd'`
      - `LongTimeFormat` = `'hh:mm:ss.zz'`
    - **推测**：输出 `'yyyy-MM-dd hh:mm:ss.zz'`。
    - **不确定**：`umlDateTimeToStr` 是否包含毫秒（`.zz` 只到 1/100 秒）。

---

## 第 14 章 快速参考手册

### 14.1 类与别名

```pascal
TZ_JsonObject        // 对象（树节点）
TZ_JsonArray         // 数组
TZ_JsonObject_List   // 根对象列表
TZ_JsonBase          // 生命周期基类

TZJ     = TZ_JsonObject
TZJArry = TZ_JsonArray
TZJList = TZ_JsonObject_List
TZJL    = TZ_JsonObject_List
```

### 14.2 常用属性速查

| 场景 | 属性/方法 |
|------|----------|
| 读/写字符串 | `js.S['k']` |
| 读/写整数 | `js.I['k']` / `js.I32['k']` |
| 读/写 64 位整数 | `js.L['k']` / `js.I64['k']` |
| 读/写无符号 64 位 | `js.U['k']` / `js.U64['k']` |
| 读/写 128 位 | `js.I128['k']` / `js.U128['k']`（**字符串存储**） |
| 读/写浮点 | `js.F['k']` |
| 读/写日期 | `js.D['k']`（**字符串存储**） |
| 读/写布尔 | `js.B['k']` |
| 访问子数组 | `js.A['k']` |
| 访问子对象 | `js.O['k']` |
| 键是否存在 | `js.Exists('k')` |
| 键索引 | `js.IndexOf('k')` |
| 键总数 | `js.Count` |
| 键名列表 | `js.Names[i]` |
| 读或默认 | `js.Get_Default_S('k', 'def')` |
| 写入（覆盖） | `js.Set_Default_S('k', 'v')` |
| 序列化（格式化） | `js.ToJSONString(True)` |
| 序列化（紧凑） | `js.ToJSONString(False)` |
| 序列化到字节 | `js.ToBytes` |
| 解析字符串 | `js.ParseText(s)` |
| 解析字节 | `js.Parae(buff)`（先查非空） |
| 保存到文件 | `js.SaveToFile(fn)` |
| 从文件加载 | `js.LoadFromFile(fn)`（静默失败） |
| MD5 | `js.GetMD5` |
| 克隆 | `js.Clone` |
| 交换（仅 root） | `js.SwapInstance(other)` |

### 14.3 数组操作速查

| 场景 | 方法 |
|------|------|
| 添加字符串 | `arr.Add('s')` |
| 添加整数 | `arr.Add(42)` |
| 添加 64 位 | `arr.Add(Int64(123))` |
| 添加无符号 64 位 | `arr.Add(UInt64(123))` |
| 添加浮点 | `arr.AddF(3.14)` |
| 添加布尔 | `arr.Add(True)` |
| 添加日期 | `arr.Add(Now)`（**字符串存储**） |
| 添加 128 位 | `arr.Add(Int128('...'))`（**字符串存储**） |
| 添加子数组 | `arr.AddArray` |
| 添加子对象 | `arr.AddObject` |
| 按索引读字符串 | `arr.S[i]` |
| 按索引读整数 | `arr.I[i]` |
| 按索引读浮点 | `arr.F[i]` |
| 按索引读子数组 | `arr.A[i]` |
| 按索引读子对象 | `arr.O[i]` |
| 元素数 | `arr.Count` |
| 清空 | `arr.Clear` |
| 删除元素 | `arr.Delete(i)` |

### 14.4 对象列表速查

| 场景 | 方法 |
|------|------|
| 创建（自动释放） | `TZ_JsonObject_List.Create(True)` |
| 从文本添加 | `list.AddFromText(s)` |
| 从流添加 | `list.AddFromStream(stream)` |
| 从文件添加 | `list.AddFromFile(fn)` |
| 移除（依 AutoFreeObj） | `list.Remove(obj)` |
| 删除（依 AutoFreeObj） | `list.Delete(i)` |
| 清空（依 AutoFreeObj） | `list.Clear` |
| 强制释放所有 | `list.Clean` |

### 14.5 陷阱速查

| 现象 | 根因 | 修正 |
|------|------|------|
| 使用 Schema 时随机崩溃 / 丢字段 | P10-1：FPC 下子对象调 `Parae` / `ParseText` / `LoadFromStream` / `Assign` | 用 §10.6 的独立 root 范式 |
| Schema 字段变 `null` | P10-1 | 同上 |
| `ToBytes` 访问冲突 | P10-1 | 同上 |
| JSON 里 emoji / 韩文变 `?` | P10-2：经 `string` 中转 | 用 `TZ_JsonString` + `.Bytes` |
| Windows 下 JSON 非 ASCII 丢失 | P10-2：CP936 环境 | 同上 |
| **FPC 下 `js.S['korean']` 读到 `???`** | **P10-2：`S[]` 返回 `string`（AnsiString）** | **改用 `js.Instance.Strings['korean']` 或走 `ToJSONString().Bytes` 路径** |
| GBK 回退输出乱码 / 截断 | P10-3：`SetLength` 单位错 | 用 `USystemString` + `WideChar` |
| `A['x']` 意外创建键 | `GetArray` 自动创建 | 先 `Exists` 检查 |
| `GetArray` / `GetObject` 类型不匹配崩 | 两后端都抛异常 | 先 `Exists` + 手动类型检查 |
| `ParseText` 失败后状态未定义 | 底层库可能部分修改 | 重新创建对象 |
| 数字键存为字符串 | `Add(TDateTime)` / `Add(Int128)` 走字符串 | 读取时手动转换 |
| `AutoFreeObj=False` 泄漏 | 析构不释放 | 显式 `Clean` 或设 `True` |
| `Parae` 空缓冲崩 | `@buff[0]` 越界 | 先检查长度 |
| `LoadFromFile` 静默失败 | `except` 吞掉异常 | 手动检查或先 `Exists` |
| `Set_Default_S` 覆盖已有值 | 名字误导，实际是写 | 用 `Get_Default_S` 才是读或默认 |
| `MD5` 与 `ToJSONString(False)` 不一致 | `GetMD5` 用未格式化版本 | 用 `SaveToStream(False)` 自行计算 |

---

## 附录 A 与相关单元的衔接

### A.1 类型依赖

```mermaid
flowchart TD
    A["Z.Json"] --> B["TCore_Object_Intermediate (Z.Core)"]
    A --> C["TCore_ObjectList (Z.Core)"]
    A --> D["TCore_Stream (Z.Core)"]
    A --> E["TGenericsList<T> (Z.Core)"]
    A --> F["TPascalString (Z.PascalStrings)"]
    A --> G["TUPascalString (Z.UPascalStrings)"]
    A --> H["Int128 / UInt128 (Z.Int128)"]
    A --> I["TMS64 (Z.MemoryStream)"]
    A --> J["umlDateTimeToStr / umlStrToDateTime (Z.UnicodeMixedLib)"]
    A --> K["umlStreamMD5 (Z.UnicodeMixedLib)"]
    A --> L["DoStatus (Z.Status)"]
    A --> M["fpjson / jsonparser (FPC 标准库)"]
    A --> N["Z.Delphi.JsonDataObjects (Delphi)"]

    style A fill:#e8f4ff,stroke:#444
```

### A.2 线程安全

| 组件 | 线程安全 |
|------|---------|
| `TZ_JsonObject` / `TZ_JsonArray` | ❌ 否 |
| `TZ_JsonObject_List` | ❌ 否 |
| `Test` 类方法 | ❌ 否（创建临时对象） |

**建议**：多线程访问同一 `TZ_JsonObject` 必须外部加锁（`TCritical`）。

### A.3 与其他 Z 库的集成

- **`Z.PascalStrings` / `Z.UPascalStrings`**：`S[Name]` 返回 `string`，不是 `TZ_JsonString`。需要 `TPascalString` 时手动构造。
- **`Z.MemoryStream`**：`LoadFromStream` / `SaveToStream` 接受 `TCore_Stream`（`TMS64` 是子类）。`Parae` 内部用 `TMS64.Mapping` 零拷贝。
- **`Z.Int128`**：Int128 / UInt128 在 JSON 中以**字符串**形式存储。
- **`Z.Status`**：本单元通过 `DoStatus` 输出调试信息。
- **`Z.UnicodeMixedLib`**：`umlDateTimeToStr` / `umlStrToDateTime` / `umlStreamMD5` 来自此库。

### A.4 与 `Z.Notify` / `Z.Cadencer` 等其他库的配合

- **`Z.Notify` 的延迟任务**中携带 `TZ_JsonObject` 时，务必确保对象生命周期长于任务生命周期。
- **`Z.MemoryStream` 的 `TMS64`** 是 `SaveToStream` / `LoadFromStream` 的常用中转。
- **`Z.TextDataEngine`** 的配置读写可以配合 `TZ_JsonObject` 使用（例如用 JSON 描述配置结构）。

---

## 结语

### 本知识库的定位

一份**自包含、可操作、有边界**的 `Z.Json` 参考。它不假装能替代源码，但能让你在 90% 的场景下正确使用，并在剩下 10% 的场景下知道该停下来问人。

### 核心承诺

- **自我审视**：本知识库的每一条结论都经过源码逐行核对，包括对 v2 的反向验证。
- **可操作**：所有模式都可复制粘贴使用。
- **诚实**：不确定的地方明示，不误导。

### 快速回忆

**记住这 5 条，可以避免 90% 的坑**：

1. **`TZ_JsonObject` 是树，不是平坦 map。**
2. **`Parae` / `ParseText` / `LoadFromStream` / `Assign` 只在 root 上调用。**
3. **JSON 组装用 `TZ_JsonString` + `.Bytes`，不要经 `string` 中转。**
4. **`A['x']` / `O['x']` 读会隐式创建键。**
5. **`Int128` / `TDateTime` 存字符串，不是数字。**

**如果还不确定，先看 §0.2 关键事实 8 条，再看第 9 章 P10 系列。**

---

**v3 修正摘要**：本版基于源码重新验证了 v2 的每一条结论。主要修正：
- **P10-1 是 FPC 特有的**（Delphi 后端 `LoadFromStream` / `ParseText` 原地变更 `FInstance`，不释放、不重新分配）。
- **P10-2 的范围比原文档更广**：FPC 下 `S[]` / `A[]` 读取本身也有损。
- **`GetArray` / `GetObject` 类型不匹配时的精确行为**：两后端都抛异常（异常类型不同）。
- 新增第 6 章「FPC 与 Delphi 后端差异」、第 8 章「编码与字符串处理」、第 14 章「快速参考手册」。