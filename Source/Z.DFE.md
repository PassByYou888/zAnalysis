# Z.DFE 知识库（最终传承版）

> **定位**：面向 AI 与人类工程师的权威参考。目标是让读者**无需翻阅源码**即可安全、准确地使用 `Z.DFE`。
> **承诺**：所有描述均来自 `Z.DFE.pas` 的逐行核对。凡无法从源码确定的，在文末「诚实的不确定清单」中明示。
> **制图约定**：全文流程图/架构图/决策树一律使用 Mermaid，不使用字符制图。
> **历史定位**：`Z.DFE` 是 Z 框架的**二进制数据帧引擎**（Data Frame Engine），用于复杂数据结构的序列化、压缩、加密和 JSON 互操作。它是现代 Z 框架的核心序列化设施，**推荐在新代码中使用**。

---

## 第 0 章 快速定位：这个单元是什么

`Z.DFE` 提供了一种**带类型标记的二进制帧序列化格式**。每个数据项（帧）有唯一的类型 ID 和负载，多个帧组成一个 `TDFE` 容器。支持压缩、加密、JSON 导入导出。

```mermaid
flowchart TD
    subgraph L0["依赖层"]
        C1["Z.Core（TCore_Object / TCore_Stream / TMS64）"]
        C2["Z.UnicodeMixedLib（umlBytesOf / umlStringOf / umlMD5 / umlEncodeStreamBASE64）"]
        C3["Z.PascalStrings / Z.UPascalStrings（TPascalString / TUPascalString）"]
        C4["Z.ListEngine（THashStringList / THashVariantList / THashStringTextStream / THashVariantTextStream）"]
        C5["Z.MemoryStream（TMS64 / TMem64）"]
        C6["Z.Cipher（QuantumEncrypt / QuantumDecrypt）"]
        C7["Z.Status（DoStatus）"]
        C8["Z.Geometry.Low / Z.Geometry2D / Z.Geometry3D"]
        C9["Z.Json（TZ_JsonObject）"]
        C10["Z.Expression / Z.OpCode / Z.TextDataEngine / Z.Number"]
        C11["Z.Compress（TCompressorDeflate / TCompressorBRRC / ParallelCompressMemory）"]
        C12["Z.Int128（Int128 / UInt128）"]
    end

    subgraph L1["本单元结构"]
        T1["TDF_Base 及其子类（20+ 种帧类型）"]
        T2["TDFE（主容器）"]
        T3["TDFE_Reader（顺序读取器）"]
        T4["TDataWriter / TDataReader（流包装器）"]
    end

    L0 --> L1

    style L0 fill:#e8f4ff,stroke:#444
    style L1 fill:#fff7e6,stroke:#444
```

**核心能力**：

| 能力 | 说明 |
|------|------|
| 类型化帧 | String / Integer / Cardinal / Word / Byte / Single / Double / Int64 / UInt64 / Int128 / UInt128 / Variant / Stream / 各种数组 |
| 二进制编码 | 头部（版本、大小、压缩、MD5）+ 帧序列 |
| 压缩 | ZLib / Deflate / BRRC / LZ4 / Snappy / 自动选择 / 并行压缩 |
| 加密 | 量子加密（QuantumEncrypt / QuantumDecrypt） |
| JSON 互操作 | `WriteJson` / `ReadJson` |
| 嵌套 DFE | `WriteDataFrame` / `ReadDataFrame` |
| 顺序读取 | `TDFE_Reader` 自动推进索引 |
| 流包装 | `TDataWriter` / `TDataReader` 带版本标记 |
| Base64 | `EncodeToBase64` / `DecodeFromBase64` |
| MD5 校验 | 编码时可带 MD5，解码时校验 |
| 深比较 | `Compare` |
| 克隆 | `NewClone` |

**它不是**：
- **不是**线程安全的（多线程访问需外部加锁）。
- **不是**自描述的 JSON（是二进制格式，但可转 JSON）。
- **不是**固定模式的（帧列表动态增长）。

---

## 第 1 章 类型系统

### 1.1 核心类层次

```mermaid
flowchart TD
    TObject["TCore_Object"]
    TDF_Base["TDF_Base<br/>（抽象帧基类）"]
    TDF_String["TDF_String"]
    TDF_Integer["TDF_Integer"]
    TDF_Cardinal["TDF_Cardinal"]
    TDF_Word["TDF_Word"]
    TDF_Byte["TDF_Byte"]
    TDF_Single["TDF_Single"]
    TDF_Double["TDF_Double"]
    TDF_ArrayInteger["TDF_ArrayInteger"]
    TDF_ArrayShortInt["TDF_ArrayShortInt"]
    TDF_ArrayByte["TDF_ArrayByte"]
    TDF_ArraySingle["TDF_ArraySingle"]
    TDF_ArrayDouble["TDF_ArrayDouble"]
    TDF_ArrayInt64["TDF_ArrayInt64"]
    TDF_ArrayInt128["TDF_ArrayInt128"]
    TDF_Stream["TDF_Stream"]
    TDF_Variant["TDF_Variant"]
    TDF_Int64["TDF_Int64"]
    TDF_UInt64["TDF_UInt64"]
    TDF_Int128["TDF_Int128"]
    TDF_UInt128["TDF_UInt128"]
    TDFE["TDFE"]
    TDFE_Reader["TDFE_Reader"]
    TDataWriter["TDataWriter"]
    TDataReader["TDataReader"]

    TObject --> TDF_Base
    TObject --> TDFE
    TObject --> TDFE_Reader
    TObject --> TDataWriter
    TObject --> TDataReader
    TDF_Base --> TDF_String
    TDF_Base --> TDF_Integer
    TDF_Base --> TDF_Cardinal
    TDF_Base --> TDF_Word
    TDF_Base --> TDF_Byte
    TDF_Base --> TDF_Single
    TDF_Base --> TDF_Double
    TDF_Base --> TDF_ArrayInteger
    TDF_Base --> TDF_ArrayShortInt
    TDF_Base --> TDF_ArrayByte
    TDF_Base --> TDF_ArraySingle
    TDF_Base --> TDF_ArrayDouble
    TDF_Base --> TDF_ArrayInt64
    TDF_Base --> TDF_ArrayInt128
    TDF_Base --> TDF_Stream
    TDF_Base --> TDF_Variant
    TDF_Base --> TDF_Int64
    TDF_Base --> TDF_UInt64
    TDF_Base --> TDF_Int128
    TDF_Base --> TDF_UInt128

    style TObject fill:#e8f4ff,stroke:#444
    style TDF_Base fill:#fff7e6,stroke:#444
    style TDFE fill:#e8ffe8,stroke:#0a0
```

### 1.2 类型别名

```pascal
TDataFrameEngine = TDFE;
TDFEngine = TDFE;
TDF = TDFE;
TDataFrame = TDFE;
```

### 1.3 兼容别名

```pascal
TDFString = TDF_String;
TDFInteger = TDF_Integer;
TDFCardinal = TDF_Cardinal;
TDFWord = TDF_Word;
TDFByte = TDF_Byte;
TDFSingle = TDF_Single;
TDFDouble = TDF_Double;
TDFArrayInteger = TDF_ArrayInteger;
TDFArrayShortInt = TDF_ArrayShortInt;
TDFArrayByte = TDF_ArrayByte;
TDFArraySingle = TDF_ArraySingle;
TDFArrayDouble = TDF_ArrayDouble;
TDFArrayInt64 = TDF_ArrayInt64;
TDFArrayInt128 = TDF_ArrayInt128;
TDFStream = TDF_Stream;
TDFVariant = TDF_Variant;
TDFInt64 = TDF_Int64;
TDFUInt64 = TDF_UInt64;
TDFInt128 = TDF_Int128;
TDFUInt128 = TDF_UInt128;
TDFBase = TDF_Base;
```

### 1.4 运行时数据类型枚举

```pascal
TRunTimeDataType = (
  rdtString,           // 0
  rdtInteger,          // 1
  rdtLongWord,         // 2（未使用）
  rdtWORD,             // 3
  rdtByte,             // 4
  rdtSingle,           // 5
  rdtDouble,           // 6
  rdtArrayInteger,     // 7
  rdtArraySingle,      // 8
  rdtArrayDouble,      // 9
  rdtStream,           // 10
  rdtVariant,          // 11
  rdtInt64,            // 12
  rdtArrayShortInt,    // 13
  rdtCardinal,         // 14
  rdtUInt64,           // 15
  rdtArrayByte,        // 16
  rdtArrayInt64,       // 17
  rdtArrayInt128,      // 18
  rdtInt128,           // 19
  rdtUInt128           // 20
);
```

**`FID` 就是枚举值的 `Byte` 表示**。`DataTypeToByte` / `ByteToDataType` 直接转换。

**注意**：`rdtLongWord` 在 `AddData` 中没有对应分支，不会被创建。

---

## 第 2 章 帧类型（TDF_Base 及子类）

### 2.1 `TDF_Base`

```pascal
TDF_Base = class(TCore_Object)
protected
  FID: Byte;
public
  constructor Create(ID: Byte);
  procedure LoadFromStream(stream: TCore_Stream); virtual; abstract;
  procedure SaveToStream(stream: TCore_Stream); virtual; abstract;
  function ComputeEncodeSize: Int64; virtual; abstract;
end;
```

**契约**：
- 每个帧有唯一的 `FID`（Byte）。
- `LoadFromStream` / `SaveToStream` 只处理**负载**（不含 ID）。
- `ComputeEncodeSize` 返回负载字节数（不含 ID）。

### 2.2 `TDF_String`

```pascal
TDF_String = class sealed(TDF_Base)
public
  Buffer: TBytes;   // UTF-8 字节
end;
```

**编码格式**：`[Int32 长度][UTF-8 字节]`。
**大小**：`4 + Length(Buffer)`。

### 2.3 定长数值帧

| 类 | 负载类型 | 负载大小 | 编码格式 |
|----|---------|---------|---------|
| `TDF_Integer` | `Integer` | 4 | 直接写 4 字节 |
| `TDF_Cardinal` | `Cardinal` | 4 | 直接写 4 字节 |
| `TDF_Word` | `Word` | 2 | 直接写 2 字节 |
| `TDF_Byte` | `Byte` | 1 | 直接写 1 字节 |
| `TDF_Single` | `Single` | 4 | 直接写 4 字节 |
| `TDF_Double` | `Double` | 8 | 直接写 8 字节 |
| `TDF_Int64` | `Int64` | 8 | 直接写 8 字节 |
| `TDF_UInt64` | `UInt64` | 8 | 直接写 8 字节 |
| `TDF_Int128` | `Int128` | 16 | 直接写 16 字节 |
| `TDF_UInt128` | `UInt128` | 16 | 直接写 16 字节 |

**注意**：所有多字节类型使用**主机字节序**（小端）。

### 2.4 数组帧

所有数组帧内部使用 `TMS64` 存储原始数据。

| 类 | 元素类型 | 元素大小 | 编码格式 |
|----|---------|---------|---------|
| `TDF_ArrayInteger` | `Integer` | 4 | `[Int32 元素个数][元素数据]` |
| `TDF_ArrayShortInt` | `ShortInt` | 1 | `[Int32 字节数][字节数据]` |
| `TDF_ArrayByte` | `Byte` | 1 | `[Int32 字节数][字节数据]` |
| `TDF_ArraySingle` | `Single` | 4 | `[Int32 元素个数][元素数据]` |
| `TDF_ArrayDouble` | `Double` | 8 | `[Int32 元素个数][元素数据]` |
| `TDF_ArrayInt64` | `Int64` | 8 | `[Int32 元素个数][元素数据]` |
| `TDF_ArrayInt128` | `Int128` | 16 | `[Int32 元素个数][元素数据]` |

**API**：
- `Clear`：清空。
- `Add(v)`：追加元素。
- `Count`：元素个数（对 Byte 数组是字节数）。
- `WriteArray(const arry_: array of X)`：批量追加。
- `Buffer[index]`：读写元素（默认属性）。
- `Buffer__`：返回内部 `TMS64`。

**`TDF_ArrayByte` 特有**：
- `AddPtrBuff(p, Size_)`：追加原始字节。
- `AddI64` / `AddU64` / `Addi` / `AddWord`：追加定长整数。
- `SetArray` / `SetBuff`：覆盖。
- `GetBuff(p)`：复制到缓冲区。
- `Size`：字节数。

### 2.5 `TDF_Stream`

```pascal
TDF_Stream = class sealed(TDF_Base)
protected
  FBuffer: TMS64;
public
  procedure Clear;
  property Buffer: TCore_Stream read GetBuffer write SetBuffer;
  property Buffer64: TMS64 read FBuffer;
end;
```

**编码格式**：`[Int32 长度][原始字节]`。
**`SetBuffer` 会复制流内容**，并恢复原流位置。

### 2.6 `TDF_Variant`

```pascal
TDF_Variant = class sealed(TDF_Base)
protected
  FBuffer: Variant;
public
  property Buffer: Variant read FBuffer write FBuffer;
end;
```

**编码格式**：`[Word VarType][类型特定数据]`。
支持的类型：
- `varEmpty` / `varNull`：无数据。
- `varSmallInt`：2 字节。
- `varInteger` / `varLongWord` / `varSingle`：4 字节。
- `varDouble` / `varCurrency` / `varInt64` / `varUInt64`：8 字节。
- `varBoolean` / `varShortInt` / `varByte`：1 字节。
- `varWord`：2 字节。
- `varOleStr` / `varString` / `varUString`：`StreamWriteString` 格式（4 字节长度 + UTF-8）。
- 其他类型：`RaiseInfo('error variant type')`。

---

## 第 3 章 `TDFE` 容器

### 3.1 字段与构造

```pascal
TDFE = class(TCore_Object)
private
  FBit_64_Condition: Int64;
  FDataList: TDFE_DataList;
  FReader: TDFE_Reader;
  FCompressorDeflate: TCompressorDeflate;
  FCompressorBRRC: TCompressorBRRC;
  FIsChanged: Boolean;
public
  constructor Create;
  destructor Destroy; override;
  function DelayFree: TDFE;
  property Reader: TDFE_Reader read FReader;
  property R: TDFE_Reader read FReader;
  property IsChanged: Boolean read FIsChanged write FIsChanged;
  property Bit_64_Condition: Int64 read FBit_64_Condition write FBit_64_Condition;
  // ...
end;
```

**默认值**：`FBit_64_Condition := C_Max_UInt32`（$FFFFFFFF）。`FIsChanged := False`。

**`DelayFree`**：调用 `DelayFreeObj(5.0, Self)`，5 秒后释放。

### 3.2 增删改

```pascal
procedure SwapInstance(source: TDFE);
procedure Clear;
function AddData(v: TRunTimeDataType): TDF_Base;
function GetData(index_: Integer): TDF_Base;
function GetDataInfo(Obj_: TDF_Base): SystemString;
function Count: Integer;
function Delete(index_: Integer): Boolean;
function DeleteFirst: Boolean;
function DeleteLast: Boolean;
function DeleteLastCount(num_: Integer): Boolean;
function DeleteCount(index_, Count_: Integer): Boolean;
function Append(source: TDFE): TDFE;
function Assign(source: TDFE): TDFE;
function NewClone: TDFE;
```

**契约**：
- `SwapInstance`：O(1) 交换内部数据，并交换 `FReader.FIndex` 和 `FBit_64_Condition`。
- `Clear`：释放所有帧，重置 `FIsChanged` 和 `FReader.Index`。
- `AddData`：根据 `TRunTimeDataType` 创建对应帧并加入列表。`rdtLongWord` 返回 `nil`。
- `Delete`：删除并释放指定索引帧。成功返回 True。
- `Append`：深拷贝 `source` 的所有帧到 `Self` 末尾。
- `Assign`：清空 `Self`，深拷贝 `source` 的所有帧，并复制 `FBit_64_Condition`。
- `NewClone`：创建新 `TDFE` 并 `Assign(Self)`。

### 3.3 Write 方法（写入并追加帧）

所有 Write 方法返回 `Self` 以支持链式调用。部分方法返回帧对象以允许继续填充（如 `WriteArrayInteger`）。

| 方法 | 帧类型 | 参数 |
|------|--------|------|
| `WriteString(v: SystemString)` | `TDF_String` | 使用 `umlBytesOf(v)` |
| `WriteString(v: TPascalString)` | `TDF_String` | 使用 `v.Bytes` |
| `WriteString(v: TUPascalString)` | `TDF_String` | 使用 `v.Bytes` |
| `WriteString(Fmt, Args)` | `TDF_String` | `PFormat` 后写入 |
| `WriteInteger(v)` | `TDF_Integer` | |
| `WriteCardinal(v)` | `TDF_Cardinal` | |
| `WriteWORD(v)` | `TDF_Word` | |
| `WriteBool(v)` | `TDF_Byte` | True→1, False→0 |
| `WriteBoolean(v)` | `TDF_Byte` | 同 `WriteBool` |
| `WriteByte(v)` | `TDF_Byte` | |
| `WriteSingle(v)` | `TDF_Single` | |
| `WriteDouble(v)` | `TDF_Double` | |
| `WriteArrayInteger` | `TDF_ArrayInteger` | 返回帧对象 |
| `WriteArrayShortInt` | `TDF_ArrayShortInt` | 返回帧对象 |
| `WriteArrayByte` | `TDF_ArrayByte` | 返回帧对象 |
| `WriteMD5(md5)` | `TDF_ArrayByte` | 写入 16 字节 MD5 |
| `WriteArraySingle` | `TDF_ArraySingle` | 返回帧对象 |
| `WriteArrayDouble` | `TDF_ArrayDouble` | 返回帧对象 |
| `WriteArrayInt64` | `TDF_ArrayInt64` | 返回帧对象 |
| `WriteMem64(v)` | `TDF_Stream` | 复制整个 TMem64 |
| `WriteStream(v)` | `TDF_Stream` | 复制流内容 |
| `WriteStream(v: TMS64; bPos, Size)` | `TDF_Stream` | 从指定位置复制指定大小 |
| `WriteVariant(v)` | `TDF_Variant` | |
| `WriteInt64(v)` | `TDF_Int64` | |
| `WriteUInt64(v)` | `TDF_UInt64` | |
| `WriteArrayInt128` | `TDF_ArrayInt128` | 返回帧对象 |
| `WriteInt128(v)` | `TDF_Int128` | |
| `WriteUInt128(v)` | `TDF_UInt128` | |
| `WriteStrings(v)` | `TDF_Stream` | 将 `TCore_Strings` 序列化后写入 |
| `WriteListStrings(v)` | `TDF_Stream` | 将 `TListString` 序列化后写入 |
| `WritePascalStrings(v)` | `TDF_Stream` | 将 `TPascalStringList` 序列化后写入 |
| `WritePascalStrings(v: U_StringArray)` | `TDF_Stream` | 转为 `TPascalStringList` 后写入 |
| `WriteDataFrame(v)` | `TDF_Stream` | 嵌套 DFE，使用 `FastEncodeTo` |
| `WriteDataFrameCompressed(v)` | `TDF_Stream` | 嵌套 DFE，使用 `EncodeAsSelectCompressor` |
| `WriteDataFrameZLib(v)` | `TDF_Stream` | 嵌套 DFE，使用 `EncodeAsZLib` |
| `WriteDF(v)` / `WriteDFE(v)` | 别名 | 同 `WriteDataFrame` |
| `WriteHashStringList(v)` | `TDF_Stream` | 用 `THashStringTextStream` 序列化 |
| `WriteVariantList(v)` | `TDF_Stream` | 用 `THashVariantTextStream` 序列化 |
| `WriteJson(v)` | `TDF_Stream` | `v.SaveToStream(m64, False)` |
| `WriteJson(v, Formated_)` | `TDF_Stream` | 指定格式化 |
| `WriteFile(fn)` | `TDF_Stream` | 读取文件并写入流；文件不存在则无操作 |
| `WriteRect(v)` | `TDF_ArrayInteger` | 4 个整数 |
| `WriteRectf(v)` | `TDF_ArraySingle` | 4 个浮点 |
| `WritePoint(v)` | `TDF_ArrayInteger` | 2 个整数 |
| `WritePointf(v)` | `TDF_ArraySingle` | 2 个浮点 |
| `WriteVector(v)` | `TDF_ArraySingle` | 4 个浮点 |
| `WriteAffineVector(v)` | `TDF_ArraySingle` | 3 个浮点 |
| `WriteVec4(v)` / `WriteVec3(v)` | `TDF_ArraySingle` | |
| `WriteVector4(v)` / `WriteVector3(v)` | `TDF_ArraySingle` | |
| `WriteMat4(v)` | `TDF_ArraySingle` | 16 个浮点，逐行 |
| `WriteMatrix4(v)` | `TDF_ArraySingle` | 同 `WriteMat4` |
| `Write2DPoint(v)` / `WriteVec2(v)` | `TDF_ArraySingle` | 2 个浮点 |
| `WriteRectV2(v)` | `TDF_ArraySingle` | 4 个浮点 |
| `WritePointer(v)` / `WritePtr(v)` | `TDF_UInt64` | 写入指针值 |
| `write(const Buf_; Count_)` | `TDF_Stream` | 写入原始字节 |
| `WriteNM(NM)` | `TDF_Stream` | 嵌套 DFE（Name/Origin/Value） |
| `WriteNMPool(NMPool)` | `TDF_Stream` | 嵌套 DFE（多个 NM） |
| `WriteOpCode(v)` | `TDF_Stream` | `v.SaveToStream` |
| `WriteSectionText(v)` / `WriteTextSection(v)` | `TDF_Stream` | `v.SaveToStream` |

### 3.4 Read 方法（按索引读取）

所有 Read 方法接受 `index_: Integer`，返回对应类型。读取时会尝试从多种帧类型转换（见源码）。

| 方法 | 返回类型 | 转换来源 |
|------|---------|---------|
| `ReadString(index)` | `SystemString` | 字符串、整数、浮点、数组（转字符串） |
| `ReadInteger(index)` | `Integer` | 整数、字符串、浮点、Variant、Int64、UInt64、Int128、UInt128 |
| `ReadCardinal(index)` | `Cardinal` | 同上 |
| `ReadWord(index)` | `Word` | 同上 |
| `ReadBool(index)` | `Boolean` | `ReadByte(index) = 1` |
| `ReadByte(index)` | `Byte` | 同上 |
| `ReadSingle(index)` | `Single` | 同上 |
| `ReadDouble(index)` | `Double` | 同上 |
| `ReadArrayInteger(index)` | `TDF_ArrayInteger` | 仅当帧是 `TDF_ArrayInteger`，否则 `nil` |
| `ReadArrayShortInt(index)` | `TDF_ArrayShortInt` | 仅当匹配 |
| `ReadArrayByte(index)` | `TDF_ArrayByte` | 仅当匹配 |
| `ReadMD5(index)` | `TMD5` | 从 `TDF_ArrayByte` 读取 16 字节 |
| `ReadArraySingle(index)` | `TDF_ArraySingle` | 仅当匹配 |
| `ReadArrayDouble(index)` | `TDF_ArrayDouble` | 仅当匹配 |
| `ReadArrayInt64(index)` | `TDF_ArrayInt64` | 仅当匹配 |
| `ReadMem64(index, output)` | 填充 `TMem64` | 从 `TDF_Stream` 复制 |
| `ReadMem64_As_Mapping(index, output)` | 映射 `TMem64` | 零拷贝映射到帧内部 |
| `ReadMS64_As_Mapping(index, output)` | 映射 `TMS64` | 零拷贝映射到帧内部 |
| `ReadStream(index, output)` | 填充 `TCore_Stream` | 从 `TDF_Stream` 复制 |
| `ReadVariant(index)` | `Variant` | 多种类型转换 |
| `ReadInt64(index)` | `Int64` | 多种类型转换 |
| `ReadUInt64(index)` | `UInt64` | 多种类型转换 |
| `ReadArrayInt128(index)` | `TDF_ArrayInt128` | 仅当匹配 |
| `ReadInt128(index)` | `Int128` | 多种类型转换 |
| `ReadUInt128(index)` | `UInt128` | 多种类型转换 |
| `ReadStrings(index, output)` | 填充 `TCore_Strings` | 从流反序列化 |
| `ReadListStrings(index, output)` | 填充 `TListString` | 从流反序列化 |
| `ReadPascalStrings(index, output)` | 填充 `TPascalStringList` | 从流反序列化 |
| `ReadPascalStrings(index, var output)` | 填充 `U_StringArray` | 从流反序列化 |
| `ReadDataFrame(index, output)` | 填充 `TDFE` | 嵌套 DFE 解码 |
| `ReadDF` / `ReadDFE` | 别名 | 同 `ReadDataFrame` |
| `ReadHashStringList(index, output)` | 填充 `THashStringList` | 从流反序列化 |
| `ReadVariantList(index, output)` | 填充 `THashVariantList` | 从流反序列化 |
| `ReadJson(index, output)` | 填充 `TZ_JsonObject` | `output.Clear` 后 `LoadFromStream` |
| `ReadRect(index)` | `TRect` | 从 `TDF_ArrayInteger` |
| `ReadRectf(index)` | `TRectf` | 从 `TDF_ArraySingle` |
| `ReadPoint(index)` | `TPoint` | 从 `TDF_ArrayInteger` |
| `ReadPointf(index)` | `TPointf` | 从 `TDF_ArraySingle` |
| `ReadVector(index)` | `TVector` | 从 `TDF_ArraySingle` |
| `ReadAffineVector(index)` | `TAffineVector` | 从 `TDF_ArraySingle` |
| `ReadVec3` / `ReadVec4` | `TVec3` / `TVec4` | 从 `TDF_ArraySingle` |
| `ReadVector3` / `ReadVector4` | `TVector3` / `TVector4` | 从 `TDF_ArraySingle` |
| `ReadMat4(index)` | `TMat4` | 从 `TDF_ArraySingle` |
| `ReadMatrix4(index)` | `TMatrix4` | 从 `TDF_ArraySingle` |
| `Read2DPoint` / `ReadVec2` | `T2DPoint` / `TVec2` | 从 `TDF_ArraySingle` |
| `ReadRectV2(index)` | `TRectV2` | 从 `TDF_ArraySingle` |
| `ReadPointer(index)` / `ReadPtr(index)` | `UInt64` | 从 `TDF_UInt64` |
| `Read(index, var Buf, Count)` | 原始字节 | 从 `TDF_Stream` |
| `ReadNM(index, output)` | 填充 `TNumberModule` | 嵌套 DFE |
| `ReadNMPool(index, output)` | 填充 `TNumberModulePool` | 嵌套 DFE |
| `ReadOpCode(index, output)` | 填充 `TOpCode` | 从流加载 |
| `ReadSectionText(index, output)` | 填充 `THashTextEngine` | 从流加载 |
| `ReadTextSection(index, output)` | 同上 | |
| `Read(index)` | `TDF_Base` | 返回帧对象 |

### 3.5 编码/解码 API

```pascal
function ComputeEncodeSize: Int64;
class procedure BuildEmptyStream(output: TCore_Stream);
function FastEncode32To(output: TCore_Stream; SizeInfo32: Cardinal): Integer;
function FastEncode64To(output: TCore_Stream; SizeInfo64: Int64): Integer;
function FastEncodeTo(output: TCore_Stream): Integer;
function EncodeTo(output: TCore_Stream; const FastMode, AutoCompressed: Boolean): Integer;
function EncodeTo(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeTo(output: TCore_Stream): Integer;
procedure Encrypt(output: TCore_Stream; Compressed_: Boolean; SecurityLevel: Integer; Key: TCipherKeyBuffer);
function Decrypt(input: TCore_Stream; Key: TCipherKeyBuffer): Boolean;
function EncodeAsSelectCompressor(scm: TSelectCompressionMethod; output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsSelectCompressor(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsSelectCompressor(output: TCore_Stream): Integer;
function EncodeAsZLib(output: TCore_Stream; const FastMode, AutoCompressed: Boolean): Integer;
function EncodeAsZLib(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsZLib(output: TCore_Stream): Integer;
function EncodeAsDeflate(output: TCore_Stream; const FastMode, AutoCompressed: Boolean): Integer;
function EncodeAsDeflate(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsDeflate(output: TCore_Stream): Integer;
function EncodeAsBRRC(output: TCore_Stream; const FastMode, AutoCompressed: Boolean): Integer;
function EncodeAsBRRC(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsBRRC(output: TCore_Stream): Integer;
function EncodeAsLZ4(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsLZ4(output: TCore_Stream): Integer;
function EncodeAsSnappy(output: TCore_Stream; const FastMode: Boolean): Integer;
function EncodeAsSnappy(output: TCore_Stream): Integer;
function IsCompressed(source: TCore_Stream): Boolean;
function DecodeFrom(source: TCore_Stream; const FastMode: Boolean; const Max_Limit_Decode: Integer): Integer;
function DecodeFrom(source: TCore_Stream; const FastMode: Boolean): Integer;
function DecodeFrom(source: TCore_Stream): Integer;
function DecodeFromMemory(memory_: Pointer; mSize: Int64; const FastMode: Boolean): Integer;
function DecodeFromMemory(memory_: Pointer; mSize: Int64): Integer;
function DecodeFromMemory(stream: TMS64; const FastMode: Boolean): Integer;
function DecodeFromMemory(stream: TMem64; const FastMode: Boolean): Integer;
procedure EncodeToBytes(const Compressed, FastMode: Boolean; var output: TBytes);
procedure DecodeFromBytes(var buff: TBytes);
procedure DecodeFromBytes(var buff: TBytes; const FastMode: Boolean);
function EncodeToBase64(): TPascalString;
procedure DecodeFromBase64(var b64: TPascalString);
function GetMD5(const FastMode: Boolean): TMD5;
function Compare(source: TDFE): Boolean;
procedure LoadFromStream(stream: TCore_Stream);
procedure SaveToStream(stream: TCore_Stream);
procedure LoadFromFile(fileName_: U_String);
procedure SaveToFile(fileName_: U_String);
class procedure Test();
```

**关键契约**：
- `ComputeEncodeSize`：返回 body 大小（帧数 + 每帧 ID + 帧负载）。
- `FastEncode32To` / `FastEncode64To`：写入头部（无 MD5）和 body。`SizeInfo` 是 body 大小。
- `FastEncodeTo`：根据 `ComputeEncodeSize` 与 `FBit_64_Condition` 选择 32/64 位头。
- `EncodeTo`：完整编码，可带 MD5 和自动压缩。`AutoCompressed=True` 且大小 > 1MB 时自动用 `EncodeAsSelectCompressor`。
- `EncodeAsSelectCompressor`：根据大小选择压缩方法，使用 `ParallelCompressMemory`。
- `EncodeAsZLib`：使用 `TCompressionStream`。
- `EncodeAsDeflate`：使用 `TCompressorDeflate`。
- `EncodeAsBRRC`：使用 `TCompressorBRRC`。
- `EncodeAsLZ4`：使用 `TMS64.LZ4`。
- `EncodeAsSnappy`：使用 `TMS64.Snappy_Pas`。
- `Encrypt`：先编码（可压缩），再 `QuantumEncrypt`。
- `Decrypt`：先 `QuantumDecrypt`，再 `DecodeFrom`。
- `DecodeFrom`：从流解码。`Max_Limit_Decode > 0` 时限制解码帧数（见不确定清单）。
- `SaveToStream`：若 `ComputeEncodeSize > 1024` 用 `EncodeAsSelectCompressor`，否则 `EncodeTo`。
- `LoadFromStream`：调用 `DecodeFrom`，异常被吞。
- `LoadFromFile` / `SaveToFile`：使用 `TCore_FileStream`，异常未捕获（文件不存在会抛）。
- `EncodeToBase64`：`FastEncodeTo` 后 Base64 编码。
- `DecodeFromBase64`：Base64 解码后 `DecodeFrom`。
- `GetMD5`：`FastEncodeTo` 后计算 MD5。
- `Compare`：比较帧数量、类类型、FID、编码大小、序列化字节。

### 3.6 编码格式详解

#### 3.6.1 头部

**非压缩**（`C_None_Compress`）：
```
[1 byte EditionToken]  // C_Bit_32 ($FF) 或 C_Bit_64 ($FA)
[4/8 bytes SizeInfo]   // body 大小
[1 byte compToken]     // C_None_Compress (0)
[16 bytes MD5]         // NullMD5 或实际 MD5
```

**压缩**（其他 compToken）：
```
[1 byte EditionToken]
[4/8 bytes SizeInfo]      // 压缩后数据大小
[1 byte compToken]        // 压缩方法
[4/8 bytes CompSizeInfo]  // 原始 body 大小
[16 bytes MD5]            // 原始 body 的 MD5
```

**body**：
```
[4 bytes 帧数]
重复 帧数 次：
  [1 byte FID]
  [帧负载]
```

#### 3.6.2 compToken 常量

| 常量 | 值 | 含义 |
|------|-----|------|
| `C_None_Compress` | 0 | 无压缩 |
| `C_ZLIB_32_Compress` | 1 | ZLib，32 位头 |
| `C_ZLIB_64_Compress` | 11 | ZLib，64 位头 |
| `C_Deflate_32_Compress` | 2 | Deflate，32 位头 |
| `C_Deflate_64_Compress` | 22 | Deflate，64 位头 |
| `C_BRRC_32_Compress` | 3 | BRRC，32 位头 |
| `C_BRRC_64_Compress` | 33 | BRRC，64 位头 |
| `C_Parallel_32_Compress` | 4 | 并行压缩，32 位头 |
| `C_Parallel_64_Compress` | 44 | 并行压缩，64 位头 |
| `C_SNAPPY_PAS_32_Compress` | 5 | Snappy，32 位头 |
| `C_SNAPPY_PAS_64_Compress` | 55 | Snappy，64 位头 |
| `C_LZ4_32_Compress` | 6 | LZ4，32 位头 |
| `C_LZ4_64_Compress` | 66 | LZ4，64 位头 |

---

## 第 4 章 `TDFE_Reader`

```pascal
TDFE_Reader = class sealed(TCore_Object)
private
  FOwner: TDFE;
  FIndex: Integer;
public
  constructor Create(Owner_: TDFE);
  property Index: Integer read FIndex write FIndex;
  property Owner: TDFE read FOwner;
  function IsEnd: Boolean;
  function NotEnd: Boolean;
  procedure Next;
  procedure GoNext;
  // 所有 Read* 方法：读取当前帧并 Next
  function ReadString: SystemString;
  function ReadInteger: Integer;
  // ... 与 TDFE.Read* 对应
  function Read: TDF_Base;
  function Current: TDF_Base;
end;
```

**契约**：
- `Index` 可读写，初始 0。
- `IsEnd`：`FIndex >= Owner.Count`。
- `NotEnd`：`FIndex < Owner.Count`。
- `Next` / `GoNext`：`Inc(FIndex)`。
- 每个 `Read*` 方法调用 `Owner.Read*(Index)` 然后 `Next`。
- `Current`：返回当前帧但不前进。
- `Read`（函数）：返回当前帧并前进。

**使用范式**：
```pascal
while Reader.NotEnd do
  begin
    s := Reader.ReadString;
    i := Reader.ReadInteger;
  end;
```

---

## 第 5 章 `TDataWriter` / `TDataReader`

### 5.1 `TDataWriter`

```pascal
TDataWriter = class sealed(TCore_Object)
private
  FEngine: TDFE;
  FStream: TCore_Stream;
public
  property Engine: TDFE read FEngine;
  constructor Create(Stream_: TCore_Stream);
  destructor Destroy; override;
  procedure Clear;
  // 大量 Write* 方法，直接转发到 FEngine
end;
```

**契约**：
- 构造时创建内部 `TDFE`，保存目标流。
- 析构时将内部 DFE 写入流，格式：
  ```
  [4 bytes '0001']   // 版本标记
  [1 byte False]     // 压缩标志（始终 False）
  [8 bytes siz]      // DFE 数据大小
  [siz bytes DFE]    // FastEncodeTo 的输出
  ```
- `Write*` 方法转发到 `FEngine`。
- `Clear` 清空内部 DFE。

### 5.2 `TDataReader`

```pascal
TDataReader = class sealed(TCore_Object)
private
  FEngine: TDFE;
public
  property Engine: TDFE read FEngine;
  constructor Create(Stream_: TCore_Stream);
  destructor Destroy; override;
  // 大量 Read* 方法，从 FEngine.Reader 读取
end;
```

**契约**：
- 构造时读取流，校验版本标记 `'0001'`，读取压缩标志、大小，然后 `FEngine.DecodeFrom`。
- 版本不匹配抛 `Exception.Create('Version flag Does not match!')`。
- `Read*` 方法转发到 `FEngine.Reader`。

---

## 第 6 章 使用范式

### 6.1 基本写入与读取

```pascal
var
  d: TDFE;
  s: SystemString;
  i: Integer;
begin
  d := TDFE.Create;
  try
    d.WriteString('hello');
    d.WriteInteger(42);
    d.WriteDouble(3.14);

    // 读取（按索引）
    s := d.ReadString(0);   // 'hello'
    i := d.ReadInteger(1);  // 42

    // 使用 Reader 顺序读取
    d.Reader.Index := 0;
    while d.Reader.NotEnd do
      begin
        // 根据类型读取
      end;
  finally
    d.Free;
  end;
end;
```

### 6.2 序列化到流/文件

```pascal
var
  d: TDFE;
  m: TMS64;
begin
  d := TDFE.Create;
  try
    d.WriteString('data');
    d.WriteInteger(100);

    // 编码到内存流
    m := TMS64.Create;
    d.EncodeTo(m, False);   // 带 MD5
    m.Position := 0;

    // 解码
    d.Clear;
    d.DecodeFrom(m, False);
  finally
    d.Free;
    m.Free;
  end;
end;
```

### 6.3 压缩与加密

```pascal
var
  d: TDFE;
  m: TMS64;
  key: TCipherKeyBuffer;
begin
  d := TDFE.Create;
  try
    d.WriteString('secret');
    d.WriteInteger(123);

    m := TMS64.Create;
    // 压缩 + 加密
    TCipher.GenerateKey(csAES256, 'password', key);
    d.Encrypt(m, True, 1, key);   // 压缩 + 加密

    // 解密
    m.Position := 0;
    d.Clear;
    d.Decrypt(m, key);
  finally
    d.Free;
    m.Free;
  end;
end;
```

### 6.4 JSON 互操作

```pascal
var
  d: TDFE;
  js: TZ_JsonObject;
begin
  js := TZ_JsonObject.Create;
  try
    js.S['name'] := 'Alice';
    js.I['age'] := 30;

    d := TDFE.Create;
    try
      d.WriteJson(js);
      // 读取
      d.ReadJson(0, js);
    finally
      d.Free;
    end;
  finally
    js.Free;
  end;
end;
```

### 6.5 嵌套 DFE

```pascal
var
  inner, outer: TDFE;
begin
  inner := TDFE.Create;
  inner.WriteString('nested');
  inner.WriteInteger(1);

  outer := TDFE.Create;
  outer.WriteDataFrame(inner);

  // 读取
  inner.Clear;
  outer.ReadDataFrame(0, inner);
  // inner 现在包含 'nested' 和 1
end;
```

### 6.6 使用 `TDataWriter` / `TDataReader`

```pascal
var
  fs: TCore_FileStream;
  writer: TDataWriter;
  reader: TDataReader;
begin
  fs := TCore_FileStream.Create('data.bin', fmCreate);
  writer := TDataWriter.Create(fs);
  writer.WriteString('hello');
  writer.WriteInteger(42);
  writer.Free;   // 析构时写入
  fs.Free;

  fs := TCore_FileStream.Create('data.bin', fmOpenRead);
  reader := TDataReader.Create(fs);
  WriteLn(reader.ReadString);   // 'hello'
  WriteLn(reader.ReadInteger);  // 42
  reader.Free;
  fs.Free;
end;
```

### 6.7 Base64 编码

```pascal
var
  d: TDFE;
  b64: TPascalString;
begin
  d := TDFE.Create;
  d.WriteString('hello');
  b64 := d.EncodeToBase64;

  d.Clear;
  d.DecodeFromBase64(b64);
  // d 恢复
end;
```

---

## 第 7 章 反例集

### 7.1 `ReadString` 对非字符串帧的隐式转换

```pascal
// ⚠️ 写入整数，读取字符串会转换为字符串
d.WriteInteger(42);
s := d.ReadString(0);   // s = '42'
```

**注意**：这会丢失原始类型信息。跨语言/跨版本时可能不一致。

### 7.2 `ReadBool` 依赖 `ReadByte` 的结果

```pascal
// ⚠️ 如果帧不是 Byte 类型，ReadByte 可能返回 0 或转换值
d.WriteBool(True);      // 写入 Byte(1)
b := d.ReadBool(0);     // True
```

**结论**：`WriteBool` 实际写 Byte，`ReadBool` 读 Byte 并比较 `= 1`。

### 7.3 `WriteStrings` 的跨编译器编码差异

```pascal
// FPC 下 TCore_Strings.SaveToStream 使用系统编码
// Delphi 下使用 UTF-8
// 跨编译器传输可能乱码
```

**建议**：需要跨编译器时，手动用 `TDF_String` 逐项写入，或统一用 `TUPascalString`。

### 7.4 `ReadJson` 对子对象调用会破坏父树

```pascal
// ❌ 错误：对子对象调用 ReadJson
parent.O['child'].ReadJson(...);   // 内部 Clear + LoadFromStream，破坏父树
```

**✅ 正确**：只在 root 对象上调用，或使用独立对象解析后拼接。

### 7.5 `DecodeFrom` 的 `Max_Limit_Decode` 减 1 行为

```pascal
// ⚠️ 源码：num_ := umlMin(num_ - 1, Max_Limit_Decode);
// 若原 num_ = 5, Max_Limit_Decode = 10，则 num_ = min(4,10) = 4，只读 4 帧（少 1）
```

**建议**：除非明确知道行为，否则 `Max_Limit_Decode` 传 0。

### 7.6 `TDF_Variant` 不支持复杂 Variant

```pascal
// ❌ 写入数组 Variant 会抛异常
d.WriteVariant(VarArrayOf([1,2,3]));   // RaiseInfo('error variant type')
```

**支持的类型**：见 §2.6。

### 7.7 `WriteFile` 文件不存在时静默

```pascal
// ⚠️ 文件不存在时不写入任何帧
d.WriteFile('no_such_file.bin');   // 无操作
```

**✅ 正确**：先检查 `umlFileExists`。

### 7.8 `LoadFromFile` 文件不存在时抛异常

```pascal
// ❌ 文件不存在时抛 EFOpenError
d.LoadFromFile('no_such_file.bin');
```

**✅ 正确**：先 `umlFileExists`。

### 7.9 `TDataWriter` 析构时才写入

```pascal
// ❌ 忘记释放 writer，数据不会写入
writer := TDataWriter.Create(fs);
writer.WriteString('hello');
// 必须 writer.Free 或 writer.Destroy
```

### 7.10 `EncodeToBase64` 使用 `FastEncodeTo`（无 MD5）

```pascal
// ⚠️ Base64 编码不包含 MD5 校验
b64 := d.EncodeToBase64;   // FastEncodeTo，无 MD5
```

**结论**：Base64 编码的数据解码时不会校验 MD5。

---

## 第 8 章 常见错误对照表

| 现象 | 根因 | 修正 |
|------|------|------|
| `ReadString` 返回意外值 | 帧类型不是字符串，发生隐式转换 | 确认写入类型 |
| `ReadBool` 返回 False 但写入 True | 帧不是 `TDF_Byte` | 用 `WriteBool` 写入 |
| 跨编译器字符串乱码 | `WriteStrings` 编码差异 | 用 `TDF_String` 逐项写 |
| `ReadJson` 后父对象崩溃 | 对子对象调用 `ReadJson` | 只在 root 调用 |
| `DecodeFrom` 少读一帧 | `Max_Limit_Decode` 减 1 | 传 0 |
| `WriteVariant` 抛异常 | Variant 类型不支持 | 用支持的类型 |
| `LoadFromFile` 抛异常 | 文件不存在 | 先检查存在 |
| `WriteFile` 无效果 | 文件不存在 | 先检查存在 |
| `TDataWriter` 数据丢失 | 未释放 writer | 确保 `Free` |
| Base64 解码不校验 MD5 | `FastEncodeTo` 无 MD5 | 需要校验时用 `EncodeTo` |
| `TDFE_Reader` 越界 | 忘记 `NotEnd` 检查 | 用 `while Reader.NotEnd` |
| 嵌套 DFE 读取失败 | 写入时未用 `WriteDataFrame` | 用 `WriteDataFrame` |
| `WriteStream` 后流位置改变 | 源码会恢复位置 | 无需手动恢复 |
| `ReadMem64_As_Mapping` 后修改帧 | 映射是零拷贝，修改会互相影响 | 需要独立副本用 `ReadMem64` |

---

## 第 9 章 与 Z.Core / Z.MemoryStream 的衔接

### 9.1 类型依赖

```mermaid
flowchart TD
    A["Z.DFE"] --> B["TCore_Object / TCore_Stream (Z.Core)"]
    A --> C["TMS64 / TMem64 (Z.MemoryStream)"]
    A --> D["TPascalString / TUPascalString (Z.PascalStrings / Z.UPascalStrings)"]
    A --> E["umlBytesOf / umlStringOf / umlMD5 / umlEncodeStreamBASE64 (Z.UnicodeMixedLib)"]
    A --> F["THashStringList / THashVariantList / THashStringTextStream / THashVariantTextStream (Z.ListEngine)"]
    A --> G["QuantumEncrypt / QuantumDecrypt (Z.Cipher)"]
    A --> H["DoStatus (Z.Status)"]
    A --> I["TZ_JsonObject (Z.Json)"]
    A --> J["TOpCode (Z.OpCode)"]
    A --> K["THashTextEngine (Z.TextDataEngine)"]
    A --> L["TNumberModule / TNumberModulePool (Z.Number)"]
    A --> M["TCompressorDeflate / TCompressorBRRC / ParallelCompressMemory (Z.Compress)"]
    A --> N["Int128 / UInt128 (Z.Int128)"]

    style A fill:#e8f4ff,stroke:#444
```

### 9.2 线程安全

| 组件 | 线程安全 |
|------|---------|
| `TDFE` | ❌ 否 |
| `TDFE_Reader` | ❌ 否 |
| `TDataWriter` / `TDataReader` | ❌ 否 |
| 所有帧类 | ❌ 否 |

**建议**：多线程访问同一 `TDFE` 必须外部加锁。

### 9.3 与 `Z.MemoryStream` 的交互

- `WriteStream` / `ReadStream` 接受 `TCore_Stream`，`TMS64` 是子类。
- `ReadMem64_As_Mapping` / `ReadMS64_As_Mapping` 使用零拷贝映射，**映射的生命周期不能超过源 `TDFE`**。
- `TDF_Stream` 内部使用 `TMS64` 存储数据。

### 9.4 与 `Z.Json` 的交互

- `WriteJson` 使用 `TZ_JsonObject.SaveToStream`。
- `ReadJson` 使用 `TZ_JsonObject.LoadFromStream`，**会先 `Clear`**。
- 遵循 Z.Json 的 P10-1 规则：**只在 root 对象上调用 `ReadJson`**。

---

## 第 10 章 诚实的不确定清单

> 以下是我从源码**无法完全确定**的点。若 AI 需要在这些场景下工作，**必须回查源码或询问人类**。

1. **`DecodeFrom` 的 `Max_Limit_Decode` 减 1 行为**
   - 源码：`if Max_Limit_Decode > 0 then num_ := umlMin(num_ - 1, Max_Limit_Decode);`
   - **不确定**：这是有意的（限制解码帧数时少读一帧）还是 bug。
   - **推测**：可能是 bug。建议传 0。

2. **`TDF_Variant` 对 `varOleStr` / `varString` / `varUString` 的写入**
   - 使用 `StreamWriteString(stream, SystemString(FBuffer))`。
   - **不确定**：`SystemString(FBuffer)` 在 FPC/Delphi 下的隐式转换是否可靠。
   - **建议**：写入字符串 Variant 时注意编码。

3. **`WriteString` 对 `SystemString` 使用 `umlBytesOf`**
   - **不确定**：`umlBytesOf` 是否总是将字符串转为 UTF-8。
   - **推测**：在 Z.UnicodeMixedLib 中，`umlBytesOf` 通常将字符串转为 UTF-8 字节。但 FPC 下 `SystemString` 是 `AnsiString`，可能受代码页影响。
   - **建议**：跨平台时用 `TUPascalString` 写入。

4. **`ReadString` 对非字符串帧的转换**
   - 源码中 `ReadString` 对整数、浮点、数组都转换为字符串。
   - **不确定**：转换格式是否与写入时完全对称。
   - **建议**：不要依赖隐式转换，明确类型。

5. **`TDF_ArrayInt128` 的 `WriteArray` 逐元素写入**
   - 源码：`for i := 0 to length(arry_) - 1 do FBuffer.WriteInt128(arry_[i]);`
   - **不确定**：`WriteInt128` 是否总是写 16 字节。
   - **推测**：是。

6. **`TDFE_Reader.Read` 函数重载的歧义**
   - 有 `function Read: TDF_Base` 和 `procedure Read(var Buf_; Count_: Int64)`。
   - **不确定**：在 Delphi/FPC 下调用 `Reader.Read` 是否会产生歧义。
   - **建议**：显式使用 `Reader.Current` 或 `Reader.Read(Index)`。

7. **`TDataWriter` 的压缩标志始终为 False**
   - 源码：`FlagCompressed := False; FStream.write(FlagCompressed, C_Boolean_Size);`
   - **不确定**：是否未来会支持压缩。
   - **推测**：当前版本始终不压缩。

8. **`TDataReader` 对压缩标志的处理**
   - 源码：读取 `FlagCompressed` 但**未使用**。
   - **不确定**：是否忽略压缩标志，还是预留。
   - **推测**：忽略，因为 `TDataWriter` 始终写 False。

9. **`TDFE.Test` 中的测试覆盖**
   - 测试了多种编码方式，但未测试所有帧类型组合。
   - **不确定**：是否有未覆盖的边界情况。

10. **`Compare` 方法的效率**
    - 逐帧序列化比较，可能较慢。
    - **不确定**：是否有更快的比较方式。

11. **`WriteDataFrame` 使用 `FastEncodeTo`**
    - 嵌套 DFE 不包含 MD5。
    - **不确定**：嵌套 DFE 是否需要 MD5 校验。
    - **建议**：需要校验时用 `WriteDataFrameCompressed`。

12. **`ReadDataFrame` 使用 `DecodeFrom(m64, True)`**
    - `FastMode=True` 跳过 MD5 校验。
    - **不确定**：嵌套 DFE 是否应该校验 MD5。
    - **推测**：因为 `FastEncodeTo` 不写 MD5，所以必须跳过。

13. **`EncodeTo` 的 `AutoCompressed` 阈值 1MB**
    - 源码：`if (AutoCompressed) and (ComputeEncodeSize > 1024 * 1024) then ...`
    - **不确定**：1MB 是否是最佳阈值。

14. **`TDF_Stream.SetBuffer` 恢复原流位置**
    - 源码：`p_ := Value_.Position; FBuffer.LoadFromStream(Value_); Value_.Position := p_;`
    - **不确定**：如果 `LoadFromStream` 抛异常，位置是否恢复。
    - **推测**：不会。

15. **`TDF_ArrayByte.AddPtrBuff` 的 `Size_` 为负**
    - **不确定**：负值行为。
    - **建议**：不要传负值。

16. **`TDFE.DecodeFrom` 对 `C_None_Compress` 的 `SizeInfo` 为 0**
    - 源码：`if sizeInfo > 0 then StoreStream.CopyFrom(source, sizeInfo);`
    - **不确定**：`SizeInfo=0` 时是否合法（空 body）。
    - **推测**：合法，但空 DFE 应通过 `BuildEmptyStream` 处理。

17. **`BuildEmptyStream` 写入的头部**
    - `EditionToken := C_Bit_32; sizeInfo := C_Integer_Size; compToken := C_None_Compress; md5 := NullMD5; num := 0;`
    - **不确定**：`sizeInfo` 为什么是 `C_Integer_Size`（4）而不是 0。
    - **推测**：可能表示空 body 的大小为 4（帧数字段）。

18. **`FastEncode32To` 和 `FastEncode64To` 的 `SizeInfo` 参数**
    - 调用者传入 `ComputeEncodeSize`。
    - **不确定**：`SizeInfo` 是 body 大小还是总大小。
    - **推测**：body 大小（不含头部）。

19. **`TDFE.EncodeTo` 中 `SizeInfo32 := Cardinal(StoreStream.Size)`**
    - `StoreStream` 是 body。
    - **不确定**：头部写入的 `SizeInfo` 是 body 大小。
    - **推测**：是。

20. **`TDFE_Reader` 的 `Read` 方法在索引越界时的行为**
    - `Owner.Read(Index)` 会调用 `Data[index_]`，越界返回 `nil`。
    - **不确定**：后续操作是否会崩。
    - **建议**：用 `NotEnd` 检查。

---

## 第 11 章 结语

### 11.1 本知识库覆盖范围

- **已精确描述**：
  - `TDF_Base` 及所有帧子类的编码格式与 API。
  - `TDFE` 容器的所有公开方法。
  - `TDFE_Reader` 的顺序读取机制。
  - `TDataWriter` / `TDataReader` 的流格式。
  - 编码/解码的头部格式、压缩方法、加密流程。
  - 与 Z.Core / Z.MemoryStream / Z.Json / Z.Cipher 的衔接。

- **已纠正的常见幻觉**：
  - **`WriteBool` 实际写 Byte**，`ReadBool` 读 Byte 比较 `=1`。
  - **`WriteStrings` 在 FPC 和 Delphi 下编码不同**。
  - **`ReadJson` 会先 `Clear`**，对子对象调用会破坏父树。
  - **`DecodeFrom` 的 `Max_Limit_Decode` 减 1**（疑似 bug）。
  - **`WriteDataFrame` 使用 `FastEncodeTo`（无 MD5）**。
  - **`EncodeToBase64` 使用 `FastEncodeTo`（无 MD5）**。
  - **`TDataWriter` 的压缩标志始终为 False**。
  - **`TDF_Variant` 不支持复杂 Variant**。

- **未覆盖**：
  - 源码中的 20 个不确定点。
  - `Z.Compress` / `Z.Cipher` / `Z.Json` 的内部实现。
  - 除 `Z.DFE` 之外的单元。

### 11.2 给 AI 的使用规则

1. **明确写入类型，避免依赖 `ReadString` 的隐式转换**。
2. **跨平台字符串用 `TUPascalString` 写入**。
3. **`ReadJson` 只在 root 对象上调用**。
4. **`Max_Limit_Decode` 传 0**。
5. **`WriteVariant` 只写支持的 Variant 类型**。
6. **`LoadFromFile` 前检查文件存在**。
7. **`TDataWriter` 必须释放才会写入**。
8. **需要 MD5 校验时用 `EncodeTo`，不要用 `FastEncodeTo`**。
9. **嵌套 DFE 用 `WriteDataFrame` / `ReadDataFrame`**。
10. **多线程访问必须外部加锁**。
11. **遇到不确定清单里的场景，请查源码或问人**。

### 11.3 与 Z.Core 知识库的衔接

- 使用本单元前，请先读 Z.Core 知识库第 1、2、5 章（了解 `TCore_Object`、`TMS64`、`TBigList`）。
- 本单元的 `TDFE` 与 `Z.MemoryStream` 的 `TMS64` 紧密配合。
- 本单元的 JSON 互操作遵循 Z.Json 知识库的 P10 系列规则。

---

**本知识库的定位**：一份**准确的、有边界的、可操作的** `Z.DFE` 参考。它不假装能替代源码，但能让你在 90% 的场景下正确使用，并在剩下 10% 的场景下知道该停下来问人。