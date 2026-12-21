# 图像编码知识库 · JPEG 编解码

> **覆盖**：`Z.MemoryRaster.JPEG.pas` 门面、`TJpegImage` / `TJpegSaveOptions`、11 个 JPEG 单元的职责、颜色空间与变换矩阵、DCT/量化/Huffman、baseline/extended/progressive、缩放解码、tile 模式、元数据。
> **承诺**：给出默认参数、真实写出的 JPEG 类型、颜色变换、质量公式、已知错位路径；照此可替换阅读约 300KB 的 JPEG 家族源码。
> **前置**：`02_光栅核心/01_MemoryRaster_类型与内存模型.md`、`03_图像编码/01_PNG_编解码.md`。

---

## 第 0 章 单元地图

```mermaid
flowchart TB
  F[Z.MemoryRaster.JPEG<br/>TMemoryJpegRaster 门面]
  I[Image_LIB<br/>TJpegImage / TJpegSaveOptions]
  C[Coder<br/>Baseline/Extended/Progressive]
  D[DICT<br/>FDCT/IDCT]
  Q[Type_LIB<br/>类型/量化表/帧/扫描/块图]
  H[Huffman<br/>码表构建/优化]
  M[Marker<br/>SOF/SOS/DQT/DHT/DRI/APP/COM]
  B[BitStream<br/>熵编码位流]
  T[ColorTransforms<br/>颜色空间转换]
  L[Lossless<br/>无损 JPEG]
  P[MapIterator<br/>像素迭代器]
  F --> I
  I --> C
  C --> D
  C --> Q
  C --> H
  I --> M
  C --> B
  I --> T
  F --> P
  L -.独立功能.-> I
```

| 单元 | 职责 | 关键类型 |
|---|---|---|
| `Z.MemoryRaster.JPEG` | `TMRaster` 门面 | `TMemoryJpegRaster` |
| `...JPEG.Image_LIB` | 顶层图像/保存选项/标记解析 | `TJpegImage`、`TJpegSaveOptions` |
| `...JPEG.Coder` | MCU 编解码 | `TJpegBaselineCoder`、`TJpegExtendedCoder`、`TJpegProgressiveCoder` |
| `...JPEG.DICT` | 8×8 DCT | `TJpegFDCT`、`TJpegIDCT` |
| `...JPEG.Type_LIB` | 类型/量化/帧/扫描/块图/标记基类 | `TJpegInfo`、`TQuantizationTable` |
| `...JPEG.Huffman` | Huffman 表 | `THuffmanTable` |
| `...JPEG.Marker` | 标记读写 | `TSOFnMarker`、`TSOSMarker`、`TDQTMarker`、`TDHTMarker` |
| `...JPEG.BitStream` | 熵编码位流 | `TJpegBitStream` |
| `...JPEG.ColorTransforms` | 颜色空间转换 | `TColorTransform` 家族 |
| `...JPEG.Lossless` | 无损 JPEG（独立路径） | `TLosslessOperation` |
| `...JPEG.MapIterator` | 像素遍历 | `TMapIterator` |

---

## 第 1 章 公开门面 `TMemoryJpegRaster`

```pascal
TJpegPerformance = (jpBestQuality, jpBestSpeed);
TJpegScale = (jsFull, jsDiv2, jsDiv4, jsDiv8);
TJpegQuality = 1..100;

TMemoryJpegRaster = class(TCore_Object_Intermediate)
  constructor Create;
  procedure Assign(Source: TMemoryJpegRaster);
  procedure SetRaster(Source: PRGBArray; W, H: Integer); overload;  // 24 位
  procedure SetRaster(Source: TMRaster); overload;                  // 32 位
  procedure GetRaster(Dest: TMRaster);
  procedure LoadFromStream(Stream: TMS64);
  procedure LoadFromFile(const FileName_: string);
  procedure LoadTileBlock(var L,T,R,B: Integer);
  procedure SaveToStream(Stream: TMS64);
  procedure SaveToFile(const FileName_: string);
  property Performance: TJpegPerformance;
  property Scale: TJpegScale;
  property GrayScale: Boolean;
  property CompressionQuality: TJpegQuality;
  property UseTiledDrawing: Boolean;
  property Image: TJpegImage;
  property Version: string;
  property DataSize: Int64;
  property Width/Height: Integer;
end;
```

### 1.1 生命周期

- `Create` 内部建 `TJpegImage`，设置 `OnCreateMap`、`OnUpdate`，`DCTCodingMethod := dmFast`（注意：`TJpegImage` 自身默认是 `dmAccurate`，门面覆盖为快）。
- `SetRaster`：`Compress` → `SaveJpeg` → `Reload`，所以设置后内部已经是一张可解码的 JPEG。
- `GetRaster`：`LoadJpeg(Scale, True)` → `Dest.SetWorkMemory(True, FRaster)` → `DisposeObject(FRaster)`。**内存被移动给 Dest**，`FRaster` 置 nil。
- `SaveToStream/SaveToFile`：直接写内部 JPEG 字节，不会重新压缩。
- `Assign`：源 `SaveToStream` → 目标 `LoadFromStream`，是字节级复制。

### 1.2 默认值（实际生效）

| 项 | 默认 | 说明 |
|---|---|---|
| `TJpegImage.StoredCS` | `jcRGB` | 保存时按 **RGB**，不是 YCbCr |
| `TJpegImage.BitmapCS` | `jcRGB` | 输入像素按 RGB 解释 |
| `TJpegImage.DCTCodingMethod` | `dmAccurate` | 但门面构造改成 `dmFast` |
| `TJpegSaveOptions.Quality` | `80` | `cDefaultJpgCompressionQuality` |
| `OptimizeHuffmanTables` | `True` | 自定义 Huffman |
| `CodingMethod` | `emBaselineDCT` | 实际只写 SOF0 |
| `UseSubSampling` | `True`（字段） | 但 `AddMarkers` 会按颜色空间**覆盖** |
| `Scale` | `jsFull` | 1/1 |
| `Performance` | `jpBestQuality` | 门面未改 |

---

## 第 2 章 JPEG 文件结构与标记

```mermaid
flowchart TB
  SOI[SOI FFD8] --> APP0[APP0 JFIF]
  APP0 --> APP1[APP1 EXIF]
  APP1 --> APP2[APP2 ICC]
  APP2 --> APP13[APP13 IPTC]
  APP13 --> APP14[APP14 Adobe]
  APP14 --> DQT[DQT 量化表]
  DQT --> SOF[SOF0/1/2 帧头]
  SOF --> DHT[DHT Huffman]
  DHT --> DRI[DRI 重启间隔 可选]
  DRI --> SOS[SOS 扫描头]
  SOS --> ENT[熵编码数据]
  ENT --> EOI[EOI FFD9]
```

支持的标记：

| 标记 | 类 | 说明 |
|---|---|---|
| `SOI/EOI` | — | 文件边界 |
| `SOF0` | `TSOFnMarker` | baseline DCT |
| `SOF1` | `TSOFnMarker` | extended DCT |
| `SOF2` | `TSOFnMarker` | progressive DCT |
| `DQT` | `TDQTMarker` | 8/16 位量化表 |
| `DHT` | `TDHTMarker` | Huffman 表 |
| `DRI` | `TDRIMarker` | 重启间隔 |
| `SOS` | `TSOSMarker` | 扫描 |
| `RST0..RST7` | — | 重启标记 |
| `APP0` | `TJFIFMarker` | JFIF |
| `APP1` | `TEXIFMarker` | EXIF |
| `APP2` | `TICCProfileMarker` | ICC |
| `APP13` | `TIPTCMarker` | IPTC |
| `APP14` | `TAdobeApp14Marker` | Adobe 颜色变换 |
| `COM` | `TCOMMarker` | 注释 |
| `DNL` | — | 行数定义（容错） |
| 其它 APPn | `TAPPnMarker` | 原样保留 |

**编码只写 `SOF0`**：`AddMarkers` 固定 `TSOFnMarker.Create(Info, mkSOF0)`，`CodingMethod` 字段不参与写出。也就是说：
- 可以**解码** baseline/extended/progressive；
- **编码**永远是 baseline。

---

## 第 3 章 颜色空间

```pascal
TJpegColorSpace = (
  jcAutoDetect, jcGray, jcGrayA, jcRGB, jcRGBA,
  jcYCbCr, jcYCbCrA, jcCMYK, jcYCbCrK, jcYCCK,
  jcPhotoYCC, jcPhotoYCCA, jcITUCieLAB
);
```

### 3.1 解码：存储颜色 → 输出 BGRA

`GetColorTransformToBitmap` 的矩阵（`InternalCS` = 文件存储颜色，`OutputCS` = 目标）：

| Internal | → Gray | → RGB | → RGBA |
|---|---|---|---|
| `jcGray` | 直通 | `TTransformGrayToBGR` | `TTransformGrayToBGRA` |
| `jcGrayA` | — | `TTransformGrayAToBGR` | `TTransformGrayAToBGRA` |
| `jcRGB` | — | `TTransformInvertTriplet24bit`（交换 R/B） | `TTransformRGBToBGRA` |
| `jcRGBA` | — | `TTransformRGBAToBGR` | 直通 |
| `jcYCbCr`/`jcPhotoYCC` | `TTransformYCbCrToGray` | `TTransformYCbCrToBGR` | `TTransformYCbCrToBGRA` |
| `jcYCbCrA`/`jcPhotoYCCA` | — | `TTransformYCbCrAToBGR` | `TTransformYCbCrAToBGRA` |
| `jcYCbCrK` | — | `TTransformYCbCrKToBGR` | `TTransformYCbCrKToBGRA` |
| `jcCMYK` | — | `TTransformCMYKToBGR_Adobe` | `TTransformCMYKToBGRA_Adobe` |
| `jcYCCK` | — | `TTransformYCCKToBGR` | `TTransformYCCKToBGRA` |
| `jcITUCieLAB` | — | `TTransformITUCIELabToBGR` | `TTransformITUCIELabToBGRA` |

- `jcAutoDetect`：`DetectInternalColorSpace` 根据帧组件数、Adobe APP14、JFIF 推断。
- `TMemoryJpegRaster` 的目标固定 32 位 BGRA，所以 `ImageCreateMap` 建 `TMRaster` 并 `Clear(RColor(0,0,0,$FF))`，输出 alpha 通常为 255。
- 4 通道 CMYK/YCCK 走 32 位输出；第 4 通道是 K，不是 alpha。

### 3.2 编码：输入 → 存储颜色

`GetColorTransformFromBitmap` 的矩阵（`InternalCS` = 目标存储颜色，`Input` = 输入像素）：

| Internal | Input `jcRGB` | Input `jcRGBA` |
|---|---|---|
| `jcGray` | `TTransformBGRToGray` | `TTransformBGRAToGray` |
| `jcGrayA` | `TTransformBGRToGrayA` | `TTransformBGRAToGrayA` |
| `jcRGB` | `TTransformInvertTriplet24bit` | `TTransformRGBAToBGR` |
| `jcYCbCr`/`jcPhotoYCC` | `TTransformBGRToYCbCr` | `TTransformBGRAToYCbCr` |
| `jcYCbCrA` | — | `TTransformBGRAToYCbCrA` |
| `jcCMYK` | `TTransformBGRToCMYK` | `TTransformBGRAToCMYK` |

**通道数兜底**：先按 `FFrameCount` 设置 `TNullTransform{8,16,24,32}bit`，再用上表覆盖。若没有匹配项，`TransformClass` 可能为 nil/直通。

### 3.3 默认保存颜色是 RGB

`TJpegImage.FStoredCS` 默认 `jcRGB`，`FBitmapCS` 默认 `jcRGB`。因此：
- `TMemoryJpegRaster.SetRaster(TMRaster)` 默认把 32 位像素按 **RGB** 解释，选 `TTransformInvertTriplet24bit`；
- 写出 JPEG 的 3 个分量是 RGB（Adobe APP14 transform=0），不是 YCbCr；
- **没有子采样**（见 §5.2），文件通常比 YCbCr 4:2:0 大。

需要标准 YCbCr 子采样 JPEG 时，显式设置：
```pascal
jpeg.Image.StoredCS := jcYCbCr;   // 存储 YCbCr
jpeg.Image.BitmapCS := jcRGBA;    // 输入是 32 位 BGRA
```

---

## 第 4 章 编码流水线

```mermaid
flowchart TB
  A[Compress: 记录 W/H/像素格式] --> B[VerifyBitmapColorSpaceForSave]
  B --> C[AddMinimalMarkersForColorSpaceDetection]
  C --> D[AddMarkers: 帧/量化/Huffman/SOS]
  D --> E[GetColorTransformFromBitmap]
  E --> F[SamplesFromImage: 转列优先 + MCU 缓冲 + 子采样]
  F --> G[ForwardDCT: 8x8 FDCT + 量化]
  G --> H[SaveJpeg: 熵编码 + 标记写出]
  H --> I[Reload: 重新解析]
```

### 4.1 MCU 与子采样

- 8×8 块，`BlockStride` 可为 64/16/4/1（对应 full/div2/div4/div8）。
- `FHorzSamplingMax/FVertSamplingMax` 默认 2/2（4:2:0），仅当颜色空间是 YCbCr/YCCK/PhotoYCC 时启用。
- 亮度分量采样 2×2，色度 1×1；`McuRowFromBuffer` 对色度做 `XRepeat*YRepeat` 平均。
- `UseSubSampling=False` 时所有分量 1×1（4:4:4）。

**重要**：`TJpegSaveOptions.AddMarkers` 里：
```pascal
case Stored_ of
  jcYCbCr, jcYCbCrA, jcYCCK, jcPhotoYCC, jcPhotoYCCA: FUseSubSampling := True
  else FUseSubSampling := False;
end;
```
即 `UseSubSampling` 属性会被颜色空间覆盖；先设 `StoredCS` 才有效。

### 4.2 量化表与质量

标准表：`cStdLuminanceQuantTbl`、`cStdChrominanceQuantTbl`，按 `cJpegInverseZigZag8x8` 还原自然序。

质量映射（IJG 风格）：
```pascal
if Quality < 50 then QMul := 5000 div Quality
else QMul := 200 - Quality * 2;

Q[i] := (DefaultTable[i] * QMul + 50) div 100;
Q[i] := Clamp(Q[i], 1, 255);
```
- `Quality=80` → `QMul=40`，即标准表缩到 40%。
- 亮度表索引 0，色度表索引 1（有子采样时）。
- `TQuantizationPrecision` 支持 8/16 位表，但编码写 8 位。

### 4.3 DCT 与熵编码

- `TJpegFDCT.PerformFDCT`：8×8 前向 DCT + 量化，输出 `TCoefBlock`（64 个 `SmallInt`）。
- `TJpegIDCT.PerformIDCT`：反量化 + 8×8 反 DCT；`Method=dmFast` 用近似，`dmAccurate` 用精确。
- 系数按 zigzag 排列，DC 差分编码，AC 游程 + Huffman。
- `OptimizeHuffmanTables=True` 时根据实际直方图生成 DHT；否则用标准表。
- `RestartInterval` 由 DRI 标记给出；编码器不主动写 DRI（默认 0，即无重启）。
- 位流填充：`0xFF` 后插入 `0x00`（byte stuffing）。

### 4.4 渐进式

- 解码 `SOF2` 时用 `TJpegProgressiveCoder`。
- 一个文件可有多个 `SOS`；`LoadJpeg` 循环 `FCoder.Decode(Stream, Iteration)`，`Iteration` 递增，直到流结束。
- 每次扫描只更新部分系数（DC 首扫、AC 逐位细化）；`Finalize` 后统一 IDCT。
- 编码器不生成渐进式。

### 4.5 缩放解码

| Scale | 保留系数 | 输出尺寸 |
|---|---|---|
| `jsFull` | DC + AC 1..63 | `W×H` |
| `jsDiv2` | DC + AC 1..15 | `ceil(W/2)×ceil(H/2)` |
| `jsDiv4` | DC + AC 1..3 | `ceil(W/4)×ceil(H/4)` |
| `jsDiv8` | 仅 DC | `ceil(W/8)×ceil(H/8)` |

`BlockstrideForScale` 对应 64/16/4/1；`GetBitmapSize` 用 `sdGetDivisor` 计算输出尺寸。缩放解码省内存/CPU，但只适用于 DCT 编码，无损 JPEG 不支持。

### 4.6 Tile 模式

- `UseTiledDrawing=True` 且 `LoadOptions` 含 `loTileMode` 时，解码不一次性分配整图，而是按 256×256 块。
- `LoadTileBlock(L,T,R,B)` 加载覆盖指定区域的 MCU 块，并把四个变量**更新为 MCU 边界**。
- 仅 baseline 支持；渐进式/扩展式无效。

---

## 第 5 章 已知缺陷与高风险路径

### 5.1 `SetRaster(TMRaster)` 的 32 位错位

`TJpegImage.Compress`：
```pascal
FPixelFormat := sdBitCountToPixelFormat(Iterator_.BitCount); // 32
StoredCS_ := VerifyBitmapColorSpaceForSave;                  // jcRGB（默认）
GetColorTransformFromBitmap(TransformClass);                 // Input=jcRGB
```
默认 `FBitmapCS=jcRGB`，于是选中 `TTransformInvertTriplet24bit`，而该变换的 `SrcCellStride=3`、`DstCellStride=3`。输入却是 4 字节/像素的 BGRA：

- 每像素只前进 3 字节，第二像素起点错位到上一像素的 A 通道；
- 输出颜色错乱（蓝/绿/红通道轮转），且 alpha 被当作颜色读入。

**规避**：
```pascal
jpeg.Image.BitmapCS := jcRGBA;   // 选 TTransformRGBAToBGR（SrcCellStride=4）
jpeg.SetRaster(mr);
```
或使用 24 位 `PRGBArray` 重载（但该重载自身有 §5.2 的下标 bug）。

### 5.2 `SetRaster(PRGBArray)` 的空图判断错误

```pascal
if Height * Height = 0 then exit;
```
应为 `Width * Height`。`Height=0` 能挡住，`Width=0` 挡不住；宽 0 高非 0 时会继续走 `FImage.Compress`，得到 0 宽图。

### 5.3 `UseSubSampling` 被覆盖

`AddMarkers` 无条件按 `Stored_` 重设 `FUseSubSampling`，用户先设的值会被丢弃。要 4:4:4，必须选非 YCbCr 的 `StoredCS`（如 `jcRGB`）。

### 5.4 `CodingMethod` 不参与编码

`AddMarkers` 固定 `mkSOF0`。设 `emProgressiveDCT` 不会写出渐进式 JPEG。

### 5.5 `GetRaster` 后源对象为空

`Dest.SetWorkMemory(True, FRaster)` 接管内存，随后 `FRaster := nil`。再次 `GetRaster` 会重新 `LoadJpeg` 生成新 `FRaster`，但 `Dest` 之前拿到的像素仍有效（独立所有权）。不要释放 `Dest` 后再用 `jpeg` 的内部指针。

### 5.6 错误处理

- `TJpegImage` 通过 `DoDebugOut` 发 `wsInfo/wsHint/wsWarn/wsFail`，不总是抛异常。
- 截断流：`HandleEndOfStreamError`、`HandleHitMarkerError` 可能仅警告并继续，得到部分图像。
- `TMemoryJpegRaster.LoadFromStream` 不检查返回值；需要严格校验时检查 `Width/Height`。

---

## 第 6 章 使用范式

### 6.1 读 JPEG 到 TMRaster

```pascal
var
  jpeg: TMemoryJpegRaster;
  mr: TMRaster;
begin
  jpeg := TMemoryJpegRaster.Create;
  try
    jpeg.LoadFromFile('in.jpg');
    jpeg.Scale := jsFull;          // 或 jsDiv2 快速预览
    mr := NewRaster;
    jpeg.GetRaster(mr);            // mr 接管像素
    // ... 使用 mr ...
    DisposeObject(mr);
  finally
    DisposeObject(jpeg);
  end;
end;
```

### 6.2 写 JPEG（推荐显式颜色空间）

```pascal
jpeg := TMemoryJpegRaster.Create;
jpeg.CompressionQuality := 85;
jpeg.Image.StoredCS := jcYCbCr;    // 标准 JPEG
jpeg.Image.BitmapCS := jcRGBA;     // 输入 32 位 BGRA
jpeg.SetRaster(mr);                // 压缩 + 重载
jpeg.SaveToFile('out.jpg');
```

### 6.3 只读元数据

```pascal
jpeg.LoadFromFile('in.jpg');
ShowMessage(jpeg.Image.ExifInfo.Make);
ShowMessage(jpeg.Image.JfifInfo.Version);
```

---

## 第 7 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| `SetRaster(TMRaster)` 不设 `BitmapCS` | 32 位按 3 字节读，颜色错乱 | `Image.BitmapCS := jcRGBA` |
| 期望默认写 YCbCr 4:2:0 | 默认 `StoredCS=jcRGB`，无子采样 | 设 `StoredCS := jcYCbCr` |
| 先设 `UseSubSampling=False` 再设 YCbCr | 被 `AddMarkers` 覆盖为 True | 用 `jcRGB` 或改代码 |
| 设 `CodingMethod=emProgressiveDCT` | 仍写 SOF0 | 编码器不支持渐进式 |
| `Quality=0` | 被钳到 1 | 用 1..100 |
| `Quality=100` | `QMul=0`，所有量化变 1 | 文件巨大，属正常 |
| 用 `jsDiv8` 读无损 JPEG | 无损路径不支持缩放 | 用 `jsFull` |
| `UseTiledDrawing=True` 读渐进式 | 无效，仍整图解码 | 只用 baseline tile |
| 依赖截断 JPEG 抛异常 | 可能只警告并返回部分图 | 检查尺寸/像素 |
| `Assign` 后期望共享像素 | 字节级复制，彼此独立 | 需要共享就传指针/句柄 |

| 现象 | 根因 | 修正 |
|---|---|---|
| 保存的图偏红/偏蓝 | RGB/BGR 通道交换 | 设 `BitmapCS=jcRGBA` 或 `StoredCS=jcRGB` |
| 文件比同质量 YCbCr 大 | 4:4:4 RGB | 设 `StoredCS=jcYCbCr` |
| 解码图发绿 | YCbCr 当 RGB 解释 | 用 `jcAutoDetect` 或正确 `StoredCS` |
| 边缘块异常 | MCU 边界/缓冲填充 | 保证尺寸或接受边缘块 |
| 渐进式图只显示一部分 | 多扫描未跑完 | 让 `LoadJpeg` 跑完所有 SOS |
| CMYK 图颜色怪 | 未选 Adobe 变换 | 用 `jcCMYK` + `TTransformCMYKToBGR_Adobe` |

---

## 第 8 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `SetRaster(TMRaster)` 是否真的错位 | `Compress` + `TTransformInvertTriplet24bit` | 未跑实测；代码路径明确指向 3 字节 | 视为高风险，显式 `BitmapCS=jcRGBA` |
| MCU 边缘填充策略 | `SamplesFromImage` / `McuRowFromBuffer` | 越界行是零、旧数据还是复制，未逐行确认 | 需要精确边缘时实测 |
| `AddMinimalMarkersForColorSpaceDetection` 具体写哪些 APP | `Image_LIB` | 未逐行读 | 需要元数据兼容时回查 |
| `DetectInternalColorSpace` 的优先级 | `Image_LIB` | 组件数/Adobe/JFIF 的判定顺序未展开 | 回查 |
| 16 位量化表编码 | `DQT` | 编码器是否写 16 位未确认 | 视为只写 8 位 |
| 无损 JPEG 与门面的关系 | `Lossless.pas` | `TLosslessOperation` 独立，是否被 `TMemoryJpegRaster` 使用未确认 | 需要无损时单独读 |

---

## 结语

- **一句话**：这是一个完整的 baseline/extended/progressive JPEG 解码器 + baseline 编码器，颜色空间覆盖 Gray/RGB/YCbCr/CMYK/YCCK/PhotoYCC/CieLAB。
- **已纠正的常见幻觉**：
  - “默认写 YCbCr 4:2:0” ❌（默认 RGB 4:4:4）。
  - “`UseSubSampling` 可控” ❌（被颜色空间覆盖）。
  - “`CodingMethod` 可控输出” ❌（永远 SOF0）。
  - “`SetRaster(TMRaster)` 直接可用” ❌（默认 3 字节变换错位）。
  - “JPEG 有 alpha” ❌（输出 alpha 通常 255，CMYK 第 4 通道是 K）。
  - “渐进式只解第一帧” ❌（循环所有 SOS）。
- **给 AI 的使用规则**：
  1. 写 JPEG 先定 `StoredCS`。
  2. 传 32 位图先设 `BitmapCS=jcRGBA`。
  3. 预览用 `Scale=jsDiv8/4/2`。
  4. 要渐进式只能解码，不能编码。
  5. 读元数据用 `Image.Markers/ExifInfo/JfifInfo`。
