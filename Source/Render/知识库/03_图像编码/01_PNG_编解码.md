# 图像编码知识库 · PNG 编解码

> **覆盖**：`Z.MemoryRaster.PNG.pas` 的公开 API、`TPortableNetworkGraphic` / `TPortableNetworkMemoryRaster`、块（chunk）体系、过滤与 Adam7、编码器/解码器矩阵、颜色与 alpha 语义。
> **承诺**：给出“哪些格式能读、哪些能写、读出来是什么像素、写出去会丢什么”；照此可替换阅读 7,600 行 PNG 源码。
> **前置**：`02_光栅核心/01_MemoryRaster_类型与内存模型.md`（`TRColor` 是 BGRA 字节序）。

---

## 第 0 章 公开 API 只有四个函数

```pascal
TPNG_Output_Format = (pofGrayscale, pofRGB24, pofRGBA32);

function  IsPNG(const Stream: TCore_Stream): Boolean;
procedure LoadRasterFromPNG(Raster: TMRaster; Stream: TCore_Stream);
procedure SaveRasterToPNG(Raster: TMRaster; Stream: TCore_Stream);
procedure SaveRasterToPNGEx(Raster: TMRaster; Stream: TCore_Stream;
  OutputFormat: TPNG_Output_Format; CompressionLevel: Byte = 9);
```

| API | 行为 | 错误处理 |
|---|---|---|
| `IsPNG` | 读 8 字节签名判断 | 异常吞掉，返回 False |
| `LoadRasterFromPNG` | 解码到 `Raster` | **任何异常都吞掉，并 `Raster.Reset`** |
| `SaveRasterToPNG` | 自动选格式 | 异常吞掉，可能什么都没写 |
| `SaveRasterToPNGEx` | 强制格式 + 压缩级别 | **抛 `EPngError`**（nil/空图/级别非法） |

> 这是两套错误哲学：Load/Save 静默失败，Ex 抛异常。生产代码需要结果判断时，用 `Ex` 或自己检查流长度。

---

## 第 1 章 文件结构

```mermaid
flowchart TB
  SIG[8 字节签名<br/>89 50 4E 47 0D 0A 1A 0A] --> IHDR[IHDR 头]
  IHDR --> PLTE[PLTE 调色板 可选]
  PLTE --> tRNS[tRNS 透明 可选]
  tRNS --> IDAT[IDAT 压缩像素 1..n]
  IDAT --> IEND[IEND]
  IHDR -.-> ANX[辅助块<br/>gAMA/cHRM/sRGB/iCCP/sBIT/bKGD/hIST/sPLT/pHYs/sCAL/oFFs/pCAL/tEXt/zTXt/iTXt]
```

`TPortableNetworkGraphic` 把块分成：
- `FDataChunkList`：`IDAT` 数据块链表；
- `FAdditionalChunkList`：其余块；
- 强类型字段：`FImageHeader`、`FPaletteChunk`、`FGammaChunk`、`FTimeChunk`、`FSignificantBits`、`FPhysicalDimensions`、`FChromaChunk`、`FTransparencyChunk`、`FBackgroundChunk`。

### 1.1 IHDR 字段

| 字段 | 取值 | 说明 |
|---|---|---|
| `Width/Height` | >0 | 本项目未做上限检查 |
| `BitDepth` | 1/2/4/8/16 | 索引色只允许 1/2/4/8 |
| `ColorType` | 0/2/3/4/6 | 灰度/真彩/索引/灰度+alpha/真彩+alpha |
| `CompressionMethod` | 0 | 只能 0（deflate） |
| `FilterMethod` | 0 | 只能 0（自适应 5 种过滤） |
| `InterlaceMethod` | 0/1 | 0=非交错，1=Adam7 |

常量：
```pascal
ctGrayscale=0; ctTrueColor=2; ctIndexedColor=3; ctGrayscaleAlpha=4; ctTrueColorAlpha=6;
afmNone=0; afmSub=1; afmUp=2; afmAverage=3; afmPaeth=4;
imNone=0; imAdam7=1;
```

### 1.2 支持的辅助块

| 块 | 类 | 作用 |
|---|---|---|
| `gAMA` | `TChunkPngGamma` | gamma |
| `cHRM` | `TChunkPngPrimaryChromaticities` | 色度坐标 |
| `sRGB` | `TChunkPngStandardColorSpaceRGB` | 标准 RGB 空间 |
| `iCCP` | `TChunkPngEmbeddedIccProfile` | ICC 配置 |
| `sBIT` | `TChunkPngSignificantBits` | 有效位数 |
| `bKGD` | `TChunkPngBackgroundColor` | 背景色 |
| `hIST` | `TChunkPngImageHistogram` | 直方图 |
| `sPLT` | `TChunkPngSuggestedPalette` | 建议调色板 |
| `tRNS` | `TCustomPngTransparency` | 透明色/alpha 表 |
| `pHYs` | `TChunkPngPhysicalPixelDimensions` | 物理尺寸 |
| `sCAL` | `TChunkPngPhysicalScale` | 物理比例 |
| `oFFs` | `TChunkPngImageOffset` | 图像偏移 |
| `pCAL` | `TChunkPngPixelCalibrator` | 像素校准 |
| `tEXt` | `TChunkPngText` | 文本 |
| `zTXt` | `TChunkPngCompressedText` | 压缩文本 |
| `iTXt` | `TChunkPngInternationalText` | 国际化文本 |
| 未知 | `TChunkPngUnknown` | 原样保留 |

**CRC**：`CheckCRC` 只在 `DEBUG` 下定义；Release 构建**不校验 CRC**。

---

## 第 2 章 解码

### 2.1 分发矩阵

| ColorType | BitDepth | 非交错解码器 | Adam7 解码器 |
|---|---|---|---|
| 0 灰度 | 1 | `TPngNonInterlacedGrayscale1bitDecoder` | `TPngAdam7Grayscale1bitDecoder` |
| 0 | 2 | `...2bit` | `...2bit` |
| 0 | 4 | `...4bit` | `...4bit` |
| 0 | 8 | `...8bit` | `...8bit` |
| 0 | 16 | `...16bit` | `...16bit` |
| 2 真彩 | 8 | `TPngNonInterlacedTrueColor8bitDecoder` | `TPngAdam7TrueColor8bitDecoder` |
| 2 | 16 | `...16bit` | `...16bit` |
| 3 索引 | 1/2/4 | `TPngNonInterlacedPaletteDecoder` | `TPngAdam7Palette{1,2,4}bitDecoder` |
| 3 | 8 | `TPngNonInterlacedPalette8bitDecoder` | `TPngAdam7Palette8bitDecoder` |
| 4 灰度+A | 8 | `TPngNonInterlacedGrayscaleAlpha8bitDecoder` | `TPngAdam7GrayscaleAlpha8bitDecoder` |
| 4 | 16 | `...16bit` | `...16bit` |
| 6 真彩+A | 8 | `TPngNonInterlacedTrueColorAlpha8bitDecoder` | `TPngAdam7TrueColorAlpha8bitDecoder` |
| 6 | 16 | `...16bit` | `...16bit` |

**不支持**：`BitDepth=16` 的索引色、其它 color type、其它压缩/过滤/交错方法 → `EPngError`。

### 2.2 解码流程

```mermaid
flowchart TB
  A[读签名/IHDR] --> B[读 PLTE/tRNS/辅助块]
  B --> C[拼接 IDAT]
  C --> D[zlib 解压到 DataStream]
  D --> E[按 IHDR 选解码器]
  E --> F[逐行读 filter 字节 → 反过滤]
  F --> G[TransferData 写 BGRA]
  G --> H[BlendBlack 预乘]
```

- 解压后是“每行 1 字节 filter + 行数据”的原始扫描线。
- `DecodeFilterRow` 按 filter 0..4 分派；未知 filter 抛 `EPngError`。
- 非交错解码器每次读一行，回调 `RasterScanline` 拿到目标行指针。
- Adam7 分 7 遍（pass），每遍按 `CRowStart/CColumnStart/CRowIncrement/CColumnIncrement` 取子网格，再写入对应像素。
- 每行先读 1 字节 filter，再读 `BytesPerRow` 数据。

### 2.3 过滤公式（解码）

设 `bpp = PixelByteSize`（每像素字节数），`i` 从 1 开始：

| Filter | 公式 |
|---|---|
| 0 None | `raw[i]` |
| 1 Sub | `raw[i] + raw[i-bpp]` |
| 2 Up | `raw[i] + prev[i]` |
| 3 Average | `raw[i] + ((raw[i-bpp] + prev[i]) shr 1)`；首像素用 `prev[i] shr 1` |
| 4 Paeth | `raw[i] + Paeth(raw[i-bpp], prev[i], prev[i-bpp])` |

`Paeth(a,b,c)`：取 `a/b/c` 中与 `a+b-c` 最接近者；平局优先级 `a > b > c`。

### 2.4 采样与位深

| 类型 | 读法 |
|---|---|
| 灰度 1/2/4 | 查表 `CGrayScaleTable{1,2,4}Bit`，映射到 0/255 等间隔 |
| 灰度 8 | 直接字节 |
| 灰度 16 | **只取低字节** `Src^ and $FF`，高字节丢弃 |
| 真彩 8 | R/G/B 各一字节 |
| 真彩 16 | 各通道 **只取低字节** |
| 索引 1/2/4 | 位打包，高位在前；`BitIndex` 从 8 递减 |
| 索引 8 | 直接索引 |
| 灰度+A 8 | 灰度 + alpha |
| 灰度+A 16 | 两通道都只取低字节 |
| 真彩+A 8 | RGBA |
| 真彩+A 16 | 四通道都只取低字节 |

> **16 位精度损失**：不是“高字节截断”，而是 `and $FF` 取低字节。对 16 位 PNG，这等价于保留最低 8 位，视觉上可能明显跳变。

### 2.5 tRNS

- 索引色：`tRNS` 是 alpha 表，`FAlphaTable[index]`；没有 tRNS 时全 255。
- 灰度/真彩：`tRNS` 指定一个“透明色”，匹配的像素 alpha=0，其余 255。
- 真彩+A / 灰度+A：忽略 tRNS（alpha 已在像素里）。

### 2.6 Gamma

- 有 `gAMA` 时，`FMappingTable[i] = Round(Power(i/255, 1/gamma) * 255)`；
- 无 gamma 时映射表是恒等。
- 该映射在 `TransferData` 中对每个通道应用。
- **注意**：这是“解码时做 gamma 校正”，会改变像素值；不是只记录元数据。

### 2.7 重大语义：解码结果是预乘 alpha

`DrawToRaster` 最后一行：

```pascal
Raster.BlendBlack;
```

`BlendBlack → BlendColor(RColor(0,0,0))`，而 `BlendColor` 对每个像素：

```pascal
S.A := $FF - p^.A;
BlendMem(S.BGRA, p^.BGRA);   // 用黑色按 (1-A) 混合
p^.A := $FF - S.A;           // 恢复原 alpha
```

效果：
```
RGB' = RGB * A / 255
A'   = A
```

即 **PNG 解码后，RGB 被乘上了 alpha，得到预乘 alpha 像素**。`IsPremultiplied` 正是检查 `R/G/B <= A`，对这个结果是 True。

**后果**：
- 半透明像素的 RGB 变暗；
- 若再按“直通 alpha”的 `BlendMem` 绘制，会**二次乘 alpha**，边缘偏暗；
- `SaveRasterToPNG` 的编码器**原样写出** RGB，不做反预乘，所以“读入→写出”对半透明像素会变暗；外部查看器按 PNG 规范（直通 alpha）显示也会偏暗。

这是本项目 PNG 路径的**已知语义缺陷/设计不一致**，使用半透明 PNG 时必须显式反预乘：

```pascal
// 反预乘：RGB = RGB * 255 / A（A>0）
procedure Unpremultiply(<repos> TMRaster);
var i: Integer; p: PRColorEntry;
begin
  R.ReadyBits;
  p := @R.Bits^[0];
  for i := 0 to R.Width * R.Height - 1 do
  begin
    if p^.A > 0 then
    begin
      p^.R := Min(255, (p^.R * 255) div p^.A);
      p^.G := Min(255, (p^.G * 255) div p^.A);
      p^.B := Min(255, (p^.B * 255) div p^.A);
    end;
    Inc(p);
  end;
end;
```

---

## 第 3 章 编码

### 3.1 `SaveRasterToPNGEx`：强制三种输出

| OutputFormat | ColorType | BitDepth | 编码器 |
|---|---|---|---|
| `pofGrayscale` | 0 | 8 | `TPngNonInterlacedGrayscale8bitEncoder` |
| `pofRGB24` | 2 | 8 | `TPngNonInterlacedTrueColor8bitEncoder` |
| `pofRGBA32` | 6 | 8 | `TPngNonInterlacedTrueColorAlpha8bitEncoder` |

固定：
- `CompressionMethod=0`
- `FilterMethod=fmAdaptiveFilter`
- `InterlaceMethod=imNone`（**不写 Adam7**）
- `AdaptiveFilterMethods=[Sub,Up,Average,Paeth]`
- 清除 gamma/PLTE/tRNS/bKGD/sBIT/pHYs/cHRM/tIME 等辅助块
- `CompressionLevel` 必须 1..9，否则抛异常

### 3.2 `SaveRasterToPNG`：自动选格式

`AssignPropertiesFromRaster` 扫描全部像素：

```mermaid
flowchart TB
  A[初始化: gray=True, palette=True, alpha=False] --> B[逐像素]
  B --> C{有 A<255?}
  C -->|是| D[alpha=True]
  C -->|否| E[继续]
  D --> F{调色板颜色数 <=256?}
  F -->|是| G[palette 保持]
  F -->|否| H[palette=False]
  G --> I{所有像素 R=G=B?}
  I -->|是| J[gray=True]
  I -->|否| K[gray=False]
  H --> K
  J --> L[结束]
  K --> L
```

最终选择：

| 条件 | ColorType | BitDepth |
|---|---|---|
| gray 且 alpha | 4 灰度+A | 8 |
| gray 且无 alpha | **3 索引色**（不是 0 灰度） | 1/2/4/8 按调色板大小 |
| 非 gray 且 palette | 3 索引色 | 1/2/4/8 |
| 非 gray 非 palette 且 alpha | 6 真彩+A | 8 |
| 其余 | 2 真彩 | 8 |

**关键契约**：
- “灰度无 alpha”被写成 **索引色**，不是 `ctGrayscale`；这是实现选择，不是笔误。
- 调色板最多 256 色；超过就退化为真彩，**不做颜色量化**。
- 调色板 + alpha 会**禁用调色板**（注释明确 “temporary fix”），转为真彩+A 或灰度+A。
- alpha 只在存在 `A<255` 时启用；全不透明图不写 alpha。
- 不写 16 位、不写 Adam7、不写交错。

### 3.3 自适应过滤

`TCustomPngEncoder.EncodeFilterRow` 对每行尝试：
1. None（基线）
2. Sub
3. Up
4. Average
5. Paeth

用 `CalculateRowSum`（滤波后字节按 `SmallInt` 取绝对值求和）选最小者。

**细节怪癖**：基线 `BestSum` 用的是**原始无符号字节和**，而候选用**有符号绝对值**；两者量纲不完全一致，因此“None”不一定是公平基线。这是启发式，不保证最优压缩。

### 3.4 位打包（索引/灰度低位深）

- 索引 1/2/4 位：高位在前，`BitIndex` 从 8 开始递减；低位深一字节装多个像素。
- 索引 8 位：一字节一像素。
- 灰度 1/2/4 位编码器同理，值由 `RColor2Gray` 后量化到对应级。

### 3.5 写出 alpha 的真相

`TPngNonInterlacedTrueColorAlpha8bitEncoder.TransferData`：

```pascal
Dest^.R := Source^.R;
Dest^.G := Source^.G;
Dest^.B := Source^.B;
Dest^.A := Source^.A;
```

**完全原样写出，不做反预乘**。结合 §2.7：半透明图“读入→写出”会保留预乘后的暗 RGB，外部查看器显示偏暗。这是编码器与解码器之间的语义缺口。

---

## 第 4 章 使用范式

### 4.1 读

```pascal
var
  fs: TCore_FileStream;
  mr: TMRaster;
begin
  fs := TCore_FileStream.Create('in.png', fmOpenRead);
  try
    if IsPNG(fs) then
    begin
      mr := NewRaster;
      LoadRasterFromPNG(mr, fs);
      // 注意：mr 已是预乘 alpha
    end;
  finally
    DisposeObject(fs);
  end;
end;
```

### 4.2 写

```pascal
// 强制 RGBA32，压缩 9
SaveRasterToPNGEx(mr, outStream, pofRGBA32, 9);

// 自动选择（可能是索引色/灰度+A/真彩+A）
SaveRasterToPNG(mr, outStream);
```

### 4.3 保留辅助块

`TPortableNetworkGraphic` 可直接读写：
```pascal
png := TPortableNetworkMemoryRaster.Create;
png.LoadFromStream(stream);
png.Gamma := 2.2;
png.ModifiedTime := Now;
png.SaveToStream(outStream);
```
但公开的 `SaveRasterToPNGEx` 会清掉这些块；需要元数据时走类 API。

---

## 第 5 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| 用 `LoadRasterFromPNG` 后不检查是否为空 | 解码失败被静默吞掉，得到空图 | 检查 `Width/Height` 或自己捕获异常 |
| 期望 16 位 PNG 保留 16 位 | 只取低 8 位 | 需要 16 位就用原始数据/其它库 |
| 半透明 PNG 直接 `BlendMem` 绘制 | RGB 已预乘，二次乘 alpha，边缘偏暗 | 先 `Unpremultiply`，或按预乘管线绘制 |
| 半透明图读入再写出 | RGB 变暗，外部查看器偏暗 | 写出前反预乘 |
| 期望 `SaveRasterToPNG` 写灰度 `ctGrayscale` | 实际写索引色 | 用 `SaveRasterToPNGEx(pofGrayscale)` |
| 期望索引色保留 alpha | 调色板+alpha 被禁用 | 用真彩+A |
| 需要 Adam7 | 编码器永远写 `imNone` | 只能解码 Adam7，不能编码 |
| Release 构建依赖 CRC 校验 | CRC 不检查 | 自己校验或使用 DEBUG 构建 |
| `CompressionLevel=0` | `Ex` 抛异常 | 用 1..9 |
| 传入空图给 `Ex` | 抛 `EPngError` | 先判 `Width/Height` |
| 用 `TPortableNetworkGraphic.Width` 直接改 | 可能抛 “may not be specified directly” | 通过 `ImageHeader` 或重建 |

| 现象 | 根因 | 修正 |
|---|---|---|
| 透明区域变黑 | `BlendBlack` 把透明像素 RGB 压成 0 | 这是设计行为；需要保留 RGB 时绕过 `DrawToRaster` |
| 半透明边缘发黑 | 预乘 + 直通混合 | 反预乘或预乘混合 |
| 颜色数 >256 时文件变大 | 退化为真彩 | 先量化到 256 色 |
| 灰度图文件比预期大 | 写成索引色但调色板 256 项 | 用 `pofGrayscale` 强制灰度 |
| 读 16 位图颜色跳变 | 取低字节 | 换库或自行解析 |
| 文本块丢失 | `SaveRasterToPNGEx` 清辅助块 | 用类 API 保留 |

---

## 第 6 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `BlendBlack` 是否有意预乘 | `RasterClass.inc` + `PNG.pas` | 可能是历史兼容/显示优化，非规范 | 按“预乘”事实处理 |
| 编码器是否应反预乘 | `PNG.pas` | 代码没有，无法确定设计意图 | 外部互操作时手动反预乘 |
| `FMappingTable` 的 gamma 方向 | `BuildMappingTables` | `Power(i/255, 1/gamma)` 还是 `gamma` 需按 gAMA 定义核对 | 需要精确色彩时回查 |
| `TPngPalette.LimitTo` 是否被自动调用 | `PNG.pas` | 自动路径未见调用 | 视为不量化 |
| Adam7 的 pass 边界 | `DecodeToScanline` | 未逐行验证 7 遍的宽高计算 | 以标准 Adam7 为准 |
| CRC 在 Release 的行为 | `{$IFDEF CheckCRC}` | 确认不校验 | 需要完整性时自行校验 |

---

## 结语

- **一句话**：PNG 解码支持灰度/真彩/索引/带 alpha 的 1/2/4/8/16 位与 Adam7；编码只支持 8 位、非交错、三种强制格式或自动选择。
- **已纠正的常见幻觉**：
  - “解码得到直通 alpha” ❌（`BlendBlack` 预乘了 RGB）。
  - “写 PNG 会反预乘” ❌（原样写）。
  - “16 位会保留” ❌（只取低字节）。
  - “灰度图会写 ctGrayscale” ❌（自动路径写索引色）。
  - “支持 Adam7 编码” ❌（只解码）。
  - “CRC 总是校验” ❌（仅 DEBUG）。
- **给 AI 的使用规则**：
  1. 读 PNG 先判空。
  2. 半透明图先想清楚预乘。
  3. 要灰度用 `pofGrayscale`。
  4. 要 alpha 用 `pofRGBA32`。
  5. 需要元数据用类 API，不用 `Ex`。
