# MemoryRaster 知识库 · 字体栅格与文档文本检测

> **覆盖**：`TFontRaster`（字形图集 + 文本排版 + 文本绘制）、`TFontRasterPool`、`TFontRaster.BuildTextRaster`（多字体随机排版）、`Z.MemoryRaster.DocumentTextDetector`（文档行/词检测）。
> **承诺**：给出字形存储格式、alpha 采样公式、排版度量、旋转绘制管线、检测流水线与参数默认值；照此可替换阅读 `Z.MemoryRaster.Font.inc` 与 `Z.MemoryRaster.DocumentTextDetector.pas`。
> **前置**：`01_MemoryRaster_类型与内存模型.md`、`02_MemoryRaster_绘制与采样.md`。

---

## 第 0 章 两套东西，不要混

```mermaid
flowchart LR
  F[TFontRaster<br/>字形图集 + 排版/绘制]
  D[DocumentTextDetector<br/>从图片里找行/词]
  F -->|渲染文字| R[TMRaster]
  D -->|检测结果| L[TLineDataList]
  L -->|每行/每词| C[TMRaster 裁剪图]
```

- `TFontRaster` 是**渲染侧**：你给它字符，它给你像素。
- `DocumentTextDetector` 是**分析侧**：你给它图片，它给你“哪一行、哪个词”的框和裁剪图。
- 两者都依赖 `TMRaster`，但互不调用。

---

## 第 1 章 `TFontRaster`：字形图集

### 1.1 存储模型

```pascal
TFontCharDefine = packed record
  Activted: Boolean;   // 该字符是否有效
  X, Y: Word;          // 在共享图集中的位置
  W, H: Byte;          // 字形宽高（最大 255）
end;

TFontTable = array[0..MaxInt div SizeOf(TFontCharDefine)-1] of TFontCharDefine;
```

- `FFontTable`：`$10000` 项（`C_MAXWORD=$FFFF`），按 `Word(c)` 直接索引，O(1)。
- `FBitRaster`：**8 位灰度图集**，尺寸 `FWidth×FHeight`，每字节一个 alpha（0..255）。
- `FFragRaster`：`TMR_Array`，每个字符一份原始 `TMRaster`（仅构建期使用）。
- `FCharacterBoundBoxCache`：每字符的可见像素包围盒缓存（带 `TCritical`）。
- 共享构造 `TFontRaster.Create(ShareFont)`：`FOnlyInstance=False`，**只读共享** `FFontTable/FBitRaster`，析构不释放；`Assign` 才是深拷贝。

### 1.2 构建流程 `Build(fontInfo, fontSize, status)`

```mermaid
flowchart TB
  A[收集 FFragRaster 中非空字形] --> B[按 MD5 去重]
  B --> C[TRectPacking 动态打包<br/>Margins=4]
  C --> D[分配 FBitRaster<br/>FWidth×FHeight，清零]
  D --> E[逐字形写入灰度<br/>RColor2Gray]
  E --> F[合并重复字符的 FontCharDefine]
```

契约：
- 去重键是整张字形位图的 MD5；相同字形只占一份图集空间，多个字符共享同一 `FontCharDefine`。
- `RectPacking.Margins=4`：字形之间留 4 像素，避免双线性采样串色。
- `RColor2Gray`：把彩色字形转灰度；字形位图应当已是“白字黑底”，灰度值即 alpha。
- `W/H` 是 `Byte`，单个字形不能超过 255×255；超限会截断/打包失败。
- `FontSize` 只是**元数据**，不参与图集缩放；绘制时的 `siz` 才决定最终大小。

### 1.3 查询

| 方法 | 契约 |
|---|---|
| `ValidChar(c)` | `FFontTable[Word(c)].Activted` |
| `GetBox(c)` | 图集矩形 `Rect(X,Y,X+W,Y+H)`；无效字符返回全 0 |
| `CharSize(c)` | `(W,H)` |
| `ComputeBoundBox(c)` | 在图集内扫描 `>=50` 的像素，得到**可见像素**包围盒（外扩 2 像素），带缓存 |
| `IsVisibled(c)` | `ComputeBoundBox` 面积 > 0 |
| `TextSize(s, charVec2List)` | 见 §1.4 |
| `TextWidth/TextHeight` | `Round(TextSize)` |

`ComputeBoundBox` 的阈值是 **50**（不是 0），因此极淡的抗锯齿边缘不算可见。

### 1.4 排版度量 `TextSize`

逐字符累加，规则写死：

| 输入 | 行为 |
|---|---|
| 普通字符 | `x := x + W + X_Spacing`；`Result.X := Max(Result.X, x)` |
| `#10` (LF) | 换行：`x := 0`；`y := y + 当前行最大 H + 1 + Y_Spacing`；行高重置 |
| `#9` (Tab) | `x := x + (space.W + 1 + X_Spacing) * 2`（两个空格） |
| `#13` (CR) | 跳过 |
| 无效字符 | 跳过（不占宽度） |

- 返回高度 = 最后一行最大 H + 1 + Y_Spacing。
- `X_Spacing/Y_Spacing` 是 public 字段，默认 0；直接改字段即可调整字距/行距。
- `charVec2List` 返回每个**有效非控制字符**的中心点，用于后续旋转定位；控制字符不产生点。
- 注意：`TextSize` 的宽度按“最宽行”算，不是所有行宽度之和。

### 1.5 绘制管线

```mermaid
flowchart TB
  T[Text] --> TS[TextSize 得到排版尺寸]
  TS --> WP[TDeflectionPolygon<br/>按 Axis 方向排布每个字中心]
  WP --> R4[每字目标 TV2Rect4<br/>按 Angle 旋转、Scale 缩放]
  R4 --> VM[TRasterVertex.DrawRect]
  VM --> CB[font_raster_ComputeBlend_]
  CB --> OUT[写入 Dst]
```

**关键实现**：
- 创建临时 `TMRaster`，`SetWorkMemory(nil, FWidth, FHeight)`，即一个**不拥有内存的图集视图**。
- 临时替换 `Dst.Vertex` 的三个回调：`ComputeNearest`、`ComputeLinear`、`ComputeBlend`，绘制完恢复。
- 每个字形调用一次 `DrawRect(源矩形, 目标四边形, tmp, bilinear, alpha)`。
- `Draw(Dst, dstVec, dstColor, ...)` 的 `dstVec` 是**文本块左上角基线锚点**，不是第一个字的中心；内部按 `Axis` 方向排布。
- `Scale` 是相对图集像素的倍率；`BuildText` 用 `siz / FontSize` 作为 Scale。

### 1.6 alpha 采样公式

`font_raster_ComputeNearest_`：
```
alpha = FBitRaster[clamp(trunc(u*W),0,W-1) + clamp(trunc(v*H),0,H-1)*W]
返回值 = RColor(0,0,0,alpha)
```

`font_raster_ComputeLinear_`：
```
g = 双线性(c1..c4)/255
alpha = round(g*255)
返回值 = RColor(0,0,0,alpha)
```

`font_raster_ComputeBlend_`：
```
c.BGRA := DestColor;      // 文本颜色
c.A    := f.A;            // 用字形 alpha 覆盖文本颜色的 alpha
Vertex_ComputeBlend(Sender, c.BGRA, M, b);
```

**结论**：
- **文本颜色的 A 通道被忽略**，最终透明度 = 字形灰度 × `alpha` 参数（由 `Vertex_ComputeBlend` 处理 `M`）。
- 字形边缘靠双线性得到抗锯齿；`LockSamplerCoord=True` 时超出 `[0,1]` 直接返回透明黑，防止图集串字。
- 图集 `Margins=4` 是双线性不串色的前提。

### 1.7 文本产出 API

| 方法 | 语义 |
|---|---|
| `DrawText(..., X, Y, ...)` | 逐字符推进绘制（内部对每个字符调用 `Draw`），`X/Y` 是起点 |
| `DrawText(..., var DrawCoordinate)` | 同上，额外返回每字目标四边形 |
| `BuildText(...)` | 新建 `TMRaster`，按 `TextSize × siz/FontSize` 算包围盒，再 `DrawText` |
| `BuildText(Edge, ...)` | 同上，四周留 `Edge` 像素边距 |
| `BuildEffectText(Edge, ...)` | 留边距的文本图（效果由调用方后处理） |
| `BuildEffectText_Edge(...)` | 先生成文本，再用 `FillNoneBGColorAlphaBorder` 加描边 |
| `ComputeDrawCoordinate(...)` | 只算坐标不绘制，返回每字 `DrawCoordinate` 与 `BoundBoxCoordinate` |
| `ComputeTextSize(...)` | 文本块尺寸（含旋转后的包围盒） |
| `ComputeTextConvexHull(...)` | 文本块凸包 |
| `BuildTextRaster(...)` | 多字体/多行随机排版，返回整张图和每段文本的 `TFontTextInfo` |

**`BuildText` 的尺寸契约**：
```pascal
r2 := TV2R4.Init(RectV2(0,0,TextSize), Vec2Mul(TextSize, RotateVec), Angle)
              .Mul(siz / FontSize).BoundRect();
```
- `siz` 是目标字号（像素），`FontSize` 是构建字号；比例必须非 0。
- `RotateVec` 是排布方向（通常 `(1,0)` 横排、`(0,1)` 竖排）。
- 返回图尺寸是旋转后的**轴对齐包围盒**，因此旋转文本四周会有透明边。

### 1.8 `TFontRasterPool`

```pascal
TFontRasterPool = class(TCritical_String_Big_Hash_Pair_Pool<TFontRaster>)
  AutoFree: Boolean;
  function Get_Font_List(Key_Filter: SystemString): TFontRasterList;
end;
```

- 键是字符串（通常 `"字体名_字号"`），值是 `TFontRaster`。
- `AutoFree=True` 时 `DoFree` 会释放字体；`False` 时只移除不释放（适合共享系统字体）。
- `Get_Font_List` 用 `umlMultipleMatch` 做通配过滤，返回的列表**不拥有**字体。
- `TMRaster.Font` 是懒加载：首次访问 `OpenFont` 会 `TFontRaster.Create(Wait_SystemFont_Init)`，即**共享系统字体**；`CloseFont` 只释放这个共享包装，不释放系统字体本身。

### 1.9 序列化

- `SaveToStream/LoadFromStream`：先 `CompressStream` 压缩，再写 `FontSize`、`Width/Height`、`FFontTable`、`FBitRaster`。
- `SaveToFile/LoadFromFile`：`.zFont` 文件。
- `BuildRaster(partitionLine)`：把图集转成彩色图；`partitionLine=True` 时给每个字符画红色边框（调试用）。
- `BuildMorphomatics`：**注意**它写入的是 `$FF / gray`（反比），不是 `gray/$FF`；除非你明确需要这个反比场，否则不要拿它当普通灰度图。

---

## 第 2 章 `DocumentTextDetector`：文档文本检测

### 2.1 入口

```pascal
function DocumentTextDetector(InputRaster: TMRaster; const opt: PTextDetectorOptions): TLineDataList;
function DocumentTextDetector(InputRaster: TMRaster): TLineDataList;
function DocumentTextDetector(InputRaster: TMRaster; WordDetectionEnabled: Boolean): TLineDataList;
```

- 返回 `TLineDataList`，调用方拥有，需 `DisposeObject`。
- 输入为空（`InputRaster.Empty`）返回 `nil`。
- 内部 `InputRaster.clone`，不修改原图。

### 2.2 输出结构

```pascal
TLineData = record
  CalibrateLineBoundBox: TRectV2;   // 校正图坐标中的行框
  CalibrateLineAngle: TGeoFloat;    // 该行的残余旋转角（度）
  DocumentLineBox: TV2R4;           // 原图坐标中的行四边形
  LineRaster: TMRaster;             // 行裁剪图（原图校正后）
  LineCalibrateRaster: TMRaster;    // 行校正图（去旋转）
  WordList: TWordDataList;          // 词列表
end;

TWordData = record
  CalibrateWordBox: TRectV2;        // 行校正图坐标中的词框
  DocumentWordBox: TV2R4;           // 原图坐标中的词四边形
  WordRaster: TMRaster;             // 词裁剪图
  L, R: PWordData;                  // 左右邻词（当前实现只置 nil）
end;
```

- `TLineDataList.DocumentCalibrateRaster`：整页校正图（克隆）。
- `DocumentCalibrateV2Rect4`：校正变换的四边形。
- `DocumentCalibrateAngle`：整页旋转角（度）。
- `DocumentCalibrateRectV2`：校正图边界。
- 所有 `LineRaster/LineCalibrateRaster/WordRaster/DocumentCalibrateRaster` 由容器析构时释放。

### 2.3 参数默认值（`TTextDetectorOptions.Init`）

| 组 | 参数 | 默认 |
|---|---|---|
| 归一化 | `FitScaleWidth/FitScaleHeight` | 1280 / 1280 |
| 行 | `LineSIGMA` | 1.5 |
| 行 | `LineSigmaGaussianKernelFactor` | 3 |
| 行 | `LineDilatationConvX/Y` | 2 / 2 |
| 行 | `LineHoughLineDilatationConvX/Y` | 21 / 2 |
| 行 | `LineHoughLineMaxAngle` | 45（度） |
| 行 | `LineHoughLineAlphaStep` | 0.1 |
| 行 | `LineHoughLineBestLinesCount` | 50 |
| 行 | `LineFinalClosingConvX/Y` | 2 / 2 |
| 行 | `LineFinalDilatationConvX/Y` | 11 / 2 |
| 行 | `LineSegmentationWidthSuppression` | 10（像素） |
| 行 | `LineSegmentationHeightSuppression` | 10（像素） |
| 行 | `LineSortFactorY/X` | 10 / 1（排序容差） |
| 词 | `WordDetectionEnabled` | True |
| 词 | `WordSIGMA` | 1.5 |
| 词 | `WordSigmaGaussianKernelFactor` | 3 |
| 词 | `WordClosingConvX/Y` | 2 / 2 |
| 词 | `WordHoughLineDilatationConvX/Y` | 10 / 3 |
| 词 | `WordHoughLineMaxAngle` | 5（度） |
| 词 | `WordHoughLineAlphaStep` | 0.1 |
| 词 | `WordHoughLineBestLinesCount` | 20 |
| 词 | `WordFinalDilatationConvX/Y` | 2 / 5 |
| 词 | `WordSegmentationMinWidth/MinHeight` | 5 / 5 |
| 词 | `WordSegmentationHitSum` | 25 |

> `TTextDetectorOptions` 是 `packed record`，`Init` 必须显式调用；C 侧传指针时注意生命周期。

### 2.4 行检测流水线

```mermaid
flowchart TB
  A[clone + FitScale 1280] --> B[YIQ-Y]
  B --> C[SigmaGaussian 1.5]
  C --> D[Laplace]
  D --> E[Dilatation 2x2]
  E --> F[Binarization_OTSU]
  F --> G[Dilatation 21x2]
  G --> H[Hough 直线]
  H --> I[角度 = -AVG]
  I --> J[旋转投影到校正图]
  J --> K[YIQ-Y → Sigma → Laplace → Closing 2x2 → OTSU → Dilatation 11x2]
  K --> L[连通域分割]
  L --> M[每个 pool 的框]
  M --> N[宽>10 且 高>10]
  N --> O[投影回原图并裁剪]
  O --> P[按 Y 再 X 排序]
```

细节：
- Hough 只在**缩小后**的图上做，角度是度（`NormalizeDegAngle`）。
- `Dilatation 21×2` 是横向长条核，把一行字连成一条；`Dilatation 11×2` 同理。
- 行框先在校正图坐标系，再用 `RectProjection` 投到原图校正图，最后乘以变换得到 `DocumentLineBox`。
- `LineSegmentationWidthSuppression/HeightSuppression` 是**硬阈值**，小行会被丢弃。

### 2.5 词检测流水线（每行）

```mermaid
flowchart TB
  A[LineRaster FitScale 1280] --> B[YIQ-Y → Sigma → Laplace → Closing 2x2]
  B --> C[Binarization_OTSU]
  C --> D[clone → Dilatation 10x3 → Hough → 行残余角]
  D --> E[Dilatation 2x5]
  E --> F[投影到行校正二值图]
  F --> G[逐列投影 LineHitSum]
  G --> H[找连续非零列段 = 候选词]
  H --> I[每段内找上下边界]
  I --> J[宽>5 且 高>5 且 命中>25]
  J --> K[缩放回行坐标 + 裁剪 WordRaster]
```

- 词切分本质是**垂直投影的零间隙分割**：列投影为 0 处断词。
- `WordFinalDilatation 2×5` 是纵向膨胀，让同一词的上下笔画连通。
- `WordSegmentationHitSum=25` 过滤噪声小框。
- 每个词还会算 `CalibrateLineAngle`（行残余旋转角），用于后续把词框转回原图。

### 2.6 坐标重建

检测完成后统一回填：
```
DocumentLineBox := Projection(原图矩形, 原图矩形, DocumentCalibrateAngle, 0)
DocumentWordBox := Projection(行矩形, 校正行框, -CalibrateLineAngle) ...
```
- 得到的都是 `TV2R4`（旋转四边形），不是 `TRect`。
- 需要轴对齐框时，用 `TV2R4.BoundRect`。
- 行按 `CalibrateLineBoundBox[0,1]`（Y）排序，容差 `LineSortFactorY=10`；Y 相近再按 X 排。

### 2.7 已知缺陷（必须记录）

| 位置 | 问题 | 影响 | 规避 |
|---|---|---|---|
| `DocumentTextDetector(InputRaster, WordDetectionEnabled)` | **只赋值 `WordDetectionEnabled`，没有 `opt.Init`** | 其它参数全为 0：`FitScale=0×0`、`LineSIGMA=0`、核尺寸 0、Hough 参数 0 → 结果不可用/异常 | 用单参重载，或自己 `Init` 后传 `@opt` |
| `DocumentRotationDetected_AVG` | `SumAngles / length(BestLines)` 未判空 | 空白图/无直线时除零 → NaN/异常 | 检测前保证有内容，或包一层判空 |
| 行/词检测并行 | `DelphiParallelFor` 每个 `WordDetection` 独立写自己的 `PLineData` | 本身安全；但共享 `LineRaster` 只读 | 不要在这些回调里改共享对象 |
| `TTextDetectorOptions` 是 packed record | 字段对齐紧凑 | 与 C 交互时布局可能与默认对齐不同 | 固定编译器/显式序列化 |
| `WordDetection` 返回值被忽略 | 只靠 `WordList.Count` 判空 | 失败与“没词”不可区分 | 检查 `WordList.Count` 即可 |

### 2.8 使用范式

```pascal
var
  lines: TLineDataList;
  opt: TTextDetectorOptions;
  i, j: Integer;
begin
  opt.Init;
  opt.WordDetectionEnabled := True;
  lines := DocumentTextDetector(src, @opt);
  try
    for i := 0 to lines.Count - 1 do
      begin
        // lines[i]^.LineRaster：整行图
        // lines[i]^.DocumentLineBox：原图四边形
        for j := 0 to lines[i]^.WordList.Count - 1 do
          begin
            // lines[i]^.WordList[j]^.WordRaster：词图
            // lines[i]^.WordList[j]^.DocumentWordBox：原图四边形
          end;
      end;
  finally
    DisposeObject(lines);
  end;
end;
```

---

## 第 3 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| `TFontRaster.Create` 后直接 `Draw`，未 `Build` | 图集为空，什么都不画 | 先 `Add` 字形再 `Build` |
| 字形超过 255×255 | `W/H` 是 Byte，溢出/打包失败 | 构建前缩放到 <=255 |
| 用 `BuildMorphomatics` 当普通灰度 | 得到 `255/gray` 反比场 | 要灰度用 `BuildRaster` |
| 文本颜色 A=0 期望透明 | A 被字形 alpha 覆盖，仍会画 | 用 `alpha` 参数控制整体透明度 |
| `siz=0` 调 `BuildText` | `siz/FontSize=0`，尺寸 0 | 保证 `siz>0` |
| 旋转文本后期望无透明边 | 返回的是轴对齐包围盒 | 用 `BoundBoxCoordinate` 或裁透明边 |
| 调 `DocumentTextDetector(src, True)` | 参数未初始化，结果异常 | 用单参重载或 `opt.Init` |
| 对空白图调检测 | Hough 平均角除零 | 先判空/判内容 |
| 释放 `TLineDataList` 后继续用 `LineRaster` | 悬空指针 | 容器析构会释放所有子图 |
| 多线程同时 `Build` 同一 `TFontRaster` | `FFontTable/FBitRaster` 竞争 | 构建期单线程，之后只读共享 |

| 现象 | 根因 | 修正 |
|---|---|---|
| 文字边缘有黑边 | 图集边界双线性采到邻居 | 保持 `Margins>=4`；`LockSamplerCoord=True` |
| 字距过大/过小 | `X_Spacing` 非 0 | 设 `X_Spacing=0` 或按需调 |
| 换行高度不对 | `Y_Spacing` 参与行高 | 设 `Y_Spacing=0`；行高=最大 H+1 |
| Tab 宽度异常 | Tab=两个空格宽 | 需要 4 空格时改 `#9` 处理或替换为空格 |
| 检测不到小字 | 1280 归一化后字太小 | 提高 `FitScaleWidth/Height` 或降 `MinWidth` |
| 行被切成多段 | 行内间隙大于 21 核 | 增大 `LineHoughLineDilatationConvX` |
| 词粘连 | 字间距太小/膨胀过度 | 降 `WordFinalDilatationConvX` |
| 旋转文本行框倾斜 | 残余角未补偿 | 用 `CalibrateLineAngle` 反向旋转 |

---

## 第 4 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `RColor2Gray` 的权重 | `Z.MemoryRaster` | 未逐行确认是 BT.601 还是平均值 | 需要精确灰度时回查 |
| `Build` 的 `Status_` 输出 | `Font.inc` | 只是 `DoStatus` 日志，不影响结果 | 可忽略 |
| `BuildTextRaster` 的随机布局细节 | `Font.inc` | 多字体选择、边距、物理框算法未逐行读 | 需要排版级复现时回查 |
| 文本颜色的 A 是否完全忽略 | `font_raster_ComputeBlend_` | 代码显式覆盖 `c.A := f.A`，但 `Vertex_ComputeBlend` 可能再乘 `M.A` | 视为“字形 alpha 主导” |
| `DocumentRotationDetected_AVG` 空数组行为 | `API.inc` | 取决于浮点异常开关 | 视为危险，先判空 |
| `TTextDetectorOptions` 的 C 布局 | packed record | 编译器差异 | 固定工具链 |

---

## 结语

- **一句话**：`TFontRaster` 是“灰度字形图集 + 逐字四边形绘制”，`DocumentTextDetector` 是“缩放 → 行膨胀 → Hough 纠偏 → 连通域 → 垂直投影切词”。
- **已纠正的常见幻觉**：
  - “字形是 1 位位图” ❌（8 位灰度 alpha）。
  - “文本颜色的 alpha 生效” ❌（被字形灰度覆盖）。
  - “`FontSize` 决定绘制大小” ❌（`siz` 才决定）。
  - “`BuildMorphomatics` 是灰度图” ❌（是 255/gray 反比）。
  - “检测器直接返回矩形” ❌（返回旋转四边形 `TV2R4`）。
  - “`DocumentTextDetector(src, True)` 是安全重载” ❌（参数未初始化）。
- **给 AI 的使用规则**：
  1. 先 `Build` 再 `Draw`。
  2. 先设 `siz` 再算尺寸。
  3. 先判空再检测。
  4. 先 `Init` 再传 options。
  5. 容器负责释放子图，不要二次释放。
