# AGG 矢量引擎知识库 · 总览、缓冲区与像素编码

> **覆盖**：AGG 158 个单元的分层地图、`TAgg2D` 门面、`TAggRenderingBuffer`、`TAggRgba8/TAggColor` 字节序、像素格式家族（RGBA/BGRA/ARGB/ABGR/RGB/BGR/Gray/RGB555/RGB565/CUBL/Alpha）、预乘变体、30 种混合模式、`TAgg2D` 的初始化/裁剪/清理/绘制契约。
> **承诺**：给出“哪一层做什么、像素字节怎么排、哪个格式写哪个缓冲、`TAgg2D` 的默认值和坑”；照此可替换阅读 AGG 基础设施与门面源码。
> **前置**：`02_光栅核心/01_MemoryRaster_类型与内存模型.md`（`TRColor` vs `TAggRgba8` 的区别）。

---

## 第 0 章 分层地图

```mermaid
flowchart TB
  VS[VertexSource<br/>路径/曲线/变换] --> CV[Converters<br/>曲线扁平化/描边/虚线/裁剪]
  CV --> RAS[Rasterizer<br/>扫描线/单元格/覆盖率]
  RAS --> SL[Scanline<br/>unpacked/packed/bin]
  SL --> REN[Renderer<br/>solid/gradient/image/outline]
  REN --> PF[PixelFormat<br/>像素读写/混合]
  PF --> RB[RenderingBuffer<br/>像素内存 + 行指针]
  FA[TAgg2D 门面] --> VS
  FA --> RAS
  FA --> REN
  FA --> PF
```

**数据流一句话**：
顶点 → 转换器 → 光栅化器（生成带覆盖率的扫描线）→ 渲染器（按 Span 逐段着色）→ 像素格式（读写/混合）→ 缓冲区。

### 0.1 单元分类（158 个）

| 层 | 代表单元 | 数量级 |
|---|---|---|
| 基础/数学/缓冲 | `Basics`、`Math`、`Array_LIB`、`RenderingBuffer`、`RenderingBufferDynaRow`、`Color32` | 6 |
| 像素格式 | `PixelFormat`、`PixelFormatRgba`、`PixelFormatRgb`、`PixelFormatGray`、`PixelFormatRgbPacked`、`PixelFormatAlphaMaskAdaptor`、`PixelFormatTransposer` + 15 个 `.inc` | 22 |
| 路径/曲线/变换 | `PathStorage`、`PathStorageInteger`、`Curves`、`BezierArc`、`BSpline`、`Arc`、`Ellipse`、`RoundedRect`、`TransAffine`、`TransPerspective`、`TransBilinear` | 30+ |
| 转换器 | `ConvCurve`、`ConvStroke`、`ConvDash`、`ConvTransform`、`ConvContour`、`ConvClip*`、`ConvMarker*`、`ConvSmoothPoly` | 20+ |
| 光栅化 | `RasterizerScanLineAA`、`RasterizerCellsAA`、`RasterizerCompoundAA`、`RasterizerOutline*`、`RasterizerScanlineClip`、`Scanline*` | 15+ |
| 渲染器 | `RendererBase`、`RendererScanLine`、`RenderScanlines`、`RendererOutline*`、`RendererMarkers`、`RendererMultiClip`、`RendererPrimitives` | 10+ |
| Span | `SpanAllocator`、`SpanGenerator`、`SpanSolid`、`SpanGradient*`、`SpanImage*`、`SpanPattern*`、`SpanGouraud*`、`SpanInterpolator*` | 30+ |
| 滤镜/模糊/gamma | `ImageFilters`、`Blur`、`GammaFunctions`、`GammaLUT`、`GradientLut`、`PatternFiltersRgba`、`LineAABasics`、`MathStroke` | 8 |
| 工具/杂项 | `ArrowHead`、`BoundingRect`、`ClipLiangBarsky`、`Control`、`DdaLine`、`QuadratureOscillator`、`SimulEq`、`Spiral`、`ShortenPath`、`BitsetIterator`、`AlphaMaskUnpacked8` | 11 |
| 门面 | `Z.Agg` | 1 |

> 完整逐文件映射见 `05_附录/文件清单与单元索引.md`。

---

## 第 1 章 `TAggRenderingBuffer`：像素内存视图

```pascal
TAggRenderingBuffer = class
  constructor Create; overload;
  constructor Create(ABuffer: PInt8u; W, H: Cardinal; Stride: Integer); overload;
  procedure Attach(ABuffer: PInt8u; W, H: Cardinal; Stride: Integer);
  function Row(y: Cardinal): PInt8u;
  function RowXY(x, y: Integer; Len: Cardinal): PInt8u;
  function NextRow(p: PInt8u): PInt8u;
  function Rows: PInt8u;
  procedure CopyFrom(RenderingBuffer: TAggRenderingBuffer);
  procedure Clear(Value: Int8u);
  property buffer: PInt8u;
  property width/height: Cardinal;
  property stride: Integer;      // 可为负
  property StrideAbs: Cardinal;
  property ScanLine[index]: PInt8u;
  property PixelPointer[x, y]: PInt8u;
end;
```

### 1.1 所有权

- **不拥有像素内存**：`ABuffer` 由调用方分配/释放。
- 只拥有 `FRows` 行指针数组；`Attach` 重新分配行指针。
- `Destroy` 只释放 `FRows`，不释放 `FBuffer`。

### 1.2 stride 契约

| stride | 行指针布局 | `buffer` 指向 |
|---|---|---|
| 正数 | `Row(0)=buffer`，`Row(y)=buffer+y*stride` | 第一行（top） |
| 负数 | `Row(0)=buffer-(H-1)*stride`，逐行向低地址 | **最后一行（bottom）** |
| 0 | 所有行同址（退化，不可用于绘图） | — |

负 stride 用于 **bottom-up DIB**（Windows 位图常见）。传错 `buffer` 会让整幅图上下颠倒/越界。

### 1.3 裁剪与行访问

- `Row(y)` 不检查越界。
- `RowXY(x,y,Len)` 会按 `x` 偏移，但仍不检查 `x+Len`。
- `Clear(v)` 把每行 `width*StrideAbs` 字节填 `v`。
- `CopyFrom` 逐行 `Move`，要求尺寸/stride 兼容。

---

## 第 2 章 颜色与字节序

### 2.1 `TAggRgba8`

```pascal
TAggRgba8 = record
  case Integer of
    0: (ABGR: TAggPackedRgba8);   // Cardinal
    1: (r, g, b, a: Byte);
    2: (Bytes: array[0..3] of Byte);
end;
```

- 字段顺序 **r,g,b,a**，内存字节序 **R,G,B,A**。
- 小端下 `ABGR` 数值 = `$AABBGGRR`（高字节 A，低字节 R）。
- 字段名 `ABGR` 只表示“从高到低的阅读顺序”，**不是内存顺序**。

### 2.2 `TAggColor`

```pascal
TAggColor = record
  Rgba8: TAggRgba8;
  v: Int8u;      // coverage / 覆盖率
end;
```

- 大小 **5 字节**（4 颜色 + 1 覆盖）。
- Span 缓冲是 `TAggColor` 数组，不是 `TAggRgba8` 数组。
- `v` 是 0..255 的覆盖，渲染器用它做最终 alpha 调制。

### 2.3 与 `TRColor` 的区别

| 类型 | 内存字节 | 数值 | 用途 |
|---|---|---|---|
| `TRColor`（MemoryRaster） | B,G,R,A | `$AARRGGBB` | `TMRaster` 像素 |
| `TAggRgba8` | R,G,B,A | `$AABBGGRR` | AGG 颜色/Span |
| `TAggColor` | R,G,B,A,v | — | AGG Span 元素 |

**禁止直接强转** `TRColor` 与 `TAggRgba8`；用 `AggColor()` 或逐通道复制。

---

## 第 3 章 像素格式家族

### 3.1 工厂函数

| 格式 | 工厂 | 每像素 | 字节序 | 备注 |
|---|---|---|---|---|
| RGBA32 | `PixelFormatRgba32` | 4 | R,G,B,A | 直通 alpha |
| BGRA32 | `PixelFormatBgra32` | 4 | B,G,R,A | 最常用（Windows/DIB） |
| ARGB32 | `PixelFormatArgb32` | 4 | A,R,G,B | — |
| ABGR32 | `PixelFormatAbgr32` | 4 | A,B,G,R | — |
| RGB24 | `PixelFormatRgb24` | 3 | R,G,B | 无 alpha |
| BGR24 | `PixelFormatBgr24` | 3 | B,G,R | 无 alpha |
| Gray8 | `PixelFormatGray8` | 1 | Y | 可写 BGR 的某通道 |
| RGB555 | `PixelFormatRgb555` | 2 | 5-5-5 | packed |
| RGB565 | `PixelFormatRgb565` | 2 | 5-6-5 | packed |
| CUBL32 | `PixelFormatCubl32` | 4 | — | 特殊格式 |
| Alpha32 | `PixelFormatAlpha32` | 1? | A | 仅 alpha |
| 预乘 RGBA/BGRA/ARGB/ABGR | `*Pre` | 4 | 同 | RGB 已乘 alpha |
| 带 gamma 的 BGR24/RGB24/RGB555/RGB565 | `*Gamma` | 同 | 同 | 写入时应用 gamma |
| AlphaMaskAdaptor | `PixelFormatAlphaMaskAdaptor` | 包装 | — | 用外部 alpha 掩码 |
| Transposer | `PixelFormatTransposer` | 包装 | — | 行列转置 |

### 3.2 预乘 vs 直通

| 类型 | 约定 | 混合时的行为 |
|---|---|---|
| 直通（`*32`） | 存储 `R,G,B,A`，RGB 未乘 A | 混合函数按 `src.A` 做 source-over |
| 预乘（`*Pre`） | 存储 `R*A/255` | 混合函数直接相加/按 alpha 处理，避免二次乘 |

**`TAgg2D` 的图像路径使用 `FRendererBasePre`/`FRendererBaseCompPre`**，即它假设传入的 `TAgg2DImage` **已经预乘**。因此：

```pascal
img := TAgg2DImage.Create(...);
img.PreMultiply;       // 必须显式调用！
agg.RenderImage(img, ...);
```

不调用 `PreMultiply` 会把直通像素当预乘处理，半透明边缘发白/发亮。

### 3.3 混合模式（30 种）

```pascal
TAggBlendMode = (
  bmClear, bmSource, bmDestination, bmSourceOver, bmDestinationOver,
  bmSourceIn, bmDestinationIn, bmSourceOut, bmDestinationOut,
  bmSourceATop, bmDestinationATop, bmXor, bmPlus, bmMinus,
  bmMultiply, bmScreen, bmOverlay, bmDarken, bmLighten, bmColorDodge,
  bmColorBurn, bmHardLight, bmSoftLight, bmDifference, bmExclusion,
  bmContrast, bmInvert, bmInvertRgb, bmAlpha
);
```

- 前 13 个是 Porter-Duff / 算术混合。
- 中间 12 个是 Photoshop 风格的可分离/不可分离混合。
- `bmContrast/bmInvert/bmInvertRgb` 是 AGG 扩展。
- `bmAlpha` 是 AGG 的“普通 alpha 混合”，也是 `TAgg2D` 默认。
- `TAgg2D.Render` 在 `bmAlpha` 时用普通像素格式，其它模式用 `Comp`（自定义 blend adaptor）像素格式。

### 3.4 像素格式处理器接口

```pascal
TAggPixelFormatProcessor = class
  Blender: TAggFuncBlender;
  CopyPixel, BlendPixel, Pixel, Row;
  CopyHorizontalLine, CopyVerticalLine;
  BlendHorizontalLine, BlendVerticalLine;
  BlendSolidHSpan, BlendSolidVSpan;
  CopyColorHSpan, CopyColorVSpan;
  BlendColorHSpan, BlendColorVSpan;
  CopyFrom, BlendFrom, BlendFromColor, BlendFromLUT;
  ForEachPixel, GammaDirApply, GammaInvApply;
  PixelPreMultiply, PixelDeMultiply;
  procedure PreMultiply; procedure DeMultiply;
end;
```

- 所有读写都通过函数指针，避免 C++ 模板；因此“像素格式”是运行时多态。
- `Blender(This, Op, p, CR,Cg,CB,ca, Cover)` 是核心混合入口。
- `Pixel(x,y)` 返回 `TAggColor`（含覆盖）。
- `Row(x,y)` 返回 `TAggRowDataType`（x1,x2,ptr）。
- `PreMultiply/DeMultiply` 原地把 RGB 乘/除 alpha。

### 3.5 `.inc` 像素格式

15 个 `.inc` 是同一套读写/混合函数在不同字节序上的展开：

| 文件 | 格式 |
|---|---|
| `PixelFormatRgba32.inc` / `...Pre.inc` | RGBA 直通/预乘 |
| `PixelFormatBgra32.inc` / `...Pre.inc` | BGRA |
| `PixelFormatArgb32.inc` / `...Pre.inc` | ARGB |
| `PixelFormatAbgr32.inc` / `...Pre.inc` | ABGR |
| `PixelFormatRgb24.inc` / `...Pre.inc` / `...Gamma.inc` | RGB24 |
| `PixelFormatBgr24.inc` / `...Pre.inc` / `...Gamma.inc` | BGR24 |
| `PixelFormatGray8.inc` / `...Pre.inc` | Gray8 |
| `PixelFormatRgb555.inc` / `...Pre.inc` / `...Gamma.inc` | RGB555 |
| `PixelFormatRgb565.inc` / `...Pre.inc` / `...Gamma.inc` | RGB565 |
| `PixelFormatAlpha32.inc` | Alpha32 |
| `PixelFormatCubl32.inc` | CUBL32 |

它们的结构完全一致：`CopyPixel/BlendPixel/BlendSolidHSpan/...`，只是字节偏移不同。

---

## 第 4 章 `TAgg2D` 门面

### 4.1 构造与 Attach

```pascal
constructor Create(PixelFormat: TAggPixelFormat = pfBGRA);
constructor Create(buffer: PInt8u; W,H: Cardinal; stride: Integer; PixelFormat = pfBGRA);
procedure Attach(buffer: PInt8u; W,H: Cardinal; stride: Integer);
procedure Attach(img: TAgg2DImage);
```

默认：
- `PixelFormat=pfBGRA`：像素字节 B,G,R,A，数值 `$AARRGGBB`。
- `FBlendMode=bmAlpha`。
- `FImageBlendMode=bmDestination`（**不是** alpha！图像默认不混合）。
- `FFillColor=白(255,255,255,255)`，`FLineColor=黑(0,0,0,255)`。
- `FMasterAlpha=1`，`FAntiAliasGamma=1`。
- `FLineWidth=1`，`FLineCap=lcRound`，`FLineJoin=ljRound`。
- `FImageFilter=ifBlackman144`（但 `Attach` 会改成 `ifBilinear`）。
- `FImageResample=irNever`。
- `FEvenOddFlag=False`（即 non-zero 填充）。

`Attach` 会：
- 重设四个 renderer 的裁剪；
- `ResetTransformations`；
- `SetLineWidth(1)`、黑线、白填充；
- `ClipBox(0,0,width,height)`；
- `SetImageFilter(ifBilinear)`；
- `FRasterizer.Gamma(FGammaNone)`；
- `FBlendMode := bmAlpha`。

### 4.2 坐标与变换

- `MoveTo/LineTo/CurveTo` 写入 `FPath`（世界坐标）。
- `DrawPath` 时：
  - 填充路径 `FPathTransform` = `FTransform` 作用于 `FConvCurve`；
  - 描边路径 `FStrokeTransform` = `FTransform` 作用于 `FConvStroke`。
- `WorldToScreen` 用 `FTransform.Transform`；`ScreenToWorld` 用逆变换。
- `UpdateApproximationScale`：`FConvCurve/FConvStroke.ApproximationScale := WorldToScreen(1) * 2`。缩放越大，曲线分段越密。
- `viewport` 用 `TAggTransViewport` 把世界矩形映射到屏幕矩形。

### 4.3 裁剪

```pascal
procedure ClipBox(x1,y1,x2,y2: Double);
function ClipBox: TRectDouble;
```

- 同时设置四个 renderer 的整数裁剪框和 rasterizer 的浮点裁剪框。
- `Rect := RectInteger(Trunc(x1), ...)`：**向下取整**，非四舍五入。
- `ClipBox` 不检查 `x1<x2`；传反会得到空裁剪。

### 4.4 清理

```pascal
procedure ClearAll(c);          // 清整幅（renderer.Clear）
procedure ClearClipBox(c);      // 名字叫 clip，实际 CopyBar(0,0,width,height)
```

**坑**：`ClearClipBox` 内部是 `CopyBar(0,0,FRendererBase.width,FRendererBase.height)`，**清整幅，不是裁剪框**。要只清裁剪区，自己按 `ClipBox` 循环或改源码。

### 4.5 绘制路径

```pascal
procedure DrawPath(flag = dpfFillAndStroke);
```

| flag | 行为 |
|---|---|
| `dpfFillOnly` | 若 `FFillColor.a<>0`，加填充路径并 `Render(True)` |
| `dpfStrokeOnly` | 若 `FLineColor.a<>0` 且 `LineWidth>0`，加描边路径并 `Render(False)` |
| `dpfFillAndStroke` | 先填充再描边（两次 `AddPath` + `Render`） |
| `dpfFillWithHorizontalLineColor` | 用线色做填充（`Render(False)`） |

**重要缺陷**：`DrawPathNoTransform` 是**空实现**，调用它什么都不会画。需要无变换绘制时，用 `DrawPath` 且确保 `FTransform` 是单位矩阵。

### 4.6 图像

| 方法 | 语义 |
|---|---|
| `TransformImage(img, 源矩形, 目标矩形)` | 把源图映射到目标矩形，内部构造四边形路径 + `RenderImage` |
| `TransformImage(img, 目标矩形)` | 源矩形=整图 |
| `TransformImage(img, 平行四边形)` | 任意四边形映射 |
| `TransformImagePath(...)` | 只构造路径，不渲染（后续可 `DrawPath`） |
| `BlendImage(img, 源矩形, 目标点, alpha)` | 无变换混合，按 `ImageBlendMode` |
| `CopyImage(img, 源矩形, 目标点)` | 直接拷贝（含 alpha） |

`RenderImage`：
```pascal
FRasterizer.Reset;
FRasterizer.AddPath(FPathTransform);
Mtx := TAggTransAffine.Create(源矩形, 平行四边形);
Mtx.Multiply(FTransform); Mtx.Invert;
Interpolator := TAggSpanInterpolatorLinear.Create(Mtx);
if FBlendMode = bmAlpha then
  Agg2DRendererRenderImage(Self, img, FRendererBasePre, Interpolator)
else
  Agg2DRendererRenderImage(Self, img, FRendererBaseCompPre, Interpolator);
```

**契约**：
- 图像必须 `PreMultiply`。
- `FImageFilter` / `FImageResample` 决定 Span 生成器用滤波还是重采样。
- `FImageBlendMode` 只在 `BlendImage` 路径用，`RenderImage` 用 `FBlendMode`。
- 源矩形坐标是整数像素；目标四边形是浮点。

### 4.7 渐变

- `FillLinearGradient(x1,y1,x2,y2,c1,c2,Profile)`：构造 256 项 LUT，`Profile` 压缩颜色过渡区间。
- `FillRadialGradient`：三色版本支持中间色。
- 渐变 LUT 是 `TAggColor` 数组，`SpanGradient` 直接索引。
- `SetFillColor` 会把 `FFillGradientFlag` 重置为 `grdSolid`；设渐变后不要再调 `SetFillColor`。

### 4.8 MasterAlpha 与 Gamma

```pascal
procedure SetMasterAlpha(a: Double);
procedure SetAntiAliasGamma(g: Double);
```

- 两者都重建 `TAgg2DRasterizerGamma`：
```pascal
FuncOperatorGamma(x) = FAlpha(x) * FGamma(x)
```
- `FAlpha` 是 `TAggGammaMultiply(alpha)`，`FGamma` 是 `TAggGammaPower(gamma)`。
- 它作用在 **rasterizer 的覆盖率** 上，不是颜色 alpha。
- `MasterAlpha=0.5` 让所有覆盖率减半，等效整体半透明。

---

## 第 5 章 使用范式

### 5.1 画到 `TMRaster`

```pascal
var
  agg: TAgg2D;
begin
  mr.SetSize(400, 300);
  mr.Clear(RColor(255, 255, 255, 255));
  agg := TAgg2D.Create(mr.Bits, mr.Width, mr.Height, mr.Width * 4, pfBGRA);
  try
    agg.ClipBox(0, 0, mr.Width, mr.Height);
    agg.SetFillColor(255, 0, 0, 255);
    agg.SetLineColor(0, 0, 0, 255);
    agg.LineWidth := 2;
    agg.Rectangle(20, 20, 200, 120);
    agg.DrawPath(dpfFillAndStroke);
  finally
    DisposeObject(agg);
  end;
end;
```

**注意**：`TAgg2D.Create(buffer...)` 不拥有 `buffer`；`TMRaster` 释放后 agg 不能再画。

### 5.2 画半透明图像

```pascal
img := TAgg2DImage.Create(src.Bits, src.Width, src.Height, src.Width*4);
img.PreMultiply;                 // 必须
agg.ImageFilter := ifBilinear;
agg.BlendMode := bmSourceOver;
agg.TransformImage(img, RectInteger(0,0,src.Width,src.Height), 10,10,210,210);
```

---

## 第 6 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| `TAgg2D.Create` 后不 `ClipBox` | 默认 0,0,0,0，什么都不画 | `Attach` 会自动设；手动构造要自己设 |
| `ClearClipBox` 期望只清裁剪区 | 清整幅 | 按裁剪框自己循环 |
| `DrawPathNoTransform` | 空实现，无输出 | 用 `DrawPath` + 单位变换 |
| 图像不 `PreMultiply` | 半透明边缘发亮 | `img.PreMultiply` |
| 把 `TRColor` 直接传给 `TAggRgba8` | R/B 交换 | 用 `AggColor()` 或逐通道 |
| 负 stride 传 top 指针 | 图像上下颠倒/越界 | 负 stride 传最后一行指针 |
| `SetFillColor` 后设渐变再 `SetFillColor` | 渐变被重置为 solid | 先设颜色，最后设渐变 |
| `BlendMode=bmMultiply` 但期望图像也乘 | `ImageBlendMode` 仍是 `bmDestination` | 同时设 `ImageBlendMode` |
| 在 `TMRaster` 释放后继续用 agg | 悬空像素指针 | 生命周期由外部保证 |
| `MasterAlpha` 当颜色 alpha | 只改覆盖率，不改颜色 | 用颜色 alpha 或 `ImageBlendColor` |

| 现象 | 根因 | 修正 |
|---|---|---|
| 画出来是空白 | 裁剪框 0,0,0,0 / 填充 alpha=0 | 设 `ClipBox`、`SetFillColor` |
| 颜色红蓝互换 | BGRA/RGBA 格式选错 | `pfBGRA` 对应 `PixelFormatBgra32` |
| 文字/图形边缘发黑 | 直通像素当预乘 | `PreMultiply` |
| 图像模糊 | `ifBlackman144` + 放大 | 用 `ifBilinear` 或 `irOnZoomOut` |
| 线太粗/太细 | `LineWidth` 是世界单位 | 配合 `WorldToScreen(1)` 换算 |
| 虚线不生效 | 未 `AddDash` 或 `RemoveAllDashes` 后未重建 | 检查 `FConvDash` 状态 |
| 变换后位置偏 | `Trunc` 裁剪 + 世界/屏幕坐标混用 | 统一用世界坐标 |

---

## 第 7 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `TAgg2DImage.PreMultiply` 是否自动调用 | `Z.Agg.pas` | 构造/Attach 未调用 | 视为必须手动 |
| `ClearClipBox` 的设计意图 | `Z.Agg.pas` | 名字与实现不符，可能是历史遗留 | 按“清整幅”使用 |
| `DrawPathNoTransform` 是否应实现 | `Z.Agg.pas` | 空函数，可能是未完成 | 视为不可用 |
| `FImageBlendMode` 默认 `bmDestination` | `Z.Agg.pas` | 图像默认不混合，是否符合预期 | 需要混合时显式设 |
| 负 stride 的 buffer 语义 | `RenderingBuffer.pas` | 依赖调用方指针约定 | 按 bottom-up 处理 |
| `TAggColor.v` 的覆盖语义 | `Color32.pas` | 渲染器如何乘到 alpha，需看 renderer | 见 04 分册 |

---

## 结语

- **一句话**：AGG 是“顶点→转换器→光栅化→扫描线→渲染器→像素格式→缓冲区”的软件矢量管线；`TAgg2D` 是把这条管线封装成“画路径/画图/渐变”的门面。
- **已纠正的常见幻觉**：
  - “`TAggRgba8` 内存是 A,B,G,R” ❌（是 R,G,B,A，字段名 ABGR 只是阅读顺序）。
  - “`ClearClipBox` 只清裁剪区” ❌（清整幅）。
  - “`DrawPathNoTransform` 可用” ❌（空实现）。
  - “图像自动预乘” ❌（必须手动）。
  - “`MasterAlpha` 是颜色 alpha” ❌（是覆盖率 gamma）。
  - “`BlendMode` 同时管图像” ❌（图像有独立 `ImageBlendMode`）。
- **给 AI 的使用规则**：
  1. 先定像素格式（BGRA/RGBA）。
  2. 先设裁剪框。
  3. 图像先预乘。
  4. 渐变最后设。
  5. 生命周期由外部保证。
