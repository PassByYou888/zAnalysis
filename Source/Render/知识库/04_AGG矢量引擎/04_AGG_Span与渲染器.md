> **定位**：本册讲 AGG 的「覆盖率 → 颜色 → 像素」后半程：`TAggSpanGenerator` 如何为每个 span 生成颜色、`TAggSpanInterpolator` 如何把屏幕坐标映射到图像/渐变坐标、`TAggRendererBase` 如何裁剪并调用像素格式、`TAggRendererScanLineAA` 如何消费扫描线、复合渲染如何按样式混色、`TAgg2D` 图像管线如何选择滤波/重采样。  
> **承诺**：读完本篇，不需要打开 `Z.Agg.Span*.pas`、`Z.Agg.Renderer*.pas`、`Z.Agg.PixelFormat*.pas`、`Z.Agg.pas` 的绘制后半段，也能正确接线或替换渲染层。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为编写时实际位置。

---

## 第 0 章 快速定位

### 0.1 它在整条管线中的位置

```mermaid
flowchart LR
  SL[TAggCustomScanLine<br/>x/Len/Covers] --> R[TAggRendererScanLineAA]
  SG[TAggSpanGenerator<br/>x,y,Len → colors] --> R
  R --> RB[TAggRendererBase<br/>clip + span dispatch]
  RB --> PF[TAggPixelFormatProcessor<br/>blend/copy 到内存]
  PF --> BUF[TAggRenderingBuffer]
```

上游是第 03 篇的光栅化/扫描线；本篇从「一行 span」开始，到像素落盘结束。关键分工：

- **SpanGenerator**：只负责「给定 x,y,Len，产出 Len 个 `TAggColor`」。它不知道覆盖率，也不写像素。
- **RendererScanLine**：遍历 span，拿 cover 和颜色，做水平裁剪，调用 `TAggRendererBase.BlendColorHSpan`。
- **RendererBase**：维护裁剪框，提供 pixel/line/bar/span 的高层封装，处理边界。
- **PixelFormatProcessor**：真正的像素读写与混合；不同像素格式/字节序/混合模式在这里分派。
- **RenderingBuffer**：只拥有行指针数组，不拥有像素内存（见第 01 篇）。

### 0.2 核心类型速查

| 类型 / 单元 | 职责 | 关键点 |
|---|---|---|
| `TAggColor` | span 的元素类型 | `Rgba8`（4 字节）+ `v`（1 字节亮度），共 5 字节 |
| `TAggSpanAllocator` | 复用 span 缓冲 | 按 256 个元素对齐扩容；不自动清零 |
| `TAggSpanGenerator` | 颜色生成器抽象 | `Prepare(MaxLen)` + `Generate(x,y,Len)` |
| `TAggSpanSolid` | 纯色 | 每个像素复制同一颜色 |
| `TAggSpanGradient` | 线性/径向渐变 | 通过 interpolator 取坐标，再查颜色 LUT |
| `TAggSpanGouraud` | 三角形顶点颜色插值 | 同时是 vertex source 和 span generator |
| `TAggSpanImageFilter*` | 图像采样 | NN / bilinear / 2x2 / 通用 LUT |
| `TAggSpanImageResample*` | 仿射重采样 | 缩放时更高质量，成本更高 |
| `TAggSpanPattern*` | 图案填充 | repeat/reflect 包裹 |
| `TAggSpanInterpolatorLinear` | 线性坐标插值 | 24.8 子像素；必须绑定 transform |
| `TAggSpanInterpolatorPerspective` | 透视插值 | 用于透视变换图像 |
| `TAggRendererBase` | 渲染器基类 | 裁剪框闭区间；`SetClipBox` 会夹到图像内 |
| `TAggRendererScanLineAA` | AA 扫描线渲染器 | 逐 span 调 span generator |
| `TAggRendererScanLineAASolid` | 纯色扫描线渲染器 | 不生成 span，直接 `BlendSolidHSpan` |
| `TAggRendererScanLineBinSolid` | 二值扫描线渲染器 | 只按区间填色，无 AA |
| `TAggRendererMultiClip` | 多裁剪框渲染器 | 同一图元画到多个区域 |
| `TAggRendererPrimitives` | 直接图元渲染器 | 线/矩形，无扫描线 |
| `TAggRendererOutline` / `...OutlineAA` | 直接描边渲染器 | 供 `RasterizerOutline*` 使用 |
| `TAggPixelFormatProcessor` | 像素格式处理器 | 函数指针表，按格式/混合模式分派 |
| `TAgg2D` | 门面 | 组合 rasterizer + renderer + pixel format |

---

## 第 1 章 Span 的颜色格式：`TAggColor`

### 1.1 结构

```pascal
TAggRgba8 = packed record
  case Integer of
    0: (ABGR: TAggPackedRgba8);  // Cardinal，$AABBGGRR
    1: (r, g, b, a: Byte);       // 内存顺序 R,G,B,A
    2: (Bytes: array[0..3] of Byte);
end;

TAggColor = record
  Rgba8: TAggRgba8;
  v: Int8u;
end;
```

- `Rgba8` 的内存字节序是 **R,G,B,A**；数值 `ABGR` 是 `$AABBGGRR`（高字节 A，低字节 R）。
- `v` 不是 alpha，是**缓存亮度**：`(r*77 + g*150 + b*29) shr 8`（`Z.Agg.Color32.pas:272`）。
- `SizeOf(TAggColor) = 5`（默认记录对齐下也是 5，因为字段都是 1 字节）。span 缓冲按 5 字节/像素步进。

### 1.2 为什么有 `v`

- `TAggColor.Add(c, Cover)` 会把 `v` 一起累加并钳制；复合渲染的混色缓冲用它做亮度叠加。
- 大多数像素格式处理器只读 `Rgba8`，忽略 `v`；但任何按 `SizeOf(TAggColor)` 步进的代码都必须保留这 5 字节布局。
- **不要把 `TAggColor` 强转成 `TAggRgba8` 数组并按 4 字节步进**；这是本篇要反复强调的坑。

### 1.3 常用构造

```pascal
var c: TAggColor;
c.FromRgba8(TAggRgba8(...));          // 同时算 v
c.FromRgbaInteger(255, 0, 0, 255);    // r,g,b,a
c.Clear;                              // 全 0，v=0
c.White; c.Black;
```

`AggColor(r,g,b,a)` 是 `TAggColor` 的快捷构造（字段顺序 r,g,b,a），不是 `TRColor` 的 `$AARRGGBB`。`TAgg2D.SetFillColor` 收 `TAggColorRgba8 = TAggRgba8`，内部再 `FromRgba8`。

---

## 第 2 章 Span 分配器与生成器协议

### 2.1 `TAggSpanAllocator`

```pascal
function Allocate(MaxSpanLength: Cardinal): PAggColor;
function Span: PAggColor;
```

- `Allocate` 只在 `MaxSpanLength > FMaxSpanLength` 时重新分配；容量按 256 个 `TAggColor` 对齐（`((N+255) shr 8) shl 8`）。
- 返回的缓冲**不初始化**；生成器必须自己填满 `Len` 个元素。
- `Span` 返回当前缓冲首地址，不分配。
- 析构按 `FMaxSpanLength * SizeOf(TAggColor)` 释放；`FMaxSpanLength` 是扩容后的对齐值，不是请求值。

### 2.2 `TAggSpanGenerator`

```pascal
constructor Create(Alloc: TAggSpanAllocator);
procedure Prepare(MaxSpanLength: Cardinal); virtual;
function Generate(x, y: Integer; Len: Cardinal): PAggColor; virtual; abstract;
```

契约：

1. `Prepare(MaxLen)` 由渲染器调用；基类实现是 `Alloc.Allocate(MaxLen)`。子类若持有额外资源，应 `inherited` 后再分配。
2. `Generate(x,y,Len)` 必须返回**至少 Len 个连续 `TAggColor`**，通常就是 `Allocator.Span`。
3. `x,y` 是**屏幕像素坐标**（span 起点）；`Len` 是该 span 的像素数。
4. 生成器**不能**修改 `x/y/Len`；也不能假设 `Len` 一定等于上次。
5. `Generate` 可能被同一行多个 span 反复调用；内部状态（如 interpolator 的 DDA）必须能在每次 `SetBegin` 重置。
6. `Generate` 不负责裁剪；渲染器已经把 span 裁到 clip box 内。
7. 生成器不是线程安全的；每线程一套 allocator/generator。

### 2.3 `TAggSpanConverter`

```pascal
constructor Create(SpanGen: TAggSpanGenerator; conv: TAggSpanConvertor);
function Generate(x,y,Len): PAggColor;
```

- 先调用内层 `SpanGen.Generate`，再调用 `conv.Convert(Span, x, y, Len)` 原地修改颜色。
- `TAggSpanConvImageBlend` 就是这种转换器：它把图像颜色按 `FImageBlendMode` 与 `FImageBlendColor` 做一次预混合。
- **步进陷阱**：`TAggSpanConvImageBlend.Convert` 把 `PAggColor` 强转成 `PAggColorRgba8` 并按 4 字节步进，而 span 实际是 5 字节；只有默认 `bmDestination` 且 `FColor.a=255` 时才完全跳过两个循环，默认路径才安全。一旦设置图像混合模式或半透明混合色，就会错位写坏后续像素（详见第 9 章）。

---

## 第 3 章 纯色、渐变与 Gouraud

### 3.1 `TAggSpanSolid`

```pascal
constructor Create(Alloc);
function Generate(x,y,Len): PAggColor; override;
```

- 构造不设置颜色；必须 `SetColor(@c)`。
- `Generate` 把同一个 `FColor` 复制 `Len` 次，返回 allocator 首地址。
- 颜色按值拷贝；之后改外部 `TAggColor` 不影响生成器。

### 3.2 `TAggSpanGradient`

```pascal
constructor Create(Alloc; inter: TAggSpanInterpolator;
  GradientFunction: TAggCustomGradient;
  ColorFunction: TAggCustomArray; AD1, AD2: Double);
```

`Generate` 的核心：

```pascal
FInterpolator.SetBegin(x + 0.5, y + 0.5, Len);
repeat
  FInterpolator.Coordinates(@x, @y);
  d := FGradientFunction.Calculate(
         ShrInt32(x, FDownscaleShift),
         ShrInt32(y, FDownscaleShift), FD2);
  d := ((d - FD1) * FColorFunction.Size) div DD;   // DD = max(FD2-FD1, 1)
  if d < 0 then d := 0;
  if d >= FColorFunction.Size then d := FColorFunction.Size - 1;
  Span^ := PAggColor(FColorFunction[d])^;
  inc(Span, SizeOf(TAggColor));
  FInterpolator.IncOperator;
until Len = 0;
```

要点：

1. `SetBegin` 传 `x+0.5, y+0.5`：像素中心采样，避免半像素偏移。
2. `FDownscaleShift = Interpolator.SubpixelShift - 4`；`Gradient` 内部用 4 位子像素（`CAggGradientSubpixelSize=16`），所以要把 interpolator 的 8 位坐标右移 4 位。
3. `FD1/FD2` 用 4 位子像素存储；`D1/D2` 属性以像素为单位读写。
4. `D2-D1 < 1` 时强制为 1，避免除零；D1/D2 相等时整个 span 落在 LUT 第一项。
5. `ColorFunction.Size` 是 LUT 项数；索引钳制在 `[0, Size-1]`，不做循环。
6. **默认构造 `Create(Alloc)` 不初始化 `FInterpolator/FGradientFunction/FColorFunction/FDownscaleShift/FD1/FD2`**；直接调用 `Generate` 会访问未初始化字段。必须用带参数的构造或手动设置全部字段。
7. `TAggGradientLinearColor` 是 256 项两色 LUT；`ArrayOperator(i)` 用 `Gradient(c1,c2,i/(Size-1))` 现算，不预生成数组。
8. 渐变函数：`TAggGradientX`（线性）、`TAggGradientCircle/Radial`、`RadialFocus`、`RadialFocusExtended`、`Conic`、`SqrtXY`、`RepeatAdaptor`、`ReflectAdaptor`。`Calculate` 返回整数距离/角度，具体量纲由函数决定。

### 3.3 `TAggSpanGouraud`

```pascal
constructor Create(Alloc; c1,c2,c3: PAggColor;
  x1,y1,x2,y2,x3,y3,d: Double);
procedure SetColors(c1,c2,c3);
procedure Triangle(x1,y1,x2,y2,x3,y3,d: Double);
// 同时实现 VertexSource：Rewind / Vertex
```

- 它既是**三角形顶点源**（给 rasterizer 提供三条边），又是**颜色生成器**（在三角形内插值三个顶点色）。
- `Triangle` 把三个顶点写入 `FCoord`，并生成 3 条 `MoveTo/LineTo` 命令；若 `d <> 0`，用 `DilateTriangle` 把三角形向外扩张成 6 边形，避免边缘数值不稳定；颜色插值坐标仍用原始三角形的 miter 交点。
- `d` 是扩张量（像素），不是颜色 alpha。
- `Generate` 用重心坐标插值三个顶点色；具体权重在 `Z.Agg.SpanGouraud.pas` 的 `Generate` 中。
- `TAggSpanGouraudRgba` / `TAggSpanGouraudGray` 是针对 RGBA/灰度的优化版本；接口类似。
- `TAggSpanGouraud` 的 `Vertex` 输出的是**扩张后的 6 边形**，但 `Generate` 的颜色插值用原始三角形坐标；不要把两者混用。

---

## 第 4 章 图像 Span 与插值器

### 4.1 `TAggSpanInterpolator` 协议

```pascal
constructor Create(SS: Cardinal = 8);       // 子像素位数，默认 8
procedure SetBegin(x, y: Double; Len: Cardinal); virtual; abstract;
procedure Resynchronize(XE, Ye: Double; Len: Cardinal); virtual; abstract;
procedure IncOperator; virtual; abstract;
procedure Coordinates(x, y: PInteger); overload; virtual; abstract;
property SubpixelShift: Cardinal;           // 默认 8
property Transformer: TAggTransAffine;      // 读写
```

- `SetBegin` 接收**屏幕像素坐标**，内部用 `Transformer.Transform` 转到源坐标，再乘 `1 shl SubpixelShift` 存为整数。
- `Coordinates` 返回当前源坐标的定点值；调用方按 `SubpixelShift` 右移得到像素索引。
- `IncOperator` 沿 span 前进一个像素（DDA 增量）。
- `Resynchronize` 在长 span 累积误差后重新对齐终点；不是所有插值器都实现。
- `TAggSpanInterpolatorLinear.Create(SS)` 只设 `FSubpixelShift`，**不创建 `FTrans`**；直接 `SetBegin` 会 AV。必须用 `Create(Trans)` 或之后 `Transformer := ...`。
- `TAggSpanInterpolatorLinearSubdiv` 每 16 像素细分一次，减少长 span 的 DDA 误差；`SubdivShift` 默认 4。
- `TAggSpanInterpolatorPerspective` 用 3x3 透视矩阵；`TAggSpanInterpolatorTrans` 用仿射；`TAggSpanInterpolatorAdaptor` 把任意变换包装成插值器。

### 4.2 图像 Span 家族

| 类 | 采样 | 适用 |
|---|---|---|
| `TAggSpanImageFilterRgbaNN` | 最近邻 | 像素风、快速预览 |
| `TAggSpanImageFilterRgbaBilinear` | 双线性 | 默认缩放 |
| `TAggSpanImageFilterRgba2x2` | 2x2 卷积（LUT 直径 2） | 轻量滤波 |
| `TAggSpanImageFilterRgba` | 通用 LUT 卷积 | Hanning/Hermite/Bicubic/Catrom/Spline/Blackman |
| `TAggSpanImageResampleRgbaAffine` | 仿射重采样 | 大幅缩小、避免走样 |
| `TAggSpanImageFilterRgb` | 24 位版本 | RGB24 源 |
| `TAggSpanImageFilterGray` | 8 位灰度版本 | Gray8 源 |

共同构造：

```pascal
Create(Alloc; Source: TAggRenderingBuffer; BackColor: PAggColor;
  Interpolator: TAggSpanInterpolator; Filter: TAggImageFilterLUT;
  Order: TAggOrder);
```

- `Source` 是 `TAggRenderingBuffer`，只提供 `Row(y)` 和 `width/height`；不拥有像素。
- `BackColor` 是采样越界时的背景色；`Clr.Clear` 即全透明黑。
- `Order` 决定从源像素 4 字节中按什么顺序取 r/g/b/a；`CAggOrderRgba` 或 `CAggOrderBgra`。
- `Filter` 是 `TAggImageFilterLUT`；`nil` 时 NN/bilinear 版本忽略它。
- `SetFilterOffset(dx,dy)` 给采样坐标加偏移；默认 `(0.5,0.5)`，即像素中心。

### 4.3 源指针假设（重要）

`TAggSpanImageFilterRgbaNN.Generate` 里：

```pascal
ForeGroundPointer := PInt8u(PtrComp(SourceImage.Row(y)) + (x shl 2));
```

它**固定按 4 字节/像素**取源，且只支持 RGBA/BGRA 排列；它不使用 `SourceImage.stride`，而是假设 `Row(y)` 已指向该行起点、行内连续 4 字节。若源是 RGB24（3 字节）或带 padding 的行，指针会错位。

- `TAggSpanImageFilterRgb` 按 3 字节取；`...Gray` 按 1 字节取。
- `TAgg2D.RenderImage` 只对 `pfRGBA`/`pfBGRA` 构造 RGBA 版本；其它 `TAggPixelFormat` 没有分支（`case` 无 `else`），会留下未初始化对象指针。
- 源图像的 `stride` 可以是负（bottom-up）；`Row(y)` 已处理，但行内仍假设紧密 4 字节。

### 4.4 滤波 LUT

`TAggImageFilterLUT` 由 `TAggImageFilter` 基类和具体核生成；`Diameter` 是核直径（像素）。`TAgg2D` 预建：

| `TAggImageFilterType` | 实际滤镜 | 特点 |
|---|---|---|
| `ifNoFilter` | NN | 最快，硬边 |
| `ifBilinear` | Bilinear | 双线性，2x2 |
| `ifHanning` | Hanning | 轻微平滑 |
| `ifHermite` | Hermite | 锐利 |
| `ifQuadric` | Quadric | 平滑 |
| `ifBicubic` | Bicubic | 高质量 |
| `ifCatrom` | Catrom | 锐利、有振铃 |
| `ifSpline16` | Spline16 | 高质量 |
| `ifSpline36` | Spline36 | 更高质量 |
| `ifBlackman144` | Blackman144 | 最大核，最慢，适合大幅缩小 |

`TAgg2D.SetImageFilter` 根据枚举重建 `FImageFilterLUT`；默认 `ifBlackman144`，`Attach` 会改成 `ifBilinear`（见第 01 篇）。

### 4.5 重采样

`TAggSpanImageResampleRgbaAffine` 在仿射变换下做重采样：它按目标像素反变换到源空间，按滤波核覆盖范围采样。与 `TAggSpanImageFilterRgba` 的区别：

- Filter 版本只做一次固定核卷积，适合 1:1 或轻微缩放。
- Resample 版本按缩放比例调整核宽度，适合大幅缩小；成本更高。
- `TAgg2D` 在 `FImageResample=irAlways`，或 `irOnZoomOut` 且缩放比 > 1.125 时启用。
- `TAggSpanImageResampleRgbaAffine` 只支持仿射；透视要 `TAggSpanInterpolatorPerspective` + 对应 resample 类（若存在）。

---

## 第 5 章 `TAggRendererBase`：裁剪与图元封装

### 5.1 裁剪框

```pascal
constructor Create(PixelFormatProcessor; OwnPixelFormatProcessor=False);
function SetClipBox(x1,y1,x2,y2: Integer): Boolean;
procedure ResetClipping(Visibility: Boolean);
function InBox(x,y): Boolean;
procedure FirstClipBox; virtual;
function NextClipBox: Boolean; virtual;
```

- 构造时 `FClipBox = (0,0,width-1,height-1)`；空图则是 `(0,0,-1,-1)` 之类的退化矩形。
- `SetClipBox` 先 `Normalize`，再与 `(0,0,width-1,height-1)` 求交；无交集时设为 `(1,1,0,0)` 并返回 False。
- **裁剪框是闭区间**：`InBox` 用 `x <= FClipBox.x2`、`y <= FClipBox.y2`。不是右/下排他。
- `ResetClipping(True)` 恢复全图；`False)` 设为空框 `(1,1,0,0)`。
- `FirstClipBox/NextClipBox` 在基类里是空实现/返回 False；`TAggRendererMultiClip` 重写它们来遍历多个裁剪框。
- `GetClipBox` 返回当前 `FClipBox` 指针；`BoundingClipBox` 默认同 `FClipBox`，multi-clip 返回所有框的并集。

### 5.2 高层图元

| 方法 | 行为 | 裁剪 |
|---|---|---|
| `CopyPixel/BlendPixel` | 单像素 | `InBox` |
| `CopyHorizontalLine/BlendHorizontalLine` | 水平线 | 自行夹到 clip |
| `CopyVerticalLine/BlendVerticalLine` | 垂直线 | 自行夹到 clip |
| `CopyBar/BlendBar` | 填充矩形 | `Rect.Clip(GetClipBox^)` |
| `BlendSolidHSpan` | 纯色 span + 逐像素 cover | 自行夹 x，并调整 covers 指针 |
| `BlendColorHSpan` | span 颜色 + 逐像素 cover | 自行夹 x |
| `BlendColorVSpan` | 垂直 span | 自行夹 y |
| `CopyColorHSpanNoClip` | 不裁剪的 span | 调用方保证范围 |
| `BlendColorHSpanNoClip` | 不裁剪的 span | 调用方保证范围 |
| `CopyFrom/BlendFrom` | 整块拷贝/混合 | 目标 clip + 源矩形 |
| `BlendFromColor/BlendFromLUT` | 带色/LUT 的块混合 | 目标 clip |
| `Clear` | 整幅填色 | **忽略 clip**，全图 |

要点：

- `Clear` 直接 `for y := 0 to height-1 CopyHorizontalLine(0,y,width)`，不查 `FClipBox`；`TAgg2D.ClearAll` 用它。
- `ClearClipBox` 在 `TAgg2D` 里走 `CopyBar(0,0,width,height)`，`CopyBar` 会 `Clip(GetClipBox^)`；所以它**尊重**当前裁剪框，但坐标 `width/height` 是闭区间上界，最后一行/列会被 clip 掉，不会多画。
- `BlendSolidHSpan` 在左侧裁剪时会把 `Covers` 指针前移 `(XMin-x)` 字节；若 `Covers=nil`（二值 span），这里会空指针算术，禁止把 `TAggScanLineBin` 喂给 `TAggRendererScanLineAA`。
- `CopyFrom`/`BlendFrom` 的 `Src` 是 `TAggRenderingBuffer` 或 `TAggPixelFormatProcessor`；`dx/dy` 是目标偏移。源矩形默认整幅。

### 5.3 像素格式处理器的所有权

- `Create(PixelFormatProcessor, Own=False)`：不拥有外部处理器；析构不 Free。
- `Create(PixelFormatProcessorClass, RenderingBuffer)`：内部 `Create` 并 `Own=True`；析构 Free。
- `OwnPixelFormatProcessor` 可读写；设为 False 可防止重复释放。
- `InitializePixelFormatProcessor` 根据处理器宽高设 clip；处理器为 nil 时 clip 为 0。

---

## 第 6 章 扫描线渲染器

### 6.1 `RenderScanLines` 协议

```pascal
procedure RenderScanLines(Ras: TAggRasterizerScanLine;
  SL: TAggCustomScanLine; Ren: TAggCustomRendererScanLine);
```

实现（`Z.Agg.RenderScanlines.pas:47`）：

```pascal
if Ras.RewindScanLines then
  begin
    SL.Reset(Ras.MinimumX, Ras.MaximumX);
    Ren.Prepare(Ras.MaximumX - Ras.MinimumX + 2);
    if SL is TAggEmbeddedScanLine then
      while Ras.SweepScanLine(SL as TAggEmbeddedScanLine) do Ren.Render(SL)
    else
      while Ras.SweepScanLine(SL) do Ren.Render(SL);
  end;
```

易错点：

1. `Prepare` 的参数是**宽度 + 2**，不是行数。`TAggRendererScanLineAA.Prepare` 把它传给 span generator 作为 `MaxSpanLength`；不是「准备多少行」。
2. `SL.Reset(MinX,MaxX)` 只分配容量；每行的 `ResetSpans` 由 `SweepScanLine` 内部调用。
3. `Ren.Render` 每行调用一次；`Render` 内部自己遍历 `NumSpans`。
4. 如果 `SL` 是 embedded scanline，走 `SweepScanLine(TAggEmbeddedScanLine)` 重载；普通容器走另一个。
5. `RenderScanLines` 不检查 `Ren=nil`；调用方保证。

### 6.2 `TAggRendererScanLineAA`

```pascal
constructor Create(Ren: TAggRendererBase; SpanGen: TAggSpanGenerator);
procedure Attach(Ren; SpanGen);
procedure Prepare(u: Cardinal);
procedure Render(SL: TAggCustomScanLine);
```

`Render` 逻辑：

```pascal
y := SL.y;
FRen.FirstClipBox;
repeat
  XMin := FRen.XMin; XMax := FRen.XMax;
  if (y >= FRen.YMin) and (y <= FRen.YMax) then
    begin
      Span := SL.GetBegin;
      for each span:
        x := Span.x; Len := Span.Len;
        Solid := Len < 0;
        if Solid then Len := -Len;
        if x < XMin then
          begin
            dec(Len, XMin - x);
            if not Solid then inc(Covers, XMin - x);
            x := XMin;
          end;
        if (Len > 0) then
          begin
            if x + Len > XMax then Len := XMax - x + 1;
            if Len > 0 then
              if Solid then
                FRen.BlendColorHSpanNoClip(x,y,Len,
                  FSpanGen.Generate(x,y,Len), nil, Covers^)
              else
                FRen.BlendColorHSpanNoClip(x,y,Len,
                  FSpanGen.Generate(x,y,Len), Covers, Covers^);
          end;
        Span.IncOperator;
    end;
until not FRen.NextClipBox;
Span.Free;
```

要点：

- `Solid` 来自 `Len < 0`；`Covers` 只指向一个字节，传给 `BlendColorHSpanNoClip` 的 `Cover` 参数。
- 非 solid 时传 `Covers` 数组和 `Covers^` 作为全局 cover；像素格式会用逐像素 covers，`Cover` 只是兜底。
- **先裁剪再生成**：`Generate` 收到的是裁剪后的 `x/Len`，所以生成器不需要处理 clip。
- `Span.Free` 在 `Render` 末尾；迭代器是堆对象，必须释放。若 `NumSpans=0`，`GetBegin` 仍可能返回对象，循环体不执行但最后仍 Free。
- `FirstClipBox/NextClipBox` 循环：base 只执行一次；multi-clip 会对每个裁剪框重复调用同一 span，**同一图元会被画到多个目的区域**。这是特性，不是 bug。
- `BlendColorHSpanNoClip` 跳过二次裁剪；因为前面已经按 clip 夹过，且 multi-clip 的当前框已由 `FirstClipBox` 设置。
- **不能把 `TAggScanLineBin` 传给这个渲染器**：`TAggSpanBin` 没有 `Covers` 字段，`Span.Covers` 会读到记录外的内存。Bin 应配 `TAggRendererScanLineBinSolid`。

### 6.3 `TAggRendererScanLineAASolid`

```pascal
constructor Create(Ren: TAggRendererBase);
procedure SetColor(c: PAggColor); overload;
procedure SetColor(c: TAggRgba8); overload;
procedure Prepare(u); // 空实现
procedure Render(SL);
```

`Render`：

```pascal
for each span:
  if Span.Len > 0 then
    FRen.BlendSolidHSpan(Span.x, y, Span.Len, @FColor, Span.Covers)
  else
    FRen.BlendHorizontalLine(Span.x, y, Span.x - Span.Len - 1, @FColor, Span.Covers^);
```

- 正 `Len`：逐像素 cover，调 `BlendSolidHSpan`。
- 负 `Len`：solid span，转成 `BlendHorizontalLine`，长度为 `x - Len - 1`（因为 `Len` 是负数，`x - (-N) - 1 = x+N-1`，闭区间终点）。
- 不遍历 `FirstClipBox/NextClipBox`；裁剪由 `BlendSolidHSpan/BlendHorizontalLine` 内部做。
- `Prepare` 空实现；纯色渲染不需要 span 缓冲。
- `SetColor` 按值拷贝；`TAggRgba8` 重载会算 `v`。
- **不要给 solid 渲染器配 `TAggScanLineBin`**：`Span.Covers` 不存在；Bin 用 `TAggRendererScanLineBinSolid`。

### 6.4 `TAggRendererScanLineBinSolid`

- 只处理 `TAggSpanBin` 的 `x/Len`，不考虑 cover；每个像素按全不透明填色。
- 正/负 `Len` 都按区间处理；没有 alpha。
- 适合遮罩、硬边预览、布尔结果的可视化。

### 6.5 `TAggRendererMultiClip`

```pascal
constructor Create(PixelFormatProcessor; Own=False);
procedure AddClipBox(x1,y1,x2,y2);
procedure AddClipBox(Rect);
procedure FirstClipBox; override;
function NextClipBox: Boolean; override;
```

- 内部 `FClip` 是 `TAggPodDeque` 的矩形列表；`FBounds` 是所有框的并集。
- `FirstClipBox` 设 `FCurrentClibBoxIndex=0`，把当前框设为第 0 个。
- `NextClipBox` 递增索引，设置下一个框；遍历完返回 False。
- 所有绘制方法只作用于**当前框**；`TAggRendererScanLineAA.Render` 的外层循环让同一 span 在每个框各画一次。
- 用途：把一个图元同时渲染到多个目标区域（例如九宫格、平铺预览、多个裁剪窗口）。
- 注意：`Clear` 仍清整幅；`CopyBar` 只清当前框。

### 6.6 直接图元渲染器

- `TAggRendererPrimitives`：提供 `MoveTo/LineTo/Coord` 等；`TAggRasterizerOutline` 用它画无 AA 折线。
- `TAggRendererOutline`：提供 `Line0/Line1/Line2/Line3` 的 AA 线渲染；`TAggRasterizerOutlineAA` 用它。
- `TAggRendererOutlineImage`：把图像作为描边纹理；用于特殊效果，不是常规填充。
- 这些渲染器**不经过扫描线**，也不使用 span generator；它们直接写像素。

---

## 第 7 章 复合样式的混色：`RenderScanLinesCompound`

### 7.1 入口

```pascal
procedure RenderScanLinesCompound(
  Ras: TAggRasterizerCompoundAA;
  ScanLineAA, SlBin: TAggCustomScanLine;
  Ren: TAggRendererBase;
  Alloc: TAggSpanAllocator;
  StyleHandler: TAggCustomStyleHandler);

procedure RenderScanLinesCompoundLayered(...);
```

`TAggCustomStyleHandler`：

```pascal
function IsSolid(Style: Cardinal): Boolean; virtual; abstract;
function GetColor(Style: Cardinal): PAggColor; virtual; abstract;
procedure GenerateSpan(Span: PAggColor; x,y: Integer;
  Len, Style: Cardinal); virtual; abstract;
```

### 7.2 单样式快路径

当 `NumStyles = 1`：

- 只 `SweepScanLine(ScanLineAA, 0)` 一次。
- 若 `IsSolid`，直接 `RenderScanLineAASolid`。
- 否则对每个 span 调 `StyleHandler.GenerateSpan` 生成颜色，再 `Ren.BlendColorHSpan`。

### 7.3 多样式路径

1. `SweepScanLine(SlBin, -1)` 取当前行所有样式的**二值覆盖区间**（`-1` 表示「所有样式」）。
2. 用 `MixBuffer` 清零这些区间；`MixBuffer` 是 `Len*2` 个 `TAggColor` 的后半段。
3. 对每个活跃样式 `i`：
   - `Style := Ras.Style(i)`。
   - 若 `IsSolid`：把 `GetColor(Style)` 按 cover 加权 `Add` 到 `MixBuffer`。
   - 否则 `GenerateSpan` 生成 `ClrSpan`，再按 cover 加权 `Add` 到 `MixBuffer`。
4. 最后把 `MixBuffer` 作为颜色 span，用 `SlBin` 的区间一次性 `BlendColorHSpan` 输出。

`TAggColor.Add(c, Cover)` 的语义：

- `Cover=255` 且 `c.a=255`：直接覆盖（含 `v`）。
- 否则把 `v` 和各通道相加并钳制到 255；这是**加性混色**，不是 source-over。
- 因此多样式重叠区域会变亮；若要精确 source-over，应避免重叠或改用逐样式分别渲染。

### 7.4 限制

- `MixBuffer` 长度按 `MaximumX-MinimumX+2` 分配；超出宽度的 span 会越界。光栅化器输出的 span 不会超出，但自定义 rasterizer 要保证。
- `SlBin` 必须是 `TAggScanLineBin` 或兼容容器；它只提供区间，不提供 cover。
- `StyleHandler.GenerateSpan` 必须填满 `Len` 个 `TAggColor`；`MixBuffer` 的索引从 `SpanAA.x - MinX` 开始。
- `RenderScanLinesCompoundLayered` 是分层版本：每个样式单独渲染到临时层，再按层序合成；成本更高，但层序精确。

---

## 第 8 章 像素格式与混合

### 8.1 `TAggPixelFormatProcessor`

它不是「一个像素」，而是一组函数指针 + 格式参数：

```pascal
Blender: TAggFuncBlender;
CopyPixel, BlendPixel: ...
Pixel, Row: ...
CopyHorizontalLine, BlendHorizontalLine: ...
CopyVerticalLine, BlendVerticalLine: ...
BlendSolidHSpan, BlendSolidVSpan: ...
CopyColorHSpan, BlendColorHSpan: ...
CopyColorVSpan, BlendColorVSpan: ...
CopyFrom, BlendFrom: ...
BlendFromColor, BlendFromLUT: ...
ForEachPixel: ...
GammaDirApply, GammaInvApply: ...
PixelPreMultiply, PixelDeMultiply: ...
```

字段：

- `FStep`：像素步长（字节），通常等于 `PixWidth`；`Attach` 复制源时保留。
- `FOffset`：行内起始偏移；用于把处理器绑定到子矩形。
- `FPixWidth`：单个像素字节数（RGBA32=4，RGB24=3，Gray8=1）。
- `FOrder: TAggOrder`：通道顺序（RGBA/BGRA/ARGB/ABGR）；`Order.r/g/b/a` 是字节偏移。
- `FBlendMode`：仅对使用 `Blender` 的自定义格式有效；普通 `PixelFormatRgba32` 的 `BlendPixel` 直接走 `CopyOrBlendPixRgba`，不看这个字段。

`GetPixelPointer(x,y)`：

```pascal
Result := RenderingBuffer.Row(y) + x * FPixWidth + FOffset;
```

它**不检查 x/y 范围**；调用方保证。

`Attach(PixF, x1,y1,x2,y2)`：

- 把当前处理器绑定到源处理器的子矩形；`RenderingBuffer.Attach` 用源 `Row(y)` 和 stride。
- 负 stride（bottom-up）时选 `y2` 作为起始行；正 stride选 `y1`。
- 子矩形先与源 `(0,0,w-1,h-1)` 求交；无交集返回 False。

`PreMultiply/DeMultiply`：

- 遍历所有像素，按 `Order.a` 取 alpha，把 RGB 乘/除 alpha。
- `PreMultiply` 内部调用 `ForEachPixel(@Self, @PixelPreMultiply)`；`@Self` 是「对象引用变量的地址」，不是对象引用。`Order32PixelPreMultiply` 会通过 `This.Order` 访问字段，因此这里传错 `This`。**这是高风险源码缺陷**；`TAgg2DImage.PreMultiply` 会走到它。
- `PixelFormatUndefined` 创建一个所有函数指针为 nil 的处理器；任何绘制调用都会 AV。它只用于占位。

### 8.2 普通 RGBA32 与自定义混合

| 工厂 | 混合行为 | 用途 |
|---|---|---|
| `PixelFormatRgba32` | `CopyOrBlendPixRgba`：直通 alpha，`dst = src*alpha + dst*(1-alpha)` | `TAgg2D` 默认 `bmAlpha` 路径 |
| `PixelFormatBgra32` | 同上，通道顺序 BGRA | BGRA 缓冲区 |
| `PixelFormatCustomBlendRgba(..., BlendModeAdaptorRgba, order)` | 按 `TAggBlendMode` 查表；源 RGB 先乘 `ca` | `TAgg2D` 非 `bmAlpha` 路径 |
| `PixelFormatRgba32Pre`（若存在） | 预乘格式 | 本仓库 `TAgg2D` 未使用 |
| `PixelFormatAlphaMaskAdaptor` | 用 alpha 遮罩包装另一格式 | 遮罩绘制 |
| `PixelFormatTransposer` | 交换通道/字节序 | 格式转换 |

`BlendModeAdaptorRgba`：

```pascal
CBlendModeTableRgba[BlendMode](This, p,
  (CR * ca + 255) shr 8,
  (Cg * ca + 255) shr 8,
  (CB * ca + 255) shr 8,
  ca, Cover);
```

- 它先把源 RGB 按 `ca` 预乘，再交给 `coRgba*` 系列。
- 所以传给它的 `CR/Cg/CB` 应是**直通颜色**；不要预先乘 alpha，否则双乘变暗。
- `bmAlpha` 在表里是 `nil`；`TAgg2D` 不会把 `bmAlpha` 设给 comp 处理器（`SetBlendMode` 只在非 `bmAlpha` 时用 comp），但如果你手动 `FPixelFormatComp.BlendMode := bmAlpha`，会调用 nil 函数指针。
- 30 种混合模式的公式见第 01 篇；这里只强调输入语义。

### 8.3 像素格式家族

- `PixelFormatRgba32/Bgra32/Argb32/Abgr32`：4 字节，不同通道顺序。
- `PixelFormatRgb24/Bgr24`：3 字节，无 alpha；混合时 alpha 视为 255。
- `PixelFormatGray8`：1 字节灰度；颜色转换用亮度。
- `PixelFormatRgb555/Rgb565`：16 位打包；`PixelFormatRgbPacked` 是通用打包。
- `PixelFormatCubl32`：CUBL（带 cover 的 32 位）？用于特殊混合。
- `PixelFormatAlpha32`：只存 alpha。
- `PixelFormatRgba32Pre` / `Bgra32Pre`：预乘格式；混合公式假定源 RGB 已乘 alpha。
- `PixelFormatRgba32Gamma` / `Bgra32Gamma`：带 gamma 表的格式；读写时做 gamma 映射。
- `PixelFormatTransposer`：把一个格式的通道顺序转成另一个。
- `PixelFormatAlphaMaskAdaptor`：在任意格式上叠 alpha 遮罩。

**选择原则**：

1. 缓冲区字节序 = 工厂顺序；不要用 RGBA 工厂读 BGRA 内存。
2. 半透明源用普通格式 + 直通颜色；预乘格式 + 预乘颜色，二者不能混。
3. 需要 30 种混合模式时用 `PixelFormatCustomBlendRgba`；只需要 source-over 时用普通 `PixelFormatRgba32`，更快。
4. gamma 格式适合在线性空间混合；普通格式在 sRGB 空间混合，半透明边缘会偏暗/偏亮。

---

## 第 9 章 `TAgg2D` 图像管线与源码缺陷

### 9.1 图像对象

```pascal
TAgg2DImage = class
  constructor Create(buffer: PInt8u; W,H: Cardinal; stride: Integer);
  procedure Attach(buffer; W,H; stride);
  procedure PreMultiply;
  procedure DeMultiply;
  property Scanline[index]: Pointer;
  property width/height: Integer;
end;
```

- 只包装 `TAggRenderingBuffer`；**不拥有像素内存**，析构只释放 buffer 对象。
- `stride` 可正可负；负 stride 表示 bottom-up，`Row(0)` 是最后一行。
- `PreMultiply` 固定用 `PixelFormatRgba32`（RGBA 顺序），对 RGBA/BGRA 都能正确乘 alpha（alpha 都在第 4 字节）；对 ARGB/ABGR 会乘错通道。
- `PreMultiply` 走到 `TAggPixelFormatProcessor.PreMultiply` 的 `@Self` 缺陷；实际行为需实测，可能 AV 或写错。

### 9.2 `TAgg2D.RenderImage`

```pascal
FRasterizer.Reset;
FRasterizer.AddPath(FPathTransform);

Mtx := TAggTransAffine.Create(x1,y1,x2,y2, Parl);
Mtx.Multiply(FTransform);
Mtx.Invert;

Interpolator := TAggSpanInterpolatorLinear.Create(Mtx);
if FBlendMode = bmAlpha then
  Agg2DRendererRenderImage(Self, img, FRendererBasePre, Interpolator)
else
  Agg2DRendererRenderImage(Self, img, FRendererBaseCompPre, Interpolator);
```

- 先光栅化当前路径（通常是 `DrawImage` 设置的矩形/平行四边形），再把图像作为 span 填进去。
- `Mtx` 是「目标→源」的逆变换；插值器用它把屏幕坐标映射到图像坐标。
- `FPathTransform` 是当前路径 + 仿射变换；图像只画在路径覆盖区域。
- `FBlendMode=bmAlpha` 用 `FRendererBasePre`；其它用 `FRendererBaseCompPre`。
- 两个 `Pre` 渲染器的像素格式实际都是普通 `PixelFormatRgba32`/`PixelFormatCustomBlendRgba`，**不是预乘格式**（见 9.4）。

### 9.3 滤波器选择

`Agg2DRendererRenderImage`：

1. `ifNoFilter` → `TAggSpanImageFilterRgbaNN`。
2. 否则判断 `Resample`：
   - `irAlways` → True。
   - `irOnZoomOut` 且 `GetScalingAbs(SX,SY)` 任一 > 1.125 → True。
3. `Resample` → `TAggSpanImageResampleRgbaAffine`。
4. 否则 `ifBilinear` → `TAggSpanImageFilterRgbaBilinear`。
5. 否则 `FImageFilterLUT.Diameter=2` → `TAggSpanImageFilterRgba2x2`。
6. 否则 → `TAggSpanImageFilterRgba`（通用 LUT）。

所有分支都用 `TAggSpanConverter` 包一层 `TAggSpanConvImageBlend`，再交给 `TAggRendererScanLineAA`。

### 9.4 预乘语义的矛盾（重要）

源码事实：

- `FPixelFormatPre` 在 `Attach` 里由 `PixelFormatRgba32` 创建（`:503`），与普通 `FPixelFormatProc` 相同；`PixelFormatRgba32` 的 `BlendPixRgba` 是**直通 alpha**公式 `dst = src*alpha + dst*(1-alpha)`。
- `FPixelFormatCompPre` 由 `PixelFormatCustomBlendRgba(..., BlendModeAdaptorRgba, order)` 创建，与 `FPixelFormatComp` 相同；`BlendModeAdaptorRgba` 会把源 RGB 按 `ca` **预乘**一次。
- `TAgg2DImage.PreMultiply` 会把图像 RGB 预先乘 alpha。
- `Agg2DRendererRenderImage` 把图像 span 直接交给这些处理器，没有反预乘。

推论：

- 若图像**不预乘**，`FRendererBasePre`（直通公式）能正确混合；`FRendererBaseCompPre`（adaptor 预乘）也能正确混合（adaptor 补乘一次）。
- 若图像**预乘**，两条路径都会再乘一次 alpha，半透明区域变暗；`FRendererBaseCompPre` 尤其明显。
- 因此，**在 `TAgg2D` 的当前实现里，图像不应调用 `PreMultiply`**；`Pre` 命名是历史遗留，实际格式不是预乘格式。若确实要预乘，必须换成真正的预乘像素格式（`PixelFormatRgba32Pre` 等），并保证渲染器不再次预乘。
- 第 01 篇曾写「图像必须手动预乘」，与本篇源码证据冲突；以本篇为准，后续校验会修正第 01 篇。

这是本仓库最需要实测确认的语义之一。建议用一张 50% alpha 的纯红 RGBA 图，分别在「预乘/不预乘」×「bmAlpha/其它混合模式」四种组合下绘制到白底，读回像素比较。

### 9.5 其它图像缺陷

1. **`case FPixelFormat of pfRGBA/pfBGRA` 无 `else`**：若 `TAgg2D` 用其它格式构造（虽然 `TAggPixelFormat` 只有这两个枚举值，但未来扩展/强转可能），`sg/SB/SI/SA` 未初始化，调用 AV。
2. **`TAggSpanImageFilterRgbaNN` 固定 4 字节源**：不支持 RGB24/Gray8；`TAgg2D` 只对 RGBA/BGRA 构造，暂不触发，但自定义管线要注意。
3. **`TAggSpanConvImageBlend` 4 字节步进**：见 2.3；默认 `bmDestination` + 不透明混合色时跳过，设置非默认值会错位。
4. **`TAgg2DImage.PreMultiply` 的 `@Self`**：见 8.1；可能直接崩溃。
5. **`TAgg2D` 的 `FImageFilterLUT` 默认 Blackman144**：大核 + 每个 span 卷积，图像绘制可能比预期慢很多；`Attach` 会改成 bilinear，但构造后未 Attach 的路径仍是 Blackman。
6. **`TAgg2DImage` 不拥有像素**：图像 buffer 生命周期必须长于绘制；`Attach` 只改指针。

---

## 第 10 章 完整用法

### 10.1 自定义 span 生成器

```pascal
type
  TMySpan = class(TAggSpanGenerator)
  public
    constructor Create(Alloc: TAggSpanAllocator);
    function Generate(x, y: Integer; Len: Cardinal): PAggColor; override;
  end;

function TMySpan.Generate(x, y: Integer; Len: Cardinal): PAggColor;
var
  Span: PAggColor;
  i: Cardinal;
begin
  Span := Allocator.Span;
  for i := 0 to Len - 1 do
    begin
      Span^.Rgba8.r := Byte(x + i);
      Span^.Rgba8.g := Byte(y);
      Span^.Rgba8.b := 0;
      Span^.Rgba8.a := 255;
      Span^.v := (Span^.Rgba8.r * 77 + Span^.Rgba8.g * 150) shr 8;
      inc(Span, SizeOf(TAggColor));
    end;
  Result := Allocator.Span;
end;
```

接线：

```pascal
Alloc := TAggSpanAllocator.Create;
Span := TMySpan.Create(Alloc);
Ren := TAggRendererScanLineAA.Create(RendererBase, Span);
RenderScanLines(Rasterizer, ScanLine, Ren);
```

- 必须填 `v`；否则 `TAggColor.Add` 的亮度会不对。
- 必须按 `SizeOf(TAggColor)` 步进，不是 4。
- `Generate` 返回 `Allocator.Span`，不要返回局部数组。

### 10.2 纯色 + 自定义裁剪

```pascal
Ren := TAggRendererBase.Create(PixF);
Ren.SetClipBox(10, 10, 100, 100);   // 闭区间
Solid := TAggRendererScanLineAASolid.Create(Ren);
Solid.SetColor(AggColor(255, 0, 0, 255));
RenderScanLines(Ras, Sl, Solid);
```

- `SetClipBox` 返回 False 表示无交集；此时 `Ren` 的 clip 是空框，后续绘制全部跳过。
- 若要恢复全图，`Ren.ResetClipping(True)`。

### 10.3 渐变填充

```pascal
Grad := TAggSpanGradient.Create(Alloc, Interpolator,
  TAggGradientX.Create, ColorLUT, 0, 100);
Ren := TAggRendererScanLineAA.Create(RendererBase, Grad);
RenderScanLines(Ras, Sl, Ren);
```

- `Interpolator` 必须绑定一个从屏幕到渐变空间的矩阵；`TAgg2D` 内部用 `FFillGradientInterpolator` 绑定 `FFillGradientMatrix`。
- `ColorLUT` 是 `TAggPodAutoArray`，元素为 `TAggColor`；`Size` 至少 2。
- `D1/D2` 是渐变起止距离，单位像素；`D2-D1 < 1` 会被强制为 1。

### 10.4 图像绘制（推荐路径）

```pascal
Img := TAgg2DImage.Create(@Pixels[0], W, H, W * 4);
try
  Agg.Attach(DestBuffer, DestW, DestH, DestW * 4, pfBGRA);
  Agg.DrawImage(Img, 10, 10, 100, 100);   // 内部设置路径 + RenderImage
finally
  Img.Free;
end;
```

- `TAgg2DImage` 的像素顺序必须与 `TAgg2D` 的 `FPixelFormat` 一致（pfBGRA 用 BGRA）。
- **不要调用 `Img.PreMultiply`**，除非你确认渲染器使用预乘格式（当前 `TAgg2D` 不是）。
- `DrawImage` 的 `Parl` 参数是平行四边形；默认矩形传 nil。
- 图像源 buffer 必须在 `DrawImage` 期间有效。

### 10.5 多裁剪框

```pascal
Multi := TAggRendererMultiClip.Create(PixF);
Multi.AddClipBox(0, 0, 100, 100);
Multi.AddClipBox(100, 0, 200, 100);
Ren := TAggRendererScanLineAA.Create(Multi, SpanGen);
RenderScanLines(Ras, Sl, Ren);
```

- 同一图元会在两个框各画一次；如果框重叠，重叠区域被画两次（混合会加深）。
- `Multi.Bounds` 是所有框的并集；`InBox` 只看当前框。
- 不要在多裁剪框上使用 `Clear` 期望只清当前框；`Clear` 清整幅。

---

## 第 11 章 反例集

### ❌ 按 4 字节步进 `TAggColor` 数组

```pascal
p := PAggColorRgba8(Span);
inc(p, SizeOf(TAggColorRgba8));   // 错：4 字节
```

✅ 按 `SizeOf(TAggColor)`（5 字节）步进，或直接用 `PAggColor` 的 `inc(PtrComp(p), SizeOf(TAggColor))`。

### ❌ 给 `TAggSpanGenerator` 返回局部数组

```pascal
function Generate(...): PAggColor;
var Local: array[0..255] of TAggColor;
begin
  Result := @Local;   // 错：函数返回后失效
end;
```

✅ 返回 `Allocator.Span`，并确保 `Prepare` 已分配足够长度。

### ❌ 忘记 `Span.Free`

`SL.GetBegin` 返回堆对象；`Render` 末尾必须 `Free`。若你自定义渲染器，也要 `try...finally Span.Free`。

### ❌ 把 `TAggScanLineBin` 配 `TAggRendererScanLineAA`

`TAggSpanBin` 没有 `Covers` 字段；`Span.Covers` 读到记录外，轻则颜色错，重则 AV。Bin 用 `TAggRendererScanLineBinSolid`。

### ❌ 认为 `Prepare(u)` 的 `u` 是行数

`RenderScanLines` 传 `MaxX-MinX+2`，是宽度提示；`TAggRendererScanLineAA.Prepare` 把它当 `MaxSpanLength`。不要用它推断行数。

### ❌ 在 `TAgg2D` 图像上调用 `PreMultiply`

当前 `TAgg2D` 的 `Pre` 渲染器不是预乘格式；预乘会让半透明边缘变暗。除非你换成真正的预乘像素格式，否则不要预乘。

### ❌ 用 `PixelFormatRgba32` 读 BGRA 内存

会把红蓝通道交换。BGRA 用 `PixelFormatBgra32`；`TAgg2D.Attach` 的 `pfBGRA` 已选对。

### ❌ 在 `bmAlpha` 时手动把 comp 处理器设为 `bmAlpha`

`CBlendModeTableRgba[bmAlpha] = nil`；调用即 AV。`TAgg2D.SetBlendMode(bmAlpha)` 不会设 comp，但手动设置会。

### ⚠️ `TAggRendererBase.Clear` 忽略裁剪框

`Clear` 清整幅；要只清裁剪区，用 `CopyBar` 或 `BlendBar` 并传裁剪矩形。

### ⚠️ `TAggRendererScanLineAA.Render` 的 multi-clip 会重复绘制

同一 span 在每个裁剪框各画一次；重叠框会叠加混合。要精确一次，改用单框或自己合并框。

### ⚠️ `TAggSpanGradient.Create(Alloc)` 字段未初始化

默认构造只调 `inherited Create(Alloc)`；`FInterpolator/FGradientFunction/FColorFunction/FD1/FD2/FDownscaleShift` 都是未初始化。必须用带参数的构造或手动设全。

### ⚠️ `TAggSpanInterpolatorLinear.Create(SS)` 没有 Transformer

`FTrans=nil`；`SetBegin` 会 `FTrans.Transform` → AV。用 `Create(Trans)` 或先 `Transformer := ...`。

---

## 第 12 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 图像颜色逐像素错位/花屏 | `TAggSpanConvImageBlend` 按 4 字节步进 5 字节 span | 保持 `FImageBlendMode=bmDestination` 且混合色 alpha=255；或修源码 |
| 半透明图像边缘变暗 | 图像已预乘，渲染器又乘一次 alpha | 不要 `PreMultiply`；或换预乘格式并只乘一次 |
| 半透明填充发白/发光 | 用预乘格式但传了直通颜色（或反之） | 统一：直通格式 + 直通色；预乘格式 + 预乘色 |
| 绘制区域被裁掉一块 | `SetClipBox` 用了排他坐标/超出图像 | 用闭区间；`SetClipBox` 会与图像求交 |
| 绘制全被跳过 | `SetClipBox` 返回 False，clip 为空框 | 检查矩形是否在图像内；`ResetClipping(True)` 恢复 |
| 纯色 span 颜色全错 | 把 `TAggScanLineBin` 配了 AA 渲染器 | 换 `TAggRendererScanLineBinSolid` |
| 图像只显示一部分/错行 | 源 stride 不对，或 NN 采样假设 4 字节 | 检查 `TAgg2DImage` 的 stride；RGB24 用 RGB 版本 |
| 大幅缩小出现锯齿/闪烁 | 用了 NN 或 bilinear，未启用 resample | `SetImageResample(irAlways)` 或 `irOnZoomOut` |
| 图像绘制极慢 | 默认 Blackman144 大核，每个 span 卷积 | `SetImageFilter(ifBilinear)` 或按需选核 |
| 渐变只有一色 | `D1=D2` 被强制为 1，或 LUT 只有 1 项 | 设不同 D1/D2；LUT 至少 2 项 |
| 渐变方向不对 | 插值器矩阵未绑定/未更新 | 检查 `Transformer` 和矩阵乘法顺序 |
| `PreMultiply` 崩溃 | `ForEachPixel(@Self, ...)` 传错 `This` | 避免调用；或修源码为 `ForEachPixel(Self, ...)` |
| 多裁剪框重叠处变亮 | 同一 span 在每个框重复混合 | 合并框，或接受叠加语义 |
| `ClearClipBox` 清了整幅 | `CopyBar(0,0,width,height)` + 当前 clip 为全图 | 先设 clip；或改用 `BlendBar` 指定矩形 |

---

## 第 13 章 与相邻分册的衔接

```mermaid
flowchart LR
  R[03 光栅化/扫描线] --> S[04 Span 与渲染器]
  S --> F[05 滤波/模糊/混合]
  S --> U[06 工具与剩余单元]
  S --> A[01 AGG 总览/像素编码]
```

- 上游：第 03 篇输出 `TAggCustomScanLine`；本篇的渲染器消费它。
- 下游：第 05 篇的模糊/滤镜/特殊混合会替换或包装 span generator；像素格式的混合公式在第 01 篇已列。
- 门面：`TAgg2D` 的组合方式见第 01 篇；本篇第 9 章补充图像路径的源码事实。
- 线程安全：`TAggSpanAllocator`、`TAggSpanGenerator`、`TAggRendererBase`、`TAggPixelFormatProcessor` 都不是线程安全的；一个实例不能被多线程同时绘制。每线程独立一套。
- 所有权：`TAggSpanAllocator` 拥有 span 缓冲；`TAggSpanGenerator` 不拥有 allocator；`TAggRendererScanLineAA` 不拥有 renderer/span generator；`TAggRendererBase` 可选拥有 pixel format processor；`TAggScanLine` 迭代器由调用方 Free。

---

## 第 14 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `TAggColor` 的实际大小 | 字段 `Rgba8` + `v` 都是 1 字节 | 编译器对齐可能为 5；若被 packed/对齐改变，所有 span 步进都会错。建议 `SizeOf(TAggColor)` 实测 |
| `TAggSpanConvImageBlend` 步进 | 强转 `PAggColorRgba8` 并按 4 字节递增 | 默认路径跳过；非默认路径是否真的错位，需用多像素 span 实测 |
| `TAgg2DImage.PreMultiply` 的 `@Self` | `ForEachPixel(@Self, @PixelPreMultiply)` | 可能编译为传对象引用（取决于编译器对 `@Self` 的处理），也可能 AV；未运行验证 |
| `TAgg2D` 图像预乘语义 | `FPixelFormatPre` 用 `PixelFormatRgba32` | 命名与实现不一致；四种组合的实际像素结果需实测 |
| `TAggSpanImageFilterRgbaNN` 源步长 | 固定 `x shl 2` | 只对 4 字节紧密行成立；带 padding/负 stride 的行内是否仍连续，取决于 `Row(y)` 实现 |
| `TAggRendererScanLineAA` 的 `Solid` 分支 | `Len<0` 时传 `Covers^` 作为 `Cover` | 若 `Covers=nil`（Bin），会解引用空指针；未做防护 |
| `TAggRendererBase.BlendSolidHSpan` 左侧裁剪 | `inc(Covers, (XMin-x))` | `Covers=nil` 时指针算术未定义；AA 渲染器应保证非 nil |
| `TAggRendererMultiClip` 的 `Clear` | 继承 `TAggRendererBase.Clear` | 只清整幅，不清各框；是否符合多框语义需确认 |
| `TAggSpanGouraud` 的 `d` 扩张 | `DilateTriangle` + 6 边形 | 扩张量与颜色插值坐标的精确关系未逐行核对；大 `d` 可能改变覆盖 |
| `TAggSpanGradient` 默认构造 | 只调 `inherited Create(Alloc)` | 未初始化字段的具体值取决于对象内存；不要依赖 |
| `TAggSpanInterpolatorLinear.Create(SS)` | 未创建 `FTrans` | 直接使用会 AV；是否所有调用点都传 `Trans`，需全局检查 |
| `TAggRendererScanLineAA.Prepare` 的 `u` | 传给 `SpanGen.Prepare` | 若 span 长度大于 `u`，allocator 会扩容；但某些生成器可能假设 `u` 精确 |

---

## 第 15 章 结语

本层是「覆盖率变成颜色」的枢纽。记住六条铁律：

1. **`TAggColor` 是 5 字节**：4 字节 RGBA + 1 字节亮度；任何步进都按 `SizeOf(TAggColor)`。
2. **生成器只填颜色**：`Generate(x,y,Len)` 返回连续 `Len` 个颜色；裁剪由渲染器做。
3. **插值器必须绑定变换**：`Create(Trans)` 或手动 `Transformer`；`SetBegin` 用像素坐标，内部转 24.8。
4. **裁剪框闭区间**：`SetClipBox` 会夹到图像并可能返回 False；`Clear` 忽略裁剪。
5. **像素格式与颜色语义要配对**：直通格式 + 直通色；预乘格式 + 预乘色；`bmAlpha` 不能给 comp 表。
6. **图像路径有历史矛盾**：`TAgg2D` 的 `Pre` 渲染器不是预乘格式；默认不要 `PreMultiply`，除非你换掉整条格式链。

这六条不违反，替换 span generator、加自定义滤镜、换像素格式、做多裁剪框都不会破坏 AGG 的语义。
