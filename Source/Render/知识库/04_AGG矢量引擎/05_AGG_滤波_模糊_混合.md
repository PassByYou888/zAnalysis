> **定位**：本册讲 AGG 的五类“后处理/辅助”能力：图像滤波核（`TAggImageFilter*`）、整体模糊（`TAggStackBlur` / `TAggRecursiveBlur`）、Gamma LUT（`TAggGammaLUT`）、Alpha 遮罩（`TAggAlphaMask*` + 像素格式适配器）、图案滤波与渐变 LUT。  
> **承诺**：读完本篇，不需要打开 `Z.Agg.ImageFilters.pas`、`Z.Agg.Blur.pas`、`Z.Agg.GammaLUT.pas`、`Z.Agg.AlphaMaskUnpacked8.pas`、`Z.Agg.PixelFormatAlphaMaskAdaptor.pas`、`Z.Agg.PatternFiltersRgba.pas`、`Z.Agg.GradientLut.pas` 也能正确选核、调半径、接遮罩、建渐变。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为编写时实际位置。

---

## 第 0 章 快速定位

### 0.1 这些模块在管线中的位置

```mermaid
flowchart TB
  IMG[源图像] --> FILTER[SpanImageFilter / Resample<br/>采样+卷积]
  FILTER --> SPAN[颜色 span]
  SPAN --> REN[RendererScanLine]
  REN --> PF[PixelFormatProcessor]
  PF --> MASK[AlphaMaskAdaptor<br/>可选]
  MASK --> OUT[目标缓冲]

  BLUR[StackBlur / RecursiveBlur] -.直接改缓冲.-> OUT
  GAMMA[GammaLUT] -.改颜色值.-> PF
  GRAD[GradientLut] --> SPAN
  PAT[PatternFilter] --> FILTER
```

它们不是一条固定流水线，而是四类可插拔能力：

1. **滤波核**：决定“一个目标像素从源图像哪些像素、各取多少权重”。
2. **模糊**：直接对整幅像素做 O(N) 的 box/Gaussian 近似，不经过 span。
3. **Gamma LUT**：在颜色值域做幂映射，和光栅化器的覆盖率 gamma 不是一回事。
4. **Alpha 遮罩**：在像素格式层把绘制结果的 alpha 再乘一个遮罩值。
5. **渐变/图案 LUT**：给 span generator 提供颜色表或图案采样。

### 0.2 核心类型速查

| 类型 / 单元 | 职责 | 关键点 |
|---|---|---|
| `TAggCustomImageFilter` | 滤波核抽象 | `radius` + `CalculateWeight(x)` |
| `TAggImageFilterLUT` | 把核离散成 16 位权重表 | 14 位定点，256 个相位，直径 `2*Ceil(radius)` |
| `TAggImageFilter` | 持有一个核并计算 LUT | 不拥有核对象 |
| `TAggImageFilterBilinear` | 双线性 | 半径 1，权重 `1-x` |
| `TAggImageFilterHanning` | Hanning | 半径 1，`0.5+0.5*cos(pi*x)` |
| `TAggImageFilterHermite` | Hermite | 半径 1，`(2x-3)x^2+1` |
| `TAggImageFilterQuadric` | Quadric | 半径 1.5，分段二次 |
| `TAggImageFilterBicubic` | Bicubic | 半径 2，三次 B 样条 |
| `TAggImageFilterCatrom` | Catmull-Rom | 半径 2，有负瓣/振铃 |
| `TAggImageFilterMitchell` | Mitchell | 半径 2，B=C=1/3 |
| `TAggImageFilterSpline16/36` | Spline | 半径 2 / 3 |
| `TAggImageFilterGaussian` | Gaussian | 半径 2，`exp(-2x^2)*sqrt(2/pi)` |
| `TAggImageFilterBessel` | Bessel | 半径 3.2383 |
| `TAggImageFilterSinc/Lanczos/Blackman` | 窗化 sinc | 半径 ≥2，可到 144 |
| `TAggSpanImageFilterRgbaNN` | 最近邻 | 固定 4 字节源 |
| `TAggSpanImageFilterRgbaBilinear` | 双线性 | 4 抽头，固定 4 字节源 |
| `TAggSpanImageFilterRgba2x2` | 2x2 核 | 用 LUT 的 2x2 相位 |
| `TAggSpanImageFilterRgba` | 通用 LUT 卷积 | 直径可到 288，极慢 |
| `TAggSpanImageResampleRgbaAffine` | 仿射重采样 | 按缩放调核宽 |
| `TAggStackBlur` | 栈式 box 模糊 | `radius: Cardinal`，O(N)，大半径有坑 |
| `TAggRecursiveBlur` | 递归 Gaussian 近似 | `radius: Double`，O(N) |
| `TAggGammaLUT` | 可变位宽 Gamma 表 | 方向/逆向两张表 |
| `TAggGammaLUT8` | 8 位 Gamma 表 | 固定 256 项 |
| `TAggCustomAlphaMask` | 遮罩抽象 | 取通道/亮度作为 0..255 |
| `TAggAlphaMaskUnpacked8` | 8 位遮罩实现 | step/offset 支持子矩形 |
| `TAggPixelFormatProcessorAlphaMaskAdaptor` | 像素格式遮罩包装 | 在混合时乘遮罩 |
| `TAggPatternFilterNN/BilinearRgba` | 图案采样 | 高分辨率坐标 24.8 |
| `TAggGradientLut` | 多色标渐变 LUT | SVG 风格 offset，0..1 |

---

## 第 1 章 图像滤波核与 LUT

### 1.1 `TAggCustomImageFilter`

```pascal
TAggCustomImageFilter = class
  constructor Create; virtual;
  function CalculateWeight(x: Double): Double; virtual; abstract;
  property radius: Double read GetRadius write SetRadius;
end;
```

- `x` 是**归一化距离**：`x = |dx| / radius`，范围通常 0..1；有些核在 `x > 1` 时返回 0。
- `CalculateWeight` 返回浮点权重，可正可负（Catrom/Bicubic/Lanczos 有负瓣）。
- `radius` 是核的支持半径（像素）；`SetRadius` 默认空实现，只有 Sinc/Lanczos/Blackman 重写。
- 核对象不持有图像，也不做边界处理；边界由 SpanImageFilter 用背景色处理。

### 1.2 `TAggImageFilterLUT`

常量：

```
CAggImageFilterShift = 14;   // 16384
CAggImageFilterSize  = 16384;
CAggImageFilterMask  = 16383;
CAggImageSubpixelShift = 8;  // 256 个相位
CAggImageSubpixelSize  = 256;
```

构造/计算：

```pascal
constructor Create; overload;
constructor Create(Filter: TAggCustomImageFilter; Normalization: Boolean = True);
procedure Calculate(Filter: TAggCustomImageFilter; Normalization: Boolean = True);
property radius: Double;      // 只读
property Diameter: Cardinal;  // 2*Ceil(radius)
property Start: Integer;      // -(Diameter div 2 - 1)
function WeightArray: PInt16;
```

计算步骤：

1. `ReallocLut(radius)`：`Diameter := Ceil(radius)*2`，`Start := -(Diameter div 2 - 1)`。
2. 对 256 个相位 `i`，对 `Diameter` 个抽头 `j`，计算 `Filter.CalculateWeight((j - Diameter/2 + 0.5 + i/256) / radius)`，乘 16384 后存 `Int16`。
3. `Normalize`：逐相位把 `Diameter` 个权重之和强制为 16384；舍入误差用“左右交替 ±1”修正。
4. 镜像：`Pivot := Diameter shl 7`，把 `Pivot` 右侧的权重抄到左侧对称位置，保证相位连续。
5. 首尾对齐：`WeightArray[0] := WeightArray[Diameter*256 - 1]`，让周期边界连续。

要点：

- **权重是 16 位有符号**，负瓣合法；累加时用 32 位，最后右移 14。
- **每个相位的权重和恰好 16384**，所以 `sum(weight * pixel) >> 14` 不会整体偏亮/偏暗。
- `Diameter` 最小 2（`Ceil(radius)` 至少 1，因为所有核半径 ≥1）；没有 1 抽头的核。
- `Start` 是采样起点的相对偏移；SpanImageFilter 用它把 `LoRes` 平移到核的左边界。
- **LUT 首尾权重相等**只保证周期连续性；采样越界仍由 SpanImageFilter 回退到背景色，不是自动 wrap。
- `Create(Filter)` 只保存 `FFilterFunction` 指针，不复制、不释放；核对象生命周期由调用方管理。
- `Calculate` 可以换核重算；`FMaxSize` 只增不减，换小核不会释放多余内存。
- `TAggImageFilterLUT.Create` 默认构造的 `FRadius=0`、`FDiameter=0`、`FWeightArray=nil`；直接 `WeightArray^` 会 AV。必须先 `Calculate`。

### 1.3 滤波核公式表

| 类 | 半径 | 权重公式（x 为归一化距离） | 特点 |
|---|---|---|---|
| Bilinear | 1.0 | `1 - x` | 2 抽头，最平滑 |
| Hanning | 1.0 | `0.5 + 0.5*cos(pi*x)` | 窗函数，旁瓣小 |
| Hamming | 1.0 | `0.54 + 0.46*cos(pi*x)` | 窗函数，比 Hanning 稍锐 |
| Hermite | 1.0 | `(2x-3)x^2 + 1` | 三次 Hermite，锐利 |
| Quadric | 1.5 | `x<0.5: 0.75-x^2`；`x<1.5: 0.5*(x-1.5)^2` | 分段二次 |
| Bicubic | 2.0 | `(Pow3(x+2)-4Pow3(x+1)+6Pow3(x)-4Pow3(x-1))/6` | B 样条，平滑 |
| Catrom | 2.0 | `x<1: 0.5*(2+x^2*(-5+3x))`；`x<2: 0.5*(4+x*(-8+x*(5-x)))` | 锐利，有负瓣 |
| Mitchell | 2.0 | B=C=1/3 的三次核 | 折中，负瓣较小 |
| Spline16 | 2.0 | 分段三次 | 高质量 |
| Spline36 | 3.0 | 分段三次 | 更高质量 |
| Gaussian | 2.0 | `exp(-2x^2)*sqrt(2/pi)` | 平滑，无负瓣 |
| Bessel | 3.2383 | `x=0: pi/4`；否则 `Besj(pi*x,1)/(2x)` | Kaiser/Bessel 窗 |
| Sinc | r≥2 | `x=0: 1`；否则 `sin(pi*x)/(pi*x)` | 理想低通，有负瓣/振铃 |
| Lanczos | r≥2 | `sinc(x)*sinc(x/r)` | 窗化 sinc，常用 3 |
| Blackman | r≥2 | `sinc(x)*(0.42+0.5cos(x/r)+0.08cos(2x/r))` | 最强旁瓣抑制，144 很慢 |
| Kaiser | 1.0 | `I0(a*sqrt(1-x^2))/I0(a)`，a=6.33 | 窗函数 |

`TAggImageFilterSinc36/64/100/144/196` 是固定半径的 Sinc 子类；`TAggImageFilterBlackman144` 是半径 144 的 Blackman。半径越大，核直径越大，`TAggSpanImageFilterRgba` 每像素抽头数越多。

### 1.4 选核建议

| 场景 | 推荐 | 理由 |
|---|---|---|
| 快速预览/像素风 | NN | 最快，硬边 |
| 普通缩放 | Bilinear | 2 抽头，性价比最高 |
| 高质量缩小 | Bicubic / Spline36 | 平滑，负瓣可控 |
| 需要锐利 | Catrom / Hermite | 负瓣增强边缘 |
| 大幅缩小、抗混叠 | Blackman144 / Lanczos3 | 大核低通，避免走样 |
| 放大 | Bilinear / Bicubic | 大核对放大无益，只增成本 |
| 实时 UI | Bilinear / NN | 避免大核卡顿 |

---

## 第 2 章 图像 Span 滤波

### 2.1 共同基类

`TAggSpanImageFilter` 持有：

```pascal
SourceImage: TAggRenderingBuffer;
BackColor: TAggColor;
Interpolator: TAggSpanInterpolator;
Filter: TAggImageFilterLUT;
FilterDeltaXDouble/Float/Integer, FilterDeltaYDouble/Float/Integer;
```

`SetFilterOffset(dx,dy)` 默认 `(0.5,0.5)`；它把“像素中心”偏移拆成整数部分和子像素部分，采样时先减整数偏移，再用子像素做相位。

`GetBackgroundColor` 返回 `BackColor`；越界像素用背景色参与卷积，而不是 clamp/重复边缘。

### 2.2 NN

`TAggSpanImageFilterRgbaNN.Generate`：

```pascal
Interpolator.SetBegin(x + FilterDeltaXDouble, y + FilterDeltaYDouble, Len);
repeat
  Interpolator.Coordinates(@x, @y);
  x := ShrInt32(x - FilterDeltaXInteger, CAggImageSubpixelShift);
  y := ShrInt32(y - FilterDeltaYInteger, CAggImageSubpixelShift);
  if (x >= 0) and (y >= 0) and (x < width) and (y < height) then
    Span^ := Pixel(Row(y), x)   // 4 字节源
  else
    Span^ := BackColor;
  inc(Span, SizeOf(TAggColor));
  Interpolator.IncOperator;
until Len = 0;
```

- 固定 `x shl 2` 取源，只支持 4 字节/像素；RGB24/Gray8 用对应版本。
- 越界返回背景色，不 clamp。
- 坐标右移 8 位，取整是算术右移（负数向下取整），与 `PolyCoord` 的向零截断不同。

### 2.3 Bilinear

`TAggSpanImageFilterRgbaBilinear`：

- 4 抽头：`(x0,y0),(x1,y0),(x0,y1),(x1,y1)`。
- 权重：`(256-fx)*(256-fy)`, `fx*(256-fy)`, `(256-fx)*fy`, `fx*fy`；总和 65536。
- 结果右移 16 位；每个通道独立，包括 alpha。
- 边界判断：`x0 >= 0 and y0 >= 0 and x0 < width-1 and y0 < height-1`；**最后一行/列不采样**，直接回退背景色。这是源码的严格小于，不是 clamp。
- 固定 4 字节源。

### 2.4 2x2 LUT

`TAggSpanImageFilterRgba2x2`：

- 仍然只读 4 个像素，但权重来自 `Filter.WeightArray` 的 2x2 相位；适合 `Diameter=2` 的核。
- 若传入 `Diameter>2` 的 LUT，它仍只取 4 个抽头，权重表布局按 2x2 解释，结果没有意义。
- 边界条件同样是 `LoRes.x < Max.x` / `LoRes.y < Max.y`，右/下边缘回退背景。
- 比 Bilinear 多一层 LUT 间接，速度略慢；优势是可以用 Hanning/Hermite 等 2 抽头核。

### 2.5 通用 LUT 卷积

`TAggSpanImageFilterRgba`：

- 对每个目标像素，按 `Filter.Diameter` 个抽头在 x/y 两方向做可分离卷积（源码是二维循环）。
- 权重来自 `Filter.WeightArray`，相位由子像素坐标决定。
- 每个抽头都检查源边界；越界用背景色。
- 累加 32 位，最后右移 14；alpha 也参与卷积。
- 半径 144 时每像素 288×288 抽头（可分离后 288+288），仍然很慢；不要在大图上实时用。

### 2.6 仿射重采样

`TAggSpanImageResampleRgbaAffine`：

- 与通用 LUT 的区别是核宽随缩放比调整：缩小时核覆盖更多源像素，放大时核变窄。
- 适合大幅缩小；`TAgg2D` 在 `irAlways` 或 `irOnZoomOut` 且缩放 >1.125 时启用。
- 只支持仿射；透视要用透视插值器 + 对应的透视重采样类（若存在）。
- 仍然固定 4 字节源；RGB24/Gray8 没有对应 resample 类。

### 2.7 源格式与步进

| 类 | 源格式 | 行内步进 |
|---|---|---|
| `...RgbaNN/Bilinear/2x2/Rgba` | 4 字节 RGBA/BGRA | 固定 4 |
| `...Rgb` | 3 字节 RGB/BGR | 固定 3 |
| `...Gray` | 1 字节灰度 | 固定 1 |
| `...ResampleRgbaAffine` | 4 字节 | 固定 4 |

- 所有类都用 `SourceImage.Row(y)` 取行首，行内按固定字节步进；**不支持带 padding 的行内布局**。
- `stride` 可以负；`Row(y)` 已处理，但行内仍假设紧密。
- `Order` 参数决定 4 字节内的 r/g/b/a 偏移；源是 BGRA 时传 `CAggOrderBgra`。

---

## 第 3 章 整体模糊

### 3.1 `TAggStackBlur`

```pascal
constructor Create;
procedure Blur(img: TAggPixelFormatProcessor; radius: Cardinal);
```

实现：

```pascal
BlurX(img, radius);
PixelFormatTransposer(Img2, img);
BlurX(Img2, radius);   // 转置后再次水平模糊 = 垂直模糊
```

- `BlurX` 是水平栈式 box 模糊；先复制左右边缘像素 `radius` 次，再用滑动窗口 `Sum/SumIn/SumOut` 更新。
- 权重是三角形（`radius+1` 中心，向两侧递减），不是严格均值；`GStackBlur8Mul/Shr` 用整数乘移代替除。
- `radius < 1` 直接 Exit（无操作）。
- **`radius >= 255` 是坑**：`GStackBlur8Mul` 只有 0..254 项，源码在 `radius >= 255` 时把 `MulSum=0, ShrSum=0`，`CalculatePixel` 得到全 0 → 整幅变黑。类方法没有像全局函数那样 clamp 到 254。
- `radius` 越大，模糊越强，但成本基本不变（O(N)）；内存是 `w + 2*radius+1` 个 `TAggColor`。
- 边缘策略是复制第一/最后一个像素，不是镜像/背景；大半径会在边缘产生“拖尾”。
- 同时模糊 alpha；透明背景图会出现颜色晕开（因为 RGB 和 A 独立平均）。

### 3.2 `TAggRecursiveBlur`

```pascal
constructor Create;
procedure Blur(img: TAggPixelFormatProcessor; radius: Double);
```

实现同样是 `BlurX + Transpose + BlurX`，但 `BlurX` 是 4 阶递归 Gaussian 近似：

```
s := radius * 0.5;
if s < 2.5 then q := 3.97156 - 4.14554*sqrt(1 - 0.26891*s)
else q := 0.98711*s - 0.96330;

q2 := q^2; q3 := q2*q;
b0 := 1/(1.578250 + 2.444130*q + 1.428100*q2 + 0.422205*q3);
b1 := 2.44413*q + 2.85619*q2 + 1.26661*q3;
b2 := -1.42810*q2 - 1.26661*q3;
b3 := 0.422205*q3;
b  := 1 - (b1+b2+b3)*b0;
b1 := b1*b0; b2 := b2*b0; b3 := b3*b0;
```

然后用 `FSum1/FSum2` 两个状态数组，对每行做前向/后向递归，输出 `b*c + b1*c1 + b2*c2 + b3*c3`。

- `radius < 0.62` 直接 Exit；`width < 3` Exit。
- `radius` 是像素单位，`s=radius/2` 是高斯 sigma 近似；半径越大，q 越大。
- 成本 O(N)，与半径无关；比 StackBlur 更接近真正高斯，边缘更自然。
- 同样独立模糊 alpha，透明背景会晕色。
- 递归初始状态用首像素填充，边缘会有轻微暗角/拖尾；大半径更明显。

### 3.3 全局各向异性 StackBlur

```pascal
procedure StackBlurGray8(img: TAggPixelFormatProcessor; RX, RY: Cardinal);
procedure StackBlurRgb24(img: TAggPixelFormatProcessor; RX, RY: Cardinal);
procedure StackBlurRgba32(img: TAggPixelFormatProcessor; RX, RY: Cardinal);
```

- `RX/RY` 是水平/垂直半径，可不同；适合运动模糊、方向模糊。
- 直接操作 `GetPixelPointer` + `Order`，支持 1/3/4 字节格式（函数名是历史命名）。
- `RX/RY > 254` 会 clamp 到 254；不会出现 StackBlur 类的全黑坑。
- 每个通道独立，包括 alpha；同样有透明边缘晕色。
- 只处理 `RX>0` 的方向；`RX=0` 跳过水平，`RY=0` 跳过垂直。
- 边界复制首/末像素。

### 3.4 Stack vs Recursive

| 维度 | `TAggStackBlur` | `TAggRecursiveBlur` |
|---|---|---|
| 半径类型 | `Cardinal` | `Double` |
| 算法 | 栈式三角核 | 4 阶递归 Gaussian |
| 成本 | O(N)，与半径无关 | O(N)，与半径无关 |
| 边缘 | 复制首像素，拖尾明显 | 递归初值，暗角/拖尾 |
| 大半径 | ≥255 变黑（坑） | 无硬上限 |
| 质量 | 近似 box，频域旁瓣 | 更接近高斯 |
| 各向异性 | 类方法只支持等比；全局函数支持 RX/RY | 类方法只支持等比 |
| alpha | 独立模糊 | 独立模糊 |

### 3.5 透明图的预乘问题

- 模糊 RGB 和 A 独立平均，等价于对“直通颜色”做线性平均；半透明边缘会出现“颜色从透明区渗入”的晕圈。
- 正确做法：先把图像预乘 alpha，模糊预乘颜色，再反预乘；或者只在完全不透明的区域模糊。
- 源码没有自动预乘；`TAgg2DImage.PreMultiply` 本身有缺陷（见第 04 篇），不要直接依赖。

---

## 第 4 章 Gamma LUT

### 4.1 三种“gamma”不要混

| 名称 | 作用对象 | 位置 | 公式/表 |
|---|---|---|---|
| 光栅化器 gamma | 覆盖率 0..255 | `TAggRasterizerScanLineAA.Gamma` | `FGamma[Cover]`，见第 03 篇 |
| `TAggGammaLUT` | 颜色值 0..2^N-1 | 像素格式/颜色转换 | `Power(x, Gamma)` 方向表 + 逆表 |
| 像素格式 gamma | 读写像素时 | `ApplyGammaDir/Inv` | 用 `TAggGamma` 接口 |

它们不能互相替代：

- 光栅化器 gamma 只改“边缘覆盖率→alpha”，不改颜色值；适合文字/线条的视觉粗细补偿。
- `TAggGammaLUT` 改“颜色值→颜色值”，适合在线性空间/显示空间之间转换。
- 像素格式 gamma 是 IO 层的映射，可能每次读写都查表。

### 4.2 `TAggGammaLUT`

```pascal
constructor Create(GammaShift: Int8u = 8; HiResShift: Int8u = 8); overload;
constructor Create(GammaValue: Double; GammaShift: Int8u = 8; HiResShift: Int8u = 8); overload;
property Gamma: Double;
function GetDir(Value: Cardinal): Cardinal;
function GetInv(Value: Cardinal): Cardinal;
```

- `GammaShift` 是输入位宽（默认 8 → 256 项）；`HiResShift` 是输出位宽（默认 8）。
- `FDirGamma` 大小 `FGammaSize * (HiResShift div 8)` 字节；`FInvGamma` 大小 `FHiResSize * (GammaShift div 8)` 字节。
- 方向表：`Dir[i] = round(Power(i / (2^GammaShift-1), Gamma) * (2^HiResShift-1))`。
- 逆表：`Inv[i] = round(Power(i / (2^HiResShift-1), 1/Gamma) * (2^GammaShift-1))`。
- `Gamma=0` 是退化：方向表全部为最大值，逆表全 0；不要用 0 做“恒等”。
- `Gamma=1` 是恒等；`Gamma>1` 变暗（幂函数在 [0,1] 下降更快）；`Gamma<1` 变亮。
- 默认构造 `Create(8,8)` **不计算幂**，直接建恒等表（`Dir[i]=i*256`，`Inv[i]=i`）；`Create(GammaValue)` 才按幂重算。
- `GetDir` 的 `Value` 必须 `< 2^GammaShift`；`GetInv` 的 `Value` 必须 `< 2^HiResShift`；源码不做范围检查。
- `GammaChanged` 里每个赋值都包 `try...except end`，溢出/非法值被静默吞掉，表项保留旧值；这是“不抛异常”的代价。

### 4.3 `TAggGammaLUT8`

- 固定 8 位输入/输出，`FDirGamma/FInvGamma: array[0..255]`。
- `Create` 默认恒等；`Create(GammaValue)` 按 `Power(i/255, Gamma)*255` 重算。
- 比 `TAggGammaLUT` 少一层位宽分支，适合纯 8 位管线。

### 4.4 `ApplyGammaDir/Inv`

`TAggPixelFormatProcessor` 提供：

```pascal
procedure ApplyGammaDir(Gamma: TAggGamma; Order: TAggOrder);
procedure ApplyGammaInv(Gamma: TAggGamma; Order: TAggOrder);
```

- 它们遍历整个缓冲区，对指定 `Order` 的通道做 `Gamma.GetDir/GetInv`。
- 不是绘制时自动混合；是显式的全图后处理。
- 只改颜色通道，不改 alpha（除非你把 alpha 也当通道传）。
- 对 16 位/32 位格式，`Gamma` 的位宽要匹配；`TAggGammaLUT8` 只能用于 8 位。

---

## 第 5 章 Alpha 遮罩

### 5.1 `TAggCustomAlphaMask`

```pascal
procedure Attach(RenderingBuffer: TAggRenderingBuffer); virtual; abstract;
function MaskFunction: TAggFuncMaskCalculate; virtual; abstract;
function Pixel(x, y: Integer): Int8u; virtual; abstract;
function CombinePixel(x, y: Integer; val: Int8u): Int8u; virtual; abstract;
procedure FillHSpan(x, y: Integer; Dst: PInt8u; NumPixel: Integer); virtual; abstract;
procedure CombineHSpan(x, y: Integer; Dst: PInt8u; NumPixel: Integer); virtual; abstract;
procedure FillVSpan(...); virtual; abstract;
procedure CombineVSpan(...); virtual; abstract;
```

语义：

- `MaskFunction(p)` 把遮罩缓冲的一个字节转成 0..255 的遮罩值。
- `FillHSpan` 把遮罩值**直接写入** `Dst`（覆盖），用于“纯色 + 遮罩”路径。
- `CombineHSpan` 把 `Dst` 里已有的 cover 与遮罩值**相乘**，用于“已有 AA cover + 遮罩”路径。
- `Pixel` 读单个遮罩值；`CombinePixel(x,y,val)` 返回 `(255 + val*mask) >> 8`，即四舍五入的 `val*mask/255`；越界返回 0。
- 所有 span 方法在 y 越界时把 `Dst` 清零；x 越界部分补 0。

### 5.2 `TAggAlphaMaskUnpacked8`

```pascal
constructor Create(MaskF: TAggFuncMaskCalculate; AStep: Cardinal = 1; AOffset: Cardinal = 0);
constructor Create(RenderingBuffer: TAggRenderingBuffer; MaskF: ...; AStep=1; AOffset=0);
procedure Attach(RenderingBuffer);
```

- `Step` 是遮罩缓冲的像素步长（字节），`Offset` 是行内起始偏移；用于从多通道图里取某一个通道。
- `Row(y) + (x*Step + Offset)` 定位遮罩字节；`Step=4` 可取 RGBA 的某个通道。
- `FillHSpan` 对 x 越界补 0；y 越界整段 0。
- `CombineHSpan` 同样补 0，然后把 `Covers^ := (Covers^ * mask) >> 8`（源码用 `(255 + val*mask) >> 8` 的四舍五入形式）。
- `Attach` 只换 buffer，不重算 step/offset；子矩形要用 `TAggRenderingBuffer.Attach` 后的 `Row` 再包一层。

### 5.3 预定义遮罩

| 类 | 取哪个通道 |
|---|---|
| `TAggAlphaMaskGray8` | 灰度值 |
| `TAggAlphaMaskRgb24Red/Green/Blue` | RGB24 对应通道 |
| `TAggAlphaMaskRgb24Gray` | RGB24 亮度 |
| `TAggAlphaMaskRgba32Red/Green/Blue/Alpha` | RGBA32 对应通道 |
| `TAggAlphaMaskArgb32...` | ARGB32 对应通道 |
| `TAggAlphaMaskBgra32...` | BGRA32 对应通道 |
| `TAggAlphaMaskAbgr32...` | ABGR32 对应通道 |
| `TAggAlphaMaskBgr24...` | BGR24 对应通道 |

- 这些类只是把 `MaskFunction` 指向对应的取字节函数；`Step` 默认等于像素字节数（构造里设置）。
- `Rgb24Gray` 用亮度公式；具体权重在源码 `Rgb24GrayMask`。
- 遮罩图本身的 alpha 不会自动参与；要 alpha 就用 `...Alpha` 类。

### 5.4 `TAggPixelFormatProcessorAlphaMaskAdaptor`

```pascal
constructor Create(PixelFormat: TAggPixelFormatProcessor; Mask: TAggCustomAlphaMask);
```

它继承 `TAggPixelFormatProcessor`，把绘制调用转给内层像素格式，但在 span 层先乘遮罩：

- `CopyHorizontalLine`：**不是拷贝**，而是 `Mask.FillHSpan` + 内层 `BlendSolidHSpan`；即使你调 `Copy` 也会混合。
- `BlendHorizontalLine`：`IniTAggSpan`（填 255）→ `Mask.CombineHSpan` → 内层 `BlendSolidHSpan`。**传入的 `Cover` 参数被丢弃**；这是源码缺陷：半透明线经过遮罩适配器会变成全强度（只受遮罩影响）。
- `BlendVerticalLine`：同上，`Cover` 也丢弃。
- `BlendSolidHSpan/VSpan`：`IniTAggSpan(length, Covers)` 复制已有 covers，再 `CombineHSpan` 乘遮罩；内层收到合成后的 covers，`Cover` 参数不再单独使用。
- `BlendColorHSpan/VSpan`：`Covers<>nil` 时复制并乘遮罩；`Covers=nil` 时 `FillHSpan` 生成遮罩 covers；内层 `BlendColorHSpan` 收到合成 covers + 原 `Cover`。
- `BlendPixel`：`Mask.CombinePixel(x,y,Cover)` 后再调内层；越界遮罩为 0，等于不画。
- `ReallocSpan` 按 `length + CSpanExtraTail(256)` 扩容；`IniTAggSpan` 不检查 `length=0`，0 长度时 `FillChar` 0 字节、内层可能仍被调用。
- 析构释放 `FSpan`，不拥有 `FPixelFormats`/`FMask`；调用方保证它们生命周期。

### 5.5 遮罩与裁剪的关系

- 遮罩是**像素级 alpha 调制**，不是几何裁剪；它不会改变 span 的 x/Len。
- 遮罩缓冲的尺寸不必与目标缓冲相同；越界部分按 0 处理（不画）。
- 遮罩的 `Step/Offset` 必须与遮罩缓冲的实际布局匹配；错一步会取到相邻通道。
- 遮罩适配器本身不做 clip；内层像素格式仍有自己的 clip。

---

## 第 6 章 图案滤波

### 6.1 `TAggPatternFilter`

```pascal
function Dilation: Cardinal; virtual; abstract;
procedure PixelLowResolution(Buf: Pointer; p: PAggColor; x, y: Integer); virtual; abstract;
procedure PixelHighResolution(Buf: Pointer; p: PAggColor; x, y: Integer); virtual; abstract;
```

- `Buf` 是“行指针数组”：`PPAggRgba8`，每行指向 `TAggRgba8` 数组；没有宽高字段。
- `x,y` 在高分辨率版本里是 **24.8 子像素坐标**（`CAggLineSubpixelShift=8`）；低分辨率版本是整数像素。
- `Dilation` 是滤波需要的额外边界：NN 为 0，Bilinear 为 1；调用方要保证 `Buf` 至少有 `width+Dilation`、`height+Dilation` 的行/列，否则高分辨率采样会越界。
- `PixelLowResolution` 直接取 `Buf[y][x]`；`PixelHighResolution` 按子像素做双线性。

### 6.2 NN 与 Bilinear

| 类 | Dilation | 行为 |
|---|---|---|
| `TAggPatternFilterNN` | 0 | 直接取整像素，无插值 |
| `TAggPatternFilterBilinearRgba` | 1 | 4 抽头双线性，RGBA |
| `TAggPatternFilterBilinearGray8` | 1 | 继承 RGBA 版本，只重写高分辨率路径；按灰度读 |

Bilinear 高分辨率：

```
LowRes = (x >> 8, y >> 8)
fx = x and 255; fy = y and 255
p00 = Buf[LowRes.y][LowRes.x]
p10 = Buf[LowRes.y][LowRes.x+1]
p01 = Buf[LowRes.y+1][LowRes.x]
p11 = Buf[LowRes.y+1][LowRes.x+1]

r = (256-fx)*(256-fy)*p00.r + fx*(256-fy)*p10.r
  + (256-fx)*fy*p01.r + fx*fy*p11.r
  + 32768
r >>= 16
```

- 初值 `CAggLineSubpixelSize^2 div 2 = 32768` 用于四舍五入。
- 每个通道独立，包括 alpha。
- **右/下边界没有检查**：`LowRes.x+1`、`LowRes.y+1` 可能越界；靠 `Dilation` 预留的 border 保证安全。
- 低分辨率路径不做插值，适合 1:1 图案。

### 6.3 图案缓冲的构造

源码没有提供“从 `TAggRenderingBuffer` 建 pattern buffer”的辅助函数；调用方要自己：

1. 分配 `height + Dilation` 个行指针。
2. 每行指向 `width + Dilation` 个 `TAggRgba8`。
3. 填充图案，并在右/下复制边缘或 wrap，保证 Bilinear 的 `+1` 不越界。
4. 传给 `TAggSpanPattern` 的 `Buf` 指针。

如果图案需要 repeat/reflect，wrap 在填充阶段做，不在 `PixelHighResolution` 里做。

---

## 第 7 章 颜色转换（字节重排，不是色彩空间）

### 7.1 `ColorConversion`

```pascal
type CopyRow = procedure(Dst, Src: PInt8u; width: Cardinal);

procedure ColorConversion(Dst, Src: TAggRenderingBuffer; CopyRowFunctor: CopyRow);
```

- 它只按行调用 `CopyRowFunctor`，宽度取 `min(Dst.width, Src.width)`，高度取 `min(Dst.height, Src.height)`。
- `CopyRowFunctor` 接收的是行首指针，**不处理 stride/padding**；行内必须紧密排列。
- 源码 `for y := 0 to height - 1` 中 `height` 是 `Cardinal`；当 `height=0` 且 `width>0` 时，`height-1` 下溢为 `$FFFFFFFF`，会循环巨量/越界。空图必须提前返回。
- 它不做 alpha 预乘/反预乘，也不做色彩空间转换；只是通道/字节顺序重排。

### 7.2 提供的转换

| 函数 | 转换 |
|---|---|
| `Gray8ToBgr24/Rgb24` | 灰度复制到三通道 |
| `Rgb565ToRgb555` | 16 位打包格式转换 |
| `Bgr24ToRgb24` | 红蓝交换 |
| `Bgr24ToBgr24` | 原样 `Move` |
| `Bgr24ToBgra32` | 3→4 字节，alpha=255 |
| `Rgb24ToBgr24` | 红蓝交换 |
| `Rgb24ToBgra32` | 3→4 字节，alpha=255 |
| `Bgra32ToArgb32` | 通道重排 |
| `Abgr32ToArgb32` | 通道重排 |
| `Abgr32ToBgra32` | 通道重排 |
| `Rgba32ToArgb32` | 通道重排 |
| `Rgba32ToBgra32` | 红蓝交换 |
| `Argb32ToBgra32` | 通道重排 |

### 7.3 与 `TAggOrder` 的关系

- 这些函数用 `CAggOrderRgb/Bgr/Rgba/Bgra/Argb/Abgr` 的 `.r/.g/.b/.a` 偏移来读写，不直接假设内存顺序。
- `CAggOrder*` 的偏移定义见第 01 篇；`Order.r` 是红色字节在像素内的偏移。
- 转换函数按 3/4 字节步进，不支持带 padding 的行；`TAggRenderingBuffer.Row` 只保证行首正确。

---

## 第 8 章 渐变 LUT

### 8.1 `TAggGradientLut`

```pascal
constructor Create(ASize: Cardinal = 256);
procedure RemoveAll;
procedure AddColor(Offset: Double; COLOR: PAggColor);
procedure BuildLut;
function ArrayOperator(index: Cardinal): Pointer;
property Size: Cardinal;
```

用法：

```pascal
Lut := TAggGradientLut.Create(256);
Lut.RemoveAll;
Lut.AddColor(0.0, @Red);
Lut.AddColor(0.5, @Green);
Lut.AddColor(1.0, @Blue);
Lut.BuildLut;
```

### 8.2 构建规则

1. `AddColor` 把 offset 夹到 `[0,1]`，拷贝颜色值，追加到 `FColorProfile`。
2. `BuildLut` 先按 offset 快排，再用 `RemoveDuplicates` 去掉相同 offset；保留哪一个取决于 `RemoveDuplicates` 实现（通常保留第一个）。
3. 若颜色标数 ≥2：
   - 第一个标之前（`0..Start-1`）填第一个颜色。
   - 相邻标之间用 `TAggColorInterpolator` 做 DDA 线性插值；`Stop-Start+1` 是这一段要填的 LUT 项数。
   - 最后一个标之后（`stop..Size-1`）填最后一个颜色。
4. 若颜色标数 <2：**LUT 完全不被填充**，保留 `TAggPodArray` 分配时的未初始化内容；`Size` 仍是 256，但颜色是垃圾。必须至少两个标。
5. `Start/Stop = UnsignedRound(offset * Size)`；offset=1 时 `stop=Size`，插值循环写到 `Size-1` 为止，不会越界。
6. `TAggColorInterpolator` 对 RGB 和 A 都插值；`v` 由 `FromRgbaInteger` 重算，不是线性插值。
7. `ArrayOperator(index)` 不做范围检查；`index >= Size` 越界。`TAggSpanGradient` 会把 LUT 索引钳到 `[0, Size-1]`。

### 8.3 与 `TAggSpanGradient` 的配合

- `TAggGradientLut` 实现 `TAggCustomArray`，可直接作为 `TAggSpanGradient` 的 `ColorFunction`。
- `TAggSpanGradient` 用渐变函数算出 `d`，再映射到 `[0, Size-1]`；LUT 只负责“距离→颜色”。
- 多色标渐变比两色 `TAggGradientLinearColor` 灵活，但 `BuildLut` 是 O(Size)，只在初始化时做一次。

### 8.4 常见错误

- 只加一个颜色标 → LUT 未初始化。
- `AddColor` 的 offset 顺序随意；`BuildLut` 会排序，不需要手动排。
- 相同 offset 的重复标会被去重，后加的不一定生效。
- `Size=0` → `FColorLut` 空，`ArrayOperator` 任何索引都越界；至少 2。
- `BuildLut` 后继续 `AddColor` 不会自动重建；必须再 `BuildLut`。

---

## 第 9 章 完整用法

### 9.1 选核并绘制图像

```pascal
Lut := TAggImageFilterLUT.Create;
try
  Lut.Calculate(TAggImageFilterBicubic.Create, True);
  Filter := TAggSpanImageFilterRgba.Create(
    Alloc, SourceBuffer, @BackColor, Interpolator, Lut, CAggOrderBgra);
  Ren := TAggRendererScanLineAA.Create(RendererBase, Filter);
  RenderScanLines(Ras, Sl, Ren);
finally
  Lut.Free;
end;
```

- `TAggImageFilterBicubic.Create` 返回的核对象由你释放；`Lut` 不拥有它。
- `Lut` 必须在 `Filter` 生命周期内有效；`Filter` 只存指针。
- `SourceBuffer` 必须是 4 字节紧密行；BGRA 用 `CAggOrderBgra`。

### 9.2 整体模糊

```pascal
Blur := TAggRecursiveBlur.Create;
try
  Blur.Blur(PixF, 8.0);
finally
  Blur.Free;
end;
```

- `PixF` 必须是完整图像的像素格式处理器；`Blur` 直接读写它的缓冲。
- `radius=8` 是像素单位；小于 0.62 无操作。
- 对透明图先预乘，或只在不透明区域用。

### 9.3 Gamma 后处理

```pascal
Gamma := TAggGammaLUT.Create(2.2, 8, 8);
try
  PixF.ApplyGammaDir(Gamma, CAggOrderBgra);
finally
  Gamma.Free;
end;
```

- `ApplyGammaDir` 遍历整幅；只改颜色通道，不改 alpha。
- `Gamma=2.2` 会让中间调变暗（幂函数在 [0,1] 上凸/凹取决于方向，实际以表为准）。
- 要恢复用 `ApplyGammaInv`，但两次查表的舍入不可逆，会有精度损失。

### 9.4 Alpha 遮罩

```pascal
Mask := TAggAlphaMaskGray8.Create(MaskBuffer);
Adaptor := TAggPixelFormatProcessorAlphaMaskAdaptor.Create(PixF, Mask);
Ren := TAggRendererBase.Create(Adaptor, True);
// 之后所有绘制都经过遮罩
```

- `MaskBuffer` 是 `TAggRenderingBuffer`，8 位灰度；尺寸不必与目标相同。
- `Adaptor` 的 `Copy` 也会混合；不要用它做“纯拷贝”。
- `Adaptor` 不拥有 `PixF`/`Mask`；`Ren` 拥有 `Adaptor`（`Own=True`），但 `Adaptor` 析构不释放内层。

### 9.5 多色渐变

```pascal
Lut := TAggGradientLut.Create(256);
Lut.RemoveAll;
Lut.AddColor(0.0, @C1);
Lut.AddColor(0.5, @C2);
Lut.AddColor(1.0, @C3);
Lut.BuildLut;

Grad := TAggSpanGradient.Create(Alloc, Interpolator,
  TAggGradientX.Create, Lut, 0, 100);
Ren := TAggRendererScanLineAA.Create(RendererBase, Grad);
RenderScanLines(Ras, Sl, Ren);
```

- `Lut` 必须活到 `Grad` 析构之后。
- `Interpolator` 要绑定从屏幕到渐变空间的矩阵；`D1/D2` 是像素距离。
- `TAggGradientX.Create` 返回渐变函数对象；所有权归你。

---

## 第 10 章 反例集

### ❌ 用 `TAggImageFilterLUT.Create` 后直接取权重

```pascal
Lut := TAggImageFilterLUT.Create;
p := Lut.WeightArray;   // nil
```

✅ 先 `Lut.Calculate(Filter, True)`，再取 `WeightArray`。

### ❌ 把 `TAggGammaLUT` 当成光栅化器 gamma

`Ras.Gamma(...)` 收的是 `TAggGammaFunction`（覆盖率→alpha）；`TAggGammaLUT` 是颜色值映射。两者类型/作用域都不同。

### ❌ 用 `TAggStackBlur.Blur(img, 300)`

`radius >= 255` 时 `GStackBlur8Mul/Shr` 越界保护变成 `Mul=0, Shr=0`，整幅变黑。用全局 `StackBlurRgba32(img, 254, 254)` 或 `TAggRecursiveBlur`。

### ❌ 对透明图直接模糊

RGB 和 A 独立平均，透明区的黑色会渗入半透明边缘，形成黑边/彩边。先预乘，或只在 alpha=255 区域模糊。

### ❌ 把 `TAggPixelFormatProcessorAlphaMaskAdaptor` 当纯拷贝

它的 `CopyHorizontalLine` 也会混合（`FillHSpan` + `BlendSolidHSpan`）。要纯拷贝，不要包遮罩适配器。

### ❌ 用半透明线经过遮罩适配器

`BlendHorizontalLine/VerticalLine` 丢弃传入的 `Cover`，只保留遮罩；线会变成全强度。需要半透明时改用 `BlendSolidHSpan` 路径或自己合成 cover。

### ❌ 只给 `TAggGradientLut` 加一个颜色

`BuildLut` 在颜色标 <2 时不填 LUT，`ArrayOperator` 返回未初始化颜色。至少两个标。

### ❌ 用 `Diameter>2` 的 LUT 配 `TAggSpanImageFilterRgba2x2`

2x2 类只读 4 个抽头，权重按 2x2 解释；大核权重表会被错误索引。2x2 只配 `Diameter=2` 的核（Bilinear/Hanning/Hermite/Hamming）。

### ❌ 用 RGB24 源配 `TAggSpanImageFilterRgbaNN`

它固定 `x shl 2` 取 4 字节；RGB24 会读到下一像素/越界。用 `TAggSpanImageFilterRgb`。

### ❌ 认为滤波 LUT 会自动 wrap 边缘

`Normalize` 只让首尾权重相等；SpanImageFilter 越界仍用背景色。要 wrap，自己在源图外围补一圈。

### ⚠️ `TAggImageFilterLUT` 不拥有核对象

`TAggImageFilter.Create(Filter)` 只存指针；核对象泄漏/提前释放都会出问题。调用方负责生命周期。

### ⚠️ `TAggAlphaMaskUnpacked8.Attach` 不重算 Step/Offset

构造时传的 `Step/Offset` 会保留；换 buffer 后若布局不同，必须重新构造或手动改字段（字段是 private）。

### ⚠️ `ColorConversion` 对空高度下溢

`height` 是 `Cardinal`，`for y := 0 to height-1` 在 `height=0` 时下溢。空图要提前返回。

---

## 第 11 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 图像滤波后整体偏亮/偏暗 | LUT 权重未归一化，或用了未 `Calculate` 的 LUT | `Calculate(..., True)`；检查 `Normalize` |
| 滤波后边缘有黑边 | 越界用背景色（默认透明黑），且 alpha 参与卷积 | 设不透明背景色；或预乘；或扩边 |
| 大核滤波极慢 | `TAggSpanImageFilterRgba` 直径 288，每像素数百抽头 | 换 Bilinear/Spline36；或缩小后再滤波 |
| 缩小后锯齿/闪烁 | 用了 NN/Bilinear，未 resample | `SetImageResample(irAlways)`；或 Blackman/Lanczos |
| 模糊后整幅变黑 | `TAggStackBlur.radius >= 255`，Mul/Shr=0 | clamp 到 254；或换 RecursiveBlur |
| 模糊后透明边缘发黑/发彩 | RGB/A 独立平均，未预乘 | 预乘后模糊，再反预乘 |
| Gamma 后处理只改 RGB 不改 A | `ApplyGammaDir` 只对指定 Order 通道 | 正常；alpha 不该做 gamma |
| Gamma 表全白/全黑 | `Gamma=0` 或非法值；try/except 吞掉 | 用 `Gamma>0`；检查输入范围 |
| 遮罩不生效 | 遮罩适配器没接到渲染器，或 Step/Offset 错 | 用 Adaptor 建 RendererBase；核对 `Step` |
| 遮罩边缘一圈硬边 | 遮罩越界补 0，且遮罩分辨率低 | 扩边/模糊遮罩；保证遮罩覆盖目标 |
| 图案采样越界/花屏 | `Buf` 没有 `Dilation` 边框 | 按 `Dilation` 预留 +1 行/列 |
| 图案 1:1 时有缝 | 低分辨率路径没做 wrap | 在填充阶段 wrap/reflect |
| 渐变只有首色 | LUT 只有 1 个标，`BuildLut` 不填 | 至少 2 个标 |
| 渐变颜色跳变 | 相同 offset 被去重，或 LUT Size 太小 | 用不同 offset；增大 Size |
| 颜色转换后红蓝互换 | 用了 Bgr 函数但目标是 Rgb | 换匹配的函数 |
| `ColorConversion` 卡死 | 空高度 `height-1` 下溢 | 调用前判 `height>0` |

---

## 第 12 章 与相邻分册的衔接

```mermaid
flowchart LR
  S[04 Span 与渲染器] --> F[05 滤波/模糊/混合]
  F --> U[06 工具与剩余单元]
  F --> A[01 像素编码/混合模式]
```

- 上游：第 04 篇的 `TAggSpanImageFilter*` 是“采样 + 滤波核”；本篇展开核函数、LUT、模糊、遮罩。
- 下游：第 06 篇会整理剩余工具单元（DDA、数组、数学、透视、裁剪等）；本篇只覆盖常用后处理。
- 像素格式：AlphaMaskAdaptor 是第 04 篇像素格式家族的包装器；Gamma LUT 与像素格式的 `ApplyGammaDir/Inv` 配合。
- 线程安全：所有 Filter/LUT/Blur/Mask 对象都不是线程安全的；一个实例不能被多线程同时使用。LUT 可只读共享，但 `WeightArray` 是裸指针，必须保证生命周期。
- 所有权：`TAggImageFilterLUT` 不拥有核；`TAggSpanImageFilter` 不拥有 LUT/源图/插值器；`TAggStackBlur/RecursiveBlur` 拥有内部缓冲；`TAggAlphaMask*` 不拥有 buffer；`TAggPixelFormatProcessorAlphaMaskAdaptor` 不拥有内层像素格式/遮罩；`TAggGradientLut` 拥有自己的 LUT/profile。

---

## 第 13 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `TAggImageFilterLUT` 权重布局 | `Normalize` 用 `j*256+i` | SpanImageFilter 的索引方式是否完全一致，需逐类核对；2x2 与通用版不同 |
| `TAggImageFilter` 所有权 | 只存 `FFilterFunction` 指针，无析构释放 | 是否故意不拥有，还是遗漏；泄漏风险由调用方承担 |
| `TAggSpanImageFilterRgba2x2` 的 `Filter.Diameter` | 只读 4 抽头 | 传 `Diameter>2` 的具体错位程度未实测 |
| 滤波边界“最后一行/列不采样” | 条件 `LoRes.x < Max.x` | 是刻意用背景还是 off-by-one，未确认；实际会出现边缘透明 |
| `TAggStackBlur.radius >= 255` | `MulSum=0, ShrSum=0` | 是否所有平台都变黑，取决于 `CalculatePixel` 的无符号移位；逻辑上为 0 |
| `TAggRecursiveBlur` 的半径映射 | `s=radius*0.5` + q 分段 | 与“sigma”对应的精确比例未验证；不同半径的视觉强度需实测 |
| 模糊的 alpha 处理 | `TStackCalculator`/`TGaussCalculator` 都累加 a | 是否应对 alpha 单独处理/预乘，源码没有；透明图晕色是必然 |
| `TAggGammaLUT.Create(8,8)` 的初值 | 直接填恒等表 | `FGamma` 字段未初始化（可能 0），但表是恒等；后续 `Gamma` 赋值会重算 |
| `TAggGammaLUT` 的 try/except | 每个表项赋值包异常 | 非法 Gamma 时表项保留旧值，具体哪些项未定义 |
| `TAggAlphaMaskUnpacked8.CombinePixel` 的舍入 | `(255 + val*mask)>>8` | 与 `val*mask/255` 的差异在边界值上；未逐值验证 |
| 遮罩适配器丢 `Cover` | `BlendHorizontalLine` 只 `CombineHSpan` | 是否所有调用路径都丢失，还是某些内层会再用 `Cover`；需实测 |
| `TAggPatternFilterBilinearGray8` 的源格式 | 继承 RGBA 版，只重写高分辨率 | 它是否真的按灰度读，还是仍读 4 字节；需看完整实现 |
| `TAggGradientLut` 去重保留哪个 | `RemoveDuplicates` 实现 | 相同 offset 的先后顺序可能影响最终颜色；未逐行确认 |
| `TAggGradientLut` 少于 2 标 | `BuildLut` 的 `if Size>=2` | LUT 未初始化；`TAggPodArray` 是否清零取决于分配器，不能依赖 |
| `ColorConversion` 空高度 | `for y := 0 to height-1`，height Cardinal | 下溢是确定的；实际是否崩溃取决于编译器范围检查 |

---

## 第 14 章 结语

本篇的五类能力，记住五条铁律：

1. **滤波核是浮点，LUT 是 16 位定点**：`CalculateWeight` 返回浮点，`WeightArray` 是 16384 归一化的 `Int16`；不要直接拿浮点核去卷积。
2. **边界用背景色，不是 clamp/wrap**：SpanImageFilter 越界回退 `BackColor`；要 wrap 自己扩边。
3. **模糊独立处理 RGB/A**：透明图先预乘，否则晕色；`StackBlur` 半径 ≥255 会变黑。
4. **三种 gamma 不混用**：覆盖率 gamma、颜色 GammaLUT、像素格式 gamma 各管各的。
5. **遮罩是 alpha 调制，不是几何裁剪**：遮罩适配器的 `Copy` 也会混合；半透明线经过它会丢 `Cover`。

这五条不违反，选核、调半径、加遮罩、建渐变都不会破坏 AGG 的语义。
