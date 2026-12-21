# MemoryRaster 知识库 · 绘制、混合与采样

> **覆盖**：`TMRaster` 的 `DrawMode/CombineMode/MasterAlpha/OuterColor`、`BlendMem/BlendMemEx/MergeMem`、`Draw/DrawTo`、`FillRect/Line/Shape`、`Zoom/Rotate/Projection`、全局模糊与抗锯齿入口。
> **承诺**：给出每个入口的像素级行为（是否更新 alpha、是否受 DrawMode 影响、坐标是否包含端点），照此写代码不需要再读 `RasterClass.inc`。
> **前置**：必须先读 `01_MemoryRaster_类型与内存模型.md` 第 1 章（`TRColor` 是 B,G,R,A）。

---

## 第 0 章 快速定位

`TMRaster` 有两套绘制路径：

```mermaid
flowchart LR
  A[TMRaster 绘制 API] --> B{FAgg 是否激活?}
  B -->|是| C[委托 TMemoryRaster_Agg2D<br/>AGG 矢量光栅化]
  B -->|否| D[纯像素路径<br/>BlendMem / BlockTransfer]
  D --> E[FillRect/Line/Shape]
  D --> F[Draw/DrawTo]
  D --> G[Zoom/Rotate/Projection]
```

- **纯像素路径**：直接操作 `FBits`，速度快，抗锯齿有限。
- **AGG 路径**：`OpenAgg` 后，`Line/FillRect/Rectangle/椭圆/多边形` 等会走 AGG，获得抗锯齿与高质量描边。
- **关键差异**：`DrawMode` 只影响 `Draw/DrawTo`（`BlockTransfer`）；`FillRect/Line` 等形状 API 不走 `DrawMode`，而是直接 `BlendMem`（或在 AGG 路径下走 AGG 的混合设置）。

---

## 第 1 章 混合模式矩阵

### 1.1 `TDrawMode`

| 值 | `Draw/DrawTo` 行为 | 是否看源 alpha | 是否更新目标 alpha |
|---|---|---|---|
| `dmOpaque` | `CopyRColor`，逐像素覆盖 | 否 | 是（目标 alpha 变成源 alpha） |
| `dmBlend` + `cmBlend` | `BlendLine/BlendLineEx`：颜色混合 | 是 | **否**（除源 A=255 时整体覆盖） |
| `dmBlend` + `cmMerge` | `MergeLine/MergeLineEx`：alpha 合成 | 是 | 是 |
| `dmTransparent` | 仅拷贝 `<> OuterColor` 的像素 | 否 | 是（拷贝源值） |

补充：
- `dmBlend` 且 `Source.MasterAlpha = 0` → `BlockTransfer` 直接返回，不做任何事。
- `MasterAlpha < 255` 时走 `*Ex` 版本，把 `MasterAlpha` 作为额外遮罩乘到源 alpha 上。

### 1.2 `BlendMem`（颜色混合，不更新 alpha）

```pascal
procedure BlendMem(F: TRColor; var B: TRColor);
var FA := F.A;
begin
  if FA = 0 then Exit;
  if FA = $FF then begin B := F; Exit; end;
  B.R := DivTable[FA][F.R] + DivTable[255-FA][B.R];
  B.G := DivTable[FA][F.G] + DivTable[255-FA][B.G];
  B.B := DivTable[FA][F.B] + DivTable[255-FA][B.B];
  // 注意：没有给 B.A 赋值
end;
```

- 公式：`out.rgb = F.rgb * (FA/255) + B.rgb * (1 - FA/255)`，使用 `DivTable` 近似（不是精确浮点）。
- **目标 alpha 不变**；`FA=$FF` 时整体 `B := F`（包括 alpha）。
- `BlendMemEx(F, B, M)`：先把 `F.A` 与遮罩 `M` 相乘（`M := DivTable[M][F.A]`），再走同一公式；`M=0` 跳过，`M>=255` 覆盖。
- 适用于“把彩色图层叠到已有图像上，但保留底层透明度”的场景。

### 1.3 `MergeMem`（alpha 合成，更新 alpha）

```pascal
procedure MergeMem(F: TRColor; var B: TRColor);
begin B := MergeReg(F, B); end;
```

`MergeReg` 的精确公式：

```
FA = F.A/255, BA = B.A/255
outA = 1 - (1-FA)(1-BA)
WA   = FA / outA
out.rgb = F.rgb * WA + B.rgb * (1-WA)
out.a   = outA
```

- 这是标准的 **source-over** alpha 合成；目标 alpha 会被更新。
- `FA=255` → 直接 `F`；`FA=0` → 直接 `B`；`BA=0` → 直接 `F`。
- `MergeMemEx(F,B,M)` 先把 `F.A` 乘遮罩 `M`。
- 适用于“图层自身要保留透明度”的场景（例如把带 alpha 的贴图叠到透明画布）。

### 1.4 该用哪个？

| 场景 | 选择 |
|---|---|
| 画布本身不透明，只叠颜色 | `BlendMem`（`cmBlend`） |
| 画布要保留/累积 alpha | `MergeMem`（`cmMerge`） |
| 需要完全覆盖（含 alpha） | `dmOpaque` / 直接 `CopyRColor` |
| 需要“跳过某种背景色” | `dmTransparent` + `OuterColor` |

---

## 第 2 章 `Draw` / `DrawTo`：块传输

```pascal
procedure Draw(Src: TMRaster); overload;                       // Src.DrawTo(Self)
procedure Draw(Dstx, Dsty: Integer; Src: TMRaster); overload;  // 指定目标左上角
procedure Draw(Dstx, Dsty: Integer; const SrcRect: TRect; Src: TMRaster); overload;
procedure DrawTo(Dst: TMRaster); overload;
procedure DrawTo(Dst: TMRaster; Dstx, Dsty: Integer; const SrcRect: TRect); overload;
procedure DrawTo(Dst: TMRaster; Dstx, Dsty: Integer); overload;
procedure DrawTo(Dst: TMRaster; DstPt: TVec2); overload;
```

### 2.1 精确行为

- `DrawTo` 先判断 `Dst.FAgg <> nil` 且 `Self.FAggImage <> nil`：
  - 是 → `Dst.FAgg.TransformImage(...)`（AGG 图像变换路径，支持缩放/旋转）。
  - 否 → `BlockTransfer(Dst, Dstx, Dsty, Dst.BoundsRect, Self, SrcRect, DrawMode)`。
- `BlockTransfer`：
  1. 若目标/源为空，或 `dmBlend && MasterAlpha=0` → 直接返回。
  2. 对目标裁剪矩形、源矩形做 `IntersectRect_`；无交集返回。
  3. 计算源/目标偏移，调用 `BlendBlock`。
- `BlendBlock` 按 `CombineOp` 选择 `dmOpaque/dmBlend/dmTransparent` 路径（见第 1 章）。
- 所有 `Draw*` 结束后调用 `Dst.DoChange`。

### 2.2 裁剪与坐标

- `Dstx/Dsty` 是 **目标左上角**；`SrcRect` 是源矩形（默认 `BoundsRect`，右/下为排他）。
- 越界部分自动裁剪，不会崩溃。
- 源与目标可以是同一对象吗？`BlockTransfer` 未做自拷贝保护；同一对象 `DrawTo(Self)` 会出现读写重叠，结果不确定。需要自拷贝时先 `Clone`。

### 2.3 `TransformImage` 路径

当目标已 `OpenAgg` 且源有 `AggImage` 时，`DrawTo` 走 AGG：
- 支持源矩形 → 目标矩形的映射；
- 目标是 AGG 渲染缓冲，颜色转换由 AGG 像素格式处理器负责；
- 该路径下 `DrawMode` 不参与，混合由 AGG 的设置决定。

---

## 第 3 章 形状绘制

### 3.1 矩形

```pascal
procedure FillRect(X1, Y1, X2, Y2: Integer; Color: TRColor); overload;
procedure FillRect(Dstx, Dsty, LineDist: Integer; Color: TRColor); overload;
procedure FillRect(Dst: TVec2; LineDist: Integer; Color: TRColor); overload;
procedure FillRect(<repos> TRect; Color: TRColor); overload;
procedure FillRect(<repos> TRectV2; Color: TRColor); overload;
procedure FillRect(<repos> TRectV2; Angle: TGeoFloat; Color: TRColor); overload;
procedure DrawRect(...); overload;
```

- 坐标语义：`FillRect(X1,Y1,X2,Y2)` 的循环是 `Y1..Y2-1`、`X1..X2-1`，即 **右/下排他**。
- `FixRect` 只交换左右/上下顺序，不改变排他性。
- 越界自动裁剪到 `[0,Width-1]/[0,Height-1]`。
- 无 AGG 时逐像素 `BlendMem`；有 AGG 时委托 `FAgg.Rectangle`（此时 `NoLine` + `FillColor`）。
- `LineDist` 重载：以 `Dstx/Dsty` 为中心，半宽 `LineDist div 2`，调用 `FillRect(Dstx-l2, Dsty-l2, Dstx+l2, Dsty+l2)`。
- 旋转矩形：`FillRect(R, Angle)` 走 `TV2Rect4`，有 AGG 时用多边形填充，否则逐点采样。

### 3.2 直线

```pascal
procedure Line(X1, Y1, X2, Y2: Integer; Color: TRColor; L: Boolean);
procedure LineF(X1, Y1, X2, Y2: TGeoFloat; Color: TRColor; L: Boolean);
procedure LineF(p1, p2: TVec2; Color: TRColor; L: Boolean);
procedure LineF(p1, p2: TVec2; Color: TRColor; L: Boolean; LineDist: TGeoFloat; Cross: Boolean);
```

- `L=True`：额外画最后一个端点像素（闭合）；`L=False`：不画终点。
- 整数版是 Bresenham；水平/垂直线走快速 `HorzLine/VertLine`。
- 所有像素用 `BlendMem`（不更新 alpha）。
- 若 `FAgg <> nil`：委托 `FAgg.LineColor := Color; FAgg.Line(X1,Y1,X2,Y2)`，抗锯齿由 AGG 负责，`L` 参数不再生效。
- `LineF` 浮点版内部 `Round` 后转整数版。

### 3.3 圆/椭圆/三角形/多边形

| API | 行为 |
|---|---|
| `DrawCircle/FillCircle(CC, R, Color)` | 有 AGG 时走 `FAgg.Circle/Ellipse`；否则逐点/扫描线 |
| `DrawEllipse/FillEllipse(CC, xRadius, yRadius, Color)` | 同上 |
| `DrawTriangle(tri, Transform, Color, Cross)` | 描边三角形；`Transform` 控制是否应用 `tri` 的变换 |
| `FillTriangle(t1,t2,t3, Color)` | 填充三角形；有 AGG 时走 `FAgg.FillTriangle` |
| `FillPolygon(PolygonBuff, Color)` | 支持 `TArrayVec2`、`T2DPolygon`、`T2DPolygonGraph` 重载 |
| `DrawPolygon(...)` | 描边多边形；`T2DPolygonGraph` 版本可用 `SurroundColor/CollapseColor` 区分外/内轮廓 |
| `DrawPolygonLine(Polygon: TLines, Color, wasClose)` | 折线 |
| `DrawPolygon(Polygon: TDeflectionPolygon, ExpandDist, Color)` | 偏转多边形，按 `ExpandDist` 扩边 |

**契约**：
- 多边形顶点顺序影响填充规则；AGG 路径使用 `TAggFillingRule`（`frNonZero/frEvenOdd`），默认由 `TAgg2D` 设置。
- 无 AGG 时，多边形填充使用扫描线；边界像素不保证抗锯齿。
- 所有形状 API 结束都会 `DoChange`。

### 3.4 十字/点列表

- `DrawCross/DrawCrossF`：以点为中心画十字，`LineDist` 为半长。
- `DrawFlatCross`：无旋转的扁平十字。
- `DrawPointListLine(pl, Color, wasClose)`：把点列表连成折线。

---

## 第 4 章 缩放与旋转

### 4.1 缩放族

| API | 算法 | 契约 |
|---|---|---|
| `ZoomFrom(Source, NewWidth, NewHeight)` | 双线性 `PixelLinearMetric` | 尺寸相同则 `Assign(Source)` 直接返回；否则 `SetSize` 后逐行采样 |
| `Zoom(NewWidth, NewHeight)` | 原地缩放 | 内部创建临时图，`ZoomFrom`，再把像素移动回来 |
| `ZoomFrom(Source, f)` | 按比例 | `Round(Width*f), Round(Height*f)` |
| `FastBlurZoomFrom` | 先 `FastBlur` 再 `ZoomFrom` | 缩小（k1<1）时先模糊，避免走样 |
| `GaussianBlurZoomFrom` | 先 `GaussianBlur` 再 `ZoomFrom` | 更高质量，代价更高 |
| `GrayscaleBlurZoomFrom` | 先灰度模糊再缩放 | 用于灰度/掩码 |
| `NonlinearZoomFrom` | 非线性采样 | 用于镜头/畸变效果 |
| `FitScale/FitScaleTo/FitScaleAsNew` | 等比适配 | 保持纵横比，留边 |
| `InnerFitScale*` | 内适配 | 缩放并裁切到目标 |
| `SigmaGaussian` | Sigma 高斯模糊 | 见 `05` 分册 |

**并行阈值**：`ZoomFrom` 只有在 `TMRaster.Parallel and LocalParallel and (NewHeight*NewWidth > 800*800)` 时才并行；否则串行。`TMRaster.Parallel` 是 class var，`LocalParallel` 是实例开关。

**源码怪癖**：`ZoomFrom` 第 1642 行的条件写成 `(Source.Width > 1) and (Source.Width > 1)`（重复了 Width，缺少 Height 判断）。这意味着源高为 1 时仍可能进入采样循环。依赖该边界时请自行保护。

### 4.2 旋转族

| API | 行为 |
|---|---|
| `FlipHorz/FlipVert` | 水平/垂直翻转，原地 |
| `Rotate90/180/270` | 90/180/270 度旋转，原地；90/270 会交换宽高 |
| `Rotate(dest, Angle, Edge)` | 旋转到目标图，`Edge` 控制边界处理；返回 `TV2R4` 包围盒 |
| `Rotate(Angle, Edge, BackgroundColor)` | 原地旋转，边界填 BackgroundColor |
| `Rotate(dest, Axis, Angle, Edge)` | 绕指定轴（`TVec2`）旋转 |
| `Rotate(Axis, Angle, Edge, BackgroundColor)` | 原地绕轴旋转 |
| `CalibrateRotate_LineDistance/LineMatched/AVG` | 自动校准旋转角（基于直线距离/匹配/平均） |
| `CalibrateRotate(BackgroundColor)` | 综合校准并旋转 |

**契约**：
- `Rotate90` 等会 `CloseVertex/FreeAgg`，重建后按 `FAggNeed` 重新 `OpenAgg`。
- 任意角度旋转走 `TRasterVertex` 的仿射采样；`Edge` 决定边界外采样策略（具体枚举值见 `Z.Geometry2D` / `Vertex.inc`）。
- 旋转后的包围盒可能大于原图；`dest` 需要提前 `SetSize` 或由函数内部设置。

### 4.3 投影/硬件模拟

```pascal
procedure ProjectionTo(Dst: TMRaster; const sourRect, DestRect: TV2Rect4;
  const bilinear_sampling: Boolean; const Alpha: TGeoFloat);
procedure Projection(sour: TMRaster; const sourRect, DestRect: TV2Rect4;
  const bilinear_sampling: Boolean; const Alpha: TGeoFloat);
procedure ProjectionPolygonTo(const sour_Polygon: TV2L; Dst: TMRaster;
  DestRect: TRectV2; const bilinear_sampling: Boolean; const Alpha: TGeoFloat);
```

- `ProjectionTo`：把源矩形映射到目标四边形（`TV2Rect4` 支持旋转/透视），`Alpha` 是 0..1 全局透明。
- 内部走 `Dst.Vertex.DrawRect(...)`，即 `TRasterVertex` 的仿射采样；`bilinear_sampling=True` 时双线性，否则最近邻。
- `ProjectionPolygonTo`：只在多边形覆盖区域内采样，其余保持透明；内部先生成同尺寸临时图，再 `ProjectionTo`。
- `Alpha` 不是 0..255，而是 0..1 浮点；与 `MasterAlpha` 不同。

---

## 第 5 章 颜色/通道操作

| API | 行为 |
|---|---|
| `FastGrayscale/Grayscale` | 灰度化；`Fast` 用加权（29/150/77），`Grayscale` 用 R/G/B 平均 |
| `Grayscale_Gradient(level)` | 灰度 + 梯度量化到 `level` 级 |
| `Gradient(level)` | 颜色量化到 `level` 级 |
| `ExtractGray/Red/Green/Blue/Alpha` | 提取通道到 `TByteRaster`（二维 Byte 数组） |
| `ColorReplace(old,new)` | 精确替换颜色 |
| `ColorTransparent(c)` | 把颜色 c 变成全透明（A=0） |
| `ColorBlend(C)` | 整幅与颜色 C 混合 |
| `BlendColor(bk)/BlendBlack/Black` | 整幅混合/变黑 |
| `FormatBGRA/FormatAsBGRA` | 通道格式转换（原地/返回新图） |
| `BuildRGB(cSwapBR)` | 输出 RGB 缓冲；`cSwapBR` 控制 B/R 交换 |
| `InputRGB/OutputRGB` | 从/到外部 RGB 缓冲 |
| `EncryptGrayscale/EncryptColor255/EncryptColor65535` | 通道打包（不是加密算法，是“编码打包”） |
| `DecryptGrayscale/...` | 解包 |

**注意**：
- `ExtractGray` 等输出的是 `TByteRaster`（`array of array of Byte`），不是 `TMRaster`。
- `Encrypt*` 名字有误导：它们是 **通道量化/打包**（8 位灰度、255 色、65535 色），不提供机密性。
- `FastGrayscale` 与 `Grayscale` 的灰度公式不同，结果会有差异；需要一致结果时固定用一个。

---

## 第 6 章 模糊/抗锯齿全局入口

| 函数 | 签名 | 说明 |
|---|---|---|
| `FastBlur` | `(Source, dest: TMRaster; radius: Double; const Bounds: TRect)` | 快速模糊，可指定区域 |
| `GaussianBlur` | 同上 | 高斯模糊 |
| `GrayscaleBlur` | 同上 | 灰度模糊 |
| `SigmaGaussian`（方法） | `(SIGMA; SigmaGaussianKernelFactor)` | 基于 Sigma 核的模糊 |
| `Antialias32` | `(DestMR; AXOrigin, AYOrigin, AXFinal, AYFinal)` / `(DestMR; Amount_)` | 抗锯齿 |
| `HistogramEqualize` | `(mr)` / `(mr1, mr2)` | 直方图均衡 |
| `RemoveRedEyes` | `(mr)` | 去红眼 |
| `Sepia32` | `(mr; Depth)` | 棕褐色调 |
| `Sharpen` | `(DestMR; SharpenMore)` | 锐化 |
| `AddColorNoise32/AddMonoNoise32` | `(Source; Amount_)` | 加噪 |

这些是 **全局函数**（在 `Z.MemoryRaster.pas` interface 中声明），不是 `TMRaster` 方法；调用时不要加对象前缀。

---

## 第 7 章 使用范式

### 7.1 不透明画布叠色

```pascal
var canvas, sprite: TMRaster;
begin
  canvas := NewRaster(); canvas.SetSize(320, 240, RColor(30, 30, 30, 255));
  sprite := NewRaster(); sprite.SetSize(64, 64, RColor(255, 0, 0, 128));
  canvas.DrawMode := dmBlend;
  canvas.CombineMode := cmBlend;
  sprite.DrawTo(canvas, 100, 80);   // 颜色混合，目标 alpha 不变
end;
```

### 7.2 透明画布保留 alpha

```pascal
canvas.DrawMode := dmBlend;
canvas.CombineMode := cmMerge;     // 使用 MergeMem，目标 alpha 更新
sprite.DrawTo(canvas, 100, 80);
```

### 7.3 AGG 抗锯齿线

```pascal
mr.OpenAgg;                 // 激活 AGG
mr.LineColor := RColor(255, 255, 255, 255);
mr.Line(10, 10, 200, 150);
mr.CloseAgg;
```

### 7.4 高质量缩放

```pascal
dst := NewRaster();
dst.GaussianBlurZoomFrom(src, 1024, 768);  // 先高斯模糊再双线性缩放
```

---

## 第 8 章 反例集

| 反例 | 后果 | 正确做法 |
|---|---|---|
| 用 `DrawMode := dmOpaque` 期望 `FillRect` 不透明 | `FillRect` 不走 DrawMode，仍 `BlendMem` | 需要不透明填充时直接 `CopyRColor` 或先清空区域 |
| 用 `cmBlend` 叠加带 alpha 的图层到透明画布 | 目标 alpha 不更新，后续合成出错 | 用 `cmMerge` |
| `Src.DrawTo(Src)` 自拷贝 | 读写重叠，结果不确定 | 先 `Clone` |
| `FillRect(x1,y1,x2,y2)` 当成闭区间 | 少画一行/一列 | 右/下是排他；需要包含端点时 `x2+1/y2+1` |
| `Projection` 的 `Alpha` 传 0..255 | 全透明或异常 | `Alpha` 是 0..1 浮点 |
| `Line(..., L=True)` 在 AGG 路径下期望画终点 | AGG 路径忽略 `L` | AGG 下用 `FAgg` 的端点设置，或手动补点 |
| `MasterAlpha=0` 仍期望绘制 | `dmBlend` 直接返回 | 设 `MasterAlpha>0` 或改 `dmOpaque` |

---

## 第 9 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 叠加后颜色偏亮/偏暗 | `DivTable` 近似 + 预乘混用 | 统一非预乘；需要精确时用 `MergeMem` |
| 透明边缘发黑 | `BlendMem` 不更新 alpha，或预乘错误 | 用 `cmMerge`；检查 `RAlphaColor` |
| 缩放后图像变糊/锯齿 | `ZoomFrom` 是双线性，不是 Lanczos | 缩小先用 `GaussianBlurZoomFrom` |
| 旋转后图像被裁 | `dest` 尺寸不足 | 用返回的 `TV2R4` 计算包围盒后 `SetSize` |
| 形状边缘锯齿 | 未开 AGG | `OpenAgg` 后重绘 |
| `FillRect` 越界崩溃 | 传了极端坐标但未裁剪？实际会裁剪；崩溃多因 `FAgg` 状态异常 | 检查 `AggActivted` 与 `AggImage` |
| 并行结果不稳定 | `TMRaster.Parallel` 全局开关 + 共享目标 | 同一目标不要并发写；并行只用于只读源 |

---

## 第 10 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `Edge` 参数枚举 | `Rotate` 签名 | 具体取值与边界采样策略未逐行核对 | 见 `05` 分册 `TRasterVertex`；保守用 0 |
| `FillPolygon` 的填充规则 | `RasterClass.inc` | 无 AGG 时的扫描线规则未逐行核对 | 需要精确填充用 AGG |
| `ProjectionPolygonTo` 的边界 | 源码 4296-4354 | 多边形外的 alpha 处理未逐行核对 | 视为“外部透明” |
| `Antialias32` 的 `Amount_` 语义 | 全局函数 | 取值范围/默认未确认 | 见源码或实验 |
| `TMRaster.Parallel` 的线程安全 | class var | 只控制算法并行，不保护数据 | 不要并发写同一 `TMRaster` |

---

## 结语

- **一句话**：`DrawMode` 只管块传输；形状 API 永远走 `BlendMem`（或 AGG）；要 alpha 合成就用 `cmMerge`。
- **已纠正的常见幻觉**：
  - “`DrawMode=dmOpaque` 会让 `FillRect` 不透明” ❌
  - “`BlendMem` 会更新目标 alpha” ❌
  - “`FillRect(x1,y1,x2,y2)` 是闭区间” ❌
  - “`Projection` 的 Alpha 是 0..255” ❌
  - “AGG 路径下 `L` 参数仍有效” ❌
- **给 AI 的使用规则**：
  1. 先判断是否有 AGG，再判断走哪条路径。
  2. 先判断目标是否需要 alpha，再选 `cmBlend/cmMerge`。
  3. 先判断坐标是排他还是闭区间，再算尺寸。
  4. 先判断 API 是方法还是全局函数。
  5. 先判断并行是否只读，再开 `Parallel`。
