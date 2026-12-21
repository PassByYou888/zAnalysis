# AGG 矢量引擎知识库 · 路径、曲线、描边与变换

> **覆盖**：`TAggVertexSource`/`TAggPathStorage` 命令模型、`TAggTransAffine` 行向量矩阵、`TAggConvCurve/Stroke/Dash/Transform` 转换器链、`Curves`/`Arc`/`RoundedRect`/`BSpline`、`TransViewport/Perspective/Bilinear`、裁剪与分段。
> **承诺**：给出命令编码、矩阵乘法顺序、描边宽度/连接/端点契约、曲线扁平化参数、路径复用规则；照此可替换阅读路径与变换相关 30+ 单元。
> **前置**：`04_AGG矢量引擎/01_AGG_总览与像素编码.md`。

---

## 第 0 章 路径管线

```mermaid
flowchart LR
  PS[PathStorage<br/>MoveTo/LineTo/Curve3/Curve4/EndPoly] --> CC[ConvCurve<br/>曲线→折线]
  CC --> CS[ConvStroke<br/>描边→轮廓]
  CS --> CD[ConvDash<br/>虚线]
  CD --> CT[ConvTransform<br/>仿射]
  CT --> RAS[Rasterizer]
```

- **填充**：`PathStorage → ConvCurve → ConvTransform → Rasterizer`。
- **描边**：`PathStorage → ConvCurve → ConvStroke → ConvTransform → Rasterizer`。
- **虚线**：在 `ConvCurve` 之后、`ConvStroke` 之前（`TAgg2D` 里 `FConvDash` 包在 `FConvCurve` 外，实际顺序需看构造）。
- 转换器是**拉模式**（pull）：下游 `Vertex()` 向上游要顶点，逐点转换。

---

## 第 1 章 顶点与命令

### 1.1 命令编码

```pascal
CAggPathCmdStop    = 0;
CAggPathCmdMoveTo  = 1;
CAggPathCmdLineTo  = 2;
CAggPathCmdCurve3  = 3;   // 二次 Bezier
CAggPathCmdCurve4  = 4;   // 三次 Bezier
CAggPathCmdCurveN  = 5;   // 多点曲线
CAggPathCmdCatrom  = 6;   // Catmull-Rom
CAggPathCmdUbSpline= 7;   // Uniform B-Spline
CAggPathCmdEndPoly = $0F;
CAggPathCmdMask    = $0F;

CAggPathFlagsCcw   = $10;
CAggPathFlagsCw    = $20;
CAggPathFlagsClose = $40;
CAggPathFlagsMask  = $F0;
```

判断函数：
- `IsMoveTo(c)`、`IsLineTo(c)`、`IsCurve(c)`、`IsCurve3/4(c)`、`IsEndPoly(c)`、`IsClose(c)`、`IsCw/Ccw(c)`。
- `CAggPathCmdEndPoly` 的低 4 位是 `$F`，高 4 位带方向/闭合标志。

### 1.2 `TAggVertexSource`

```pascal
TAggVertexSource = class
  procedure Rewind(PathID: Cardinal); virtual; abstract;
  function Vertex(x, y: PDouble): Cardinal; virtual; abstract;
end;
```

- `Rewind(PathID)` 回到某个子路径起点；`PathID=0` 通常表示第一条。
- `Vertex` 返回命令并写出坐标；`CAggPathCmdStop` 表示结束。
- 所有转换器/光栅化器都实现这两个方法。

### 1.3 `TAggPathStorage`

```pascal
procedure MoveTo(x,y);  procedure MoveRelative(dx,dy);
procedure LineTo(x,y);  procedure LineRelative(dx,dy);
procedure HorizontalLineTo(x); procedure VerticalLineTo(y);
procedure Curve3(cx,cy, x,y);   // 二次
procedure Curve4(c1x,c1y,c2x,c2y, x,y); // 三次
procedure ArcTo(RX,RY,angle,LargeArc,Sweep,x,y);
procedure EndPoly(Flags = CAggPathFlagsClose);
procedure ClosePolygon(Flags = CAggPathFlagsNone);
procedure AddPoly(Vertices, Num, SolidPath=False, EndFlags=0);
procedure AddPath(Vs, PathID=0, SolidPath=True);
function StartNewPath: Cardinal;
```

契约：
- 路径存储按 **块**（256 顶点/块）分配；`FTotalVertices` 是当前顶点数。
- `StartNewPath` 返回当前路径 ID，供 `Rewind` 使用；不自动 `MoveTo`。
- `ClosePolygon` 追加 `EndPoly|Close`，不追加回到起点的 `LineTo`；光栅化器负责闭合。
- `EndPoly(Flags)` 的方向位（`Ccw/Cw`）用于奇偶/非零填充与布尔运算。
- `AddPath(SolidPath=True)` 会把源路径末端补成闭合。
- `LastVertex/PrevVertex` 可回退读取，用于生成器。

### 1.4 `TAggPathStorageInteger`

- 定点版路径存储（整数坐标），用于高性能/无浮点场景。
- 命令模型相同；坐标精度由调用方约定（通常 1/256 像素）。
- 与浮点 `PathStorage` 不直接混用；需要转换。

---

## 第 2 章 仿射矩阵

### 2.1 存储与公式

```pascal
TAggParallelogram = array[0..5] of Double;
TAggTransAffine = class
  FData: TAggParallelogram;
end;
```

`FData` 布局：
```
[0]=sx  [1]=shy  [2]=shx  [3]=sy  [4]=tx  [5]=ty
```

行向量约定：
```
[x' y' 1] = [x y 1] * | sx  shy 0 |
                       | shx sy  0 |
                       | tx  ty  1 |
```
即：
```
x' = x*sx + y*shx + tx
y' = x*shy + y*sy + ty
```

### 2.2 乘法顺序

```pascal
procedure Multiply(M);      // this := this * M
procedure PreMultiply(M);   // this := M * this
```

- `Multiply(M)` 表示“先应用 this，再应用 M”（行向量右乘）。
- `TAgg2D.Rotate/Scale/Skew/Translate` 内部都是 `FTransform.Multiply(对应矩阵)`，所以调用顺序 = 变换顺序。
- 例：先 `Translate(100,0)` 再 `Rotate(30)`：
```
p → translate → rotate
```
不是“绕 (100,0) 旋转”。要绕某点旋转，需 `Translate(-cx,-cy) → Rotate → Translate(cx,cy)`。

### 2.3 常用构造

| 构造 | 作用 |
|---|---|
| `Create` | 单位矩阵 |
| `Create(v0..v5)` | 直接填 6 个数 |
| `Create(Rect, Parl)` | 矩形 → 平行四边形 |
| `Create(Parl, Rect)` | 平行四边形 → 矩形 |
| `Create(x1,y1,x2,y2, Parl)` | 矩形 → 平行四边形 |
| `Create(Parl, x1,y1,x2,y2)` | 平行四边形 → 矩形 |
| `Create(tr: TAggProcTransform)` | 自定义变换函数 |

`ParlToParl(Src,Dst)`：由两个平行四边形的 3 个角点（6 个数）求变换。

### 2.4 逆变换

```pascal
procedure Invert;
function Determinant: Double;
```

- `Invert` 不做退化检查；`sx=0` 会得到不可预期结果。
- `InverseTransform` 每次调用都算行列式，比 `Invert` 后 `Transform` 慢；性能敏感时先 `Invert`。

### 2.5 分解

| 方法 | 返回 |
|---|---|
| `GetScale` | 平均缩放（用于曲线细分） |
| `GetRotation` | 旋转角 |
| `GetTranslation(dx,dy)` | 平移 |
| `GetScaling(sx,sy)` / `GetScalingAbs` | 缩放（带符号/绝对值） |
| `IsIdentity/IsEqual` | 单位/相等判断 |
| `FlipX/FlipY` | 镜像 |

---

## 第 3 章 曲线

### 3.1 `TAggConvCurve`

```pascal
TAggConvCurve = class(TAggCustomCurve)
  constructor Create(Source; c3: TAggCurve3 = nil; c4: TAggCurve4 = nil);
  property ApproximationMethod: TAggCurveApproximationMethod; // camInc/camDiv
  property ApproximationScale: Double;
  property AngleTolerance: Double;
  property CuspLimit: Double;
end;
```

- 识别 `Curve3/Curve4`，按 `ApproximationMethod` 递归/增量细分，输出 `MoveTo/LineTo`。
- `ApproximationScale` 越大，分段越密；`TAgg2D` 设为 `WorldToScreen(1)*2`。
- `AngleTolerance` 控制平坦度判定；`CuspLimit` 处理尖点。
- `camInc`（增量法）通常更快；`camDiv`（二分法）更稳。

### 3.2 曲线类型

| 类 | 阶数 | 控制点 | 说明 |
|---|---|---|---|
| `TAggCurve3` | 二次 | 1 | 抛物线弧 |
| `TAggCurve4` | 三次 | 2 | 圆弧/椭圆弧常用 |
| `TAggCurves` | 多段 | — | Catmull-Rom / B-Spline 等 |
| `TAggBSpline` | 任意 | — | 均匀 B 样条 |
| `TAggVcgenBSpline` | 任意 | — | 生成器版 |
| `TAggBezierArc` | 三次 | — | 用 Bezier 近似圆弧 |
| `TAggArc` | — | — | 参数化椭圆弧 |
| `TAggEllipse` | — | — | 整椭圆 |
| `TAggRoundedRect` | — | — | 圆角矩形 |

### 3.3 弧与圆角

`TAggArc`：
```pascal
constructor Create(x,y,RX,RY,a1,a2: Double; Ccw=True);
```
- `a1/a2` 单位是**弧度**。
- `Ccw=True` 逆时针；`Normalize` 会把角度归一到 `[0,2π]`，保证方向一致。
- 输出 `MoveTo` 起点，再逐段 `LineTo`，最后到 `a2` 端点。
- `ApproximationScale` 控制分段数。

`TAggRoundedRect`：
- 四个角可分别给 `Rx/Ry`；半径为 0 时退化为直角。
- 内部用弧/线段拼轮廓，输出闭合路径。

### 3.4 路径命令的曲线语义

- `PathStorage` 只存控制点，不存展开后的折线。
- 直接把 `PathStorage` 喂给光栅化器，只会看到 2/3 段直线（控制点连线）。
- 必须经过 `ConvCurve` 才能得到真实曲线。

---

## 第 4 章 描边

### 4.1 `TAggConvStroke`

```pascal
TAggConvStroke = class(TAggConvAdaptorVcgen)
  property width: Double;          // 实际半宽 = width/2
  property LineCap: TAggLineCap;   // lcButt/lcSquare/lcRound
  property LineJoin: TAggLineJoin; // ljMiter/ljMiterRevert/ljMiterRound/ljRound/ljBevel
  property InnerJoin: TAggInnerJoin; // ijBevel/ijMiter/ijJag/ijRound
  property MiterLimit: Double;     // 默认 4.0
  property InnerMiterLimit: Double;
  property ApproximationScale: Double;
  property Shorten: Double;
end;
```

契约：
- `width` 是**总宽**；内部 `FWidth := Value*0.5`。
- `MiterLimit=4.0` 默认；`SetMiterLimitTheta` 用 `1/sin(theta/2)`。
- 描边输出是**闭合轮廓**（左右偏移线 + 端点/连接），可直接填充。
- `Shorten` 让线段两端缩进，避免尖角溢出。
- `InnerJoin` 处理内角，避免自交。
- 描边在**世界坐标**做，之后再由 `ConvTransform` 变换；非均匀缩放会让线宽变形。

### 4.2 `TAggVcgenStroke` 与 `TAggMathStroke`

- `VcgenStroke`：几何偏移法，快速，尖角可能自交。
- `MathStroke`：更精确的数学描边，处理退化/尖角更好，但更慢。
- `ConvStrokeMath` 是 `MathStroke` 的转换器包装。

### 4.3 端点/连接

| Cap | 形状 |
|---|---|
| `lcButt` | 平头，正好到端点 |
| `lcSquare` | 方头，向外延伸半宽 |
| `lcRound` | 圆头，半径半宽 |

| Join | 形状 |
|---|---|
| `ljMiter` | 尖角，受 `MiterLimit` 限制 |
| `ljMiterRevert` | 尖角回退 |
| `ljMiterRound` | 尖角+圆角混合 |
| `ljRound` | 圆角 |
| `ljBevel` | 斜切 |

---

## 第 5 章 虚线

```pascal
TAggConvDash = class(TAggConvAdaptorVcgen)
  procedure RemoveAllDashes;
  procedure AddDash(DashLength, GapLength: Double);
  property DashStart: Double;
  property Shorten: Double;
end;
```

- 虚线数组是 `(实线长, 空白长)` 成对追加。
- `DashStart` 是相位偏移；`Shorten` 缩短每段实线。
- 虚线在**路径长度参数**上切分；曲线必须先 `ConvCurve` 扁平化，否则长度按控制点折线算，虚线会不均。
- 虚线输出仍是 `MoveTo/LineTo` 序列，之后可描边或直接填充（细线）。

---

## 第 6 章 其他转换器

| 转换器 | 作用 | 关键点 |
|---|---|---|
| `ConvTransform` | 对每个顶点应用 `TransAffine` | 最常用；变换在曲线扁平化之后 |
| `ConvConcat` | 串联两个转换器 | 顺序敏感 |
| `ConvContour` | 生成轮廓/空心 | 用于文字/图形轮廓 |
| `ConvClipPolygon` | 多边形裁剪 | Liang-Barsky/逐边裁剪 |
| `ConvClipPolyline` | 折线裁剪 | 保留线段 |
| `ConvSegmentator` | 把路径拆成线段 | 用于测量/碰撞 |
| `ConvSmoothPoly` | 平滑折线 | 输出曲线控制点 |
| `ConvShortenPath` | 缩短路径 | 端点缩进 |
| `ConvMarker` / `ConvMarkerAdaptor` | 沿路径放置标记 | 箭头/点 |
| `ConvAdaptorVcgen` | 把 `Vcgen` 生成器包成转换器 | 大部分 `Conv*` 的基类 |
| `ConvAdaptorVpgen` | 顶点生成器适配 | — |

### 6.1 `TAggTransViewport`

```pascal
procedure viewport(WorldX1,WorldY1,WorldX2,WorldY2,
                   ScreenX1,ScreenY1,ScreenX2,ScreenY2,
                   opt: TAggViewportOption = voXMidYMid);
```

- 计算“世界矩形 → 屏幕矩形”的仿射，保持纵横比。
- `opt` 控制对齐：`voXMin/voXMid/voXMax` × `voYMin/voYMid/voYMax`。
- 默认 `voXMidYMid` 居中，剩余区域留白。
- 内部用 `TAggTransViewport`，可单独作为转换器使用。

### 6.2 透视/双线性

| 类 | 参数 | 用途 |
|---|---|---|
| `TAggTransPerspective` | 8 个系数（3×3 齐次） | 四边形→四边形透视 |
| `TAggTransBilinear` | 4 角点 | 双线性映射 |
| `TAggTransSinglePath` | 单条路径 | 沿路径变形 |
| `TAggTransDoublePath` | 两条路径 | 双路径 morph |
| `TAggTransWarpMagnifier` | 中心/半径/放大率 | 局部放大镜 |

透视变换会改变 `Transform2x2` 的语义；`TAgg2D` 的 `FTransform` 只支持仿射，透视需直接用 `TransPerspective` + 自定义渲染。

---

## 第 7 章 使用范式

### 7.1 构造复杂路径

```pascal
agg.ResetPath;
agg.MoveTo(20, 20);
agg.LineTo(200, 20);
agg.CubicCurveTo(250, 20, 250, 80, 200, 80);
agg.LineTo(20, 80);
agg.ClosePolygon;
agg.SetFillColor(0, 128, 255, 255);
agg.DrawPath(dpfFillOnly);
```

### 7.2 描边 + 虚线

```pascal
agg.SetLineColor(0, 0, 0, 255);
agg.LineWidth := 2;
agg.LineCap := lcRound;
agg.LineJoin := ljRound;
agg.RemoveAllDashes;
agg.AddDash(8, 4);
agg.AddDash(2, 4);
agg.DrawPath(dpfStrokeOnly);
```

### 7.3 自定义变换顺序

```pascal
agg.ResetTransformations;
agg.Translate(100, 100);   // 先平移到中心
agg.Rotate(DegToRad(30));  // 再旋转
agg.Scale(2, 2);           // 再缩放
```

结果：`p → translate → rotate → scale`（行向量右乘）。

---

## 第 8 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| 直接把 `PathStorage` 给光栅化器 | 曲线变成控制点折线 | 先 `ConvCurve` |
| `width` 当半宽用 | 线宽是期望的 2 倍 | 记住内部 `width/2` |
| 绕任意点旋转直接 `Rotate` | 绕原点旋转 | 先平移到原点，旋转，再平移回 |
| 先 `Scale` 再 `Translate` 以为先平移 | 顺序反了 | 行向量：先调用的先应用 |
| 非均匀缩放后描边 | 线宽在 X/Y 方向不同 | 先描边再变换，或接受变形 |
| 虚线加在曲线前 | 按控制点折线长度切分，间距不均 | 先 `ConvCurve` |
| `Arc` 用角度制 | 弧位置完全错 | 用弧度 |
| `DrawPath` 前不 `ResetPath` | 旧路径累积，重复绘制 | 每次新图形前 `ResetPath` |
| `ClosePolygon` 后继续 `LineTo` | 路径命令混乱 | 闭合后 `MoveTo` 开新轮廓 |
| 负缩放 + 描边 | 轮廓方向反转，填充异常 | 保持正缩放或翻转后重算 |

| 现象 | 根因 | 修正 |
|---|---|---|
| 曲线很折 | `ApproximationScale` 太小 | 增大（通常 `WorldToScreen(1)*2`） |
| 尖角缺口 | `MiterLimit` 太小 | 增大到 6~10 |
| 圆角变成尖角 | `LineJoin` 是 `ljMiter` | 改 `ljRound` |
| 线宽随缩放变化 | 描边在世界坐标 | 先 `ConvTransform` 再描边，或按缩放调 `width` |
| 虚线不动 | `DashStart` 固定/未重置 | 每次绘制前设 `DashStart` |
| 路径越画越多 | 未 `ResetPath` | 每帧/每图形重置 |

---

## 第 9 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `TAgg2D` 中 dash 的实际位置 | `Z.Agg.pas` | `FConvDash` 包 `FConvCurve`，但 `FPathTransform` 用 `FConvCurve`，dash 可能未接入填充/描边 | 需要虚线时回查/自建转换器 |
| `ConvCurve` 的 `camInc/camDiv` 差异 | `Curves.pas` | 未逐行比较精度/速度 | 默认 `camInc` 足够 |
| `MathStroke` 与 `VcgenStroke` 的差异 | `MathStroke.pas` | 尖角/自交处理细节未展开 | 高精度用 `MathStroke` |
| `TransPerspective` 与 `TAgg2D` 的兼容 | `Z.Agg.pas` | `FTransform` 只接受仿射 | 透视需自定义管线 |
| `PathStorageInteger` 的坐标精度 | `PathStorageInteger.pas` | 未确认定点位数 | 回查 |
| `RoundedRect` 半径过大时行为 | `RoundedRect.pas` | 是否自动钳制未确认 | 调用前自己钳制 |

---

## 结语

- **一句话**：AGG 的路径是“命令+控制点”的惰性存储；曲线、描边、虚线、裁剪都是拉模式转换器；矩阵是行向量右乘。
- **已纠正的常见幻觉**：
  - “PathStorage 直接画就是曲线” ❌（必须 `ConvCurve`）。
  - “LineWidth 是半宽” ❌（属性是总宽，内部半宽）。
  - “矩阵左乘/先平移后旋转” ❌（行向量右乘，调用顺序=应用顺序）。
  - “Arc 角度是度” ❌（弧度）。
  - “描边不受变换影响” ❌（非均匀缩放会变形）。
  - “虚线可直接加在曲线上” ❌（先扁平化）。
- **给 AI 的使用规则**：
  1. 曲线先 `ConvCurve`。
  2. 描边注意半宽。
  3. 变换顺序按调用顺序。
  4. 虚线先扁平化。
  5. 每图形前 `ResetPath`。
