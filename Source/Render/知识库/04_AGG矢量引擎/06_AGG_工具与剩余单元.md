> **定位**：本册是 AGG 分册的“收口篇”：把前五篇没有展开的基础类型、数学/几何工具、POD 容器、DDA、包围盒、Liang-Barsky 裁剪、线性方程、直接图元/标记/描边渲染器、Span 家族补遗、像素格式补遗，以及 `TAgg2D` 门面的完整 API 索引，一次讲清。  
> **承诺**：读完本篇 + 前五篇 + `05_附录/文件清单与单元索引.md`，不需要打开任何 `Z.Agg.*.pas/.inc` 也能定位 158 个 AGG 单元的职责、依赖和坑。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为编写时实际位置。

---

## 第 0 章 如何使用本篇

### 0.1 AGG 分册的六篇分工

```mermaid
flowchart TB
  D01[01 总览/像素编码] --> D02[02 路径/曲线/变换]
  D02 --> D03[03 光栅化/扫描线]
  D03 --> D04[04 Span/渲染器]
  D04 --> D05[05 滤波/模糊/混合]
  D01 --> D06[06 工具/剩余单元]
  D02 --> D06
  D03 --> D06
  D04 --> D06
  D05 --> D06
```

| 分册 | 回答的问题 |
|---|---|
| 01 | AGG 是什么、怎么分层、像素格式与 30 种混合、`TAgg2D` 契约 |
| 02 | 路径命令、矩阵、曲线/描边/虚线/裁剪/视口 |
| 03 | 边→cell→扫描线、填充规则、gamma、扫描线容器/序列化 |
| 04 | span 颜色生成、插值器、扫描线渲染器、像素混合、图像管线 |
| 05 | 滤波核/LUT、整体模糊、GammaLUT、Alpha 遮罩、图案、渐变 LUT |
| 06 | 基础类型/数学/容器/DDA/包围盒/裁剪/直接渲染器/Span 补遗/API 索引 |

### 0.2 查单元的三步法

1. 先看 `05_附录/文件清单与单元索引.md` 的 158 行表：文件 → 单元 → 行数 → 类别 → 分册。
2. 若分册号是 01–05，直接读对应篇的“核心类速查/API”。
3. 若分册号是 06，或该单元只是工具/容器/直接渲染器，读本篇对应章节。

### 0.3 本篇不重复的内容

- 像素字节序、`TAggRgba8`/`TAggColor` 的区别、30 种混合公式：见 01。
- 矩阵 `FData` 布局、`Multiply/PreMultiply` 顺序、曲线/描边参数：见 02。
- cell 的 Cover/Area、`CalculateAlpha`、扫描线容器：见 03。
- SpanGenerator 协议、渲染器裁剪、`TAgg2D` 图像管线：见 04。
- 滤波核公式、模糊、GammaLUT、AlphaMask、GradientLut：见 05。

---

## 第 1 章 基础层

### 1.1 `Z.Agg.Basics`

#### 类型别名

```pascal
Int8 = ShortInt;  Int8u = Byte;
Int16 = SmallInt; Int16u = Word;
Int32 = Integer;  Int32u = Cardinal;
Int64u = UInt64;
PtrComp = nativeUInt;
TCover = Byte;
```

- `PtrComp` 是“指针大小的无符号整数”，所有指针算术都用它，避免 64 位下 `Integer(pointer)` 截断。
- `TNativePointer` 是 variant record，可在 `Pointer`/`nativeUInt` 之间切换。
- `TInt16uAccess.low/high`、`TInt32uAccess.low/high`、`TInt64uAccess.low/high` 用于按字节/半字拆整数。

#### 关键常量

| 常量 | 值 | 含义 |
|---|---|---|
| `CAggCoverShift` | 8 | 覆盖率 8 位 |
| `CAggCoverSize/Mask/Full` | 256/255/255 | 覆盖率范围 |
| `CAggPolySubpixelShift` | 8 | 多边形坐标 1/256 子像素 |
| `CAggPolySubpixelScale/Mask` | 256/255 | 同上 |
| `CAggPathCmdStop` | 0 | 路径结束 |
| `CAggPathCmdMoveTo` | 1 | 移动到 |
| `CAggPathCmdLineTo` | 2 | 直线到 |
| `CAggPathCmdCurve3` | 3 | 二次曲线（1 控制点） |
| `CAggPathCmdCurve4` | 4 | 三次曲线（2 控制点） |
| `CAggPathCmdCurveN` | 5 | N 阶曲线 |
| `CAggPathCmdCatrom` | 6 | Catmull-Rom |
| `CAggPathCmdUbSpline` | 7 | Uniform B-Spline |
| `CAggPathCmdEndPoly` | `$0F` | 轮廓结束 |
| `CAggPathFlagsCcw/Cw/Close` | `$10/$20/$40` | 方向/闭合标志 |
| `CDeg2Rad/CRad2Deg` | π/180, 180/π | 角度转换 |

#### 路径命令判定

```pascal
IsVertex(Cx)          // 命令携带坐标（MoveTo/LineTo/Curve3/Curve4/CurveN/Catrom/UbSpline）
IsDrawing(Cx)         // 有坐标且不是 Stop
IsStop(Cx)            // Cmd = 0
IsMove(Cx)            // 低 4 位 = 1
IsLineTo(Cx)          // 低 4 位 = 2
IsMoveTo(Cx)
IsCurve/Curve3/Curve4
IsEndPoly(Cx)         // 低 4 位 = $0F
IsClose(Cx)           // 含 $40
IsNextPoly(Cx)        // 含 $0F 但不是 Close
IsClockwise/IsCounterClockwise/IsOriented/IsClosed
GetCloseFlag/ClearOrientation/GetOrientation/SetOrientation
```

`IsVertex` 对 `Curve3/Curve4` 也返回 True，因为控制点也是“顶点”；因此 `BoundingRect` 得到的是控制点包围盒，不是曲线紧包围盒。

#### 矩形/点

```pascal
TRectInteger = record x1,y1,x2,y2: Integer; ... end;
TRectDouble  = record x1,y1,x2,y2: Double; ... end;
TPointInteger/TPointDouble
```

- `Normalize` 只交换逆序端点，不排序/不取绝对值。
- `Clip(var Rect)` 与另一矩形求交，**原地修改** `Rect`，返回是否有交。
- `IsValid` 判断 `x1<=x2` 且 `y1<=y2`。
- `width = x2-x1`，`height = y2-y1`（闭区间下这是“跨度”，像素数要 +1；AGG 内部很多地方用闭区间，别混）。
- `TRectDouble.CenterX/Y` 是 `(x1+x2)/2`。

#### 内存

```pascal
function AggGetMem(out Buf: Pointer; SZ: Cardinal): Boolean;
function AggFreeMem(var Buf: Pointer; SZ: Cardinal): Boolean;
```

- `AggGetMem` **不初始化内存**；需要清零必须自己 `FillChar`。分配失败返回 False，`Buf=nil`。
- `AggFreeMem` 对 `nil` 返回 True；释放后把 `Buf=nil`；异常返回 False。
- 所有 `SZ` 必须与分配时一致；`FreeMem` 的 size 不匹配是未定义行为。

### 1.2 `Z.Agg.Math`

#### 几何函数

| 函数 | 语义 |
|---|---|
| `CalculatePointLocation(x1,y1,x2,y2,x,y)` | 点相对有向线的叉积；>0/<0 表示两侧，0 在线上 |
| `PointInTriangle(...)` | 三个 `CalculatePointLocation` 同号；边界点符号为 0 时可能判为“在内” |
| `CalculateDistance(...)` | `Hypot(dx,dy)` |
| `CalculateLinePointDistance(...)` | 点到直线距离 |
| `CalculateIntersection(Ax,Ay,Bx,By,Cx,Cy,dx,dy, x,y)` | 两条直线求交；返回是否相交 |
| `IntersectionExists(...)` | 线段相交判断 |
| `CalculateOrthogonal(Thickness,x1,y1,x2,y2,x,y)` | 求线段法向偏移点 |
| `DilateTriangle(...)` | 三角形向外扩张，输出扩张后的顶点 |
| `CalculateTriangleArea(...)` | 有向面积 |
| `CalculatePolygonArea(st)` | 多边形有向面积（`PAggStorageXY`） |
| `CalculatePolygonAreaVertexSequence(st)` | 同上，顶点序列版 |
| `FastSqrt(val)` | 1024 项平方根表近似 |
| `Besj(x,n)` | Bessel 函数 |
| `CrossProduct(x1,y1,x2,y2,x,y)` | 叉积 |
| `Hypot/SinCos/SinCosScale` | 标准数学 + 缩放版 |

要点：

- `CAggIntersectionEpsilon = 1.0E-30`；判断“平行”时用极小值，不是 0。
- `CalculatePointLocation` 的符号方向取决于参数顺序；不同调用点可能反过来用，读代码时要看比较符。
- `PointInTriangle` 对边界点（叉积=0）没有单独处理，可能同时满足 `<0` 或 `>=0` 的分组；需要严格边界时自己加 epsilon。
- `FastSqrt` 是近似，不是精确 `Sqrt`；用于性能敏感的距离比较，不要用于坐标计算。
- `DilateTriangle` 的 `d` 是扩张量，输出 6 个点（`x,y` 数组长度为 12）；见 `TAggSpanGouraud` 的使用。

### 1.3 `Z.Agg.Array_LIB`

#### `TAggCustomArray`

```pascal
function GetSize: Cardinal; virtual; abstract;
function GetEntry: Cardinal; virtual; abstract;
function ArrayOperator(index: Cardinal): Pointer; virtual; abstract;
function at(index): Pointer; virtual;   // 默认 ArrayOperator
property Size: Cardinal;
property Entry: Cardinal;               // 单元素字节数
property ItemPointer[index]: Pointer; default;
```

所有容器/渐变 LUT/范围适配器都实现这个接口；`QuickSort`/`RemoveDuplicates` 只依赖它。

#### `TAggPodArray`（= `TAggPodVector`）

- 连续内存、固定元素大小 `EntrySize`；`FSize` 是当前元素数，`FCapacity` 是容量。
- `Create(EntrySize)` / `Create(EntrySize, ASize)`；构造不自动清零。
- `Allocate(ASize, ExtraTail=0)`：重新分配 `(ASize+ExtraTail)*EntrySize`，**不保留旧内容**，不初始化。
- `Resize(NewSize)`：改变 `FSize`，必要时扩容；不初始化新增元素。
- `Capacity(Cap, ExtraTail)`：直接设容量，可能重分配。
- `Zero`：`FillChar` 整个容量为 0。
- `Add(Value)`：按 `EntrySize` 拷贝到末尾；容量不足时扩容。
- `Data/ArrayPointer`：裸指针；生命周期由对象管理。
- **没有越界检查**；`ArrayOperator(index)` 直接 `FArray + index*EntrySize`。

#### `TAggPodDeque`（= `TAggPodBVector`）

- 块状 deque：每块 `1 shl AShift` 个元素，默认 `AShift=6` → 64 个/块。
- 块内连续，块间不连续；只有 `ArrayOperator`/`Curr/Prev/Next/Last` 有效，不能拿 `Data` 当连续数组。
- `Create(EntrySize, AShift=6)` 或 `Create(BlockPointerInc, EntrySize, AShift)`。
- `Add/ModifyLast/RemoveLast/RemoveAll/Clear/CutAt/AssignOperator`。
- `Curr(idx)`/`Prev(idx)`/`Next(idx)` 按全局索引取元素；`Last` 取最后一个。
- `AllocateContinuousBlock(NumElements)` 尝试分配连续块，返回起始索引；失败返回 -1。`TAggScanLineStorageAA` 用它存 covers。
- 扩容只发生在块指针表，不移动已有块；因此元素地址稳定（除非 `CutAt` 删除块）。
- **`Clear` vs `RemoveAll`**：`Clear` 通常只重置大小/指针，`RemoveAll` 释放块；具体看实现，不要假设内存立刻归还。

#### `TAggPodAllocator`

- 固定块大小的分配器；`Create(FBlockSize, BlockPointerInc=248)`。
- `Allocate(Size, alignment=1)` 返回 `PInt8u`；大块单独分配。
- `RemoveAll` 释放所有块；`AllocateBlock(Size)` 预分配。
- 适合大量小对象；不是线程安全。

#### 排序/去重

```pascal
procedure QuickSort(Arr: TAggCustomArray; Less: TAggFuncLess);
function RemoveDuplicates(Arr: TAggCustomArray; Equal: TAggFuncEqual): Cardinal;
```

- `QuickSort` 是内联快排 + 插入排序，阈值 9；只交换元素内容，不移动数组。
- `RemoveDuplicates` 要求数组**已排序**；它只把不重复元素前移，返回新长度，**不截断尾部**。调用方要自己 `CutAt(Result)`。
- `IntLess/IntGreater/CardinalLess/CardinalGreater` 是现成的比较函数。

#### 适配器

| 类 | 作用 |
|---|---|
| `TAggRangeAdaptor` | 把另一个 `TAggCustomArray` 的子区间 `[Start, Start+Size)` 暴露为数组 |
| `TAggPodArrayAdaptor` | 把裸指针 `AArray` + `ASize` + `Entry` 暴露为数组 |
| `TAggPodAutoArray` | 固定大小、自动分配/释放的 POD 数组；**构造不初始化** |

`TAggPodAutoArray` 是 `TAgg2D` 渐变 LUT 的容器（256 项 `TAggColor`）；使用前要自己填。

### 1.4 `Z.Agg.RenderingBufferDynaRow`

```pascal
constructor Create(width, height, ByteWidth: Cardinal);
procedure Init(width, height, ByteWidth);
function GetByteWidth: Cardinal;
function RowXY(x, y: Integer; Len: Cardinal): PInt8u; override;
function Row(y: Cardinal): PInt8u; override;
```

- 行指针数组按需分配：第一次访问某行时 `AggGetMem(FByteWidth)` 并 `FillChar` 清零。
- `RowXY(x,y,Len)` 更新该行的 `x1/x2` 使用范围，但**返回行首指针**，不是 `x` 偏移；调用方自己加 `x*像素步长`。
- `Row(y)` 等价 `RowXY(0,y,FWidth)`，会分配整行。
- `FByteWidth` 是每行字节数，不是像素数；像素步长由调用方决定。
- 适合“只渲染几行再合成”的临时缓冲；不适合整幅随机访问（每行一次分配）。
- `Init(0,0,0)` 释放所有行和指针数组；析构调用它。

### 1.5 `Z.Agg.Color32`

已在 01 篇讲字节序；这里补几个常用 API：

```pascal
TAggColor.Rgba8: TAggRgba8;  // r,g,b,a
TAggColor.v: Int8u;          // 亮度缓存
FromRgba8/FromRgbaInteger/FromValueInteger
Clear/White/Black
Add(c, Cover)                // 加性混色，用于复合渲染
CalculateValue               // 重算 v
```

- `FromRgbaInteger(r,g,b,a)` 会算 `v`；`FromRgba8` 直接拷贝并算 `v`。
- `Add` 对 `Cover=255` 且 `a=255` 是覆盖；否则各通道相加并钳制。
- `TAggColor` 与 `TAggRgba8` 不是同一个类型；`SizeOf` 分别是 5 和 4。

---

## 第 2 章 数值与几何工具

### 2.1 `Z.Agg.DdaLine`

#### `TAggDdaLineInterpolator`

```pascal
procedure Initialize(fs: Integer; YS: Integer = 0); overload;
procedure Initialize(y1, y2: Integer; Count: Cardinal; fs: Integer; YS: Integer = 0); overload;
procedure PlusOperator; procedure MinusOperator;
procedure IncOperator(n); procedure DecOperator(n);
property y: Integer; property deltay: Integer;
```

- `fs` 是分数位移（通常 8 或 14）；`YS` 是输出右移补偿。
- `FInc := ((y2-y1) shl fs) div Count`；`GetY = fy + (FDeltaY >> (fs-YS))`。
- 整数 DDA，适合在一个 span 内线性插值坐标/颜色；`Count=0` 会除零，调用方保证 >0。

#### `TAggDda2LineInterpolator`

- `Initialize(y1,y2,Count)`：前向调整；`Initialize(y,Count)`：后向调整。
- 用 `FLft`（整数步长）+ `FRem/FMod`（余数）表示斜率，避免浮点。
- `AdjustForward/AdjustBackward` 在累计误差后重新对齐。
- `ModValue/RemValue/Lft/y` 可读。

#### `TAggLineBresenhamInterpolator`

- `Initialize(x1,y1,x2,y2)`；`LineLowResolution(v)` 给低分辨率 x 返回 y。
- `IsVer`、`length`、`x1/y1/x2/y2`、`X2HighResolution/Y2HighResolution`。
- `HStep/Vstep` 步进；用于描边/图案沿线的低分辨率采样。
- 低分辨率坐标是整数像素；高分辨率是 24.8 子像素。

### 2.2 `Z.Agg.BoundingRect`

```pascal
function BoundingRect(Vs: TAggVertexSource; Gi: PCardinal; Start, Num; x1,y1,x2,y2: PDouble): Boolean;
function BoundingRectSingle(Vs; PathID; x1,y1,x2,y2): Boolean;
function BoundingRectAllPaths(Vs; x1,y1,x2,y2): Boolean;
function BoundingRectVertexSource(Vs, Gi; Start, Num; ...): Boolean;
function BoundingRectInteger(Vs; Ul: TCardinalList; Start, Num; ...): Boolean;
```

- `Gi` 是路径 ID 数组；`Start/Num` 指定要遍历的路径数量。
- 内部 `Vs.Rewind(pathID)` 后循环 `Vertex`，只统计 `IsVertex` 为 True 的点。
- 输出初始 `(1,1,0,0)`；无任何顶点时 `Result=False`。
- **控制点也算顶点**：`Curve3/Curve4` 的控制点会扩大包围盒，结果不是曲线的紧包围盒。
- `BoundingRectSingle` 只遍历一个 PathID；`AllPaths` 用 `Vs.Rewind(0)` 到 `Stop` 的所有路径。
- `BoundingRectInteger` 用 `TCardinalList` 的 `Item[]` 作为路径 ID。

### 2.3 `Z.Agg.ClipLiangBarsky`

```pascal
function ClippingFlagsInteger(x,y; const ClipBox: TRectInteger): Cardinal;
function ClippingFlagsDouble(x,y; ClipBox: PRectDouble): Cardinal;
function ClipLiangBarskyInteger(x1,y1,x2,y2; const ClipBox; x,y: PInteger): Cardinal;
function ClipLiangBarskyDouble(x1,y1,x2,y2; ClipBox: PRectDouble; x,y: PDouble): Cardinal;
```

裁剪码位：

| 位 | 含义 |
|---|---|
| bit 0 | `x > x2`（右） |
| bit 1 | `y > y2`（下/上，取决于坐标方向） |
| bit 2 | `x < x1`（左） |
| bit 3 | `y < y1`（上/下） |

- 全 0 表示在框内；按位与可快速判断“完全在外”。
- `ClipLiangBarsky` 用参数化线段 `P = P1 + t*(P2-P1)`，求 `t` 的进入/离开区间；返回裁剪后的端点数/标志（具体返回值语义按调用点）。
- 水平/垂直线段用 `1E-30` “bump” 避免除零；这是有意的数值扰动，不是 bug。
- 整数版内部用 `Double` 计算，输出 `Integer`；会有截断。
- 光栅化器的 `SetClipBox` 用它裁每条边；见 03 篇。

### 2.4 `Z.Agg.SimulEq`

```pascal
procedure SwapArrays(a1,a2: PDouble; n: Cardinal);
function MatrixPivot(M: PDouble; Row, Rows, Cols: Cardinal): Integer;
function SimulEqSolve(Left, Right, EqResult: PDouble; Size, RightCols: Cardinal): Boolean;
```

- `SimulEqSolve` 解 `Left * X = Right`；`Left` 是 `Size×Size` 行主序，`Right` 是 `Size×RightCols`，`EqResult` 同尺寸。
- 高斯消元 + 部分主元；`MatrixPivot` 找当前列绝对值最大的行；全 0 返回 -1（奇异）。
- 返回 False 表示奇异/无解；不抛异常。
- `SwapArrays` 按 `Double` 交换 `n` 个元素。
- 用途：透视变换/双线性变换的系数求解、仿射矩阵求逆等。

### 2.5 `Z.Agg.QuadratureOscillator`

```pascal
constructor Create(Frequency: Double; Amplitude: Double = 1);
procedure Next; procedure Reset;
property Amplitude/Frequency/Phase;
property sine/cosine;
```

- 内部维护一个二维向量 `(cos, sin)`；`Next` 用旋转矩阵 `[cos -sin; sin cos]` 推进一个频率步。
- `Frequency` 是**弧度/步**，不是 Hz；`Phase` 是 `-ArcTan2(y,-x)`，`Reset` 把相位归 0。
- `SetFrequency` 调 `FrequencyChanged` 重算旋转矩阵；`SetAmplitude` 只改幅度，不改相位。
- 适合程序化动画/波形，不是 AGG 渲染核心。

### 2.6 `Z.Agg.BitsetIterator`

```pascal
constructor Create(Bits: PInt8u; Offset: Cardinal = 0);
procedure IncOperator;
property Bit: Cardinal;
```

- 位序是 **MSB-first**：`FMask = $80 shr (Offset and 7)`；`IncOperator` 右移，越过 0 后下一字节、重置 `$80`。
- `Bit` 返回 `FBits^ and FMask`，即“非零表示 1”，不是 0/1；判断用 `<>0`。
- 不检查位图长度；调用方保证范围。

### 2.7 `Z.Agg.Control`（遗留/可能不可编译）

```pascal
TAggCustomAggControl = class(TAggCustomVertexSource)
  constructor Create(x1,y1,x2,y2: Double; FlipY: Boolean); virtual;
  ...
end;
```

- 提供矩形、矩阵、鼠标/键盘虚方法；`RenderControl` 把控件画到 rasterizer。
- **源码声明与实现签名不一致**：类声明 `Create(x1,y1,x2,y2,FlipY)`，实现 `constructor TAggCustomAggControl.Create;`（无参数）。该单元若被编译会报错；当前主流程未引用，按“遗留/未启用”处理。
- 不要把它当成可用的 UI 控件基类，除非你先修构造函数。

---

## 第 3 章 直接渲染器与描边

### 3.1 `TAggRendererPrimitives`

```pascal
constructor Create(RendBase: TAggRendererBase);
function Coord(c: Double): Integer;   // Trunc(c*256)
procedure Rectangle/SolidRectangle/OutlinedRectangle(...);
procedure Ellipse/SolidEllipse/OutlinedEllipse(...);
procedure Line(x1,y1,x2,y2; Last=False);
procedure MoveTo/LineTo(...);
property FillColor/LineColor: TAggColor;
```

- 直接用 `BlendHorizontalLine/BlendVerticalLine/BlendBar` 画，不经过扫描线。
- `Rectangle` 画四条边；`OutlinedRectangle` 先画边再填内部。
- `Coord` 是 `Trunc(c*256)`，即 24.8 定点；`Line` 的端点如果传像素浮点，要先 `Coord`。
- `Line` 的 `Last` 控制是否把当前点作为最后一段的终点（具体看实现）；`MoveTo/LineTo` 维护 `FCurrent`。
- `FillColor/LineColor` 是值拷贝；不拥有 `RendBase`。

### 3.2 `TAggRendererMarkers`

```pascal
constructor Create(RBuf: TAggRendererBase);
function Visible(x,y,r): Boolean;
procedure Square/Diamond/Circle/CrossedCircle/...
procedure Marker(x,y,r; MarkerType: TAggMarker);
procedure Markers(n; x,y,r; MarkerType); overload; ...
```

- 标记形状：方形、菱形、圆、十字圆、半椭圆、三角、四射线、十字、X、短横、点、像素。
- `Visible` 的源码：

```pascal
RC := RectInteger(x - r, y - r, x + y, y + r);
Result := RC.Clip(RenderBase.BoundingClipBox^);
```

**第三个参数是 `x + y`，不是 `x + r`**。这是一个明显 bug：当 `x+y` 很大时 `Visible` 总为 True（随后画到裁剪外被丢）；当 `x+y` 很小时标记被误判不可见。修复应为 `x + r`。在修之前，不要把 `Visible` 当可靠裁剪判断。

- `Markers` 批量版本支持每点不同半径/颜色；内部逐个调 `Marker`。
- `dot` 是小写方法名（源码如此），调用区分大小写时注意。

### 3.3 `TAggRendererOutlineAA`

```pascal
TAggRendererOutline = class
  procedure SetColor(c: PAggColor); virtual; abstract;
  procedure Semidot(cmp; Xc1,Yc1,Xc2,Yc2); virtual; abstract;
  procedure Line0(LP); Line1(LP,SX,SY); Line2(LP,EX,EY); Line3(LP,SX,SY,EX,EY);
  property AccurateJoinOnly/SubpixelWidth;
end;

TAggRendererOutlineAA = class(TAggRendererOutline)
  constructor Create(Ren: TAggRendererBase; Prof: TAggLineProfileAA);
  function Cover(d: Integer): Int8u;
  procedure BlendSolidHSpan/BlendSolidVSpan(...);
  ...
end;
```

- 它不生成扫描线，直接把 AA 线段写到 `TAggRendererBase`；`Line0..Line3` 分别处理无端点/一端/两端半圆。
- `TAggLineProfileAA` 是线宽剖面 LUT；`Cover(d)` 把距离转成覆盖率。
- `CMaxHalfWidth = 64`：半宽上限 64 像素；超宽线要拆。
- `AccurateJoinOnly` 控制拐角；`SubpixelWidth` 是当前线宽的子像素值。
- `TAggRasterizerOutlineAA` 用这个渲染器；见 03 篇第 9 章。
- 适合极快、极细的 AA 线；不适合复杂填充/渐变。

### 3.4 `TAggRendererOutlineImage`

```pascal
TAggPixelSource = class
  function Pixel(x,y): TAggRgba8; virtual; abstract;
  property width/height/WidthDouble/HeightDouble;
end;

TAggLineImageScale = class(TAggPixelSource) ...
TAggLineImagePattern = class
  constructor Create(aFilter: TAggPatternFilter); overload;
  constructor Create(aFilter; Src: TAggPixelSource); overload;
  procedure Build(Src: TAggPixelSource);
  procedure Pixel(p: PAggColor; x,y: Integer);
  property Filter/PatternWidth/LineWidth;
end;

TAggLineImagePatternPow2 = class(TAggLineImagePattern) ...
```

- 把一张图沿描边路径铺成“线纹理”；`TAggLineImagePattern` 负责把源图转成 pattern buffer，`TAggLineImagePatternPow2` 用 2 的幂掩码做快速 wrap。
- `PatternWidth` 是高分辨率宽度（24.8）；`LineWidth` 是半高。
- `TAggRendererOutlineImage` 继承 `TAggRendererOutlineAA`，在 `Line0..3` 里按沿线坐标采样图案。
- 适合“虚线/花边/纹理描边”；成本比纯色描边高。

### 3.5 `TAggMathStroke`

```pascal
TAggMathStroke = class
  constructor Create;
  procedure CalculateArc/CalculateMiter/CalculateCap/CalculateJoin(...);
  procedure AddVertex(VC: TAggPodBVector; x,y: Double);
  property LineCap/LineJoin/InnerJoin;
  property ApproximationScale/InnerMiterLimit/MiterLimit/width;
end;
```

- 这是 `TAggConvStroke` 的几何内核：给定顶点序列，生成描边轮廓的弧/斜接/帽/连接点。
- 默认：`width=0.5`、`MiterLimit=4.0`、`InnerMiterLimit=1.01`、`ApproximationScale=1.0`、`LineCap=lcButt`、`LineJoin=ljMiter`、`InnerJoin=ijMiter`。
- `width` 是**半宽**（`FWidth=0.5` 对应总宽 1）；与 `TAggConvStroke.width`（总宽）不同，别混。
- `CAggStrokeTheta=0.001` 是圆角连接的最小角度阈值（约 0.1°）。
- `CalculateArc` 生成圆弧顶点；`CalculateMiter` 生成斜接；`CalculateCap` 生成线帽；`CalculateJoin` 生成连接。
- `StrokeCalcArc/Miter/Cap/Join` 是独立函数版，直接写 `TAggPodDeque`。
- `TAggConvStroke` 可走 `VcgenStroke`（快、可能自交）或 `MathStroke`（精确、慢）；见 02 篇。

### 3.6 `TAggLineAABasics`

常量：

```
CAggLineSubpixelShift = 8;  CAggLineSubpixelSize = 256;
CAggLineMrSubpixelShift = 4; CAggLineMrSubpixelSize = 16;
```

`TAggLineParameters`：

```pascal
x1,y1,x2,y2,SX,SY: Integer;
Delta: TPointInteger;
Vertical: Boolean;
IncValue, Len, Octant: Integer;
procedure Initialize(x1,y1,x2,y2,Len);
function OrthogonalQuadrant/DiagonalQuadrant: Cardinal;
function SameOrthogonalQuadrant/SameDiagonalQuadrant(LP): Boolean;
```

- `Octant` 3 位：bit0 vertical，bit1 `SX<0`，bit2 `SY<0`；查表得正交/对角象限。
- `Vertical := Delta.y >= Delta.x`；`IncValue` 是主方向步进（`SY` 或 `SX`）。
- `LineMedResolution(x) = x >> 4`（中分辨率 1/16）；`LineHighResolution(x) = x`（24.8 已是高分辨率）。
- `LineDoubleHighResolution/LineCoord` 是兼容包装。
- `Bisectrix` 求两条线的角平分线方向；`FixDegenerateBisectrixStart/End` 处理退化（共线/反向）。
- 这些是描边 AA 的距离插值基础；`TAggDistanceInterpolator0..4` 用它算像素到边的距离。

### 3.7 `Z.Agg.ShortenPath`

```pascal
procedure ShortenPath(VertexSequence: TAggVertexSequence; s: Double; closed: Cardinal = 0);
```

- 从顶点序列**末尾**开始，按累计距离 `Dist` 删除点，直到剩余距离 ≤ `s`。
- 最后在 `Prev` 与 `Last` 之间线性插值，把 `Last.Pos` 移到距离 `s` 处；若插值后两点退化，删除 `Last`。
- `closed<>0` 时最后 `Close` 轮廓。
- 用于虚线/描边端点缩进；见 02 篇 `TAggConvDash` / `ConvStroke`。

---

## 第 4 章 Span 家族补遗

### 4.1 渐变 Alpha：`TAggSpanGradientAlpha`

```pascal
TAggSpanGradientAlpha = class(TAggSpanConvertor)
  constructor Create(inter; Gradient; Alpha_fnc: TAggGradientAlpha; d1,d2);
  procedure Convert(Span: PAggColor; x,y; Len);
  property Interpolator/GradientFunction/AlphaFunction;
  property d1/d2: Double;
end;

TAggGradientAlpha = class(TAggPodAutoArray);   // 256 项 Int8u?
TAggGradientAlphaX / XU8 / OneMinusXU8
```

- 它不是 `TAggSpanGenerator`，而是 `TAggSpanConvertor`：包在 `TAggSpanConverter` 里，对已有 span 做“按渐变距离改 alpha”。
- `AlphaFunction` 是 0..255 的 alpha LUT；`d1/d2` 是距离范围，内部乘 16 存整数。
- `TAggGradientAlphaX` 的 `ArrayOperator(x: TAggColor)` 返回 `x`（恒等）；`XU8` 返回 `x`；`OneMinusXU8` 返回 `255-x`。
- 适合“渐变淡出/淡入”而不改 RGB；比重新生成 span 便宜。
- 默认构造 `Create` 把指针置 nil、`FDownscaleShift=0`；直接 `Convert` 会 AV，必须用带参数构造。

### 4.2 轮廓渐变：`TAggGradientContour`

```pascal
TAggGradientContour = class(TAggCustomGradient)
  constructor Create(AD1=0, AD2=100);
  function ContourCreate(ps: TAggPathStorage): Pointer;
  property frame/ContourWidth/ContourHeight;
  property d1/d2;
end;
```

- `ContourCreate` 把路径光栅化到内部缓冲区，用 **Felzenszwalb 距离变换**（`dt` 函数）计算每个像素到轮廓的距离；`Calculate(x,y,d)` 返回距离值，供 `TAggSpanGradient` 当渐变坐标。
- `frame` 是轮廓外围留白（默认 10）；`ContourWidth/Height` 是缓冲尺寸。
- `d1/d2` 是距离映射范围；`Calculate` 会把距离钳到 `d1..d2`。
- 用途：沿轮廓的发光/描边渐变；成本较高（一次距离变换）。
- 内部缓冲 `FBuffer` 由对象释放；`ContourCreate` 返回裸指针，调用方不要释放。

### 4.3 图像渐变：`TAggGradientImage`

```pascal
TAggGradientImage = class(TAggCustomGradient)
  constructor Create;
  function ImageCreate(width,height): Pointer;
  function GetImageBuffer: Pointer;
  function Calculate(x,y,d): Integer;
  function GetColorFunction: TAggCustomArray;
  property PixelFormat/ImageWidth/ImageHeight/ImageStride;
end;

TAggOneColorFunction = class(TAggCustomArray)  // Size=1，永远返回同一个颜色
```

- 它把一张图当作“渐变函数”：`Calculate(x,y,d)` 按坐标采样图像的某个通道/亮度，返回 0..255 的渐变位置。
- `ImageCreate` 分配 `width*height` 的 32 位缓冲；`PixelFormat` 是 RGBA32；`GetImageBuffer` 返回裸指针。
- `GetColorFunction` 返回 `TAggOneColorFunction`，Size=1；这意味着**颜色表只有一项**，渐变输出是单色！实际用法通常不是直接配 `TAggSpanGradient`，而是把 `Calculate` 的结果当 alpha/遮罩。
- 源码 `TAggOneColorFunction.Create` 为空，`FColor` 未初始化；`ArrayOperator` 返回未初始化颜色。不要直接把它当颜色 LUT。
- 该单元更像“图像驱动的距离/遮罩函数”，不是通用多色渐变。

### 4.4 图案 Span 家族

| 类 | 作用 |
|---|---|
| `TAggSpanPattern` | 基础图案生成器：给定 pattern buffer/filter/interpolator，产出颜色 |
| `TAggSpanPatternRgb` / `Rgba` | 3/4 字节图案包装 |
| `TAggSpanPatternFilterRgb/Rgba/Gray` | 带滤波的图案生成（NN/Bilinear） |
| `TAggSpanPatternResampleRgb/Rgba/Gray` | 图案重采样（缩放时） |

共同点：

- pattern buffer 是“行指针数组”，不是 `TAggRenderingBuffer`；`TAggPatternFilter` 只认 `Buf + x/y`。
- `Dilation` 决定额外边界；Bilinear 需要 +1 行/列。
- 图案坐标通常是 24.8 子像素；`PixelHighResolution` 做双线性并四舍五入。
- repeat/reflect 在 pattern buffer 构建阶段做，不在采样函数里做。
- 图案生成器不拥有 pattern buffer/filter/interpolator；调用方保证生命周期。

### 4.5 `TAggSpanSubdivAdaptor`

- 把一个 span 生成器包装成“每 N 像素重新 `SetBegin`”的版本，减少长 span 的 DDA 累积误差。
- 适合渐变/图像在很宽的 span 上插值；代价是多次 `Generate` 调用。
- 具体 `SubdivShift`/阈值看实现；默认按 16 像素细分。

### 4.6 插值器补遗

| 类 | 作用 |
|---|---|
| `TAggSpanInterpolatorAdaptor` | 把任意 `TAggTrans*` 包装成插值器 |
| `TAggSpanInterpolatorTrans` | 仿射变换插值 |
| `TAggSpanInterpolatorPerspective` | 3x3 透视插值 |
| `TAggSpanInterpolatorLinearSubdiv` | 线性插值 + 定期重同步 |

- `TAggSpanInterpolatorPerspective` 用 3x3 矩阵，`SetBegin` 计算齐次坐标；`Coordinates` 做透视除法。
- `TAggSpanInterpolatorTrans` 只支持仿射；比 perspective 快。
- `TAggSpanInterpolatorAdaptor` 的 `Transformer` 可以是任意 `TAggTransAffine` 子类；它只调用 `Transform`。
- 所有插值器都不是线程安全的；每个 span generator 一套。

### 4.7 图像 Span/Resample 补遗

| 类 | 源格式 | 说明 |
|---|---|---|
| `TAggSpanImageFilterRgb` | RGB24/BGR24 | 3 字节步进 |
| `TAggSpanImageFilterGray` | Gray8 | 1 字节步进 |
| `TAggSpanImageResampleRgb` | RGB24 | 仿射重采样 |
| `TAggSpanImageResampleGray` | Gray8 | 仿射重采样 |
| `TAggSpanImageResampleRgba` | RGBA/BGRA | 4 字节重采样 |
| `TAggSpanImageResample` | 抽象基类 | 定义 `Generate` 协议 |

- 这些类的边界/背景/滤波语义与 04/05 篇的 RGBA 版本一致，只是步进/通道数不同。
- `TAggSpanImageResample` 抽象基类不直接使用；要用具体 Rgba/Rgb/Gray 子类。
- RGB/Gray 版本没有 `Order` 参数（通道顺序固定），BGRA 源要用 RGBA 版本 + `CAggOrderBgra`。

### 4.8 Gouraud 补遗

| 类 | 颜色 | 说明 |
|---|---|---|
| `TAggSpanGouraud` | `TAggColor` | 通用三顶点插值，同时是 vertex source |
| `TAggSpanGouraudRgba` | `TAggRgba8` | 4 字节优化 |
| `TAggSpanGouraudGray` | 灰度 | 1 字节优化 |

- 三者都实现 `VertexSource` + `SpanGenerator`；`Triangle` 生成扩张后的 6 边形，颜色用原始三角形重心坐标。
- `d` 是扩张量，不是 alpha；大 `d` 会让覆盖范围变大，但颜色插值仍按原三角形。
- `TAggSpanGouraudRgba` 的 `SetColors` 收 `PAggRgba8`；`TAggSpanGouraud` 收 `PAggColor`（含 `v`）。

---

## 第 5 章 像素格式补遗

### 5.1 `TAggPixelFormatRgbPacked`（RGB555/565）

```pascal
procedure PixelFormatRgb555(out PixF; rb);
procedure PixelFormatRgb565(out PixF; rb);
procedure PixelFormatRgb555Pre(...);
procedure PixelFormatRgb565Pre(...);
procedure PixelFormatRgb555Gamma(...; Gamma: TAggGamma);
procedure PixelFormatRgb565Gamma(...; Gamma: TAggGamma);
```

- `PixWidth=2`，每像素 16 位；`Row` 用 `Fmt5x5Row`，行内按 `Int16u` 步进。
- 555：5-5-5；565：5-6-5；`Rgb565ToRgb555` 转换见 05 篇。
- **`ForEachPixel=nil`、`GammaDirApply=nil`、`GammaInvApply=nil`**：对这些格式调用 `PreMultiply/DeMultiply/ApplyGammaDir/Inv` 会 AV。需要预乘/gamma 时先转 RGBA32 或自己实现。
- `*Pre` 版本使用预乘混合公式；`*Gamma` 版本带 `TAggGamma` 表。
- 适合老式 16 位显示/内存敏感场景；现代管线优先 RGBA32。

### 5.2 `PixelFormatGray/Rgb/Rgba` 包装

- `Z.Agg.PixelFormatGray.pas`：`PixelFormatGray8`、`Gray8Pre`、`Gray8Gamma` 等；`PixWidth=1`。
- `Z.Agg.PixelFormatRgb.pas`：`PixelFormatRgb24/Bgr24` 及 Pre/Gamma；`PixWidth=3`。
- `Z.Agg.PixelFormatRgba.pas`：`PixelFormatRgba32/Bgra32/Argb32/Abgr32` 及 Pre/Gamma/Cubl；`PixWidth=4`。
- 这些 `.pas` 只是把 `Z.Agg.PixelFormat*.inc` 里的函数指针装到 `TAggPixelFormatProcessor`；具体公式在 inc 里。
- `PixelFormatCustomBlendRgba` 接收 `Blender` 函数 + `Order`；`BlendModeAdaptorRgba` 是 30 种混合模式的入口。

### 5.3 `*Pre` / `*Gamma` inc 的命名约定

| 后缀 | 含义 |
|---|---|
| `Pre` | 预乘 alpha 格式；源 RGB 假定已乘 alpha |
| `Gamma` | 带 `TAggGamma` 表的格式；读写时映射颜色 |
| `Cubl` | CUBL 32 位格式（带 cover 的混合） |
| 无后缀 | 直通 alpha / 普通格式 |

- `Pre` 不是“性能优化”，是**语义不同**；直通颜色配预乘格式会变暗，预乘颜色配直通格式会变亮。
- `Gamma` 格式的 `GammaDirApply/InvApply` 会遍历像素；普通格式也可能有这两个指针，取决于 inc。
- 15 个 inc 是同一套函数在不同字节序/位宽下的展开；不要手工改其中一个而不同步其它。

### 5.4 `TAggPixelFormatTransposer`

- 把图像的 x/y 互换（转置），用于 `Blur` 的“水平模糊两次 = 垂直模糊”。
- `PixelFormatTransposer(out PixF; rb)` 创建一个包装器；`Row(y)` 映射到原图的列。
- 转置器不拥有原 buffer；生命周期由调用方保证。
- 转置后宽高互换，`PixWidth` 不变；`BlendPixel` 的坐标语义也互换。

---

## 第 6 章 `TAgg2D` 门面 API 索引

### 6.1 构造与默认值

```pascal
constructor Create(PixelFormat: TAggPixelFormat = pfBGRA);
constructor Create(buffer: PInt8u; width,height; stride; PixelFormat = pfBGRA);
destructor Destroy;
```

默认：

| 属性 | 默认 |
|---|---|
| `PixelFormat` | `pfBGRA` |
| `BlendMode` | `bmAlpha` |
| `ImageBlendMode` | `bmDestination` |
| `MasterAlpha` | 1 |
| `AntiAliasGamma` | 1 |
| `FillColor` | 白 (255,255,255,255) |
| `LineColor` | 黑 (0,0,0,255) |
| `LineWidth` | 1 |
| `LineCap/LineJoin` | `lcRound`/`ljRound` |
| `FillEvenOdd` | False（非零） |
| `ImageFilter` | `ifBlackman144` |
| `ImageResample` | `irNever` |

`Attach` 会重置路径/变换/颜色/线宽，`ClipBox(0,0,w,h)`，filter 改 bilinear，master alpha/AA gamma=1，rasterizer gamma none，blend `bmAlpha`。详见 01 篇。

### 6.2 Setup / 属性

| 方法组 | 方法 |
|---|---|
| 绑定 | `Attach(buffer,w,h,stride)`、`Attach(img)` |
| 裁剪 | `ClipBox(x1,y1,x2,y2)`、`ClipBox: TRectDouble` |
| 清屏 | `ClearAll`、`ClearClipBox` |
| 坐标 | `WorldToScreen`、`ScreenToWorld`、`AlignPoint`、`InBox` |
| 颜色 | `SetFillColor/SetLineColor/SetImageBlendColor`、`NoFill/NoLine` |
| 渐变 | `FillLinearGradient/LineLinearGradient`、`FillRadialGradient/LineRadialGradient` |
| 虚线 | `RemoveAllDashes/AddDash` |
| 属性 | `AntiAliasGamma/ImageBlendColor/FillColor/LineColor/ImageFilter/BlendMode/LineWidth/LineJoin/LineCap/FillEvenOdd/ImageResample/Row/ImageBlendMode/MasterAlpha` |

`ClearAll` 忽略裁剪框清整幅；`ClearClipBox` 走 `CopyBar(0,0,w,h)`，会尊重当前 clip，详见 04 篇 5.2。

### 6.3 变换

| 方法 | 语义 |
|---|---|
| `GetTransformations/SetTransformations/ResetTransformations` | 读写 6 元素仿射 |
| `Affine(tr)` / `Affine(var tr)` | 直接设矩阵 |
| `Rotate(angle)` | 弧度；`Multiply`，调用顺序=应用顺序 |
| `Scale(SX,SY)` | 缩放 |
| `Skew(SX,SY)` | 斜切 |
| `Translate(x,y)` | 平移 |
| `Parallelogram(x1,y1,x2,y2, Para)` | 由矩形+平行四边形求变换 |
| `viewport(World..., Screen..., opt)` | 世界→屏幕视口 |

所有变换都是 `FTransform.Multiply`；先 `Translate` 后 `Rotate` 与先 `Rotate` 后 `Translate` 结果不同。见 02 篇矩阵约定。

### 6.4 形状

| 方法 | 说明 |
|---|---|
| `Line(x1,y1,x2,y2)` | 线段 |
| `Triangle(x1,y1,x2,y2,x3,y3)` | 三角形 |
| `Rectangle(x1,y1,x2,y2)` | 矩形 |
| `RoundedRect(...)` | 圆角矩形，支持四角不同半径 |
| `Ellipse(Cx,Cy,RX,RY)` | 椭圆 |
| `Circle(Cx,Cy,r)` | 圆 |
| `Arc(Cx,Cy,RX,RY,Start,Sweep)` | 圆弧；角度单位弧度 |
| `Star(Cx,Cy,r1,r2,startAngle,NumRays)` | 星形 |
| `Curve(x1..x3)` / `Curve(x1..x4)` | 二次/三次曲线 |
| `Polygon(xy,NumPoints,flag)` | 多边形；默认 fill+stroke |
| `Polyline(xy,NumPoints)` | 折线 |

`Polygon` 的 `flag` 是 `TAggDrawPathFlag`；`Polyline` 不加闭合。

### 6.5 路径命令

| 方法 | 说明 |
|---|---|
| `ResetPath` | 清空当前路径 |
| `MoveTo/MoveRel` | 绝对/相对移动 |
| `LineTo/LineRel` | 直线 |
| `HorizontalLineTo/Rel`、`VerticalLineTo/Rel` | 水平/垂直 |
| `ArcTo/ArcRel` | SVG 弧 |
| `QuadricCurveTo/Rel` | 二次曲线（可省略控制点） |
| `CubicCurveTo/Rel` | 三次曲线 |
| `ClosePolygon` | 闭合 |
| `DrawPath(flag)` | 变换后绘制 |
| `DrawPathNoTransform(flag)` | **空实现**（源码怪癖，见 01 篇） |

### 6.6 图像

| 方法组 | 说明 |
|---|---|
| `TransformImage(img, srcRect, dstRect/parallel)` | 变换绘制图像 |
| `TransformImagePath(...)` | 把图像作为路径填充 |
| `BlendImage(img, ..., alpha)` | 无变换混合 |
| `CopyImage(img, ...)` | 直接拷贝含 alpha |

所有图像方法最终走 `RenderImage`；`RenderImage` 的 filter/resample/预乘语义见 04 篇第 9 章。

### 6.7 门面缺陷清单（汇总）

| 缺陷 | 影响 | 规避 |
|---|---|---|
| `DrawPathNoTransform` 空实现 | 调用无效果 | 用 `DrawPath` |
| `SetBlendMode` 只写 comp 像素格式 | 普通路径仍是 bmAlpha/source-over | 需要混合模式时走 comp 路径 |
| `SetMasterAlpha` 改 rasterizer gamma 的 alpha 乘子 | 不是全局像素 alpha | 需要全局 alpha 用像素格式 alpha |
| `TAgg2DImage.PreMultiply` `@Self` | 可能 AV/写错 | 不调用；或修源码 |
| `TAggSpanConvImageBlend` 4 字节步进 5 字节 span | 非默认图像混合模式错位 | 保持 bmDestination/不透明混合色 |
| `RenderImage` 只处理 pfRGBA/pfBGRA | 其它格式未初始化 | 只用这两种格式 |
| `ClearClipBox` 用 `CopyBar(0,0,w,h)` | 尊重 clip，但上界闭区间 | 理解闭区间，不要期望排他 |
| `ImageFilter` 默认 Blackman144 | 大核慢 | `SetImageFilter(ifBilinear)` |
| `TAgg2DImage.PreMultiply` 固定 RGBA 顺序 | ARGB/ABGR 会乘错通道 | 只用 RGBA/BGRA，或自己乘 |

---

## 第 7 章 全单元归属速查表（补遗）

下表只列“前五篇没有单独展开”或“容易被忽略”的单元；完整 158 行见 `05_附录/文件清单与单元索引.md`。

| 单元 | 行数 | 角色 | 关键点 |
|---|---|---|---|
| `Z.Agg.AlphaMaskUnpacked8` | 958 | Alpha 遮罩 | 通道/亮度→0..255；step/offset |
| `Z.Agg.Array_LIB` | 814 | POD 容器/排序 | 连续/块状/分配器；不初始化 |
| `Z.Agg.ArrowHead` | 180 | 箭头几何 | 给描边/标记用 |
| `Z.Agg.Basics` | 875 | 类型/常量/路径判定 | `PtrComp`、`IsVertex`、`AggGetMem` |
| `Z.Agg.BitsetIterator` | 68 | 位图迭代 | MSB-first；`Bit` 非布尔 |
| `Z.Agg.BoundingRect` | 274 | 包围盒 | 控制点也算顶点 |
| `Z.Agg.ClipLiangBarsky` | 497 | 线段裁剪 | 4 位裁剪码；1e-30 bump |
| `Z.Agg.Control` | 163 | 遗留控件 | 构造签名不一致，可能不可编译 |
| `Z.Agg.DdaLine` | 279 | 整数 DDA | 三种插值器；24.8/中分辨率 |
| `Z.Agg.GradientLut` | 217 | 多色标 LUT | ≥2 标；去重；未初始化风险 |
| `Z.Agg.ImageFilters` | 802 | 滤波核/LUT | 14 位权重；半径/直径/相位 |
| `Z.Agg.LineAABasics` | 204 | 线 AA 基础 | 八分象限、角平分线 |
| `Z.Agg.Math` | 518 | 几何/数值 | 叉积、交点、面积、Bessel |
| `Z.Agg.MathStroke` | 749 | 描边几何内核 | 半宽；miter/cap/join |
| `Z.Agg.pas` | 2084 | 门面 | `TAgg2D`/`TAgg2DImage`/`TAggSpanConvImageBlend` |
| `Z.Agg.PixelFormatRgbPacked` | 212 | RGB555/565 | `ForEachPixel=nil` |
| `Z.Agg.PixelFormatTransposer` | 176 | 图像转置 | 供 Blur 复用 |
| `Z.Agg.QuadratureOscillator` | 124 | 二维振荡器 | 弧度/步；旋转矩阵 |
| `Z.Agg.RendererMarkers` | 1247 | 标记 | `Visible` 的 `x+y` bug |
| `Z.Agg.RendererOutlineAA` | 1707 | AA 线直绘 | `Line0..3`；半宽上限 64 |
| `Z.Agg.RendererOutlineImage` | 939 | 纹理描边 | 图案沿线铺 |
| `Z.Agg.RendererPrimitives` | 277 | 直接图元 | 线/矩形/椭圆；无扫描线 |
| `Z.Agg.RenderingBufferDynaRow` | 132 | 按需行缓冲 | RowXY 分配；Row 整行 |
| `Z.Agg.ShortenPath` | 76 | 端点缩进 | 从末尾删点+插值 |
| `Z.Agg.SimulEq` | 162 | 线性方程 | 高斯消元/奇异返回 False |
| `Z.Agg.SpanGradientAlpha` | 154 | 渐变 alpha 转换器 | 不是 generator |
| `Z.Agg.SpanGradientContour` | 371 | 轮廓距离渐变 | Felzenszwalb DT；成本高 |
| `Z.Agg.SpanGradientImage` | 216 | 图像驱动渐变 | 单色 LUT，功能有限 |
| `Z.Agg.SpanSubdivAdaptor` | 153 | span 细分 | 减少 DDA 误差 |
| `Z.Agg.SpanInterpolatorAdaptor` | 89 | 插值器适配 | 包装 Trans* |
| `Z.Agg.SpanInterpolatorPerspective` | 509 | 透视插值 | 3x3 齐次 |
| `Z.Agg.SpanPatternFilter*` | 374/479/412 | 图案滤波 | NN/Bilinear；`Dilation` |
| `Z.Agg.SpanPatternResample*` | 277/296/303 | 图案重采样 | 缩放用 |
| `Z.Agg.SpanPatternRgb/Rgba` | 107/107 | 图案包装 | 3/4 字节 |
| `Z.Agg.SpanImageFilterRgb/Gray` | 754/546 | 图像滤波 | 3/1 字节源 |
| `Z.Agg.SpanImageResampleRgb/Gray/Rgba` | 355/292/353 | 图像重采样 | 仿射 |
| `Z.Agg.SpanGouraudRgba/Gray` | 361/204 | Gouraud 优化 | 4/1 字节色 |
| `Z.Agg.PixelFormatGray/Rgb/Rgba` | 286/267/1456 | 像素格式包装 | 函数指针表 |
| `Z.Agg.PixelFormat*Pre/Gamma/Cubl` | 15 个 inc | 像素格式变体 | 语义不同，不能混用 |
| `Z.Agg.RasterizerScanLine` | 79 | 光栅化器基类 | 接口/枚举 |
| `Z.Agg.RendererScanLine` | 692 | 扫描线渲染器 | AA/solid/bin；见 04 |
| `Z.Agg.Scanline` | 106 | 扫描线基类 | span 迭代器协议 |
| `Z.Agg.ScanlineStorage*` | 1194/637 | 扫描线缓存 | 序列化；见 03 |

---

## 第 8 章 使用范式

### 8.1 用 `TAggPodArray` 存临时顶点

```pascal
VertexBuf := TAggPodArray.Create(SizeOf(TPointDouble));
VertexBuf.Allocate(N, 0);        // 不初始化
for i := 0 to N-1 do
  PPointDouble(VertexBuf[i])^ := PointDouble(...);
```

- `Allocate` 不保留旧内容、不清零；`VertexBuf[i]` 是 `Pointer`，要强转。
- 生命周期内不要 `Free` 裸指针；由 `TAggPodArray` 管理。

### 8.2 用 `TAggPodDeque` 存变长顶点序列

```pascal
Seq := TAggPodDeque.Create(SizeOf(TAggVertexDistance), 6);
Seq.Add(@v);
for i := 0 to Seq.Size-1 do
  PAggVertexDistance(Seq[i])^ ...
```

- 不能 `Move(Seq.Data^, ...)`；块间不连续。
- 需要连续块时用 `AllocateContinuousBlock`。

### 8.3 用 `BoundingRect` 算控制点包围盒

```pascal
if BoundingRect(Path, @PathIDs[0], 0, 1, @x1,@y1,@x2,@y2) then
  ...
```

- 结果包含曲线控制点，不是紧包围盒；要精确包围盒先把曲线扁平化（`TAggConvCurve`）再算。
- 无顶点时返回 False，输出仍是 `(1,1,0,0)`。

### 8.4 用 Liang-Barsky 裁边

```pascal
Flags := ClipLiangBarskyDouble(x1,y1,x2,y2, @ClipBox, @cx1,@cy1);
```

- `ClipBox` 是 `TRectDouble`；函数原地改写 `cx1/cy1` 为裁剪后的起点。
- 返回值是裁剪码/端点数，具体按调用点解释；不要只看 0/非0。

### 8.5 用 `TAggRendererMarkers` 画标记

```pascal
Markers := TAggRendererMarkers.Create(RenderBase);
Markers.FillColor := AggColor(...);
Markers.LineColor := AggColor(...);
Markers.Marker(x, y, 3, meCircle);
```

- `Visible` 有 `x+y` bug；关键场景自己判断 `InBox`，或修源码。
- `r=0` 画单像素；`r>0` 画轮廓/填充。

### 8.6 用 `TAggMathStroke` 生成描边轮廓

```pascal
Stroke := TAggMathStroke.Create;
Stroke.width := 2.0;          // 半宽！总宽约 4
Stroke.LineJoin := ljRound;
Stroke.CalculateJoin(VC, v0, v1, v2, len1, len2);
```

- `width` 是半宽；`TAggConvStroke.width` 是总宽。两者不要混。
- `VC` 是 `TAggPodBVector`，元素 `TAggVertexDistance`；`CalculateJoin` 直接往里追加。

### 8.7 用 `TAgg2D` 画基本图元

```pascal
Agg.Attach(@Pixels[0], W, H, W*4);
Agg.ClearAll(255,255,255);
Agg.FillColor := AggColor(255,0,0,255);
Agg.Rectangle(10,10,100,100);
Agg.LineColor := AggColor(0,0,0,255);
Agg.LineWidth := 2;
Agg.DrawPath(dpfFillAndStroke);
```

- `Rectangle` 只加路径，不立即画；要 `DrawPath`。
- `FillColor/LineColor` 是 `TAggColorRgba8`（r,g,b,a 顺序）。
- `LineWidth` 是总宽（与 `MathStroke` 的半宽不同）。

---

## 第 9 章 反例集

### ❌ 把 `AggGetMem` 当清零分配

```pascal
AggGetMem(p, size);   // 内容是随机旧数据
```

✅ 需要零初始化时 `FillChar(p^, size, 0)`。

### ❌ 把 `TAggPodArray.Allocate` 当 `Resize`

`Allocate` 重新分配并**丢弃旧内容**；要保留内容用 `Resize` 或自己拷贝。

### ❌ 对 `TAggPodDeque` 取 `Data` 连续访问

块间不连续，`Data` 只是块指针表/首块；越界读。用 `[]`/`Curr/Next`。

### ❌ 把 `BoundingRect` 当曲线紧包围盒

它统计所有 `IsVertex`，包括控制点；曲线实际范围可能更小。要精确先扁平化。

### ❌ 把 `Visible(x,y,r)` 当可靠判断

源码用 `x+y` 而不是 `x+r`；大坐标总为 True，小坐标误判 False。

### ❌ 给 `TAggMathStroke.width` 传总宽

它内部当半宽用，描边会比预期宽一倍。总宽用 `TAggConvStroke.width`。

### ❌ 把 `TAggSpanGradientAlpha` 当 `SpanGenerator`

它是 `TAggSpanConvertor`，必须包在 `TAggSpanConverter` 里，对内层生成的 span 做后处理。

### ❌ 直接配 `TAggGradientImage.GetColorFunction` 给 `SpanGradient`

它只有 1 项颜色，且 `FColor` 未初始化；渐变会变单色/垃圾。它适合做距离/遮罩函数，不是多色 LUT。

### ❌ 对 RGB555/565 调 `PreMultiply/ApplyGamma`

这些格式的 `ForEachPixel/GammaDirApply/GammaInvApply` 是 nil；调用即 AV。

### ❌ 把 `Control` 当可用控件基类

构造声明与实现签名不一致，单元可能无法编译；主流程未引用。

### ⚠️ `TAggBitsetIterator.Bit` 不是 0/1

返回的是掩码值（0 或 `$80/$40/...`）；判断用 `<>0`。

### ⚠️ `TAggDdaLineInterpolator.Initialize` 的 `Count=0`

`FInc := ... div Count` 会除零；调用方保证 Count>0。

### ⚠️ `RemoveDuplicates` 不截断尾部

它只返回新长度；旧尾部还在，后续 `Size` 仍是旧值。要 `CutAt(Result)`。

---

## 第 10 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 容器里读到随机值 | `Allocate/Create` 不初始化 | `Zero` 或 `FillChar` |
| 取 deque 元素崩溃 | 把块状 deque 当连续数组 | 用 `[]`/`Curr/Next` |
| 包围盒偏大 | 控制点被算进 `IsVertex` | 先扁平化曲线再算 |
| 标记时隐时现 | `Visible` 的 `x+y` bug | 自己 `InBox` 或修源码 |
| 描边宽一倍 | `MathStroke.width` 是半宽 | 传总宽的一半，或改用 `ConvStroke` |
| 裁剪后线段方向反 | Liang-Barsky 输出端点顺序 | 检查 `t` 区间/端点赋值 |
| 线性方程返回 False | 矩阵奇异/主元全 0 | 检查系数；加正则/换方法 |
| 位图迭代读错位 | MSB-first/Offset 位序 | 用 `Offset` 按位对齐；判断 `Bit<>0` |
| 渐变 alpha 不生效 | `SpanGradientAlpha` 没包进 `SpanConverter` | 用 `TAggSpanConverter` 包装 |
| 图像渐变只有单色 | `TAggGradientImage` 的 LUT Size=1 | 不要直接当多色 LUT |
| RGB555 预乘崩溃 | `ForEachPixel=nil` | 转 RGBA32 再预乘 |
| `Control` 编译失败 | 构造签名不一致 | 不编译该单元/先修源码 |
| `PodDeque` 扩容后旧指针失效 | 块指针表重分配 | 不要长期保存 `Curr` 返回的指针；用索引 |
| `AggFreeMem` 后仍访问 | 释放后指针置 nil，但别名仍指向 | 释放后不再使用任何别名 |

---

## 第 11 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `TAggPodDeque.Clear` vs `RemoveAll` | 两个方法都存在 | 前者是否释放块、后者是否只重置，未逐行确认；内存行为不要假设 |
| `TAggPodDeque.AllocateContinuousBlock` 返回值 | 返回 `Integer` | 失败是 -1 还是 0，需看实现；调用点按 -1 处理更安全 |
| `BoundingRect` 是否包含控制点 | 只统计 `IsVertex` | `IsVertex` 对 Curve3/4 为 True；是否还有其它命令被算入，需逐命令核对 |
| `ClipLiangBarsky` 返回值 | 返回 `Cardinal` | 是“端点数”还是“裁剪码”，不同调用点可能不同；按调用点解释 |
| `TAggRendererMarkers.Visible` 的 `x+y` | 源码明确 | 是否为笔误/有意，未确认；按 bug 处理 |
| `TAggControl` 构造签名 | 声明/实现不一致 | 该单元是否被主工程编译，未确认；可能整体是死代码 |
| `TAggSpanGradientAlpha` 的 AlphaFunction 尺寸 | `TAggGradientAlpha = TAggPodAutoArray` | 默认 256 项？构造是否分配，未逐行确认；用前 `Size` 检查 |
| `TAggGradientImage` 的 `Calculate` 通道 | 采样图像 | 取哪个通道/亮度、如何映射到 `d1..d2`，未逐行确认 |
| `TAggGradientContour` 的距离变换边界 | `dt` + `frame` | `frame` 外是否填 `CInfinity`、`d1/d2` 如何钳制，需实测 |
| `TAggSpanSubdivAdaptor` 的细分阈值 | 默认 16 | 是否按 `SubpixelShift` 变化，未确认 |
| `TAggSpanInterpolatorPerspective` 的矩阵布局 | 3x3 | 与 `TAggTransPerspective` 的 8 系数如何互转，需看构造 |
| `TAggPixelFormatRgbPacked` 的 `BlendFromLUT` | 函数指针已装 | `ForEachPixel=nil` 是否影响 `BlendFromLUT`，未确认 |
| `TAgg2D.RenderImage` 的 `case` 无 else | 只列 pfRGBA/pfBGRA | 其它枚举值未来扩展时会未初始化；当前枚举只有两个 |
| `TAgg2DImage.PreMultiply` 的 `@Self` | 源码明确 | 编译器是否把 `@Self` 当对象引用，未运行验证；按高风险处理 |
| `TAggSpanConvImageBlend` 步进 | 4 字节 vs 5 字节 | 默认路径跳过；非默认路径错位程度需实测 |

---

## 第 12 章 AGG 分册总结与阅读路径

### 12.1 一句话总结每层

| 层 | 一句话 |
|---|---|
| 基础 | `Basics` 定义类型/常量/路径判定；`Math`/`Array_LIB` 提供几何与 POD 容器 |
| 路径 | `VertexSource` 拉模式；`PathStorage` 存命令；`ConvCurve` 扁平化；`ConvStroke/Dash` 变形 |
| 光栅化 | 24.8 边→cell 的 Cover/Area；排序后逐行输出 span；填充规则/gamma/裁剪 |
| Span | `SpanGenerator` 产出 5 字节 `TAggColor`；插值器把屏幕坐标映射到源坐标 |
| 渲染 | `RendererScanLine` 消费 span + cover；`RendererBase` 裁剪；`PixelFormat` 混合 |
| 后处理 | 滤波核/LUT、Stack/Recursive Blur、GammaLUT、AlphaMask、GradientLut |

### 12.2 推荐阅读顺序

1. `00_总览与阅读指南.md` → 建立五子系统/四层编码概念。
2. `04_AGG矢量引擎/01_AGG_总览与像素编码.md` → 分层、颜色、30 种混合、门面。
3. `04_AGG矢量引擎/02_AGG_路径_曲线_变换.md` → 路径/矩阵/曲线/描边。
4. `04_AGG矢量引擎/03_AGG_光栅化与扫描线.md` → cell/扫描线。
5. `04_AGG矢量引擎/04_AGG_Span与渲染器.md` → span/渲染/像素混合。
6. `04_AGG矢量引擎/05_AGG_滤波_模糊_混合.md` → 滤波/模糊/遮罩/gamma。
7. 本篇 → 工具/容器/直接渲染器/API 索引。
8. `05_附录/文件清单与单元索引.md` → 按文件查归属。

### 12.3 给 AI 的使用规则（AGG 专属）

1. **先问“在哪一层”**：路径问题看 02，覆盖率看 03，颜色/混合看 04，滤波看 05，工具看 06。
2. **坐标先问“像素还是 24.8”**：`MoveTo/LineTo(Integer)` 收 24.8；`Double` 版本收像素；`Coord` 是 `Trunc(c*256)`。
3. **颜色先问“TAggColor 还是 TAggRgba8”**：前者 5 字节含 `v`，后者 4 字节；不要互转数组。
4. **混合先问“直通还是预乘”**：`PixelFormatRgba32` 直通；`BlendModeAdaptorRgba` 会预乘；`*Pre` 格式假定已预乘。
5. **裁剪先问“闭区间还是排他”**：AGG 的 `TRectInteger`/`RendererBase` 多为闭区间；`FillRect` 在 MemoryRaster 是排他，别跨库混用。
6. **不确定就标“源码怪癖”**：`Visible` 的 `x+y`、`DrawPathNoTransform` 空实现、`PreMultiply @Self`、`SpanConvImageBlend` 步进，都是源码事实，不要替它圆。

### 12.4 与其它分册的衔接

- `02_光栅核心` 的 `TMRaster` 是另一套像素容器；AGG 的 `TAggRenderingBuffer` 不拥有像素，二者可以互转但 stride/字节序要自己处理。
- `03_图像编码` 的 PNG/JPEG/JLS 输出 `TMRaster`；要喂给 AGG，先 `Attach` 像素指针并确认 BGRA/RGBA 顺序。
- `01_渲染引擎` 的 `TDrawEngine` 是更高层门面；它内部可能用 AGG 或 MemoryRaster，不要把 `TDrawEngine` 的坐标/颜色约定套到 AGG。

---

## 第 13 章 结语

AGG 分册到此覆盖 158 个单元。最后记住三句话：

1. **分层比细节重要**：先定位到“路径/光栅化/Span/渲染/后处理/工具”，再查对应篇。
2. **字节与坐标是最大坑**：5 字节 `TAggColor`、24.8 定点、闭区间裁剪、直通/预乘，任何一条错都会让结果“看起来像渲染 bug”。
3. **源码有怪癖，知识库不替它圆**：`Visible` 的 `x+y`、`Control` 构造签名、`PreMultiply @Self`、`SpanConvImageBlend` 步进，都是已记录的缺陷；用之前先规避或修。
