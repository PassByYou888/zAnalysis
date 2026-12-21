> **定位**：本册讲 AGG 把「已扁平化的多边形边」变成「逐行覆盖率」的全过程：24.8 定点坐标、单元格（cell）的 Cover/Area 双累加、扫描线生成、非零/奇偶填充、gamma 表、裁剪、扫描线容器与序列化、复合光栅化器、布尔运算。  
> **承诺**：读完本篇，不需要打开 `Z.Agg.RasterizerCellsAA.pas`、`Z.Agg.RasterizerScanlineAA.pas`、`Z.Agg.Scanline*.pas`、`Z.Agg.RasterizerCompoundAA.pas` 也能正确接入或替换这一层。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为本知识库编写时的实际位置。

---

## 第 0 章 快速定位

### 0.1 它是什么

AGG 的光栅化层接收**整数化的边**（24.8 定点，1 像素 = 256 子像素），把每条边切成若干「水平线片段」，再把片段累加到它穿过的像素单元格里。每个单元格保存两个量：

- `Cover`：该单元格被边穿过的**垂直覆盖量**（带方向的正负累计）。
- `Area`：该单元格内「水平位置 × 垂直增量」的**面积量**（带方向）。

排序后，按 y 逐行输出 `TAggCustomScanLine`：一行由若干 span 组成，每个 span 是 `x, Len, Covers[]`。渲染器只认这个协议，不关心多边形。

它**不是**：

- 不是抗锯齿算法本身；AA 来自「子像素精度 + 面积/覆盖公式 + gamma 表」。
- 不是描边器；描边由 `TAggConvStroke` 等转换器先把轮廓变成闭合多边形，再进入本层。
- 不是像素写入器；真正写像素的是 `TAggRendererBase` / `TAggPixelFormatProcessor`（见第 04 篇）。
- 不是位图缩放/旋转器；图像重采样走 `TAggSpanGenerator` 与图像滤镜。

### 0.2 分层位置

```mermaid
flowchart TB
  VS[VertexSource<br/>路径/曲线/变换] --> FLAT[ConvCurve<br/>曲线扁平化]
  FLAT --> RAST[TAggRasterizerScanLineAA<br/>边→cell]
  RAST --> CELL[TAggRasterizerCellsAA<br/>Cover/Area 累加]
  CELL --> SORT[SortCells<br/>按 y 分桶、按 x 排序]
  SORT --> SL[TAggCustomScanLine<br/>Unpacked/Packed/Bin]
  SL --> REN[TAggRendererScanLineAA<br/>span→像素]
  REN --> PF[PixelFormatProcessor<br/>混合/裁剪/格式]
```

### 0.3 核心类速查

| 类 / 单元 | 职责 | 关键约束 |
|---|---|---|
| `TAggRasterizerCellsAA` | 单元格分配、边扫描、排序 | 内部类，不应直接使用；最多 1024 个 4096-cell 块 |
| `TAggRasterizerScanLineAA` | 对外光栅化器：MoveTo/LineTo、填充规则、gamma、裁剪 | 整数坐标是 24.8；`AddPath` 接收像素浮点 |
| `TAggOutlineAA` | `TAggRasterizerScanLineAA` 内部的旧式 cell 容器 | 与 `TAggCellAA`（无 Style 字段）配套 |
| `TAggCellStyleAA` | 带样式索引的 cell | 多出 `Left/Right: Int16`，供复合光栅化器分样式 |
| `TAggRasterizerCompoundAA` | 一次扫描、多种样式/颜色 | 每个子路径先 `Styles(Left,Right)` |
| `TAggRasterizerOutlineAA` | 直接把 AA 线段画到 outline renderer | 不产生扫描线，独立路径 |
| `TAggRasterizerOutline` | 把折线直接画到 primitives renderer | 无 AA，整数/浮点包装 |
| `TAggScanLineUnpacked8` | 每像素 8 位覆盖率 | 最通用，渲染器默认 |
| `TAggScanLinePacked8` | 连续同覆盖合并为 solid span | `Len<0` 表示整段同值 |
| `TAggScanLineBin` | 只保留「有/无」 | 无覆盖率，适合二值遮罩 |
| `TAggScanLineStorageAA8/16/32` | 把扫描线缓存下来 | 可序列化、可延迟渲染 |
| `TAggScanLineStorageBin` | 二值扫描线缓存 | 只存 x/len |
| `TAggSerializedScanLinesAdaptorAA` | 从序列化数据重建可迭代扫描线 | 用于缓存/跨进程 |

---

## 第 1 章 坐标、子像素与 cell 网格

### 1.1 24.8 定点

`CAggPolyBaseShift = 8`，`CAggPolyBaseSize = 256`。所有内部边的坐标是：

```
X_fixed = Trunc(X_pixel * 256)
Y_fixed = Trunc(Y_pixel * 256)
```

`PolyCoord(Value: Double): Integer` 就是 `Trunc(Value * 256)`（`Z.Agg.RasterizerScanlineAA.pas:279`）。

要点：

1. **向零截断**，不是四舍五入。`0.5 → 128`，`-0.5 → 0`（负数向零），所以负坐标附近会出现半像素偏移的不对称。
2. `TAggRasterizerScanLineAA.MoveTo(x, y: Integer)` / `LineTo` 的参数是**已经乘过 256 的定点值**；直接传像素整数会得到 1/256 像素的微小图形。
3. 对外便捷入口是 `MoveToDouble` / `LineToDouble` / `AddPath`（`AddVertex` 内部调用 `PolyCoord`），它们接收像素浮点。
4. `TAgg2D` 的路径变换输出是浮点，最终进入 `AddPath` 时统一转定点。

### 1.2 cell 网格

一个 cell 对应一个像素：

```
cell.x = X_fixed shr 8
cell.y = Y_fixed shr 8
fx     = X_fixed and 255
fy     = Y_fixed and 255
```

`shr` 是算术右移（源码用 `ShrInt32`），对负数向下取整；`and 255` 得到该像素内的子像素偏移。注意这与 `Trunc` 的向零截断在负数上不一致：`PolyCoord(-0.5) = 0`，其 cell 是 0、fx 是 0；而数学上下取整应是 -1、fx=128。源码就是这样，负坐标图形要靠 `SetClipBox` 或整体平移规避。

### 1.3 单元格结构

`TAggCellStyleAA`（`Z.Agg.RasterizerCellsAA.pas:55`）：

```pascal
TAggCellStyleAA = record
  x, y, Cover, Area: Integer;
  Left, Right: Int16;   // 样式索引，仅复合光栅化器使用
end;
```

- `x, y` 是像素坐标。
- `Cover`、`Area` 是**带符号**的累计量，可以为负；最终取绝对值再转 alpha。
- `Left/Right` 默认 `-1`，表示「无样式」；复合光栅化器用它们把同一像素拆给相邻两个样式，避免重复扫描。
- `NotEqual` 用位或快速比较：

```pascal
Result := (EX - x) or (EY - y) or (Left - c.Left) or (Right - c.Right);
```

任意一项不同则非零。它不比较 `Cover/Area`，因为这两个量在合并阶段才累加。

`TAggCellAA`（`Z.Agg.RasterizerScanlineAA.pas:91`）是旧式结构，只有 `x,y,Cover,Area`，没有样式字段，配合 `TAggOutlineAA`。

### 1.4 内存块

`TAggRasterizerCellsAA` 用块分配：

| 常量 | 值 | 含义 |
|---|---|---|
| `CAggCellBlockShift` | 12 | 每块 4096 个 cell |
| `CAggCellBlockSize` | 4096 | 块内 cell 数 |
| `CAggCellBlockMask` | 4095 | 块内索引掩码 |
| `CAggCellBlockPool` | 256 | 初始块池大小（预留指针数组） |
| `CAggCellBlockLimit` | 1024 | 最大块数 |

`FCells` 是 `PPAggCellStyleAA` 指针数组；每块单独 `AggGetMem`。达到 `CAggCellBlockLimit` 后，`AddCurrentCell` 直接 `Exit`，**当前 cell 不写入、后续 cell 继续覆盖同一个位置**——超出约 4,194,304 个 cell 的复杂图形会静默丢失覆盖，不会报错。这是硬上限，不是「自动扩容」。

`FNumCells and CAggCellBlockMask = 0` 时分配新块；`FCurrentCellPtr` 指向块内下一个空位。`FNumCells` 只统计已写入的 cell。

---

## 第 2 章 边扫描转换：`TAggRasterizerCellsAA.Line`

### 2.1 入口与长边拆分

`Line(x1, y1, x2, y2: Integer)` 的四个参数都是 24.8 定点。源码先检查水平跨度：

```pascal
CDxLimit = 16384 shl 8;   // 4,194,304 定点单位 = 16384 像素
if (dx >= CDxLimit) or (dx <= -CDxLimit) then
  begin
    center := ((x1+x2) shr 1, (y1+y2) shr 1);
    Line(x1, y1, center.x, center.y);
    Line(center.x, center.y, x2, y2);
  end;
```

这是**防止 `(FX1+FX2)*Delta` 溢出 32 位整数**的保护，不是几何裁剪。递归二分直到每段水平跨度小于 16384 像素。垂直方向没有同等保护，极长的竖线依赖 32 位范围（约 ±8.3M 像素）。

### 2.2 基本量

```pascal
dy := y2 - y1;
Ex1 := x1 shr 8;  Ex2 := x2 shr 8;
Ey1 := y1 shr 8;  Ey2 := y2 shr 8;
FY1 := y1 and 255; FY2 := y2 and 255;
```

`FMin/FMax` 只在端点处更新，因此包围盒是**端点包围盒**，不包含曲线控制点（控制点已在 `ConvCurve` 阶段被扁平化掉）。

### 2.3 三种情形

`Line` 分三条分支：

1. **同一水平线**（`Ey1 = Ey2`）：只调用一次 `RenderHorizontalLine`。
2. **纯竖线**（`dx = 0`）：没有水平延展，逐行直接累加 `Cover/Area`，不调用 `RenderHorizontalLine`。
3. **一般斜线**：按 y 主方向，逐行求与当前扫描线的交点 `FromX`，调用 `RenderHorizontalLine`，再 `SetCurrentCell` 到下一行。

### 2.4 水平线片段：`RenderHorizontalLine`

参数：

```pascal
RenderHorizontalLine(EY, x1, y1, x2, y2: Integer);
```

`EY` 是当前扫描线的 y（cell 行号）；`(x1,y1)` 到 `(x2,y2)` 是这条边在本行内的子像素端点；`y1/y2` 是子像素 y 偏移（0..255），不是绝对坐标。

它做三件事：

1. 把 `x1/x2` 拆成 cell 索引 `Ex1/Ex2` 和子像素偏移 `FX1/FX2`。
2. 若 `y1 = y2`：只切换当前 cell，不累加（零高度片段无面积）。
3. 否则从 `Ex1` 到 `Ex2` 逐 cell 走，按线性插值算出每个 cell 右边界处的高度，累加：

```pascal
inc(FCurrentCell.Cover, Delta);
inc(FCurrentCell.Area, (FX1 + FX2) * Delta);
```

其中 `Delta` 是该 cell 内这段边的垂直高度（子像素单位）。`FX1 + FX2` 是该 cell 左右端点的子像素 x 之和。**Area 的本质是「这段边与 cell 右边界围成的梯形面积的两倍」**，所以后面要右移 9 位（`2*8+1-8`）而不是 8 位。

### 2.5 方向与符号

边从下往上画时 `dy < 0`，源码把 `Incr` 设为 `-1`，`First` 设为 0，`dy` 取反，`Delta` 仍为正；但 `RenderHorizontalLine` 里的 `(y2 - y1)` 会变成负值，所以 `Cover/Area` 得到**负贡献**。这就是非零填充规则区分顺/逆时针的基础。

因此：

- 同一个多边形，顶点顺序反过来，所有 cell 的 `Cover/Area` 符号整体翻转；`CalculateAlpha` 取绝对值后视觉结果相同（非零规则）。
- 两个相反方向的重叠轮廓会互相抵消；这正是「洞」的实现方式。
- 奇偶规则不依赖符号，它只看累计覆盖量对 512 取模。

### 2.6 当前 cell 的写入时机

`SetCurrentCell(x, y)` 只有在 `(x,y)` 或样式索引变化时才把旧 cell 写入数组：

```pascal
if FCurrentCell.NotEqual(x, y, @FStyleCell) <> 0 then
  begin
    AddCurrentCell;          // 旧 cell 若 Area/Cover 非零则写入
    FCurrentCell.Style(@FStyleCell);
    FCurrentCell.x := x;
    FCurrentCell.y := y;
    FCurrentCell.Cover := 0;
    FCurrentCell.Area := 0;
  end;
```

`AddCurrentCell` 的门槛是 `Area or Cover <> 0`；全零 cell 被丢弃。`SortCells` 开头会再 `AddCurrentCell` 一次，保证最后一个 cell 落盘，然后把 `FCurrentCell` 重置为哨兵。

### 2.7 坐标范围与哨兵

- `FMin/FMax` 初始 `$7FFFFFFF / -$7FFFFFFF`；无任何边时 `MinY > MaxY`，`RewindScanLines` 返回 False。
- `TAggCellStyleAA.Initial` 把 `x=y=$7FFFFFFF`、`Left=Right=-1`。
- `ScanLineNumCells(y)` / `ScanLineCells(y)` 用 `y - FMin.y` 直接索引 `FSortedY`，**不检查 y 范围**。调用方必须先确认 `MinY <= y <= MaxY`。`y` 是 `Cardinal`，若小于 `MinY` 会下溢成巨大索引，读到越界内存。

---

## 第 3 章 排序与扫描线生成

### 3.1 `SortCells`

`SortCells` 做四步：

1. `AddCurrentCell`，把最后一个 cell 写入。
2. 若 `FNumCells = 0` 直接返回。
3. `FSortedCells` 分配 `FNumCells` 个指针；`FSortedY` 分配 `MaxY - MinY + 1` 项并清零。
4. 第一遍遍历所有 cell，按 `y - FMin.y` 累加 `TAggSortedY.Start` 作为直方图；第二遍用前缀和把 `Start` 变成每行起始下标；第三遍把 cell 指针填入 `FSortedCells[Start + Num]`，`Num` 递增。
5. 对每一行的 cell 指针数组做 `QuickSortCells`，按 `x` 升序；小数组（长度 ≤ 9）走插入排序。

`TAggSortedY`：

```pascal
TAggSortedY = record
  Start, Num: Cardinal;
end;
```

排序只按 `x`，不按 `Cover/Area`；同一 x 的多个 cell 保留为多个条目，由 `SweepScanLine` 合并。

`QuickSortCells` 是源码内联的快排 + 插入排序，阈值 `CQSortThreshold = 9`；它只交换指针，不移动 cell 本体。

### 3.2 `RewindScanLines`

```pascal
if FAutoClose then ClosePolygon;
FOutline.SortCells;
if FOutline.TotalCells = 0 then Exit(False);
FCurY := FOutline.MinY;
Result := True;
```

- `FAutoClose` 默认 True；`Rewind` 会把最后一个未闭合轮廓自动闭合。
- 排序是惰性的：只有 `Rewind`/`HitTest`/`NavigateScanLine` 才触发；重复调用 `SortCells` 因 `FSorted` 为 True 直接返回。
- 任何新的 `MoveTo/LineTo` 都会把 `FSorted` 置 False；`MoveTo` 若发现已排序会先 `Reset`。

### 3.3 `SweepScanLine`

核心循环（`Z.Agg.RasterizerScanlineAA.pas:1373`）：

```pascal
repeat
  if FCurY > FOutline.MaxY then Exit(False);
  SL.ResetSpans;
  NumCells := FOutline.ScanLineNumCells(FCurY);
  Cells := FOutline.ScanLineCells(FCurY);
  Cover := 0;

  while NumCells > 0 do
    begin
      CurCell := Cells^;
      x := CurCell.x;
      Area := CurCell.Area;
      inc(Cover, CurCell.Cover);

      // 合并同一 x 的所有 cell
      while (NumCells > 1) and (next.x = x) do
        begin
          inc(Area, next.Area);
          inc(Cover, next.Cover);
        end;

      if Area <> 0 then
        begin
          alpha := CalculateAlpha((Cover shl 9) - Area);
          if alpha <> 0 then SL.AddCell(x, alpha);
          inc(x);
        end;

      if (NumCells <> 0) and (CurCell.x > x) then
        begin
          alpha := CalculateAlpha(Cover shl 9);
          if alpha <> 0 then SL.AddSpan(x, CurCell.x - x, alpha);
        end;
    end;

  if SL.NumSpans > 0 then Break;
  inc(FCurY);
until False;

SL.Finalize(FCurY);
inc(FCurY);
```

这段代码有几个必须记住的契约：

1. **同一 x 合并**：排序后同一像素可能有多个边穿过（例如自交、多个轮廓），它们的 `Area/Cover` 先相加，再算一次 alpha。
2. **`Area <> 0` 才输出单像素 cell**：若 `Area=0` 但 `Cover<>0`，说明这条边在该像素内没有水平面积（例如正好沿像素左边界垂直穿过），它会被当作「后续 span 的起点」，不单独输出。
3. **cell 与 cell 之间的空隙用 `Cover` 单独算**：`alpha := CalculateAlpha(Cover shl 9)`，然后 `AddSpan(x, gapLen, alpha)`。这是把「内部整段覆盖」压成一个 span 的关键；没有这一步，渲染器要逐像素处理。
4. **`CalculateAlpha` 的参数不是纯 Area**：调用方传的是 `(Cover << 9) - Area`；函数内部再右移 9。不要把它误用成 `Area` 的 alpha。
5. **空行跳过**：若某行没有产生任何 span，`FCurY` 递增继续，直到 `MaxY`；调用方看不到空行。
6. **`Finalize(y)` 后 `FCurY` 再 +1**：下一次 `SweepScanLine` 从下一行开始；不要在外部手动推进 y。

### 3.4 alpha 公式

`TAggRasterizerScanLineAA.CalculateAlpha`（`:1522`）：

```pascal
Cover := ShrInt32(Area, 8 * 2 + 1 - 8);   // 右移 9
if Cover < 0 then Cover := -Cover;

if FFillingRule = frEvenOdd then
  begin
    Cover := Cover and 511;               // 2*256-1
    if Cover > 256 then Cover := 512 - Cover;
  end;

if Cover > 255 then Cover := 255;
Result := FGamma[Cover];                  // 0..255 查表
```

拆开看：

- `Area` 参数实际是 `(Cover << 9) - Area_raw`，量纲是「2 倍子像素面积」；右移 9 得到 0..256 的覆盖率。
- 非零规则：取绝对值后直接钳到 255。没有显式的「winding 是否为 0」判断；完全抵消的 cell 其 `Area/Cover` 为 0，根本不会进入 `AddCurrentCell`，所以自然不会输出。
- 奇偶规则：先 `and 511` 折叠到 0..511，再把 257..511 反射成 255..1；256 保持 256 再钳到 255。这样奇偶重叠的自然数覆盖被折成三角波。
- **gamma 表**：`FGamma[0..255]`，默认 `FGamma[i] = i`（恒等）。`Gamma(AGammaFunction)` 用 `Trunc(Func(i/255)*255 + 0.5)` 重建表，不是逐像素调用函数。

`ApplyGamma(Cover)` 只是 `FGamma[Cover]`；调用方必须保证 `Cover <= 255`。

### 3.5 覆盖率精度的边界

- 内部子像素是 8 位（256 级），最终 alpha 也是 8 位（256 级），所以水平/垂直精度都是 1/256 像素。
- `TAggScanLineStorageAA16/32` 能存 16/32 位 cover，但 `TAggRasterizerScanLineAA` 只产生 8 位；16/32 位存储主要用于外部数据或更高精度的自定义光栅化器。
- `CAggAntiAliasingNum = 256`，`CAggAntiAliasingMask = 255`；这些常量与 `CAggPolySubpixelScale` 数值相同但语义不同，不要混用。

---

## 第 4 章 填充规则、gamma 与裁剪

### 4.1 填充规则

`TAggFillingRule = (frNonZero, frEvenOdd)`，默认 `frNonZero`。

| 规则 | 行为 | 适用 |
|---|---|---|
| `frNonZero` | 累计带符号覆盖；`abs` 后钳制 | 普通多边形、字体轮廓、布尔并集 |
| `frEvenOdd` | 累计覆盖对 512 折叠 | 自交星形、需要「重叠即挖空」的图形 |

源码注释明确提醒：非零规则下，多个相交轮廓若要有「无洞」并集，所有轮廓的顶点方向必须一致；方向相反会产生洞。`TAgg2D.FillEvenOdd` 默认 False，对应非零。

### 4.2 gamma

`TAggGammaNone` 是恒等；其它实现（`Z.Agg.GammaFunctions.pas`）：

| 类 | 公式 | 效果 |
|---|---|---|
| `TAggGammaPower(Gamma)` | `x^Gamma` | `Gamma>1` 变暗，`<1` 变亮 |
| `TAggGammaThreshold(Threshold)` | `x < T ? 0 : 1` | 硬阈值，丢抗锯齿 |
| `TAggGammaLinear(Start,End)` | 区间线性拉伸 | 对比度拉伸 |
| `TAggGammaMultiply(v)` | `x * v` | 整体增益，可能超过 1 后被钳 |

`Gamma` 只影响**覆盖率→alpha** 的映射，不影响像素颜色混合。`TAgg2D.SetMasterAlpha` 不是走 gamma 表，而是改 rasterizer 的 alpha 乘子（见第 01 篇）。

### 4.3 裁剪

`TAggRasterizerScanLineAA.SetClipBox(x1,y1,x2,y2: Double)`：

```pascal
Reset;
FClipBox := PolyCoord(RectDouble(...));  // 转 24.8
FClipBox.Normalize;                       // 交换逆序端点
FClipping := True;
```

- 裁剪框用 `PolyCoord` 转定点，`Normalize` 只保证 `x1<=x2, y1<=y2`，不做像素对齐。
- `MoveTo/LineTo` 在 `FClipping=True` 时走 `ClipSegment`，用 Liang-Barsky 把每条边裁到框内；完全在外部的段丢弃，跨越边界的段在交点处切开。
- 裁剪后的多边形仍是闭合的：`ClosePolygon` 会把起点也裁一遍，保证首尾相接。
- `SetClipBox` 会 `Reset`，之前累加的 cell 全部丢弃；不要在多边形构建中途调用。
- `FClipping` 一旦设为 True 没有公开的「关闭」方法；要恢复不裁剪只能重建 rasterizer，或把框设成足够大的范围。
- 裁剪是**几何裁剪**，不是像素级遮罩；边缘像素仍由 AA 计算部分覆盖。

### 4.4 自动闭合与状态机

`TInitialStatus = (siStatusInitial, siStatusLineTo, siStatusClosed)`：

- `MoveTo`：若上一次是 `siStatusLineTo` 且 `AutoClose`，先 `ClosePolygon`；然后设 `siStatusLineTo`。
- `LineTo`：只有状态不是 `siStatusInitial` 才执行；在 `MoveTo` 之前调用 `LineTo` 会被静默忽略。
- `ClosePolygon`：若已在裁剪，裁起点；若 `FAutoClose`，把当前点连回起点；状态置 `siStatusClosed`。
- `RewindScanLines` 会再补一次 `ClosePolygon`，所以最后一个轮廓即使没写 `EndPoly|Close` 也会闭合。
- 连续两个 `MoveTo` 且 `AutoClose=True`：第一个轮廓会被自动闭合，第二个开始新轮廓。

### 4.5 命中测试

`HitTest(TX,TY)`：

1. `NavigateScanLine(TY)`：若 `AutoClose` 先闭合，`SortCells`；检查 `TotalCells` 和 y 范围；设 `FCurY=TY`。
2. 创建 `TAggScanLineHitTest(TX)`，调用一次 `SweepScanLine`。
3. `TAggScanLineHitTest.AddCell/AddSpan` 只在 `x` 落在 `[TX, TX+Len)` 时置 `FHit=True`。

它判断的是「该像素是否有非零 alpha」，不是「是否在某个特定样式内」；复合光栅化器另有 `HitTest`。

---

## 第 5 章 扫描线容器

### 5.1 共同协议

`TAggCustomScanLine`（`Z.Agg.Scanline.pas:58`）定义：

```pascal
procedure Reset(MinX, MaxX: Integer); virtual; abstract;
procedure ResetSpans; virtual; abstract;
procedure Finalize(y: Integer); virtual; abstract;
procedure AddCell(x: Integer; Cover: Cardinal); virtual; abstract;
procedure AddCells(x: Integer; Len: Cardinal; Covers: PInt8u); virtual; abstract;
procedure AddSpan(x: Integer; Len, Cover: Cardinal); virtual; abstract;
function GetBegin: TAggCustomSpan; virtual; abstract;
property NumSpans: Cardinal read GetNumSpans;
property y: Integer read GetY;
```

使用顺序固定：

```
SL.Reset(MinX, MaxX);
  // 光栅化器对每一行调用 ResetSpans，再 AddCell/AddSpan
  SL.Finalize(y);
  // 迭代 span
  Span := SL.GetBegin;
  repeat ... Span.x / Span.Len / Span.Covers ... Span.IncOperator;
  until ...
```

`Reset(MinX,MaxX)` 只分配容量；`ResetSpans` 每行清空当前 span 列表但不释放内存。`NumSpans` 在 `Finalize` 后才有效。

`TAggCustomSpan` 迭代器：

```pascal
property x: Integer read GetX;
property Len: Integer read GetLength;
function Covers: PInt8u; virtual;
procedure IncOperator; virtual;
```

迭代器是**堆对象**，`GetBegin` 返回新实例；调用方负责 Free（源码的 `TConstIterator` 构造后由调用方管理）。不要假设它是值类型。

### 5.2 `TAggScanLineUnpacked8`

结构：

```pascal
TAggSpanUnpacked8 = record
  x, Len: Int16;
  Covers: PInt8u;   // 每像素一个 0..255
end;
```

- 最通用的容器；每个像素一个独立 cover。
- `AddCell`：若 `x = FLastX + 1` 且当前 span 存在，直接延长；否则新建 span。
- `AddSpan(x, Len, Cover)`：整段同值，但**仍然为每个像素写一个字节**，不是压缩存储。
- `AddCells(x, Len, Covers)`：整段拷贝。
- `Len` 是 `Int16`，单 span 最长 32767 像素；超长行会拆成多个 span。
- `FLastX` 初始 `$7FFFFFF0`，避免与 0 混淆。

### 5.3 `TAggScanLinePacked8`

结构：

```pascal
TAggSpanPacked8 = record
  x, Len: Int16;    // Len < 0 表示 solid span
  Covers: PInt8u;   // solid 时只存一个字节
end;
```

- `AddSpan` 写入负的 `Len`，`Covers` 只放一个值；渲染器遇到 `Len<0` 用 `Covers^` 填充 `abs(Len)` 个像素。
- `AddCell/AddCells` 写入正的 `Len`，逐像素 covers。
- 相邻同值的 solid span 会合并（`dec(FCurrentSpan.Len, Len)`）。
- 适合大面积纯色填充；比 Unpacked 省内存和带宽。

### 5.4 `TAggScanLineBin`

```pascal
TAggSpanBin = record
  x, Len: Int16;
end;
```

- 只记录「哪些像素被覆盖」，没有覆盖率。
- `AddCell`/`AddSpan` 都只按 x 合并相邻区间；`Cover` 参数被忽略。
- 适合二值遮罩、碰撞检测、布尔运算的中间结果。
- 不能直接用于 AA 渲染；渲染器只把它当「全有/全无」。

### 5.5 选择矩阵

| 场景 | 推荐容器 | 理由 |
|---|---|---|
| 普通 AA 填充/描边 | `TAggScanLineUnpacked8` | 每像素独立覆盖，通用 |
| 大面积纯色、内存敏感 | `TAggScanLinePacked8` | solid span 压缩 |
| 二值遮罩/命中 | `TAggScanLineBin` | 只存区间 |
| 需要缓存后再渲染 | `TAggScanLineStorageAA8` | 可序列化 |
| 需要 16/32 位 cover | `TAggScanLineStorageAA16/32` | 高精度外部数据 |
| 只需「有没有」 | `TAggScanLineStorageBin` | 最省 |

---

## 第 6 章 扫描线存储与序列化

### 6.1 `TAggCustomScanLineStorageAA`

它不是「一行」容器，而是**整个多行结果的存储**，同时实现 `TAggCustomRendererScanLine`：

```pascal
procedure Prepare(u: Cardinal); override;       // u 是容量提示
procedure Render(SL: TAggCustomScanLine); override;
function RewindScanLines: Boolean;
function SweepScanLine(SL: TAggCustomScanLine): Boolean; overload;
function SweepScanLine(SL: TAggEmbeddedScanLine): Boolean; overload;
function ByteSize: Cardinal;
procedure Serialize(Data: PInt8u);
```

内部结构：

```pascal
TAggSpanDataSS = record
  x, Len: Int32;      // Len<0 为 solid
  CoversID: Integer;  // 指向 TAggScanLineCellStorage
end;

TAggScanLineDataSS = record
  y: Integer;
  NumSpans, StartSpan: Cardinal;
end;
```

- `FSpans`、`FScanLines` 是 `TAggPodDeque`；`FCovers` 是 `TAggScanLineCellStorage`。
- `CoversID >= 0` 指向 `FCells` 的连续块；`CoversID < 0` 表示溢出到 `FExtraStorage`，索引是 `-ID-1`。
- `TAggScanLineCellStorage.AddCells` 先尝试连续块分配；失败则单独 `AggGetMem` 放进 extra storage。它**不去重**，相同 cover 数组会重复存。
- `Prepare(u)` 只是预分配容量，不要求 `u` 精确；`Render(SL)` 把一行追加到 deque。
- `RewindScanLines` 重置迭代游标；`SweepScanLine` 逐行取出。
- `ByteSize`/`Serialize` 是**小端**手写序列化（`WriteInt32` 逐字节写），不依赖 `Move` 的本机端序。

### 6.2 三种精度

`TAggScanLineStorageAA8/16/32` 的区别只在 cover 的存储宽度：

| 类 | 每 cover | 典型用途 |
|---|---|---|
| `AA8` | 1 字节 | 与 `TAggRasterizerScanLineAA` 配套 |
| `AA16` | 2 字节 | 外部 16 位覆盖率数据 |
| `AA32` | 4 字节 | 高精度/自定义 |

`SweepScanLine` 对 8/16/32 会做相应的读取与缩放；`Serialize` 的 `ByteSize` 也按各自宽度计算（8 位版按 `Int8u`，16 位版按 `Int16u`，32 位版按 `Int32u`）。**序列化格式不是跨版本稳定的公开协议**；同一程序内缓存可以，跨版本/跨语言读取要自己解析并校验。

### 6.3 序列化布局（AA8）

`ByteSize` 的逻辑：

```
4 * Int32                  MinX, MinY, MaxX, MaxY
每行:
  Int32                   本行字节数（先占位，后回填）
  Int32                   y
  Int32                   NumSpans
  每个 span:
    Int32                 x
    Int32                 Len
    Len < 0 ? 1 字节 : Len 字节 covers
```

`Serialize` 按这个顺序写；行首的「本行字节数」在写完该行后回填。读取端 `TAggSerializedScanLinesAdaptorAA` 用 `dx/dy` 偏移重建坐标。

### 6.4 `TAggSerializedScanLinesAdaptorAA`

构造：

```pascal
Create(SZ: Cardinal);                                  // 只分配缓冲
Create(SZ, Data, ASize, dx, dy: Double);                // 绑定已有数据并平移
```

它实现 `TAggRasterizerScanLine` 的迭代接口，可以像普通光栅化器一样 `RewindScanLines`/`SweepScanLine`。典型用法：

1. 第一次用 `TAggScanLineStorageAA8` 渲染并 `Serialize` 到内存/文件。
2. 之后用 adaptor 直接喂给 `TAggRendererScanLineAA`，跳过边扫描和排序。
3. `dx/dy` 是浮点像素偏移；内部会转成定点加到坐标上。

限制：

- 数据必须由同一版本的 `Serialize` 产生；字节序固定小端，但结构体布局/`ByteSize` 可能随源码变化。
- `SZ` 要足够大；构造函数不校验 `Data` 的实际长度，越界读不会报错。
- adaptor 不拥有 `Data`；调用方保证生命周期。

### 6.5 `TAggScanLineStorageBin`

二值版，只存 `TAggSpanData { x, Len: Int32 }` 和行头 `TAggScanLineData { y; NumSpans, Start_Span }`。`Serialize` 布局与 AA 版类似，但**没有 covers 字节**：

```
4 * Int32 MinX, MinY, MaxX, MaxY
每行: Int32 行字节数, Int32 y, Int32 NumSpans, 然后每 span: Int32 x, Int32 Len
```

`SweepScanLine` 不支持 `TAggEmbeddedScanLine` 的 8 位 cover 语义；它只产出区间。

---

## 第 7 章 复合光栅化器：一次扫描、多样式

### 7.1 为什么需要

普通 `TAggRasterizerScanLineAA` 一次只能输出一种覆盖率；若要给同一轮廓的不同部分上不同颜色（例如地图分区、多色图标、渐变分段），朴素做法是「每个颜色重新 AddPath + 重新扫描」，代价是多边形被扫描 N 次。

`TAggRasterizerCompoundAA` 在 cell 里多存 `Left/Right` 两个 `Int16` 样式索引：一条边可以同时属于左右两个样式；一次扫描后，按样式分别生成扫描线。

### 7.2 样式协议

```pascal
procedure Styles(Left, Right: Integer);
```

- 在每次 `MoveTo` 之前调用，设置后续这条子路径的左右样式。
- `Left/Right` 是调用方自定义的整数 ID；`-1` 表示「无样式」。
- 同一个像素可能同时属于样式 A 和 B；`Left/Right` 记录这对相邻样式，`SweepStyles` 会把 cell 拆成两个 `TAggCellInfo`。
- `MinStyle`/`MaxStyle` 返回当前已用的样式范围；`RewindScanLines` 要求 `MaxStyle >= MinStyle`。

### 7.3 迭代协议

```pascal
if Ras.RewindScanLines then
  begin
    SL.Reset(Ras.MinimumX, Ras.MaximumX);
    while Ras.SweepStyles > 0 do
      begin
        for i := 0 to Ras.SweepStyles - 1 do
          begin
            StyleID := Ras.Style(i);          // 本行第 i 个活跃样式
            while Ras.SweepScanLine(SL, i) do  // 该样式的扫描线
              Renderer.Render(SL);
          end;
      end;
  end;
```

注意：

- `SweepStyles` 返回**当前扫描行的活跃样式数量**，不是样式 ID；`Style(i)` 才是 ID。
- `SweepScanLine(SL, StyleIndex)` 的 `StyleIndex` 是「活跃样式表下标」，不是业务样式 ID；内部用 `FStyles[StyleIndex]` 找到对应的 cell 区间。
- `StyleIndex < 0` 会被当作 0（`SweepScanLine` 内部处理）。
- 每行的活跃样式表在 `SweepStyles` 里重建；不要跨行复用下标。

### 7.4 层序

`TAggLayerOrder = (loUnsorted, loDirect, loInverse)`，默认 `loDirect`。

- `loDirect`：按 cell 里记录的左右顺序输出。
- `loInverse`：反转左右顺序，用于「后画的样式盖住先画的」。
- `loUnsorted`：不排序，按内部活跃表顺序；最快但层序不确定。

它只影响**同像素多样式**的输出顺序，不影响不同像素之间的扫描顺序。

### 7.5 每样式 alpha

```pascal
procedure MasterAlpha(AStyle: Integer; alpha: Double);
```

- `alpha` 是 0..1 浮点，内部转 `UnsignedRound(alpha * 255)`。
- 存在 `FMasterAlpha` 动态数组里，按样式 ID 索引；未设置的样式默认 255。
- 最终 alpha：`(Cover * MasterAlpha + 255) shr 8`，即四舍五入的 `Cover * alpha / 255`。
- 复合光栅化器**没有 gamma 表**；`CalculateAlpha` 里没有 `FGamma` 查表。需要 gamma 要在渲染器/像素格式层做。

### 7.6 与普通光栅化器的差异

| 能力 | `TAggRasterizerScanLineAA` | `TAggRasterizerCompoundAA` |
|---|---|---|
| 单色填充 | ✅ | ✅ |
| 多样式一次扫描 | ❌ | ✅ |
| gamma 表 | ✅ | ❌（只有 master alpha） |
| 裁剪 | 自带 Liang-Barsky | 构造时传 `TAggRasterizerScanLineClip` |
| 命中测试 | ✅ | ✅（按样式） |
| 输出 | `TAggCustomScanLine` | 每样式一条 `TAggCustomScanLine` |

`TAggRasterizerCompoundAAInteger` / `...Double` 是坐标适配层：前者 `MoveTo` 收 24.8 定点，后者收浮点并转定点。`TAggRasterizerCompoundAA` 本身是抽象类，必须用这两个具体类。

### 7.7 样式索引的边界

`Left/Right` 是 `Int16`，业务样式 ID 必须在 `-32768..32767`；超出会被截断，导致样式串线。`FActiveStyleMask` 按 `(NumStyles+7) shr 3` 分配位图，样式数量没有硬上限，但每个新增样式都会增加每行处理成本。

---

## 第 8 章 布尔运算：扫描线级集合操作

### 8.1 入口

`Z.Agg.ScanlineBooleanAlgebra.pas` 提供：

```pascal
TAggBoolScanLineOp = (bsoOr, bsoAnd, bsoXor, bsoXorSaddle, bsoXorAbsDiff, bsoAMinusB, bsoBMinusA);

procedure BoolScanLineCombineShapesAA(Op; Sg1, Sg2; Sl1, Sl2, SL; Ren);
procedure BoolScanLineUniteShapesAA(...);
procedure BoolScanLineIntersectShapesAA(...);
procedure BoolScanLineSubtractShapesAA(...);
procedure BoolScanLineXORShapesAA(...);
procedure BoolScanLineXORShapesAbsDiffAA(...);
procedure BoolScanLineXORShapesSaddleAA(...);
// 对应的 Bin 版本：...Bin
```

它**不是**对两个多边形做几何布尔（不生成新路径），而是对两套已经光栅化的扫描线逐行做集合运算，再把结果写进输出扫描线。

### 8.2 语义

| Op | 结果 | 备注 |
|---|---|---|
| `bsoOr` | A ∪ B | 覆盖取并 |
| `bsoAnd` | A ∩ B | 覆盖取交 |
| `bsoXor` | 对称差 | 标准 XOR |
| `bsoXorSaddle` | 鞍形 XOR | 对部分覆盖做特殊过渡，避免硬边 |
| `bsoXorAbsDiff` | `abs(a-b)` | 覆盖差绝对值 |
| `bsoAMinusB` | A \ B | 从 A 减去 B |
| `bsoBMinusA` | B \ A | 从 B 减去 A |

### 8.3 使用约束

1. 两个输入必须已经 `RewindScanLines` 并可逐行 `SweepScanLine`；布尔函数内部按 y 对齐，缺行按空行处理。
2. 输出 `SL` 必须是 `TAggScanLineUnpacked8` 或兼容容器；`Bin` 版本输出 `TAggScanLineBin`。
3. `Sl1/Sl2` 是临时行缓冲，不能与输出 `SL` 是同一个对象。
4. 布尔运算只处理覆盖率，不处理颜色；颜色由渲染器在输出行上统一上色。
5. `bsoXorSaddle` 的过渡公式依赖 `CAggCoverShift=8`；换 16 位覆盖时要重新校准，不能直接复用。

### 8.4 与 `TAgg2D` 的关系

`TAgg2D` 没有暴露布尔运算 API；它属于底层工具，主要在需要「先分别光栅化、再合成遮罩」的自定义管线里使用。若只是普通填充，直接用 `TAggRasterizerScanLineAA` 的多轮廓 + 填充规则更简单。

---

## 第 9 章 描边直绘路径（非扫描线）

### 9.1 `TAggRasterizerOutline`

```pascal
constructor Create(Ren: TAggRendererPrimitives);
procedure MoveTo(x, y: Integer);
procedure LineTo(x, y: Integer);
procedure Close;
procedure AddPath(Vs: TAggVertexSource; PathID: Cardinal = 0);
```

- 直接把折线交给 `TAggRendererPrimitives`，**没有抗锯齿、没有扫描线、没有覆盖率**。
- 坐标由 `Ren.Coord(x)` 转换，通常是直接取整。
- `Close` 只在顶点数 > 2 时连回起点；`AddVertex` 对 `EndPoly|Close` 调 `Close`。
- 适合调试、快速预览、像素级硬边线。

### 9.2 `TAggRasterizerOutlineAA`

```pascal
constructor Create(Ren: TAggRendererOutline);
procedure MoveTo(x, y: Integer);
procedure LineTo(x, y: Integer);
procedure Render(ClosePolygon: Boolean);
procedure AddPath(VertexSource; PathID);
property RoundCap: Boolean;
property AccurateJoin: Boolean;
```

- 它把折线顶点按长度阈值（`CAggLineSubpixelSize + CAggLineSubpixelSize div 2`）细分，然后逐段调用 `RendererOutline` 的 `Line0/1/2/3`。
- `AccurateJoin` 控制拐角是否用精确 join；`RoundCap` 控制圆头。
- 它**不生成扫描线**，也不经过 `TAggRasterizerScanLineAA`；是另一条「直接画 AA 线」的快速路径。
- 在 `TAgg2D` 的常规填充/描边流程里没有使用它；它是给需要极快、极细线宽的自定义渲染准备的低层类。
- 它要求 `TAggRendererOutline` 支持 `Line0..Line3` 的语义；换渲染器时不能只实现 `Line` 一个方法。

---

## 第 10 章 完整用法

### 10.1 最小填充管线

```pascal
uses
  Z.Agg.Basics, Z.Agg.RasterizerScanlineAA, Z.Agg.ScanlineUnpacked,
  Z.Agg.RendererScanLine, Z.Agg.RenderScanlines, Z.Agg.PixelFormat;

var
  Ras: TAggRasterizerScanLineAA;
  Sl: TAggScanLineUnpacked8;
  Ren: TAggRendererScanLineAASolid;
  Buf: TAggRenderingBuffer;
  PixF: TAggPixelFormatProcessor;
begin
  Buf.Attach(@Pixels[0], W, H, W * 4);

  PixF := TAggPixelFormatProcessor.Create(Buf);
  Ren := TAggRendererScanLineAASolid.Create(PixF);
  Ren.SetColor(AggColor(255, 0, 0, 255));   // 注意：TAggColor 字段是 r,g,b,a

  Ras := TAggRasterizerScanLineAA.Create;
  Sl  := TAggScanLineUnpacked8.Create;

  Ras.Reset;
  Ras.MoveToDouble(10, 10);
  Ras.LineToDouble(100, 10);
  Ras.LineToDouble(100, 100);
  Ras.LineToDouble(10, 100);
  // 最后一条边自动闭合

  RenderScanLines(Ras, Sl, Ren);

  Sl.Free;
  Ras.Free;
  Ren.Free;
  PixF.Free;
end;
```

关键点：

- `TAggPixelFormatProcessor` 的像素格式由构造参数决定；默认 RGBA32。若缓冲区是 BGRA，要传 `TAggPixelFormatProcessor.Create(Buf, pfBGRA)` 或对应工厂。
- `RenderScanLines` 内部会 `SL.Reset(MinX,MaxX)`、`Ren.Prepare(MaxX-MinX+2)`，然后逐行 `SweepScanLine` + `Render`；不要自己再 Reset。
- `SetColor` 的 `TAggColor` 是 `r,g,b,a` 字段；`AggColor(255,0,0,255)` 是红色。若你的记忆是 `$AARRGGBB`，那是 `TRColor`，不是 `TAggColor`。
- 渲染器负责混合；rasterizer 只给覆盖率。

### 10.2 带 gamma 与裁剪

```pascal
Ras.SetClipBox(0, 0, W, H);
Ras.Gamma(TAggGammaPower.Create(1.2));
Ras.Reset;
Ras.AddPath(Path, 0);
```

- `SetClipBox` 会 Reset，所以要在 `AddPath` 之前调用。
- `Gamma` 可以在 `AddPath` 前或后调用；它只重建 LUT，不影响已有 cell。
- `TAggGammaPower.Create(1.2)` 的所有权归调用方；`Gamma` 不复制对象，只读 `FuncOperatorGamma`。

### 10.3 缓存几何再渲染

```pascal
Storage := TAggScanLineStorageAA8.Create;
RenderScanLines(Ras, Storage, Renderer);   // 第一次：扫描 + 存
Data := AllocMem(Storage.ByteSize);
Storage.Serialize(Data);

// 之后：
Adaptor := TAggSerializedScanLinesAdaptorAA.Create(Storage.ByteSize, Data, Storage.ByteSize, 0, 0);
RenderScanLines(Adaptor, Sl, Renderer);    // 第二次：直接迭代，不重新扫描
```

- `Storage` 本身也是 `TAggCustomRendererScanLine`，可以直接作为 `RenderScanLines` 的 `Ren` 参数。
- `RenderScanLines` 的第一个参数要求 `TAggRasterizerScanLine`；`Storage` 不是，所以不能直接传。要先用 `Ras` 扫描并 `Render` 到 Storage。
- 序列化数据要自己管理内存；`Storage.ByteSize` 在 `Serialize` 前调用有效。

### 10.4 多色复合填充

```pascal
Compound := TAggRasterizerCompoundAADouble.Create(Clip);
Compound.Styles(0, 1);
Compound.MoveToDouble(...); ...   // 样式 0/1 的子路径
Compound.Styles(2, -1);
Compound.MoveToDouble(...); ...   // 样式 2 的子路径

if Compound.RewindScanLines then
  begin
    SL.Reset(Compound.MinimumX, Compound.MaximumX);
    while Compound.SweepStyles > 0 do
      for i := 0 to Compound.SweepStyles - 1 do
        begin
          StyleID := Compound.Style(i);
          while Compound.SweepScanLine(SL, i) do
            RenderWithStyle(StyleID, SL);
        end;
  end;
```

- `Clip` 不能为 nil 时直接传；`TAggRasterizerCompoundAADouble.Create(nil)` 会自己建默认 clip。
- `Styles` 只影响后续 `MoveTo` 开始的子路径；在 `LineTo` 中途改样式不会重新分配已经生成的边。
- `StyleID` 可能重复出现在不同行；渲染器要按 ID 查颜色表。

---

## 第 11 章 反例集

### ❌ 直接把像素坐标传给 `MoveTo/LineTo`

```pascal
Ras.MoveTo(10, 10);        // 实际是 10/256 像素
Ras.LineTo(100, 100);
```

✅ 用 `MoveToDouble/LineToDouble`，或自己乘 256：

```pascal
Ras.MoveToDouble(10, 10);
```

### ❌ 在 `SweepScanLine` 循环里手动 `inc(y)`

```pascal
while Ras.SweepScanLine(Sl) do
  begin
    Render(Sl);
    inc(y);                // 错：SweepScanLine 已经推进 FCurY
  end;
```

✅ 只依赖 `SweepScanLine` 的返回值；它内部已经 `inc(FCurY)`。

### ❌ 认为 `Area=0` 的 cell 一定没覆盖

`Area=0` 但 `Cover<>0` 的 cell 会被跳过单像素输出，但它的 `Cover` 会参与后续 `AddSpan` 的整段 alpha。若你自定义扫描线容器并在 `AddCell` 里做判断，不要假设「没有 AddCell 就没有覆盖」。

### ❌ 用 `frEvenOdd` 画字体轮廓

字体轮廓通常是 TrueType 的非零 winding；用奇偶规则会把重叠笔画挖空。字体渲染走 `frNonZero`。

### ❌ 在 `SetClipBox` 之后复用之前的 cell

`SetClipBox` 会 `Reset`，之前 `AddPath` 的 cell 全部丢弃。裁剪框要在构建路径之前设好。

### ❌ 把 `TAggScanLineStorageAA8` 当成 `TAggRasterizerScanLine`

`RenderScanLines(Ras, Sl, Ren)` 的第一个参数必须是 rasterizer；Storage 只能作为 `Ren`。要缓存，先用 `Ras` 扫描，再 `Ras` 的 `SweepScanLine` 结果 `Storage.Render`。

### ❌ 跨版本读取 `Serialize` 数据

布局没有版本号、没有魔数、没有校验和；源码一改字段顺序就崩。只在同一程序、同一版本内用。

### ❌ 让 `Left/Right` 样式 ID 超过 `Int16`

`TAggCellStyleAA.Left/Right` 是 `Int16`；业务 ID 超过 32767 会被截断，样式串线。用 `0..32767` 或 `-1`。

### ⚠️ `TAggRasterizerScanLineAA` 的 `FXScale` 永远是 1

源码里 `FXScale` 只在构造时设为 1，之后没有任何赋值；`MoveToNoClip` 里的 `x * FXScale` 实际是恒等。不要指望它做 X 方向缩放。缩放要用 `TAggConvTransform` 或 `TAgg2D.Scale`。

### ⚠️ 复合光栅化器没有 gamma

`TAggRasterizerCompoundAA.CalculateAlpha` 只做 `Cover * MasterAlpha`，没有 `FGamma`。需要 gamma 时在渲染器/像素格式层做，或改用普通 rasterizer 分多次绘制。

---

## 第 12 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 图形整体小 256 倍 | 把像素坐标传给了 `MoveTo/LineTo(Integer)` | 用 `MoveToDouble/LineToDouble` 或乘 256 |
| 图形在负坐标处偏移半像素 | `PolyCoord` 向零截断，cell 用算术右移 | 整体平移到正坐标，或裁剪到正区域 |
| 填充出现空洞/自交处挖空 | 用了 `frEvenOdd` | 改 `frNonZero`，并统一轮廓方向 |
| 两个轮廓并集有洞 | 轮廓方向相反 | 统一为 CCW 或 CW |
| 复杂图形局部丢失 | cell 数超过 1024 块（约 419 万） | 拆分路径/分块绘制，或减少自交/节点 |
| 扫描线越界崩溃 | `ScanLineNumCells(y)` 未检查 y 范围 | 只在 `MinY..MaxY` 内调用 |
| 缓存后渲染位置错 | `Serialize`/Adaptor 的 `dx/dy` 没设对 | 传实际偏移；检查 MinX/MinY |
| 缓存数据读回乱码 | 跨版本或字节序不匹配 | 同版本序列化；小端解析 |
| 多色填充颜色串线 | `Styles` 的 ID 超出 `Int16` | 限制 ID 范围 |
| 多色填充某些样式缺失 | `SweepStyles` 下标当成了样式 ID | 用 `Style(i)` 取 ID |
| 复合填充边缘变硬 | 没有 gamma / 只有 master alpha | 在渲染层加 gamma，或改用普通 rasterizer |
| 裁剪后图形消失 | `SetClipBox` 在 `AddPath` 之后调用，Reset 了 cell | 先设裁剪再构建路径 |
| `HitTest` 命中但渲染无像素 | 命中判断的是 alpha 非零，渲染器可能被裁剪/混合模式影响 | 检查渲染器 clip 与 blend |
| 大面积纯色渲染慢 | 用了 Unpacked，逐像素 cover | 换 Packed8，或合并为 solid span |

---

## 第 13 章 与相邻分册的衔接

```mermaid
flowchart LR
  P[02 路径/曲线/变换] --> R[03 光栅化/扫描线]
  R --> S[04 Span 与渲染器]
  S --> F[05 滤波/模糊/混合]
  R --> U[06 工具与剩余单元]
```

- 上游：`02_AGG_路径_曲线_变换.md` 的 `TAggConvCurve` 必须先把曲线扁平化，否则本层只看到控制点折线。
- 下游：`04_AGG_Span与渲染器.md` 的 `TAggRendererScanLineAA` 消费本层的 `TAggCustomScanLine`；`TAggSpanGenerator` 决定每个 span 的颜色。
- 像素格式：本层只输出 0..255 覆盖率；真正写像素、混合、裁剪由 `TAggPixelFormatProcessor` 做（见 01 篇）。
- 线程安全：本层的所有类都**不是线程安全的**；一个 rasterizer/scanline 实例不能被多线程同时使用。可以每线程各建一套。
- 内存所有权：`TAggRasterizerScanLineAA` 拥有内部 `TAggOutlineAA`；`TAggScanLineStorageAA` 拥有 cover/spans；`TAggSerializedScanLinesAdaptorAA` 不拥有 `Data`。扫描线迭代器由调用方 Free。

---

## 第 14 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `CalculateAlpha` 的 `Area` 参数语义 | `SweepScanLine` 传 `(Cover shl 9) - Area`；函数内右移 9 | 参数名 `Area` 有误导；不同调用点是否都传同一组合公式，需按每个调用点核对 |
| 全像素 alpha 的数值 | 源码公式 | 未做运行时验证；不同子像素起点下 `Cover/Area` 的组合是否恰好 255，建议用 1×1 方块实测 |
| `frNonZero` 的负覆盖 | `abs` 后钳制 | 相反方向完全抵消为 0 时不入 cell；部分抵消为负时 `abs` 会变正，是否符合「洞」的预期需实测 |
| 1024 块上限后的行为 | `AddCurrentCell` 直接 `Exit` | 是静默丢 cell；具体丢哪些、是否覆盖旧 cell，取决于后续 `SetCurrentCell`，未做压力测试 |
| `ScanLineNumCells` 的 y 下溢 | 无符号 `y - FMin.y` | 传入 `y < MinY` 会读越界；实际崩溃/脏读取决于内存布局 |
| `TAggRasterizerScanLineAA` 的 16 位支持 | 只有 8 位 `FGamma` 表 | 没有找到 16 位 AA rasterizer；`AA16` 存储是否只用于外部数据，未验证 |
| `TAggScanLinePacked8` 的 `AddCell` 边界 | `FCoverPtr^ := Cover` 在新建/续接分支之前 | 续接时是否覆盖了下一个 cover 字节，需用连续 `AddCell` 实测 |
| `TAggScanLineStorageAA` 的 `Prepare(u)` 语义 | `u` 被用作容量提示 | 传 `MaxX-MinX+2` 是否足够所有行，取决于 span 数；不足时会动态扩容 |
| 复合光栅化器的 `SweepScanLine` 返回值 | 每行每样式调用一次 | 是否需要在同一行对同一 `StyleIndex` 反复调用直到 False，源码看起来是；未做完整运行验证 |
| `TAggRasterizerOutlineAA` 的实际使用 | 源码中只有定义，未在 `TAgg2D` 流程中引用 | 是否为遗留/未启用路径，需全局搜索确认 |

---

## 第 15 章 结语

本层是 AGG 的「几何 → 覆盖率」枢纽。记住五条铁律：

1. **24.8 定点**：`MoveTo/LineTo(Integer)` 收定点，`Double` 版本收像素。
2. **Cover/Area 双累加**：`Area` 是两倍梯形面积，alpha 公式是 `((Cover<<9)-Area)>>9`，不是 `Area>>8`。
3. **排序按 y 分桶、按 x 排序**；`SweepScanLine` 合并同 x、用 Cover 填空隙、逐行推进。
4. **裁剪是几何裁剪**，`SetClipBox` 会 Reset；gamma 只改覆盖率映射。
5. **扫描线容器决定内存/带宽**：Unpacked 通用、Packed 省内存、Bin 只存有无、Storage 可缓存。

只要这五条不违反，替换渲染器、加自定义 span、做缓存或布尔合成都不会破坏 AGG 的语义。
