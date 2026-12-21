> **定位**：本册讲 `TDrawEngine` 的“上层绘制语义”：每种形状最终被拆成哪些命令、文本标记语言怎么解析/排版、图片/序列/粒子/UI 怎么接入。  
> **承诺**：读完本册，不需要读 `Z.DrawEngine.pas` 的 8,000 行，也能写出正确的形状/文本/图片/动画调用，并避开已确认的坐标与递归坑。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为编写时实际位置。

---

## 第 0 章 本篇覆盖

```mermaid
flowchart TB
  A[形状] --> A1[线/点/十字]
  A --> A2[矩形/圆角/三角形]
  A --> A3[椭圆/多边形/平滑线]
  T[文本] --> T1[普通 DrawText]
  T --> T2[|样式| 标记]
  T --> T3[分段/多行/旋转/命中框]
  P[图片] --> P1[DrawPicture 变换]
  P --> P2[Packing/Fit]
  S[动画] --> S1[序列帧]
  S --> S2[粒子/特效]
  U[UI/滚动文本]
```

与第一册的分工：

- 第一册讲“命令怎么进队列、怎么执行、后端怎么接”。
- 本篇讲“你调一个 `DrawBox`，队列里实际会出现什么；你写 `|red|文字`，它怎么被拆成段”。
- 平台后端（VCL/FMX/Raster）的差异在第三册。

---

## 第 1 章 形状：从 API 到命令

### 1.1 线、点、十字

```pascal
procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
procedure DrawLineInScene(pt1, pt2: TDEVec; COLOR; LineWidth);
procedure DrawDotLine(pt1, pt2: TDEVec; COLOR; LineWidth);
procedure DrawDotLineInScene(pt1, pt2: TDEVec; COLOR; LineWidth);
procedure DrawPoint(pt: TDEVec; COLOR; LineLength, LineWidth);
procedure DrawCross(pt: TDEVec; COLOR; LineLength, LineWidth);
```

- `DrawLine` 先 `SetLineWidth(LineWidth)`，再入队 `dctLine`。
- `DrawDotLine` 先 `SetLineWidth`，再入队 `dctDotLine`；**默认 Raster 后端的 `DrawDotLine` 与 `DrawLine` 完全相同**（源码里只是调用 `Memory.LineF(..., True)`），所以“点线”在软件后端不会变成虚线。VCL 后端继承 Raster，同样没有虚线；FMX 后端用 `TStrokeDash.Dot`，才有虚线。
- `DrawPoint` 是画一个 **X**：两条对角线，端点 `pt ± LineLength`（`LineLength` 是臂长，不是总宽）；不是单像素点。
- `DrawCross` 直接调用 `DrawPoint`，所以**也是 X**，不是水平+垂直十字。
- `DrawLine` 的距离阈值是 `Minimize_Metric`（默认 1.0）；小于 1px 的线被丢。
- `DrawLine` 的 `LineWidth` 是**总宽**（不是半宽）；Raster 后端 `Memory.LineF` 的参数 `True` 是“画最后一个像素”，不是 AGG 开关。

### 1.2 矩形：两条完全不同的路径

```pascal
procedure DrawBox(r: TDERect; COLOR; LineWidth);                 // 轴对齐
procedure DrawBox(r: TDERect; Angle: TDEFloat; COLOR; LineWidth); // 旋转
procedure DrawBox(box: TV2Rect4; COLOR; LineWidth);              // 四角任意
procedure DrawBoxInScene(...);
```

源码行为：

- `DrawBox(r: TDERect; Angle; ...)`：先 `SetLineWidth`，再入队 **一条** `dctDrawRect`（带 `Angle`）。后端负责旋转画四条边。
- `DrawBox(box: TV2Rect4; ...)`：取 `box.GetArrayVec2` 四个角，**逐条**调 `DrawLine` 画四条边；每条线都重新 `SetLineWidth`。所以队列里是 4 条 `dctLine`，不是一条矩形命令。
- `DrawBoxInScene(box: TV2Rect4; ...)`：先 `SceneToScreen(box)` 得到屏幕四角，再逐条 `DrawLine`；线宽也乘 `Scale`。
- `DrawBoxInScene(r: TDERect; Angle; ...)`：`SceneToScreen(r)` 后入队一条 `dctDrawRect`。
- `DrawBox(r: TDERect; COLOR; LineWidth)` 等价 `Angle=0`。

差异的后果：

- `TV2Rect4` 版本在 Raster 后端是 4 条独立线，拐角处可能有缺口/重叠；`TDERect+Angle` 版本由后端一次性画矩形，拐角质量取决于后端。
- `TV2Rect4` 版本每条线都过 `Minimize_Metric`；极短边会被丢，矩形可能缺边。
- 旋转矩形的 `DrawBox(r, Angle)` 只支持绕 `r` 的中心旋转；`TV2Rect4` 支持任意四角（包括非矩形/平行四边形），但底层只是四条线。

### 1.3 填充矩形

```pascal
procedure FillBox();                              // 全屏黑
procedure FillBox(box: TV2Rect4);
procedure FillBox(box: TV2Rect4; COLOR);
procedure FillBox(r: TDERect; Angle; COLOR);
procedure FillBox(r: TDERect; COLOR);
procedure FillBoxInScene(...);
```

源码行为：

- `FillBox()` = `FillBox(ScreenRect, 黑)`。
- `FillBox(TV2Rect4)` = 取四角 `GetArrayVec2`，调 `FillPolygon`；队列里是 `dctPolygon`，不是 `dctFillRect`。
- `FillBox(TDERect, Angle, COLOR)` = 入队一条 `dctFillRect`（带角度）；后端负责旋转填充。
- `FillBox(TDERect, COLOR)` = `Angle=0` 的 `dctFillRect`。
- `FillBoxInScene(TV2Rect4)` = `SceneToScreen` 后 `FillPolygon`。
- `FillBoxInScene(TDERect, Angle)` = `SceneToScreen` 后 `dctFillRect`。

所以：

- 轴对齐矩形填充走 `dctFillRect`，后端可用快速填充；
- 任意四角/旋转四角走 `dctPolygon`，后端要逐点填充，且 `PolygonArea` 太小会被丢；
- `FillBox(TV2Rect4)` 的四个角如果是凹四边形，`FillPolygon` 的三角扇可能自交/重叠。

### 1.4 圆角矩形：没有内建 API

`TDrawEngine` **没有** `DrawRoundedRect/FillRoundedRect`；源码里也没有圆角矩形方法。要实现圆角：

- 用多段 `DrawLine` 拼直线 + 用 `Arc`/`Ellipse` 的近似折线拼圆角；
- 或把圆角路径转成 `TArrayVec2`，用 `FillPolygon`/`DrawPolygon`；
- 或直接用 AGG 的 `TAggRoundedRect`（见 AGG 分册 02 篇），再把结果作为纹理画回来。

不要凭“常见 2D API”假设它存在；编译器会直接报“未声明标识符”。

### 1.5 椭圆/圆

```pascal
procedure DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR; LineWidth);
procedure DrawEllipse(r: TDERect; COLOR; LineWidth);
procedure FillEllipse(pt: TDEVec; radius: TDEFloat; COLOR);
procedure FillEllipse(r: TDERect; COLOR);
```

- `pt/radius` 版本生成 `[pt-radius, pt+radius]` 的正方形，再入队 `dctDrawEllipse/dctFillEllipse`。
- `r` 版本直接用矩形；如果 `r` 不是正方形，就是椭圆。
- 队列用 `RectArea(r) >= Minimize_Metric` 判断；极小椭圆被丢。
- 没有单独的 `DrawCircle`；圆就是 `radius` 版本的椭圆。
- Raster 后端把椭圆委托给 `TMRaster.DrawEllipse/FillEllipse`；具体是 AGG 还是 Bresenham 取决于 `TMRaster` 内部，DrawEngine 不控制。

### 1.6 三角形/多边形/折线

```pascal
procedure DrawTriangle(DotLine: Boolean; const t: TTriangle; COLOR; LineWidth; DrawCentre: Boolean);
procedure DrawTriangleInScene(...);
procedure DrawPolygon(buff: TArrayVec2; COLOR; LineWidth);
procedure DrawPolygonInScene(buff: TArrayVec2; COLOR; LineWidth);
procedure DrawPolygonDotLine(...);
procedure DrawPolygonDotLineInScene(...);
procedure FillPolygon(buff: TArrayVec2; COLOR);
procedure DrawArrayLine(arry: TArrayVec2; ClosedLine: Boolean; COLOR; LineWidth);
procedure DrawArrayLineInScene(...);
```

- `DrawTriangle` 逐条画三条边；`DrawCentre=True` 再画三条中线到重心。
- `DrawPolygon` 逐条画边并闭合；如果 `buff` 少于 2 点，源码直接退出。
- `DrawPolygonDotLine` 逐条 `DrawDotLine`；在 Raster 后端仍然实线（同 1.1）。
- `DrawPolygonInScene` 先 `SceneToScreen` 每个点，再画。
- **`DrawPolygonDotLineInScene` 有已确认的无限递归 bug**：它把 `buff` 转成屏幕坐标后，调用的是 `DrawPolygonDotLineInScene(buff, ...)` 自己，而不是 `DrawPolygonDotLine(buff, ...)`。只要调用就会栈溢出。规避：自己 `SceneToScreen` 后调 `DrawPolygonDotLine`，或修源码把递归改成非 Scene 版本。
- `FillPolygon` 直接把点数组深拷贝到 `dctPolygon`；不会自动闭合（`FillPolygon` 内部按多边形填充，通常隐式闭合）。
- `DrawArrayLine` 对每个相邻点 `DrawLine`；`ClosedLine=True` 再连最后一点到第一点。

### 1.7 平滑线/PL/多边形扩展

```pascal
procedure DrawOutSideSmoothArrayLine(DotLine; arry; ClosedLine; COLOR; LineWidth);
procedure DrawInSideSmoothArrayLine(...);
procedure DrawOutSideSmoothPL(...);
procedure DrawInSideSmoothPL(...);
procedure DrawPL(...);
procedure DrawPLInScene(...);
procedure DrawPolyInScene(Poly: TDeflectionPolygon; ClosedLine; opt: TPolyDrawOption);
procedure DrawPolyExpandInScene(Poly; ExpandDistance; ClosedLine; opt);
```

- `SmoothArrayLine` 用相邻线段法向偏移生成“外侧/内侧”平滑轮廓；`DotLine` 只影响是否用 `DrawDotLine`（Raster 仍然实线）。
- `PL` 是 `TV2L`（点列表）；`DrawPL` 转成数组后走 `DrawArrayLine`。
- `TDeflectionPolygon` 是“带偏转/扩展”的多边形；`DrawPolyExpandInScene` 先按 `ExpandDistance` 外扩，再画。
- 这些是业务层几何工具，不是后端原生；顶点数多时队列命令数会线性增长。

### 1.8 角标/标签框

```pascal
procedure DrawCorner(box: TV2Rect4; COLOR; BoundLineLength, LineWidth);
procedure DrawCorner(r: TDERect; Angle; COLOR; BoundLineLength, LineWidth);
procedure DrawLabelBox(lab: SystemString; labSiz: TDEFloat; labColor: TDEColor; ...);
procedure DrawLabelBoxInScene(...);
```

- `DrawCorner` 画四个角括号（像取景框）；`BoundLineLength` 是每个角的臂长。
- `DrawCornerLine_` 内部只 `SetLineWidth` 一次，再画 8 条短线（每个角 2 条）；但 `DrawCorner(TV2Rect4)` 的某些重载会回到 `DrawLine`，会重复设线宽。
- `DrawLabelBox` 画文字+背景框；内部用 `DrawText` 和 `FillBox`，受文本队列规则（`Size>5`）影响。

### 1.9 形状命令速查

| API | 入队命令 | 备注 |
|---|---|---|
| `DrawLine` | `dctLine` | 1 条 |
| `DrawDotLine` | `dctDotLine` | Raster/VCL 实际实线 |
| `DrawBox(TDERect+Angle)` | `dctDrawRect` | 1 条，后端旋转 |
| `DrawBox(TV2Rect4)` | 4×`dctLine` | 每条边独立 |
| `FillBox(TDERect+Angle)` | `dctFillRect` | 1 条 |
| `FillBox(TV2Rect4)` | `dctPolygon` | 四角任意 |
| `DrawEllipse/FillEllipse` | `dctDrawEllipse/dctFillEllipse` | 1 条 |
| `DrawTriangle` | 3×`dctLine`（+3 中线） | 逐边 |
| `DrawPolygon` | N×`dctLine` | 逐边 |
| `FillPolygon` | `dctPolygon` | 深拷贝点数组 |
| `DrawText` | `dctDrawText` | 每段文字一条 |
| `DrawPicture` | `dctDrawPicture` | 每张图一条 |

---

## 第 2 章 文本：标记、解析、排版

### 2.1 公开 API 家族

```pascal
function DrawText(Text; Size; r: TDERect; COLOR; center: Boolean): TV2Rect4;
function DrawText(Text; Size; r; COLOR; center; RotateVec; Angle): TV2Rect4;
function DrawText(Text; Size; r; COLOR; center; Seg_Info): TV2Rect4;
function DrawText(Text; Size; COLOR; ScreenPt: TDEVec): TV2Rect4;
function DrawText(Text; Size; COLOR; ScreenPt; Angle): TV2Rect4;
function DrawText(lb, le: TDEVec; Text; Size; COLOR): TV2Rect4;

function DrawText_L(...);   // 左对齐/正常顺序
function DrawText_R(...);   // 右对齐/反向段顺序
function DrawTextInScene(...);       // 场景坐标，默认 L
function DrawTextInScene_L(...);
function DrawTextInScene_R(...);
```

- `_L` 从左到右排段；`_R` 从右到左排段（每行右端锚定）。
- `DrawText` 默认是 `_L`。
- `DrawTextInScene_*` 把场景矩形 `SceneToScreen`，并把字号乘 `Scale`（除了 `lb/le` 重载，见 2.8）。
- 所有版本都返回 `TV2Rect4`：整段文本的旋转包围框（`Angle` 非 0 时是旋转后的四角）。
- `Seg_Info` 是 `TBigList<TDSegmentionText_Draw_>`；传入非 nil 时，每画一段就追加 `{Text, R4, ID}`，用于点击命中。
- `RotateVec` 是**旋转锚点相对整个文本包围框的比例**（0..1）；默认 `(0.5,0.5)`。不是每段的锚点。
- `Angle` 单位弧度。

### 2.2 文本尺寸

```pascal
GetTextSize(Text, Size): TDEVec;          // 屏幕像素
GetTextSize(buff: TDArraySegmentionText): TDEVec;
```

- 单行文本：宽=各字符 advance 之和，高=字体行高；具体由后端 `GetTextSize` 或 `TMRaster.TextSize` 给出。
- 多行/多段：宽度取**最宽行**，高度为**各行高度之和**；没有行间距，也没有段间距。
- 缓存键只有 `Size + Text`，不含字体/后端；换字体必须 `ClearTextCache`。
- `GetTextSize` 不会触发绘制；但后端未 `ReadyOK` 时可能返回 0。

### 2.3 标记语言：`|样式|` 是“声明”，不是“包裹”

语法：

```text
普通文字|样式声明|后续文字|另一个样式声明|更多文字
```

关键：`|...|` 里的内容是**样式声明**，不是要显示的文字；它作用于**它后面**的文字，直到下一个 `|...|`。它不是成对标签，不需要 `|red|文字|/red|`。

示例：

```pascal
D.DrawText('Hello |size=24,color=rgba(1,0,0,1)|Red|default| Back', 18, r, COLOR, False);
```

解释：

1. `Hello ` 用基础样式（字号 18、COLOR）。
2. `|size=24,color=rgba(1,0,0,1)|` 声明后续段用字号 24、红色；这段文字是 `Red`。
3. `|default|` 重置回基础样式；` Back` 用基础样式。

`|...|` 为空、`default`、`nil`、`null`、`origin` 都表示“重置为基础样式”。

### 2.4 样式键

`Extract_Segmention_TextSet_` 支持：

| 键 | 别名 | 作用 |
|---|---|---|
| `size` | `s`, `siz` | 字号 |
| `id` | | 段 ID（写入 `Seg_Info`） |
| `line` | `l`, `boxline`, `box_line` | 段框线宽 |
| `boxcolor` | `box`, `box_color` | 段框颜色（`rgba(...)`/`bgra(...)`） |
| `color` | `c`, `cr`, `setcolor`, `rgb`, `rgba` | 文字颜色 |
| `bgr` | `bgra` | BGRA 顺序的颜色 |
| `red/green/blue/alpha` | `r/g/b/a` | 单通道设置 |
| `bk_red/bk_green/bk_blue/bk_alpha` | `bk_r/bk_g/bk_b/bk_a` | 背景色单通道 |
| `bk_color` | 由 `bk_r...` 组合 | 背景色 |

样式声明支持两种写法：

- `key=value` / `key:value`，逗号或分号分隔；
- 函数调用：`rgba(r,g,b,a)`、`bgra(...)`、`boxcolor(...)` 等，参数用逗号分隔。

示例：

```text
|size=20,color=rgba(1,0,0,1),bk_color=rgba(0,0,0,0.5)|红色带半透明黑底
|color=#FF0000|不支持十六进制，会解析失败
```

**注意**：源码的表达式求值器是 Pascal 表达式风格，不是 CSS；`#FF0000` 不是合法颜色。用 `rgba(1,0,0,1)` 或 `rgba(255,0,0,255)` 均可：`cc()` 对大于 1 的值按 0..255 解释，对 0..1 的值按浮点解释；不要混用两种尺度。也可以用 `red=1,green=0,blue=0,alpha=1`。

### 2.5 样式重置规则（最容易错）

每遇到一个 `|...|` 声明，解析器会先把当前段重置为基础样式：

```pascal
o.Size := Size;
o.COLOR := COLOR;
o.BK_COLOR := BK_COLOR;
o.ID := 0;
o.BOX_COLOR := (0,0,0,0);
o.BOX_Line := 1.0;
```

然后再应用声明里的键。

后果：

- **样式不累积**。`|size=24|` 后再 `|color=red|`，第二段字号回到基础字号，不是 24。
- 想保留字号必须重复写：`|size=24,color=red|`。
- `|default|` 不是“清空”，而是“重置为基础样式”。
- 基础样式的 `COLOR[3]` 会乘到每个自定义段的 `COLOR[3]` 上：`o.COLOR[3] := o.COLOR[3] * COLOR[3]`。所以整体 alpha 是“基础 alpha × 段 alpha”。
- `BK_COLOR` 不乘基础 alpha，但绘制时背景 alpha 会再乘 `COLOR[3]`（见 2.7）。

### 2.6 解析与分行

`Extract_Segmention_Text(s, Size, COLOR, BK_COLOR, RT)`：

1. 如果字符串**没有 `|` 且没有 LF**：快速路径，生成 1×1 段，直接返回。
2. 否则用 `TTextParsing` 按 `|` 切 token：
   - `|` 之前的文字：用当前样式，`ProcessLBreak`。
   - 找到下一个 `|`：中间是样式声明；解析后应用到后续文字。
   - 找不到闭合 `|`：报错“There is no end sign”，返回空结果。
3. `ProcessLBreak`：
   - 删除 CR；
   - 按 LF 切成多行；
   - 每行复制当前样式（`Size/COLOR/BK_COLOR/ID/BOX_COLOR/BOX_Line`）；
   - 追加到 `TSegmentionTextLists`。
4. 最终 `Result` 是 `[行][段]` 的二维数组。

`Is_Segmention_Text(s)` 的判断是“`|` 的数量为偶数且 ≥2”；奇数个 `|` 会被当成普通文本（或解析报错，取决于路径）。

### 2.7 绘制：三 pass + 行布局

`DrawSegmentionText_L(buff, pt, RotateVec, Angle, Seg_Info)`：

```mermaid
flowchart TB
  A[计算总尺寸 siz] --> B[rotAxis = pt + siz*RotateVec]
  B --> C[逐行 j]
  C --> D[pass1 背景]
  D --> E[pass2 文字 + Seg_Info + 调试框]
  E --> F[pass3 段框]
  F --> G[r4_y += 行高; 下一行]
```

逐段细节：

- `r4_x` 从 `pt[0]` 开始；每段宽度 = `GetTextSize(段.Text, 段.Size)[0]`。
- 段矩形 `r4_rect = [r4_x, r4_y + (行高 - 段高)/2] - [r4_x+段宽, ...]`；**段在行内垂直居中**。
- `R4 = TV2Rect4.Init(ForwardRect(r4_rect)).Rotation(rotAxis, Angle)`；段框是旋转后的四角。
- pass1 背景：仅当 `BK_COLOR[3] * COLOR[3] > 0`；颜色 `DEColor(BK_COLOR, BK_COLOR[3] * COLOR[3])`；用 `FillRect` 画旋转矩形（`dctFillRect`）。
- pass2 文字：`DrawText(段.Text, 段.Size, r2, 段.COLOR, False, (0.5,0.5), a)`；`r2` 是 `RectV2(中心, 段宽, 段高)`，`a` 是段框的旋转角。
- 如果 `Seg_Info <> nil`：追加 `{Text, R4, ID}`。
- 如果 `voTextBox`：`DrawBox(R4, EdgeColor, EdgeSize)` 画调试框。
- pass3 段框：仅当 `BOX_COLOR[3] > 0` 且 `BOX_Line > 0`；颜色 `DEColor(BOX_COLOR, BOX_COLOR[3] * COLOR[3])`；`DrawBox(R4, ..., BOX_Line)`。
- 一行结束：`r4_x := pt[0]`，`r4_y := r4_y + lsiz[1]`；`lsiz[1]` 是该行最大段高；**没有行间距**。
- 返回 `TV2Rect4.Init(RectV2(pt, pt+siz), rotAxis, Angle)`。

`DrawSegmentionText_R` 的差异：

- `r4_x` 从 `pt[0] + siz[0]` 开始；
- 段按 `high(buff[j]) downto low(buff[j])` 逆序；
- 每段 `r4_x := r4_x - 段宽`，再画；
- 每行仍然 `r4_y += lsiz[1]`；
- 返回框的锚点也在右端。

### 2.8 坐标/缩放陷阱（重要）

`DrawTextInScene_L` 的常规重载：

```pascal
Result := DrawText_L(Text, Size * Scale, SceneToScreen(r), ...);
```

字号乘 `Scale`，矩形也 `SceneToScreen`，所以场景字号在屏幕上正确放大。

但 `lb/le` 重载：

```pascal
Result := DrawText_L(SceneToScreen(lb), SceneToScreen(le), Text, Size, ...);
```

**字号没有乘 `Scale`**。如果 `Scale≠1`，文字会比矩形小/大，和 `lb/le` 框不匹配。规避：自己把 `Size` 乘 `Scale`，或改用接受 `TDERect` 的重载。

`DrawTextInScene_L(ScenePos)`：

```pascal
siz := GetTextSize(Text, Size);       // 这是 Size 的屏幕尺寸，不是 Size*Scale
r := [ScenePos, ScenePos+siz];
Result := DrawTextInScene_L(Text, Size, r, ...); // 内部又把 Size*Scale
```

矩形按未缩放字号算，文字按缩放后字号画；`Scale≠1` 时文字会超出 `r`。规避：用 `GetTextSize(Text, Size*Scale)` 自己算场景矩形，或直接调 `DrawText_L(Text, Size*Scale, SceneToScreen(r), ...)`。

### 2.9 文本阴影与命中框

- `TDrawQueue.DrawText` 在 `BeginCaptureShadow` 区间内会把 `r` 偏移、颜色变黑、alpha 乘阴影 alpha；`EndCaptureShadow` 会追加正常版本。见第一册 2.4。
- `TDrawEngine_Raster.DrawText` 在 `Shadow=False` 时调用 `Memory.ComputeDrawTextCoordinate`，把每个字符的 `DrawBox/BoundBox` 追加到 `TextCoordinate`；`Shadow=True` 跳过，避免阴影字符污染命中框。
- `TextCoordinate` 在 `TDrawExecute.Execute` 的 `ResetState` 里清空；所以它是“本帧”的字符框。
- `Seg_Info` 是“段级”框；`TextCoordinate` 是“字符级”框。两者独立。
- `Text[FirstCharPos + i]` 的 `FirstCharPos` 处理空格/换行/跳过字符的方式未逐行确认；含空格/多行的文本，字符框索引可能错位，点击映射要实测。

### 2.10 文本使用范式

```pascal
var
  r: TDERect;
  box: TV2Rect4;
begin
  r := DERect(10, 10, 300, 200);
  box := D.DrawText(
    '标题|size=28,color=rgba(1,1,0,1),boxcolor=rgba(0,0,0,0.6),boxline=2|' +
    '正文|default| 普通文字',
    18, r, DEColor(1,1,1,1), False);
  // box 是整段文本的旋转包围框；可用于后续点击/布局
end;
```

- 样式声明里的逗号/分号分隔；不要用中文引号/括号。
- 每个 `|...|` 都从基础样式重置；需要继承的键要重复写。
- `boxcolor` 的 alpha 会和文字 alpha 相乘；文字 alpha 为 0 时整段（含背景/框）都不画。
- 段框 `boxline` 是线宽；`boxcolor` 的 alpha 为 0 或 `boxline<=0` 时不画框。

---

## 第 3 章 图片

### 3.1 API 家族

```pascal
procedure DrawPicture(t: TCore_Object; Sour, DestScreen: TDE4V; Alpha: TDEFloat);
procedure DrawPicture(t; Sour: TDERect; DestScreen: TDE4V; Alpha);
procedure DrawPicture(t; Sour, DestScreen: TDERect; Alpha);
procedure DrawPicture(t; Sour: TDERect; destScreenPt: TDEVec; Angle, Alpha);
procedure DrawPicture(t; Sour, DestScreen: TDERect; Angle, Alpha);
function  DrawPicture(indentEndge: Boolean; t; Sour, DestScreen: TDERect; Alpha): TDERect;

procedure DrawPictureInScene(...);  // 同上，Dest 是场景坐标
```

- `Sour`/`Dest` 是 `TDE4V`：轴对齐框+角度；不是任意四角。
- `Sour.IsZero` 时后端通常用整张纹理；`Dest.IsZero` 时用 `Sour` 的尺寸。
- `Alpha` 是 0..1 的乘子；不是 0..255。
- `DrawPicture` 入队前检查 `Dest` 面积 >= `Minimize_Metric` 且 `Dest.BoundRect` 与屏幕相交；完全出屏的图被丢。
- `DrawPictureInScene` 把 `Dest` 从场景转屏幕；`Sour` 不动。

### 3.2 后端如何处理

| 后端 | 行为 |
|---|---|
| `TDrawEngine_Raster` | 只接受 `TMRaster`（`TDETexture` 是子类）；调 `TMRaster.ProjectionTo(Memory, Sour, Dest, True, Alpha)`；`True` = 双线性采样 |
| `TDrawEngineInterface_VCL` | 继承 Raster，所以同上；最终 `Flush` 拷到 Bitmap |
| `TDrawEngineInterface_FMX` | 接受 `TDEtexture_FMX`、`TBitmap`、`TTexture`；桌面用 `Canvas.DrawBitmap`，移动用 `TexRect` |
| `TDrawEngineInterface_FMX`（SlowFMX） | 只接受 `TDETexture_FMX` 和 `TBitmap`；桌面 `DrawBitmap` |

要点：

- Raster 后端**不支持** `TBitmap`/`TTexture`；传错类型只 `DoStatus('texture error')`，不画。
- Raster 后端始终双线性采样；没有 NN/滤波选择。要控制采样，走 AGG 的 `TAgg2D`（见 AGG 分册）。
- `DrawPicture` 只做矩形→矩形投影（可旋转），不做透视/任意四边形；`TDE4V` 本身只有角度。
- `Sour` 的坐标是纹理像素；`Dest` 的坐标是屏幕像素（或场景像素，取决于 API）。

### 3.3 图片打包/适配

```pascal
function DrawRectPackingInScene(rp: TRectPacking; destOffset; Alpha; ShowBox): TDERect;
function DrawPicturePackingInScene(Input_: TMR_List; Margins; destOffset; Alpha; ShowBox): TDERect;
function DrawPictureMatrixPackingInScene(Input_: TMR_2D_Matrix; ...): TDERect;
function DrawTextPackingInScene(Input_: TArrayPascalString; ...): TDERect;
function FitDrawPictureInScene(...): TDERect;
```

- `TRectPacking` 是矩形打包器；`DrawRectPackingInScene` 把打包结果逐块画图。
- `DrawPicturePackingInScene` 输入 `TMR_List`（纹理列表），按 `Margins` 间距打包，再逐张 `DrawPicture`。
- `DrawPictureMatrixPackingInScene` 输入二维矩阵，按网格打包；可输出 `TMatrix_RectV2`。
- `DrawTextPackingInScene` 把字符串数组按文本尺寸打包成网格，再逐段 `DrawText`。
- `FitDrawPictureInScene` 用 `RectFit` 保持纵横比，把 `Sour` 适配到 `destScene`，返回实际绘制矩形。
- `indentEndge=True` 时先 `RectEdge(destScene, -5%)` 缩进 5%，再 `RectFit`。

### 3.4 纹理生命周期

- `dctDrawPicture` 只弱引用 `t`；纹理必须活到 `Flush` 完成。
- `TDETexture` 加入 `D.TextureLibrary` 后由库拥有；不要再 `Free`。
- `TDrawEngine_Raster` 的 `Memory` 是 `TDETexture`，也是 `TSequenceMemoryRaster`；`DrawPicture` 可以把另一张 `TMRaster` 投影到它上面。
- FMX 的 `TDETexture_FMX` 有 GPU 纹理缓存；`ReleaseGPUMemory` 后下次 `GetTexture` 重建。`NoUsage` 会释放 GPU 内存和静态阴影。

---

## 第 4 章 序列动画

### 4.1 数据模型

```pascal
TSequenceAnimationBase = class
  Owner: TDrawEngine;
  Source: TDETexture;       // 序列帧图集
  Width, Height: Integer;   // 图集总宽/高
  Total, Column: Integer;   // 总帧数/列数
  CompleteTime: Double;     // 一轮时长（秒）
  PlayMode: TSequence_Animation_Play_Mode; // sapmPlayOne/sapmLoop
  OverAnimationSmoothTime: Double;         // 结束后淡出时长，默认 0.5
  CurrentTime: Double;
  Last_Draw_Is_Used: Boolean;
  Effect: TEffect;
  flag: Variant;
  function SequenceIndex: Integer;
  function SequenceFrameRect: TDE4V;
  function SequenceAnimationPlaying: Boolean;
  function IsOver: Boolean;
  function GetOverAnimationSmoothAlpha(Alpha): TDEFloat;
end;
```

图集布局：

- `Column` 列；行数 `Row = ceil(Total/Column)`；
- 帧宽 `Width div Column`，帧高 `Height div Row`；
- 余数（不能整除）在右侧/底部丢弃；
- 第 `idx` 帧：`col = idx mod Column`，`row = idx div Column`；
- `Total<=1` 时不做切片，`SequenceFrameRect` 返回整张图集（`Width,Height`）。

### 4.2 时间→帧

```pascal
SequenceIndex = Round((CurrentTime / CompleteTime) * (Total - 1));
if CurrentTime > CompleteTime then Result := Total - 1;
```

- `CurrentTime=0` → 第 0 帧；`CurrentTime=CompleteTime` → 最后一帧。
- `Round` 不是 `Floor`；边界帧可能提前/延后半帧。
- `CompleteTime=0` 会**除零**；`Total<=1` 时 `SequenceIndex` 仍可能被调用（例如 `Effect`），所以也必须避免 0。
- `PlayMode=sapmLoop` 时 `Progress`：

```pascal
CurrentTime += deltaTime;
while CurrentTime > CompleteTime do
  CurrentTime -= CompleteTime;
```

  `CompleteTime=0` 时 `while CurrentTime > 0` 永远成立，`CurrentTime -= 0`，**死循环**。这是本单元最危险的配置错误。
- `Column=0` 时 `idx mod Column` 除零；`Column>Total` 会被钳到 `Total`，但 `0` 不会。

### 4.3 生命周期与“每帧必须画”

- `TDrawEngine.Progress(deltaTime)` 遍历 `FSequence_Animation_Pool`，对每个动画 `Progress`，并把 `Last_Draw_Is_Used := False`。
- `DrawSequenceTexture` 画帧时把 `Last_Draw_Is_Used := True`。
- `Flush` 的 `PrepareFlush` 回收 `Last_Draw_Is_Used=False` 的动画（直接从池中删除）。
- 所以：**创建动画后，每一帧都必须调用 `DrawSequenceTexture`**；隔帧不画会被销毁，不是暂停。
- `SequenceAnimationPlaying = CurrentTime <= CompleteTime`；结束后仍为 false 前有 `OverAnimationSmoothTime` 的淡出，`IsOver` 要等 `CurrentTime > CompleteTime + SmoothTime`。
- `GetOverAnimationSmoothAlpha` 在结束后线性降到 0；`Alpha - v/SmoothTime`，钳 0。

### 4.4 `DrawSequenceTexture` 家族

```pascal
function DrawSequenceTexture(flag; t: TCore_Object; TextureWidth, TextureHeight, Total, Column;
  CompleteTime; Looped; DestScreen: TDE4V; Alpha): TSequenceAnimationBase;
function DrawSequenceTexture(flag; t: TDETexture; CompleteTime; Looped; DestScreen; Alpha);
function DrawSequenceTextureInScene(...);
function FitDrawSequenceTexture(...): TDERect;
```

- `flag` 是动画标识；`GetOrCreateSequenceAnimation(flag, t)` 按 `flag` 查池，**已存在时忽略新的 `t`**。同一 flag 不能换纹理；要换就换 flag。
- 首次创建时从 `t` 的 `Width/Height/Total/Column` 初始化；`Total/Column` 由纹理自带（`TDETexture` 是 `TSequenceMemoryRaster`）。
- `DrawSequenceTexture(flag, t, TextureWidth, TextureHeight, Total, Column, ...)` 允许显式覆盖图集尺寸/帧数/列数；用于 `t` 不是标准序列纹理时。
- `DestScreen` 是屏幕坐标；`DrawSequenceTextureInScene` 会 `SceneToScreen`。
- `FitDrawSequenceTexture` 用 `t.FrameRect2D`（第一帧尺寸）和 `RectFit` 适配目标框。
- `DrawSequenceTexture(SA: TSequenceAnimationBase; DestScreen; Alpha)` 直接画已存在的动画，不查池。
- `ManualDrawSequenceTexture` 是虚方法，默认走 `DrawSequenceTexture`；子类可覆盖。

### 4.5 使用范式

```pascal
var
  SA: TSequenceAnimationBase;
begin
  SA := D.DrawSequenceTexture(
    'explosion', Tex, 1.0, False, TDE4V.Init(100, 100, 64, 64, 0), 1.0);
  // 下一帧继续：
  SA := D.DrawSequenceTexture('explosion', Tex, 1.0, False, TDE4V.Init(...), 1.0);
end;
```

- `CompleteTime` 必须 >0；`Column` 必须 >0；`Total` 必须 >=1。
- 如果 `Looped=False`，结束后 `SequenceAnimationPlaying=False`，但动画对象还在池里，直到 `IsOver` 且本帧未画才回收；如果继续每帧画，它会一直保留（画最后一帧，alpha 淡出）。
- 如果 `Looped=True`，`Progress` 循环；`CompleteTime` 不能 0。
- 序列纹理的 `Total/Column` 必须与图集实际布局一致；否则帧矩形错位。

---

## 第 5 章 粒子与特效

### 5.1 `TParticles` 字段与默认值

```pascal
TParticles = class
  SequenceTexture: TCore_Object;       // 默认 Owner.DefaultTexture
  SequenceTextureCompleteTime: Double; // 默认 1.0
  MaxParticle: Integer;                // 默认 100
  ParticleSize: TDEFloat;              // 默认 10
  ParticleSizeMinScale/MaxScale: TDEFloat; // 默认 0.4/0.6
  MinAlpha/MaxAlpha: TDEFloat;         // 默认 0.0/1.0
  FireSource: TDERect;                 // 默认 (0,0)-(0,0)
  FireDirection: TDERect;              // 默认 (0,0)-(1,1)
  MinSpeed/MaxSpeed: TDEFloat;         // 默认 1/1
  Acceleration: TDEFloat;              // 默认 0
  RotationOfSecond: TDEFloat;          // 默认 0
  GenSpeedOfPerSecond: Integer;        // 默认 50
  LifeTime: Double;                    // 默认 2.0
  Enabled, Visible: Boolean;           // 默认 True/True
end;
```

### 5.2 生成与更新

`TParticles.Progress(deltaTime)`：

1. 如果 `Enabled`：`PrepareParticleCount += deltaTime * GenSpeedOfPerSecond`；每满 1 就 `MakeParticle`。
2. 如果 `MaxParticle > 0`：`while Num > MaxParticle do Buffer.Next`（删最旧）。
3. 遍历粒子：
   - `CurrentTime += deltaTime`；超过 `LifeTime` 的回收；
   - `Acceleration += Acceleration * deltaTime`；
   - `k = |Direction| * Speed`；
   - `Position = MovementDistance(Position, Position+Direction, (k + k*Acceleration)*deltaTime)`；
   - `Alpha = Clamp(MaxAlpha - (CurrentTime/LifeTime)*MaxAlpha, MinAlpha, 1)`；
   - `Angle = NormalizeDegAngle(Angle + deltaTime*RotationOfSecond)`。

`MakeParticle`：

- `Source := Owner.GetOrCreateSequenceAnimation(Owner.GetNewSequenceFlag, SequenceTexture)`；每个粒子一个独立动画；
- `Source.CompleteTime := Random(0.9~1.1 * SequenceTextureCompleteTime)`；`PlayMode=sapmLoop`；`Last_Draw_Is_Used=True`；
- `Position := FireSource 随机点 + LastDrawPosition`；
- `Direction := Normalize(FireDirection 随机向量)`；
- `Speed := Random(MinSpeed, MaxSpeed)`；
- `radius := ParticleSize * Random(MinScale, MaxScale)`；
- `Alpha := MaxAlpha`；`CurrentTime=0`；`Acceleration=0`。

风险：

- `LifeTime=0` → `CurrentTime/LifeTime` 除零。
- `SequenceTextureCompleteTime=0` → `Source.CompleteTime=0`，而 `PlayMode=sapmLoop`，`Progress` 死循环（见 4.2）。
- `FireDirection` 随机到 `(0,0)` → `Vec2Normalize` 可能产生 NaN；默认范围 `(0,0)-(1,1)` 包含 0,0 边界。
- `LastDrawPosition` 在 `DrawParticle` 里设置，但 `MakeParticle` 在 `Progress` 里执行；**新粒子使用的是上一帧的 `DestScreen`**，首帧是 (0,0)。移动粒子发射器时有一帧滞后。
- `MaxParticle` 删除的是最旧粒子（`Buffer.Next` 从头部删），不是随机。

### 5.3 绘制

```pascal
procedure DrawParticle(Particle: TParticles; DestScreen: TDEVec);
procedure DrawParticle(Particle);                    // DestScreen=(0,0)
procedure DrawParticleInScene(Particle; destScene);  // SceneToScreen
procedure DrawParticleInScene(Particle);
```

- `DrawParticle` 先把 `Particle.Owner` 迁移到当前引擎（如果来自别的引擎）：旧引擎 `DeleteParticles`，当前引擎 `Add`。
- `Particle.LastDrawPosition := DestScreen`。
- 如果 `Visible`，遍历每个粒子：
  `DrawSequenceTexture(Source, TDE4V.Init(Position, radius*2, radius*2, Angle), Alpha)`。
- 每个粒子都是独立的 `TSequenceAnimationBase`；粒子数多时序列池/命令数会爆炸。
- `DrawParticle` 整个循环包在 `try...except` 里；单帧绘制异常被吞。

### 5.4 `TEffect` 与 `TBullet`

`TEffect`：

```pascal
TEffect = class
  Mode: TEffect_Mode; // emSequenceAnimation / emParticle
  SequenceAnimation: TSequenceAnimationBase;
  SequenceAnimation_Width/Height/Angle/Alpha;
  Particle: TParticles;
  procedure Draw(Pos);       // 屏幕坐标
  procedure DrawInScene(Pos);
  procedure Reset;
  ...
end;
```

- `Draw` 对序列动画用 `Pos ± Width/2/Height/2` 构造 `TDE4V`，再 `Owner.DrawSequenceTexture`。
- `Draw` 对粒子调 `Owner.DrawParticle(Particle, Pos)`。
- `Effect` 与动画/粒子互设指针：动画 `Destroy` 会把 `Effect.SequenceAnimation := nil`；粒子 `Destroy` 会把 `Effect.Particle := nil`。

`TBullet_Pool` / `TBullet_Base` 是更上层的“子弹”对象池：

- `TBullet_Base` 有 `Progress/Render/LastRenderBox__` 等；`TBullet_Pool.Progress` 推进并回收 `DoneDoFree` 且 `MEngine.Active=False` 的子弹。
- `Render` 优先调 `OnBulletRender`；未处理才 `b.Render`。
- 这不是 DrawEngine 核心，是业务层工具；不需要读源码也能用 `CreateParticles`/`TEffect`。

---

## 第 6 章 UI 与滚动文本

### 6.1 `TDrawEngine_UIBase`

```pascal
TDrawEngine_UIBase = class
  Owner: TDrawEngine;
  Visibled: Boolean;
  OnClick: TDrawEngine_UIClick;
  DataObject: TCore_Object;
  DataPointer: Pointer;
  DataVariant: Variant;
  function TapDown(x,y): Boolean; virtual;
  function TapMove(x,y): Boolean; virtual;
  function TapUp(x,y): Boolean; virtual;
  procedure DoClick; virtual;
  procedure DoDraw; virtual;
end;
```

- `TDrawEngine.TapDown/TapMove/TapUp` 先路由给 UI 池：如果某个 UI 在 `TapDown` 返回 True，后续 move/up 都给它；否则调 `DoTapDown/DoTapMove/DoTapUp`（默认 False）。
- `AllUINoVisibled` 把所有 UI 设为不可见；`ClearUI` 清空池。
- `TDrawEngine_UIBase` 没有内建布局/控件树；子类自己实现 `DoDraw` 和点击区域。
- UI 的 `DoDraw` 在 `PrepareFlush` 里被调用；它在业务命令之后、FPS/边框之前（具体顺序见第一册 4.6）。

### 6.2 滚动文本

```pascal
function PostScrollText(LifeTime; Text; Size; COLOR, BK): TScroll_Text_Data_Source;
function PostScrollText(LifeTime; Text; Size; COLOR): ...
function PostScrollText(Tag; LifeTime; Text; Size; COLOR, BK): ...
function PostScrollText(Tag; ...);
procedure ClearScrollText;
function GetLastPostScrollText: SystemString;
```

- `PostScrollText` 要求 `ReadyOK`；未绑画布时返回 nil，不报错。
- 文本含 LF 会递归拆成多行，每行一个 `TScroll_Text_Data_Source`；CR 被删除。
- `LifeTime` 秒；`Progress` 递减，<=0 时移除。
- `FMaxScrollText` 默认 100；超过时从池里丢弃非 `Forever` 的旧项。
- `Tag` 重载：同一个 `Tag` 复用同一条滚动文本（更新内容/寿命），不会重复添加；**不检查 `FMaxScrollText`**。
- 绘制方向 `Scroll_Text_Direction`：`stdLT` 左上向下、`stdRT` 右上向下、`stdRB` 右下向上、`stdLB` 左下向上。
- `Scroll_Text_Offset` 是四角留白；`stdLT/stdRT` 从顶部开始，`stdLB/stdRB` 从底部开始。
- 绘制发生在 `PrepareFlush`；`Flush(Prepare=False)` 不会画滚动文本。

---

## 第 7 章 使用范式

### 7.1 形状组合

```pascal
D.DrawBox(DERect(10,10,200,120), 0.3, DEColor(1,1,0,1), 2); // 旋转矩形，一条命令
D.FillBox(DERect(20,20,100,80), 0.3, DEColor(0,0,1,0.5));    // 旋转填充
D.DrawTriangle(False, Tri, DEColor(1,0,0,1), 2, True);
D.FillPolygon(PolyPoints, DEColor(0,1,0,0.5));
```

- 旋转矩形用 `TDERect+Angle`，不要用 `TV2Rect4` 四角（后者是四条线，拐角会裂）。
- 需要任意四边形/平行四边形才用 `TV2Rect4` 或 `FillPolygon`。
- `DrawTriangle` 的 `DrawCentre=True` 会额外画三条中线，命令数翻倍。

### 7.2 文本标记

```pascal
D.DrawText(
  'HP |size=20,color=rgba(1,0,0,1)|100|default| / 100',
  16, DERect(10,10,300,60), DEColor(1,1,1,1), False);
```

- 每个 `|...|` 从基础样式重置；`|default|` 回基础。
- 需要背景：`bk_color=rgba(0,0,0,0.5)`；需要框：`boxcolor=rgba(1,1,0,1),boxline=2`。
- 文本 alpha 为 0 时整段（含背景/框）都不画；背景/框 alpha 会再乘文字 alpha。

### 7.3 图片

```pascal
D.DrawPicture(Tex, TDE4V.Init(0,0,Tex.Width,Tex.Height,0),
  TDE4V.Init(100,100,200,200,0.2), 0.8);
```

- `Sour` 用纹理像素；`Dest` 用屏幕像素。
- `Alpha=0.8` 是乘子；不是 0..255。
- Raster 后端双线性采样；FMX 后端用 Canvas 采样。

### 7.4 序列

```pascal
SA := D.DrawSequenceTexture('run', RunTex, 0.8, True,
  TDE4V.Init(x, y, 64, 64, 0), 1.0);
```

- 每帧都画；`CompleteTime>0`；`Column>0`。
- `RunTex.Total/Column` 必须与图集一致。

### 7.5 粒子

```pascal
P := D.CreateParticles;
P.SequenceTexture := SparkTex;
P.SequenceTextureCompleteTime := 0.5;
P.FireSource := DERect(0,0,0,0);
P.FireDirection := DERect(-1,-1,1,1);
P.GenSpeedOfPerSecond := 30;
P.LifeTime := 1.5;
// 每帧：
D.Progress(0.016);
D.DrawParticleInScene(P, DEVec(100,100));
```

- 先 `Progress` 再 `Draw`；否则新粒子不会生成。
- `DrawParticle` 每帧都要调；否则粒子还在池里但不会被画（粒子本身不会因未画被回收，序列动画会）。
- `LifeTime>0`、`SequenceTextureCompleteTime>0`。

---

## 第 8 章 反例集

### ❌ 在 Raster 后端期待 `DrawDotLine` 是虚线

Raster/VCL 的 `DrawDotLine` 与 `DrawLine` 相同，只画实线。要虚线用 FMX 后端，或自己按长度切分线段。

### ❌ 调 `DrawPolygonDotLineInScene`

源码无限递归：`DrawPolygonDotLineInScene` 调自己，不是 `DrawPolygonDotLine`。必栈溢出。自己 `SceneToScreen` 后调非 Scene 版本。

### ❌ 用 `TV2Rect4` 画旋转矩形

`DrawBox(TV2Rect4)` 是 4 条独立线，拐角会裂；旋转矩形用 `DrawBox(TDERect, Angle)`。

### ❌ 以为 `|size=24|` 会一直生效

每个 `|...|` 都重置为基础样式；`|color=red|` 会把字号也重置。需要重复写 `|size=24,color=red|`。

### ❌ 用 `#FF0000` 写颜色

标记语言用 Pascal 表达式/`rgba(...)`，不支持 CSS 十六进制。用 `rgba(1,0,0,1)` 或 `red=1,green=0,blue=0,alpha=1`。

### ❌ 在 `DrawTextInScene` 的 `lb/le` 重载里假设字号会缩放

该重载传的是原始 `Size`，没有乘 `Scale`；`Scale≠1` 时文字与框不匹配。

### ❌ 序列动画 `CompleteTime=0`

`SequenceIndex` 除零；`sapmLoop` 的 `Progress` 死循环。必须 >0。

### ❌ 序列动画 `Column=0`

`idx mod Column` 除零。必须 >0。

### ❌ 创建序列动画后隔帧画

`Progress` 把 `Last_Draw_Is_Used` 置 False；`Flush` 回收未画动画。必须每帧画。

### ❌ 粒子 `LifeTime=0`

`Alpha` 公式除零；`CurrentTime/LifeTime` 会异常/NaN。必须 >0。

### ❌ 先 `DrawParticle` 再 `Progress`

新粒子在 `Progress` 里生成；先画后推进，粒子会晚一帧出现。先 `Progress` 再 `Draw`。

### ⚠️ `DrawText` 字号 ≤5

队列硬门槛 `Size > 5`；字号 5 及以下永不入队。需要更小字时只能改源码/用图片。

### ⚠️ `DrawPicture` 传 `TBitmap` 给 Raster 后端

Raster 只接受 `TMRaster`；传 `TBitmap` 只 `DoStatus` 不画。FMX/VCL 后端才接受各自类型。

### ⚠️ `FillBox(TV2Rect4)` 的四边形是凹的

`FillPolygon` 用三角扇，凹四边形可能自交/重叠。凹多边形先三角化，或拆成多个凸多边形。

---

## 第 9 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 旋转矩形拐角缺口 | `TV2Rect4` 版本是 4 条独立线 | 用 `TDERect+Angle` |
| 虚线变实线 | Raster/VCL `DrawDotLine` 实际实线 | FMX 后端或自己切段 |
| 多边形点线递归崩溃 | `DrawPolygonDotLineInScene` 调自己 | 改调非 Scene 版本 |
| 文本样式不累积 | 每个 `|...|` 重置基础样式 | 重复写需要的键 |
| 文本颜色解析失败 | 用了 `#RRGGBB` | 用 `rgba(...)` |
| 场景文本超出框 | `lb/le` 重载不乘 `Scale`；`pos` 重载尺寸算错 | 自己乘 `Scale`/算矩形 |
| 文本不显示 | `Size<=5`；alpha=0；矩形不与屏幕相交 | 字号>5、alpha>0、扩大矩形 |
| 段背景/框不显示 | `BK_COLOR[3]*COLOR[3]<=0` 或 `BOX_Line<=0` | 设 alpha/线宽 |
| 序列动画首帧不对 | `CurrentTime=0` 取第 0 帧；`Round` 边界 | 预置 `CurrentTime` 或改索引 |
| 序列动画卡死 | `CompleteTime=0` + `sapmLoop` | 设 >0 |
| 序列帧错位 | `Column/Total` 与图集不符；余数丢弃 | 对齐图集布局 |
| 动画隔帧消失 | `Last_Draw_Is_Used` 回收 | 每帧画 |
| 粒子不出现 | 没 `Progress`；`Enabled=False`；`GenSpeed=0` | 先 Progress、启用、增速率 |
| 粒子位置偏移一帧 | `LastDrawPosition` 在 Draw 才更新 | 先设 `DestScreen` 或接受滞后 |
| 粒子 alpha 异常 | `LifeTime=0`；`MinAlpha>MaxAlpha` | 设 `LifeTime>0`、钳范围 |
| 图片不画 | Raster 收到非 `TMRaster`；面积/裁剪 | 用 `TMRaster`/`TDETexture`；扩大 Dest |
| 图片在 Flush 前消失 | 纹理被提前释放 | 活到 Flush 后 |
| 滚动文本不显示 | `ReadyOK=False`；`Flush(Prepare=False)` | 先绑画布；用 `Flush(True)` |
| UI 点击不响应 | UI 未加入池/`Visibled=False`/`TapDown` 没返回 True | 子类实现命中并返回 True |

---

## 第 10 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `DrawPoint` 的线段长度 | `pt ± LineWidth/2` 的对角线 | 是否乘 `Scale`/是否半宽，未逐行确认 |
| `DrawRoundedRect` 的圆角分段数 | 四段圆弧+边 | 分段数/退化半径处理，未逐行确认 |
| `DrawBox(TV2Rect4)` 的线宽重复设置 | 每次 `DrawLine` 都 `SetLineWidth` | 是否合并为一条 `dctSetLineWidth`，未确认；命令数可能更多 |
| `FillBox(TV2Rect4)` 的 `PolygonArea` 符号 | 队列用 `>= Minimize_Metric` | 顺时针多边形面积为负时是否被丢，取决于 `PolygonArea` 实现；未确认 |
| `DrawText` 的 `FirstCharPos` | `Text[FirstCharPos+i]` | 空格/换行/跳过字符的索引偏移，未逐行确认 |
| `DrawTextInScene_L(pos)` 的尺寸 | `GetTextSize(Text, Size)` 未乘 Scale | 是否在别处补偿，未确认；按 bug 处理 |
| `DrawTextInScene_L(lb,le)` 的字号 | 传原始 `Size` | 是否故意不缩放，未确认；按不一致处理 |
| `TDrawEngine.DrawText` 的 `Seg_Info` 生命周期 | `TBigList` 由调用方创建 | 调用方是否负责释放，未逐行确认 |
| `PostScrollText` 多行顺序 | 递归拆行 | `stdLT/stdLB` 下行的先后顺序，未实测 |
| `TParticles.LastDrawPosition` 的首帧 | `DrawParticle` 才赋值 | 首帧粒子是否全部偏移到 0，未实测 |
| `TParticles` 的 `MaxParticle` 删除策略 | `Buffer.Next` | 是删头还是删尾，取决于 `TBigList.Next`；未确认 |
| `TEffect.Reset` 是否置空指针 | `disposeObject` | 是否把 `Particle/SequenceAnimation` 置 nil，未逐行确认；重复 Reset 可能 double-free |
| `TBullet_Pool` 的 `DoneDoFree` 条件 | 源码 | `MEngine.Active` 的语义未逐行确认 |
| `TDrawEngine_UIBase` 的加入池方式 | 没有公开 `AddUI` | UI 子类如何注册到 `FUI_Pool`，未在接口中找到；可能需要直接访问 protected 池 |

---

## 第 11 章 结语

DrawEngine 的上层绘制可以总结为三句话：

1. **形状是命令的组合**：轴对齐矩形是一条命令，任意四角矩形是四条线；圆角/多边形/平滑线都是业务层拆出来的。
2. **文本是“基础样式 + 段样式声明”**：`|...|` 不是包裹标签，是后续文字的样式声明；每段都从基础样式重置。
3. **动画/粒子/UI 都有“每帧必须画/推进”的生命周期**：序列动画未画会被回收，粒子未 `Progress` 不会生成，滚动文本未 `Prepare` 不会显示。

下一册《DrawEngine 平台与视频》讲 Raster/VCL/FMX 三个后端的具体实现、H264/Y4M 录制、PictureViewer/BoxListTool。
