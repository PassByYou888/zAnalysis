> **定位**：`Z.DrawEngine.pas` 是 Render 里最高层的“即时绘制门面 + 命令队列 + 后端接口”三合一单元。本册讲它的对象模型、坐标/颜色约定、命令队列与执行流程、纹理与生命周期。  
> **承诺**：读完本册，不需要打开 `Z.DrawEngine.pas` 的 8,000 多行，也能正确创建、配置、绘制、刷新一个 DrawEngine，并知道每个后端（Raster/VCL/FMX）在哪一层接管。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为编写时实际位置。

---

## 第 0 章 快速定位

### 0.1 它是什么

`TDrawEngine` 是一个 **立即模式（immediate-mode）的 2D 绘制门面**：

- 你调用 `DrawLine/DrawText/DrawPicture/...` 时，它**不立即画**，而是把参数写进 `TDrawQueue` 的命令链表。
- `Flush` 时把队列深拷贝到 `TDrawExecute`，再由 `TDrawExecute.Execute` 逐条调用 `TDrawEngineInterface` 的虚方法。
- 真正画像素的是后端：默认 `TDrawEngine_Raster`（软件光栅），或 VCL 的 `TDrawEngineInterface_VCL`（先画到内存再拷 Bitmap），或 FMX 的 `TDrawEngineInterface_FMX`（直接画到 Canvas）。
- 所有坐标先按 `Scale/Offset` 从“场景坐标”变换到“屏幕坐标”，再交给后端。

一句话：**DrawEngine = 命令记录器 + 坐标变换器 + 后端调度器，不是像素库。**

### 0.2 它不是

- 不是 `TMRaster` 的替代品：它不拥有像素缓冲区（默认 Raster 后端内部有一个 `TDETexture` 内存，但门面本身不直接暴露像素）。
- 不是 AGG：它不生成扫描线，也不做 AA；AA/线宽/旋转的实际质量由后端决定。Raster 后端把线段/矩形/椭圆/多边形委托给 `TMRaster`，后者可能再走 AGG。
- 不是线程安全的：`TDrawQueue`/`TDrawEngine`/后端 Canvas 都不是多线程可重入的；`TDrawExecute` 只解决“队列快照后交给另一线程执行”的同步问题，不提供并发写入保护。
- 不是 UI 框架：`TDrawEngine_UIBase` 只是很薄的点击/绘制回调，不是控件树。

### 0.3 五类对象的职责

```mermaid
flowchart LR
  APP[业务代码] -->|DrawLine/DrawText/...| Q[TDrawQueue 命令队列]
  Q -->|Flush/PickQueue 深拷贝| E[TDrawExecute 命令快照]
  E -->|Execute 逐条调用| I[TDrawEngineInterface 后端接口]
  I --> R[TDrawEngine_Raster 软件光栅]
  I --> V[TDrawEngineInterface_VCL 内存+Bitmap]
  I --> F[TDrawEngineInterface_FMX 直接 Canvas]
  R --> M[TDETexture / TSequenceMemoryRaster]
  M --> MR[TMRaster 像素缓冲]
```

| 对象 | 角色 | 生命周期 |
|---|---|---|
| `TDrawEngine` | 门面：状态、坐标、纹理库、UI/滚动/粒子/序列池 | 业务持有；`Create/Destroy` |
| `TDrawQueue` | 命令生产者：参数校验、裁剪、阴影捕获 | `TDrawEngine` 内部持有 |
| `TDrawCommand` | 单条命令 + payload | 队列分配，`TDrawExecute.Clear` 释放 |
| `TDrawExecute` | 命令快照 + 执行器 | `TDrawEngine` 内部持有，可跨线程 |
| `TDrawEngineInterface` | 后端抽象：全部 virtual 绘制/生命周期方法 | 外部或默认 `TDrawEngine_Raster` 持有 |
| `TDrawEngine_Raster` | 默认软件后端：内存纹理 + `TMRaster` | `TDrawEngine` 默认创建并拥有 |

---

## 第 1 章 类型、坐标与颜色

### 1.1 基础标量/向量/矩形

```pascal
TDEFloat = Double;          // 绘制层的通用浮点
TDEVec  = array[0..1] of TDEFloat;   // 二维点/向量
TDERect = array[0..1] of TDEVec;      // [左上, 右下]，轴对齐
```

- `TDERect[0]` 是左上角，`TDERect[1]` 是右下角；**不是** `x,y,w,h`。
- `RectWidth(r)=r[1,0]-r[0,0]`，`RectHeight(r)=r[1,1]-r[0,1]`；可以是负数，调用方要自己 `ForwardRect`。
- `DERect(x,y,radius)` 生成以 `(x,y)` 为中心、半径 `radius` 的正方形；`DERect(x1,y1,x2,y2)` 生成 `[x1,y1]-[x2,y2]`。
- `NULLVec/ZeroVec = (0,0)`；`NULLPoint` 是 `TPoint` 的零值。

### 1.2 `TDE4V`：带旋转的“轴对齐矩形 + 角度”

```pascal
TDE4V = record
  Left, Top, Right, Bottom, Angle: TDEFloat;
  function MakeRectV2: TDERect;   // [Left,Top]-[Right,Bottom]
  function BoundRect: TDERect;   // 旋转后的轴对齐包围盒
  function Centroid: TDEVec;     // 中心
  function Add(v: TDEVec): TDE4V;
  function Scale(f): TDE4V;
  ...
end;
```

- 它不是四个任意角点，而是“未旋转的矩形 + 绕中心旋转 `Angle` 弧度”。
- `Left/Top/Right/Bottom` 是**未旋转**的边界；`BoundRect` 才是旋转后的 AABB。
- `Class function Init(Width_, Height_, Ang)` 生成 `(0,0)-(Width,Height)` 的矩形；`Init(CenPos, Width_, Height_, Ang)` 生成以 `CenPos` 为中心的矩形。
- `Angle` 单位是**弧度**，不是度；正方向取决于后端坐标系（屏幕 y 向下时，正角通常顺时针视觉）。
- `TDE4V` 是值类型，可随意拷贝；没有堆分配。

### 1.3 `TDEColor`：0..1 的 RGBA 浮点

```pascal
TDEColor = array[0..3] of TDEFloat;  // [r, g, b, a]，全部 0..1
```

- **不是** `$AARRGGBB`，也**不是** `TRColor`；不要直接把 `$FF0000` 赋给它。
- `DEColor(r,g,b,a)` 直接逐项赋值；`DEColor(r,g,b)` 的 `a` 默认 1（不透明）。
- `DEColor(TRasterColor)` 会把 0..255 的 BGRA 转成 0..1；`DEColor2RasterColor` 反向，乘以 255 并四舍五入。
- `DEColorInv` 只反相 RGB，保留 alpha。
- `DEAlpha(C)` 返回 `C[3]`；所有队列命令先判 `DEAlpha > 0`，全透明直接丢弃。
- `PrepareColor(TAlphaColor, Opacity)` 是 FMX 专用：把 0..1 颜色转 `TAlphaColor` 并乘不透明度；与 `TDEColor` 不是同一空间。

常见错误：

```pascal
D.FillBox(r, DEColor($FF0000));       // ❌ $FF0000 被当成 r=16711680，远超 0..1
D.FillBox(r, DEColor(1, 0, 0, 1));    // ✅ 红色不透明
D.FillBox(r, DEColor(TRasterColor($FFFF0000))); // ✅ 若要用 32 位色值
```

### 1.4 文本段与查看选项

```pascal
TDSegmentionText = record
  Text: SystemString;
  Size: TDEFloat;
  COLOR, BK_COLOR: TDEColor;
  ID: Integer;
  BOX_COLOR: TDEColor;
  BOX_Line: TDEFloat;
end;
TDSegmentionLine = array of TDSegmentionText;
TDArraySegmentionText = array of TDSegmentionLine;  // [行][段]
```

- `TDArraySegmentionText` 是“行 × 段”的二维结构；一段可以有自己的字号/颜色/背景/框。
- `TDViewerOption = (voFPS, voEdge, voPictureState, voTextBox)`；`TDViewerOptions` 是集合。
- 默认 `ViewOptions = [voFPS, voEdge]`；`DrawPool` 创建的引擎默认 `[]`。
- `voTextBox` 会给每段文字画调试框；`voPictureState` 会在 Flush 时把所有纹理拼成一张“纹理状态”图；`voFPS`/`voEdge` 画 FPS 文本和屏幕边框。

### 1.5 纹理类型

```pascal
TDETexture = class(TSequenceMemoryRaster)
  Name: SystemString;
  procedure DrawUsage;                 // 更新 LastDrawUsage
  procedure ReleaseGPUMemory; virtual; // 默认空
  procedure Sync_Memory_To_GPU; virtual; // 默认空
  function StaticShadow: TDETexture; overload;
  function StaticShadow(SIGMA, KernelFactor): TDETexture; overload;
  property IsShadow: Boolean;
end;
```

- `TDETexture` 继承 `TSequenceMemoryRaster`，所以它既能当单图，也能当序列帧图集（`Width/Height/Total/Column`）。
- `StaticShadow` 生成一张“RGB=0、A=原图 A”的黑影纹理；可再做强斯模糊。**它不拥有原图**。
- `TDETexture_Pool` 按 `LastDrawUsage` 回收长时间未用的纹理 GPU 内存；`NoUsage` 会释放静态阴影。
- `DefaultTextureClass` 默认是 `TDETexture`；FMX 单元会把它替换成 `TDETexture_FMX`。

---

## 第 2 章 命令队列：`TDrawQueue`

### 2.1 队列里有什么

```pascal
TDrawCommandType = (
  dctSetSize, dctSetLineWidth, dctDotLine, dctLine, dctDrawRect, dctFillRect,
  dctDrawEllipse, dctFillEllipse, dctPolygon, dctDrawText, dctDrawPicture,
  dctUserCustom, dctFlush
);
```

- 每条命令是 `PDrawCommand`，`Data` 指向一个 typed record（`TDrawCommandParam_PT_Color` 等）。
- 队列只记录**已经过裁剪/面积阈值/alpha 阈值**的命令；被丢弃的命令不会出现在 `CommandCounter`。
- `dctFlush` 是哨兵命令：`TDrawQueue.Flush` 只是往队列追加它，真正的刷新由 `TDrawEngine.Flush` 处理。

### 2.2 参数校验与裁剪（关键行为）

| 命令 | 入队条件 | 后果 |
|---|---|---|
| `DrawLine` | `alpha>0` 且 `distance >= Minimize_Metric` | 短线（默认 <1px）被丢 |
| `DrawDotLine` | 同上 | 与 `DrawLine` 同样的距离阈值 |
| `DrawRect/FillRect` | `alpha>0` 且 `RectArea(r) >= Minimize_Metric` | 零宽/零高被丢 |
| `DrawEllipse/FillEllipse` | `alpha>0` 且包围盒面积 >= 阈值 | 极小椭圆被丢 |
| `FillPolygon` | `alpha>0` 且 `PolygonArea >= 阈值` | 退化/近零面积多边形被丢 |
| `DrawText` | 非空、`alpha>0`、`Size >= 阈值`、**且 `Size > 5`**、矩形与屏幕相交 | 小字（≤5px）永不入队 |
| `DrawPicture` | `alpha>0`、`Dest` 面积 >= 阈值、`Dest.BoundRect` 与屏幕相交 | 旋转后完全出屏的图被丢 |

注意两点：

1. **文本相交测试用的是未旋转的 `r`**，不是旋转后的 `BoundRect`。旋转文本如果未旋转框在屏幕外、旋转后进入屏幕，会被误丢。
2. **`Minimize_Metric` 默认 1.0**；它不是“最小线宽”，而是“最小距离/面积/字号”的统一阈值。

### 2.3 命令 payload 与所有权

| 命令 | payload 字段 | 所有权 |
|---|---|---|
| `dctLine/dctDotLine` | `pt1,pt2,COLOR` | 值拷贝 |
| `dctDrawRect/dctFillRect` | `r,Angle,COLOR` | 值拷贝 |
| `dctDrawEllipse/dctFillEllipse` | `pt/radius` 或 `r,COLOR` | 值拷贝 |
| `dctPolygon` | `PolygonBuff: TArrayVec2` | **深拷贝动态数组**，命令释放时 `SetLength=0` |
| `dctDrawText` | `Text,SystemString`、`Size,r,COLOR,center,RotateVec,Angle`、`bak_r,bak_color` | 字符串引用计数；命令释放时置空 |
| `dctDrawPicture` | `t: TCore_Object`（弱引用）、`Sour,Dest,Alpha`、`bak_t,bak_dest,bak_alpha` | **不拥有 `t`**；调用方必须保证纹理活到 Flush |
| `dctUserCustom` | 回调、UserData、UserObject | 不拥有 UserObject |

`TDrawCommand.CopyTo` 是阴影复制用的深拷贝；它有一个已确认缺陷：

```pascal
// 源码：dctPolygon 分支
Dst.PolygonBuff := Src.PolygonBuff;   // 直接赋值动态数组（共享引用）
for i := 0 to High(Dst.PolygonBuff) do
  Dst.PolygonBuff[i] := Src.PolygonBuff[i];
```

`Dst.PolygonBuff` 在 `new(Dst)` 后是 `nil`，`High(nil)= -1`，循环不执行；结果 `Dst` 与 `Src` 共享同一个动态数组。随后 `Clear` 会把两边的引用都置空，`Src` 的数组也被释放/置空。**阴影捕获期间如果有 `FillPolygon`，复制出的命令多边形数据会丢失/共享。** 规避：阴影捕获只包文字/图片；不要在 `BeginCaptureShadow` 与 `EndCaptureShadow` 之间调 `FillPolygon`。

### 2.4 阴影捕获

```pascal
Q.BeginCaptureShadow(OffsetVec, Alpha);
Q.BeginCaptureShadow(OffsetVec, Alpha, SIGMA, KernelFactor);
Q.EndCaptureShadow;
```

源码行为：

- `BeginCaptureShadow` 先 `EndCaptureShadow`（关闭上一次），记录当前 `CommandList.Count` 为 `FStartDrawShadowIndex`，保存偏移/alpha/sigma。
- 捕获期间：
  - **文字**：命令的 `r` 加上屏幕偏移，`COLOR` 变黑、alpha 乘阴影 alpha；`bak_r/bak_color` 保存原值。
  - **图片**：如果是 `TDETexture` 且不是 shadow 纹理，替换为 `StaticShadow(SIGMA, KernelFactor)`，`Dest` 加偏移，`Alpha` 乘阴影 alpha；`bak_t/bak_dest/bak_alpha` 保存原值。
  - **线/矩形/椭圆/多边形**：不生成阴影版本，`EndCaptureShadow` 会把它们从阴影区间移到队列尾部（正常绘制）。
- `EndCaptureShadow` 遍历 `[FStartDrawShadowIndex, Count)`：
  - 对图片：把 `t/Dest/Alpha` 恢复为 `bak_*`，**追加一条正常图片命令**；原命令保留为阴影版本。
  - 对文字：用 `bak_r/bak_color` 复制一条正常文字命令追加；原命令保留为阴影版本。
  - 其它命令：追加到“正常命令”列表，并从原位置删除。
- 最终顺序：**阴影命令在前，正常命令在后**；所以先画影子，再画本体。

限制：

- 只支持文字/图片阴影；形状没有阴影。
- 图片阴影依赖 `TDETexture.StaticShadow`；非 `TDETexture` 的 `TBitmap`/`TCanvas` 纹理不会生成阴影。
- `TDETexture.StaticShadow` 在 `FIsShadow=True` 时本应返回 `Self`，但函数末尾无条件 `Result := FStaticShadow`，而 shadow 纹理的 `FStaticShadow` 通常为 `nil`，所以**对 shadow 纹理再取 `StaticShadow` 返回 nil**。队列已用 `not FIsShadow` 规避，但业务代码不要直接对 shadow 纹理调它。
- 阴影纹理是**全黑 RGB + 原 alpha**；如果原图是预乘 alpha，阴影可能偏暗/偏亮，需要实测。

### 2.5 队列的 `Clear/Assign/Flush`

- `Clear(ForceFree)` 释放所有命令 payload；`ForceFree=False` 可能只清列表不释放（具体看实现，未逐行确认）。
- `Assign(Source)` 是深拷贝整个队列（用于 `TDrawExecute.PickQueue` 的底层）。
- `Flush` 只追加 `dctFlush` 哨兵；它不执行任何绘制。
- 队列不是线程安全的；所有 `Draw*` 调用必须发生在同一线程，或由外部串行化。

---

## 第 3 章 执行器：`TDrawExecute`

### 3.1 `PickQueue` 与 `Clear`

```pascal
procedure PickQueue(Queue: TDrawQueue);   // 深拷贝命令到 Command_Buffer
procedure Clear;                          // 释放所有命令 payload
procedure Execute(Draw: TDrawEngineInterface);
```

- `PickQueue` 后，`TDrawQueue` 可以继续被业务线程写入；`TDrawExecute` 持有独立副本。这是“渲染线程/UI 线程”分离的基础。
- `Command_Buffer` 是 `array of PDrawCommand`；`Clear` 逐条释放 payload 和命令本身。
- `TDrawExecute` 不拥有 `Draw` 接口；`Execute` 只是调用它的方法。

### 3.2 `Execute` 的固定顺序

```pascal
Draw.ResetState;
Draw.BeginDraw;
for each cmd in Command_Buffer do
  case cmd.t of
    dctSetSize:       Draw.SetSize(cmd.r);
    dctSetLineWidth:  Draw.SetLineWidth(cmd.w);
    dctDotLine:       Draw.DrawDotLine(...);
    dctLine:          Draw.DrawLine(...);
    dctDrawRect:      Draw.DrawRect(...);
    dctFillRect:      Draw.FillRect(...);
    dctDrawEllipse:   Draw.DrawEllipse(...);
    dctFillEllipse:   Draw.FillEllipse(...);
    dctPolygon:       Draw.FillPolygon(...);
    dctDrawText:      Draw.DrawText(...);
    dctDrawPicture:   Draw.DrawPicture(...);
    dctUserCustom:    cmd.OnDraw(Owner, Draw, UserData, UserObject);
    dctFlush:         Draw.Flush;
  end;
Draw.Flush;
Draw.EndDraw;
```

要点：

- `ResetState` 在每个快照开始时调用一次；后端在这里恢复默认线宽/画笔/裁剪。
- `BeginDraw/EndDraw` 成对；VCL 后端是空实现，FMX 后端是 `BeginScene/SaveState` 与 `RestoreState/EndScene`。
- `dctFlush` 会在中途调用 `Draw.Flush`；`TDrawQueue.Flush` 通常由业务在 `DrawEngine.Flush` 前调用，但直接在队列里插 `Flush` 也可以。
- 如果某条命令抛异常，`Execute` 没有 `try...finally` 包住整个循环；异常会冒到 `TDrawEngine.Flush` 的 `except`，导致 `EndDraw` 不执行、`Command_Buffer` 不 `Clear`。

### 3.3 `TDrawEngine.Flush` 的真实流程

```pascal
FDrawCommand.BuildTextureOutputState(FPictureFlushInfo); // 收集本帧图片
if Prepare then PrepareFlush(Seg_Info);                  // FPS/滚动/UI/边框/纹理状态图
if FDrawInterface <> nil then
  begin
    FDrawExecute.Clear;
    FDrawExecute.PickQueue(FDrawCommand);
    FDrawExecute.Execute(FDrawInterface);
    FDrawExecute.Clear;
  end
else
  ClearFlush;
```

- `Flush` 整个函数被 `try...except end` 包住；**任何异常都被静默吞掉**。
- 如果异常发生在 `Execute` 中途，`FDrawExecute.Clear` 不会执行：命令 payload 泄漏，后端可能停在 `BeginDraw` 状态（FMX 的 `BeginScene` 没配对的 `EndScene`）。
- `FDrawCommand` 在 `PickQueue` 时被清空；下一帧从空队列开始。`FDrawCommand` 的 `Clear` 是否释放原 payload 取决于 `PickQueue` 实现，通常是“转移所有权”，不要重复释放。
- `Prepare=False` 可以跳过 FPS/滚动/UI/边框/纹理状态图，只画业务命令；适合离屏渲染/导出。

### 3.4 `BuildTextureOutputState`

- 在 `PrepareFlush` 之前遍历队列里的 `dctDrawPicture`，把 `Source is TMRaster` 的纹理收集到 `FPictureFlushInfo`。
- `PrepareTextureOutputState` 用 `TRectPacking` 把这些纹理拼到 `FTextureOutputStateBox`，逐张画出来并标注名字。
- 因为它在 `PrepareFlush` 之前执行，**FPS/滚动/UI 里画的图片不会进入这张状态图**。
- `PictureFlushInfo` 是公开属性；可用于调试“这一帧用了哪些纹理”。

---

## 第 4 章 门面：`TDrawEngine`

### 4.1 构造默认值

```pascal
constructor TDrawEngine.Create;
```

| 字段/属性 | 默认值 |
|---|---|
| `FRasterization` | `TDrawEngine_Raster.Create`，`FEngine=Self`，`FFreeEngine=False` |
| `FDrawInterface` | `FRasterization` |
| `FDrawCommand/FDrawExecute` | 各自 `Create(Self)` |
| `Minimize_Metric` | 1.0 |
| `Scale` | 1.0 |
| `Offset` | (0,0) |
| `FWidth/FHeight` | 0/0 |
| `ViewOptions` | `[voFPS, voEdge]` |
| `Scroll_Text_Direction` | `stdLB` |
| `Scroll_Text_Offset` | (5,5) |
| `MaxScrollText` | 100 |
| `TextSizeCache` | `TText_Size_Cache_Pool.Create(2000, Vec2(0,0))` |
| `FPS_Info_Offset` | (5,5) |
| `FPSFontSize` | 12 |
| `FPSFontColor` | 白 |
| `ScreenFrameColor` | (0.5,0.2,0.2,0.5) |
| `ScreenFrameSize` | 1 |
| `TextureLibrary` | `THashObjectList.Create(True)`（拥有纹理） |
| `DefaultTexture` | 2×2 黑色不透明 |
| `PictureFlushInfo` | 空数组 |
| `TextureOutputStateBox` | (0,0)-(100,100) |

`TDrawEngine` 的构造函数**不分配画布像素**；`Width/Height` 为 0，必须 `SetDrawBounds` 或 `SetSize` 才能画。

### 4.2 三种“设置尺寸”的区别（最容易混）

```pascal
procedure SetSize;                       // 从后端读 CurrentScreenSize
procedure SetSize(w,h);                  // 只写 FWidth/FHeight
procedure SetSize(siz: TDEVec);          // 只写 FWidth/FHeight
procedure SetSize(raster: TMRaster);     // 只写 FWidth/FHeight
procedure SetDrawBounds(w,h);            // 写 FWidth/FHeight + 入队 dctSetSize
procedure SetDrawBounds(siz/r/TRectf);
procedure SetSizeAndOffset(r: TDERect);  // 写 FWidth/FHeight/Offset，不入队
```

- `SetSize(w,h)` **不会**通知后端，也不会分配内存；它只改门面的逻辑尺寸。
- `SetDrawBounds(w,h)` 会 `FDrawCommand.SetSize(DERect(0,0,w,h))`；下一次 `Flush` 时后端才真正 `SetSize`。
- `SetSizeAndOffset(r)` 把 `FWidth/FHeight` 设为 `r` 的宽高、`Offset` 设为 `r[0]`；常用于把引擎映射到屏幕上的一个子矩形，但不会重置 `Scale`。
- `TDrawEngine_Raster.SetSize` 在内存未映射时 `Memory.SetSize`；如果 `SetWorkMemory` 已映射外部 raster，则**不重新分配**。
- `TDrawEngineInterface_VCL` 继承 `TDrawEngine_Raster`，所以 `SetDrawBounds` 先改内存纹理，`Flush` 再拷到 `BindBitmap`。
- `TDrawEngineInterface_FMX.SetSize(r)` 只做 `IntersectClipRect`，不改变 `FCurrSiz`；`FCurrSiz` 由 `SetSurface` 设置。

### 4.3 场景坐标 ↔ 屏幕坐标

```pascal
Screen = Scene * Scale + Offset;
Scene  = (Screen - Offset) / Scale;
```

- 只有**统一缩放 + 平移**，没有旋转/斜切；旋转由每条命令自己的 `Angle` 参数完成。
- `Scale` 可以为负（镜像），但 `SceneWidth=Width/Scale` 会变负；调用方自己处理。
- `ScreenRect = (0,0)-(Width,Height)`；`ScreenRectV2` 同名，返回 `TDERect`。
- `ScreenV2Rect4` 返回 `TV2Rect4.Init(Width,Height)`，即 `(0,0)-(Width,Height)` 的旋转矩形。
- `SceneWidth/SceneHeight = Width/Scale, Height/Scale`；`Scene_Size_Vec` 同。
- `ScreenRectToScene = [ScreenToScene(0,0), ScreenToScene(Width,Height)]`；`ScreenCentreToScene` 是屏幕中心的场景坐标。
- `SceneToScreen(TV2Rect4)` 逐角变换；`SceneToScreen(TDE4V)` 只变换 `MakeRectV2` 并保留 `Angle`——旋转矩形的角点不会逐点变换，因为 `TDE4V` 只是“轴对齐框+角度”。

### 4.4 相机

| API | 行为 |
|---|---|
| `CameraR` | `GetCameraR = ScreenRectToScene`；`SetCameraR` 用 `RectFit(ScreenRect, Value, True)` 适配屏幕比例，再算 `Scale/Offset` |
| `Camera_Centre` | 读写场景中心；`Set` 保持当前 `CameraR` 尺寸 |
| `Camera_LeftTop` | 读写场景左上角；`Set` 保持尺寸 |
| `Camera_RightBottom` | 读写场景右下角；`Set` 保持尺寸 |
| `ScaleCamera(f)` | 以当前场景中心为锚，把相机尺寸除以 `f`，再 `SetCameraR` |
| `ScaleCameraFromWheelDelta(d)` | `d>0` 放大 1.1，否则缩小 0.9 |
| `ResetCamera` | `Scale=1, Offset=0` |

要点：

- `SetCameraR` 会改变 `Scale` 和 `Offset`，但**不会**改变 `Width/Height`。
- `CameraR` 是“屏幕能看到的场景矩形”；它的宽高比会被 `RectFit` 强制匹配屏幕，所以直接设一个非等比的 `CameraR` 会被调整。
- `ScaleCamera(f)` 的 `f>1` 是放大（相机变小），`f<1` 是缩小。
- `Scale` 是公开字段，业务可以直接改；改完 `CameraR` 会跟着变。

### 4.5 文本尺寸缓存

```pascal
function GetTextSize(const t: SystemString; Size: TDEFloat): TDEVec;
function GetTextSize(const buff: TDArraySegmentionText): TDEVec;
procedure ClearTextCache;
```

- `GetTextSize(string, Size)` 用 `TText_Size_Cache_Pool`，键是 `Size + Text`；**不包含字体名/字体样式/后端**。
- 缓存上限 2000 条；超过后 `Queue_Pool.Next` 淘汰最旧条目。
- 同一文本换字体后，缓存仍返回旧尺寸；必须 `ClearTextCache`。
- `GetTextSize(buff)` 对每一行求 `GetTextSize`，宽度取最大行宽，高度为各行高度之和（**没有行间距**）。
- `GetTextSize` 只查缓存/后端 `GetTextSize`，不触发绘制；后端未 `ReadyOK` 时可能返回 0。

### 4.6 `Progress`、FPS 与滚动文本

```pascal
procedure Progress(deltaTime: Double);   // 手动推进
function Progress(): Double;             // 走内部 Cadencer
```

`Progress(deltaTime)` 做：

1. `FSequence_Animation_Pool` 中每个动画 `Progress(deltaTime)`，并把 `Last_Draw_Is_Used := False`。
2. 每个 `TParticles` `Progress(deltaTime)`。
3. 滚动文本池 `Progress(deltaTime)`，移除超时项。
4. `FPostProgress.Progress(deltaTime)`。
5. 记录 `FLastDeltaTime/FLastNewTime`。

`Flush` 的 `PrepareFlush` 会：

- 调 `DoFlush`（默认空；子类可覆盖）。
- 生成 `Last_Draw_Info`（分辨率/FPS/命令数）。
- 画滚动文本（四个方向：左上/右上/右下/左下）。
- 画 UI（`FUI_Pool` 中 `Visibled` 的 `DoDraw`）。
- `voEdge` 画屏幕边框。
- `voFPS` 画 FPS 文本。
- 每 1000ms 更新 `FrameCounterOfPerSec/CommandCounterOfPerSec`。
- 回收本帧未被绘制的序列动画（`Last_Draw_Is_Used=False` 的直接移除）。
- `voPictureState` 调 `PrepareTextureOutputState`。

**关键**：序列动画只有在“本帧被 `DrawSequenceTexture` 画过”时才会保留；`Progress` 把它标为未使用，`Flush` 时未使用就被回收。业务必须每帧都画，不能“先创建、隔几帧再画”。

### 4.7 纹理库

```pascal
function GetTexture(TextureName): TDETexture;
function GetTextureName(t): SystemString;
class function NewTexture: TDETexture;
property TextureLibrary: THashObjectList;
property OnGetTexture: TGetTexture;
property DefaultTexture: TDETexture;
```

- `GetTexture` 先查 `TextureLibrary`；没有则调 `OnGetTexture` 回调；回调返回非 nil 就加入库并设 `Name`。
- 仍没有则 `PostScrollText` 警告“no exists Texture”，返回 nil。
- `TextureLibrary` 拥有纹理（`Create(True)`）；业务不要重复释放已加入库的纹理。
- `GetTextureName` 对 `TDETexture` 返回 `Name`，其它对象用 `TextureLibrary.GetObjAsName` 反查；未登记返回空串。
- `DefaultTexture` 是 2×2 黑色不透明；粒子/默认图片用它。

### 4.8 用户数据

| 属性 | 类型 | 用途 |
|---|---|---|
| `UserData` | `Pointer` | 裸指针，不管理生命周期 |
| `UserValue` | `Variant` | 任意值 |
| `UserVariants` | `THashVariantList` | 懒创建，引擎拥有 |
| `UserObjects` | `THashObjectList` | 懒创建，不自动释放值？ |
| `UserAutoFreeObjects` | `THashObjectList` | 懒创建，自动释放值 |

`UserObjects`/`UserAutoFreeObjects` 的创建标志在源码中不同（一个 `Create` 可能 `False`，一个 `True`）；使用前查构造参数，或只把它当弱引用字典。`Destroy` 会释放这些列表。

### 4.9 `TDrawEngine` 析构

`Destroy` 依次释放：

1. `ClearScrollText/ClearUI`
2. `FDrawCommand/FDrawExecute`
3. 滚动文本池/UI 池/文本尺寸缓存
4. 序列动画池
5. `ClearParticles` + 粒子池
6. `TextureLibrary`（拥有纹理）
7. `DefaultTexture`
8. `FCadencerEng/FPostProgress`
9. `FRasterization`（默认后端）
10. `UserObjects/UserAutoFreeObjects`

它**不释放**外部 `DrawInterface`（如果通过 `DrawInterface` 设了别的后端）；外部后端由调用方自己释放。`TDrawEngine_Raster` 的 `FFreeEngine=False` 表示它不拥有门面，避免循环释放。

---

## 第 5 章 后端接口：`TDrawEngineInterface`

### 5.1 接口契约

```pascal
TDrawEngineInterface = class(TCore_Object_Intermediate)
  procedure SetSize(r: TDERect); virtual;
  procedure SetLineWidth(w: TDEFloat); virtual;
  procedure DrawDotLine(pt1, pt2; COLOR); virtual;
  procedure DrawLine(pt1, pt2; COLOR); virtual;
  procedure DrawRect(r; Angle; COLOR); virtual;
  procedure FillRect(r; Angle; COLOR); virtual;
  procedure DrawEllipse(r; COLOR); virtual;
  procedure FillEllipse(r; COLOR); virtual;
  procedure FillPolygon(PolygonBuff; COLOR); virtual;
  procedure DrawText(Shadow; Text; Size; r; COLOR; center; RotateVec; Angle); virtual;
  procedure DrawPicture(Shadow; t; Sour, Dest; Alpha); virtual;
  procedure Flush; virtual;
  procedure ResetState; virtual;
  procedure BeginDraw; virtual;
  procedure EndDraw; virtual;
  function CurrentScreenSize: TDEVec; virtual;
  function GetTextSize(Text; Size): TDEVec; virtual;
  function ReadyOK: Boolean; virtual;
end;
```

- 所有方法默认是**空实现**；基类不会画任何东西。自定义后端必须逐个 override 需要的方法。
- `Shadow` 只是“这条命令是阴影版本”的标志；后端可以选择忽略（Raster 用它跳过文本坐标记录）。
- `Sour/Dest` 是 `TDE4V`（轴对齐框+角度），不是任意四角；后端负责旋转。
- `ReadyOK` 必须真实反映“画布/内存已就绪”；`TDrawEngine.ReadyOK` 直接转发。
- `CurrentScreenSize` 是后端自己的画布尺寸；`TDrawEngine.SetSize`（无参）依赖它。

### 5.2 四个后端的分工

| 后端 | 基类 | 绘制目标 | 关键差异 |
|---|---|---|---|
| `TDrawEngine_Raster` | `TDrawEngineInterface` | 内部 `TDETexture` 内存 | 默认；所有图元委托 `TMRaster`；可 `SetWorkMemory` 映射外部 raster |
| `TDrawEngineInterface_VCL` | `TDrawEngine_Raster` | 先画内存，`Flush` 拷 `TBitmap` | 只重写 `Flush`；24 位转换有越界 bug（见 03 篇） |
| `TDrawEngineInterface_FMX` | `TDrawEngineInterface` | 直接 `FMX.TCanvas` | 用 Canvas 画笔/矩阵；移动端纹理分支有坐标 bug（见 03 篇） |
| `TDrawEngineInterface_FMX`（SlowFMX） | `TDrawEngineInterface` | 直接 `FMX.TCanvas` | 与 FMX 同名类但桌面专用、无移动 GPU 分支；不能与 FMX 单元同时使用 |

`TDrawEngine_Raster` 是默认后端；`TDrawEngine.Create` 内部 `FRasterization := TDrawEngine_Raster.Create`，`FDrawInterface := FRasterization`。所以“什么都不设”时就是软件光栅。

### 5.3 设置后端的两种方式

```pascal
// 1) 直接替换接口（不拥有外部对象）
D.DrawInterface := MyInterface;

// 2) 用 VCL/FMX 的 SetSurfaceAndGetDrawPool
D := VCLIntf.SetSurfaceAndGetDrawPool(Bitmap.Canvas, Bitmap);
// 或
D := FMXIntf.SetSurfaceAndGetDrawPool(Form.Canvas, Form);
```

- `DrawInterface := nil` 会回退到 `FRasterization`（`SetDrawInterface` 里 `if Value=nil then FDrawInterface := FRasterization`）。
- `DrawInterface` 的 setter **不调用 `SetSize`**；设置后要自己 `SetDrawBounds` 或 `SetSize`。
- `DrawPool` 内部如果发现已有引擎的 `FDrawInterface <> Draw`，会直接 `FDrawInterface := Draw`（绕过 setter 的 nil 回退）；如果 `Draw=nil`，之后 `SetSize` 可能不执行，绘制时可能 AV。

---

## 第 6 章 引擎池与全局对象

### 6.1 `TDrawEnginePool`

```pascal
function DrawPool(Bind_Obj: TCore_Object; Draw: TDrawEngineInterface): TDrawEngine;
function DrawPool(Bind_Obj: TCore_Object): TDrawEngine;
function DrawPool(): TDrawEnginePool;
```

- 全局 `EnginePool` 在单元 initialization 创建；`DrawPool(Bind_Obj)` 按 `Bind_Obj` 查找/创建引擎。
- 找到已有引擎：更新 `LastActivted`；如果传了 `Draw` 且不同，替换 `FDrawInterface`；`SetSize`；移到队首。
- 新建引擎：`FDrawEngineClass.Create`；设置接口；`ViewOptions := []`（**没有 FPS/边框**）；绑定对象；`SetSize`。
- 不带 `Draw` 的重载新建引擎时**不设置接口**（用默认 Raster），也**不调用 `SetSize`**；调用方要自己设尺寸。
- `Progress(deltaTime)` 先 `ClearActivtedTimeOut(60*1000)` 回收 60 秒未用的引擎，再逐个 `Progress`。
- `Clear` 清空所有引擎；`ClearActivtedTimeOut` 只回收超时项。
- `GetEng` 整个函数持有 `FCritical__` 锁；`Progress` 也在锁内调用每个引擎的 `Progress`。如果引擎 `Progress` 里再调 `DrawPool`，可能重入死锁（`TCritical` 是否可重入未确认）。

### 6.2 全局变量

| 变量 | 作用 |
|---|---|
| `EnginePool` | 全局引擎池 |
| `TexturePool` | 全局纹理池（`TDETexture_Pool`） |
| `FontPool` | 全局字体光栅池（`TFontRasterPool`） |
| `Null_Segmention_Text` | 空文本段缓存 |
| `Segmention_Text_Cache_Pool` | 文本段解析缓存（`$FFFF` 容量） |
| `DefaultTextureClass` | 纹理类，默认 `TDETexture`；FMX 替换 |
| `Draw_Engine_Auto_Hook_Check_Thread` | 为 True 时，线程同步钩子里自动 `DrawPool().Progress` |

`TDrawEngine` 单元初始化创建 `EnginePool/TexturePool/FontPool/Segmention_Text_Cache_Pool`；finalization 逐个释放并置 nil。不要在 finalization 之后再用这些全局对象。

---

## 第 7 章 完整使用范式

### 7.1 最小可用：默认 Raster 后端

```pascal
var
  D: TDrawEngine;
begin
  D := TDrawEngine.Create;
  try
    D.ViewOptions := [];                 // 不要 FPS/边框
    D.SetDrawBounds(800, 600);           // 入队 SetSize，下一次 Flush 分配内存
    D.FillBox(D.ScreenRect, DEColor(0.1, 0.1, 0.1, 1));
    D.DrawLine(DEVec(10, 10), DEVec(200, 200), DEColor(1, 0, 0, 1), 2);
    D.DrawText('Hello', 24, D.ScreenRect, DEColor(1, 1, 1, 1), True);
    D.Flush;
    D.Rasterization.Memory.SaveToFile('out.png'); // 软件后端的内存纹理
  finally
    D.Free;
  end;
end;
```

注意：

- `ClearAll` 不是 `TDrawEngine` 的方法；`TDrawEngine` 没有 `ClearAll`。清屏用 `FillBox(ScreenRect, Color)`。
- `FillBox` 默认颜色是**黑**；`FillBox()` 等价 `FillBox(ScreenRect, DEColor(0,0,0))`。
- `TDrawEngine_Raster.Memory` 是 `TDETexture`，可直接 `SaveToFile`；但 `Flush` 后内存才是最终结果。
- `D.SetDrawBounds` 只是入队；第一次 `Flush` 时 `TDrawEngine_Raster.SetSize` 才 `Memory.SetSize`。所以不要在 `Flush` 前访问 `Memory.Bits` 并假设已分配。

### 7.2 绑定外部 raster（零拷贝）

```pascal
var
  R: TMRaster;
  D: TDrawEngine;
begin
  R := NewRaster();
  R.SetSize(800, 600, RColorF(0, 0, 0, 1));
  D := TDrawEngine.Create;
  D.Rasterization.SetWorkMemory(R);   // 让默认后端直接画到 R
  D.SetDrawBounds(800, 600);          // 入队 SetSize；因 IsMemoryMap，不会重新分配
  D.FillBox(D.ScreenRect, DEColor(1, 1, 1, 1));
  D.Flush;
  // R 现在就是结果；D 不拥有 R
end;
```

- `SetWorkMemory(m)` 调 `TDETexture.SetWorkMemory(m)`，内部 `IsMemoryMap=True`；`TDrawEngine_Raster.SetSize` 检测到已映射就跳过 `Memory.SetSize`。
- `SetWorkMemory` 后 `TDrawEngine_Raster` 的 `Width/Height` 会同步为 `m.Size2D`；但门面的 `FWidth/FHeight` 仍要 `SetDrawBounds` 或 `SetSize` 设置。
- `TDrawEngine` 析构不会释放 `m`；`m` 的生命周期由调用方管理。

### 7.3 绑定 VCL Bitmap

```pascal
var
  Intf: TDrawEngineInterface_VCL;
  D: TDrawEngine;
begin
  Intf := TDrawEngineInterface_VCL.Create;
  Intf.BindBitmap.PixelFormat := pf32bit;
  Intf.BindBitmap.SetSize(800, 600);
  D := TDrawEngine.Create;
  D.DrawInterface := Intf;            // 外部接口，D 不释放 Intf
  D.SetDrawBounds(800, 600);
  D.FillBox(D.ScreenRect, DEColor(1, 1, 1, 1));
  D.Flush;                            // 内存 -> Intf.BindBitmap
  // 用 Intf.BindBitmap.Canvas 或赋值给 Image
  Intf.BindBitmap.SaveToFile('out.bmp');
  D.Free;
  Intf.Free;                          // 释放 BindBitmap
end;
```

- `TDrawEngineInterface_VCL` 继承 `TDrawEngine_Raster`，所以绘制仍先到内存；`Flush` 才 `MemoryBitmapToBitmap`。
- `BindBitmap` 是公开字段，**由接口拥有**：`Create` 时创建，`Destroy` 时 `DisposeObject`。不要把一个外部 `TBitmap` 赋给它再自己释放（double-free）；直接用接口自带的 `Intf.BindBitmap`。
- `MemoryBitmapToBitmap` 会临时关闭 `OnChange/OnProgress`，设 `pf32bit`，逐行 `CopyPtr`；它假设 `TBitmap.ScanLine` 是 4 字节 BGRA。VCL 的 `pf32bit` 是否保留 alpha 取决于 `AlphaFormat`，屏幕显示可能忽略 alpha。

### 7.4 绑定 FMX Canvas

```pascal
var
  Intf: TDrawEngineInterface_FMX;
  D: TDrawEngine;
begin
  Intf := TDrawEngineInterface_FMX.Create;
  Intf.SetSurface(Form.Canvas, Form);       // 设置 Canvas + 尺寸
  D := TDrawEngine.Create;
  D.DrawInterface := Intf;
  D.SetDrawBounds(Intf.ScreenSize[0], Intf.ScreenSize[1]);
  D.FillBox(D.ScreenRect, DEColor(1, 1, 1, 1));
  D.Flush;
  D.Free;
  Intf.Free;
end;
```

- FMX 后端**不经过内存**；所有图元直接画到 `FCanvas`。
- `SetSurface` 根据 `OwnerCtrl` 的类型设置 `FCurrSiz`：`TForm` 用 `ClientWidth/ClientHeight`，`TBitmap` 用 `Bitmap.Width/Height`，`TControl` 用 `Width/Height` + `AbsoluteScale`。
- `SetSize(r)` 只 `IntersectClipRect`，不改变 `FCurrSiz`；如果 Canvas 尺寸变了，要重新 `SetSurface`。
- 必须 `BeginDraw/EndDraw`（`Execute` 自动做）；单独调绘制方法不会 `BeginScene`。

---

## 第 8 章 反例集

### ❌ 只 `SetSize` 不 `SetDrawBounds`

```pascal
D.SetSize(800, 600);
D.FillBox(D.ScreenRect, ...);
D.Flush;   // 默认 Raster 后端仍可能是 0×0，或沿用旧尺寸
```

`SetSize` 只写门面字段，不入队 `dctSetSize`。软件后端要 `SetDrawBounds` 才会 `Memory.SetSize`。

### ❌ 在 `Flush` 前读 `Rasterization.Memory.Bits`

第一次 `SetDrawBounds` 只是入队；`Memory` 还没 `SetSize`。`Bits` 触发 `ReadyBits`，可能分配 0×0 或旧尺寸。应先 `Flush` 一次，或直接 `Memory.SetSize`。

### ❌ 把 `TDEColor` 当 32 位色

`DEColor($FF0000)` 是 `r=16711680`，不是红色。用 `DEColor(1,0,0,1)` 或 `DEColor(TRasterColor(...))`。

### ❌ 让纹理在 `Flush` 前释放

`dctDrawPicture` 只弱引用 `t`。如果 `DrawPicture` 后立刻 `Free` 纹理，`Flush` 时后端读到悬空指针。纹理必须活到 `Flush` 完成。

### ❌ 在阴影捕获区间画多边形

`TDrawCommand.CopyTo` 的 `dctPolygon` 分支没有给 `Dst.PolygonBuff` 分配长度，复制出的命令多边形为空/共享。阴影捕获只包文字/图片；形状放到捕获区间外。

### ❌ 依赖 `StaticShadow` 给 shadow 纹理再生成影子

`TDETexture.StaticShadow` 在 `FIsShadow=True` 时末尾仍 `Result := FStaticShadow`，通常返回 nil。不要对 `IsShadow` 纹理调它。

### ❌ 以为 `TDrawEngineInterface` 基类会画

基类所有方法空实现；自定义后端不 override 就什么都不发生。`ReadyOK` 也默认 False，`TDrawEngine.SetSize` 会跳过。

### ❌ 在 `Progress` 里创建序列动画但本帧不画

`Progress` 把动画标为 `Last_Draw_Is_Used=False`；`Flush` 回收未使用动画。必须每帧 `DrawSequenceTexture`。

### ⚠️ `GetTextSize` 换字体后不刷新

缓存键只有 `Size+Text`；换字体/样式/后端后仍返回旧值。换字体前后调 `ClearTextCache`。

### ⚠️ `SetCameraR` 期望保持任意宽高比

`SetCameraR` 用 `RectFit` 强制匹配屏幕宽高比；传入非等比矩形会被调整。要精确控制请直接改 `Scale/Offset`。

### ⚠️ `TDrawEngine.Flush` 吞异常

任何绘制异常都被 `except end` 吞掉，帧可能只画了一半，且 `FDrawExecute` 可能泄漏。调试时临时去掉 `try...except` 或加日志。

---

## 第 9 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 画面全黑/尺寸 0 | 只 `SetSize`，没 `SetDrawBounds` | 用 `SetDrawBounds` 入队 `dctSetSize` |
| 文字不显示 | `Size <= 5` 被队列硬门槛丢弃 | 字号 >5；或改 `Minimize_Metric`（但 `Size>5` 是硬编码） |
| 旋转文字消失 | 相交测试用未旋转 `r` | 扩大 `r` 或先算旋转后的 `BoundRect` |
| 阴影图片是 nil/不画 | `StaticShadow` 对 shadow 纹理返回 nil | 不对 `IsShadow` 纹理调；检查 `t is TDETexture` |
| 阴影多边形丢失 | `TDrawCommand.CopyTo` 的 polygon 分支 bug | 阴影区间不放 `FillPolygon` |
| 纹理指针 AV | 纹理在 Flush 前释放 | 保证纹理活到 `Flush` 后 |
| FPS 文本不显示 | `ViewOptions` 没 `voFPS` | 加 `voFPS`；`DrawPool` 默认 `[]` |
| `SetSize` 后内存仍旧尺寸 | Raster 后端是 memory-map，不重新分配 | `SetWorkMemory` 的 raster 自己 `SetSize` |
| 相机设了不等于预期 | `SetCameraR` 强制屏幕比例 | 直接改 `Scale/Offset`，或接受 `RectFit` |
| 引擎池引擎不绘制 | `DrawPool(Bind)` 新建时没设接口/尺寸 | 用带 `Draw` 的重载，或自己 `SetDrawBounds` |
| 多线程绘制 AV | 队列/后端非线程安全 | 单线程写队列；`TDrawExecute` 只做快照 |
| `Flush` 后内存泄漏 | `Execute` 异常未 `Clear` | 修异常源；临时包 `try/finally` 清 `DrawExecute` |

---

## 第 10 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `TDrawQueue.Clear(ForceFree)` 的两种语义 | 参数存在 | `ForceFree=False` 是否只清列表不释放 payload，未逐行确认；不要依赖 |
| `TDrawExecute.PickQueue` 是否转移所有权 | 调用了 `Queue.Clear` | 是“移动”还是“复制后清空”，未逐行确认；不要重复释放 |
| `TDrawCommand.CopyTo` 的 polygon 分支 | 源码明确无 `SetLength(Dst)` | 是否在别处补了长度，未确认；按 bug 处理 |
| `TDrawEngine.Flush` 异常后的状态 | 整体 `try...except` | 异常点是否在 `PickQueue` 前/后，决定泄漏范围；未逐一验证 |
| `TDrawEnginePool.Progress` 的锁重入 | `FCritical__.Lock` 包住 `Progress` | `TCritical` 是否可重入；若引擎 `Progress` 调 `DrawPool` 可能死锁 |
| `TDETexture.StaticShadow` 条件优先级 | `(A) or (B) and (C)` | 结果等价于 `A or (B and C)`；是否作者本意，未确认 |
| `TDrawEngine.SetSizeAndOffset` 的用途 | 只设 `FWidth/FHeight/Offset` | 是否用于多屏/子视口，未在示例中确认 |
| `TDE4V.Angle` 的正方向 | 各后端 `MakeMatrixRotation` | 屏幕 y 向下时正角视觉顺时针；不同后端可能反，需实测 |
| `TDrawEngine_Raster.TextCoordinate` 的字符索引 | `Text[FirstCharPos+i]` | `FirstCharPos` 如何处理空格/换行/跳过字符，未逐行确认；点击映射可能错位 |
| `UserObjects` 是否自动释放 | 两个列表构造参数不同 | 未逐行确认 `Create(True/False)` 的归属；把它当弱引用更安全 |
| `DefaultTextureClass` 在 FMX 下替换 | FMX 单元 initialization | 如果同时加载多个后端，最后加载者覆盖；未验证加载顺序 |

---

## 第 11 章 结语

DrawEngine 的核心不是“怎么画像素”，而是**三层解耦**：

1. **业务层**只写命令，不关心后端；
2. **队列层**做参数校验/裁剪/阴影重排；
3. **后端层**决定像素质量（Raster 的 AGG、VCL 的 Bitmap、FMX 的 Canvas）。

记住四条铁律：

- `SetDrawBounds` 才是“真正设置画布”；`SetSize` 只改逻辑字段。
- `TDEColor` 是 0..1 浮点，不是 32 位色。
- `dctDrawPicture` 弱引用纹理；纹理必须活到 `Flush`。
- `Flush` 吞异常；调试时先让异常冒出来。

下一册《DrawEngine 绘制与文本》讲形状分解、文本标记语言、排版/缓存、图片/序列/粒子/UI；再下一册《DrawEngine 平台与视频》讲 Raster/VCL/FMX 后端、H264/Y4M、PictureViewer/BoxListTool。
