> **定位**：本册讲 DrawEngine 的“后端实现与工具”。同一套 `TDrawEngine` 命令，在 Raster/VCL/FMX 三个后端上落到不同的画布；本册还覆盖 H264/Y4M 录制、FMX 字符图集、PictureViewer、BoxListTool。  
> **承诺**：读完本册，不需要读 `Z.DrawEngine.Raster/VCL/FMX/H264/Y4M` 的具体实现，也能选对后端、正确绑定画布、导出视频、嵌入查看器。  
> **制图约定**：只使用 Mermaid。  
> **版本**：依据 `<core-lib>\Render` 当前源码；行号为编写时实际位置。

---

## 第 0 章 后端选型

```mermaid
flowchart TB
  D[TDrawEngine 命令队列]
  D --> R[TDrawEngine_Raster 软件内存]
  D --> V[TDrawEngineInterface_VCL 内存+Bitmap]
  D --> F[TDrawEngineInterface_FMX 直接 Canvas]
  D --> S[TDrawEngineInterface_FMX SlowFMX 桌面 Canvas]
  R --> H[TDrawEngine_H264 视频]
  R --> Y[TDrawEngine_YUV4MPEG 视频]
  R --> P[PictureViewer / BoxListTool]
```

| 场景 | 推荐后端 | 原因 |
|---|---|---|
| 离屏渲染、导出 PNG/JPG、无 GUI | `TDrawEngine_Raster` | 纯内存，无平台依赖 |
| VCL `TBitmap`/`TImage` 显示 | `TDrawEngineInterface_VCL` | 先画内存，再一次性拷 Bitmap |
| FMX `TForm` 直接显示 | `TDrawEngineInterface_FMX` | 直接 Canvas，移动端可用 GPU |
| FMX 桌面、无 GPU/兼容性优先 | `Z.DrawEngine.SlowFMX` | 只用 `TBitmap`，不依赖 GPU 分支 |
| 录制 H264/Y4M | `TDrawEngine_H264` / `TDrawEngine_YUV4MPEG` | 继承 Raster，`Flush` 写一帧 |
| 图片查看/直方图 | `TPictureViewerInterface` + `TDrawEngine` | 内置缩放/平移/像素信息 |
| 网格列表/缩略图 | `TBox_List_Tool<T>` | 内置网格布局、滚动、拾取 |

**不要同时使用 `Z.DrawEngine.FMX` 与 `Z.DrawEngine.SlowFMX`**：两个单元声明了同名的 `TDrawEngineInterface_FMX`、`TDETexture_FMX`、`TResourceTexture`、`TResourceTextureIntf`、`TResourceTextureCache`、`TDIntf`。同一个工程引用两个单元会产生同名类型冲突/歧义；只能二选一。

---

## 第 1 章 `TDrawEngine_Raster`（默认软件后端）

### 1.1 对象结构

```pascal
TDrawEngine_Raster = class(TDrawEngineInterface)
  FMemory: TDETexture;       // 内部像素缓冲，默认 DefaultTextureClass
  FUsedAgg: Boolean;         // 默认 True
  FEngine: TDrawEngine;      // 反向指针；可为 nil
  FFreeEngine: Boolean;      // FEngine 是否由本对象拥有
  FTextCoordinates: TSoftRaster_TextCoordinate_List;
  property Memory: TDETexture;
  property UsedAgg: Boolean;
  function Engine: TDrawEngine;
  procedure SetWorkMemory(m: TMRaster);
  property TextCoordinate: ...;
end;
```

- `FMemory` 是 `TDETexture`（继承 `TSequenceMemoryRaster`），所以它既能当单图，也能当序列图集。
- `FEngine` 默认是 `nil`；`TDrawEngine.Create` 会创建 `TDrawEngine_Raster` 并设 `FEngine=Self, FFreeEngine=False`。
- `Engine` 函数：如果 `FEngine=nil`，创建一个新的 `TDrawEngine` 并设 `FFreeEngine=True`，然后 `FEngine.FDrawInterface := Self`；返回该门面。
- `SetWorkMemory(m)`：`Memory.SetWorkMemory(m)`，再 `Engine.SetSize(m)`；之后 `SetSize` 不会重新分配（`IsMemoryMap=True`）。

### 1.2 绘制映射

| 接口方法 | 实现 |
|---|---|
| `SetSize(r)` | 若 `Memory` 未映射，`Memory.SetSize(Round(w), Round(h), 透明黑)`；已映射则跳过 |
| `SetLineWidth(w)` | 若 `UsedAgg=False` 直接退出；否则 `Memory.Agg.LineWidth := w` |
| `DrawDotLine` | `Memory.LineF(pt1,pt2,color,True)`，与 `DrawLine` 完全相同 |
| `DrawLine` | `Memory.LineF(pt1,pt2,color,True)`；`True` = 画最后一个像素 |
| `DrawRect(r,Angle,color)` | `Memory.DrawRect(r,Angle,color)` |
| `FillRect(r,Angle,color)` | `Memory.FillRect(r,Angle,color)` |
| `DrawEllipse(r,color)` | `Memory.DrawEllipse(中心, 半宽, 半高, color)` |
| `FillEllipse(r,color)` | `Memory.FillEllipse(...)` |
| `FillPolygon(buff,color)` | `Memory.FillPolygon(buff,color)` |
| `DrawText(...)` | `Memory.DrawText(...)`；非 Shadow 时记录 `TextCoordinate` |
| `DrawPicture(...)` | `Memory.ProjectionTo(FMemory, Sour, Dest, True, Alpha)`；只接受 `TMRaster` |
| `Flush` | 空实现 |
| `ResetState` | 空实现 |
| `BeginDraw` | `UsedAgg` 时 `Memory.OpenAgg`，否则 `CloseAgg`；清空 `TextCoordinate` |
| `EndDraw` | `UsedAgg=False` 时 `Memory.CloseAgg` |
| `CurrentScreenSize` | `Memory.SizeOf2DPoint` |
| `GetTextSize` | `Memory.TextSize(Text, Size)` |
| `ReadyOK` | 恒 True（即使 `Memory` 是 0×0） |

### 1.3 关键细节

- **`UsedAgg` 只控制 `SetLineWidth` 是否写 `Memory.Agg.LineWidth`**；其他方法仍可能走 `TMRaster` 内部的 AGG（`DrawRect`、`FillRect`、椭圆、多边形等）。不要以为 `UsedAgg=False` 就完全关闭 AGG。
- `DrawDotLine` 与 `DrawLine` 完全相同，所以 Raster 后端没有虚线。
- `SetSize` 只在未映射时分配；`SetWorkMemory` 后 `Memory` 指向外部 raster，`SetSize` 不再改变它。
- `ReadyOK=True` 不代表尺寸有效；`Memory` 可能是 0×0。`TDrawEngine.SetSize`（无参）会拿到 `(0,0)`，除非先 `SetDrawBounds`。
- `DEColor2RasterColor(COLOR, Alpha)` 重载**忽略 `Alpha` 参数**，直接 `RasterColorF(COLOR[0..3])`；当前源码没有调用这个重载，但不要依赖它。
- `DrawText` 的 `Shadow=True` 只跳过字符坐标记录；文字本身仍会用传入的黑色/alpha 画。
- `TextCoordinate` 是 `TGenericsList<TSoftRaster_TextCoordinate>`；每个元素 `{C, DrawBox, BoundBox}`，`C` 来自 `Text[FirstCharPos+i]`。`BeginDraw` 清空。
- `Engine` 返回的门面可能不是外部创建的那个；如果 `TDrawEngine_Raster` 被外部当作接口，`Engine` 会新建一个门面并拥有它。不要重复 Free 该门面。

### 1.4 使用范式

```pascal
var
  Intf: TDrawEngine_Raster;
  D: TDrawEngine;
  R: TMRaster;
begin
  // 方式 A：让 TDrawEngine 用默认 Raster
  D := TDrawEngine.Create;
  D.SetDrawBounds(800, 600);
  D.Flush;
  D.Rasterization.Memory.SaveToFile('out.png');
  D.Free;

  // 方式 B：独立 Raster 接口 + 外部栅格
  R := NewRaster();
  R.SetSize(800, 600, RColorF(0,0,0,1));
  Intf := TDrawEngine_Raster.Create;
  Intf.SetWorkMemory(R);
  D := TDrawEngine.Create;      // 门面由调用方拥有
  D.DrawInterface := Intf;      // 接口仍由调用方拥有
  D.SetDrawBounds(800, 600);
  D.FillBox(D.ScreenRect, DEColor(1,1,1,1));
  D.Flush;
  // R 是结果；D/Intf 不拥有 R
  D.Free;
  Intf.Free;
  R.Free;
end;
```

- 方式 A 的 `D.Rasterization.Memory` 由 `TDrawEngine` 拥有；`D.Free` 会释放。
- 方式 B 的 `Intf.Engine` 会创建门面并设 `FFreeEngine=True`；如果用了 `D := Intf.Engine`，**只 Free `Intf`，不要再 Free `D`**，否则 `Intf` 析构会再次释放已释放的 `FEngine`。上面的写法改用 `TDrawEngine.Create`，两者独立，才可以分别 Free。
- `SetWorkMemory` 的 raster 必须比 `Intf` 活得久；`Intf` 不拥有它。

---

## 第 2 章 VCL 后端

### 2.1 `TDrawEngineInterface_VCL`

```pascal
TDrawEngineInterface_VCL = class(TDrawEngine_Raster)
  BindBitmap: TBitmap;   // 公开字段
  constructor Create; override;
  destructor Destroy; override;
  procedure Flush; override;
end;
```

- 继承 `TDrawEngine_Raster`：绘制仍先到 `Memory`（`TDETexture`）。
- `Flush`：`inherited Flush`（空），再 `MemoryBitmapToBitmap(Memory, BindBitmap)`。
- `Create` 创建 `BindBitmap := TBitmap.Create`；`Destroy` `DisposeObject(BindBitmap)`。
- **`BindBitmap` 由接口拥有**。如果你把外部 `TBitmap` 赋给它，接口析构会把它释放；外部再释放就 double-free。要么用接口自带的 Bitmap，要么在释放接口前把 `BindBitmap := nil`（但会泄漏外部 Bitmap 的归属，需自己管理）。

### 2.2 `MemoryBitmapToBitmap`

```pascal
procedure MemoryBitmapToBitmap(mr: TMRaster; bmp: TBitmap);
```

行为：

1. `mr.ReadyBits`；
2. 暂存 `bmp.OnChange/OnProgress` 并置 nil；
3. `bmp.PixelFormat := pf32bit`；
4. `bmp.SetSize(mr.Width, mr.Height)`；
5. 逐行 `CopyPtr(mr.ScanLine[i], bmp.ScanLine[i], mr.Width*4)`；
6. 恢复事件，`bmp.Modified := True`。

假设：

- `mr` 是 4 字节/像素的 BGRA（`TRaster` 默认）；
- `bmp.ScanLine[i]` 是 4 字节 BGRA，且行首指针可直接覆盖 `Width*4` 字节；
- `TBitmap` 的 `pf32bit` 保留 alpha 字节。VCL 的 `TBitmap` 在 Canvas 绘制时是否使用 alpha 取决于 `AlphaFormat`；不要假设半透明一定正确显示。

### 2.3 `BitmapToMemoryBitmap` 的 24 位 bug

```pascal
if bmp.PixelFormat = pf32bit then
  // 逐行 CopyPtr，OK
else if bmp.PixelFormat = pf24bit then
  begin
    mr.SetSize(bmp.Width, bmp.Height);
    for i := 0 to bmp.Height - 1 do
      begin
        rgb_p := PRGBArray(bmp.ScanLine[i]);
        rgba_p := mr.ScanLine[i];
        for j := 0 to bmp.Width - 1 do
            rgba_p^[i] := RGB2RGBA(rgb_p^[i]);   // ❌ 应为 [j]
      end;
  end
else
  RaiseInfo('no support.');
```

- `rgba_p^[i]` 用行号 `i` 当列索引：每行只写第 `i` 列，且 `i >= Width` 时越界写。
- 结果：24 位图转 `TMRaster` 会出现斜线/越界/只复制对角线。
- 规避：先把 `TBitmap` 转 `pf32bit`，或修源码为 `rgba_p^[j]`。
- 32 位路径也不检查 `bmp.AlphaFormat`；它假设字节序就是 BGRA。

### 2.4 `_NewRaster`/`_SaveRaster` 全局钩子

VCL 单元 initialization：

```pascal
NewRaster := _NewRaster;
NewRasterFromFile := _NewRasterFromFile;
NewRasterFromStream := _NewRasterFromStream;
SaveRaster := _SaveRaster;
```

- 这些是 `Z.MemoryRaster` 里的全局函数指针；加载 VCL 单元后，`NewRaster()` 等会走 VCL 版本。
- `_NewRasterFromFile`：如果 `TMRaster.CanLoadFile(fn)` 为 False，用 `TPicture.LoadFromFile` + `TBitmap.Assign` + `BitmapToMemoryBitmap`；24 位路径有上面的 bug。
- `_NewRasterFromStream`：先把 `bmp.PixelFormat := pf32bit` 再 Assign，所以通常走 32 位路径；但如果 `TPicture` 产生非 32 位，仍可能出错。
- `_SaveRaster`：`.bmp` -> `SaveToFile`；`.seq` -> `SaveToZLibCompressFile`；`.yv12` -> `SaveToYV12File`；`.jls` -> `SaveToJpegLS3File`；其它 -> `SaveToFile`（由 MemoryRaster 的编码器决定）。
- 最后一个 `else` 与 `.bmp` 分支重复；不是 bug，只是冗余。

### 2.5 使用范式

```pascal
var
  Intf: TDrawEngineInterface_VCL;
  D: TDrawEngine;
begin
  Intf := TDrawEngineInterface_VCL.Create;
  // 直接用 Intf.BindBitmap，不要外部赋值
  D := TDrawEngine.Create;
  D.DrawInterface := Intf;
  D.SetDrawBounds(800, 600);
  D.FillBox(D.ScreenRect, DEColor(1,1,1,1));
  D.Flush;
  Intf.BindBitmap.SaveToFile('out.bmp');
  D.Free;
  Intf.Free;
end;
```

- `D.Free` 不释放 `Intf`（外部接口）；`Intf.Free` 释放 `BindBitmap`。
- 要在 `TImage` 显示：`Image.Picture.Bitmap.Assign(Intf.BindBitmap)`，或直接把 `Intf.BindBitmap` 赋给 `Image.Picture.Bitmap`（注意所有权）。
- 半透明：`TBitmap` 默认 `AlphaFormat=afIgnore` 可能不显示 alpha；需要 `afDefined`/`afPremultiplied` 并确认 Canvas 支持。

---

## 第 3 章 FMX 后端（优化版）

### 3.1 `TDrawEngineInterface_FMX`

```pascal
TDrawEngineInterface_FMX = class(TDrawEngineInterface)
  class var DrawEngine_Interface: TDrawEngineInterface_FMX;
  procedure SetSurface(c: TCanvas; OwnerCtrl: TObject);
  function SetSurfaceAndGetDrawPool(c: TCanvas; OwnerCtrl: TObject): TDrawEngine;
  property Canvas: TCanvas;
  property Debug: Boolean;
  property OwnerCanvasScale/CanvasScale: TDEFloat;
  property ScreenSize: TDEVec;
end;
```

- 直接画到 `FMX.TCanvas`，不经过 `TMRaster`。
- `SetSurface` 根据 `OwnerCtrl` 设置 `FCurrSiz`：
  - `TCustomForm`：`ClientWidth/ClientHeight`，`OwnerCanvasScale=1`；
  - `TBitmap`：`Bitmap.Width/Height`，`OwnerCanvasScale=1`；
  - `TControl`：`Width/Height`，`OwnerCanvasScale=(AbsoluteScale.x+AbsoluteScale.y)/2`；
  - 其它：`Canvas.Width/Height`，`OwnerCanvasScale=1`。
- `SetSurfaceAndGetDrawPool` = `SetSurface` + `DrawPool(OwnerCtrl, Self)`；适合每个 Form/Control 一个引擎。
- `SetSize(r)` 只 `FCanvas.IntersectClipRect(MakeRectf(r))`，**不改变 `FCurrSiz`**；Canvas 尺寸变化后要重新 `SetSurface`。
- `BeginDraw`：`FCanvas.BeginScene` + `FCanvas.SaveState`；`EndDraw`：`RestoreState` + `EndScene`。
- `ResetState`：把当前 `Stroke.Thickness` 记为 `FLineWidth`，然后 `Stroke.Kind=Solid`、`Dash=Solid`、`Fill.Kind=Solid`、`Thickness=1`。
- `Flush`：`FCanvas.Flush`。
- `ReadyOK`：`FCanvas <> nil`。
- `GetTextSize`：`Canvas.Font.Size := Size`；`MeasureText(Rectf(0,0,10000,10000), Text, ...)`；取 `Right/Bottom`。**不恢复原字体大小**，后续绘制会沿用新字号；调用方要自己保存/恢复。

### 3.2 绘制方法

| 方法 | 行为 |
|---|---|
| `SetLineWidth(w)` | 若 `w` 变化，`FCanvas.Stroke.Thickness := w` |
| `DrawDotLine` | `Stroke.Dash=Dot`，`DrawLine(..., COLOR[3])` |
| `DrawLine` | `Stroke.Dash=Solid`，`DrawLine(..., COLOR[3])` |
| `DrawRect(r,Angle,color)` | 有角度时 `MultiplyMatrix(MakeMatrixRotation(...))`；`DrawRect(r2r(r),0,0,[],COLOR[3])`；恢复矩阵 |
| `FillRect` | 同上，`FillRect(...)` |
| `DrawEllipse` | `DrawEllipse(r2r(r), COLOR[3])` |
| `FillEllipse` | `FillEllipse(...)` |
| `FillPolygon` | 构造 `TPath`，逐点 `LineTo`，`FillPath` |
| `DrawText` | 设置 `Font.Family/Size/Style`；`FillText`/`DrawText`；`Shadow` 参数被忽略 |
| `DrawPicture` | 按 `TDETexture_FMX`/`TBitmap`/`TTexture` 分支；桌面 `DrawBitmap`，移动 `TexRect` |
| `Flush` | `Canvas.Flush` |
| `CurrentScreenSize` | `FCurrSiz` |

要点：

- `c2c(TDEColor)` **丢弃 alpha**（`TAlphaColorF.Create(r,g,b,1.0)`）；需要用 alpha 时单独传 `COLOR[3]` 作为 opacity，或 `ca2c`（保留 alpha）。
- `DrawText` 的 `Shadow` 参数完全没用；阴影由队列层的 `BeginCaptureShadow` 生成另一条命令。
- `DrawText` 用 `Canvas.Font` 的当前 `Family/Style`；`Skin` 参数决定填充/描边，源码按 `Skin` 分支。
- `DrawRect/FillRect` 的旋转是 `MakeMatrixRotation(angle, width, height, x, y, 0.5, 0.5)`，绕矩形中心；`r` 必须是轴对齐的 `TDERect`。
- `FillPolygon` 没有旋转参数；点已经是屏幕坐标。

### 3.3 `TDETexture_FMX`

```pascal
TDETexture_FMX = class(TDETexture)
{$IF Defined(ANDROID) or Defined(IOS)}
  FTexture: TTexture;
  property Texture: TTexture;
{$ELSE}
  FTexture: TBitmap;
  property Texture: TBitmap;
{$ENDIF}
  procedure ReleaseGPUMemory; override;
  procedure Sync_Memory_To_GPU; override;
end;
```

- 它继承 `TDETexture`/`TSequenceMemoryRaster`，所以既有 CPU 像素，又有 GPU/`TBitmap` 缓存。
- 移动端：`GetTexture` 首次创建 `TTexture`（`Dynamic`、`Linear`、`BGRA`），`SetSize`、`Initialize`，`UpdateTexture(FormatAsBGRA.Bits, width*4)`；之后 `DrawUsage`。
- 桌面：`GetTexture` 首次创建 `TBitmap`，`MemoryBitmapToBitmap(self, FTexture)`；之后 `DrawUsage`。
- `ReleaseGPUMemory`：`DisposeObjectAndNil(FTexture)`；下次 `GetTexture` 重建。
- `Sync_Memory_To_GPU`：`GetTexture`（移动端会 `UpdateTexture`，桌面会重建 Bitmap）。
- `NoUsage`（继承）会释放静态阴影；`Destroy` 先 `ReleaseGPUMemory`，再 `inherited`。

### 3.4 `TResourceTextureCache`

```pascal
TResourceTextureCache = class
  DefaultTexture: TResourceTexture;   // 2×2 黑不透明
  function CreateResourceTexture(FileName): TResourceTextureIntf;
  procedure ReleaseAllFMXRsource;
end;
var TextureCache: TResourceTextureCache = nil;
```

- `CreateResourceTexture`：
  - `FileName=''` -> `DefaultTexture`；
  - 未缓存且 `FileIOExists` -> `TResourceTexture.Create(FileName)` 并加入 `TextureList`；异常 -> `DefaultTexture`；
  - 未缓存且文件不存在 -> `DefaultTexture`；
  - 已缓存 -> 取缓存；
  - 返回 `TResourceTextureIntf`（共享 `Texture`，不拥有）。
- `TResourceTextureIntf` 有 `TextureRect/SizeScale/SizeOfVec/ChangeTexture`；它只是“引用 + 子矩形 + 缩放”。
- `ReleaseAllFMXRsource` 遍历缓存，`ReleaseGPUMemory` + 释放静态阴影；不删除纹理对象。
- `TextureCache` 在 FMX 单元 initialization 创建；finalization 释放。不要在 finalization 后用。

### 3.5 `DrawPicture` 的移动端坐标 bug

```pascal
// ANDROID/IOS 分支
newDest := dest.Scale(FOwnerCanvasScale).Add(DEVec(m31, m32));

if t is TBitmap then
  ...
  TexRect(DE4V2Corners(dest), ...);      // ❌ 用 dest，不是 newDest
else if t is TTexture then
  ...
  TexRect(DE4V2Corners(dest), ...);      // ❌ 用 dest
else if t is TDETexture_FMX then
  ...
  TexRect(DE4V2Corners(newDest), ...);   // ✅
```

- `newDest` 已经把 Canvas 矩阵的 `m31/m32` 平移和 `OwnerCanvasScale` 缩放算进去。
- 但 `TBitmap`/`TTexture` 分支仍传原始 `dest`，所以移动端这两类纹理**忽略 Canvas 平移/缩放**，位置/大小错。
- `TDETexture_FMX` 分支正确使用 `newDest`。
- 规避：移动端只传 `TDETexture_FMX`；或先修源码把 `dest` 改成 `newDest`。
- 桌面分支 `newDest := dest`，没有这个问题；但 `TBitmap` 的 `newSour` 用 `width-1/height-1` 构造 `TDE4V`，比实际小 1 像素（`TDE4V.Init(x,y,angle)` 是 `(0,0)-(x,y)`）。

### 3.6 FMX 使用范式

```pascal
var
  Intf: TDrawEngineInterface_FMX;
  D: TDrawEngine;
begin
  Intf := TDrawEngineInterface_FMX.Create;
  Intf.SetSurface(Form1.Canvas, Form1);
  D := TDrawEngine.Create;
  D.DrawInterface := Intf;
  D.SetDrawBounds(Intf.ScreenSize[0], Intf.ScreenSize[1]);
  D.FillBox(D.ScreenRect, DEColor(1,1,1,1));
  D.DrawText('Hello', 24, D.ScreenRect, DEColor(0,0,0,1), True);
  D.Flush;
  D.Free;
  Intf.Free;
end;
```

- `D.Free` 不释放 `Intf`；`Intf.Free` 不释放 Canvas/Form。
- 如果 Form 尺寸变化，重新 `Intf.SetSurface(Form.Canvas, Form)`，再 `D.SetDrawBounds(...)`。
- 每帧 `D.Flush` 一次；`BeginScene/EndScene` 由 `TDrawExecute.Execute` 自动调用。

---

## 第 4 章 SlowFMX 与字符图集

### 4.1 `Z.DrawEngine.SlowFMX`

- 与 `Z.DrawEngine.FMX` 同名的类，但**没有**移动 GPU 分支；`TDETexture_FMX` 永远是 `TBitmap`。
- `TDrawEngineInterface_FMX` 的 `DrawPicture` 只有桌面分支：`TDETexture_FMX`/`TBitmap`，用 `newDest`，没有移动端 `dest/newDest` 混用 bug。
- `Flush`/`BeginDraw`/`EndDraw`/`SetSize`/`GetTextSize` 与 FMX 版基本一致；`SetSize` 仍是 `IntersectClipRect`。
- 适合桌面 FMX 的“软件兼容”路径：不需要 GPU 纹理，所有纹理都是 `TBitmap`。
- **不能与 `Z.DrawEngine.FMX` 同时引用**（同名类型冲突）。

### 4.2 `Z.DrawEngine.FMXCharacterMapBuilder`

```pascal
function BuildFMXCharacterAsFontRaster(
  AA_: Boolean; fontName_: TUPascalString; fontSize_: Single;
  Bold_, Italic_: Boolean; InputBuff: TUArrayChar): TFontRaster;
```

流程：

```mermaid
flowchart TB
  A[创建 TFMXFontToRasterFactory] --> B[fontSize = AA ? fontSize*4 : fontSize]
  B --> C[创建 Bitmap fontSize*2 x fontSize*2]
  C --> D[TDrawEngineInterface_FMX + TDrawEngine]
  D --> E[每个字符: FillBox 黑底, DrawText 白字, Flush]
  E --> F[BitmapToMemoryBitmap 得到 TMRaster]
  F --> G[MinRect = r4.BoundRect]
  G --> H[AA ? Antialias32 + Scale(1/4) : 原图]
  H --> I[裁剪 MinRect, fr.Add(C, raster)]
```

要点：

- `TFMXFontToRasterFactory` 用 `Z.DrawEngine.SlowFMX` 的 `TDrawEngineInterface_FMX`（软件版），不是 GPU 版；它把字体画到 `FMX.TBitmap`，再转 `TMRaster`。
- `AA_=True` 时字号先放大 4 倍，画完 `Antialias32`（4×4 降采样）再 `Scale(1/4)`；`MinRect` 也按 1/4 缩放，并 `CalibrationRectInRect` 钳到裁剪后图像。
- `AA_=False` 时直接用原字号；`Antialias32` 不调用，边缘是硬像素。
- 字符画布是 `fontSize*2` 的正方形；`DrawText` 以 `ScreenRect` 居中，白字黑底；`MinRect` 取 `r4.BoundRect`（旋转包围框，Angle=0 时是轴对齐）。
- 每个字符都会 `FillBox` 清黑 + `DrawText` + `Flush`；字符数多时很慢，只适合建字体图集，不是实时路径。
- `fr.Add(C, raster)` 的 `C` 是 `USystemChar`；`TFontRaster` 的键是字符码，不是 UTF-8 字节。

---

## 第 5 章 ControlBox

```pascal
procedure DrawChildrenControl(WorkCtrl: TControl; DrawEng: TDrawEngine;
  ctrl: TControl; COLOR: TDEColor; LineWidth: TDEFloat);
```

- 递归遍历 `ctrl.Children`，只处理 `TControl` 且 `Visible` 的子控件。
- 对每个子控件：先递归它的子控件，再画它自己的框（**后序**：子框先画，父框后画，父框可能覆盖子框边缘）。
- 框坐标：`c.AbsoluteRect` -> `WorkCtrl.AbsoluteToLocal(TopLeft/BottomRight)` -> `DrawEng.DrawBoxInScene(r, COLOR, LineWidth)`。
- 用途：调试 FMX 控件布局；不是控件树渲染器，不画控件内容。

---

## 第 6 章 H264/Y4M 视频输出

### 6.1 `TDrawEngine_H264`

```pascal
TDrawEngine_H264 = class(TDrawEngine_Raster)
  constructor Create(w,h,totalFrame: Int32; psf: Single; FileName: string); overload;
  constructor Create(w,h,totalFrame; psf; stream: TCore_Stream); overload;
  procedure Progress(deltaTime: Double);
  procedure Flush; override;
  function FrameCount: UInt32;
  function H264Size: Int64;
  function PerSecondFrame: TDEFloat;
end;
```

- 构造函数把 `w/h` **向下取偶**：`NW := w - (w mod 2)`，`NH := h - (h mod 2)`；奇数尺寸会少 1 像素。
- 创建 `TH264Writer`；`Memory.SetSize(NW,NH)`。
- `Flush`：`inherited Flush`（Raster 空实现）-> `FH264W.WriteFrame(Memory)` -> `FH264W.Flush`。
- `Progress(deltaTime)`：**忽略 `deltaTime`**，调 `Engine.Progress(1.0 / FH264W.PerSecondFrame)`；即固定按写入器的 `PerSecondFrame`（通常就是构造的 `psf`）推进一帧。
- `Engine` 是 `TDrawEngine_Raster.Engine`：如果 `FEngine=nil`，新建一个 `TDrawEngine` 门面并 `FDrawInterface=Self`；视频场景通常这样用：

```pascal
var
  H: TDrawEngine_H264;
  D: TDrawEngine;
begin
  H := TDrawEngine_H264.Create(1280, 720, 300, 30, 'out.h264');
  D := H.Engine;                 // 门面，接口=H
  D.SetDrawBounds(1280, 720);
  for i := 0 to 299 do
    begin
      D.FillBox(D.ScreenRect, DEColor(0,0,0,1));
      D.DrawText('frame ' + IntToStr(i), 32, D.ScreenRect, DEColor(1,1,1,1), True);
      H.Progress(1/30);          // 推进粒子/序列；H264 忽略参数
      D.Flush;                   // 执行命令 -> H.Flush -> 写帧
    end;
  H.Free;                        // H 拥有 D（FFreeEngine=True）
end;
```

- **不要**直接 `H.Flush` 期望它执行队列：`H` 只是接口，`Flush` 只写当前 `Memory`；必须先 `D.Flush`（门面）让 `TDrawExecute.Execute` 调 `H` 的绘制方法，最后 `H.Flush` 写帧。
- `psf<=0` 时 `1.0/psf` 除零/无穷；必须 >0。
- `w/h` 小于 2 时取偶后可能为 0，编码器会失败；必须 >=2。
- `totalFrame` 是编码器预期的总帧数；写多/写少的行为由 `TH264Writer` 决定，DrawEngine 不检查。

### 6.2 `TDrawEngine_YUV4MPEG`

```pascal
TDrawEngine_YUV4MPEG = class(TDrawEngine_Raster)
  constructor CreateOnFile(w,h,psf: UInt16; FileName); overload;
  constructor CreateOnStream(w,h,psf; stream); overload;
  procedure Progress(deltaTime: Double);
  procedure Flush; override;
  function FrameCount: UInt32;
  function Y4MSize: Int64;
  function PerSecondFrame: TDEFloat;
end;
```

- 与 H264 相同：尺寸向下取偶；`Memory.SetSize`；`Flush` -> `FYW.WriteFrame(Memory)` + `Flush`。
- `Progress(deltaTime)` 忽略参数，`Engine.Progress(1 / FYW.PerSecondFrame)`；`psf=0` 除零。
- `TY4MWriter` 是外部 `Z.H264.Y4M` 单元；DrawEngine 只负责把 `Memory` 交过去。
- Y4M 是无压缩 YUV4MPEG2；文件大，适合中间素材/无损导出。

### 6.3 视频输出的共同约束

| 约束 | 说明 |
|---|---|
| 偶数尺寸 | 宽高都向下取偶；奇数会少 1 像素 |
| `psf>0` | `Progress` 用它算步长；0 会除零 |
| 每帧一次 `D.Flush` | 门面执行命令 -> 接口 `Flush` 写帧 |
| `Memory` 尺寸与构造一致 | 外部 `SetDrawBounds` 若改成别的尺寸，`SetSize` 会重分配 `Memory`，编码器尺寸不匹配 |
| 不要直接 `H.Flush` 画业务 | `H` 是接口，没有命令队列 |

---

## 第 7 章 `TPictureViewerInterface`

### 7.1 对象模型

```pascal
TPictureViewerData = class
  Owner: TPictureViewerInterface;
  Enabled: Boolean;
  Raster: TMRaster;
  FreeRaster: Boolean;
  DrawBox, ScreenBox: TRectV2;  // DrawBox 是场景坐标
  TexInfo/TexInfo2/TexInfo3: U_String;
  hInfo: TRasterHistogramInfos;
  UserData: Pointer;
  UserObject: TCore_Object;
  procedure DoDraw(d: TDrawEngine; Draw_Box_: TRectV2); virtual;
end;

TPictureViewerInterface = class
  constructor Create(DrawEng_: TDrawEngine);
  function InputPicture(Raster; Instance_, AutoFree_): TPictureViewerData; ...
  procedure Clear/Delete/Remove;
  function AtPicture(pt): TPictureViewerData;
  function AtPictureOffset(data; pt): TPoint;
  procedure TapDown/TapMove/TapUp(pt);
  procedure ScaleCamera(f); ScaleCameraFromWheelDelta(d); function Scale;
  procedure ComputeDrawBox; Fit; Fit_Next_Draw;
  procedure Render(showPicture_, flush_); Render(showPicture_); Render; Flush;
  property ShowHistogramInfo/ShowPixelInfo/ShowPictureInfo;
  property ShowBackground/BackgroundTex;
  property PictureViewerStyle: (pvsTop2Bottom,pvsLeft2Right,pvsDynamic);
  property AutoFit: Boolean;
end;
```

- `InputPicture` 把 `TMRaster` 加入列表；`Instance_` 控制是否创建 `TPictureViewerData` 子类实例；`AutoFree_` 控制 `FreeRaster`（是否由 viewer 释放 raster）。
- `DrawBox` 是场景坐标；`ScreenBox` 是屏幕坐标；`ComputeDrawBox` 根据布局样式和 viewer 的相机计算。
- `AtPicture(pt)` 用屏幕点命中 `ScreenBox`；`AtPictureOffset` 返回图片内像素坐标。
- `TapDown/Move/Up`：按下记录 `DownScreenPT/DownScenePT`；移动实现平移/拖拽；滚轮缩放；具体交互由 `PictureViewerStyle`/`AutoFit` 决定。
- `Render(showPicture_, flush_)`：`showPicture_` 控制是否画图片本身（false 只画直方图/信息）；`flush_` 控制是否 `DrawEng.Flush`。
- `Render(showPicture_: Boolean)` **忽略参数**，源码直接 `Render(True, True)`；所以 `Render(False)` 仍然会画图片并 Flush。
- `Render()` 调 `Render(True)`，最终也是 `Render(True, True)`。
- `Flush()` 只调 `FDrawEng.Flush`，**不会**重新计算/绘制 viewer 内容；它适合在别处已经 `Render(..., False)` 后单独提交。
- `ShowHistogramInfo`：为每张图建 `TRasterHistogramInfos`，异步计算 Gray/YIQ、HSI、CMYK、RGBA、Approximate 直方图；`WaitThread` 等所有 `TCompute` 完成。
- `ShowPixelInfo`：鼠标位置像素值文本；`ShowPictureInfo`：尺寸/格式/文件名等信息；`ClipPictureInfo` 控制裁剪。
- `ShowBackground`：画 `BackgroundTex`（默认棋盘/黑底）；`AutoFit`：新图自动适配视图。

### 7.2 直方图

`TRasterHistogramInfo`：

- `MorphData := raster.BuildMorphomatics(MorphPix_)`；`Raster := MorphData.BuildHistogram(Height_, hColor)`。
- `MorphPix_` 是 `TMorphologyPixel`（灰度/通道/亮度等）；`hColor` 是直方图颜色。
- `Busy: TAtomBool` 表示异步任务是否在跑；`Update` 可复用已有 `MorphData/Raster`，避免重新分配。
- `TRasterHistogramInfos` 持有五组数组：`GrayAndYIQ`、`HSI`、`CMYK`、`RGBA`、`Approximate`；`Draw` 逐组画。
- 直方图线程是 `TCompute`；`WaitThread` 必须等所有 `Busy=False`。不要在 `Busy=True` 时释放 viewer/raster。

### 7.3 使用范式

```pascal
var
  V: TPictureViewerInterface;
  R: TMRaster;
begin
  R := NewRaster();
  R.LoadFromFile('photo.jpg');
  V := TPictureViewerInterface.Create(D);   // D 是 TDrawEngine
  V.InputPicture(R, True, True);             // AutoFree=True: viewer 释放 R
  V.ShowPixelInfo := True;
  V.ShowHistogramInfo := True;
  V.Fit;
  V.Render;                                  // 画图 + 信息 + Flush
  // 事件：V.TapDown/TapMove/TapUp 接到鼠标
  V.Free;                                    // 释放所有 data/raster（AutoFree 的）
end;
```

- `TDrawEngine` 必须已 `SetDrawBounds` 且 `ReadyOK`；viewer 用它的屏幕尺寸。
- `AutoFit=True` 时 `Fit` 自动把第一张图适配屏幕；多图按 `PictureViewerStyle` 排布。
- `WaitThread` 在销毁前调用，避免异步直方图线程访问已释放 raster。

---

## 第 8 章 `TBox_List_Tool<T_>`

### 8.1 结构

```pascal
TBox_List_Tool<T_> = class
  TBox_Data = class
    Scene_Box: TRectV2;
    In_Screen: Boolean;
    Text_: U_String;
    Data: T_;
  end;
  List: TBigList<TBox_Data>;
  xGridSpacing/yGridSpacing: TDEFloat;
  Box_Width/Box_Height: TDEFloat;
  Box_Line_Color/Box_Line_Width;
  Box_Text_Size/Box_Text_Color/Box_Text_Pos/Box_Text_BK/Box_Text_BK_Color;
  procedure Add(Text_: U_String; Data_: T_); virtual;
  procedure Down/Move/Up(D_: TDrawEngine; pt: TVec2);
  procedure ScaleFromWheelDelta/ScrollFromWheelDelta(D_; delta);
  function Pick(D_: TDrawEngine; pt: TVec2): PT_;
  procedure Draw_Screen(D_: TDrawEngine);
  procedure Compute_Screen_Box_Size(D_: TDrawEngine); virtual;
  procedure DoAdd/DoFree/DoDraw/DoDown/DoMove/DoUp/DoClick(var Data: T_); virtual;
end;
```

- `List` 是 `TBigList<TBox_Data>`；`Add` 创建 `TBox_Data`，设 `Text_/Data`，调 `DoAdd`。
- `Compute_Screen_Box_Size`：根据 `xGridSpacing/yGridSpacing/Box_Width/Box_Height` 和当前相机，计算每个 box 的 `Scene_Box`、`In_Screen`；更新 `Max_Box`。
- `Draw_Screen`：遍历 `List`，只画 `In_Screen=True` 的 box；画边框、文字（可按 `Box_Text_BK` 画背景）。
- `Down/Move/Up`：实现拖拽/滚动/点击；`Pick` 用 `ScreenToScene` 后命中 `Scene_Box`，返回 `PT_`（`TBox_Data.Data` 的指针）。
- `DoDraw` 是每个 box 的自定义绘制；`DoClick/DoDown/DoMove/DoUp` 是交互回调；`DoFree` 释放 `T_`。
- `ScaleFromWheelDelta` 缩放相机；`ScrollFromWheelDelta` 平移；`ScrollTo` 设置滚动位置。
- `Max_Box` 是所有 box 的场景包围盒；可用于滚动范围。

### 8.2 使用范式

```pascal
type
  TMyItem = record
    Name: string;
    Index: Integer;
  end;

var
  Grid: TBox_List_Tool<TMyItem>;
begin
  Grid := TBox_List_Tool<TMyItem>.Create;
  Grid.Box_Width := 120;
  Grid.Box_Height := 90;
  Grid.xGridSpacing := 10;
  Grid.yGridSpacing := 10;
  for i := 0 to 99 do
    Grid.Add('item ' + IntToStr(i), TMyItem(...));
  Grid.Compute_Screen_Box_Size(D);
  Grid.Draw_Screen(D);
  // 鼠标：Grid.Down(D, pt) / Move / Up
  // 拾取：Grid.Pick(D, pt)
  Grid.Free;   // DoFree 释放 T_（若是对象/动态数据）
end;
```

- `T_` 是值类型时，`DoFree` 默认可空；是对象/动态数组时，重写 `DoFree` 释放。
- `Add` 的 `Data_` 是值拷贝；对象引用要自己管理生命周期。
- `Pick` 返回的是 `List` 内 `TBox_Data.Data` 的地址；不要长期保存，List 变动后可能失效。

---

## 第 9 章 反例集

### ❌ 同时引用 FMX 与 SlowFMX

两个单元有同名 `TDrawEngineInterface_FMX`/`TDETexture_FMX` 等；编译期歧义/冲突。只选一个。

### ❌ 把外部 `TBitmap` 赋给 `TDrawEngineInterface_VCL.BindBitmap`

接口析构会 `DisposeObject(BindBitmap)`；外部再释放就 double-free。用接口自带的 Bitmap，或明确所有权。

### ❌ 24 位 `TBitmap` 转 `TMRaster`

`rgba_p^[i]` 用行号当列号，越界/斜线。先转 `pf32bit`，或修源码为 `[j]`。

### ❌ 在 FMX 移动端画 `TBitmap`/`TTexture`

移动端 `DrawPicture` 的 `TBitmap/TTexture` 分支用 `dest` 而不是 `newDest`，忽略 Canvas 平移/缩放。用 `TDETexture_FMX`，或修源码。

### ❌ 在 FMX 里改 Canvas 尺寸后不重设 Surface

`SetSize` 只 `IntersectClipRect`，`FCurrSiz` 仍是旧值；`TDrawEngine.SetSize`/viewer 会用错尺寸。重新 `SetSurface`。

### ❌ 让 `Font.Size` 泄漏到后续绘制

FMX `GetTextSize` 设置 `Canvas.Font.Size` 后不恢复；后续 `DrawText` 可能用错字号。调用前后保存/恢复。

### ❌ H264/Y4M 直接 `H.Flush` 画业务

`H` 是接口，不是门面；直接 `H.Flush` 只写当前 `Memory`，不执行队列。用 `H.Engine` 门面 `D.Flush`。

### ❌ H264/Y4M 传奇数尺寸/`psf=0`

奇数向下取偶；`psf=0` 除零。宽高 >=2 且偶数，`psf>0`。

### ❌ 视频循环里 `H.Progress(deltaTime)` 期望按真实时间

`TDrawEngine_H264.Progress` 忽略参数，固定 `1/psf`；按真实时间会与编码帧率不一致。

### ❌ PictureViewer 销毁前不 `WaitThread`

直方图 `TCompute` 还在跑时释放 raster/viewer，线程访问已释放内存。先 `WaitThread`。

### ❌ 把 `Pick` 返回的指针长期保存

`TBox_List_Tool.Pick` 返回 `List` 内部 `Data` 地址；List 增删/重排后失效。用索引或值。

### ⚠️ `TDrawEngine_Raster.ReadyOK` 恒 True

即使 `Memory` 0×0，`ReadyOK` 也是 True；不要用它判断“尺寸有效”。用 `CurrentScreenSize`/`Memory.Width`。

### ⚠️ `UsedAgg=False` 不是“完全关闭 AGG”

`SetLineWidth` 被跳过，但 `TMRaster` 的其它方法仍可能用 AGG。线宽可能保持旧值。

### ⚠️ `TDrawEngineInterface_VCL.Flush` 假设 4 字节 BGRA

`Memory` 是 `TRaster` 默认 BGRA；如果 `SetWorkMemory` 了别的格式（Gray/RGB），`CopyPtr(width*4)` 会读越界/错色。

---

## 第 10 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| VCL 24 位图导入花屏/越界 | `rgba_p^[i]` 应为 `[j]` | 转 `pf32bit` 或修源码 |
| VCL 半透明不显示 | TBitmap alpha 未启用 | `AlphaFormat`/`afDefined`；或合成到不透明底 |
| 外部 Bitmap 被双重释放 | `BindBitmap` 由接口拥有 | 不外部赋值，或明确所有权 |
| FMX 移动端图片位置错 | `TBitmap/TTexture` 用 `dest` | 用 `TDETexture_FMX` 或修源码 |
| FMX 文字字号错 | `GetTextSize` 改了 Font.Size 未恢复 | 保存/恢复 Font.Size |
| FMX 裁剪越来越小 | 多次 `SetSize` 的 `IntersectClipRect` 累积 | 每帧 `BeginDraw/SaveState` 会恢复；避免同帧多次 SetSize |
| H264 无输出/花屏 | 宽高奇数/0，或 `psf=0` | 偶数 >=2，`psf>0` |
| H264 帧不推进 | 直接 `H.Flush` 没走门面 | 用 `H.Engine`，每帧 `D.Flush` |
| 视频帧率与真实时间不符 | `Progress` 忽略 deltaTime | 按 `psf` 固定步进，或自己控制帧数 |
| PictureViewer 直方图崩溃 | 异步线程访问已释放 raster | `WaitThread` 后再释放 |
| PictureViewer 图片不显示 | `DrawBox` 未计算/`Enabled=False` | `ComputeDrawBox`/`Fit`/`Enabled` |
| BoxList 点击错位 | 用了屏幕坐标而非场景坐标 | `Pick` 内部会 `ScreenToScene`；`Scene_Box` 是场景 |
| SlowFMX 与 FMX 编译冲突 | 同名类型 | 只引用一个单元 |
| 字符图集边缘发虚/锯齿 | AA 关闭或 4× 缩放未做 | `AA_=True`；检查 `Antialias32/Scale(1/4)` |

---

## 第 11 章 诚实的不确定清单

| 事项 | 源码依据 | 不确定点 |
|---|---|---|
| `TDrawEngine_Raster.SetSize` 的 `Round` | `Round(RectWidth(r))` | 半像素尺寸如何取整，未实测；可能 0.5 进 1 |
| `TDrawEngine_Raster.DEColor2RasterColor(COLOR,Alpha)` | 忽略 `Alpha` | 是否有意保留给未来，未确认；当前无调用 |
| `TDrawEngine_Raster.BeginDraw` 的 `OpenAgg/CloseAgg` | 源码 | `OpenAgg` 失败时行为，未逐行确认 |
| `TDrawEngineInterface_VCL.BindBitmap` 所有权 | `Destroy` 释放 | 是否外部赋值场景被设计过，未确认；按“接口拥有”处理 |
| VCL `pf32bit` 的 alpha 语义 | `CopyPtr` 原始拷贝 | VCL Canvas 是否显示 alpha，取决于 `AlphaFormat`；未实测 |
| FMX `DrawText` 的 `Skin` 分支 | 源码 | `Skin` 参数如何映射 Fill/Stroke，未逐行确认 |
| FMX 移动 `newDest` bug | 源码明确 | 是否是已知/有意兼容，未确认；按 bug 处理 |
| FMX `GetTextSize` 的 `r` 初值 0..10000 | `MeasureText` | `MeasureText` 是否把 `r` 收缩到文本边界，取决于 FMX 实现；未实测 |
| H264 `totalFrame` 的用途 | 传给 `TH264Writer` | 写多/写少是否报错，未读 `TH264Writer` 实现 |
| H264 `Engine.Progress(1/psf)` 是否推进编码器 | `Engine` 是门面 | 只推进粒子/序列，不推进编码器；编码器按 `WriteFrame` 帧数走 |
| Y4M `psf` 的类型 `UInt16` | 构造参数 | `psf` 上限/0 行为，未逐行确认 |
| PictureViewer `Render` 的 `flush_` 参数 | 接口 | `Render(showPicture_)` 是否默认 flush，未逐行确认 |
| PictureViewer `InputPicture` 的 `Instance_` | 参数名 | `False` 时用基类还是必须子类，未逐行确认 |
| BoxList `Compute_Screen_Box_Size` 的布局 | 源码 | `pvsDynamic` 之外是否有自动换行，未逐行确认 |
| `DrawChildrenControl` 的绘制顺序 | 后序 | 父框覆盖子框是否有意，未确认 |

---

## 第 12 章 结语

后端选型的核心是**“画到哪里”**：

- 要像素/文件 -> `TDrawEngine_Raster`；
- 要 VCL Bitmap -> `TDrawEngineInterface_VCL`；
- 要 FMX Canvas -> `TDrawEngineInterface_FMX`（桌面兼容用 SlowFMX）；
- 要视频 -> `TDrawEngine_H264`/`TDrawEngine_YUV4MPEG` + `H.Engine` 门面。

记住四个坑：

1. VCL 24 位转换的 `[i]` 应为 `[j]`；
2. FMX 移动端 `TBitmap/TTexture` 用错 `dest`；
3. H264/Y4M 的 `psf` 不能 0，尺寸要偶数；
4. FMX 与 SlowFMX 不能同时引用。


