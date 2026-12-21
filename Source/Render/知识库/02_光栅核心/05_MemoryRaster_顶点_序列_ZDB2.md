# MemoryRaster 知识库 · 顶点光栅化、序列帧与 ZDB2 内存回收

> **覆盖**：`TRasterVertex`（三角形/矩形/多边形采样光栅化）、`TSequenceMemoryRaster`（序列帧图集）、`TRasterSerialized` + `TZDB2_Raster`/`TZDB2_List_Raster`（ZDB2 磁盘回收）。
> **承诺**：给出子像素精度、填充规则、采样公式、写入缓冲（防重复混合）、序列帧布局、ZDB2 写读生命周期；照此可替换阅读 `Z.MemoryRaster.Vertex.inc`、`SequenceClass.inc`、`RasterClass.inc` 的序列化段、`Z.ZDB2.Raster.pas`。
> **前置**：`01_MemoryRaster_类型与内存模型.md`、`02_MemoryRaster_绘制与采样.md`。

---

## 第 0 章 三者定位

```mermaid
flowchart LR
  V[TRasterVertex<br/>任意四边形/三角形采样]
  S[TSequenceMemoryRaster<br/>一张大图存多帧]
  Z[TRasterSerialized<br/>像素搬到磁盘 ZDB2]
  V --> R[TMRaster 像素]
  S --> R
  Z -->|Write 后释放内存| R
  Z -->|Read 恢复| R
```

- `TRasterVertex` 解决“**非轴对齐**的贴图/变形”：旋转、透视、任意四边形。
- `TSequenceMemoryRaster` 解决“**多帧打包**”：精灵表、动画序列。
- `TRasterSerialized` 解决“**内存不够**”：把不常用的像素写到磁盘，用时再读回。

---

## 第 1 章 `TRasterVertex`：子像素光栅化

### 1.1 对象模型

```pascal
TRasterVertex = class
  class var DebugTriangle: Boolean;
  class var DebugTriangleColor: TRColor;
  class var Parallel: Boolean;
  class var ParallelHeightTrigger, ParallelWidthTrigger: Int64;
  LockSamplerCoord: Boolean;   // default True
  LocalParallel: Boolean;      // default True
  Window: TMRaster;            // 目标画布
  WindowSize: Int64;           // Width*Height
  UserData: Pointer;
end;
```

- 每个 `TMRaster` 懒加载一个 `Vertex`（`OpenVertex`）；`Window` 就是该 raster。
- `Create` 分配 `Width*Height` 字节的 `FNearestWriteBuffer`，用于“每像素每批次只写一次”。
- 所有 `DrawTriangle/DrawRect/FillPoly` 的坐标都是**绝对像素坐标**；内部除以 `Window.Size0` 归一化，再乘回像素网格并 `Round`。

### 1.2 三角形光栅化规则

| 规则 | 实现 |
|---|---|
| 坐标精度 | 4 位子像素：`Round(x*16)`，即 1/16 像素 |
| 绕向 | 强制 CCW：`EnsureCCWinding` 为真则交换 v2/v3 |
| 填充规则 | 左上填充（top-left rule），对三条边常量做 `inc` 修正 |
| 包围盒 | 三顶点 min/max，再钳制到 `[-W, W] / [-H, H]` |
| 行扫描 | 逐行求 `start_x/frag_count`，再调 `FillFragment` |
| 越界 | 逐像素检查 `start_x+i` 与 `bitX` 范围 |
| 异常 | `try ... except end` **静默吞掉**绘制异常 |

**左上规则的效果**：相邻三角形共享边不会被画两次，也不会漏画；这是无接缝拼接的基础。

### 1.3 写入缓冲（防重复混合）

```pascal
FNearestWriteBuffer: array of Byte;  // 每像素一个 writer ID
FNearestWriterID: Byte;
FCurrentUpdate: ShortInt;
```

- 每个像素记录“本批次是否已写过”；`FillFragment` 只在 `buffer[bitX] <> currentID` 时写。
- `NewWriterBuffer` 递增 ID；当 Byte 回绕到旧值时，整张 buffer 重置为新 ID。
- `BeginUpdate`：若 `FCurrentUpdate=0` 才新建 ID；`inc(FCurrentUpdate)`；返回当前 ID。
- `EndUpdate`：`dec(FCurrentUpdate)`。
- **直接调用** `DrawTriangle/DrawRect/FillPoly` 每次都会 `NewWriterBuffer`，即每次调用独立批次。
- **包在 `BeginUpdate/EndUpdate` 内**时，所有绘制共享同一 ID：重叠像素只混合一次。字体绘制就是靠这个避免相邻字形边缘重复叠加。

### 1.4 采样与混合

`FillFragment` 三种模式：

| 模式 | 行为 |
|---|---|
| `fsSolid` | `dst.A := max(dst.A, src.A)`，再 `BlendMem(src, dst)` |
| `fsNearest` | `ComputeBlend(Self, ComputeNearest(...), tex.MasterAlpha, dst)` |
| `fsLinear` | `ComputeBlend(Self, ComputeLinear(...), tex.MasterAlpha, dst)` |

默认 `Vertex_ComputeBlend`：
```pascal
dst.A := max(dst.A, src.A);          // 先抬升目标 alpha
if M >= $FF then BlendMem(src, dst)  // 全强度
else BlendMemEx(src, dst, M);        // 按 master alpha 加权
```

默认 `Vertex_ComputeNearest`：
```
u = TexCoordWrapRepeat(X); v = TexCoordWrapRepeat(Y)
像素 = Sampler.FastPixel[clamp(trunc(u*W),0,W-1), clamp(trunc(v*H),0,H-1)]
```

默认 `Vertex_ComputeLinear`：
```
双线性四个邻像素 → 每通道加权 → RColorF
边界不足 2×2 时退化为最近邻
```

契约：
- `LockSamplerCoord=True` 时，`X/Y` 超出 `[0,1]` 直接返回 **不透明黑** `RColor(0,0,0,$FF)`；这不是透明，几何必须落在 [0,1] 内。
- `LockSamplerCoord=False` 时，`TexCoordWrapRepeat` 做重复平铺。
- `tex.MasterAlpha` 作为 `M` 传给 `ComputeBlend`；`alpha` 参数临时改 `Sampler.MasterAlpha`，绘制后恢复。
- `ComputeNearest/ComputeLinear/ComputeBlend` 是**可替换回调**；字体绘制就是替换这三个回调来读 8 位字形图集。

### 1.5 矩形拆分

`DrawRect` 把四边形拆成两个三角形，对角线是 **LeftBottom–RightTop**：

```
三角形 1：LT, RT, LB
三角形 2：LB, RT, RB
```

- 采样四边形与渲染四边形同步拆分，保证纹理映射一致。
- 旋转矩形用 `TV2Rect4.Init(Rect, Angle)` 先算出四个角。
- 两个三角形共享对角线，靠写入缓冲避免对角线重复混合。

### 1.6 多边形填充

`FillPoly(RenVec, cen, Sampler)`：
- 以 `cen` 为扇心，对 `(cen, P[i], P[i-1])` 逐个三角形光栅化。
- 不给 `cen` 时用 `RenVec.Centroid`。
- 采样版要求 `SamVec.Count = RenVec.Count`，否则 `RaiseInfo('vertex error')`。
- **适用性**：凸多边形/星形多边形正确；一般凹多边形可能出现扇形重叠（重叠处因写入缓冲只混合一次，但几何覆盖仍可能错）。

### 1.7 使用范式

```pascal
var
  v: TRasterVertex;
begin
  v := dst.Vertex;
  v.BeginUpdate;
  try
    v.DrawRect(
      TV2Rect4.Init(RectV2(0, 0, src.Width, src.Height), 0),  // 采样区
      TV2Rect4.Init(RectV2(10, 10, 110, 110), 30),           // 渲染区 + 旋转
      src, True, 1.0);
  finally
    v.EndUpdate;
  end;
end;
```

---

## 第 2 章 `TSequenceMemoryRaster`：序列帧图集

### 2.1 模型

```pascal
TSequenceMemoryRaster = class(TMRaster)
  FTotal: Integer;   // 帧数，默认 1
  FColumn: Integer;  // 列数，默认 1
  property Total, Column;
end;
```

- 一张 `Width×Height` 的大图，按 `Column` 列、`ceil(Total/Column)` 行切成网格，每格一帧。
- `Clear/SetSize/Reset` 都会把 `Total/Column` 重置为 1。
- `Assign` 复制普通像素；源也是序列时复制 `Total/Column`。

### 2.2 帧矩形公式

```pascal
if Total <= 1: 返回整图
Column := Min(Column, Total)
colIdx := index mod Column
rowIdx := index div Column
Row := ceil(Total / Column)
FrameW := Width div Column
FrameH := Height div Row
Rect := (colIdx*FrameW, rowIdx*FrameH, (colIdx+1)*FrameW, (rowIdx+1)*FrameH)
```

**注意**：
- 宽/高不能整除时，**右侧/底部余数像素被丢弃**，不参与任何帧。
- `index` 越界会被钳制到 `[0, Total-1]`，不报错。
- `Column > Total` 会被钳制为 `Total`。
- `FrameWidth/FrameHeight` 取第 0 帧的宽高。

### 2.3 帧导出

```pascal
procedure ExportSequenceFrame(index: Integer; output: TMRaster);
```
- `output.SetSize(FrameW, FrameH)`；
- `BlockTransfer(output, 0,0, output.BoundsRect, Self, FrameRect, dmOpaque)`。

### 2.4 序列变换

| 方法 | 语义 |
|---|---|
| `ReverseSequence(output)` | 倒序复制所有帧；输出尺寸同输入 |
| `GradientSequence(output)` | 正序 + 倒序拼成 `Total*2` 帧，单行排列；输出宽 `FrameW*(Total*2)` |

### 2.5 序列化

`SaveToSequenceStream`：
- `Total > 1`：写 `Word($8888)` + `Total:Integer` + `Column:Integer` + `SaveToZLibCompressStream` 的大图。
- `Total = 1`：直接走普通 `SaveToStream`，**没有 $8888 头**。

`LoadFromStream`：
- 先读 2 字节 `hflag`；不是 `$8888` 就回退位置，按普通 raster 读，`Total=Column=1`。
- 是 `$8888` 就读 `Total/Column`，再读 zlib 大图，最后恢复 `FTotal/FColumn`（因为 `SetSize` 会重置）。

`CanLoadStream`：只探测头部，不消费流。

### 2.6 构建

```pascal
function BuildSequenceFrame(bmp32List: TCore_ListForObj; Column: Integer; Transparent: Boolean): TSequenceMemoryRaster;
```
- 把一组 `TMRaster` 按 `Column` 列拼成序列图集。
- `Transparent=True` 时背景透明，否则按不透明处理。
- 列表中的 raster 不被接管，调用方负责释放。

---

## 第 3 章 ZDB2：把像素搬到磁盘

### 3.1 两个层次

```mermaid
flowchart TB
  A[TRasterSerialized<br/>面向 TMRaster 的门面]
  B[TZDB2_Core_Space<br/>块存储/加密/扩容]
  C[TZDB2_Raster<br/>单个 ID 的懒加载记录]
  D[TZDB2_List_Raster<br/>ID 列表 + 超时回收]
  A --> B
  C --> B
  D --> C
```

- `TRasterSerialized`：给 `TMRaster` 用的“写盘/读回”接口，内部一个 `TZDB2_Core_Space`。
- `TZDB2_Raster`：一个 ID 对应一张图；`Data` 懒加载，`Flush` 写回并释放内存。
- `TZDB2_List_Raster`：管理多个 `TZDB2_Raster`，按 `TimeOut` 自动 `Flush` 冷数据。

### 3.2 `TRasterSerialized` 构造

| 构造 | 行为 | 文件生命周期 |
|---|---|---|
| `Create(stream)` | **先把 stream.Size 设为 0**，再建 ZDB2 | 不自动删 |
| `Create_To_File(fn)` | 创建/截断文件 | 不自动删 |
| `Create_To_Directory(dir, prefix)` | 在目录下生成随机 `prefixXXXX.ZDB2` | **析构时自动删** |

默认：
- `FZDB2.Mode = smBigData`
- `FZDB2_Block = $FFFF`
- `FZDB2_Delta = 500MB`（空间不足时一次追加 500MB）
- `Pixel_Model = rspmBGRA`
- `AutoFreeStream` 由 `FIOHnd.AutoFree` 决定
- 全局 `RasterSerialized_Instance_Pool` 持有所有实例（弱引用，析构时移除）

> `Create(stream)` 会清空传入流！不要拿一个还有数据的流去构造。

### 3.3 写盘 `Write(R)`

```mermaid
flowchart TB
  A[检查 R 非空] --> B[填头 Width/Height/siz/UsedAGG/Pixel]
  B --> C[若已有旧 ID，先 RemoveData]
  C --> D[序列化像素到 TMem64]
  D --> E[FZDB2.WriteData 得到新 ID]
  E --> F[CloseVertex / FreeAgg / FreeMemory FBits]
  F --> G[R.FSerialized_ID := 新 ID<br/>R.FSerialized_Size := siz]
```

- 头部 `TRasterSerializedHeader`：`Width,Height:Integer; siz:Int64; UsedAGG:Boolean; Pixel:TRasterSerialized_Pixel_Model`。
- `rspmBGRA`：直接写 4 字节/像素。
- `rspmBGR`：写 3 字节/像素，**丢弃 alpha**；读回时 `RGB2RGBA` 把 A 设为 255。
- 写成功后立即释放 `FBits`，raster 进入“已序列化、无像素”状态。
- 写失败不释放内存，ID 不变。

### 3.4 读回 `Read(R)`

- 若 `FSerialized_ID < 0` 直接返回 0。
- 先 `CloseVertex/FreeAgg`，再读 ZDB2 数据。
- 按头里的 `Width/Height` **重新分配 4 字节/像素**（即使存的是 BGR）。
- `rspmBGRA` 直接拷贝；`rspmBGR` 逐像素 `RGB2RGBA`。
- `UsedAGG=True` 时读回后 `OpenAgg`。
- 读回后 `FFreeBits=True`，`FSerialized_Size` 更新。

### 3.5 `TMRaster` 侧 API

| 方法 | 语义 |
|---|---|
| `SerializedAndRecycleMemory(RSeri)` | 切换引擎（若旧引擎不同且当前为空，先读回），再 `Write` |
| `SerializedAndRecycleMemory()` | 用当前引擎 `Write` |
| `UnserializedMemory(RSeri)` | 引擎必须匹配，否则 `RaiseInfo('error')`；再 `Read` |
| `UnserializedMemory()` | 当前引擎 `Read` |
| `RecycleMemory()` | 只释放自有 `FBits`，不写盘 |
| `Is_Serialized()` | `engine<>nil and ID>=0` |
| `Get_Serialized_Size()` | 读头部 `siz`（不加载像素） |
| `ReadyBits` | **懒加载入口**：`FBits=nil` 且 `ID>=0` 时自动 `UnserializedMemory` |
| `ResetSerialized` | 先 `ReadyBits`，再清引擎/ID/历史 |
| `Safe_ResetSerialized` | 先 `Engine.Remove(Self)`，再清状态；**不保证像素已读回** |

**关键联动**：
- `Pixel/Bits/ScanLine` 等访问会触发 `ReadyBits`，所以“已序列化”的 raster 仍可透明使用，代价是一次磁盘读。
- `FastBits/DirectBits` 不触发 `ReadyBits`，序列化后为 `nil`。
- `Serialized_ID` 在 `TMRaster` 私有字段，外部只能通过 `Is_Serialized` 判断。

### 3.6 `TZDB2_Raster` / `TZDB2_List_Raster`

`TZDB2_Raster`：
- `Data` 属性懒加载：`FData=nil` 时 `NewRaster + Load`。
- `Load` 从 `CoreSpace.ReadData` 读流，再 `FData.LoadFromStream`。
- `Flush`：若 `IsChanged` 或 `ID<0`，`SaveToStream` 后 `WriteData`，旧 ID `RemoveData`；最后释放 `FData`。
- `Progress`：`Keep<=0` 且超过 `TimeOut` 就 `Flush`（`TimeOut` 默认 5 秒）。
- `RecycleMemory`：只释放内存，不写盘（未保存的修改会丢）。
- `Remove`：删 ID + 释放内存。

`TZDB2_List_Raster`：
- `Create(Raster_Class, OnCreate, TimeOut, Stream, OnlyRead, DeltaSpace, BlockSize, Cipher)`。
- `NewData/NewDataFrom(ID)` 创建记录。
- `Flush(flush_core_space)` 批量写回；`ExtractTo(Stream)` 导出整个空间。
- `Push_To_Recycle_Pool/Free_Recycle_Pool` 管理回收池。
- `DoNoSpace`：空间不足时 `Fast_AppendSpace(DeltaSpace, BlockSize)` 扩容。

### 3.7 使用范式

```pascal
var
  eng: TRasterSerialized;
  r: TMRaster;
begin
  eng := TRasterSerialized.Create_To_Directory('<workspace>', 'thumb_');
  try
    r := NewRasterFromFile('big.png');
    eng.Write(r);                 // 像素落盘，r.FBits 被释放
    // ... 此时 r 仍可 Pixel 访问，会自动读回 ...
    r.ReadyBits;                  // 显式读回
    r.SaveToPNGFile('out.png');
    DisposeObject(r);
  finally
    DisposeObject(eng);           // 临时 .ZDB2 文件自动删除
  end;
end;
```

---

## 第 4 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| `TRasterSerialized.Create(已有数据的流)` | 流被清空 | 用新流/文件构造 |
| `rspmBGR` 存带 alpha 的图 | alpha 丢失，读回全不透明 | 需要 alpha 用 `rspmBGRA` |
| `SerializedAndRecycleMemory` 后继续 `FastBits` | `FBits=nil`，崩溃 | 用 `Bits`/`Pixel` 触发 `ReadyBits` |
| `UnserializedMemory(别的引擎)` | `RaiseInfo('error')` | 引擎必须匹配 |
| `Safe_ResetSerialized` 后以为像素还在 | 可能已释放且未读回 | 先 `ReadyBits` 或 `ResetSerialized` |
| `TZDB2_Raster.RecycleMemory` 后继续用 `Data_Direct` | 未保存修改丢失 | 先 `Flush` |
| `TSequenceMemoryRaster` 宽高不能整除 | 右侧/底部像素被丢 | 设计尺寸为 `Column×FrameW`、`Row×FrameH` |
| 序列图 `Total=1` 却按 `$8888` 解析 | 头错位 | `CanLoadStream` 先探测 |
| `FillPoly` 传凹多边形 | 扇形重叠/覆盖错误 | 先三角化，或只用凸/星形 |
| `DrawRect` 后相邻矩形接缝重复混合 | 接缝颜色偏深 | 包 `BeginUpdate/EndUpdate` |
| `LockSamplerCoord=True` 且采样越界 | 得到不透明黑边 | 保证几何在 [0,1] |
| 多线程共享一个 `TRasterVertex` | 写缓冲/窗口竞争 | 每线程独立 raster 或加锁 |

| 现象 | 根因 | 修正 |
|---|---|---|
| 贴图旋转后锯齿 | 最近邻采样 | `bilinear_sampling=True` |
| 贴图边缘黑边 | 采样越界返回不透明黑 | 收缩采样区半像素，或 `LockSamplerCoord=False` |
| 两个三角形对角线有缝 | 浮点舍入/填充规则 | 用同一四边形拆分的两个三角形，不要手动拼 |
| 序列帧播放错位 | `Column` 与 `Total` 不匹配 | `Row=ceil(Total/Column)`，尺寸按帧整除 |
| ZDB2 文件越来越大 | 每次 `Write` 生成新 ID，旧 ID 未删 | `Write` 内部会删旧 ID；检查是否多引擎混用 |
| 读回图变黑白/无 alpha | `rspmBGR` | 改 `rspmBGRA` |
| ZDB2 空间不足异常 | `Delta` 太小 | 调大 `ZDB2_Delta` 或 `Block` |

---

## 第 5 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `FillFragment` 的 `M` 参数类型 | `Vertex.inc` | 形参是 `TRColor`，实际传 `MasterAlpha` 数值 | 视为“0..255 的强度值” |
| 并行光栅化的分块策略 | `RasterizeTriangle` 的 `$IFDEF Parallel` | 未逐行读分块边界 | 需要性能复现时回查 |
| `TZDB2_Core_Space` 的加密/压缩 | `Z.ZDB2` | 本分册未展开 | 见 ZDB2 专门文档 |
| `TZDB2_List_Raster.Progress` 的调用方 | `Z.ZDB2.Raster.pas` | 需外部定时调用还是内部线程 | 回查 ZDB2 线程队列 |
| `GradientSequence` 的 `Total` 语义 | `SequenceClass.inc` | 输出 `Total=Total*2`，但 `Column` 也叫 `Total*2` | 以代码为准 |
| `BuildSequenceFrame` 的 `Transparent` 细节 | `API.inc` | 背景色/alpha 处理未逐行读 | 需要精确时回查 |

---

## 结语

- **一句话**：`TRasterVertex` 是“1/16 子像素 + 左上填充 + 写入缓冲”的软光栅器；`TSequenceMemoryRaster` 是“网格精灵表”；`TRasterSerialized` 是“像素写盘、按需读回”的内存回收器。
- **已纠正的常见幻觉**：
  - “`DrawRect` 对角线是 LT–RB” ❌（是 LB–RT）。
  - “每次 `DrawTriangle` 都会重新混合共享边” ❌（同一 `BeginUpdate` 批次只写一次）。
  - “序列图按 `Total` 自动算列” ❌（`Column` 必须显式给）。
  - “ZDB2 是普通文件格式” ❌（是块存储空间 + 记录 ID）。
  - “`rspmBGR` 保留 alpha” ❌（丢弃，读回 A=255）。
  - “`RecycleMemory` 会保存” ❌（只释放，不写盘）。
- **给 AI 的使用规则**：
  1. 批量绘制先 `BeginUpdate`。
  2. 采样区留半像素，避免越界黑边。
  3. 序列尺寸按 `Column×FrameW` 设计。
  4. 需要 alpha 就用 `rspmBGRA`。
  5. 访问已序列化 raster 用 `Bits/Pixel`，不要用 `FastBits`。
