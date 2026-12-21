# MemoryRaster 知识库 · 类型与内存模型

> **覆盖**：`Z.MemoryRaster.pas`（interface 全部公开类型与 `TMRaster` 公开成员）、`Z.MemoryRaster.RasterClass.inc`（生命周期/内存/像素访问）、`Z.MemoryRaster.API.inc`（颜色构造与转换）。
> **承诺**：本文给出每个字段的所有权、每个像素访问入口的边界行为、每种颜色值的真实字节序；照此使用不需要再读源码。
> **不覆盖**：绘制算法细节（见 `02_MemoryRaster_绘制与采样.md`）、形态学（见 `03`）、字体（见 `04`）、ZDB2 序列化（见 `05`）。

---

## 第 0 章 快速定位

`TMRaster` 是这套图形栈的 **CPU 位图容器**，同时是一个“懒加载外观”：

```mermaid
flowchart TB
  TMR[TMRaster]
  TMR --> BITS[FBits: PRColorArray<br/>Width*Height*4 字节]
  TMR --> SERI[FSerialized_Engine: TRasterSerialized<br/>ZDB2 分片存储]
  TMR --> AGG[FAgg: TMemoryRaster_Agg2D<br/>矢量绘制后端]
  TMR --> AGGI[FAggImage: TMemoryRaster_AggImage<br/>AGG 像素视图]
  TMR --> VERT[FVertex: TRasterVertex<br/>仿射/透视采样]
  TMR --> FONT[FFont: TFontRaster<br/>字体光栅]
  TMR --> USER[UserObject/UserData/UserText/Extra<br/>业务附带数据]
```

它 **不是**：
- 不是引用计数对象；`TMRaster` 继承 `TCore_Object_Intermediate`，用 `DisposeObject` 释放，不用 `Free`（Delphi 下 `Free` 也可，但统一用 `DisposeObject`）。
- 不是线程安全的像素容器；并行只体现在部分算法的 `Parallel` 开关，不保护并发写同一像素。
- 不是“像素一定是 RGBA 顺序”的容器；真实字节序见第 1 章。

---

## 第 1 章 颜色编码真相（最重要）

### 1.1 `TRColor` 的真实布局

```pascal
TRColor = TAggPackedRgba8;         // 本质是 Cardinal（32 位无符号）
TRColorEntry = TBGRAColorEntry;    // 变体记录
TBGRAColorEntry = packed record
  case Byte of
    0: (B, G, R, A: Byte);
    1: (BGRA: TRasterColor);
    2: (buff: array [0 .. 3] of Byte);
    3: (BGR: TBGR; BGR_Alpha: Byte);
end;
```

因此在小端机上：

| 视图 | 字节 0 | 字节 1 | 字节 2 | 字节 3 | 数值（十六进制） |
|---|---|---|---|---|---|
| `TRColorEntry.B/G/R/A` | B | G | R | A | `$AARRGGBB` |
| `TRColorEntry.buff[0..3]` | B | G | R | A | 同上 |
| `TRColorEntry.BGRA` | 作为整体 | | | | `$AARRGGBB` |

**结论：`TRColor` 的内存顺序是 B,G,R,A（也就是通常说的 BGRA），不是 RGBA。**
`RColor(R,G,B,A)` 会分别写入 `TRColorEntry.R/G/B/A` 字段，所以数值是 `$AARRGGBB`，内存是 B,G,R,A。

### 1.2 `TAggRgba8` 是另一种布局

```pascal
TAggRgba8 = record
  case Integer of
    0: (ABGR: TAggPackedRgba8);
    1: (r, g, b, a: Byte);
    2: (Bytes: array [0 .. 3] of Byte);
end;
```

在小端机上，`r,g,b,a` 位于字节 0..3，所以 **内存是 R,G,B,A，数值是 `$AABBGGRR`**。字段名 `ABGR` 描述的是“从高字节到低字节”的阅读顺序，不是内存顺序。

### 1.3 两种布局的桥接

```pascal
function AggColor(const Value: TRColor): TAggColorRgba8;
begin
  Result.R := TRColorEntry(Value).R;   // TRColor 的 R 在字节 2
  Result.G := TRColorEntry(Value).G;
  Result.B := TRColorEntry(Value).B;   // TRColor 的 B 在字节 0
  Result.A := TRColorEntry(Value).A;
end;
```

它 **按字段名逐通道复制**，因此同时完成了字节序交换：`TRColor`（B,G,R,A）→ `TAggRgba8`（R,G,B,A）。反向函数 `AggColor(TAggColorRgba8): TRColor` 做同样的事。

### 1.4 三个容易混淆的 API

| API | 行为 | 结果布局 |
|---|---|---|
| `Pixel[X,Y]`（默认属性） | 直接读写 `TRColor` | B,G,R,A |
| `PixelBGRA[X,Y]` | 读时 `RGBA2BGRA`，写时 `BGRA2RGBA`（交换 R/B 字段） | R,G,B,A（相对 `Pixel` 交换了红蓝） |
| `AggColor(TRColor)` | 逐字段复制到 `TAggRgba8` | R,G,B,A |
| `AggColor(TAggColorRgba8)` | 逐字段复制到 `TRColor` | B,G,R,A |

**记忆法**：`TRColor` 是“Windows 的 BGRA”；`TAggRgba8` 是“AGG 的 RGBA”；`PixelBGRA` 是“把当前值当成 RGBA 来读写”的兼容入口。名字里的 BGRA/RGBA 描述的是 **目标惯例**，不是当前存储。

### 1.5 预乘与透明

- `RAlphaColor(C, A)`：把 R/G/B 乘以 `C.A/$FF`，A 保持不变 → **预乘 alpha**。
- `RAlphaColorF(C, A)`：A 为 0..1 浮点。
- `TMRaster.MasterAlpha`：全局透明度（0..255），在混合时与像素 alpha 共同作用。
- `OuterColor`：绘制到边界外时的填充色，默认 `$00000000`（全透明黑）。
- `DrawMode`/`CombineMode`：控制混合策略（见 `02` 分册）。

---

## 第 2 章 `TMRaster` 字段与所有权

| 字段 | 类型 | 所有者 | 语义 |
|---|---|---|---|
| `FBits` | `PRColorArray` | 由 `FFreeBits` 决定 | 像素缓冲首地址；可能指向外部内存（映射）或 ZDB2 反序列化结果 |
| `FWidth/FHeight` | Integer | 自身 | 像素尺寸；0 表示空 |
| `FFreeBits` | Boolean | 自身 | True = 本对象负责释放 `FBits`；False = 仅借用 |
| `FDrawMode` | `TDrawMode` | 自身 | `dmOpaque/dmBlend/dmTransparent` |
| `FCombineMode` | `TCombineMode` | 自身 | `cmBlend/cmMerge` |
| `FMasterAlpha` | Cardinal | 自身 | 0..255 全局 alpha |
| `FOuterColor` | `TRColor` | 自身 | 边界外颜色 |
| `FAggNeed` | Boolean | 自身 | 是否保持 AGG 后端激活 |
| `FAgg/FAggImage` | 类 | 自身 | 懒创建，`CloseAgg/FreeAgg` 释放 |
| `FVertex` | `TRasterVertex` | 自身 | 懒创建，`CloseVertex` 释放 |
| `FFont` | `TFontRaster` | 自身 | 懒创建/可赋值，`CloseFont` 释放 |
| `FSerialized_Engine` | `TRasterSerialized` | 自身 | ZDB2 序列化引擎；`Safe_ResetSerialized` 解除 |
| `FUserObject` | `TCore_Object` | 自身（DisposeObject） | 业务附带对象 |
| `FUserData` | Pointer | 调用方 | 不自动释放 |
| `FUserText/Token/Variant/Int/ID` | 值类型 | 自身 | 业务标签 |
| `FExtra` | `TPascalString_Hash_Pool` | 自身 | 懒创建 |

### 2.1 构造默认值（源码事实）

构造函数的真实默认值：

```pascal
FDrawMode := dmBlend;       // 注意：不是 dmOpaque
FCombineMode := cmBlend;
FMasterAlpha := $FF;
FOuterColor := $00000000;
FFreeBits := False; FBits := nil; Width := 0; Height := 0;
LocalParallel := True;
```

> **陷阱**：属性声明写的是 `property DrawMode ... default dmOpaque`，但构造函数实际赋 `dmBlend`。以构造函数为准；不要依赖 `default` 指令做“未初始化”判断。

---

## 第 3 章 生命周期与内存

### 3.1 `ReadyBits`

```pascal
procedure TMRaster.ReadyBits;
begin
  FActivted := True;
  if (FBits = nil) and (Width > 0) and (Height > 0) and
     (FSerialized_ID >= 0) and (FSerialized_Engine <> nil) then
    UnserializedMemory();
end;
```

- 作用：若像素被 ZDB2 回收/尚未加载，则从序列化引擎取回。
- 所有“安全访问”入口（`Bits`、`Pixel`、`PixelPtr`、`ScanLine`）都会间接触发它。
- `FastBits/DirectBits` **不会**触发；若当前是序列化状态，它们可能是 `nil`。

### 3.2 `SetWorkMemory`（内存映射）

```pascal
procedure SetWorkMemory(Forever: Boolean; WorkMemory: Pointer; NewWidth, NewHeight: Integer);
```

| 参数 | 行为 |
|---|---|
| `WorkMemory = nil` | 释放旧内存，`FFreeBits := True`，尺寸设为 NewWidth/NewHeight，像素未分配（延迟） |
| `Forever = True` | 接管外部内存：`FFreeBits := True`，析构时 `FreeMemory(FBits)` |
| `Forever = False` | 仅借用：`FFreeBits := False`，不释放；**必须保证外部内存活得比本对象久** |

重载 `SetWorkMemory(Forever, raster)` 会把 `raster.Bits` 交给本对象；当 `Forever=True` 时，源 `raster.FBits := nil`，相当于 **移动** 像素所有权。

`IsMemoryMap` 的判定是 `(Width>0) and (Height>0) and (not FFreeBits)`；它无法区分“借用”与“Forever=False 的映射”，也无法区分“Forever=True 的接管”。需要精确判断请用 `IsMapFrom`（比较指针）。

### 3.3 `SetSize`

- `SetSize(NewWidth, NewHeight)`：
  - 若尺寸相同且已有自有内存 → 直接返回（不重分配、不清空）。
  - 否则 `CloseVertex`、`FreeAgg`、`RecycleMemory`，重新 `GetMemory`，尺寸更新，`DoChange`。
  - **不保留旧像素**。
- `SetSize(..., ClearColor)`：分配后整幅填充 ClearColor。
- 浮点/向量/矩形重载内部 `Round` 后调用整数版。

### 3.4 `Reset` / `DiscardMemory` / `Clear`

| 方法 | 行为 |
|---|---|
| `Reset` | 释放 Font/Vertex/Agg，`RecycleMemory`，`FFreeBits := True`，尺寸归零，`Safe_ResetSerialized`，`DoChange` |
| `DiscardMemory` | 释放 Font/Vertex/Agg，`FBits := nil`，`FFreeBits := True`，尺寸归零，`Safe_ResetSerialized`（不调用 `DoChange`） |
| `Clear` | `Clear($FF000000)`：用不透明黑填充整幅；空图直接返回 |
| `Clear(FillColor_)` | `FillRColor` 整幅填充并 `DoChange` |
| `RecycleMemory` | 若 `FBits` 自有则 `FreeMemory` 并置 nil；返回释放字节数 |

> `Clear` 的 `$FF000000` 在 `TRColor` 布局下是 B=0,G=0,R=0,A=255，即 **不透明黑**。

### 3.5 `Assign` / `Clone` / `CreateMapping` / `SwapInstance`

| 方法 | 语义 | 是否共享像素 |
|---|---|---|
| `Assign(sour)` | `Reset` 后按源尺寸重新分配并 `CopyRColor` 整幅；复制 `DrawMode/CombineMode/MasterAlpha/OuterColor/FAggNeed` | 否，深拷贝 |
| `Clone` | `NewRaster` + `Assign(Self)` | 否 |
| `CreateMapping` | `NewRaster` + `SetWorkMemory(Self)`（Forever=False） | 是，视图 |
| `SwapInstance(dest, Swap_Serialized_)` | 交换像素指针/尺寸/所有权/混合参数；可选交换 ZDB2 序列化状态 | 交换后两对象各自拥有原对方的缓冲 |
| `BitsSame(sour)` | 指针相同且尺寸相同 | 仅比较，不复制 |

**`Assign` 不复制**：`UserObject/UserData/UserText/UserToken/UserVariant/UserInt/UserID/Extra/Font/Vertex/Agg`。需要业务标签时手动复制。

---

## 第 4 章 像素访问矩阵

| 入口 | 越界行为 | 触发 `ReadyBits` | 布局/说明 |
|---|---|---|---|
| `Pixel[X,Y]`（默认） | `PixelPtr` 内部 `ClampInt` 到 `[0,Width-1]/[0,Height-1]` | 是 | `TRColor`（B,G,R,A） |
| `FastPixel[X,Y]` / `PixelFast` / `DirectPixel` / `PixelDirect` | **不检查**，直接 `FBits^[X + Y*Width]` | 否 | 调用方保证边界 |
| `PixelPtr[X,Y]` | 钳制坐标 | 是 | 返回 `PRColor` |
| `FastPixelPtr[X,Y]` | 不检查 | 否 | 返回 `PRColor` |
| `PixelBGRA[X,Y]` | 经 `Pixel`，钳制 | 是 | 读写时交换 R/B |
| `PixelRed/Green/Blue/Alpha` | 经 `PixelPtr`，钳制 | 是 | 单通道字节 |
| `PixelGray` | 经 `Pixel`，钳制 | 是 | `RColor2Gray`（R/G/B 平均） |
| `PixelGrayS/D` | 同上 | 是 | 0..1 浮点 |
| `PixelF[X,Y]` | 浮点坐标，内部取整/钳制 | 是 | `TGeoFloat` 坐标 |
| `PixelVec[v2]` | 向量坐标 | 是 | `TVec2` |
| `PixelLinear[X,Y]` / `PixelLinearMetric` | 双线性采样 | 是 | 需要平滑时用 |
| `ScanLine[Y]` | **不钳制 Y**，直接 `@Bits^[Y*Width]` | 是 | 行首指针；Y 必须 0..Height-1 |
| `Bits` | — | 是 | 整幅首地址 |
| `DirectBits` / `FastBits` | — | 否 | 原始 `FBits`，可能 nil |

**坐标语义**：`Width0 = Width - 1`，`Height0 = Height - 1`；浮点坐标 `0..Width0` 覆盖整幅。

### 4.1 行/列与索引

像素索引公式：`Index = X + Y * Width`。`ScanLine[Y]` 指向 `Bits^[Y*Width]`，即第 Y 行第 0 列。

### 4.2 直接内存操作的契约

- `CopyRColor(src, dst, count)` 按 `TRColor` 逐像素拷贝，**不做 alpha 处理**。
- `FillRColor(dst, count, color)` 逐像素写入，**不做混合**。
- 需要混合时用 `BlendMem`/`Draw`/`FillRect` 等绘制 API（见 `02`）。

---

## 第 5 章 懒加载桥接对象

### 5.1 AGG 后端

| 成员 | 行为 |
|---|---|
| `AggImage` | 懒创建 `TMemoryRaster_AggImage`（`TAgg2DImage` 子类），把 `Bits` 作为 AGG 渲染缓冲 |
| `Agg` | 懒创建 `TMemoryRaster_Agg2D`（`TAgg2D` 子类），提供矢量绘制 |
| `OpenAgg` | 手动打开，`FAggNeed := True` |
| `CloseAgg` | 释放 AGG 对象，`FAggNeed := False` |
| `FreeAgg` | 强制释放（不改 `FAggNeed`？以源码为准：释放实例） |
| `AggActivted` | 是否已激活 |
| `AggImage` 的像素格式 | 由 `TMemoryRaster_AggImage` 内部决定；通常对应 RGBA/BGRA，需看 `Z.MemoryRaster.Agg.inc` |

> 重要：`AggColor` 的转换说明见 1.3。不要把 `TRColor` 直接强转成 `TAggColorRgba8`，必须走 `AggColor`。

### 5.2 Vertex / Font

- `OpenVertex` 创建 `TRasterVertex`，用于仿射/透视采样；`CloseVertex` 释放。
- `OpenFont` 创建 `TFontRaster`；`Font` 属性可读写，赋值为 nil 时释放。
- 两者都在 `SetSize/Reset/DiscardMemory/SetWorkMemory` 时被关闭/重建。

---

## 第 6 章 列表、池与二维矩阵

| 类型 | 语义 |
|---|---|
| `TMR_Pool` | `TBig_Object_List<TMRaster>`，非线程安全对象池 |
| `TMR_Critical_Pool` / `TMR_CPool` | `TCritical_Big_Object_List<TMRaster>`，带锁池 |
| `TMR_List` | `TGenericsList<TMRaster>` + `TCritical`；`AutoFreeRaster` 控制 `Clear/Delete` 是否释放元素 |
| `TMR_List_Hash_Pool` | 字符串 → `TMR_List` 的哈希池；`AutoFreeRaster` 控制值释放 |
| `TMR_2D_Matrix` | `TMR_List` 的二维矩阵；`AutoFree_MR_List` 控制内层列表释放 |
| `TByteRasterList` | `TByteRaster` 列表，支持 `SaveToStream/LoadFromStream` |

**契约**：
- `TMR_List.Clear` 在 `AutoFreeRaster=True` 时逐个 `DisposeObject`；`Delete(index)` 同理。
- `TMR_2D_Matrix.Clear` 在 `AutoFree_MR_List=True` 时释放内层 `TMR_List`。
- 池只负责复用/释放，不负责重置内容；从池取出后应 `Reset` 或 `SetSize`。

---

## 第 7 章 序列化与 ZDB2（概览）

`TRasterSerialized` 负责把 `TMRaster` 的像素写入 ZDB2 分片存储，并把内存回收：

| 成员 | 语义 |
|---|---|
| `SerializedAndRecycleMemory` | 序列化并释放像素，返回字节数 |
| `UnserializedMemory` | 从存储取回像素 |
| `Is_Serialized` | 是否处于已序列化（无像素）状态 |
| `Serialized_Size` | 存储占用 |
| `RecycleMemory` | 仅释放内存，不序列化 |
| `ResetSerialized` | 解除序列化关联（不删存储） |
| `Safe_ResetSerialized` | 先从引擎 `Remove(Self)` 再解除 |

细节见 `05_MemoryRaster_顶点_序列_ZDB2.md`。本节只需记住：**访问像素前 `ReadyBits` 会自动取回；直接 `FastBits` 可能拿到 nil。**

---

## 第 8 章 完整使用范式

### 8.1 创建/填充/读写

```pascal
var
  mr: TMRaster;
begin
  mr := NewRaster();                 // 工厂函数，返回 TMRaster
  mr.SetSize(640, 480, RColor(0, 0, 0, 255));
  mr.Pixel[10, 20] := RColor(255, 0, 0, 255);     // 安全，越界钳制
  mr.FastPixel[11, 20] := RColor(0, 255, 0, 255); // 快，必须保证边界
  mr.Clear(RColor(32, 32, 32, 255));
  DisposeObject(mr);
end;
```

### 8.2 克隆与映射

```pascal
var
  a, b, view: TMRaster;
begin
  a := NewRaster(); a.SetSize(100, 100, RColor(255, 255, 255, 255));
  b := a.Clone;          // 深拷贝，独立像素
  view := a.CreateMapping; // 共享像素，a 必须先于 view 存活
  view.Pixel[0, 0] := RColor(0, 0, 0, 255); // 会改到 a
  DisposeObject(view);
  DisposeObject(b);
  DisposeObject(a);
end;
```

### 8.3 接管外部缓冲

```pascal
var
  buf: array of TRColor;
  mr: TMRaster;
begin
  SetLength(buf, 64 * 64);
  mr := NewRaster();
  mr.SetWorkMemory(True, @buf[0], 64, 64); // 接管；mr 析构会 FreeMemory(buf)
  // 注意：buf 是动态数组，不能用 FreeMemory 释放！
  // 正确做法是用 GetMemory 分配的裸缓冲，或 Forever=False 只借用。
end;
```

> 动态数组的内存不能交给 `FreeMemory`。要么 `GetMem` 分配，要么 `SetWorkMemory(False, ...)` 并保证数组生命周期。

### 8.4 与 AGG 的颜色桥接

```pascal
var
  c: TRColor;
  ac: TAggColorRgba8;
begin
  c := RColor(255, 0, 0, 255);  // TRColor: B=0,G=0,R=255,A=255
  ac := AggColor(c);            // TAggRgba8: r=255,g=0,b=0,a=255
  // 不要写 ac := TAggColorRgba8(c)；那是强转，字节序不会交换
end;
```

---

## 第 9 章 反例集

| 反例 | 后果 | 正确做法 |
|---|---|---|
| `mr.FastPixel[x,y]` 不检查边界 | 越界读写/崩溃/踩内存 | 用 `Pixel` 或自行判断 `InHere` |
| `mr.Bits` 后长期缓存指针，再 `SetSize` | 指针失效 | 每次访问前重新取 `Bits`，或先 `SetSize` 再取 |
| `mr.Assign(src)` 后修改 `mr.UserText` 期望同步 | 不会同步 | 手动复制用户字段 |
| `SetWorkMemory(True, @dynamicArray[0], ...)` | 析构时 `FreeMemory` 动态数组 → 堆破坏 | 用 `GetMemory` 裸缓冲，或 `Forever=False` |
| `CreateMapping` 的 view 比源活得久 | 悬空指针 | 保证源先分配、后释放 |
| `ScanLine[-1]` 或 `ScanLine[Height]` | 越界 | Y 必须 `0..Height-1` |
| 把 `TRColor` 直接赋给 `TAggRgba8` | 红蓝颠倒 | 用 `AggColor` |
| 认为 `DrawMode` 默认 `dmOpaque` | 混合结果与预期不符 | 构造默认是 `dmBlend`，需要不透明请显式设 `dmOpaque` |

---

## 第 10 章 常见错误对照表

| 现象 | 根因 | 修正 |
|---|---|---|
| 图像整体偏红/偏蓝 | `TRColor` 与 `TAggRgba8` 混用 | 用 `AggColor` 转换 |
| 透明区域发黑 | 预乘 alpha 处理错误 | 非预乘数据不要走 `*Pre` 像素格式；检查 `RAlphaColor` |
| `FastPixel` 偶发崩溃 | 坐标越界/`FBits=nil` | 先 `ReadyBits`，再检查边界 |
| `SetSize` 后图像变黑 | `SetSize` 不保留旧像素 | 用 `SetSize(..., ClearColor)` 或先 `Clone` 再缩放 |
| `Clone` 后修改副本影响原图 | 误用 `CreateMapping` | 深拷贝用 `Clone/Assign` |
| `DisposeObject(mr)` 后仍访问 | 已释放 | 置 nil，检查所有权 |
| 内存泄漏 | `SetWorkMemory(True, ...)` 后又手工释放 | 所有权唯一：谁 `FFreeBits=True` 谁释放 |
| ZDB2 场景下 `FastBits` 为空 | 未 `ReadyBits` | 用 `Bits` 或显式 `UnserializedMemory` |

---

## 第 11 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `FreeAgg` 是否修改 `FAggNeed` | `RasterClass.inc` | 未逐行确认；`CloseAgg` 明确置 False | 需要彻底关闭时用 `CloseAgg`；只释放实例用 `FreeAgg` |
| `TRasterVertex` 的采样精度 | `Vertex.inc` | 双线性/透视的边界条件未逐行核对 | 见 `05` 分册；高精度场景回查源码 |
| `TMemoryRaster_AggImage` 的像素格式 | `Z.MemoryRaster.Agg.inc` | 未确认是 RGBA 还是 BGRA 处理器 | 使用 `AggColor`，不要直接强转 |
| `SetWorkMemory(Forever=True, raster)` 的源状态 | `RasterClass.inc` | 源 `FBits` 被置 nil，但 `FFreeBits` 是否改变未确认 | 视为“移动”，源不再可用 |
| `MasterAlpha` 与 `DrawMode` 的组合 | `RasterClass.inc` | 不同绘制函数的混合路径可能不同 | 见 `02` 分册的混合矩阵 |

---

## 结语

- **一句话**：`TMRaster` 是“BGRA 内存 + 懒加载 + AGG 外观”的位图容器；颜色错、崩溃、泄漏，90% 出在第 1、3、4 章的三张表。
- **已纠正的常见幻觉**：
  - “`TRColor` 是 RGBA” ❌ → 内存是 B,G,R,A。
  - “`DrawMode` 默认不透明” ❌ → 构造默认 `dmBlend`。
  - “`Clone` 和 `CreateMapping` 一样” ❌ → 前者深拷贝，后者共享。
  - “`SetSize` 会保留内容” ❌ → 不保留。
  - “`Bits` 总是有效” ❌ → 序列化状态下需 `ReadyBits`。
- **给 AI 的使用规则**：
  1. 任何颜色常量先问“是 `TRColor` 还是 `TAggRgba8`”。
  2. 任何像素指针先问“谁拥有、活多久”。
  3. 任何批量写先问“是否越界、是否需要混合”。
  4. 任何复制先问“深拷贝还是映射”。
  5. 任何尺寸变化先问“旧内容是否要保留”。
