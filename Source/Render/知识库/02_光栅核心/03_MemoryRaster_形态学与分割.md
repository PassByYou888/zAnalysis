# MemoryRaster 知识库 · 形态学、分割与几何重建

> **覆盖**：`TMorphomatics`（浮点灰度形态学）、`TMorphologyBinaryzation`（二值形态学）、`TMorphologySegmentation`（连通域分割）、`TMorphologyPool`（连通域几何）、`TMorphologyRCLines`（游程线检测）、`TMorphExp`（形态学表达式）、两篇 BuildGeometry 论文（V1/V2）。
> **承诺**：给出每个算子的像素语义、核锚点、边界处理、数据结构与几何重建差异；照此可替换阅读 `Morphology*.inc`、`MorphologyExpression.pas` 与两篇论文。
> **前置**：`01_MemoryRaster_类型与内存模型.md`（像素布局）。

---

## 第 0 章 五层结构

```mermaid
flowchart TB
  R[TMRaster<br/>彩色位图]
  G[TMorphomatics<br/>TGeoFloat 灰度图]
  B[TMorphologyBinaryzation<br/>Boolean 二值图]
  S[TMorphologySegmentation<br/>段连通域分割]
  P[TMorphologyPool<br/>单个连通域]
  L[TMorphologyRCLines<br/>游程直线]
  E[TMorphExp<br/>表达式驱动]
  R -->|BuildMorphomatics(mp...)| G
  G -->|Binarization*| B
  B -->|BuildMorphologySegmentation| S
  S -->|Items[]| P
  B -->|BuildLines| L
  E -->|步骤| G/B/S/R
  P -->|BuildGeometryV1/V2| PG[T2DPolygonGraph]
```

**选择规则**：
- 需要连续色调滤波/卷积/直方图 → `TMorphomatics`。
- 需要布尔形状运算/骨架/连通域 → `TMorphologyBinaryzation`。
- 需要“每个区域独立处理/裁剪/轮廓” → `TMorphologySegmentation` + `TMorphologyPool`。
- 需要“用脚本串联处理链” → `TMorphExp`。

---

## 第 1 章 `TMorphomatics`：浮点灰度图

### 1.1 数据模型

```pascal
TMorphomaticsValue = TGeoFloat;                 // 单通道浮点
TMorphomaticsBits  = array[0..MaxInt div SizeOf(TMorphomaticsValue)-1] of TMorphomaticsValue;
```

- 每像素 1 个 `TGeoFloat`（通常 4 或 8 字节，取决于编译器）。
- 索引：`Pixel[X,Y]`，`ScanLine[Y]`，`Bits`。
- 默认 `Pixel` 访问是否钳制？与 `TMRaster` 不同，`GetPixel` 直接索引（未钳制）；调用前必须保证 `InHere`。
- `Parallel` 是 class var，`LocalParallel` 是实例开关；并行只用于只读源 + 独立输出。

### 1.2 构造/尺寸/复制

| 方法 | 契约 |
|---|---|
| `SetSize(W,H)` | 重新分配，不保留旧值 |
| `SetSize(W,H,Value)` | 分配并填充 |
| `SetSizeF/R` | 浮点/矩形重载 |
| `FillValue(v)` | 整幅填充 |
| `FillRandomValue` | 用 MT19937 填 0/1 随机（调试用） |
| `FillValueFromPolygon(Polygon, in, out)` | 多边形内外填充 |
| `Clone/Assign/SwapData` | 深拷贝/赋值/交换 |
| `Scale(k)` | 所有像素乘 k |
| `FitScale(W,H)` | 原地等比缩放（双线性） |
| `FitScaleAsNew(W,H)` | 返回新图 |
| `SaveToStream/LoadFromStream` | 自有二进制格式（先宽高，再浮点数组） |

### 1.3 滤波族（邻域）

| 方法 | 语义 |
|---|---|
| `Average(BoxW,BoxH)` | 均值滤波，窗口 `BoxW×BoxH`，边界钳制 |
| `WeightedAVG(BoxW,BoxH)` | 加权均值（中心权重更高） |
| `GeometricMean(BoxW,BoxH)` | 几何平均 |
| `Median(BoxW,BoxH)` | 中值滤波（排序取中） |
| `Maximum/Minimum(BoxW,BoxH)` | 邻域最大/最小 |
| `MiddlePoint(BoxW,BoxH)` | 邻域中点（(max+min)/2） |
| `TruncatedAVG(BoxW,BoxH,d)` | 截断均值：去掉 d 个极值后平均 |
| `Previtt/Sobel/Sharr/Laplace(Additive)` | 边缘算子；`Additive=True` 叠加到原图，False 只输出梯度 |
| `ProcessFilter(TMorphFilter)` | 按枚举选择上述滤波 |
| `SigmaGaussian(SIGMA, Factor)` | Sigma 高斯核模糊 |

**边界契约**：所有邻域算子对越界样本做 **钳制到边缘**（不是补零），因此边缘不会被拉黑。窗口为偶数时，锚点在 `W div 2`，会多包含右侧/下侧一个像素（与二值形态学一致）。

### 1.4 经典变换

| 方法 | 公式/语义 |
|---|---|
| `Linear(K,B)` | `v := v*K + B` |
| `Logarithms(C)` | `v := ln(1 + v*C)`（C 控制动态范围） |
| `Gamma(C,G)` | `v := C * power(v, G)` |
| `HistogramEqualization` | 直方图均衡 |
| `Contrast(K)` | 以均值为中心拉伸：`(v-mean)*K + mean` |
| `Gradient(level)` | 量化到 `level` 级 |
| `Clamp(MinV,MaxV)` | 钳制 |
| `Invert` | `v := -v`（或 `max-v`，按实现） |
| `ADD_/SUB_/MUL_/DIV_(Morph)` | 图对图逐像素运算 |
| `ADD_/SUB_/MUL_/DIV_(f)` | 图对标量 |
| `ADD_/SUB_/MUL_/DIV_(bin,K)` | 图对二值图（按 K 加权） |

### 1.5 灰度形态学

| 算子 | 定义 |
|---|---|
| `Dilatation(Kernel, Output)` | 邻域内取 `max`（结构元素为 True 的位置参与） |
| `Erosion(Kernel, Output)` | 邻域内取 `min` |
| `Opening` | `Erosion` 后 `Dilatation` |
| `Closing` | `Dilatation` 后 `Erosion` |
| `OpeningAndClosing` | 先开后闭 |
| `ClosingAndOpening` | 先闭后开 |
| 尺寸重载 `(ConvW,ConvH,...)` | 内部生成 `ConvW×ConvH` 全 True 核 |
| 原地重载（无 Output） | 结果写回 `Self` |

**核锚点**：`Offset = Kernel.Width div 2`；偶数宽时循环范围会多一列（`kModX=1`），即锚点偏右。二值版与灰度版一致。

### 1.6 二值化工厂

| 方法 | 返回 | 语义 |
|---|---|---|
| `Binarization(Threshold)` | `TMorphologyBinaryzation` | `v >= threshold` 为 True |
| `Binarization_InRange(Min,Max)` | 同上 | 区间内 True |
| `Binarization_Bernsen(R, ContrastThreshold)` | 同上 | Bernsen 局部阈值 |
| `Binarization_FloydSteinbergDithering` | 同上 | 误差扩散抖动 |
| `Binarization_OTSU` | 同上 | Otsu 全局阈值（最小类内方差） |

> 这些方法返回 **新对象**，调用方负责 `DisposeObject`。

### 1.7 显示/统计

- `DrawTo(MorphPix, dest)` / `DrawTo(dest)`：把浮点值映射为颜色写入 `TMRaster`。
- `BuildViewer(MorphPix)` / `BuildViewer`：返回可视化 `TMRaster`。
- `GetHistogramData` / `BuildHistogram`：直方图数据与图像。
- `BuildHoughLine(MaxAngle, AlphaStep, Threshold, BestCount)`：Hough 直线检测，返回 `THoughLineArry`。
- `Centroid/Centre/BoundsRect*`：几何统计。

---

## 第 2 章 `TMorphologyBinaryzation`：二值图

### 2.1 数据模型

- 每像素 1 个 `Boolean`（1 字节），`Bits: PBinaryzationBits`。
- `Pixel[X,Y]` 是默认属性；`SetSize/SetSizeR/SetSizeF` 同 `TMRaster` 风格。
- `SetConvolutionSize(W,H,Value)`：创建 `W×H` 的核并填充 `Value`（常用于生成全 True 结构元素）。
- `ValueSum(v)`：统计 `v` 的像素数；`BoxHitSum/LineHitSum` 统计区域内命中数。
- `ConvexHull`：返回凸包 `TV2L`。
- `BoundsRectV2/BoundsRect`：指定值的外接矩形与像素和。

### 2.2 形态学算子

| 算子 | 语义 | 输出 |
|---|---|---|
| `Dilatation(Kernel, Output)` | 对每个 True 像素，把核为 True 的邻域置 True | 可传入已有 `Output` |
| `Erosion(Kernel, Output)` | 对每个 True 像素，核覆盖范围内若存在 False 则自身变 False | 同上 |
| `Opening/Closing` | 先腐蚀后膨胀 / 先膨胀后腐蚀 | 同上 |
| `OpeningAndClosing/ClosingAndOpening` | 组合 | 同上 |
| `Skeleton(Kernel, Output)` | 骨架化（细化到 1 像素宽） | 同上 |
| 尺寸重载 | 内部生成全 True 核 | 同上 |
| 原地重载 | 结果写回 `Self` | — |

**实现契约**：
- `Output.SetSize(Width,Height,False)` 先清空；`Dilatation` 只写 True，`Erosion` 通常先全 True 再清 False。
- 核锚点 `Offset = H div 2 / W div 2`，偶数尺寸多一行/列。
- 越界邻域 **跳过**（不参与膨胀/腐蚀），因此边缘不会被核“拉”到图外。
- `Parallel` 控制按行并行；并行写 `Output` 的同一行互不冲突。

### 2.3 布尔代数

```pascal
procedure OR_(Source, Output);  procedure OR_(Source);
procedure AND_(Source, Output); procedure AND_(Source);
procedure XOR_(Source, Output); procedure XOR_(Source);
procedure Process(Operation: TBinaryzationOperation; Data: TMorphologyBinaryzation);
```

- `TBinaryzationOperation`：`boNone/boDilatation/boErosion/boOpening/boClosing/boOpeningAndClosing/boClosingAndOpening/boOR/boAND/boXOR`。
- `Process` 是统一入口，按枚举分派。
- 所有布尔运算按像素逐位；尺寸不同时以 `Self` 为准，越界源像素视为 False。

### 2.4 转换/投影/显示

| 方法 | 语义 |
|---|---|
| `BuildMorphologySegmentation` | 把二值图变成连通域分割 |
| `BuildMorphomatics` | 转成 0/1 浮点图 |
| `DrawTo(raster)` / `DrawTo(MorphPix, raster)` | 用前景/背景色绘制到彩色图 |
| `BuildViewer` / `BuildViewerFile` | 可视化图/写文件 |
| `IfThenSet(IfValue, dest, destValue)` | 条件着色：等于 `IfValue` 的像素写 `destValue` |
| `ProjectionTo/Projection` | 仿射投影到另一二值图（`Alpha` 0..1，内部阈值化） |
| `SaveToStream/LoadFromStream` | 自有格式：宽高 + 布尔数组 |
| `Print` | 控制台字符画（调试） |

---

## 第 3 章 `TMorphologySegmentation`：段连通域

### 3.1 数据结构

```pascal
TMorphologySegData = record
  Y, L, R: Integer;                 // 行 Y 上 [L,R] 连续段
  LTop, RTop, LBot, RBot: PMorphologySegData; // 上下行邻接
  Left, Right: PMorphologySegData;  // 同行邻接
  GroupID: Integer;                 // 所属 pool
  Classify: TMorphologyClassify;    // 分类标签
  LGeometry, RGeometry: TSegmentationGeometry;
  index: Integer;                   // 在 pool 中的下标
end;
```

- 段是 **行级游程**：同一行连续同类的像素合并为一个段。
- 4 邻接通过 `LTop/RTop/LBot/RBot` 建立；`Left/Right` 用于同行链接。
- `TMorphologySegMap = array of array of PMorphologySegData`：每行按 x 索引到段指针。

### 3.2 构建入口

| 重载 | 语义 |
|---|---|
| `BuildSegmentation(raster)` | 按颜色相等性分段；`OnGetPixelSegClassify` 可改写分类 |
| `BuildSegmentation(raster, ConvolutionOps, ConvW, ConvH, MaxClassifyCount, MinGranularity)` | 先做一系列二值形态学操作，再分段；`MinGranularity` 过滤小区域 |
| `BuildSegmentation(Morph)` | 按浮点值分段；`OnGetMorphomaticsSegClassify` 可改写分类 |
| `BuildSegmentation(Binaryzation)` | 按布尔值分段（True/False 两类） |
| `BuildSegmentation(classifyMap, W, H)` | 直接按外部分类图构建 |
| `GetClassifyMap` | 导出每像素分类图（`TMorphologySegClassifyMap`） |

**回调契约**：
- `OnGetPixelSegClassify(X,Y,Color, var Classify)`：返回该像素的分类；默认按颜色哈希。
- `OnGetMorphomaticsSegClassify(X,Y,Morph, var Classify)`：按浮点值分类。
- 分类值 `TMorphologyClassify = Cardinal`；相同分类且 4 邻接的像素归入同一 pool。

### 3.3 池与几何

| 成员 | 语义 |
|---|---|
| `Count/PoolCount` | 连通域数量 |
| `Items[i]` | 第 i 个 `TMorphologyPool` |
| `Pools[X,Y]` | 该像素所属 pool（无则 nil） |
| `UpdateMorphologyPool` | 重建 pool 链接 |
| `MergeOverlapSegmentation` | 合并外接矩形重叠的 pool |
| `RemoveNoise(Threshold)` | 删除像素数 < 阈值的 pool，返回是否删过 |
| `BuildBinaryzation` | 把所有 pool 画成二值图 |
| `Projection(Source)` | 把源图按 pool 区域投影 |
| `BuildViewer` | 每个 pool 随机着色 |
| `Clone/Assign/SaveToStream/LoadFromStream` | 深拷贝/序列化 |

### 3.4 `TMorphologyPool`（单个连通域）

| 方法 | 语义 |
|---|---|
| `BoundsRectV2(Cache)` | 外接矩形；`Cache=True` 用缓存 |
| `Centre/Left/Top/Width/Height` | 几何量 |
| `PixelSum/Area` | 像素数/面积 |
| `BuildBinaryzation` / `FillToBinaryzation` | 本区域二值图 |
| `DrawTo(dest, color)` | 在本区域像素上填色 |
| `ProjectionTo(Source,dest)` / `Projection(Source)` | 按区域投影源图 |
| `BuildDatamap/BuildClipDatamap/BuildClipMap` | 生成数据图/裁剪图 |
| `BuildVertex` / `BuildConvexHull` | 顶点链/凸包 |
| `BuildLines(Reduction)` | 边界折线（带简化） |
| `IsGroup/IsEdge/ScanEdge` | 区域/边界判定 |
| `BuildGeometryV1(Reduction)` | 旧版几何重建（碎片追踪+启发式合并） |
| `BuildGeometryV2(Reduction)` | 新版几何重建（边界边拓扑追踪） |
| `BuildGeometry(Reduction)` | 当前默认实现（指向 V2） |
| `BuildConvolutionGeometry(...)` | 先做形态学操作再重建几何 |

### 3.5 V1 与 V2 的差异（论文结论）

| 维度 | V1 (`BuildGeometryV1`) | V2 (`BuildGeometryV2`) |
|---|---|---|
| 核心思想 | 从段出发追踪左/右边界碎片，用 `ScanEdge` 启发式合并 | 把每段视为矩形 `[L,R+1]×[Y,Y+1]`，扫描 4 条边提取边界边，按 CCW 链接成环 |
| 正确性依赖 | 5 条隐式假设（边界以垂直/水平为主、单连通、无外部缺口等） | 4 连通 pool 每顶点恰 1 入 1 出（无鞍点），拓扑正确 |
| 失效场景 | U 形/C 形缺口、严重斜边、多分支拓扑 | 理论全覆盖；简化后拓扑变化时保守回退 |
| 复杂度 | `O(N × W)`（`ScanEdge` 每次 O(W)） | `O(N log N)`（N 为面积） |
| 外环/内孔判定 | 射线法 `InHere` | 有符号面积：CCW 外环、CW 内孔 |
| 简化后面积 | 未重算，可能分类错误 | 重算 `SignedArea` |

**使用建议**：新代码一律用 `BuildGeometry`（默认 V2）；需要复现旧结果才用 `BuildGeometryV1`。

---

## 第 4 章 `TMorphologyRCLines`：游程直线检测

```pascal
TMorphologyRCLineStyle = (lsRow, lsCol);
TMorphologyRCLine = record Bp, Ep: TPoint; Style: TMorphologyRCLineStyle; end;
```

| 方法 | 语义 |
|---|---|
| `BuildLines(map, MinLineLength)` | 从二值图提取水平/垂直游程线，长度 >= MinLineLength |
| `BuildIntersectSegment(map, MinLineLength)` | 提取相交段（用于表格线） |
| `AddRCLine(Bx,By,Ex,Ey,Style)` | 手动添加 |
| `SumLine(Style)` | 指定方向的总长度 |
| `BuildFormulaBox` | 由线框推导公式/表格盒子（`TRectV2List`） |
| `Remove/Delete/Clear` | 删除/清空 |

**用途**：文档版面分析中的表格线、公式框、分隔线检测。`BuildFormulaBox` 会把相交的水平/垂直线组合成矩形区域。

---

## 第 5 章 `TMorphExp`：形态学表达式

### 5.1 结构

```pascal
TMorphData = class
  Raster: TMRaster;
  Segmentation: TMorphologySegmentation;
  Binaryzation: TMorphologyBinaryzation;
  Morphomatics: TMorphomatics;
  DebugViewer: TMRaster;
end;

TMorphExpStep = class
  ExpStyle: TTextStyle;   // tsPascal / tsC
  ExpStr, ExpResult: SystemString;
  InData, OutData: TMorphData;
  token: U_String;
end;

TMorphExp = class
  VL_Const: THashVariantList;  // 常量表（mpGrayscale 等）
  procedure InputRaster(fileName/stream/Raster);
  procedure AddExp(Exp);       // 默认 Pascal 风格
  procedure AddPascalExp/AddCExp;
  function Run: Boolean;
  function Run(Raster, script): Boolean;
end;
```

### 5.2 执行模型

- 每个 `AddExp` 生成一个 `TMorphExpStep`；上一步的 `OutData` 作为下一步的 `InData`。
- 步骤表达式是 **逗号分隔的函数链**，例如：

```pascal
exp.InputRaster('input.png');
exp.AddExp('main');                                // 读取输入
exp.AddExp('Inherited,Sigma(5.5,3.5)');            // 对上一结果做 Sigma 模糊
exp.AddExp('Inherited,BuildMorphomatics(mpYIQ_Y)');// 转灰度并取 Y 通道
exp.AddExp('Inherited,Binarization(0.5),SetOutput');// 二值化并设为输出
exp.Run;
```

- `Inherited` 表示“沿用上一步的 `OutData`”；`SetOutput` 把当前数据设为最终输出。
- 可用 API 分组：复制/栅格化（`Sigma/Gradient/Scale/FitSize/BlendBlack/BlendWhite/DrawToRaster/Flip/Rotate/HoughRotate/Raster/CombineMorphToRaster`）、分割（`BuildSegmentation/BinarizationMaxSeg/ProjectionMaxSeg/RemoveSegNoise/...`）、`TMorphomatics` 滤波/变换、二值形态学、直方图。
- `Run()` 返回 False 表示某一步失败；`ShowLog=True` 输出每步日志。
- `RegMorphExpExternalAPI(C/M/P)` 可注册外部函数，扩展 DSL。

### 5.3 常量

`VL_Const` 在构造时注入 `TMorphologyPixel` 的所有枚举名（`mpGrayscale/mpYIQ_Y/.../mpA`），脚本里可直接写 `mpYIQ_Y`。

---

## 第 6 章 使用范式

### 6.1 彩色图 → 灰度 → 二值 → 分割

```pascal
var
  mr: TMRaster;
  morph: TMorphomatics;
  bin: TMorphologyBinaryzation;
  seg: TMorphologySegmentation;
begin
  mr := NewRasterFromFile('input.png');
  morph := mr.BuildMorphomatics(mpGrayscale);
  bin := morph.Binarization_OTSU;
  seg := bin.BuildMorphologySegmentation;
  seg.RemoveNoise(20);
  for i := 0 to seg.Count - 1 do
    if seg[i].Area > 100 then
      seg[i].DrawTo(mr, RColor(255, 0, 0, 255));
  DisposeObject(seg); DisposeObject(bin); DisposeObject(morph); DisposeObject(mr);
end;
```

### 6.2 形态学清理

```pascal
bin.Dilatation(3, 3);   // 膨胀 3x3
bin.Erosion(3, 3);      // 腐蚀 3x3
bin.Opening(5, 5);      // 开运算去小噪点
bin.Closing(5, 5);      // 闭运算填小孔
```

### 6.3 几何重建

```pascal
var g: T2DPolygonGraph;
g := seg[i].BuildGeometry(0.5);   // V2，Reduction=0.5
// g.Surround 外轮廓；g.Collapses[] 内孔
```

---

## 第 7 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| 对 `TMorphomatics.Pixel` 越界访问 | 读脏内存/崩溃 | 先 `InHere` |
| 把 `Binarization(0.5)` 用在 0..255 的 `TMorphomatics` | 全部 True | 先把值域归一化，或阈值用 127.5 |
| 偶数核期望锚点在中心 | 结果偏右/下 | 用奇数核，或按 `W div 2` 理解 |
| `Dilatation` 传入与 `Self` 同尺寸的 `Output` 但未初始化 | 结果含旧值 | 先 `Output.SetSize(W,H,False)`（函数内部会做） |
| 分割前未清理小噪点 | pool 数量爆炸 | `RemoveNoise` 或先 `Opening` |
| 用 `BuildGeometryV1` 处理 U 形/C 形 | 轮廓断裂/孔洞误判 | 用 `BuildGeometry`（V2） |
| `TMorphExp.AddExp` 写多条语句用分号 | 解析失败 | 每步一个表达式，用多次 `AddExp` |
| `TMorphExp.InputRaster(Raster)` 后释放原图 | 内部已 `Assign` 副本，安全；但 `OutData` 归表达式所有 | 不要手动释放 `OutData` |

| 现象 | 根因 | 修正 |
|---|---|---|
| 二值化后全黑/全白 | 阈值与值域不匹配 | 确认 `TMorphomatics` 值域（0..1 或 0..255） |
| 分割区域粘连 | 4 邻接 + 分类相同 | 先 `Erosion` 分离，或提高分类粒度 |
| 几何轮廓有锯齿 | `Reduction=0` 未简化 | 设 `Reduction>0` |
| 骨架断裂 | 核太大/边界处理 | 用 3×3 核，先 `Closing` |
| 并行结果不一致 | 多线程写同一 `Output` 行 | 确保 `Output` 按行独立；不要共享 |

---

## 第 8 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `TMorphomatics.Pixel` 是否钳制 | `Morphomatics.inc` | `GetPixel` 直接索引，未确认是否有断言 | 视为不钳制 |
| `Invert` 的具体公式 | `Morphomatics.inc` | 是 `-v` 还是 `max-v` 未逐行确认 | 需要精确时回查 |
| `Skeleton` 的细化算法 | `MorphologyBinaryzation.inc` | 未确认是 Zhang-Suen 还是其他 | 见源码；结果对核敏感 |
| `Binarization_OTSU` 的值域假设 | `Morphomatics.inc` | 返回阈值单位未确认 | 先归一化到 0..1 或 0..255 再试 |
| `BuildGeometry` 默认指向 | `MorphologySegmentation.inc` | 可能随版本切换 V1/V2 | 明确调用 `BuildGeometryV2` |
| 两篇论文与当前实现的一致性 | 论文日期 vs inc 日期 | 论文可能描述旧版细节 | 以本分册的“当前契约”为准 |

---

## 结语

- **一句话**：`TMorphomatics` 是浮点灰度、`TMorphologyBinaryzation` 是布尔形状、`TMorphologySegmentation` 是段连通域、`TMorphologyPool` 是几何出口。
- **已纠正的常见幻觉**：
  - “形态学核锚点永远在中心” ❌（偶数核偏右/下）。
  - “二值化阈值 0.5 通用” ❌（取决于值域）。
  - “V1 和 V2 结果一样” ❌（U 形/C 形/斜边差异明显）。
  - “分割就是连通域标记” ❌（这里是行级段 + 4 邻接链接）。
  - “`TMorphExp` 是通用脚本语言” ❌（它是固定函数链 DSL）。
- **给 AI 的使用规则**：
  1. 先确认值域，再选阈值/滤波。
  2. 先确认核尺寸奇偶，再解释结果偏移。
  3. 先确认 4/8 邻接，再解释连通性。
  4. 先确认 V1/V2，再解释几何差异。
  5. 先确认对象所有权（工厂返回新对象），再释放。
