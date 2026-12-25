# zAnalysis

> **Z 系开源项目导航**：本项目属于 Z 系开源生态。项目入口 [zpascal.net/capability/vision-gauge.html](https://zpascal.net/capability/vision-gauge.html) · 能力与下载总览 [zpascal.net](https://zpascal.net/) · 桌面工作台 [Z-Studio](https://zpascal.net/zstudio.html) · 开源主页 [GitHub @PassByYou888](https://github.com/PassByYou888) · 问题反馈 [Issues](https://github.com/PassByYou888/zAnalysis/issues)

> 中文版：[README.md](README.md) | English version: [README_en.md](README_en.md)

> **开发理念：以人类为中心，借助 AI 的力量。** 老张的所有项目都坚持这一原则：离开 AI 之后，人类仍然可以胜任并接手现有的开发。例如，你现在使用一个仓库的代码继续开发，可以完全脱离 AI，依靠源码、文档和常规工程流程独立完成；AI 只是加速开发的力量，不是接手项目的门槛。

用纯 Pascal 编写的开源科学计算库：数据分析、渲染引擎与统计学习。不依赖任何第三方 Pascal 库，Delphi 与 FPC（Lazarus）双编译器支持，跨平台、可并行计算。

GPL-3.0 许可，不限制商业使用、拷贝与二次开发（见 [LICENSE](LICENSE)）。

**算法与解决方案全景清单：[docs/ALGORITHMS.md](docs/ALGORITHMS.md)（中文全量，580 行）· [docs/ALGORITHMS_en.md](docs/ALGORITHMS_en.md)（English summary）**

---

## 仓库里有什么

zAnalysis 按“核心底座—渲染引擎—统计学习—行业方案—可运行示例”五层组织，源码保持 Delphi 与 FPC 双编译器兼容，平台差异由渲染宿主与少量条件编译吸收。

`Source/` 是核心底座，共 131 个文件，含 57 个 Pascal 单元、48 个 inc 与 21 篇单元文档。它提供 `Z.Core`、`Z.PascalStrings`、`Z.UPascalStrings`、`Z.UnicodeMixedLib`、`Z.MemoryStream`、`Z.Json`、`Z.Compress`（LZ4、Snappy 等）、`Z.Cipher`、`Z.AES`、`Z.MD5`、`Z.Geometry*`、`Z.Expression*`、`Z.ListEngine`、`Z.TextDataEngine`、`Z.Notify`、`Z.Cadencer`、`Z.MovementEngine`、`Z.Parsing`、`Z.DFE`、`Z.Diagnostics`、`Z.Status` 等基础能力，覆盖内存与容器、字符串与编码、加密与校验、几何与表达式、序列化、压缩、任务与状态管理。

`Source/Render/` 是完整的 Z 轴渲染引擎，顶层 354 个文件（276 个单元、67 个 inc），另有 7 个子目录（5 个平台接口目录、`_test` 与 `知识库`）以及 26 篇中文设计文档。它包含光栅库 `Z.MemoryRaster`（JPEG、PNG、WEBP、JLS 无损、Motion 等编解码与像素格式转换）、AGG 2.4 全量 Pascal 移植（`Z.Agg.*`，133 单元与 24 个像素格式 inc）、`Z.DrawEngine` 2D/3D 绘制与效果系统、`Z.DrawEngine.UI.*` 界面控件库、`Z.DrawEngine.Chart.*` 2D/3D 图表族（32 单元、85 个系列类）、`Coord3D` 与 `Scene` 场景图、`ScriptChart` 脚本图表、`Z.MemoryRaster.CVTOOL.*` 计算机视觉 60 个单元。平台接口分别位于 `DrawInterfaceInFMX`、`DrawInterfaceInVCL`、`LCL_Opengl`、`LCLDrawEngineControl`、`LCLDrawEngineImage`。

`Source/Learn/` 是统计学习与行业解决方案，共 187 个文件（142 个单元、45 个 inc）。`Z.Learn` 系列覆盖线性代数、FFT、统计分布与假设检验、插值拟合、回归、KDTree、KMeans、SVM、SIFT、HOG、决策树、随机森林、DBSCAN、PageRank、推荐、TSP、文本贝叶斯等；`Z.Learn.NLOPT.*` 有 24 个优化器子单元、45 个优化算法；`Z.Industry.*` 有 79 个行业解决方案单元，另有 `Z.Commerce.*`、`Z.Finance.Performance`、`Z.Insurance.Actuarial`、`Z.Project.EVM`、`Z.SaaS.Subscription`、`Z.Ops.Manufacturing`、`Z.Cost.LlmPlan`、`Z.MemoryRaster.Histogram` 等领域模型。

`docs/` 保存算法与解决方案文档，其中 `ALGORITHMS.md` 是全量中文清单，逐层列出核心底座、线性代数与数值算法、统计学、曲线拟合与插值、回归、机器学习与决策算法、最优化、计算机视觉、图表族、渲染引擎、行业方案与领域管理模型；`ALGORITHMS_en.md` 是对应的英文摘要。

`demo/` 是示例工程与文档体系，详见下一节与 [demo/README.md](demo/README.md)。

---

## 光栅库与渲染体系

zAnalysis 的渲染层以纯 Pascal 的光栅库 `Z.MemoryRaster` 为底座，向上承载 AGG 矢量光栅化、`Z.DrawEngine` 2D/3D 绘制、UI、图表与 ScriptChart，向下通过 FMX / VCL / LCL-OpenGL 宿主输出到窗口。下面两张表先给出文件格式与渲染体系的快速索引，随后用文字说明 `Z.MemoryRaster` 的功能边界。

### 支持的文件与像素格式

**PNG**：主要单元：`Z.MemoryRaster.PNG.*`；能力摘要：解码与编码；Gray / RGB / Palette / Gray+Alpha / RGBA；1/2/4/8/16 位；Adam7 隔行；5 种行滤波；Deflate 压缩级别。

**JPEG**：主要单元：`Z.MemoryRaster.JPEG.*`（11 单元）；能力摘要：baseline / progressive / extended / lossless；YCbCr / Gray / CMYK / YCCK / RGB；8/16 位内部精度；1/2、1/4、1/8 缩放解码；质量 50–100 预置。

**JPEG-LS**：主要单元：`Z.JLS.*`（10 单元）；能力摘要：LOCO-I 预测 + Golomb 编码 + 游程；无损与近无损（`AllowedLossyError`）；8/16 位；单色与多分量。

**WEBP**：主要单元：`Z.MemoryRaster.WEBP.*`；能力摘要：VP8 有损（质量 0–100）、VP8L 无损、Alpha、RIFF 容器；内置编码器。

**BMP**：主要单元：`TMRaster.LoadFromBmpStream / SaveToBmp24Stream / SaveToBmp32Stream`；能力摘要：24 位无 Alpha 与 32 位含 Alpha 的位图读写。

**Motion**：主要单元：`Z.MemoryRaster.Motion`；能力摘要：帧序列分块运动分析、运动估计/补偿与 skip/inter/intra 块编解码。

**Y4M / H264**：主要单元：`TMRaster` 序列接口；能力摘要：Y4M 视频序列读写与 H264 码流 IO 接口。

**内部光栅编码**：主要单元：`TMRaster_Format`；能力摘要：`rfZLib`、`rfDeflate`、`rfBRRC`、`rfYV12`、`rfHalfYUV`、`rfQuartYUV`、Gray、255/256/64K 等内存与缓存表示。

**序列帧**：主要单元：`TSequenceMemoryRaster`；能力摘要：多帧图集、帧序列构建、反转与渐变。

### 渲染体系分工

**光栅底座**：核心单元：`Z.MemoryRaster`；像素容器、绘制与采样、混合、几何与裁剪、形态学、字体、序列帧、编解码。

**矢量光栅化**：核心单元：`Z.Agg.*`（133 单元 + 24 个像素格式 `.inc`）；AGG 2.4 完整 Pascal 移植：路径、Bezier、变换器、抗锯齿扫描线、Span、渲染器、渐变。

**2D/3D 绘制引擎**：核心单元：`Z.DrawEngine`、`Coord3D`、`Scene`；画布、图层、绘制命令、文本、矢量、阴影、混合、缓存、动画、特效与 3D 场景图。

**UI 控件库**：核心单元：`Z.DrawEngine.UI.*`（12 单元）；即时/保留混合控件：Widgets、Window、List、Combo、Popup、Text、Image、Anim、Theme。

**图表体系**：核心单元：`Z.DrawEngine.Chart.*`（32 单元、85 个系列类）；2D/3D 图表系列、坐标轴、图例、参考线、主题、仪表板与 12 个 Chart.Learn 配方。

**脚本制图**：核心单元：`Z.DrawEngine.ScriptChart.*`；ScriptChart、ChartDoc、Markdown 图表渲染与 ScriptBoard 脚本面板。

**平台宿主**：核心单元：`DrawInterfaceInFMX`、`DrawInterfaceInVCL`、`LCL_Opengl`、`LCLDrawEngineControl`、`LCLDrawEngineImage`；把像素帧呈现到 FMX / VCL / LCL-OpenGL 窗口，承载图像控件与 OpenGL 上下文。

**光栅库 `Z.MemoryRaster` 的功能体系。** 它是一套不依赖外部图像库的纯 Pascal 像素容器与光栅引擎，核心类型包括 `TMRaster`、序列帧 `TSequenceMemoryRaster`、像素平面 `TRasterPlane`、子像素光栅化器 `TRasterVertex`，以及懒加载桥接对象 `TRaster_AGG`、`TRaster_Font`。`TMRaster` 同时支持 RGBA / BGRA / ARGB / ABGR / RGB24 / BGR24 / Gray8 / RGB555 / RGB565 / Alpha32 / Cubl32 等像素编码（含 Pre 预乘与 Gamma 变体），可通过 `SetWorkMemory` 直接映射外部缓冲、以 `CreateMapping` 做共享映射，也可 `Assign` / `Clone` / `SwapInstance` 做所有权交换；`ReadyBits` 管理按需解码，`Last_Loaded_Format` 与 `TMRaster_Format` 记录实际载入格式。它既能在内存中无文件地读写像素、裁剪、拼接与变换，也能按扩展名通过 `LoadFromFile` / `SaveToFile` 自动选择编解码器，或调用各格式的 Stream API 做无文件编解码。

**绘制、采样、混合与几何。** `TMRaster` 的 `Draw` / `DrawTo` 负责块传输与透明贴图，内置采样器（单线性、双线性、三次等）与混合模式矩阵，支持缩放、旋转、仿射变换、形状绘制、颜色与通道运算、裁剪、模糊与抗锯齿全局入口；`TRasterVertex` 提供子像素三角形光栅化，用于把 AGG 或自绘几何写入光栅。光栅层与 AGG 的分工是：`MemoryRaster` 负责“像素从哪来、怎么存、怎么混合与输出”，`Z.Agg.*` 负责“路径如何变成抗锯齿扫描线并写入像素”。

**编解码器矩阵。** PNG 全家桶支持 Gray、RGB、Palette、Gray+Alpha、RGBA、1/2/4/8/16 位深、Adam7 隔行、五种行滤波与可调 Deflate 压缩级别；JPEG 支持 baseline、progressive、extended、lossless，YCbCr / Gray / CMYK / YCCK / RGB 色彩空间、8/16 位内部精度、1/2、1/4、1/8 缩放解码、IDCT/Huffman/色彩变换与 50–100 的质量预置，并提供 32 位 YCbCrA、Gray+Alpha、CMYK 等保存入口；JPEG-LS 实现 LOCO-I 预测、Golomb 编码与游程模式，支持无损/近无损、单色/多分量、8/16 位与行/像素/平面交织；WEBP 实现 VP8 有损、VP8L 无损、Alpha 通道、RIFF 容器与内置编码器；Motion 对 `TMRaster` 帧序列提供分块运动分析、运动估计/补偿与 skip/inter/intra 块编解码；另有 BMP 24/32 位、Y4M 序列与 H264 IO 接口。所有格式共用同一 `TMRaster` 像素容器，解码后无需转换即可直接参与绘制、混合、CV 与图表渲染。

**形态学、字体与文档检测。** 光栅库内置五层形态学体系：浮点灰度图 `TMorphomatics`、二值图 `TMorphologyBinaryzation`、段连通域 `TMorphologySegmentation`（含 `BuildGeometryV1/V2` 两种论文实现）、游程直线检测 `TMorphologyRCLines`、形态学表达式 `TMorphExp` DSL，另有 `SigmaGaussian`；`TFontRaster` 负责字形图集与文字光栅化，随仓库提供默认与大字体 `RES` 与 `MemoryRasterFont.zFont`；`DocumentTextDetector` 在光栅上做文档文本与版面区域检测。这些能力与 `Z.MemoryRaster.CVTOOL.*`（60 个 CV 单元）共享同一像素模型，CV 工具直接消费 `TRasterPlane` 与 `TMRaster`。

**序列帧、持久化与上层关系。** `TSequenceMemoryRaster` 把多帧图集装进单个光栅，提供 `BuildSequenceFrame`、`GetSequenceFrameRect`、`GetSequenceFrameOutput`、`ReverseSequence`、`GradientSequence` 等序列操作。向上看，`Z.DrawEngine` 以 `TMRaster` 为渲染目标提供画布、图层、文本、矢量、阴影、混合、缓存、动画与特效；`Z.DrawEngine.UI.*`、`Z.DrawEngine.Chart.*` 与 `ScriptChart` 构建在 DrawEngine 之上；平台宿主 `DrawInterfaceInFMX`、`DrawInterfaceInVCL`、`LCL_Opengl`、`LCLDrawEngineControl`、`LCLDrawEngineImage` 只负责把最终像素帧送到窗口。对应源码文档见 `Source/Render/知识库/` 26 篇（光栅核心 5 篇、图像编码 3 篇、AGG 6 篇、渲染引擎 3 篇、Demo 实战与附录），验证示例见 `Render_Demo`、`CVTool_Demo`、`Chart_Demo`。

---

## 算法与解决方案全景

zAnalysis 的算法不是一个单点库，而是按“数值底座 → 统计与拟合 → 机器学习与最优化 → 计算机视觉 → 图表 → 渲染与编解码 → 行业方案”组织的完整集合。下面按算法族分批罗列全部能力；英文算法名后面用括号给出中文名，并在每组末尾附上百度百科与知乎的知识链接，方便进一步查阅。每条给出实现单元或主要 API，完整展开（含逐项说明与速查表）见 [docs/ALGORITHMS.md](docs/ALGORITHMS.md)。

### 1. 核心底座（`Source/`）

- **字符串、容器与内存**：`Z.Core`、`Z.PascalStrings`、`Z.UPascalStrings`、`Z.UnicodeMixedLib`、`Z.MemoryStream`、`Z.HashList`、`Z.Expression`、`Z.Expression.Var`、`Z.ListEngine`、`Z.TextDataEngine`、`Z.Parsing`、`Z.DFE`（数据交换格式）、`Z.Json`，提供 Pascal（帕斯卡语言）字符串与 Unicode（统一码）双体系、哈希表与多值映射、内存流与切片、表达式字典、文本行/列操作、词法语法解析、DFE 数据交换与 JSON（JSON 数据交换格式）。
- **几何与运动**：`Z.Geometry`、`Z.Geometry.Utils`、`Z.MovementEngine`、`Z.Cadencer`，覆盖向量矩阵、包围盒、线段与多边形、碰撞与运动更新、节拍器。
- **压缩、校验与加密**：`Z.Compress`（LZ4（LZ4 压缩）、Snappy（Snappy 压缩）、ZLib/Deflate（DEFLATE 压缩）等）、`Z.Cipher`、`Z.AES`（高级加密标准）、`Z.MD5`（消息摘要算法第五版）、`Z.Base64`（Base64 编码）、`Z.CRC`（循环冗余校验），覆盖流式/块式压缩、对称加密、摘要与编码转换。
- **存储、调度与诊断**：`Z.Status`、`Z.Notify`、`Z.Diagnostics`、`Z.Queue`、`Z.TimeTick`、`Z.PrefixIP`，覆盖事件通知、队列与诊断计时。

> **知识链接**：[LZ4 压缩 · 百度百科](https://baike.baidu.com/item/LZ4) · [LZ4 压缩 · 知乎](https://www.zhihu.com/search?type=content&q=LZ4%20%E5%8E%8B%E7%BC%A9) · [AES 加密 · 百度百科](https://baike.baidu.com/item/AES) · [AES 加密 · 知乎](https://www.zhihu.com/search?type=content&q=AES%20%E5%8A%A0%E5%AF%86) · [MD5 · 百度百科](https://baike.baidu.com/item/MD5) · [MD5 · 知乎](https://www.zhihu.com/search?type=content&q=MD5) · [循环冗余校验 · 百度百科](https://baike.baidu.com/item/%E5%BE%AA%E7%8E%AF%E5%86%97%E4%BD%99%E6%A0%A1%E9%AA%8C) · [循环冗余校验 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%BE%AA%E7%8E%AF%E5%86%97%E4%BD%99%E6%A0%A1%E9%AA%8C)

### 2. 线性代数与数值计算（`Source/Learn/Z.Learn.pas` 及 `*.inc`）

- **稠密线性代数**：BLAS（基础线性代数子程序）/ ABLAS（分块基础线性代数子程序，`ABLASBlockSize` 等分块）、复数运算、向量范数 `VectorNorm2`、极值定位 `VectorIdxAbsMax / ColumnIdxAbsMax / RowIdxAbsMax`。
- **矩阵分解**：LU（LU 分解）/ LUP（带部分主元 LU 分解）、Cholesky（乔列斯基分解，支持 SPD（对称正定）与 HPD（埃尔米特正定）矩阵）、QR（QR 分解）/ LQ（LQ 分解）/ BlockReflector（块反射器，即 Householder（豪斯霍尔德变换））、Hessenberg（海森伯格化）、双对角化、SVD（奇异值分解，`RMatrixSVD`、`RMatrixBDSVD`）、对称特征值 `SMatrixEVD / EVDR / EVDI`、非对称实矩阵 `RMatrixEVD`、复 Hermitian（埃尔米特）矩阵 `HMatrixEVD*`、三对角 `SMatrixTDEVD*`、Schur（舒尔分解，`RMatrixSchur`、`UpperHessenbergSchurDecomposition`）。
- **线性方程与最小二乘**：实数、复数、SPD、HPD 稠密求解，最小二乘（Least Squares / 最小二乘法），`safesolve`，Cholesky 求解。
- **条件数与数值安全**：`RMatrixRCond1 / Inf`、`CMatrixRCond1 / Inf`、`SPDMatrixRCond`、`HPDMatrixRCond`、三角与 LU 条件数（Condition Number（条件数））、`RCondThreshold`。
- **随机数与测试矩阵**：`HQRNDUniformR / I`、`HQRNDNormal`、`HQRNDExponential`、HQRND（随机数生成器）计划、`matgen.inc` 随机矩阵生成。
- **FFT 与积分变换**：`FFTC1D`、`FFTR1D`、FFT（快速傅里叶变换）复数/实数逆变换、`FHT`（Fast Hartley Transform / 快速哈特莱变换）实数 FFT 计划。
- **数值积分（求积）**：Gauss-Legendre（高斯-勒让德求积）、Gauss-Jacobi（高斯-雅可比求积）、Gauss-Laguerre（高斯-拉盖尔求积）、Gauss-Hermite（高斯-埃尔米特求积）、Gauss-Lobatto（高斯-洛巴托求积）、Radau（拉道求积）、Gauss-Kronrod（高斯-克朗罗德求积，`gaussintegral.inc`、`gq*.inc`）。
- **迭代优化**：L-BFGS（有限内存 BFGS 拟牛顿法，`lbfgs.inc` / `MinLBFGS`）、Levenberg–Marquardt（列文伯格-马夸尔特法，`minlm.inc`）、共轭梯度与线性搜索（`linmin.inc`）。
- **基础数值函数**：`XFastPow`、`Pythag2`、`Log1P`、`ExpM1`、`CosM1`、Gamma（伽马函数）、LnGamma（对数伽马函数）。

> **知识链接**：[奇异值分解 · 百度百科](https://baike.baidu.com/item/%E5%A5%87%E5%BC%82%E5%80%BC%E5%88%86%E8%A7%A3) · [奇异值分解 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%A5%87%E5%BC%82%E5%80%BC%E5%88%86%E8%A7%A3) · [快速傅里叶变换 · 百度百科](https://baike.baidu.com/item/%E5%BF%AB%E9%80%9F%E5%82%85%E9%87%8C%E5%8F%B6%E5%8F%98%E6%8D%A2) · [快速傅里叶变换 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%BF%AB%E9%80%9F%E5%82%85%E9%87%8C%E5%8F%B6%E5%8F%98%E6%8D%A2) · [乔列斯基分解 · 百度百科](https://baike.baidu.com/item/Cholesky%E5%88%86%E8%A7%A3) · [乔列斯基分解 · 知乎](https://www.zhihu.com/search?type=content&q=%E4%B9%94%E5%88%97%E6%96%AF%E5%9F%BA%E5%88%86%E8%A7%A3) · [舒尔分解 · 百度百科](https://baike.baidu.com/item/%E8%88%92%E5%B0%94%E5%88%86%E8%A7%A3) · [舒尔分解 · 知乎](https://www.zhihu.com/search?type=content&q=%E8%88%92%E5%B0%94%E5%88%86%E8%A7%A3) · [数值积分 · 百度百科](https://baike.baidu.com/item/%E6%95%B0%E5%80%BC%E7%A7%AF%E5%88%86) · [数值积分 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%95%B0%E5%80%BC%E7%A7%AF%E5%88%86) · [共轭梯度法 · 百度百科](https://baike.baidu.com/item/%E5%85%B1%E8%BD%AD%E6%A2%AF%E5%BA%A6%E6%B3%95) · [共轭梯度法 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%85%B1%E8%BD%AD%E6%A2%AF%E5%BA%A6%E6%B3%95)

### 3. 统计学与概率算法

- **描述统计与矩**：`CalculateMoments`、`ADev`、`Median`、`Percentile`；`Z.Learn.Patch` 块均值、积分图均值、局部分位、归一化、Otsu（大津法阈值）、矩、span95；`Z.Learn.Texture` 33 个纹理统计量（局部均值/σ/中位/鲁棒σ/能量/周期/相位等）；`Z.Industry.Common` 的 `IndSum / IndMean / IndVariance / IndStdDev / IndMinValue / IndMaxValue / IndRange / IndMedian / IndQuantile / IndMovingRange`。
- **概率分布与特殊函数**：正态（PDF（概率密度函数）/CDF（累积分布函数）/逆 CDF）、二项、卡方、F、Student-t（学生 t 分布）、Beta（贝塔分布）/不完全 Beta、Gamma（伽马分布）/不完全 Gamma（含 `Erf`（误差函数）、`ErfC`（互补误差函数）、`InvErf`（逆误差函数）、`LnGamma`（对数伽马函数））、Poisson（泊松分布），均含分布函数、累积函数与逆函数。
- **假设检验**：单样本符号检验 `OneSampleSignTest`、单样本方差检验 `OneSampleVarianceTest`、两样本方差 F 检验 `FTest`、单样本/双样本/异方差 t 检验 `StudentTTest1 / StudentTTest2 / UnequalVarianceTTest`、Pearson（皮尔逊相关）与 Spearman（斯皮尔曼等级相关）相关显著性、Mann-Whitney U（曼-惠特尼 U 检验）、Wilcoxon（威尔科克森符号秩检验）、Jarque-Bera（雅克-贝拉正态性检验）。
- **相关、距离与相似度**：Pearson（皮尔逊相关）、Spearman（斯皮尔曼等级相关）、`SearchMemoryPearson / Spearman / Distance`；Euclidean（欧氏距离）、Minkowski（闵可夫斯基距离）、Manhattan（曼哈顿距离）、`Distance_Sum / Mean / Weight_Mean / Regression`、`Min_Distance / Max_Distance / LDistance / LMin_Distance / LHamming / LClamp`、Silhouette（轮廓系数）分数。
- **统计过程控制与测量系统**：`Z.Industry.SPC` 的 I-MR（单值-移动极差控制图）、Xbar-R（均值-极差控制图）、P 控制图（不合格品率控制图）、判异规则 `SPCRuleFlags`、过程能力 Cp/Cpk（过程能力指数）`ComputeCapability`、GR&R（量具重复性与再现性）`ComputeGRR` 与控制图系数；`Z.Industry.VisionMeasure` 亚像素边缘/距离/均值/斑点计量；`Z.Industry.LabTrend` 参考区间与趋势拟合。
- **时间序列、预测与生存分析**：`Z.Learn.Periodic` 周期检测与细化；`Z.Learn.Survival` Kaplan-Meier（卡普兰-迈耶生存曲线）、Log-Rank（对数秩检验）、中位生存期；`Z.Learn.BayesAB` Beta-Binomial（贝塔-二项模型）A/B 后验、可信区间、样本量与功效；`Z.Industry.RetailOps` Croston（克罗森间歇需求预测）、季节指数、安全库存、再订货点、EOQ（经济订货批量）、价格弹性、ABC（ABC 分类）、购物篮提升；`Z.Industry.QueueStaff` Erlang B（埃尔朗 B 排队公式）、等待概率、坐席需求与排班；`Z.Industry.LoadDev` 负荷偏差归因。

> **知识链接**：[假设检验 · 百度百科](https://baike.baidu.com/item/%E5%81%87%E8%AE%BE%E6%A3%80%E9%AA%8C) · [假设检验 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%81%87%E8%AE%BE%E6%A3%80%E9%AA%8C) · [皮尔逊相关系数 · 百度百科](https://baike.baidu.com/item/%E7%9A%AE%E5%B0%94%E9%80%8A%E7%9B%B8%E5%85%B3%E7%B3%BB%E6%95%B0) · [皮尔逊相关系数 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%9A%AE%E5%B0%94%E9%80%8A%E7%9B%B8%E5%85%B3%E7%B3%BB%E6%95%B0) · [斯皮尔曼等级相关 · 百度百科](https://baike.baidu.com/item/%E6%96%AF%E7%9A%AE%E5%B0%94%E6%9B%BC%E7%AD%89%E7%BA%A7%E7%9B%B8%E5%85%B3) · [斯皮尔曼等级相关 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%96%AF%E7%9A%AE%E5%B0%94%E6%9B%BC%E7%AD%89%E7%BA%A7%E7%9B%B8%E5%85%B3) · [统计过程控制 · 百度百科](https://baike.baidu.com/item/%E7%BB%9F%E8%AE%A1%E8%BF%87%E7%A8%8B%E6%8E%A7%E5%88%B6) · [统计过程控制 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%BB%9F%E8%AE%A1%E8%BF%87%E7%A8%8B%E6%8E%A7%E5%88%B6) · [生存分析 · 百度百科](https://baike.baidu.com/item/%E7%94%9F%E5%AD%98%E5%88%86%E6%9E%90) · [生存分析 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%94%9F%E5%AD%98%E5%88%86%E6%9E%90) · [时间序列 · 百度百科](https://baike.baidu.com/item/%E6%97%B6%E9%97%B4%E5%BA%8F%E5%88%97) · [时间序列 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%97%B6%E9%97%B4%E5%BA%8F%E5%88%97)

### 4. 曲线拟合与插值

- **线性最小二乘**：`LSFitLinear`、`LSFitLinearW`（带权）、`LSFitLinearC`（带约束）、`LSFitLinearWC`（带权+约束）。
- **非线性最小二乘**：`LSFitNonlinearFG / FGH / WFG / WFGH`（梯度/权重组合）、`LSFitNonlinearIteration`。
- **多项式拟合**：`PolynomialFit`、`PolynomialFitWC`；等距基、第一类/第二类 Chebyshev（切比雪夫多项式）基（`PolynomialBuildEqDist / Cheb1 / Cheb2`、`PolynomialCalc*`）。
- **有理重心插值**：`BarycentricFitFloaterHormann`、`BarycentricFitFloaterHormannWC`、`BarycentricCalc`（Barycentric / 重心插值；Floater-Hormann / 弗洛特-霍曼插值）。
- **样条**：线性、三次、Catmull-Rom（卡特穆尔-罗姆样条）、Hermite（埃尔米特样条）、Akima（阿基马样条）构造；`Spline1DFitCubicWC`、`Spline1DFitHermiteWC`；`Spline1DCalc`、`Spline1DDiff`、`Spline1DIntegrate`。
- **内置迭代器与公式拟合**：LM（列文伯格-马夸尔特法）/ L-BFGS（有限内存拟牛顿法）迭代回调；`Z.Learn.Formula` 的 `FitFormula`（选模型与求解器）、`EvaluateFormula`、`BuildFormulaText`、`BuildExcelFormula`、`ParseXYSeries`。
- **畸变标定拟合**：`Z.Learn.Distortion` 的 `BuildDistortionModel_Polynomial`、`ProcessDistortionRaster_Polynomial`（径向/多项式畸变建模）。
- **行业曲线拟合**：涂布面密度、冷链温度、DMA（独立计量区）漏损、光谱配方、PUE（电能利用效率）曲线、光伏清洗损失、风机功率曲线 `WcFit / WcAEP`、氨氮预测、瓦楞残差、辊印周期拟合等。

> **知识链接**：[最小二乘法 · 百度百科](https://baike.baidu.com/item/%E6%9C%80%E5%B0%8F%E4%BA%8C%E4%B9%98%E6%B3%95) · [最小二乘法 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%9C%80%E5%B0%8F%E4%BA%8C%E4%B9%98%E6%B3%95) · [多项式拟合 · 百度百科](https://baike.baidu.com/item/%E5%A4%9A%E9%A1%B9%E5%BC%8F%E6%8B%9F%E5%90%88) · [多项式拟合 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%A4%9A%E9%A1%B9%E5%BC%8F%E6%8B%9F%E5%90%88) · [样条插值 · 百度百科](https://baike.baidu.com/item/%E6%A0%B7%E6%9D%A1%E6%8F%92%E5%80%BC) · [样条插值 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%A0%B7%E6%9D%A1%E6%8F%92%E5%80%BC) · [切比雪夫多项式 · 百度百科](https://baike.baidu.com/item/%E5%88%87%E6%AF%94%E9%9B%AA%E5%A4%AB%E5%A4%9A%E9%A1%B9%E5%BC%8F) · [切比雪夫多项式 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%88%87%E6%AF%94%E9%9B%AA%E5%A4%AB%E5%A4%9A%E9%A1%B9%E5%BC%8F) · [重心插值 · 百度百科](https://baike.baidu.com/item/%E9%87%8D%E5%BF%83%E6%8F%92%E5%80%BC%E6%B3%95) · [重心插值 · 知乎](https://www.zhihu.com/search?type=content&q=%E9%87%8D%E5%BF%83%E6%8F%92%E5%80%BC)

### 5. 回归分析

- **线性回归（OLS / 普通最小二乘法）**：一元/多元、带权、带约束最小二乘，统一学习器 `CreateRegression`。
- **非线性回归**：`LSFitNonlinear*` 配合 LM（列文伯格-马夸尔特法）、L-BFGS（有限内存拟牛顿法）；`TLearn` 类型 `ltLM / ltLM_MT / ltLM_Ensemble / ltLM_Ensemble_MT`、`ltLBFGS / ltLBFGS_MT / ltLBFGS_MT_Mod / ltLBFGS_Ensemble / ltLBFGS_Ensemble_MT`、`ltMonteCarlo` Monte Carlo（蒙特卡洛）交叉验证。
- **逻辑回归与评分卡**：`Z.Industry.CreditScore` 分箱、WOE（证据权重）、IV（信息值）、`FitLogistic`、`PredictLogit`、概率→信用分刻度；`logit.inc` 多项 Logit（逻辑斯蒂回归）`MNLTrainH` 与多分类评估。
- **判别与降维**：Fisher LDA（费希尔线性判别分析，`LDA.inc`、`Z.Learn.LDA`）、PCA（主成分分析，`PCABuildBasis` 等）。
- **正则化、收缩与集成**：带权/带约束最小二乘、`ltLBFGS_MT_Mod`、`*_Ensemble` 集成系列。
- **模型评估**：`CrossValidateTrainer`、KFoldCV（K 折交叉验证）、RMSE（均方根误差）/MAE（平均绝对误差）/分类错误率/平均交叉熵；信用模型的 `ScoreAUC`（AUC（受试者工作特征曲线下面积））、`ScoreGini`（Gini（基尼系数））、`ScoreKS`（KS（科尔莫戈罗夫-斯米尔诺夫统计量））、`PopulationStabilityIndex (PSI)`（群体稳定性指标）、`BinningValid`。

> **知识链接**：[线性回归 · 百度百科](https://baike.baidu.com/item/%E7%BA%BF%E6%80%A7%E5%9B%9E%E5%BD%92) · [线性回归 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%BA%BF%E6%80%A7%E5%9B%9E%E5%BD%92) · [逻辑回归 · 百度百科](https://baike.baidu.com/item/%E9%80%BB%E8%BE%91%E5%9B%9E%E5%BD%92) · [逻辑回归 · 知乎](https://www.zhihu.com/search?type=content&q=%E9%80%BB%E8%BE%91%E5%9B%9E%E5%BD%92) · [主成分分析 · 百度百科](https://baike.baidu.com/item/%E4%B8%BB%E6%88%90%E5%88%86%E5%88%86%E6%9E%90) · [主成分分析 · 知乎](https://www.zhihu.com/search?type=content&q=%E4%B8%BB%E6%88%90%E5%88%86%E5%88%86%E6%9E%90) · [线性判别分析 · 百度百科](https://baike.baidu.com/item/%E7%BA%BF%E6%80%A7%E5%88%A4%E5%88%AB%E5%88%86%E6%9E%90) · [线性判别分析 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%BA%BF%E6%80%A7%E5%88%A4%E5%88%AB%E5%88%86%E6%9E%90) · [交叉验证 · 百度百科](https://baike.baidu.com/item/%E4%BA%A4%E5%8F%89%E9%AA%8C%E8%AF%81) · [交叉验证 · 知乎](https://www.zhihu.com/search?type=content&q=%E4%BA%A4%E5%8F%89%E9%AA%8C%E8%AF%81)

### 6. 机器学习、分类、聚类与决策智能

- **近邻与距离索引**：`Z.Learn.KDTree`、`Z.Learn.FastKDTree*`（KDTree（KD 树），C / D / E / I8 / I16 / I32 / I64 / S 九种存储形态，1–24 维及 48/52/56/64/72/96/128/156/192/256/384/512/800/1024 等高维）、`Fast_Search_Nearest_K*`、候选池、矩阵批量检索、`TLearnType.ltKDT` 分类/回归。
- **聚类**：K-Means（K 均值聚类，`Z.Learn.KM`、`KMeansCluster`、`ltKM`、`Z.MemoryRaster.CVTOOL.KMeans` 图像量化）、DBSCAN（基于密度的噪声应用空间聚类，`Z.Learn.DBSCAN` 自动邻域、Silhouette（轮廓系数）评分）、层次/自动聚类 `Auto_Cluster / KMean_Cluster / BuildKDTree_Cluster`、PCA（主成分分析）高维投影。
- **决策树与集成**：CART（分类与回归树）决策树（`Z.Learn.DecisionTree`：Gini（基尼不纯度）、Fit/Predict/PredictClass/Explain/ToText、树统计）、随机决策森林（Random Forest / 随机森林，`forest.inc` / `DFBuildRandomDecisionForest` / `ltForest`）、MLP（多层感知机）神经网络（`trainbase.inc` / `train.inc` / `trainEnsemble.inc`：0/1/2 隐层，B0–B2 二分类、R0–R2 回归、C0–C2 多分类，LM/L-BFGS/Monte Carlo 训练、Bagging（自助聚合）集成、KFoldCV（K 折交叉验证））。
- **支持向量机**：`Z.Learn.SVM`（SVM / 支持向量机）C-SVC（C 支持向量分类）、Nu-SVC（Nu 支持向量分类）、多分类 `TrainMultiClassSVM`、SVR（支持向量回归）`TrainSVR / PredictSVR`、One-Class SVM（单类支持向量机）`TrainOneClassSVM / PredictOneClassSVM`、交叉验证与鲁棒性测试。
- **判别、降维与概率模型**：Fisher LDA（费希尔线性判别分析）、PCA（主成分分析）主成分；朴素贝叶斯（Naive Bayes）`Z.Learn.TextBayes`（多项式 NB（朴素贝叶斯）、CJK（中日韩文字）分词）与 `Z.Industry.SupportTriage`（校准、混淆矩阵、Top tokens）；分布式/矩阵分解见降维与推荐。
- **图、推荐、规则与组合优化**：PageRank（网页排名算法，`Z.Learn.PageRank` 幂迭代、入度数组）、协同过滤与 SVD（奇异值分解，`Z.Learn.Recommend` ItemCF（物品协同过滤）、SVD、隐式反馈 SVD、内容亲和、冷启动、评估）、关联规则 Apriori（先验算法，`Z.Learn.AssociationRules` 1–3 项集、规则挖掘、推荐）、TSP（旅行商问题，`Z.Learn.TSP` 最近邻 + 2-opt（两交换局部搜索））。
- **特征工程与模式识别**：SIFT（尺度不变特征变换）尺度空间/极值/关键点/主方向/描述子/Lowe（洛威比值检验）匹配；HOG（方向梯度直方图，`Z.MemoryRaster.Histogram`）；33 个纹理特征（`Z.Learn.Texture`）；`Z.Learn.Patch` 块统计与形态学。

> **知识链接**：[支持向量机 · 百度百科](https://baike.baidu.com/item/%E6%94%AF%E6%8C%81%E5%90%91%E9%87%8F%E6%9C%BA) · [支持向量机 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%94%AF%E6%8C%81%E5%90%91%E9%87%8F%E6%9C%BA) · [随机森林 · 百度百科](https://baike.baidu.com/item/%E9%9A%8F%E6%9C%BA%E6%A3%AE%E6%9E%97) · [随机森林 · 知乎](https://www.zhihu.com/search?type=content&q=%E9%9A%8F%E6%9C%BA%E6%A3%AE%E6%9E%97) · [K均值聚类 · 百度百科](https://baike.baidu.com/item/K-means%E8%81%9A%E7%B1%BB%E7%AE%97%E6%B3%95) · [K均值聚类 · 知乎](https://www.zhihu.com/search?type=content&q=K%E5%9D%87%E5%80%BC%E8%81%9A%E7%B1%BB) · [DBSCAN · 百度百科](https://baike.baidu.com/item/DBSCAN) · [DBSCAN · 知乎](https://www.zhihu.com/search?type=content&q=DBSCAN) · [PageRank · 百度百科](https://baike.baidu.com/item/PageRank) · [PageRank · 知乎](https://www.zhihu.com/search?type=content&q=PageRank) · [尺度不变特征变换 · 百度百科](https://baike.baidu.com/item/%E5%B0%BA%E5%BA%A6%E4%B8%8D%E5%8F%98%E7%89%B9%E5%BE%81%E5%8F%98%E6%8D%A2) · [尺度不变特征变换 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%B0%BA%E5%BA%A6%E4%B8%8D%E5%8F%98%E7%89%B9%E5%BE%81%E5%8F%98%E6%8D%A2)

### 7. 最优化算法

- **内置优化器**：L-BFGS（有限内存拟牛顿法，`lbfgs.inc` / `MinLBFGSIteration`）、Levenberg–Marquardt（列文伯格-马夸尔特法，非线性最小二乘，`minlm.inc` / `MinLMIteration`）、共轭梯度法（Conjugate Gradient）与线性搜索（Line Search，`linmin.inc`）、神经网络训练优化（`train.inc`：LM / L-BFGS / Monte Carlo（蒙特卡洛）/ Bagging（自助聚合））。
- **NLOPT 全家桶（`Z.Learn.NLOPT.pas` + 24 个子单元，`TNloptAlgorithm` 共 45 个算法值）**：NLOPT（非线性优化库）统一门面 `TNloptOpt`（构造 `Create(alg, n)`、`Dispatch`、`Clone_As`、`Ensure_Local_Optimizer`、`Run_Elimdim`，目标/梯度/约束/边界/容差/回调/参数）。
- **NLOPT 全局 DIRECT 族（DIRECT（分割矩形全局优化））**：`GN_DIRECT`（全局 DIRECT）、`GN_DIRECT_L`（局部偏置 DIRECT）、`GN_DIRECT_L_RAND`（随机局部偏置 DIRECT）、`GN_DIRECT_NOSCAL`（无缩放 DIRECT）、`GN_DIRECT_L_NOSCAL`（无缩放局部偏置 DIRECT）、`GN_DIRECT_L_RAND_NOSCAL`（无缩放随机局部偏置 DIRECT）、`GN_ORIG_DIRECT`（原始 DIRECT）、`GN_ORIG_DIRECT_L`（原始局部偏置 DIRECT）。
- **NLOPT 全局进化/随机族**：`GD_STOGO`（随机全局优化 STOGO）、`GD_STOGO_RAND`（随机化 STOGO）、`GN_CRS2_LM`（受控随机搜索 + 列文伯格-马夸尔特）、`GN_ISRES`（改进随机搜索）、`GN_ESCH`（进化策略）、`GN_AGS`（自适应全局搜索）。
- **NLOPT 全局+局部混合**：`GN_MLSL`（多级单链接）、`GD_MLSL`（梯度多级单链接）、`GN_MLSL_LDS`（低差异序列多级单链接）、`GD_MLSL_LDS`（梯度低差异序列多级单链接）、`G_MLSL`（通用多级单链接）、`G_MLSL_LDS`（通用低差异序列多级单链接）。
- **NLOPT 无导数局部**：`LN_NELDERMEAD`（内尔德-米德单纯形法）、`LN_SBPLX`（子空间单纯形法）、`LN_PRAXIS`（主轴法）、`LN_COBYLA`（线性逼近约束优化）、`LN_BOBYQA`（有界二次逼近优化）、`LN_NEWUOA`（无约束二次逼近优化）、`LN_NEWUOA_BOUND`（带边界二次逼近优化）。
- **NLOPT 梯度类局部**：`LD_LBFGS`（有限内存 BFGS）、`LD_LBFGS_NOCEDAL`（无 Nocedal 预处理的 L-BFGS）、`LD_VAR1`（VAR1 变尺度法）、`LD_VAR2`（VAR2 变尺度法）、`LD_TNEWTON`（截断牛顿法）、`LD_TNEWTON_RESTART`（重启截断牛顿法）、`LD_TNEWTON_PRECOND`（预处理截断牛顿法）、`LD_TNEWTON_PRECOND_RESTART`（预处理重启截断牛顿法）、`LD_MMA`（移动渐近线法）、`LD_CCSAQ`（保守凸可分离近似二次规划）、`LD_SLSQP`（序列最小二乘规划）。
- **NLOPT 增广拉格朗日约束包装**：`LN_AUGLAG`（无导数增广拉格朗日法）、`LD_AUGLAG`（梯度增广拉格朗日法）、`LN_AUGLAG_EQ`（无导数等式增广拉格朗日法）、`LD_AUGLAG_EQ`（梯度等式增广拉格朗日法）、`AUGLAG`（增广拉格朗日法）、`AUGLAG_EQ`（等式增广拉格朗日法）；Luksan（卢克桑）子单元 `Luksan_PLIP`（变尺度 PLIP）、`Luksan_PLIS`（PLIS 有限内存拟牛顿）、`Luksan_PNET`（截断牛顿 4 变体）、`Luksan_Subs`（卢克桑公共子程序），以及 `Sobol`（索博尔低差异序列）。
- **运筹与决策算法**：EOQ（经济订货批量）/经济批量、安全库存、再订货点、周期服务水平、缺货损失、补货频率、Croston（克罗森间歇需求预测）、季节指数、ABC（ABC 分类）；换型经济批量与回收期；OEE（设备综合效率）、Takt（节拍时间）、产线平衡、MTBF（平均故障间隔时间）/MTTR（平均修复时间）；仓库 S 形/最优拣选路径、动销率货位分配、批量拣选；8 站点配送顺序（人工/最近邻/时间窗）、Erlang B/C（埃尔朗 B/C 排队公式）服务水平与排班；一维卷材/裁片套料 `CutNest`；价格弹性、最优折扣、现金折扣与盈亏平衡；Weibull（威布尔分布）可靠度/CDF（累积分布函数）/风险率/MTTF（平均无故障时间）/最优维修间隔；PlantFlow（工厂现金流）库存现金、现金周期、盈亏平衡月数；EVM（挣值管理）挣值、关键路径、延期赔偿、保留金；分时电价/需量/移峰、PUE（电能利用效率）/COP（性能系数）、泵工况、风电 AEP（年发电量）、光伏清洗、冷链与氨氮预测。

> **知识链接**：[拟牛顿法 · 百度百科](https://baike.baidu.com/item/%E6%8B%9F%E7%89%9B%E9%A1%BF%E6%B3%95) · [拟牛顿法 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%8B%9F%E7%89%9B%E9%A1%BF%E6%B3%95) · [列文伯格-马夸尔特算法 · 百度百科](https://baike.baidu.com/item/Levenberg-Marquardt%E7%AE%97%E6%B3%95) · [列文伯格-马夸尔特算法 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%88%97%E6%96%87%E4%BC%AF%E6%A0%BC-%E9%A9%AC%E5%A4%B8%E5%B0%94%E7%89%B9%E7%AE%97%E6%B3%95) · [单纯形法 · 百度百科](https://baike.baidu.com/item/%E5%8D%95%E7%BA%AF%E5%BD%A2%E6%B3%95) · [单纯形法 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%8D%95%E7%BA%AF%E5%BD%A2%E6%B3%95) · [序列最小二乘规划 · 百度百科](https://baike.baidu.com/item/%E5%BA%8F%E5%88%97%E6%9C%80%E5%B0%8F%E4%BA%8C%E4%B9%98%E8%A7%84%E5%88%92) · [序列最小二乘规划 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%BA%8F%E5%88%97%E6%9C%80%E5%B0%8F%E4%BA%8C%E4%B9%98%E8%A7%84%E5%88%92) · [增广拉格朗日法 · 百度百科](https://baike.baidu.com/item/%E5%A2%9E%E5%B9%BF%E6%8B%89%E6%A0%BC%E6%9C%97%E6%97%A5%E6%B3%95) · [增广拉格朗日法 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%A2%9E%E5%B9%BF%E6%8B%89%E6%A0%BC%E6%9C%97%E6%97%A5%E6%B3%95) · [经济订货批量 · 百度百科](https://baike.baidu.com/item/%E7%BB%8F%E6%B5%8E%E8%AE%A2%E8%B4%A7%E6%89%B9%E9%87%8F) · [经济订货批量 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%BB%8F%E6%B5%8E%E8%AE%A2%E8%B4%A7%E6%89%B9%E9%87%8F)

### 8. 计算机视觉 / OpenCV（开源计算机视觉库）等价算法（`Z.MemoryRaster.CVTOOL.*`，60 单元）

所有 CV（计算机视觉）工具共享 `Z.MemoryRaster` 的 `TRasterPlane` 与 `TMRaster`，纯 CPU 实现，覆盖 OpenCV 常见模块的 Pascal 等价物并做了 Z 系扩展。

- **像素与算术**：`Base`、`Arithmetic`、`Channels`、`LUT`（查找表）、`Normalize`、`CoreExtra`、`Stats`——Add / Sub / AbsDiff / AddWeighted / Min / Max / Bitwise / ComparePlane、Split / Merge / Swap、MinMaxLoc / MeanStdDev / CountNonZero / Sum / Norm / NormDiff、ConvertScaleAbs / Accumulate / Reduce / Sort / HistogramEMD（直方图推土机距离）。
- **色彩、阈值与直方图**：`Color`、`HLS`、`Threshold`、`Histogram`、`Clahe`——RGB（红绿蓝）↔HSV（色相-饱和度-明度）/HLS（色相-亮度-饱和度）、InRange（范围阈值）、全局/自适应/Otsu（大津法）/三角阈值、直方图计算/掩膜/均衡化/归一化/反投影/比较、CLAHE（对比度受限自适应直方图均衡化）。
- **滤波与去噪**：`Blur`、`Gaussian`、`Bilateral`、`Filter2D`、`FilterExtra`、`Border`、`Photo`——方框/中值/高斯/双边/可分离/SqrBox（方框）滤波、Gabor（伽博）核与滤波、`CopyMakeBorder`（边界扩展）、`FastNlMeansDenoising`（快速非局部均值去噪）、SeamlessClone（无缝克隆）、光照/色彩/纹理修改。
- **导数、边缘与几何变换**：`Deriv`、`Canny`、`Laplacian`、`Sobel`、`Pyr`、`Remap`、`Resize`、`Geometry`、`GeometryExtra`、`Warp`、`WarpPolar`——Sobel（索贝尔算子）/Laplacian（拉普拉斯算子）/Canny（坎尼边缘检测）、Pyr（图像金字塔）上下采样、Remap（重映射）、Resize（缩放）、翻转/转置/旋转/拼接/裁剪、仿射/透视变换矩阵与 Warp（几何变形）、WarpPolar（极坐标变换）。
- **角点检测**：`Corner`、`CornerExtra`——Harris（哈里斯角点）响应、MinEigenVal（最小特征值）、GoodFeaturesToTrack（优质角点检测）、CornerSubPix（亚像素角点）、PreCornerDetect（预角点检测）。
- **特征点与描述子**：`Sift`、`Surf`、`Orb`、`Brisk`、`Fast`、`Features`、`HOG`——SIFT（尺度不变特征变换）/SURF（加速稳健特征）/ORB（定向 FAST 与旋转 BRIEF）/BRISK（二进制稳健不变尺度关键点）/FAST（快速角点检测）检测与描述、`MatchDescriptorsL2`（L2（L2 范数）匹配）、`DescriptorDistanceSquared`、`Norm`、HOG（方向梯度直方图）描述子（`HOGDescriptorLength / HOGDescriptorPlane / HOGGrid`）。
- **几何、标定、轮廓与形状**：`Homography`（单应性矩阵）、`Calib3D`（三维标定）、`Contours`、`Shape`、`Moments`、`MatchShapes`——`FindHomography`、`EstimateAffine2D / AffinePartial2D`、Rodrigues（罗德里格斯旋转公式）矩阵互转、`ProjectPoints`、`UndistortPoints`、`CVTOOLZeroDistortion`；轮廓查找、面积、周长、外接矩形、质心、凸包、凸性缺陷、多边形逼近、点在多边形内；最小外接圆、最小面积矩形、`FitLine(L2)`（L2 拟合）、`FitEllipse`（椭圆拟合）、最小外接三角形、凸包相交；轮廓矩、Hu（胡氏矩）矩、`MatchShapes`（形状匹配）。
- **连通域、斑点与距离变换**：`ConnectedComponents`（连通域标记）、`BlobDetector`（斑点检测）、`DistanceTransform`（距离变换）、`FloodFill`（漫水填充）——连通域标签与统计、斑点检测、距离变换、漫水填充。
- **形态学与分割**：`Morph`、`Mser`、`Segmentation`、`GrabCut`、`Contours`、`Threshold`——矩形/十字/椭圆/自定义结构元，腐蚀/膨胀/开闭/梯度/顶帽/黑帽、MSER（最大稳定极值区域）、分水岭、金字塔均值漂移（Mean Shift）、GrabCut（图割分割）。
- **直线与圆检测**：`Hough`（霍夫变换）——`HoughCircles`（霍夫圆检测）、`HoughLines`（霍夫直线检测）、`HoughLinesP`（概率霍夫直线检测）。
- **模板匹配**：`TemplateMatch`——SQDIFF（平方差匹配）/ CCORR（互相关匹配）/ CCOEFF（相关系数匹配）归一化匹配、`BestMatch`、`FindMatches`、绘制匹配框。
- **运动与配准**：`OpticalFlow`、`PhaseCorrelate`——金字塔 Lucas-Kanade（卢卡斯-卡纳德光流）、稠密 LK（Lucas-Kanade）、Farneback（法尔内巴克稠密光流）、PhaseCorrelate（相位相关）。
- **统计降维与矩阵求解**：`Statistical`、`KMeans`——PCA（主成分分析）/SVD（奇异值分解）的 Compute / Project / BackProject / GetMean / GetEigenvalue / GetEigenvector / GetU / GetS / GetVt / Reconstruct；`SolveLinearSystem`、`InvertMatrix`；一维 KMeans（K 均值聚类）与颜色量化。
- **编码识别与修复增强**：`Barcode`（一维条码）、`QRCode`（二维码）（一维条码线/平面解码、QR 网格/平面解码、初始化与模块写入）；`Inpaint`（图像修复）、`Photo`、`Clahe`、`Normalize`（修复、无缝克隆、光照/色彩/纹理修改、NL-Means（非局部均值）、CLAHE、归一化）。
- **Z 系扩展**：`Z.MemoryRaster.MorphologyExpression` 形态学表达式 DSL（领域特定语言）、`MorphologyBinaryzation`、`Morphomatics`、`MorphologySegmentation`（`BuildGeometryV1/V2`，两篇论文实现）、`Z.MemoryRaster.DocumentTextDetector` 文档文本/版面检测、`Z.MemoryRaster.SigmaGaussian`。

> **知识链接**：[计算机视觉 · 百度百科](https://baike.baidu.com/item/%E8%AE%A1%E7%AE%97%E6%9C%BA%E8%A7%86%E8%A7%89) · [计算机视觉 · 知乎](https://www.zhihu.com/search?type=content&q=%E8%AE%A1%E7%AE%97%E6%9C%BA%E8%A7%86%E8%A7%89) · [霍夫变换 · 百度百科](https://baike.baidu.com/item/%E9%9C%8D%E5%A4%AB%E5%8F%98%E6%8D%A2) · [霍夫变换 · 知乎](https://www.zhihu.com/search?type=content&q=%E9%9C%8D%E5%A4%AB%E5%8F%98%E6%8D%A2) · [坎尼边缘检测 · 百度百科](https://baike.baidu.com/item/Canny%E8%BE%B9%E7%BC%98%E6%A3%80%E6%B5%8B) · [坎尼边缘检测 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%9D%8E%E5%B0%BC%E8%BE%B9%E7%BC%98%E6%A3%80%E6%B5%8B) · [方向梯度直方图 · 百度百科](https://baike.baidu.com/item/%E6%96%B9%E5%90%91%E6%A2%AF%E5%BA%A6%E7%9B%B4%E6%96%B9%E5%9B%BE) · [方向梯度直方图 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%96%B9%E5%90%91%E6%A2%AF%E5%BA%A6%E7%9B%B4%E6%96%B9%E5%9B%BE) · [光流法 · 百度百科](https://baike.baidu.com/item/%E5%85%89%E6%B5%81%E6%B3%95) · [光流法 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%85%89%E6%B5%81%E6%B3%95) · [分水岭算法 · 百度百科](https://baike.baidu.com/item/%E5%88%86%E6%B0%B4%E5%B2%AD%E7%AE%97%E6%B3%95) · [分水岭算法 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%88%86%E6%B0%B4%E5%B2%AD%E7%AE%97%E6%B3%95) · [模板匹配 · 百度百科](https://baike.baidu.com/item/%E6%A8%A1%E6%9D%BF%E5%8C%B9%E9%85%8D) · [模板匹配 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%A8%A1%E6%9D%BF%E5%8C%B9%E9%85%8D) · [直方图均衡化 · 百度百科](https://baike.baidu.com/item/%E7%9B%B4%E6%96%B9%E5%9B%BE%E5%9D%87%E8%A1%A1%E5%8C%96) · [直方图均衡化 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%9B%B4%E6%96%B9%E5%9B%BE%E5%9D%87%E8%A1%A1%E5%8C%96)

### 9. 图表体系（`Z.DrawEngine.Chart.*`，32 单元、85 个系列类）

- **2D 基础统计与业务图表**：折线 `TChartLineSeries`、面积 `TChartAreaSeries`；柱/条 6 类 `TChartBarSeries`、Pareto（帕累托）`TChartParetoSeries`、Lollipop（棒棒糖）`TChartLollipopSeries`、Diverging（发散）`TChartDivergingSeries`、Stack100（百分比堆叠）`TChartStack100Series`、Gantt（甘特图）`TChartGanttSeries`；饼/仪表 3 类 `TChartPieSeries`（切片 `TChartPieSlice`）、Gauge（仪表盘）`TChartGaugeSeries`、ProgressRing（进度环）`TChartProgressRingSeries`；散点/气泡 `TChartScatterSeries`、`TChartBubbleSeries`。
- **2D 分布、区间与评估**：直方图 `TChartHistogramSeries`、箱线图 `TChartBoxSeries`（容器 `TChartBoxGroup`）、K 线 `TChartCandleSeries`、OHLC（开盘-最高-最低-收盘）`TChartOhlcSeries`、误差棒 `TChartErrorBarSeries`、热力图 `TChartHeatmapSeries`、ROC（受试者工作特征曲线）`TChartRocSeries`（`TChartRocPoint`）。
- **2D 复合与对比（9 类）**：瀑布 `TChartWaterfallSeries`、哑铃 `TChartDumbbellSeries`、子弹 `TChartBulletSeries`、分组 `TChartGroupedSeries`、小提琴 `TChartViolinSeries`、蜂群 `TChartBeeswarmSeries`、六边形分箱 `TChartHexbinSeries`、区间面积 `TChartRangeAreaSeries`、斜率 `TChartSlopeSeries`（容器 `TChartCompositeGroup`）。
- **2D 层级、流向与关系（16 类）**：多列 `TChartMultiColumnSeries`、雷达 `TChartRadarSeries`、河流 `TChartStreamGraphSeries`、百分比面积 `TChartArea100Series`、Mekko（马赛克图）`TChartMekkoSeries`、聚类 `TChartClusterSeries`、和弦 `TChartChordSeries`、径向柱 `TChartRadialBarSeries`、玫瑰 `TChartRoseSeries`、树图 `TChartTreemapSeries`、漏斗 `TChartFunnelSeries`、金字塔 `TChartPyramidSeries`、桑基 `TChartSankeySeries`、旭日 `TChartSunburstSeries`、凹凸 `TChartBumpSeries`、平行坐标 `TChartParallelSeries`。
- **3D 深度与实体图表**：网格 3D `TChartGrid3DSeries`（`Depth3D` 配套 `TChartDepthFrame / TChartGridAxis / TChartGridData`）；`Disc3D` 4 类（`TChartPie3DSeries`、`TChartDonut3DSeries`、`TChartFunnel3DSeries`、`TChartGauge3DSeries`）；`Solid3D` 6 类（`TChartBar3DSeries`、`TChartStack1003DSeries`、`TChartPyramid3DSeries`、`TChartBars3DSeries`、`TChartWaterfall3DSeries`、`TChartVoxel3DSeries`（体素图））。
- **3D 投影图表**：`Project3D` 9 类（`TChartBar3DProjSeries`、`TChartStack1003DProjSeries`、`TChartCylinder3DProjSeries`、`TChartCone3DProjSeries`、`TChartPyramid3DProjSeries`、`TChartBars3DProjSeries`、`TChartWaterfall3DProjSeries`、`TChartVoxel3DProjSeries`、`TChartFunnel3DProjSeries`）；`ProjectDisc` 3 类（`TChartDisc3DProjSeries`、`TChartDonut3DProjSeries`、`TChartGauge3DProjSeries`）。
- **3D 曲面与点云（17 类）**：Area3D / Area3DProj、Ribbon3D / Ribbon3DProj、Matrix3D、Surface3D / Surface3DProj、Mesh3D / Mesh3DProj、Contour3D / Contour3DProj、Ridge3D / Ridge3DProj、Cloud3D / Cloud3DProj、Scatter3D / Scatter3DProj。
- **图表引擎能力**：`TChart` 门面、坐标轴 `TChartAxis / TChartAxisScale / Edge / Tick`、`Base`（Theme / Stack / CoordMode / Range）、`Data` 数据表、系列注册表 `Series`、图例 `Legend`、参考线与标注 `Reference`；3D 空间（Camera / ProjectionMode / Light / `TChartScene` / 近平面裁剪 / 背面剔除 / 雾）；仪表板 `Window`（`TChartBoard`、KPI（关键绩效指标）、Memo、Chart 角色、Cell、Title）、`Canvas`、`All`。
- **Chart.Learn 数据配方（12 个）**：Correlation（相关分析）、Normal（正态分析）、Describe（描述统计）、KMeans（K 均值聚类）、SPC（统计过程控制）、Survival（生存分析）、LogRank（对数秩检验）、Xbar（均值控制图）、Elbow（肘部法）、Pareto（帕累托分析）、Trend（趋势分析）等，直接调用 `Z.Learn / Z.Industry` 统计结果生成图。
- **制图脚本与 ScriptChart 体系**：`Z.DrawEngine.ScriptChart`、`ScriptChart.ChartDoc`、`ScriptChart.Markdown`（图表脚本与 Markdown 渲染图表）；`ScriptBoard` 支持 `script`、`learn`、`diagram`、`spark` 及已注册系列类型（`bar`、`bars3d`、`surface3d` 等），窗口单元格支持 `kpi`、`sparkline`。

> **知识链接**：[直方图 · 百度百科](https://baike.baidu.com/item/%E7%9B%B4%E6%96%B9%E5%9B%BE) · [直方图 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%9B%B4%E6%96%B9%E5%9B%BE) · [箱线图 · 百度百科](https://baike.baidu.com/item/%E7%AE%B1%E7%BA%BF%E5%9B%BE) · [箱线图 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%AE%B1%E7%BA%BF%E5%9B%BE) · [桑基图 · 百度百科](https://baike.baidu.com/item/%E6%A1%91%E5%9F%BA%E5%9B%BE) · [桑基图 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%A1%91%E5%9F%BA%E5%9B%BE) · [雷达图 · 百度百科](https://baike.baidu.com/item/%E9%9B%B7%E8%BE%BE%E5%9B%BE) · [雷达图 · 知乎](https://www.zhihu.com/search?type=content&q=%E9%9B%B7%E8%BE%BE%E5%9B%BE) · [瀑布图 · 百度百科](https://baike.baidu.com/item/%E7%80%91%E5%B8%83%E5%9B%BE) · [瀑布图 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%80%91%E5%B8%83%E5%9B%BE) · [甘特图 · 百度百科](https://baike.baidu.com/item/%E7%94%98%E7%89%B9%E5%9B%BE) · [甘特图 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%94%98%E7%89%B9%E5%9B%BE)

### 10. 渲染引擎与编解码器（`Source/Render/`）

- **光栅核心 `Z.MemoryRaster`**：`TMRaster`、`TSequenceMemoryRaster`、`TRasterPlane`；RGBA（红绿蓝透明通道）/ BGRA / ARGB / ABGR / RGB24 / BGR24 / Gray8（8 位灰度）/ RGB555 / RGB565 / Alpha32（32 位透明通道）/ Cubl32 等像素编码（含 Pre 预乘与 Gamma（伽马校正）变体）；绘制、采样、混合、几何、裁剪、序列帧；字体光栅 `TFontRaster`（默认/大字体 RES、`MemoryRasterFont.zFont`）；内部序列化 ZLib / Deflate（DEFLATE 压缩）/ BRRC（块游程编码）/ YV12 / HalfYUV / QuartYUV（YUV 色度抽样格式）；形态学表达式 DSL（领域特定语言）、二值化、形态学分割、SigmaGaussian 与文档文本检测。
- **PNG（便携式网络图形）编解码**：`Z.MemoryRaster.PNG`（Checksum（校验和）/ Chunks（数据块）/ Common / Compress / Decode / Encode / Filter / Raster）——Gray（灰度）/ RGB（红绿蓝）/ Palette（调色板）/ Gray+Alpha（灰度+透明）/ RGBA、1/2/4/8/16 位、Adam7（Adam7 隔行扫描）、五种行滤波、Deflate（DEFLATE 压缩）压缩级别与输出格式选择。
- **JPEG（联合图像专家组图像标准）编解码**：`Z.MemoryRaster.JPEG`（BitStream / Coder / ColorTransforms / DICT / Huffman / Image_LIB / Lossless / MapIterator / Marker / Type_LIB）——baseline（基线模式）/ progressive（渐进模式）/ extended（扩展模式）/ lossless（无损模式）、YCbCr / Gray / CMYK / YCCK / RGB 色彩空间、8/16 位内部精度、1/2·1/4·1/8 缩放解码、IDCT（逆离散余弦变换）/ Huffman（霍夫曼编码）/ 色彩变换。
- **JPEG-LS（无损 JPEG 标准）编解码**：`Z.JLS.*`（BaseCodec / BitIO / Codec / Decoder / Encoder / Global / Jpegmark / Lossless / Lossy / Melcode）——LOCO-I（低复杂度无损压缩）预测 + Golomb（哥伦布编码）+ 游程，无损/近无损（`AllowedLossyError`）、单色/多分量、8/16 位、行/像素/平面交织。
- **WEBP（WebP 图像格式）编解码**：`Z.MemoryRaster.WEBP`（Alpha / BitReader / Common / Container / Encode / Huffman / Raster / VP8 / VP8Enc / VP8L / VP8Tables）——VP8（VP8 有损编码）/ VP8L（VP8 无损编码）、Alpha（透明通道）、容器封装与编码器。
- **Motion、视频与动画**：`Z.MemoryRaster.Motion`（运动帧序列）帧/序列格式；Y4M（YUV4MPEG2 视频序列）序列与 H264（H.264/AVC 视频编码）IO 接口；`Z.DrawEngine` 动画与序列帧。
- **AGG（抗锯齿几何渲染库）2.4 矢量光栅化**：`Z.Agg.*` 133 单元 + 24 个 PixelFormat（像素格式）`.inc`——路径存储、Bezier（贝塞尔曲线）、坐标转换器（`ConvTransform / ConvCurve / ConvContour / ConvDash / ConvSmooth`）、抗锯齿扫描线光栅化器（`RasterizerScanlineAA / RasterizerCellsAA / RasterizerSlCLIP / RasterizerOutline`）、扫描线与跨度（`ScanlineBin / ScanlineU8 / Scanline32* / Span**`）、渲染器（`RenderBase / RenderScanlineAA / RenderOutline / RenderScanline`）、渐变、仿射/透视/双线性变换、Gamma（伽马校正）、箭头、`RenderingBuffer` 与 24 种像素格式访问器。
- **DrawEngine 与 UI（用户界面）**：`Z.DrawEngine` 画布、图层、绘制命令、文本、矢量、阴影、混合、缓存、动画、特效；`Z.DrawEngine.UI.*` 12 单元（Core / App / Widgets / Window / List / Combo / Popup / Text / Image / Anim / Theme / Types）即时与保留混合 UI 控件库；`Z.DrawEngine.Coord3D`、`Coord3D.Scene`、`Node` 场景图；`PictureViewer`、`BoxListTool`。
- **平台接口**：`DrawInterfaceInFMX`（Windows / macOS / iOS / Android）、`DrawInterfaceInVCL`、`LCL_Opengl`（FPC / Lazarus 下的 OpenGL 宿主）、`LCLDrawEngineControl`、`LCLDrawEngineImage`。

> **知识链接**：[PNG · 百度百科](https://baike.baidu.com/item/PNG) · [PNG · 知乎](https://www.zhihu.com/search?type=content&q=PNG) · [JPEG · 百度百科](https://baike.baidu.com/item/JPEG) · [JPEG · 知乎](https://www.zhihu.com/search?type=content&q=JPEG) · [WebP · 百度百科](https://baike.baidu.com/item/WebP) · [WebP · 知乎](https://www.zhihu.com/search?type=content&q=WebP) · [H.264 · 百度百科](https://baike.baidu.com/item/H.264) · [H.264 · 知乎](https://www.zhihu.com/search?type=content&q=H.264) · [抗锯齿 · 百度百科](https://baike.baidu.com/item/%E6%8A%97%E9%94%AF%E9%BD%BF) · [抗锯齿 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%8A%97%E9%94%AF%E9%BD%BF) · [贝塞尔曲线 · 百度百科](https://baike.baidu.com/item/%E8%B4%9D%E5%A1%9E%E5%B0%94%E6%9B%B2%E7%BA%BF) · [贝塞尔曲线 · 知乎](https://www.zhihu.com/search?type=content&q=%E8%B4%9D%E5%A1%9E%E5%B0%94%E6%9B%B2%E7%BA%BF)

### 11. 行业扩展算法（`Z.Industry.*`，79 单元 + 8 个领域管理模型）

所有行业单元遵循同一方法论：真实照片/传感器数据输入 → 视觉或统计读数 → 物理/经济换算 → 判定与金额（`*Release`、`*Verdict`、`*Money`、`*Cost`），每个单元几乎都配有可运行 demo。

- **通用视觉质检与计量**：`BatchVision` 批量巡检（`BvSpec / BvCueName / BvRouteName / RunBatchVision / BvToCsv / BvSummary / BvVerdictText`）、`VisionMeasure` 亚像素边缘/距离/均值/斑点、`Inspect` 检出率与质检收益最优化、`DefectClass` 织物缺陷 HOG（方向梯度直方图）+SURF（加速稳健特征）+SVM（支持向量机）分类、`Surface` 涂覆钢板表面缺陷批次分析、`PhotoAudit / RealShelf / Shelf` 货架照片审计与在架率/空缺/金额。
- **纺织、服装、印染**：`Fabric` 面料瑕疵分级与成卷扣分、`FabricDefect` 布面缺陷测量、`FabricFast` 高速在线布检性能预算、`FabricLine` 整线幅面/条带分析、`WeaveColor` 错经与双光源色差、`WeaveGeom` 经纬密度/截面/缺经、`Holes` 破洞与裁损、`DyeMatch` 反射光谱/K/S（库贝尔卡-芒克 K/S 理论）三染料配方、`CutNest` 卷材/裁片套料排样、`Abrasive` 磨具粒度与植砂密度、`RopeLay` 钢丝绳捻距/捻角。
- **造纸、包装、印刷、涂层与薄膜**：`Corrugated` 瓦楞楞高/楞距/抗压指数、`CorrPitch` 五路线楞距测量、`Honeycomb` 蜂窝纸板芯格/壁厚/开孔率/克重成本、`HoneyCore` 蜂窝纸芯实拍测量、`Mesh / MeshOpen` 丝网目数/丝径/开孔率、`Coating` 涂层测厚、`Flash` 注塑飞边宽度、`Halftone` 印刷网点/阶调、`RollMark` 辊印周期溯源、`TileJoint` 瓷砖/板材接缝。
- **钢铁、建材、基建与矿业**：`SteelScratch` 带钢划伤梯度/暗通道/残差、`RebarCount` 钢筋计数与重量核算、`RebarEnds` 端面计数、`Crack / CrackShape / CrackWidth` 裂缝分级/形态/宽度/维修成本、`Gradation` 集料级配与筛分曲线、`GearContact` 齿轮接触斑点判读。
- **食品、农业与生鲜**：`Rice` 整精米率、`AppleGrade` 苹果外观分级（色度/Otsu（大津法）/形态）、`FreshWaste` 生鲜损耗归因、`Cold / ColdChain` 药品冷链越限预警与冷库温度网格。
- **能源、水务、环保与设备**：`Energy` 分时电价/需量/移峰经济性、`PueOpt` 数据中心 PUE（电能利用效率）/COP（性能系数）/小时功率、`WindCurve` 风机功率曲线与 AEP（年发电量）、`PvClean` 光伏清洗损失与收益、`PumpDuty` 泵扬程/管阻/功率/调速、`Dma` 供水 DMA（独立计量区）漏损、`Wwt` 出水氨氮预测（WWT（污水处理））、`Dga` 变压器油中溶解气体规则诊断（DGA（油中溶解气体分析））。
- **制造运营、质量、供应链与仓储**：`SPC`（统计过程控制）控制图/判异/过程能力/GR&R（量具重复性与再现性）、`Changeover` 换型经济批量、`PlantFlow` 库存现金与技改回收、`DowntimePareto` 停机帕累托、`LoadDev` 负荷偏差归因、`OrderBook` 订单本与重新定价、`Promise` 交期承诺成本、`Inventory` EOQ（经济订货批量）/安全库存/再订货点、`Warehouse` 拣选路径/动销率货位/批量拣选、`DispatchSeq` 8 站点配送顺序、`QueueStaff` Erlang B（埃尔朗 B 公式）坐席与排班、`LabTrend` 参考区间与趋势、`PartPick` 备件自然语言选型、`CustomsDoc` 四类贸易单据一致性核对。
- **零售、餐饮、客服、人力与金融**：`RetailOps` Croston（克罗森间歇需求预测）/季节指数/EOQ（经济订货批量）/价格弹性/最优定价/ABC（ABC 分类）/购物篮提升、`Pricing` 边际毛利/弹性阈值/最优折扣、`MenuEng` 菜单工程四象限、`Shelf / RealShelf / PhotoAudit` 货架可用率、`Recommend` 推荐系统评估、`SupportTriage` CJK（中日韩文字）分词 + 多项式 NB（朴素贝叶斯）工单分流、`Ticket` 售后工单分类与成本、`TalentFit` 招聘六维匹配、`CreditScore` 评分卡（分箱/WOE（证据权重）/IV（信息值）/Logistic（逻辑斯蒂回归）/AUC（曲线下面积）/Gini（基尼系数）/KS（KS 统计量）/PSI（群体稳定性指标）/刻度）、`YieldFunnel` 良率漏斗、`PillCount` 药片计数与包装成本。
- **领域管理科学模型（8 个单元）**：`Z.Commerce.Growth`（增长漏斗、GMV（商品交易总额）分解、双比例 A/B（A/B 测试）、样本量/功效、RFM（最近一次消费、消费频率、消费金额）模型、CLV（客户终身价值）、CAC（客户获取成本）、GMROI（毛利投资回报率）、售罄率、退货率）；`Z.Cost.LlmPlan`（LLM（大语言模型）分层成本规划 13 个 API（应用程序接口））；`Z.Finance.Performance`（绩效统计、Brinson（布里森归因）归因、历史 VaR（在险价值）/CVaR（条件在险价值）、最大回撤、下行偏差）；`Z.Insurance.Actuarial`（链梯法 Chain Ladder、赔付率/费用率/综合成本率、免赔额与超额期望损失、续保率）；`Z.Ops.Manufacturing`（OEE（设备综合效率）、Takt（节拍时间）、产线平衡、MTBF（平均故障间隔时间）/MTTR（平均修复时间）、换型感知批量）；`Z.Project.EVM`（EVM（挣值管理）、关键路径、延期赔偿、保留金）；`Z.SaaS.Subscription`（MRR（月度经常性收入）桥、Rule of 40（40 法则）、Magic Number（魔法数字）、Cohort Retention（队列留存））；`Z.MemoryRaster.Histogram`（HOG（方向梯度直方图）特征）。

> **知识链接**：[统计过程控制 · 百度百科](https://baike.baidu.com/item/%E7%BB%9F%E8%AE%A1%E8%BF%87%E7%A8%8B%E6%8E%A7%E5%88%B6) · [统计过程控制 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%BB%9F%E8%AE%A1%E8%BF%87%E7%A8%8B%E6%8E%A7%E5%88%B6) · [六西格玛 · 百度百科](https://baike.baidu.com/item/%E5%85%AD%E8%A5%BF%E6%A0%BC%E7%8E%9B) · [六西格玛 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%85%AD%E8%A5%BF%E6%A0%BC%E7%8E%9B) · [经济订货批量 · 百度百科](https://baike.baidu.com/item/%E7%BB%8F%E6%B5%8E%E8%AE%A2%E8%B4%A7%E6%89%B9%E9%87%8F) · [经济订货批量 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%BB%8F%E6%B5%8E%E8%AE%A2%E8%B4%A7%E6%89%B9%E9%87%8F) · [在险价值 · 百度百科](https://baike.baidu.com/item/%E5%9C%A8%E9%99%A9%E4%BB%B7%E5%80%BC) · [在险价值 · 知乎](https://www.zhihu.com/search?type=content&q=%E5%9C%A8%E9%99%A9%E4%BB%B7%E5%80%BC) · [生存分析 · 百度百科](https://baike.baidu.com/item/%E7%94%9F%E5%AD%98%E5%88%86%E6%9E%90) · [生存分析 · 知乎](https://www.zhihu.com/search?type=content&q=%E7%94%9F%E5%AD%98%E5%88%86%E6%9E%90) · [A/B测试 · 百度百科](https://baike.baidu.com/search?word=A%2FB%E6%B5%8B%E8%AF%95) · [A/B测试 · 知乎](https://www.zhihu.com/search?type=content&q=A/B%E6%B5%8B%E8%AF%95) · [投资回报率 · 百度百科](https://baike.baidu.com/item/%E6%8A%95%E8%B5%84%E5%9B%9E%E6%8A%A5%E7%8E%87) · [投资回报率 · 知乎](https://www.zhihu.com/search?type=content&q=%E6%8A%95%E8%B5%84%E5%9B%9E%E6%8A%A5%E7%8E%87)

---

## 示例工程与文档体系

仓库在 `demo/Delphi/` 与 `demo/Lazarus/` 下收录 5 套可运行示例，共 866 台：Delphi 427 台，FPC / Lazarus 439 台。每台 demo 都是独立目录，目录内保留主源码、工程文件、独立 `README.md` 与一张 `screenshot.jpg`；每个套件的根目录还有一份总索引 `README.md` 和一份 PascalMake 脚本 `pmmake.pms`。

- **Render_Demo**（Delphi 107 台、Lazarus 118 台）：Z 轴渲染引擎的可运行验证套件，覆盖光栅与编解码、AGG 矢量、DrawEngine 2D/3D、ZUI 控件、图表与 ScriptChart。
- **CVTool_Demo**（Delphi 78 台、Lazarus 78 台）：计算机视觉工具演示，对应 `Z.MemoryRaster.CVTOOL.*` 的 60 个单元，包括阈值、滤波、边缘、形态学、特征、模板匹配、光流与二维码。
- **Chart_Demo**（Delphi 17 台、Lazarus 18 台）：`Z.DrawEngine.Chart.*` 图表族演示，包括趋势、分布、金融、仪表板、主题、压力测试、3D 效果与 ScriptChart。
- **Learn_Demo**（Delphi 38 台、Lazarus 38 台）：`Z.Learn.*` 统计学习演示，包括 PageRank、异常检测、分类、聚类、回归、降维与最优化器。
- **Industry_Demo**（Delphi 187 台、Lazarus 187 台）：`Z.Industry.*` 行业方案演示，覆盖制造、质检、纺织、食品、能源、供应链、零售、金融等 187 个场景。

文档组织成三级体系：单台 demo 的 `README.md` 说明编号、平台、用途、源码入口与编译方式，并嵌入同目录截图；每个套件的 `README.md` 按编号列出全部 demo 的说明与入口；[demo/README.md](demo/README.md) 汇总 5 套的定位与编译方式。Chart_Demo 原先附带的 17 篇说明以 `NOTES.md` 保留在各台目录中。所有截图统一压缩为宽 720 px 的 JPEG；Delphi 与 Lazarus 的截图分别来自各自的 `Binary/` 运行结果，少数缺失屏幕截图的条目由可执行程序运行时自动捕获或以同编号同源构建补齐，并在对应 `README.md` 中注明。

---

## 编译与运行

**编译器要求**

Delphi RAD Studio 10.2.1 或更高版本（本轮以 Delphi 13 / 37.0 Win64 验证），以及 FPC 3.2.2 + Lazarus（本轮以 Lazarus 4.8 / x86_64-win64 验证）。

**用 PascalMake 统一生成工程**

每个平台、每个套件的根目录都有一份 `pmmake.pms`。它使用 PascalMake（pmmake）的 `enumerate` 枚举该套件下所有 `_*` 主源码，自动生成缺失的 `.dproj/.lpi`，或按脚本矫正已有工程文件；写出的单元搜索路径、输出目录与构建模式全部是相对路径，不依赖 IDE 的全局库路径，也不写任何盘符绝对路径。脚本默认生成 Debug 与 Release 两种模式（默认 Release），可执行文件写入套件下的 `Binary/`，中间文件写入 `Temp/lib/`，二者都不入库。

在仓库根目录可以这样生成并编译某套示例：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

只生成或矫正工程文件、不编译时去掉 `--build`；只看计划可加 `--dry-run`。pmmake 可从 PascalMake 项目获取并放入 `PATH`。仓库内的 10 份 `pmmake.pms` 已对全部 866 台 demo 生成或矫正 427 个 `.dproj` 与 439 个 `.lpi`，零失败；全部工程文件均不含盘符路径。

**本轮编译验证**

2026-12-20 在 Windows x86_64 上，用上述脚本生成的工程对各示例套件分别抽一台进行实编。2026-12-21 完成数据库层与本轮范围收敛、清理对应示例后，仓库保留 5 套示例，10 份 `pmmake.pms` 重新生成 427 个 `.dproj` 与 439 个 `.lpi`；复验 Delphi `_217_PrimitiveLanguage` 与 Lazarus `_333_Gallery` 编译链接通过。此前 FPC 3.2.2 全路径 smoke 编译（`Z.Core`、`Z.PascalStrings`、`Z.Learn`、`Z.MemoryRaster`、`Z.DrawEngine`、`Z.Json`）为 499670 行，输出 `zAnalysis smoke ok`。

请保持 `Source/`、`Source/Render/`、`Source/Learn/` 的相对层级，很多单元用 `{$I ..\Z.Define.inc}` 引用上级公共定义。

**字体与中文**

`Source/Render` 自带 `MemoryRaster_DefaultFont.RES` 与 `MemoryRaster_LargeFont.RES`；如需调整字符集，可自行重新生成字体库。

---

## 版权与授权协议

本仓库的原创源码、示例、截图与文档由老张（PassByYou888）编写整理，按根目录 [`LICENSE`](LICENSE) 的 **GNU General Public License v3.0 or later**（GPL-3.0-or-later）发布（Copyright (C) 2026 老张）；再分发或修改（包括二进制分发）时须遵守 GPLv3，提供对应源码并保留本声明及下述第三方归属。

本仓库包含或整理了以下第三方来源与组件，其版权与许可仍归各自权利人：
- **CVTool 60 单元**（`Source/Render/ZW.MemoryRaster.CVTOOL.*` 等）：其中 57 个文件头明确引用 OpenCV `modules/...` 源码路径或标注 `Ported from`；OpenCV 4.x 为 Apache-2.0（早期 3.x 为 BSD-3-Clause）。应按 OpenCV 的上游版权、NOTICE、修改声明与许可全文保留归属；仓库不包含完整 OpenCV 工程，也不链接 OpenCV 库，但不得把相关派生单元声称为完全独立重写。
- **图形与图像组件**：AGG 2.4 / AggPasMod（AGG 2.4 Public License）；IJG JPEG（IJG License，Thomas G. Lane）；pascal_jls（MIT）；CharLS 参考（BSD-3-Clause）；libwebp 派生（BSD-3-Clause，Google）；JsonDataObjects（MIT，Andreas Hausladen）；Math/JSON 等 Z 闭包中另含 Blowfish（mbed TLS 移植，Apache-2.0，ARM Limited）、MD5 汇编（Peter Sawatzki / Maxim Masiutin，MPL-2.0 或 LGPL-3.0-or-later 双许可）与 Serpent 参考实现（上游未附明确许可文本，列为残余风险）。
- **数值与优化组件**：`Z.Learn.*` / `Z.Alg.*` 部分数值核源自 ALGLIB Free Edition（GPL-2.0-or-later；商业授权需另行取得），其中 Cephes/Moshier 特殊函数保留 Stephen L. Moshier 的版权；`Z.Learn.NLOPT.*` 来自 NLopt 2.8.0 移植（主体 MIT，Luksan PLIP/PLIS/PNET 子算法为 LGPL-2.1-or-later），应保留 NLopt 版权、许可文本与修改声明。
- **历史 AES / Int128**：`Source/Z.AES.pas` 与 `Source/Z.Int128.pas` 仍保留 EldoS / Alexander Ionov 与 eStreamSoftware/delphi-int128 的历史来源注释，尚未替换为洁净重写实现；这些归属与许可状态需要继续复核，列为残余风险。
- **素材与专利**：内置位图字体（`MemoryRaster_DefaultFont.RES`、`LargeFont.RES` 等）与演示测试图片原始许可未逐项留档；SIFT/SURF、GrabCut、二维码/条码等算法可能涉及独立专利或商标，GPLv3 仅授予著作权许可，不提供专利授权或 FTO 分析。

商业分发前请逐项核对上述第三方许可并补齐许可全文；本节不构成法律意见。本仓库按“现状”提供，不附带任何明示或暗示担保。

---

## 项目依赖关系

- 本仓库为独立项目，未声明对其他同系列仓库的强制依赖；构建与运行所需的工具链、第三方组件与模型等条件见上文对应章节。

---

## 技术体系构成

按项目源码文件归类：

- 算法体系（S10）
- 渲染与图形体系（S09）
- 基础库体系（S01）

---

## 代码量统计

- 代码行（非空、非注释）：1,609,508 行
- 物理行：1,977,485 行
- 代码文件：2,977 个
- 语言构成：Pascal 1,607,156 行（99.9%）；Shell/Bat/PS 1,937 行（0.1%）；ASM 415 行（0.0%）
- 统计口径：代码行为非空且非注释行，不统计二进制、窗体与工程描述文件。

---

## AI 重生成成本假设估算

> 说明：本仓库代码不一定是全部由 AI 生成，很多可能由人工编写；以下仅为“如果本项目全部代码由 AI 从零重新生成”的假设性估算，不代表实际发生费用。价格按 2026 年 12 月 API 标价（1 美元 ≈ 7.1 元人民币）；假设白天工作（不使用 DeepSeek 夜间空闲折扣），按统计学估算，平均每个项目会失败 3 次以上；这里按 3 次失败保守计算（1 次成功 + 3 次失败重试，共 4 次尝试），每轮尝试按源码 token 的输入 5 倍、输出 2 倍计算，不含缓存与 Batch 折扣。
>
> 所有项目都不是凭空造出来的，而是在反反复复的失败、跌倒与重试中不断尝试做出来的，这也是 AI 智能体开发项目的常态。在智能体与 AI 时代普及之前，作者经常推翻自己的设计与架构；每一次推翻都是一次进步，每一次推翻也都是从头再来。大家可以从 ZServer4D，以及从 ZNet 到 ZNetV2 等项目的演进中看到这种蛛丝马迹。

- 源码规模：约 18,712,518 tokens（按 3.34 字符/token 抽样换算）
- 假设 token 消耗：输入约 374,250,360 tokens、输出约 149,700,144 tokens
- DeepSeek（deepseek-v4-pro 白天价）：约 ¥7,410（$1,044）
- Claude（Claude Sonnet 5.5/5.6）：约 ¥15,943（$2,246）
- GPT（GPT-6.2 Sol）：约 ¥15,943（$2,246）

---

## 完整截图

以下是全部 866 台 demo 的截图，按平台与套件分组排列，每张图都链接到对应目录下的 `README.md` 与 `screenshot.jpg`。Delphi 427 张，Lazarus 439 张。

### Delphi · Render_Demo（107 台）

<p><img src="demo/Delphi/Render_Demo/_217_PrimitiveLanguage/screenshot.jpg" width="300" alt="_217_PrimitiveLanguage — 图元语言"><br><sub><b>_217_PrimitiveLanguage</b> · 图元语言</sub></p>
<p><img src="demo/Delphi/Render_Demo/_218_Typography/screenshot.jpg" width="300" alt="_218_Typography — 排版尽在掌控"><br><sub><b>_218_Typography</b> · 排版尽在掌控</sub></p>
<p><img src="demo/Delphi/Render_Demo/_219_VectorPaths/screenshot.jpg" width="300" alt="_219_VectorPaths — 矢量路径"><br><sub><b>_219_VectorPaths</b> · 矢量路径</sub></p>
<p><img src="demo/Delphi/Render_Demo/_220_RasterTextures/screenshot.jpg" width="300" alt="_220_RasterTextures — 程序化纹理"><br><sub><b>_220_RasterTextures</b> · 程序化纹理</sub></p>
<p><img src="demo/Delphi/Render_Demo/_221_CameraTransform/screenshot.jpg" width="300" alt="_221_CameraTransform — 相机与坐标"><br><sub><b>_221_CameraTransform</b> · 相机与坐标</sub></p>
<p><img src="demo/Delphi/Render_Demo/_222_ParticleField/screenshot.jpg" width="300" alt="_222_ParticleField — 粒子场"><br><sub><b>_222_ParticleField</b> · 粒子场</sub></p>
<p><img src="demo/Delphi/Render_Demo/_223_AlphaBlend/screenshot.jpg" width="300" alt="_223_AlphaBlend — 透明度与混合"><br><sub><b>_223_AlphaBlend</b> · 透明度与混合</sub></p>
<p><img src="demo/Delphi/Render_Demo/_224_DirectComposite/screenshot.jpg" width="300" alt="_224_DirectComposite — 直接合成"><br><sub><b>_224_DirectComposite</b> · 直接合成</sub></p>
<p><img src="demo/Delphi/Render_Demo/_225_UIPoster/screenshot.jpg" width="300" alt="_225_UIPoster — 界面海报"><br><sub><b>_225_UIPoster</b> · 界面海报</sub></p>
<p><img src="demo/Delphi/Render_Demo/_226_PlasmaField/screenshot.jpg" width="300" alt="_226_PlasmaField — 等离子场"><br><sub><b>_226_PlasmaField</b> · 等离子场</sub></p>
<p><img src="demo/Delphi/Render_Demo/_227_MandelbrotSet/screenshot.jpg" width="300" alt="_227_MandelbrotSet — 曼德博集合"><br><sub><b>_227_MandelbrotSet</b> · 曼德博集合</sub></p>
<p><img src="demo/Delphi/Render_Demo/_228_Metaballs/screenshot.jpg" width="300" alt="_228_Metaballs — 融球"><br><sub><b>_228_Metaballs</b> · 融球</sub></p>
<p><img src="demo/Delphi/Render_Demo/_229_BloomGlow/screenshot.jpg" width="300" alt="_229_BloomGlow — 泛光与辉光"><br><sub><b>_229_BloomGlow</b> · 泛光与辉光</sub></p>
<p><img src="demo/Delphi/Render_Demo/_230_Kaleidoscope/screenshot.jpg" width="300" alt="_230_Kaleidoscope — 万花筒"><br><sub><b>_230_Kaleidoscope</b> · 万花筒</sub></p>
<p><img src="demo/Delphi/Render_Demo/_231_VoronoiCells/screenshot.jpg" width="300" alt="_231_VoronoiCells — 沃罗诺伊胞元"><br><sub><b>_231_VoronoiCells</b> · 沃罗诺伊胞元</sub></p>
<p><img src="demo/Delphi/Render_Demo/_232_Topography/screenshot.jpg" width="300" alt="_232_Topography — 地形晕渲"><br><sub><b>_232_Topography</b> · 地形晕渲</sub></p>
<p><img src="demo/Delphi/Render_Demo/_233_Starfield/screenshot.jpg" width="300" alt="_233_Starfield — 星云星空"><br><sub><b>_233_Starfield</b> · 星云星空</sub></p>
<p><img src="demo/Delphi/Render_Demo/_234_WireframeTorus/screenshot.jpg" width="300" alt="_234_WireframeTorus — 线框圆环"><br><sub><b>_234_WireframeTorus</b> · 线框圆环</sub></p>
<p><img src="demo/Delphi/Render_Demo/_235_IsometricCity/screenshot.jpg" width="300" alt="_235_IsometricCity — 等距城市"><br><sub><b>_235_IsometricCity</b> · 等距城市</sub></p>
<p><img src="demo/Delphi/Render_Demo/_236_RibbonFlow/screenshot.jpg" width="300" alt="_236_RibbonFlow — 飘带流动"><br><sub><b>_236_RibbonFlow</b> · 飘带流动</sub></p>
<p><img src="demo/Delphi/Render_Demo/_237_Mandala/screenshot.jpg" width="300" alt="_237_Mandala — 放射曼陀罗"><br><sub><b>_237_Mandala</b> · 放射曼陀罗</sub></p>
<p><img src="demo/Delphi/Render_Demo/_238_RaymarchTorus/screenshot.jpg" width="300" alt="_238_RaymarchTorus — 光线步进圆环"><br><sub><b>_238_RaymarchTorus</b> · 光线步进圆环</sub></p>
<p><img src="demo/Delphi/Render_Demo/_239_Tunnel/screenshot.jpg" width="300" alt="_239_Tunnel — 超空间隧道"><br><sub><b>_239_Tunnel</b> · 超空间隧道</sub></p>
<p><img src="demo/Delphi/Render_Demo/_240_Smoke/screenshot.jpg" width="300" alt="_240_Smoke — 烟雾平流"><br><sub><b>_240_Smoke</b> · 烟雾平流</sub></p>
<p><img src="demo/Delphi/Render_Demo/_241_Caustics/screenshot.jpg" width="300" alt="_241_Caustics — 焦散网纹"><br><sub><b>_241_Caustics</b> · 焦散网纹</sub></p>
<p><img src="demo/Delphi/Render_Demo/_242_ShatteredGlass/screenshot.jpg" width="300" alt="_242_ShatteredGlass — 碎玻璃"><br><sub><b>_242_ShatteredGlass</b> · 碎玻璃</sub></p>
<p><img src="demo/Delphi/Render_Demo/_243_VortexParticles/screenshot.jpg" width="300" alt="_243_VortexParticles — 涡旋粒子"><br><sub><b>_243_VortexParticles</b> · 涡旋粒子</sub></p>
<p><img src="demo/Delphi/Render_Demo/_244_GodRays/screenshot.jpg" width="300" alt="_244_GodRays — 体积光"><br><sub><b>_244_GodRays</b> · 体积光</sub></p>
<p><img src="demo/Delphi/Render_Demo/_245_Marble/screenshot.jpg" width="300" alt="_245_Marble — 大理石层纹"><br><sub><b>_245_Marble</b> · 大理石层纹</sub></p>
<p><img src="demo/Delphi/Render_Demo/_246_HexMosaic/screenshot.jpg" width="300" alt="_246_HexMosaic — 六边形马赛克"><br><sub><b>_246_HexMosaic</b> · 六边形马赛克</sub></p>
<p><img src="demo/Delphi/Render_Demo/_247_Phyllotaxis/screenshot.jpg" width="300" alt="_247_Phyllotaxis — 叶序排列"><br><sub><b>_247_Phyllotaxis</b> · 叶序排列</sub></p>
<p><img src="demo/Delphi/Render_Demo/_248_Moire/screenshot.jpg" width="300" alt="_248_Moire — 莫尔干涉"><br><sub><b>_248_Moire</b> · 莫尔干涉</sub></p>
<p><img src="demo/Delphi/Render_Demo/_249_NeonHorizon/screenshot.jpg" width="300" alt="_249_NeonHorizon — 霓虹地平线"><br><sub><b>_249_NeonHorizon</b> · 霓虹地平线</sub></p>
<p><img src="demo/Delphi/Render_Demo/_250_MotionLoom/screenshot.jpg" width="300" alt="_250_MotionLoom — 动态织机"><br><sub><b>_250_MotionLoom</b> · 动态织机</sub></p>
<p><img src="demo/Delphi/Render_Demo/_251_BulletBallet/screenshot.jpg" width="300" alt="_251_BulletBallet — 弹幕芭蕾"><br><sub><b>_251_BulletBallet</b> · 弹幕芭蕾</sub></p>
<p><img src="demo/Delphi/Render_Demo/_252_SequenceClock/screenshot.jpg" width="300" alt="_252_SequenceClock — 序列时钟"><br><sub><b>_252_SequenceClock</b> · 序列时钟</sub></p>
<p><img src="demo/Delphi/Render_Demo/_253_ShadowParade/screenshot.jpg" width="300" alt="_253_ShadowParade — 阴影巡游"><br><sub><b>_253_ShadowParade</b> · 阴影巡游</sub></p>
<p><img src="demo/Delphi/Render_Demo/_254_CameraRig/screenshot.jpg" width="300" alt="_254_CameraRig — 相机装置"><br><sub><b>_254_CameraRig</b> · 相机装置</sub></p>
<p><img src="demo/Delphi/Render_Demo/_255_SequenceSwarm/screenshot.jpg" width="300" alt="_255_SequenceSwarm — 序列群集"><br><sub><b>_255_SequenceSwarm</b> · 序列群集</sub></p>
<p><img src="demo/Delphi/Render_Demo/_256_CoordinateSpaces/screenshot.jpg" width="300" alt="_256_CoordinateSpaces — 坐标空间"><br><sub><b>_256_CoordinateSpaces</b> · 坐标空间</sub></p>
<p><img src="demo/Delphi/Render_Demo/_257_TextMatrix/screenshot.jpg" width="300" alt="_257_TextMatrix — 文字矩阵"><br><sub><b>_257_TextMatrix</b> · 文字矩阵</sub></p>
<p><img src="demo/Delphi/Render_Demo/_258_ContactSheet/screenshot.jpg" width="300" alt="_258_ContactSheet — 套件索引"><br><sub><b>_258_ContactSheet</b> · 套件索引</sub></p>
<p><img src="demo/Delphi/Render_Demo/_259_Geometry2DVectorLab/screenshot.jpg" width="300" alt="_259_Geometry2DVectorLab — 矢量与形状实验室"><br><sub><b>_259_Geometry2DVectorLab</b> · 矢量与形状实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_260_Geometry2DPolygonLab/screenshot.jpg" width="300" alt="_260_Geometry2DPolygonLab — 多边形与排样实验室"><br><sub><b>_260_Geometry2DPolygonLab</b> · 多边形与排样实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_262_LowVectorLab/screenshot.jpg" width="300" alt="_262_LowVectorLab — 仿射向量与矩阵实验室"><br><sub><b>_262_LowVectorLab</b> · 仿射向量与矩阵实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_263_RotationLab/screenshot.jpg" width="300" alt="_263_RotationLab — 俯仰·偏航·滚转实验室"><br><sub><b>_263_RotationLab</b> · 俯仰·偏航·滚转实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_264_Geometry3DMatrixLab/screenshot.jpg" width="300" alt="_264_Geometry3DMatrixLab — 矩阵与包围盒实验室"><br><sub><b>_264_Geometry3DMatrixLab</b> · 矩阵与包围盒实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_266_GeometryIndex/screenshot.jpg" width="300" alt="_266_GeometryIndex — 几何套件索引"><br><sub><b>_266_GeometryIndex</b> · 几何套件索引</sub></p>
<p><img src="demo/Delphi/Render_Demo/_267_ImageCodecQualityLab/screenshot.jpg" width="300" alt="_267_ImageCodecQualityLab — 图像编解码质量实验室"><br><sub><b>_267_ImageCodecQualityLab</b> · 图像编解码质量实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_268_SpatialClusterLab/screenshot.jpg" width="300" alt="_268_SpatialClusterLab — 空间聚类实验室"><br><sub><b>_268_SpatialClusterLab</b> · 空间聚类实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_269_SvmLab/screenshot.jpg" width="300" alt="_269_SvmLab — SVM 分类器实验室"><br><sub><b>_269_SvmLab</b> · SVM 分类器实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_270_FilterPipelineLab/screenshot.jpg" width="300" alt="_270_FilterPipelineLab — 滤镜流水线实验室"><br><sub><b>_270_FilterPipelineLab</b> · 滤镜流水线实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_271_ImagingLearnIndex/screenshot.jpg" width="300" alt="_271_ImagingLearnIndex — 图像与学习索引"><br><sub><b>_271_ImagingLearnIndex</b> · 图像与学习索引</sub></p>
<p><img src="demo/Delphi/Render_Demo/_272_TspRouteLab/screenshot.jpg" width="300" alt="_272_TspRouteLab — TSP 路径实验室"><br><sub><b>_272_TspRouteLab</b> · TSP 路径实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_273_PageRankLab/screenshot.jpg" width="300" alt="_273_PageRankLab — PageRank 实验室"><br><sub><b>_273_PageRankLab</b> · PageRank 实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_274_DecisionTreeLab/screenshot.jpg" width="300" alt="_274_DecisionTreeLab — 决策树实验室"><br><sub><b>_274_DecisionTreeLab</b> · 决策树实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_275_KMeansPaletteLab/screenshot.jpg" width="300" alt="_275_KMeansPaletteLab — K 均值调色板实验室"><br><sub><b>_275_KMeansPaletteLab</b> · K 均值调色板实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_276_LearnIndex3/screenshot.jpg" width="300" alt="_276_LearnIndex3 — 学习索引（三）"><br><sub><b>_276_LearnIndex3</b> · 学习索引（三）</sub></p>
<p><img src="demo/Delphi/Render_Demo/_277_MotionBlockLab/screenshot.jpg" width="300" alt="_277_MotionBlockLab — 运动块掩码实验室"><br><sub><b>_277_MotionBlockLab</b> · 运动块掩码实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_278_MotionCodecLab/screenshot.jpg" width="300" alt="_278_MotionCodecLab — 运动编解码实验室"><br><sub><b>_278_MotionCodecLab</b> · 运动编解码实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_279_MotionFieldLab/screenshot.jpg" width="300" alt="_279_MotionFieldLab — 运动场实验室"><br><sub><b>_279_MotionFieldLab</b> · 运动场实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_280_MotionTrackLab/screenshot.jpg" width="300" alt="_280_MotionTrackLab — 运动跟踪实验室"><br><sub><b>_280_MotionTrackLab</b> · 运动跟踪实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_281_MotionStabilizerLab/screenshot.jpg" width="300" alt="_281_MotionStabilizerLab — 运动稳定实验室"><br><sub><b>_281_MotionStabilizerLab</b> · 运动稳定实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_282_ImageFitLab/screenshot.jpg" width="300" alt="_282_ImageFitLab — 图像适配实验室"><br><sub><b>_282_ImageFitLab</b> · 图像适配实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_283_ImageSamplingLab/screenshot.jpg" width="300" alt="_283_ImageSamplingLab — 图像采样实验室"><br><sub><b>_283_ImageSamplingLab</b> · 图像采样实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_284_ImageAtlasLab/screenshot.jpg" width="300" alt="_284_ImageAtlasLab — 图像图集实验室"><br><sub><b>_284_ImageAtlasLab</b> · 图像图集实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_285_ImageBlendLab/screenshot.jpg" width="300" alt="_285_ImageBlendLab — 图像混合实验室"><br><sub><b>_285_ImageBlendLab</b> · 图像混合实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_286_ImageWarpLab/screenshot.jpg" width="300" alt="_286_ImageWarpLab — 图像变形实验室"><br><sub><b>_286_ImageWarpLab</b> · 图像变形实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_287_ImageTileLab/screenshot.jpg" width="300" alt="_287_ImageTileLab — 图像平铺实验室"><br><sub><b>_287_ImageTileLab</b> · 图像平铺实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_288_SceneNodeLab/screenshot.jpg" width="300" alt="_288_SceneNodeLab — 场景节点实验室"><br><sub><b>_288_SceneNodeLab</b> · 场景节点实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_289_ImageNodeLab/screenshot.jpg" width="300" alt="_289_ImageNodeLab — 图像节点实验室"><br><sub><b>_289_ImageNodeLab</b> · 图像节点实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_290_NodeSwarmLab/screenshot.jpg" width="300" alt="_290_NodeSwarmLab — 节点群集"><br><sub><b>_290_NodeSwarmLab</b> · 节点群集</sub></p>
<p><img src="demo/Delphi/Render_Demo/_291_TrailChartLab/screenshot.jpg" width="300" alt="_291_TrailChartLab — 轨迹与信号"><br><sub><b>_291_TrailChartLab</b> · 轨迹与信号</sub></p>
<p><img src="demo/Delphi/Render_Demo/_292_PairTrailLab/screenshot.jpg" width="300" alt="_292_PairTrailLab — 成对轨迹"><br><sub><b>_292_PairTrailLab</b> · 成对轨迹</sub></p>
<p><img src="demo/Delphi/Render_Demo/_293_TrailWeightsLab/screenshot.jpg" width="300" alt="_293_TrailWeightsLab — 轨迹权重"><br><sub><b>_293_TrailWeightsLab</b> · 轨迹权重</sub></p>
<p><img src="demo/Delphi/Render_Demo/_294_SpeedRampLab/screenshot.jpg" width="300" alt="_294_SpeedRampLab — 速度渐变"><br><sub><b>_294_SpeedRampLab</b> · 速度渐变</sub></p>
<p><img src="demo/Delphi/Render_Demo/_295_PackRaceLab/screenshot.jpg" width="300" alt="_295_PackRaceLab — 群组竞速"><br><sub><b>_295_PackRaceLab</b> · 群组竞速</sub></p>
<p><img src="demo/Delphi/Render_Demo/_296_SideShooterLab/screenshot.jpg" width="300" alt="_296_SideShooterLab — 侧向射击"><br><sub><b>_296_SideShooterLab</b> · 侧向射击</sub></p>
<p><img src="demo/Delphi/Render_Demo/_297_AlphaTexGen/screenshot.jpg" width="300" alt="_297_AlphaTexGen — 透明纹理生成器"><br><sub><b>_297_AlphaTexGen</b> · 透明纹理生成器</sub></p>
<p><img src="demo/Delphi/Render_Demo/_297_ShadowWallLab/screenshot.jpg" width="300" alt="_297_ShadowWallLab — 透明阴影墙"><br><sub><b>_297_ShadowWallLab</b> · 透明阴影墙</sub></p>
<p><img src="demo/Delphi/Render_Demo/_298_ShadowCacheLab/screenshot.jpg" width="300" alt="_298_ShadowCacheLab — 阴影缓存场"><br><sub><b>_298_ShadowCacheLab</b> · 阴影缓存场</sub></p>
<p><img src="demo/Delphi/Render_Demo/_299_FlowFieldLab/screenshot.jpg" width="300" alt="_299_FlowFieldLab — 旋度流场"><br><sub><b>_299_FlowFieldLab</b> · 旋度流场</sub></p>
<p><img src="demo/Delphi/Render_Demo/_300_VoronoiLab/screenshot.jpg" width="300" alt="_300_VoronoiLab — 沃罗诺伊碎裂"><br><sub><b>_300_VoronoiLab</b> · 沃罗诺伊碎裂</sub></p>
<p><img src="demo/Delphi/Render_Demo/_301_MetaballLab/screenshot.jpg" width="300" alt="_301_MetaballLab — 融球等值线"><br><sub><b>_301_MetaballLab</b> · 融球等值线</sub></p>
<p><img src="demo/Delphi/Render_Demo/_302_SpectrumLab/screenshot.jpg" width="300" alt="_302_SpectrumLab — 频谱瀑布图"><br><sub><b>_302_SpectrumLab</b> · 频谱瀑布图</sub></p>
<p><img src="demo/Delphi/Render_Demo/_303_BoidsLab/screenshot.jpg" width="300" alt="_303_BoidsLab — 哈希加速的 Boids 群集"><br><sub><b>_303_BoidsLab</b> · 哈希加速的 Boids 群集</sub></p>
<p><img src="demo/Delphi/Render_Demo/_304_RibbonLab/screenshot.jpg" width="300" alt="_304_RibbonLab — Catmull-Rom 飘带"><br><sub><b>_304_RibbonLab</b> · Catmull-Rom 飘带</sub></p>
<p><img src="demo/Delphi/Render_Demo/_305_ReactionLab/screenshot.jpg" width="300" alt="_305_ReactionLab — 格雷-斯科特反应扩散场"><br><sub><b>_305_ReactionLab</b> · 格雷-斯科特反应扩散场</sub></p>
<p><img src="demo/Delphi/Render_Demo/_306_PathLab/screenshot.jpg" width="300" alt="_306_PathLab — 网格 A* 寻路"><br><sub><b>_306_PathLab</b> · 网格 A* 寻路</sub></p>
<p><img src="demo/Delphi/Render_Demo/_307_LSystemLab/screenshot.jpg" width="300" alt="_307_LSystemLab — L 系统花园"><br><sub><b>_307_LSystemLab</b> · L 系统花园</sub></p>
<p><img src="demo/Delphi/Render_Demo/_308_ClothLab/screenshot.jpg" width="300" alt="_308_ClothLab — Verlet 布料"><br><sub><b>_308_ClothLab</b> · Verlet 布料</sub></p>
<p><img src="demo/Delphi/Render_Demo/_309_TerrainLab/screenshot.jpg" width="300" alt="_309_TerrainLab — 等高线地形"><br><sub><b>_309_TerrainLab</b> · 等高线地形</sub></p>
<p><img src="demo/Delphi/Render_Demo/_310_HullLab/screenshot.jpg" width="300" alt="_310_HullLab — 凸包扫描"><br><sub><b>_310_HullLab</b> · 凸包扫描</sub></p>
<p><img src="demo/Delphi/Render_Demo/_311_WaveLab/screenshot.jpg" width="300" alt="_311_WaveLab — 波的干涉"><br><sub><b>_311_WaveLab</b> · 波的干涉</sub></p>
<p><img src="demo/Delphi/Render_Demo/_312_LifeLab/screenshot.jpg" width="300" alt="_312_LifeLab — 网格生命游戏"><br><sub><b>_312_LifeLab</b> · 网格生命游戏</sub></p>
<p><img src="demo/Delphi/Render_Demo/_313_CircleLab/screenshot.jpg" width="300" alt="_313_CircleLab — 最小包围圆"><br><sub><b>_313_CircleLab</b> · 最小包围圆</sub></p>
<p><img src="demo/Delphi/Render_Demo/_314_KMeansLab/screenshot.jpg" width="300" alt="_314_KMeansLab — K 均值聚类"><br><sub><b>_314_KMeansLab</b> · K 均值聚类</sub></p>
<p><img src="demo/Delphi/Render_Demo/_315_SortLab/screenshot.jpg" width="300" alt="_315_SortLab — 排序竞赛"><br><sub><b>_315_SortLab</b> · 排序竞赛</sub></p>
<p><img src="demo/Delphi/Render_Demo/_316_DelaunayLab/screenshot.jpg" width="300" alt="_316_DelaunayLab — Delaunay 三角网"><br><sub><b>_316_DelaunayLab</b> · Delaunay 三角网</sub></p>
<p><img src="demo/Delphi/Render_Demo/_317_HilbertLab/screenshot.jpg" width="300" alt="_317_HilbertLab — 希尔伯特曲线范围"><br><sub><b>_317_HilbertLab</b> · 希尔伯特曲线范围</sub></p>
<p><img src="demo/Delphi/Render_Demo/_318_ContourLab/screenshot.jpg" width="300" alt="_318_ContourLab — 移动正方形等值线"><br><sub><b>_318_ContourLab</b> · 移动正方形等值线</sub></p>
<p><img src="demo/Delphi/Render_Demo/_319_RaycastLab/screenshot.jpg" width="300" alt="_319_RaycastLab — 光线投射走廊"><br><sub><b>_319_RaycastLab</b> · 光线投射走廊</sub></p>
<p><img src="demo/Delphi/Render_Demo/_320_JuliaLab/screenshot.jpg" width="300" alt="_320_JuliaLab — 朱利亚集光栅图"><br><sub><b>_320_JuliaLab</b> · 朱利亚集光栅图</sub></p>
<p><img src="demo/Delphi/Render_Demo/_321_FourierLab/screenshot.jpg" width="300" alt="_321_FourierLab — 傅里叶本轮"><br><sub><b>_321_FourierLab</b> · 傅里叶本轮</sub></p>
<p><img src="demo/Delphi/Render_Demo/_322_Coord3DLab/screenshot.jpg" width="300" alt="_322_Coord3DLab — 三维坐标实验室"><br><sub><b>_322_Coord3DLab</b> · 三维坐标实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_323_UIWindowLab/screenshot.jpg" width="300" alt="_323_UIWindowLab — 界面窗口实验室"><br><sub><b>_323_UIWindowLab</b> · 界面窗口实验室</sub></p>
<p><img src="demo/Delphi/Render_Demo/_324_UIWidgetLab/screenshot.jpg" width="300" alt="_324_UIWidgetLab — 界面控件实验室"><br><sub><b>_324_UIWidgetLab</b> · 界面控件实验室</sub></p>

### Delphi · CVTool_Demo（78 台）

<p><img src="demo/Delphi/CVTool_Demo/_601_CvTool_Overview/screenshot.jpg" width="300" alt="_601_CvTool_Overview — CVTool 能力总览板"><br><sub><b>_601_CvTool_Overview</b> · CVTool 能力总览板</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_602_CvTool_GrayThreshold/screenshot.jpg" width="300" alt="_602_CvTool_GrayThreshold — 灰度、彩色与阈值"><br><sub><b>_602_CvTool_GrayThreshold</b> · 灰度、彩色与阈值</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_603_CvTool_Filters/screenshot.jpg" width="300" alt="_603_CvTool_Filters — 降噪滤波"><br><sub><b>_603_CvTool_Filters</b> · 降噪滤波</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_604_CvTool_Edges/screenshot.jpg" width="300" alt="_604_CvTool_Edges — 边缘算子"><br><sub><b>_604_CvTool_Edges</b> · 边缘算子</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_605_CvTool_Morphology/screenshot.jpg" width="300" alt="_605_CvTool_Morphology — 形态学算子"><br><sub><b>_605_CvTool_Morphology</b> · 形态学算子</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_606_CvTool_Components/screenshot.jpg" width="300" alt="_606_CvTool_Components — 连通域与矩"><br><sub><b>_606_CvTool_Components</b> · 连通域与矩</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_607_CvTool_Geometry/screenshot.jpg" width="300" alt="_607_CvTool_Geometry — 重采样与形变"><br><sub><b>_607_CvTool_Geometry</b> · 重采样与形变</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_608_CvTool_Corners/screenshot.jpg" width="300" alt="_608_CvTool_Corners — 角点检测器"><br><sub><b>_608_CvTool_Corners</b> · 角点检测器</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_609_CvTool_Matching/screenshot.jpg" width="300" alt="_609_CvTool_Matching — ORB 与 BRISK 匹配"><br><sub><b>_609_CvTool_Matching</b> · ORB 与 BRISK 匹配</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_610_CvTool_SiftSurf/screenshot.jpg" width="300" alt="_610_CvTool_SiftSurf — SIFT 与 SURF"><br><sub><b>_610_CvTool_SiftSurf</b> · SIFT 与 SURF</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_611_CvTool_Hough/screenshot.jpg" width="300" alt="_611_CvTool_Hough — 霍夫圆检测"><br><sub><b>_611_CvTool_Hough</b> · 霍夫圆检测</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_612_CvTool_TemplateMatch/screenshot.jpg" width="300" alt="_612_CvTool_TemplateMatch — 模板匹配"><br><sub><b>_612_CvTool_TemplateMatch</b> · 模板匹配</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_613_CvTool_Codes/screenshot.jpg" width="300" alt="_613_CvTool_Codes — 二维码与 EAN-13 条码"><br><sub><b>_613_CvTool_Codes</b> · 二维码与 EAN-13 条码</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_614_CvTool_InpaintClahe/screenshot.jpg" width="300" alt="_614_CvTool_InpaintClahe — 图像修复与 CLAHE"><br><sub><b>_614_CvTool_InpaintClahe</b> · 图像修复与 CLAHE</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_615_CvTool_MserBlobHog/screenshot.jpg" width="300" alt="_615_CvTool_MserBlobHog — MSER、斑点与 HOG"><br><sub><b>_615_CvTool_MserBlobHog</b> · MSER、斑点与 HOG</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_616_CvTool_Pipeline/screenshot.jpg" width="300" alt="_616_CvTool_Pipeline — 一条端到端流水线"><br><sub><b>_616_CvTool_Pipeline</b> · 一条端到端流水线</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_617_CvTool_Invariants/screenshot.jpg" width="300" alt="_617_CvTool_Invariants — 不变量与精确性"><br><sub><b>_617_CvTool_Invariants</b> · 不变量与精确性</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_618_CvTool_Resample/screenshot.jpg" width="300" alt="_618_CvTool_Resample — 重采样：核函数、混叠与金字塔"><br><sub><b>_618_CvTool_Resample</b> · 重采样：核函数、混叠与金字塔</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_619_CvTool_BinaryDesc/screenshot.jpg" width="300" alt="_619_CvTool_BinaryDesc — 二值描述子：BRISK 与 ORB"><br><sub><b>_619_CvTool_BinaryDesc</b> · 二值描述子：BRISK 与 ORB</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_620_CvTool_ColorRange/screenshot.jpg" width="300" alt="_620_CvTool_ColorRange — 色彩空间与范围掩码"><br><sub><b>_620_CvTool_ColorRange</b> · 色彩空间与范围掩码</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_621_CvTool_Arithmetic/screenshot.jpg" width="300" alt="_621_CvTool_Arithmetic — 像素算术、查找表与归一化"><br><sub><b>_621_CvTool_Arithmetic</b> · 像素算术、查找表与归一化</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_622_CvTool_Border/screenshot.jpg" width="300" alt="_622_CvTool_Border — 边界外推与极坐标形变"><br><sub><b>_622_CvTool_Border</b> · 边界外推与极坐标形变</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_623_CvTool_Contours/screenshot.jpg" width="300" alt="_623_CvTool_Contours — 轮廓、凸包与形状匹配"><br><sub><b>_623_CvTool_Contours</b> · 轮廓、凸包与形状匹配</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_624_CvTool_ShapeFit/screenshot.jpg" width="300" alt="_624_CvTool_ShapeFit — 轮廓几何拟合"><br><sub><b>_624_CvTool_ShapeFit</b> · 轮廓几何拟合</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_625_CvTool_Histogram/screenshot.jpg" width="300" alt="_625_CvTool_Histogram — 直方图、统计与归约"><br><sub><b>_625_CvTool_Histogram</b> · 直方图、统计与归约</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_626_CvTool_Segment/screenshot.jpg" width="300" alt="_626_CvTool_Segment — 漫水填充、K 均值、分水岭与 GrabCut"><br><sub><b>_626_CvTool_Segment</b> · 漫水填充、K 均值、分水岭与 GrabCut</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_627_CvTool_GeometryOps/screenshot.jpg" width="300" alt="_627_CvTool_GeometryOps — 翻转、转置、旋转、拼接与亚像素"><br><sub><b>_627_CvTool_GeometryOps</b> · 翻转、转置、旋转、拼接与亚像素</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_628_CvTool_Filters2D/screenshot.jpg" width="300" alt="_628_CvTool_Filters2D — 自定义核、可分离滤波、方差滤波与 Gabor"><br><sub><b>_628_CvTool_Filters2D</b> · 自定义核、可分离滤波、方差滤波与 Gabor</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_629_CvTool_Motion3D/screenshot.jpg" width="300" alt="_629_CvTool_Motion3D — 相位相关、光流、单应与投影"><br><sub><b>_629_CvTool_Motion3D</b> · 相位相关、光流、单应与投影</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_630_CvTool_PhotoColor/screenshot.jpg" width="300" alt="_630_CvTool_PhotoColor — 大津阈值、霍夫直线、无缝克隆与 HLS"><br><sub><b>_630_CvTool_PhotoColor</b> · 大津阈值、霍夫直线、无缝克隆与 HLS</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_631_CvTool_ChannelsAlg/screenshot.jpg" width="300" alt="_631_CvTool_ChannelsAlg — 通道与线性代数"><br><sub><b>_631_CvTool_ChannelsAlg</b> · 通道与线性代数</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_632_CvTool_DerivModes/screenshot.jpg" width="300" alt="_632_CvTool_DerivModes — 导数核、阈值模式与去畸变"><br><sub><b>_632_CvTool_DerivModes</b> · 导数核、阈值模式与去畸变</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_633_CvTool_Pyramid/screenshot.jpg" width="300" alt="_633_CvTool_Pyramid — 高斯金字塔的精确重建"><br><sub><b>_633_CvTool_Pyramid</b> · 高斯金字塔的精确重建</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_634_CvTool_Clahe/screenshot.jpg" width="300" alt="_634_CvTool_Clahe — 逐块 CLAHE"><br><sub><b>_634_CvTool_Clahe</b> · 逐块 CLAHE</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_635_CvTool_FloodFill/screenshot.jpg" width="300" alt="_635_CvTool_FloodFill — 按规则漫水填充"><br><sub><b>_635_CvTool_FloodFill</b> · 按规则漫水填充</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_636_CvTool_GrabCut/screenshot.jpg" width="300" alt="_636_CvTool_GrabCut — GrabCut 收敛性"><br><sub><b>_636_CvTool_GrabCut</b> · GrabCut 收敛性</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_637_CvTool_Bilateral/screenshot.jpg" width="300" alt="_637_CvTool_Bilateral — 双边滤波参数逐项调校"><br><sub><b>_637_CvTool_Bilateral</b> · 双边滤波参数逐项调校</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_638_CvTool_HoughGrid/screenshot.jpg" width="300" alt="_638_CvTool_HoughGrid — 霍夫累加器分辨率"><br><sub><b>_638_CvTool_HoughGrid</b> · 霍夫累加器分辨率</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_639_CvTool_CannyParams/screenshot.jpg" width="300" alt="_639_CvTool_CannyParams — Canny：孔径、滞后阈值、L1 或 L2"><br><sub><b>_639_CvTool_CannyParams</b> · Canny：孔径、滞后阈值、L1 或 L2</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_640_CvTool_KMeans/screenshot.jpg" width="300" alt="_640_CvTool_KMeans — K 均值量化：分多少级？"><br><sub><b>_640_CvTool_KMeans</b> · K 均值量化：分多少级？</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_641_CvTool_Watershed/screenshot.jpg" width="300" alt="_641_CvTool_Watershed — 分水岭：标记决定分水盆地"><br><sub><b>_641_CvTool_Watershed</b> · 分水岭：标记决定分水盆地</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_642_CvTool_HuMatch/screenshot.jpg" width="300" alt="_642_CvTool_HuMatch — Hu 矩：旋转、缩放与匹配"><br><sub><b>_642_CvTool_HuMatch</b> · Hu 矩：旋转、缩放与匹配</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_643_CvTool_Surf/screenshot.jpg" width="300" alt="_643_CvTool_Surf — SURF：阈值、组数与不变性"><br><sub><b>_643_CvTool_Surf</b> · SURF：阈值、组数与不变性</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_644_CvTool_Inpaint/screenshot.jpg" width="300" alt="_644_CvTool_Inpaint — 图像修复：半径、孔宽与方法"><br><sub><b>_644_CvTool_Inpaint</b> · 图像修复：半径、孔宽与方法</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_645_CvTool_QrRobust/screenshot.jpg" width="300" alt="_645_CvTool_QrRobust — 二维码：模糊、缩放、静区与噪声"><br><sub><b>_645_CvTool_QrRobust</b> · 二维码：模糊、缩放、静区与噪声</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_646_CvTool_BarcodeWalls/screenshot.jpg" width="300" alt="_646_CvTool_BarcodeWalls — 条码：模块宽度、行数、模糊与倾斜"><br><sub><b>_646_CvTool_BarcodeWalls</b> · 条码：模块宽度、行数、模糊与倾斜</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_647_CvTool_HogGrid/screenshot.jpg" width="300" alt="_647_CvTool_HogGrid — HOG：单元格、块步长与方向区间数"><br><sub><b>_647_CvTool_HogGrid</b> · HOG：单元格、块步长与方向区间数</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_648_CvTool_FlowParams/screenshot.jpg" width="300" alt="_648_CvTool_FlowParams — 光流：窗口、层数与阈值"><br><sub><b>_648_CvTool_FlowParams</b> · 光流：窗口、层数与阈值</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_649_CvTool_ThresholdModes/screenshot.jpg" width="300" alt="_649_CvTool_ThresholdModes — 阈值：阈值、自动与极性"><br><sub><b>_649_CvTool_ThresholdModes</b> · 阈值：阈值、自动与极性</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_650_CvTool_MorphShapes/screenshot.jpg" width="300" alt="_650_CvTool_MorphShapes — 形态学：形状、尺寸与迭代次数"><br><sub><b>_650_CvTool_MorphShapes</b> · 形态学：形状、尺寸与迭代次数</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_651_CvTool_ComponentLabels/screenshot.jpg" width="300" alt="_651_CvTool_ComponentLabels — 连通域：连通性、面积与统计"><br><sub><b>_651_CvTool_ComponentLabels</b> · 连通域：连通性、面积与统计</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_652_CvTool_HoughBins/screenshot.jpg" width="300" alt="_652_CvTool_HoughBins — 霍夫变换：ρ 步长、θ 步长与票数"><br><sub><b>_652_CvTool_HoughBins</b> · 霍夫变换：ρ 步长、θ 步长与票数</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_653_CvTool_ResizeMethods/screenshot.jpg" width="300" alt="_653_CvTool_ResizeMethods — 缩放：最近邻、线性、区域与三次插值"><br><sub><b>_653_CvTool_ResizeMethods</b> · 缩放：最近邻、线性、区域与三次插值</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_654_CvTool_BlurKernels/screenshot.jpg" width="300" alt="_654_CvTool_BlurKernels — 模糊：方框、高斯、中值与双边"><br><sub><b>_654_CvTool_BlurKernels</b> · 模糊：方框、高斯、中值与双边</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_655_CvTool_RemapWarp/screenshot.jpg" width="300" alt="_655_CvTool_RemapWarp — 重映射与仿射变换对比"><br><sub><b>_655_CvTool_RemapWarp</b> · 重映射与仿射变换对比</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_656_CvTool_DistanceFields/screenshot.jpg" width="300" alt="_656_CvTool_DistanceFields — 距离变换：L1、L2 与倒角距离"><br><sub><b>_656_CvTool_DistanceFields</b> · 距离变换：L1、L2 与倒角距离</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_657_CvTool_ChannelPlanes/screenshot.jpg" width="300" alt="_657_CvTool_ChannelPlanes — 通道：分离、合并与透明通道"><br><sub><b>_657_CvTool_ChannelPlanes</b> · 通道：分离、合并与透明通道</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_658_CvTool_AffineFit/screenshot.jpg" width="300" alt="_658_CvTool_AffineFit — 仿射与透视拟合"><br><sub><b>_658_CvTool_AffineFit</b> · 仿射与透视拟合</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_659_CvTool_FilterExtra/screenshot.jpg" width="300" alt="_659_CvTool_FilterExtra — 可分离滤波、平方方框与 Gabor"><br><sub><b>_659_CvTool_FilterExtra</b> · 可分离滤波、平方方框与 Gabor</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_660_CvTool_PolarShift/screenshot.jpg" width="300" alt="_660_CvTool_PolarShift — 极坐标：旋转化为平移"><br><sub><b>_660_CvTool_PolarShift</b> · 极坐标：旋转化为平移</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_661_CvTool_Accumulators/screenshot.jpg" width="300" alt="_661_CvTool_Accumulators — 累加、归约与排序"><br><sub><b>_661_CvTool_Accumulators</b> · 累加、归约与排序</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_662_CvTool_ShapeMetric/screenshot.jpg" width="300" alt="_662_CvTool_ShapeMetric — 形状匹配：它忽略了什么"><br><sub><b>_662_CvTool_ShapeMetric</b> · 形状匹配：它忽略了什么</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_663_CvTool_GreyMorph/screenshot.jpg" width="300" alt="_663_CvTool_GreyMorph — 灰度形态学：探针胜出"><br><sub><b>_663_CvTool_GreyMorph</b> · 灰度形态学：探针胜出</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_664_CvTool_ColorSpaces/screenshot.jpg" width="300" alt="_664_CvTool_ColorSpaces — 色彩空间：HSV、HLS 与转回原空间"><br><sub><b>_664_CvTool_ColorSpaces</b> · 色彩空间：HSV、HLS 与转回原空间</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_665_CvTool_PyramidRecon/screenshot.jpg" width="300" alt="_665_CvTool_PyramidRecon — 金字塔：拉普拉斯还原了什么"><br><sub><b>_665_CvTool_PyramidRecon</b> · 金字塔：拉普拉斯还原了什么</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_666_CvTool_MomentOrientation/screenshot.jpg" width="300" alt="_666_CvTool_MomentOrientation — 矩：斑块朝向哪里"><br><sub><b>_666_CvTool_MomentOrientation</b> · 矩：斑块朝向哪里</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_667_CvTool_TransformAlgebra/screenshot.jpg" width="300" alt="_667_CvTool_TransformAlgebra — 仿射代数：顺序、基准点与逆变换"><br><sub><b>_667_CvTool_TransformAlgebra</b> · 仿射代数：顺序、基准点与逆变换</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_668_CvTool_StatsNorms/screenshot.jpg" width="300" alt="_668_CvTool_StatsNorms — 统计：范数、并列与 64 位求和"><br><sub><b>_668_CvTool_StatsNorms</b> · 统计：范数、并列与 64 位求和</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_669_CvTool_NormalizeModes/screenshot.jpg" width="300" alt="_669_CvTool_NormalizeModes — 归一化：Alpha、Beta 与四种范数"><br><sub><b>_669_CvTool_NormalizeModes</b> · 归一化：Alpha、Beta 与四种范数</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_670_CvTool_BlobFilters/screenshot.jpg" width="300" alt="_670_CvTool_BlobFilters — 斑点：阈值、面积与圆度"><br><sub><b>_670_CvTool_BlobFilters</b> · 斑点：阈值、面积与圆度</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_671_CvTool_MserScale/screenshot.jpg" width="300" alt="_671_CvTool_MserScale — MSER：delta、变化量与双极性"><br><sub><b>_671_CvTool_MserScale</b> · MSER：delta、变化量与双极性</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_672_CvTool_TemplateAlgebra/screenshot.jpg" width="300" alt="_672_CvTool_TemplateAlgebra — 模板匹配：六种方法，一个峰值"><br><sub><b>_672_CvTool_TemplateAlgebra</b> · 模板匹配：六种方法，一个峰值</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_673_CvTool_SvdRank/screenshot.jpg" width="300" alt="_673_CvTool_SvdRank — PCA 与 SVD：秩、能量与条件数"><br><sub><b>_673_CvTool_SvdRank</b> · PCA 与 SVD：秩、能量与条件数</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_674_CvTool_HomographyFit/screenshot.jpg" width="300" alt="_674_CvTool_HomographyFit — 单应估计：四点、外点与退化情形"><br><sub><b>_674_CvTool_HomographyFit</b> · 单应估计：四点、外点与退化情形</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_675_CvTool_CameraModel/screenshot.jpg" width="300" alt="_675_CvTool_CameraModel — 相机模型：罗德里格斯、投影与去畸变"><br><sub><b>_675_CvTool_CameraModel</b> · 相机模型：罗德里格斯、投影与去畸变</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_676_CvTool_SiftScale/screenshot.jpg" width="300" alt="_676_CvTool_SiftScale — SIFT：尺度、方向与描述子"><br><sub><b>_676_CvTool_SiftScale</b> · SIFT：尺度、方向与描述子</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_677_CvTool_FastArc/screenshot.jpg" width="300" alt="_677_CvTool_FastArc — FAST：圆弧、门限与非极大抑制"><br><sub><b>_677_CvTool_FastArc</b> · FAST：圆弧、门限与非极大抑制</sub></p>
<p><img src="demo/Delphi/CVTool_Demo/_678_CvTool_FlipAxis/screenshot.jpg" width="300" alt="_678_CvTool_FlipAxis — 翻转与转置：镜像、坐标轴与手性"><br><sub><b>_678_CvTool_FlipAxis</b> · 翻转与转置：镜像、坐标轴与手性</sub></p>

### Delphi · Chart_Demo（17 台）

<p><img src="demo/Delphi/Chart_Demo/_280_Chart_Overview/screenshot.jpg" width="300" alt="_280_Chart_Overview — 总览"><br><sub><b>_280_Chart_Overview</b> · 总览</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_281_Chart_Trends/screenshot.jpg" width="300" alt="_281_Chart_Trends — 趋势、缺失与堆叠"><br><sub><b>_281_Chart_Trends</b> · 趋势、缺失与堆叠</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_282_Chart_Distribution/screenshot.jpg" width="300" alt="_282_Chart_Distribution — 分布与不确定性"><br><sub><b>_282_Chart_Distribution</b> · 分布与不确定性</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_283_Chart_Classifier/screenshot.jpg" width="300" alt="_283_Chart_Classifier — 分类器证据"><br><sub><b>_283_Chart_Classifier</b> · 分类器证据</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_284_Chart_Financial/screenshot.jpg" width="300" alt="_284_Chart_Financial — 金融视图"><br><sub><b>_284_Chart_Financial</b> · 金融视图</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_285_Chart_Dashboard/screenshot.jpg" width="300" alt="_285_Chart_Dashboard — 十一组小多图"><br><sub><b>_285_Chart_Dashboard</b> · 十一组小多图</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_286_Chart_ThemeLab/screenshot.jpg" width="300" alt="_286_Chart_ThemeLab — 图表主题实验室"><br><sub><b>_286_Chart_ThemeLab</b> · 图表主题实验室</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_287_Chart_StressLab/screenshot.jpg" width="300" alt="_287_Chart_StressLab — 密集数据压力实验室"><br><sub><b>_287_Chart_StressLab</b> · 密集数据压力实验室</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_288_Chart_AnalyticsLab/screenshot.jpg" width="300" alt="_288_Chart_AnalyticsLab — 分析工作台"><br><sub><b>_288_Chart_AnalyticsLab</b> · 分析工作台</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_289_Chart_Solid3D/screenshot.jpg" width="300" alt="_289_Chart_Solid3D — 实体 3D 图表长廊"><br><sub><b>_289_Chart_Solid3D</b> · 实体 3D 图表长廊</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_290_Chart_Depth3D/screenshot.jpg" width="300" alt="_290_Chart_Depth3D — 深度 3D 图表长廊"><br><sub><b>_290_Chart_Depth3D</b> · 深度 3D 图表长廊</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_291_Chart_Effects2D/screenshot.jpg" width="300" alt="_291_Chart_Effects2D — 2D 效果长廊"><br><sub><b>_291_Chart_Effects2D</b> · 2D 效果长廊</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_292_Chart_Effects3D/screenshot.jpg" width="300" alt="_292_Chart_Effects3D — 3D 效果长廊"><br><sub><b>_292_Chart_Effects3D</b> · 3D 效果长廊</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_293_Chart_Effects2D_More/screenshot.jpg" width="300" alt="_293_Chart_Effects2D_More — 2D 效果长廊（二）"><br><sub><b>_293_Chart_Effects2D_More</b> · 2D 效果长廊（二）</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_294_Chart_Effects2D_Flow/screenshot.jpg" width="300" alt="_294_Chart_Effects2D_Flow — 2D 效果长廊（三）"><br><sub><b>_294_Chart_Effects2D_Flow</b> · 2D 效果长廊（三）</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_295_Chart_Effects3D_More/screenshot.jpg" width="300" alt="_295_Chart_Effects3D_More — 3D 效果长廊（二）"><br><sub><b>_295_Chart_Effects3D_More</b> · 3D 效果长廊（二）</sub></p>
<p><img src="demo/Delphi/Chart_Demo/_296_ScriptChart_Overview/screenshot.jpg" width="300" alt="_296_ScriptChart_Overview — ScriptChart 总览"><br><sub><b>_296_ScriptChart_Overview</b> · ScriptChart 总览</sub></p>

### Delphi · Learn_Demo（38 台）

<p><img src="demo/Delphi/Learn_Demo/_178_Learn_PageRank/screenshot.jpg" width="300" alt="_178_Learn_PageRank — 页面排名"><br><sub><b>_178_Learn_PageRank</b> · 页面排名</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_179_Learn_AnomalyDetection/screenshot.jpg" width="300" alt="_179_Learn_AnomalyDetection — 异常检测"><br><sub><b>_179_Learn_AnomalyDetection</b> · 异常检测</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_181_Learn_ChurnScoring/screenshot.jpg" width="300" alt="_181_Learn_ChurnScoring — 客户流失评分"><br><sub><b>_181_Learn_ChurnScoring</b> · 客户流失评分</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_182_Learn_CreditScoring/screenshot.jpg" width="300" alt="_182_Learn_CreditScoring — 信用评分"><br><sub><b>_182_Learn_CreditScoring</b> · 信用评分</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_183_Learn_DemandForecast/screenshot.jpg" width="300" alt="_183_Learn_DemandForecast — 需求预测"><br><sub><b>_183_Learn_DemandForecast</b> · 需求预测</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_184_Learn_DocumentClustering/screenshot.jpg" width="300" alt="_184_Learn_DocumentClustering — 文档聚类"><br><sub><b>_184_Learn_DocumentClustering</b> · 文档聚类</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_185_Learn_FormulaLab/screenshot.jpg" width="300" alt="_185_Learn_FormulaLab — 公式实验室"><br><sub><b>_185_Learn_FormulaLab</b> · 公式实验室</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_186_Learn_FraudScoring/screenshot.jpg" width="300" alt="_186_Learn_FraudScoring — 欺诈评分"><br><sub><b>_186_Learn_FraudScoring</b> · 欺诈评分</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_187_Learn_GameDecisionTree/screenshot.jpg" width="300" alt="_187_Learn_GameDecisionTree — 博弈决策树"><br><sub><b>_187_Learn_GameDecisionTree</b> · 博弈决策树</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_188_Learn_GeoHotspotDBSCAN/screenshot.jpg" width="300" alt="_188_Learn_GeoHotspotDBSCAN — 地理热点 DBSCAN"><br><sub><b>_188_Learn_GeoHotspotDBSCAN</b> · 地理热点 DBSCAN</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_189_Learn_ImageRetrieval/screenshot.jpg" width="300" alt="_189_Learn_ImageRetrieval — 图像检索"><br><sub><b>_189_Learn_ImageRetrieval</b> · 图像检索</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_190_Learn_LogisticsKDTree/screenshot.jpg" width="300" alt="_190_Learn_LogisticsKDTree — 物流 KD 树"><br><sub><b>_190_Learn_LogisticsKDTree</b> · 物流 KD 树</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_191_Learn_MarketBasket/screenshot.jpg" width="300" alt="_191_Learn_MarketBasket — 购物篮分析"><br><sub><b>_191_Learn_MarketBasket</b> · 购物篮分析</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_192_Learn_PortfolioVaR/screenshot.jpg" width="300" alt="_192_Learn_PortfolioVaR — 投资组合 VaR"><br><sub><b>_192_Learn_PortfolioVaR</b> · 投资组合 VaR</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_193_Learn_PredictiveMaintenance/screenshot.jpg" width="300" alt="_193_Learn_PredictiveMaintenance — 预测性维护"><br><sub><b>_193_Learn_PredictiveMaintenance</b> · 预测性维护</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_194_Learn_PricingElasticity/screenshot.jpg" width="300" alt="_194_Learn_PricingElasticity — 价格弹性"><br><sub><b>_194_Learn_PricingElasticity</b> · 价格弹性</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_195_Learn_ProcessCapability/screenshot.jpg" width="300" alt="_195_Learn_ProcessCapability — 过程能力"><br><sub><b>_195_Learn_ProcessCapability</b> · 过程能力</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_196_Learn_QualityInspection/screenshot.jpg" width="300" alt="_196_Learn_QualityInspection — 质量检验"><br><sub><b>_196_Learn_QualityInspection</b> · 质量检验</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_197_Learn_Recommend/screenshot.jpg" width="300" alt="_197_Learn_Recommend — 推荐系统"><br><sub><b>_197_Learn_Recommend</b> · 推荐系统</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_198_Learn_RecommendMovies/screenshot.jpg" width="300" alt="_198_Learn_RecommendMovies — 电影推荐"><br><sub><b>_198_Learn_RecommendMovies</b> · 电影推荐</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_199_Learn_RecommendNews/screenshot.jpg" width="300" alt="_199_Learn_RecommendNews — 新闻推荐"><br><sub><b>_199_Learn_RecommendNews</b> · 新闻推荐</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_200_Learn_RouteOptimizer/screenshot.jpg" width="300" alt="_200_Learn_RouteOptimizer — 路径优化"><br><sub><b>_200_Learn_RouteOptimizer</b> · 路径优化</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_201_Learn_SafetyStock/screenshot.jpg" width="300" alt="_201_Learn_SafetyStock — 安全库存"><br><sub><b>_201_Learn_SafetyStock</b> · 安全库存</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_202_Learn_SentimentClassifier/screenshot.jpg" width="300" alt="_202_Learn_SentimentClassifier — 情感分类器"><br><sub><b>_202_Learn_SentimentClassifier</b> · 情感分类器</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_203_Learn_SpamFilter/screenshot.jpg" width="300" alt="_203_Learn_SpamFilter — 垃圾邮件过滤"><br><sub><b>_203_Learn_SpamFilter</b> · 垃圾邮件过滤</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_204_Learn_SurvivalChurn/screenshot.jpg" width="300" alt="_204_Learn_SurvivalChurn — 生存分析流失"><br><sub><b>_204_Learn_SurvivalChurn</b> · 生存分析流失</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_205_Learn_SVMKernelLab/screenshot.jpg" width="300" alt="_205_Learn_SVMKernelLab — SVM 核函数实验室"><br><sub><b>_205_Learn_SVMKernelLab</b> · SVM 核函数实验室</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_206_Learn_LDAClassifier/screenshot.jpg" width="300" alt="_206_Learn_LDAClassifier — LDA 分类器"><br><sub><b>_206_Learn_LDAClassifier</b> · LDA 分类器</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_207_Learn_FFTSpectrum/screenshot.jpg" width="300" alt="_207_Learn_FFTSpectrum — FFT 频谱"><br><sub><b>_207_Learn_FFTSpectrum</b> · FFT 频谱</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_208_Learn_StatsTestLab/screenshot.jpg" width="300" alt="_208_Learn_StatsTestLab — 统计检验实验室"><br><sub><b>_208_Learn_StatsTestLab</b> · 统计检验实验室</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_209_Learn_DistortionCalibration/screenshot.jpg" width="300" alt="_209_Learn_DistortionCalibration — 畸变标定"><br><sub><b>_209_Learn_DistortionCalibration</b> · 畸变标定</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_210_Learn_PCAImageCompression/screenshot.jpg" width="300" alt="_210_Learn_PCAImageCompression — PCA 图像压缩"><br><sub><b>_210_Learn_PCAImageCompression</b> · PCA 图像压缩</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_211_Learn_SpectralClustering/screenshot.jpg" width="300" alt="_211_Learn_SpectralClustering — 谱聚类"><br><sub><b>_211_Learn_SpectralClustering</b> · 谱聚类</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_212_Learn_OptimizationPath/screenshot.jpg" width="300" alt="_212_Learn_OptimizationPath — 优化路径"><br><sub><b>_212_Learn_OptimizationPath</b> · 优化路径</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_213_Learn_HOGFeatureLab/screenshot.jpg" width="300" alt="_213_Learn_HOGFeatureLab — HOG 特征实验室"><br><sub><b>_213_Learn_HOGFeatureLab</b> · HOG 特征实验室</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_214_Learn_DistributionFit/screenshot.jpg" width="300" alt="_214_Learn_DistributionFit — 分布拟合"><br><sub><b>_214_Learn_DistributionFit</b> · 分布拟合</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_215_Learn_ChiSquareIndependence/screenshot.jpg" width="300" alt="_215_Learn_ChiSquareIndependence — 卡方独立性检验"><br><sub><b>_215_Learn_ChiSquareIndependence</b> · 卡方独立性检验</sub></p>
<p><img src="demo/Delphi/Learn_Demo/_216_Learn_LatentSemanticAnalysis/screenshot.jpg" width="300" alt="_216_Learn_LatentSemanticAnalysis — 潜在语义分析"><br><sub><b>_216_Learn_LatentSemanticAnalysis</b> · 潜在语义分析</sub></p>

### Delphi · Industry_Demo（187 台）

<p><img src="demo/Delphi/Industry_Demo/_297_Industry_SpcControl/screenshot.jpg" width="300" alt="_297_Industry_SpcControl — 行业 SPC 控制室"><br><sub><b>_297_Industry_SpcControl</b> · 行业 SPC 控制室</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_298_Industry_VisionGauge/screenshot.jpg" width="300" alt="_298_Industry_VisionGauge — 机器视觉量测"><br><sub><b>_298_Industry_VisionGauge</b> · 机器视觉量测</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_299_Industry_CreditScorecard/screenshot.jpg" width="300" alt="_299_Industry_CreditScorecard — 信用评分卡：分箱、WOE、逻辑回归拟合、评分刻度与 PSI"><br><sub><b>_299_Industry_CreditScorecard</b> · 信用评分卡：分箱、WOE、逻辑回归拟合、评分刻度与 PSI</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_300_Industry_RetailOps/screenshot.jpg" width="300" alt="_300_Industry_RetailOps — 零售运营：品类组合控制、间歇需求、定价与购物篮关联"><br><sub><b>_300_Industry_RetailOps</b> · 零售运营：品类组合控制、间歇需求、定价与购物篮关联</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_301_Commerce_GrowthDesk/screenshot.jpg" width="300" alt="_301_Commerce_GrowthDesk — 电商增长台"><br><sub><b>_301_Commerce_GrowthDesk</b> · 电商增长台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_302_Finance_PerformanceDesk/screenshot.jpg" width="300" alt="_302_Finance_PerformanceDesk — 业绩与归因台"><br><sub><b>_302_Finance_PerformanceDesk</b> · 业绩与归因台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_303_Ops_OEEPlant/screenshot.jpg" width="300" alt="_303_Ops_OEEPlant — OEE 与工厂经济性台"><br><sub><b>_303_Ops_OEEPlant</b> · OEE 与工厂经济性台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_304_Project_EVMControl/screenshot.jpg" width="300" alt="_304_Project_EVMControl — 挣值分析与关键路径控制台"><br><sub><b>_304_Project_EVMControl</b> · 挣值分析与关键路径控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_305_Insurance_Reserve/screenshot.jpg" width="300" alt="_305_Insurance_Reserve — 非寿险准备金台"><br><sub><b>_305_Insurance_Reserve</b> · 非寿险准备金台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_306_SaaS_Subscription/screenshot.jpg" width="300" alt="_306_SaaS_Subscription — 订阅经常性收入台"><br><sub><b>_306_SaaS_Subscription</b> · 订阅经常性收入台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_307_Logistics_Picking/screenshot.jpg" width="300" alt="_307_Logistics_Picking — 物流拣货台"><br><sub><b>_307_Logistics_Picking</b> · 物流拣货台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_308_Support_Triage/screenshot.jpg" width="300" alt="_308_Support_Triage — 客服工单分诊台"><br><sub><b>_308_Support_Triage</b> · 客服工单分诊台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_309_Maintenance_Strategy/screenshot.jpg" width="300" alt="_309_Maintenance_Strategy — 维修策略台"><br><sub><b>_309_Maintenance_Strategy</b> · 维修策略台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_310_Vision_Inspect/screenshot.jpg" width="300" alt="_310_Vision_Inspect — 视觉检测台"><br><sub><b>_310_Vision_Inspect</b> · 视觉检测台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_311_Inventory_Replenish/screenshot.jpg" width="300" alt="_311_Inventory_Replenish — 库存补货台"><br><sub><b>_311_Inventory_Replenish</b> · 库存补货台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_312_Peak_Shaving/screenshot.jpg" width="300" alt="_312_Peak_Shaving — 削峰台（纯算术）"><br><sub><b>_312_Peak_Shaving</b> · 削峰台（纯算术）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_313_Pricing_Desk/screenshot.jpg" width="300" alt="_313_Pricing_Desk — 定价台（纯算术）"><br><sub><b>_313_Pricing_Desk</b> · 定价台（纯算术）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_314_Changeover_Desk/screenshot.jpg" width="300" alt="_314_Changeover_Desk — 换型台（纯算术）"><br><sub><b>_314_Changeover_Desk</b> · 换型台（纯算术）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_315_Plant_Cash/screenshot.jpg" width="300" alt="_315_Plant_Cash — 工厂现金台（纯算术）"><br><sub><b>_315_Plant_Cash</b> · 工厂现金台（纯算术）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_316_Promise_Desk/screenshot.jpg" width="300" alt="_316_Promise_Desk — 交付承诺的代价"><br><sub><b>_316_Promise_Desk</b> · 交付承诺的代价</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_317_Order_Book/screenshot.jpg" width="300" alt="_317_Order_Book — 订单簿及其结算结果"><br><sub><b>_317_Order_Book</b> · 订单簿及其结算结果</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_318_Patch_Board/screenshot.jpg" width="300" alt="_318_Patch_Board — 二十四块地块，三种评判方式，一本账"><br><sub><b>_318_Patch_Board</b> · 二十四块地块，三种评判方式，一本账</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_319_Gradation_Tray/screenshot.jpg" width="300" alt="_319_Gradation_Tray — 三盘骨料、一台相机、一条级配曲线"><br><sub><b>_319_Gradation_Tray</b> · 三盘骨料、一台相机、一条级配曲线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_320_Rebar_Count/screenshot.jpg" width="300" alt="_320_Rebar_Count — 数桩截面中的钢筋根数（VCL）"><br><sub><b>_320_Rebar_Count</b> · 数桩截面中的钢筋根数（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_321_Fabric_Grade/screenshot.jpg" width="300" alt="_321_Fabric_Grade — 布卷评级（VCL）"><br><sub><b>_321_Fabric_Grade</b> · 布卷评级（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_322_Crack_Grade/screenshot.jpg" width="300" alt="_322_Crack_Grade — 裂缝测量（VCL）"><br><sub><b>_322_Crack_Grade</b> · 裂缝测量（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_323_Rebar_Photo/screenshot.jpg" width="300" alt="_323_Rebar_Photo — 钢材锈蚀程度评估（VCL）"><br><sub><b>_323_Rebar_Photo</b> · 钢材锈蚀程度评估（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_324_Fabric_Holes/screenshot.jpg" width="300" alt="_324_Fabric_Holes — 针织片上的破洞检测（VCL）"><br><sub><b>_324_Fabric_Holes</b> · 针织片上的破洞检测（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_325_Crack_Shape/screenshot.jpg" width="300" alt="_325_Crack_Shape — 裂缝形态揭示开裂原因（VCL）"><br><sub><b>_325_Crack_Shape</b> · 裂缝形态揭示开裂原因（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_326_Defect_Class/screenshot.jpg" width="300" alt="_326_Defect_Class — 六类布面疵点：按形状而非颜色分类（VCL）"><br><sub><b>_326_Defect_Class</b> · 六类布面疵点：按形状而非颜色分类（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_327_Corrugated/screenshot.jpg" width="300" alt="_327_Corrugated — 瓦楞楞形的压扁程度（VCL）"><br><sub><b>_327_Corrugated</b> · 瓦楞楞形的压扁程度（VCL）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_328_Rice/screenshot.jpg" width="300" alt="_328_Rice — 大米"><br><sub><b>_328_Rice</b> · 大米</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_329_Honeycomb/screenshot.jpg" width="300" alt="_329_Honeycomb — 蜂窝"><br><sub><b>_329_Honeycomb</b> · 蜂窝</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_330_Abrasive/screenshot.jpg" width="300" alt="_330_Abrasive — 磨料"><br><sub><b>_330_Abrasive</b> · 磨料</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_331_Mesh/screenshot.jpg" width="300" alt="_331_Mesh — 网孔"><br><sub><b>_331_Mesh</b> · 网孔</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_332_PartPick/screenshot.jpg" width="300" alt="_332_PartPick — 一句话完成零件选型"><br><sub><b>_332_PartPick</b> · 一句话完成零件选型</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_333_Chart_Board/screenshot.jpg" width="300" alt="_333_Chart_Board — 精简重建的图表面板"><br><sub><b>_333_Chart_Board</b> · 精简重建的图表面板</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_333_TalentFit/screenshot.jpg" width="300" alt="_333_TalentFit — 一句话生成招聘短名单"><br><sub><b>_333_TalentFit</b> · 一句话生成招聘短名单</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_334_CustomsDoc/screenshot.jpg" width="300" alt="_334_CustomsDoc — 四份贸易单证，一块一致性核对板"><br><sub><b>_334_CustomsDoc</b> · 四份贸易单证，一块一致性核对板</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_335_FreshWaste/screenshot.jpg" width="300" alt="_335_FreshWaste — 损耗来自哪里，先砍哪条线"><br><sub><b>_335_FreshWaste</b> · 损耗来自哪里，先砍哪条线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_336_MenuEng/screenshot.jpg" width="300" alt="_336_MenuEng — 十二道菜的菜单工程（独立实现，不共享 UI 单元）"><br><sub><b>_336_MenuEng</b> · 十二道菜的菜单工程（独立实现，不共享 UI 单元）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_337_DispatchSeq/screenshot.jpg" width="300" alt="_337_DispatchSeq — 配送顺序（移植自 `<demos>`\Industry_Demo\_337_DispatchSeq）"><br><sub><b>_337_DispatchSeq</b> · 配送顺序（移植自 `<demos>`\Industry_Demo\_337_DispatchSeq）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_338_LabTrend/screenshot.jpg" width="300" alt="_338_LabTrend — 检验序列与遮蔽它的区间带（移植自 `<demos>`\Industry_Demo\_338_LabTrend）"><br><sub><b>_338_LabTrend</b> · 检验序列与遮蔽它的区间带（移植自 `<demos>`\Industry_Demo\_338_LabTrend）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_339_LoadDev/screenshot.jpg" width="300" alt="_339_LoadDev — 七天负荷预测，每天五个成因，一个净值掩盖了问题的规模（移植自 `<demos>`\Industry_Demo\_339_LoadDev）"><br><sub><b>_339_LoadDev</b> · 七天负荷预测，每天五个成因，一个净值掩盖了问题的规模（移植自 `<demos>`\Industry_Demo\_339_LoadDev）</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_340_ColdChain/screenshot.jpg" width="300" alt="_340_ColdChain — 一周冷库温度：按网格读，而不是只看周均值"><br><sub><b>_340_ColdChain</b> · 一周冷库温度：按网格读，而不是只看周均值</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_341_QueueStaff/screenshot.jpg" width="300" alt="_341_QueueStaff — 呼叫中心排班：一个下午时段决定整张排班表"><br><sub><b>_341_QueueStaff</b> · 呼叫中心排班：一个下午时段决定整张排班表</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_342_DowntimePareto/screenshot.jpg" width="300" alt="_342_DowntimePareto — 一个月停机事件的帕累托图：横着读"><br><sub><b>_342_DowntimePareto</b> · 一个月停机事件的帕累托图：横着读</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_343_CutNest/screenshot.jpg" width="300" alt="_343_CutNest — 服装裁片排料"><br><sub><b>_343_CutNest</b> · 服装裁片排料</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_344_PumpDuty/screenshot.jpg" width="300" alt="_344_PumpDuty — 泵工况点与结垢系统"><br><sub><b>_344_PumpDuty</b> · 泵工况点与结垢系统</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_345_Yield/screenshot.jpg" width="300" alt="_345_Yield — 良率级联"><br><sub><b>_345_Yield</b> · 良率级联</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_346_Pill/screenshot.jpg" width="300" alt="_346_Pill — 数相互粘连的药片"><br><sub><b>_346_Pill</b> · 数相互粘连的药片</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_347_Apple/screenshot.jpg" width="300" alt="_347_Apple — 白色输送带上的苹果：按颜色和面积分级"><br><sub><b>_347_Apple</b> · 白色输送带上的苹果：按颜色和面积分级</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_348_Doc/screenshot.jpg" width="300" alt="_348_Doc — 放歪的片材，以及把它摆正的行投影"><br><sub><b>_348_Doc</b> · 放歪的片材，以及把它摆正的行投影</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_349_Honey/screenshot.jpg" width="300" alt="_349_Honey — 蜂窝纸芯：在真实照片上测量"><br><sub><b>_349_Honey</b> · 蜂窝纸芯：在真实照片上测量</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_350_Rope/screenshot.jpg" width="300" alt="_350_Rope — 钢丝绳捻角：从照片上测量"><br><sub><b>_350_Rope</b> · 钢丝绳捻角：从照片上测量</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_351_Tile/screenshot.jpg" width="300" alt="_351_Tile — 瓷砖墙：缝隙占比与透视强度"><br><sub><b>_351_Tile</b> · 瓷砖墙：缝隙占比与透视强度</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_352_Steel/screenshot.jpg" width="300" alt="_352_Steel — 一个痛点，三条路线"><br><sub><b>_352_Steel</b> · 一个痛点，三条路线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_353_Mesh/screenshot.jpg" width="300" alt="_353_Mesh — 一个痛点，三条路线，同窗对比"><br><sub><b>_353_Mesh</b> · 一个痛点，三条路线，同窗对比</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_354_Crack/screenshot.jpg" width="300" alt="_354_Crack — 一个痛点，三条路线，同窗对比"><br><sub><b>_354_Crack</b> · 一个痛点，三条路线，同窗对比</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_356_Halftone/screenshot.jpg" width="300" alt="_356_Halftone — 印刷网点扩大：五条路线、一条色带"><br><sub><b>_356_Halftone</b> · 印刷网点扩大：五条路线、一条色带</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_357_Flash/screenshot.jpg" width="300" alt="_357_Flash — 注塑件飞边宽度：五条路线、六个区域"><br><sub><b>_357_Flash</b> · 注塑件飞边宽度：五条路线、六个区域</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_358_Coating/screenshot.jpg" width="300" alt="_358_Coating — 锂电极膜宽方向的涂布量：五条路线"><br><sub><b>_358_Coating</b> · 锂电极膜宽方向的涂布量：五条路线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_359_Recsys/screenshot.jpg" width="300" alt="_359_Recsys — 内容信息流推荐排序器：五条路线"><br><sub><b>_359_Recsys</b> · 内容信息流推荐排序器：五条路线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_360_Wind/screenshot.jpg" width="300" alt="_360_Wind — 风力发电机功率曲线：五条路线"><br><sub><b>_360_Wind</b> · 风力发电机功率曲线：五条路线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_361_Dga/screenshot.jpg" width="300" alt="_361_Dga — 油中溶解气体分析：五条路线，一个已知真值"><br><sub><b>_361_Dga</b> · 油中溶解气体分析：五条路线，一个已知真值</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_362_Wwt/screenshot.jpg" width="300" alt="_362_Wwt — 污水厂氨氮预测：五条路线，提前四小时"><br><sub><b>_362_Wwt</b> · 污水厂氨氮预测：五条路线，提前四小时</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_363_Pue/screenshot.jpg" width="300" alt="_363_Pue — 数据中心冷冻水设定值：五种策略，一整年"><br><sub><b>_363_Pue</b> · 数据中心冷冻水设定值：五种策略，一整年</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_364_Dye/screenshot.jpg" width="300" alt="_364_Dye — 印染车间配方：五种求法，一台色差仪"><br><sub><b>_364_Dye</b> · 印染车间配方：五种求法，一台色差仪</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_365_Dma/screenshot.jpg" width="300" alt="_365_Dma — 三十个独立计量分区、九十夜数据、五种判断要不要派人开挖的方法"><br><sub><b>_365_Dma</b> · 三十个独立计量分区、九十夜数据、五种判断要不要派人开挖的方法</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_366_Coat/screenshot.jpg" width="300" alt="_366_Coat — 锂电极箔涂布线：1200 米、30 条道、一台架在模头下游六十米处的面密度仪，以及一个靠停机才能回答、代价三千元的问题"><br><sub><b>_366_Coat</b> · 锂电极箔涂布线：1200 米、30 条道、一台架在模头下游六十米处的面密度仪，以及一个靠停机才能回答、代价三千元的问题</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_367_Cold/screenshot.jpg" width="300" alt="_367_Cold — 八个药柜、九十天、每半小时一个温度读数，以及药剂师唯一真正关心的问题：这批药还能不能发出？"><br><sub><b>_367_Cold</b> · 八个药柜、九十天、每半小时一个温度读数，以及药剂师唯一真正关心的问题：这批药还能不能发出？</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_368_Ticket/screenshot.jpg" width="300" alt="_368_Ticket — 六百条服务台工单、四类故障，以及钱"><br><sub><b>_368_Ticket</b> · 六百条服务台工单、四类故障，以及钱</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_369_Shelf/screenshot.jpg" width="300" alt="_369_Shelf — 四个货架四十个陈列面、三十天、每分钟一帧画面"><br><sub><b>_369_Shelf</b> · 四个货架四十个陈列面、三十天、每分钟一帧画面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_370_RealShelf/screenshot.jpg" width="300" alt="_370_RealShelf — 从照片读懂货架"><br><sub><b>_370_RealShelf</b> · 从照片读懂货架</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_371_Parking/screenshot.jpg" width="300" alt="_371_Parking — 一座停车场、120 个车位、三十天、五种售卖方式"><br><sub><b>_371_Parking</b> · 一座停车场、120 个车位、三十天、五种售卖方式</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_372_Rebar/screenshot.jpg" width="300" alt="_372_Rebar — 钢筋加工店接到 200 份下料单，原料全部是 12 米定尺钢筋"><br><sub><b>_372_Rebar</b> · 钢筋加工店接到 200 份下料单，原料全部是 12 米定尺钢筋</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_373_Crop/screenshot.jpg" width="300" alt="_373_Crop — 240 块麦田、一个三十天的季节、五种决定何时浇水与何时追肥的方法"><br><sub><b>_373_Crop</b> · 240 块麦田、一个三十天的季节、五种决定何时浇水与何时追肥的方法</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_374_Container/screenshot.jpg" width="300" alt="_374_Container — 算术"><br><sub><b>_374_Container</b> · 算术</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_375_Pothole/screenshot.jpg" width="300" alt="_375_Pothole — 算术"><br><sub><b>_375_Pothole</b> · 算术</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_376_Net/screenshot.jpg" width="300" alt="_376_Net — 算术"><br><sub><b>_376_Net</b> · 算术</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_377_Mold/screenshot.jpg" width="300" alt="_377_Mold — 窗口"><br><sub><b>_377_Mold</b> · 窗口</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_379_Bare/screenshot.jpg" width="300" alt="_379_Bare — 检测控制台"><br><sub><b>_379_Bare</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_380_Peel/screenshot.jpg" width="300" alt="_380_Peel — 检测控制台"><br><sub><b>_380_Peel</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_381_Cure/screenshot.jpg" width="300" alt="_381_Cure — 检测控制台"><br><sub><b>_381_Cure</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_382_Weed/screenshot.jpg" width="300" alt="_382_Weed — 检测控制台"><br><sub><b>_382_Weed</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_383_Mud/screenshot.jpg" width="300" alt="_383_Mud — 检测控制台"><br><sub><b>_383_Mud</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_384_Honey/screenshot.jpg" width="300" alt="_384_Honey — 检测控制台"><br><sub><b>_384_Honey</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_385_Pond/screenshot.jpg" width="300" alt="_385_Pond — 检测控制台"><br><sub><b>_385_Pond</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_386_Oil/screenshot.jpg" width="300" alt="_386_Oil — 检测控制台"><br><sub><b>_386_Oil</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_387_Streak/screenshot.jpg" width="300" alt="_387_Streak — 检测控制台"><br><sub><b>_387_Streak</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_388_Board/screenshot.jpg" width="300" alt="_388_Board — 检测控制台"><br><sub><b>_388_Board</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_389_Rug/screenshot.jpg" width="300" alt="_389_Rug — 检测控制台"><br><sub><b>_389_Rug</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_390_Kitchen/screenshot.jpg" width="300" alt="_390_Kitchen — 检测控制台"><br><sub><b>_390_Kitchen</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_391_Doodle/screenshot.jpg" width="300" alt="_391_Doodle — 检测控制台"><br><sub><b>_391_Doodle</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_392_White/screenshot.jpg" width="300" alt="_392_White — 检测控制台"><br><sub><b>_392_White</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_393_LlmPlan/screenshot.jpg" width="300" alt="_393_LlmPlan — LLM 规划"><br><sub><b>_393_LlmPlan</b> · LLM 规划</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_393_Lumber/screenshot.jpg" width="300" alt="_393_Lumber — 检测控制台"><br><sub><b>_393_Lumber</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_393_new_llmplan/screenshot.jpg" width="300" alt="_393_new_llmplan — 393 新版 LLM 规划：依据留存版本重建"><br><sub><b>_393_new_llmplan</b> · 393 新版 LLM 规划：依据留存版本重建</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_394_Algae/screenshot.jpg" width="300" alt="_394_Algae — 检测控制台"><br><sub><b>_394_Algae</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_395_Leaf/screenshot.jpg" width="300" alt="_395_Leaf — 检测控制台"><br><sub><b>_395_Leaf</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_396_MudCoat/screenshot.jpg" width="300" alt="_396_MudCoat — 泥浆涂层"><br><sub><b>_396_MudCoat</b> · 泥浆涂层</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_397_Cloth/screenshot.jpg" width="300" alt="_397_Cloth — 检测控制台"><br><sub><b>_397_Cloth</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_398_Turf/screenshot.jpg" width="300" alt="_398_Turf — 检测控制台"><br><sub><b>_398_Turf</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_399_Litter/screenshot.jpg" width="300" alt="_399_Litter — 检测控制台"><br><sub><b>_399_Litter</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_400_Ceil/screenshot.jpg" width="300" alt="_400_Ceil — 检测控制台"><br><sub><b>_400_Ceil</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_401_Snow/screenshot.jpg" width="300" alt="_401_Snow — 检测控制台"><br><sub><b>_401_Snow</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_402_Foxing/screenshot.jpg" width="300" alt="_402_Foxing — 检测控制台"><br><sub><b>_402_Foxing</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_403_StockGuard/screenshot.jpg" width="300" alt="_403_StockGuard — 备件该备多少"><br><sub><b>_403_StockGuard</b> · 备件该备多少</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_404_ShiftPlan/screenshot.jpg" width="300" alt="_404_ShiftPlan — 每个班次需要多少人"><br><sub><b>_404_ShiftPlan</b> · 每个班次需要多少人</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_405_ProcureTco/screenshot.jpg" width="300" alt="_405_ProcureTco — 同一零件、三份报价，钱花在哪里"><br><sub><b>_405_ProcureTco</b> · 同一零件、三份报价，钱花在哪里</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_406_ReturnLoss/screenshot.jpg" width="300" alt="_406_ReturnLoss — 退货消耗多少毛利，又来自哪里"><br><sub><b>_406_ReturnLoss</b> · 退货消耗多少毛利，又来自哪里</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_407_PickRoute/screenshot.jpg" width="300" alt="_407_PickRoute — 一次拣货行走到底花掉多少米和多少秒"><br><sub><b>_407_PickRoute</b> · 一次拣货行走到底花掉多少米和多少秒</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_408_EnergySplit/screenshot.jpg" width="300" alt="_408_EnergySplit — 共用楼宇里到底谁在为电费买单"><br><sub><b>_408_EnergySplit</b> · 共用楼宇里到底谁在为电费买单</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_409_ReceivableDun/screenshot.jpg" width="300" alt="_409_ReceivableDun — 先催哪一笔逾期账款"><br><sub><b>_409_ReceivableDun</b> · 先催哪一笔逾期账款</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_410_MoldChange/screenshot.jpg" width="300" alt="_410_MoldChange — 一台压机、八个任务、三种排产方式"><br><sub><b>_410_MoldChange</b> · 一台压机、八个任务、三种排产方式</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_411_TruckLoad/screenshot.jpg" width="300" alt="_411_TruckLoad — 一辆 17.5 米挂车、八条线路，以及怎么算都对不上的账单"><br><sub><b>_411_TruckLoad</b> · 一辆 17.5 米挂车、八条线路，以及怎么算都对不上的账单</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_412_AqlSample/screenshot.jpg" width="300" alt="_412_AqlSample — 同一批货：正常检验放行，加严检验拒收"><br><sub><b>_412_AqlSample</b> · 同一批货：正常检验放行，加严检验拒收</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_413_FreshReplenish/screenshot.jpg" width="300" alt="_413_FreshReplenish — 叶菜不是订多了，是保质期太短"><br><sub><b>_413_FreshReplenish</b> · 叶菜不是订多了，是保质期太短</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_414_SupplyChase/screenshot.jpg" width="300" alt="_414_SupplyChase — 晚三天不算事，晚十七天停产线"><br><sub><b>_414_SupplyChase</b> · 晚三天不算事，晚十七天停产线</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_415_PeakDemand/screenshot.jpg" width="300" alt="_415_PeakDemand — 申报 2600 千瓦，实拉 3345 千瓦，超出部分加倍计费"><br><sub><b>_415_PeakDemand</b> · 申报 2600 千瓦，实拉 3345 千瓦，超出部分加倍计费</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_416_SlotAssign/screenshot.jpg" width="300" alt="_416_SlotAssign — 螺栓与桥架挤在同一条通道，每天多走四百米"><br><sub><b>_416_SlotAssign</b> · 螺栓与桥架挤在同一条通道，每天多走四百米</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_417_PromoMix/screenshot.jpg" width="300" alt="_417_PromoMix — 亏的不是销量，是毛利"><br><sub><b>_417_PromoMix</b> · 亏的不是销量，是毛利</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_418_ClaimRoute/screenshot.jpg" width="300" alt="_418_ClaimRoute — 最近的剐蹭车与即将超时的冒烟车，不可能同时优先处理"><br><sub><b>_418_ClaimRoute</b> · 最近的剐蹭车与即将超时的冒烟车，不可能同时优先处理</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_419_NoShowSeat/screenshot.jpg" width="300" alt="_419_NoShowSeat — 儿科有四分之一的预约流失；即使号源全部放出，诊椅仍会空着"><br><sub><b>_419_NoShowSeat</b> · 儿科有四分之一的预约流失；即使号源全部放出，诊椅仍会空着</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_420_HotelYield/screenshot.jpg" width="300" alt="_420_HotelYield — 大床房超售五间，无障碍房却空着"><br><sub><b>_420_HotelYield</b> · 大床房超售五间，无障碍房却空着</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_421_FabricInspect/screenshot.jpg" width="300" alt="_421_FabricInspect — 二十四块布样切成 864 个视场"><br><sub><b>_421_FabricInspect</b> · 二十四块布样切成 864 个视场</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_422_SteelRust/screenshot.jpg" width="300" alt="_422_SteelRust — 二十四块布样切成 864 个视场"><br><sub><b>_422_SteelRust</b> · 二十四块布样切成 864 个视场</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_423_PlatePit/screenshot.jpg" width="300" alt="_423_PlatePit — 二十四块布样切成 864 个视场"><br><sub><b>_423_PlatePit</b> · 二十四块布样切成 864 个视场</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_424_Ballast/screenshot.jpg" width="300" alt="_424_Ballast — 424 道砟检测控制台"><br><sub><b>_424_Ballast</b> · 424 道砟检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_425_Tread/screenshot.jpg" width="300" alt="_425_Tread — 检测控制台"><br><sub><b>_425_Tread</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_426_Marking/screenshot.jpg" width="300" alt="_426_Marking — 检测控制台"><br><sub><b>_426_Marking</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_427_Blade/screenshot.jpg" width="300" alt="_427_Blade — 检测控制台"><br><sub><b>_427_Blade</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_428_Blade/screenshot.jpg" width="300" alt="_428_Blade — 寿命评估控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_428_Blade</b> · 寿命评估控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_428_Rubber/screenshot.jpg" width="300" alt="_428_Rubber — 检测控制台"><br><sub><b>_428_Rubber</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_429_GrainMold/screenshot.jpg" width="300" alt="_429_GrainMold — 检测控制台"><br><sub><b>_429_GrainMold</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_430_FinDust/screenshot.jpg" width="300" alt="_430_FinDust — 检测控制台"><br><sub><b>_430_FinDust</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_431_Efflor/screenshot.jpg" width="300" alt="_431_Efflor — 检测控制台"><br><sub><b>_431_Efflor</b> · 检测控制台</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_432_Fefo/screenshot.jpg" width="300" alt="_432_Fefo — 寿命评估控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_432_Fefo</b> · 寿命评估控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_433_WipPace/screenshot.jpg" width="300" alt="_433_WipPace — 寿命评估控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_433_WipPace</b> · 寿命评估控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_434_YardShuffle/screenshot.jpg" width="300" alt="_434_YardShuffle — 寿命评估控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_434_YardShuffle</b> · 寿命评估控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_435_SheetScratch/screenshot.jpg" width="300" alt="_435_SheetScratch — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_435_SheetScratch</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_436_LeatherHide/screenshot.jpg" width="300" alt="_436_LeatherHide — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_436_LeatherHide</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_437_WoodKnot/screenshot.jpg" width="300" alt="_437_WoodKnot — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_437_WoodKnot</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_438_TileGlaze/screenshot.jpg" width="300" alt="_438_TileGlaze — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_438_TileGlaze</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_439_MarbleSlab/screenshot.jpg" width="300" alt="_439_MarbleSlab — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_439_MarbleSlab</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_440_DenimWeave/screenshot.jpg" width="300" alt="_440_DenimWeave — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_440_DenimWeave</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_441_Concrete/screenshot.jpg" width="300" alt="_441_Concrete — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_441_Concrete</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_442_BrushedSteel/screenshot.jpg" width="300" alt="_442_BrushedSteel — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_442_BrushedSteel</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_443_SolarCell/screenshot.jpg" width="300" alt="_443_SolarCell — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_443_SolarCell</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_444_WeldBead/screenshot.jpg" width="300" alt="_444_WeldBead — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_444_WeldBead</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_445_TileGlaze/screenshot.jpg" width="300" alt="_445_TileGlaze — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_445_TileGlaze</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_446_MarbleSlab/screenshot.jpg" width="300" alt="_446_MarbleSlab — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_446_MarbleSlab</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_447_LeatherHide/screenshot.jpg" width="300" alt="_447_LeatherHide — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_447_LeatherHide</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_448_WoodKnot/screenshot.jpg" width="300" alt="_448_WoodKnot — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_448_WoodKnot</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_449_Tread/screenshot.jpg" width="300" alt="_449_Tread — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_449_Tread</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_450_PaintOrange/screenshot.jpg" width="300" alt="_450_PaintOrange — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_450_PaintOrange</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_451_Corrugated/screenshot.jpg" width="300" alt="_451_Corrugated — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_451_Corrugated</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_452_BladeErosion/screenshot.jpg" width="300" alt="_452_BladeErosion — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_452_BladeErosion</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_453_RunwayRubber/screenshot.jpg" width="300" alt="_453_RunwayRubber — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_453_RunwayRubber</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_454_RugStain/screenshot.jpg" width="300" alt="_454_RugStain — 点位检测控制台：在留存的可执行程序之上重建外层界面"><br><sub><b>_454_RugStain</b> · 点位检测控制台：在留存的可执行程序之上重建外层界面</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_460_WeaveEnd/screenshot.jpg" width="300" alt="_460_WeaveEnd — 窗口窗体：布局在 _460_WeaveForm.dfm 中定义，本单元负责绘制两张卡片"><br><sub><b>_460_WeaveEnd</b> · 窗口窗体：布局在 _460_WeaveForm.dfm 中定义，本单元负责绘制两张卡片</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_461_RollMark/screenshot.jpg" width="300" alt="_461_RollMark — 是哪根导辊在膜面上印下了痕迹"><br><sub><b>_461_RollMark</b> · 是哪根导辊在膜面上印下了痕迹</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_462_GearContact/screenshot.jpg" width="300" alt="_462_GearContact — 窗口窗体：布局在 _462_GearForm.dfm 中定义，本单元负责绘制两张卡片"><br><sub><b>_462_GearContact</b> · 窗口窗体：布局在 _462_GearForm.dfm 中定义，本单元负责绘制两张卡片</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_463_FabricDefect/screenshot.jpg" width="300" alt="_463_FabricDefect — 布面疵点：五十个行业名称、八个物理量、一张照片、六页"><br><sub><b>_463_FabricDefect</b> · 布面疵点：五十个行业名称、八个物理量、一张照片、六页</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_464_LineRate/screenshot.jpg" width="300" alt="_464_LineRate — 验布线每个像素的成本，以及这台机器能跟得上什么速度"><br><sub><b>_464_LineRate</b> · 验布线每个像素的成本，以及这台机器能跟得上什么速度</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_465_Fast/screenshot.jpg" width="300" alt="_465_Fast — 两级布面检测：先用低成本全幅发现，再只在发现框内执行 464 的九阶段测量"><br><sub><b>_465_Fast</b> · 两级布面检测：先用低成本全幅发现，再只在发现框内执行 464 的九阶段测量</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_469_PrintRegister/screenshot.jpg" width="300" alt="_469_PrintRegister — 四色胶印套准"><br><sub><b>_469_PrintRegister</b> · 四色胶印套准</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_470_CableSag/screenshot.jpg" width="300" alt="_470_CableSag — 架空线路弧垂与净空"><br><sub><b>_470_CableSag</b> · 架空线路弧垂与净空</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_471_TorqueAudit/screenshot.jpg" width="300" alt="_471_TorqueAudit — 一颗螺栓，三条判据"><br><sub><b>_471_TorqueAudit</b> · 一颗螺栓，三条判据</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_472_Pinhole/screenshot.jpg" width="300" alt="_472_Pinhole — 背光下的铝箔针孔"><br><sub><b>_472_Pinhole</b> · 背光下的铝箔针孔</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_473_SolderAOI/screenshot.jpg" width="300" alt="_473_SolderAOI — SMT 焊点 AOI：一块 96 个焊盘的电路板、八处植入缺陷，以及区分虚焊与良好焊点的四个测量量"><br><sub><b>_473_SolderAOI</b> · SMT 焊点 AOI：一块 96 个焊盘的电路板、八处植入缺陷，以及区分虚焊与良好焊点的四个测量量</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_474_ToolWear/screenshot.jpg" width="300" alt="_474_ToolWear — 车刀片后刀面磨损：按刀具室的方式测量"><br><sub><b>_474_ToolWear</b> · 车刀片后刀面磨损：按刀具室的方式测量</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_475_SteelGrade/screenshot.jpg" width="300" alt="_475_SteelGrade — 冷轧带钢：一套按判定树而非阈值做的表面检测"><br><sub><b>_475_SteelGrade</b> · 冷轧带钢：一套按判定树而非阈值做的表面检测</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_476_VialInspect/screenshot.jpg" width="300" alt="_476_VialInspect — 安瓿瓶灯检机：按其真实判定树绘制"><br><sub><b>_476_VialInspect</b> · 安瓿瓶灯检机：按其真实判定树绘制</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_477_PthInspect/screenshot.jpg" width="300" alt="_477_PthInspect — 镀通孔（PTH）检测，按线路板厂实际争论的方式来：一块板、六个孔、每孔四个视角，难点不在阈值，而在把四个视角重新对回同一个孔"><br><sub><b>_477_PthInspect</b> · 镀通孔（PTH）检测，按线路板厂实际争论的方式来：一块板、六个孔、每孔四个视角，难点不在阈值，而在把四个视角重新对回同一个孔</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_478_XrayCast/screenshot.jpg" width="300" alt="_478_XrayCast — 铸件射线探伤，按铸造厂实际争论的方式来：一张底片、壁厚有三种不同厚度、一处缺陷看不见并不是算法差，而是对比度低于底片噪声"><br><sub><b>_478_XrayCast</b> · 铸件射线探伤，按铸造厂实际争论的方式来：一张底片、壁厚有三种不同厚度、一处缺陷看不见并不是算法差，而是对比度低于底片噪声</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_479_ScratchDig/screenshot.jpg" width="300" alt="_479_ScratchDig — 双暗场灯下的镀膜镜片，按规格书实际的评定方式分级：划痕号与麻点号、通光孔径与边缘两套不同限值，以及按区域计的总长预算"><br><sub><b>_479_ScratchDig</b> · 双暗场灯下的镀膜镜片，按规格书实际的评定方式分级：划痕号与麻点号、通光孔径与边缘两套不同限值，以及按区域计的总长预算</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_480_CoatShift/screenshot.jpg" width="300" alt="_480_CoatShift — 同一镜片镀膜前后各拍一次，问题不是“它是什么等级”，而是“它还是同一个零件吗”"><br><sub><b>_480_CoatShift</b> · 同一镜片镀膜前后各拍一次，问题不是“它是什么等级”，而是“它还是同一个零件吗”</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_481_BatchDrift/screenshot.jpg" width="300" alt="_481_BatchDrift — 看批，不看件"><br><sub><b>_481_BatchDrift</b> · 看批，不看件</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_482_StationAgree/screenshot.jpg" width="300" alt="_482_StationAgree — 两个工位、同一批货，一个人人心里想却不肯明说的问题"><br><sub><b>_482_StationAgree</b> · 两个工位、同一批货，一个人人心里想却不肯明说的问题</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_483_ArchivePick/screenshot.jpg" width="300" alt="_483_ArchivePick — 一个零件、三个数值，记录里只留下其中一个"><br><sub><b>_483_ArchivePick</b> · 一个零件、三个数值，记录里只留下其中一个</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_484_NullPass/screenshot.jpg" width="300" alt="_484_NullPass — 有五个零件从未测量，记录却说它们合格"><br><sub><b>_484_NullPass</b> · 有五个零件从未测量，记录却说它们合格</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_485_Tamper/screenshot.jpg" width="300" alt="_485_Tamper — 操作员对每件都做调整，工序反而越来越差"><br><sub><b>_485_Tamper</b> · 操作员对每件都做调整，工序反而越来越差</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_486_Recheck/screenshot.jpg" width="300" alt="_486_Recheck — 零件检验、被判退、再检验，然后照样出货"><br><sub><b>_486_Recheck</b> · 零件检验、被判退、再检验，然后照样出货</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_487_CpkGap/screenshot.jpg" width="300" alt="_487_CpkGap — 报告写着 Cpk 1.67，客户却把零件退了回来"><br><sub><b>_487_CpkGap</b> · 报告写着 Cpk 1.67，客户却把零件退了回来</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_488_Window/screenshot.jpg" width="300" alt="_488_Window — 同样的 2400 件产品、两张抽样表、两个过程能力数值"><br><sub><b>_488_Window</b> · 同样的 2400 件产品、两张抽样表、两个过程能力数值</sub></p>
<p><img src="demo/Delphi/Industry_Demo/_489_TolStack/screenshot.jpg" width="300" alt="_489_TolStack — 三个零件各自都合格，装到一起却装不下"><br><sub><b>_489_TolStack</b> · 三个零件各自都合格，装到一起却装不下</sub></p>

### Lazarus · Render_Demo（118 台）

<p><img src="demo/Lazarus/Render_Demo/_217_PrimitiveLanguage/screenshot.jpg" width="300" alt="_217_PrimitiveLanguage — 图元语言"><br><sub><b>_217_PrimitiveLanguage</b> · 图元语言</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_218_Typography/screenshot.jpg" width="300" alt="_218_Typography — 排版尽在掌控"><br><sub><b>_218_Typography</b> · 排版尽在掌控</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_219_VectorPaths/screenshot.jpg" width="300" alt="_219_VectorPaths — 矢量路径"><br><sub><b>_219_VectorPaths</b> · 矢量路径</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_220_RasterTextures/screenshot.jpg" width="300" alt="_220_RasterTextures — 程序化纹理"><br><sub><b>_220_RasterTextures</b> · 程序化纹理</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_221_CameraTransform/screenshot.jpg" width="300" alt="_221_CameraTransform — 相机与坐标"><br><sub><b>_221_CameraTransform</b> · 相机与坐标</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_222_ParticleField/screenshot.jpg" width="300" alt="_222_ParticleField — 粒子场"><br><sub><b>_222_ParticleField</b> · 粒子场</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_223_AlphaBlend/screenshot.jpg" width="300" alt="_223_AlphaBlend — 透明度与混合"><br><sub><b>_223_AlphaBlend</b> · 透明度与混合</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_224_DirectComposite/screenshot.jpg" width="300" alt="_224_DirectComposite — 直接合成"><br><sub><b>_224_DirectComposite</b> · 直接合成</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_225_UIPoster/screenshot.jpg" width="300" alt="_225_UIPoster — 界面海报"><br><sub><b>_225_UIPoster</b> · 界面海报</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_226_PlasmaField/screenshot.jpg" width="300" alt="_226_PlasmaField — 等离子场"><br><sub><b>_226_PlasmaField</b> · 等离子场</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_227_MandelbrotSet/screenshot.jpg" width="300" alt="_227_MandelbrotSet — 曼德博集合"><br><sub><b>_227_MandelbrotSet</b> · 曼德博集合</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_228_Metaballs/screenshot.jpg" width="300" alt="_228_Metaballs — 融球"><br><sub><b>_228_Metaballs</b> · 融球</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_229_BloomGlow/screenshot.jpg" width="300" alt="_229_BloomGlow — 泛光与辉光"><br><sub><b>_229_BloomGlow</b> · 泛光与辉光</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_230_Kaleidoscope/screenshot.jpg" width="300" alt="_230_Kaleidoscope — 万花筒"><br><sub><b>_230_Kaleidoscope</b> · 万花筒</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_231_VoronoiCells/screenshot.jpg" width="300" alt="_231_VoronoiCells — 沃罗诺伊胞元"><br><sub><b>_231_VoronoiCells</b> · 沃罗诺伊胞元</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_232_Topography/screenshot.jpg" width="300" alt="_232_Topography — 地形晕渲"><br><sub><b>_232_Topography</b> · 地形晕渲</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_233_Starfield/screenshot.jpg" width="300" alt="_233_Starfield — 星云星空"><br><sub><b>_233_Starfield</b> · 星云星空</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_234_WireframeTorus/screenshot.jpg" width="300" alt="_234_WireframeTorus — 线框圆环"><br><sub><b>_234_WireframeTorus</b> · 线框圆环</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_235_IsometricCity/screenshot.jpg" width="300" alt="_235_IsometricCity — 等距城市"><br><sub><b>_235_IsometricCity</b> · 等距城市</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_236_RibbonFlow/screenshot.jpg" width="300" alt="_236_RibbonFlow — 飘带流动"><br><sub><b>_236_RibbonFlow</b> · 飘带流动</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_237_Mandala/screenshot.jpg" width="300" alt="_237_Mandala — 放射曼陀罗"><br><sub><b>_237_Mandala</b> · 放射曼陀罗</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_238_RaymarchTorus/screenshot.jpg" width="300" alt="_238_RaymarchTorus — 光线步进圆环"><br><sub><b>_238_RaymarchTorus</b> · 光线步进圆环</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_239_Tunnel/screenshot.jpg" width="300" alt="_239_Tunnel — 超空间隧道"><br><sub><b>_239_Tunnel</b> · 超空间隧道</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_240_Smoke/screenshot.jpg" width="300" alt="_240_Smoke — 烟雾平流"><br><sub><b>_240_Smoke</b> · 烟雾平流</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_241_Caustics/screenshot.jpg" width="300" alt="_241_Caustics — 焦散网纹"><br><sub><b>_241_Caustics</b> · 焦散网纹</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_242_ShatteredGlass/screenshot.jpg" width="300" alt="_242_ShatteredGlass — 碎玻璃"><br><sub><b>_242_ShatteredGlass</b> · 碎玻璃</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_243_VortexParticles/screenshot.jpg" width="300" alt="_243_VortexParticles — 涡旋粒子"><br><sub><b>_243_VortexParticles</b> · 涡旋粒子</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_244_GodRays/screenshot.jpg" width="300" alt="_244_GodRays — 体积光"><br><sub><b>_244_GodRays</b> · 体积光</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_245_Marble/screenshot.jpg" width="300" alt="_245_Marble — 大理石层纹"><br><sub><b>_245_Marble</b> · 大理石层纹</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_246_HexMosaic/screenshot.jpg" width="300" alt="_246_HexMosaic — 六边形马赛克"><br><sub><b>_246_HexMosaic</b> · 六边形马赛克</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_247_Phyllotaxis/screenshot.jpg" width="300" alt="_247_Phyllotaxis — 叶序排列"><br><sub><b>_247_Phyllotaxis</b> · 叶序排列</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_248_Moire/screenshot.jpg" width="300" alt="_248_Moire — 莫尔干涉"><br><sub><b>_248_Moire</b> · 莫尔干涉</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_249_NeonHorizon/screenshot.jpg" width="300" alt="_249_NeonHorizon — 霓虹地平线"><br><sub><b>_249_NeonHorizon</b> · 霓虹地平线</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_250_MotionLoom/screenshot.jpg" width="300" alt="_250_MotionLoom — 动态织机"><br><sub><b>_250_MotionLoom</b> · 动态织机</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_251_BulletBallet/screenshot.jpg" width="300" alt="_251_BulletBallet — 弹幕芭蕾"><br><sub><b>_251_BulletBallet</b> · 弹幕芭蕾</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_252_SequenceClock/screenshot.jpg" width="300" alt="_252_SequenceClock — 序列时钟"><br><sub><b>_252_SequenceClock</b> · 序列时钟</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_253_ShadowParade/screenshot.jpg" width="300" alt="_253_ShadowParade — 阴影巡游"><br><sub><b>_253_ShadowParade</b> · 阴影巡游</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_254_CameraRig/screenshot.jpg" width="300" alt="_254_CameraRig — 相机装置"><br><sub><b>_254_CameraRig</b> · 相机装置</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_255_SequenceSwarm/screenshot.jpg" width="300" alt="_255_SequenceSwarm — 序列群集"><br><sub><b>_255_SequenceSwarm</b> · 序列群集</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_256_CoordinateSpaces/screenshot.jpg" width="300" alt="_256_CoordinateSpaces — 坐标空间"><br><sub><b>_256_CoordinateSpaces</b> · 坐标空间</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_257_TextMatrix/screenshot.jpg" width="300" alt="_257_TextMatrix — 文字矩阵"><br><sub><b>_257_TextMatrix</b> · 文字矩阵</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_258_ContactSheet/screenshot.jpg" width="300" alt="_258_ContactSheet — 套件索引"><br><sub><b>_258_ContactSheet</b> · 套件索引</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_259_Geometry2DVectorLab/screenshot.jpg" width="300" alt="_259_Geometry2DVectorLab — 矢量与形状实验室"><br><sub><b>_259_Geometry2DVectorLab</b> · 矢量与形状实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_260_Geometry2DPolygonLab/screenshot.jpg" width="300" alt="_260_Geometry2DPolygonLab — 多边形与排样实验室"><br><sub><b>_260_Geometry2DPolygonLab</b> · 多边形与排样实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_262_LowVectorLab/screenshot.jpg" width="300" alt="_262_LowVectorLab — 仿射向量与矩阵实验室"><br><sub><b>_262_LowVectorLab</b> · 仿射向量与矩阵实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_263_RotationLab/screenshot.jpg" width="300" alt="_263_RotationLab — 俯仰·偏航·滚转实验室"><br><sub><b>_263_RotationLab</b> · 俯仰·偏航·滚转实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_264_Geometry3DMatrixLab/screenshot.jpg" width="300" alt="_264_Geometry3DMatrixLab — 矩阵与包围盒实验室"><br><sub><b>_264_Geometry3DMatrixLab</b> · 矩阵与包围盒实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_266_GeometryIndex/screenshot.jpg" width="300" alt="_266_GeometryIndex — 几何套件索引"><br><sub><b>_266_GeometryIndex</b> · 几何套件索引</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_267_ImageCodecQualityLab/screenshot.jpg" width="300" alt="_267_ImageCodecQualityLab — 图像编解码质量实验室"><br><sub><b>_267_ImageCodecQualityLab</b> · 图像编解码质量实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_268_SpatialClusterLab/screenshot.jpg" width="300" alt="_268_SpatialClusterLab — 空间聚类实验室"><br><sub><b>_268_SpatialClusterLab</b> · 空间聚类实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_269_SvmLab/screenshot.jpg" width="300" alt="_269_SvmLab — SVM 分类器实验室"><br><sub><b>_269_SvmLab</b> · SVM 分类器实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_270_FilterPipelineLab/screenshot.jpg" width="300" alt="_270_FilterPipelineLab — 滤镜流水线实验室"><br><sub><b>_270_FilterPipelineLab</b> · 滤镜流水线实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_271_ImagingLearnIndex/screenshot.jpg" width="300" alt="_271_ImagingLearnIndex — 图像与学习索引"><br><sub><b>_271_ImagingLearnIndex</b> · 图像与学习索引</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_272_TspRouteLab/screenshot.jpg" width="300" alt="_272_TspRouteLab — TSP 路径实验室"><br><sub><b>_272_TspRouteLab</b> · TSP 路径实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_273_PageRankLab/screenshot.jpg" width="300" alt="_273_PageRankLab — PageRank 实验室"><br><sub><b>_273_PageRankLab</b> · PageRank 实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_274_DecisionTreeLab/screenshot.jpg" width="300" alt="_274_DecisionTreeLab — 决策树实验室"><br><sub><b>_274_DecisionTreeLab</b> · 决策树实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_275_KMeansPaletteLab/screenshot.jpg" width="300" alt="_275_KMeansPaletteLab — K 均值调色板实验室"><br><sub><b>_275_KMeansPaletteLab</b> · K 均值调色板实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_276_LearnIndex3/screenshot.jpg" width="300" alt="_276_LearnIndex3 — 学习索引（三）"><br><sub><b>_276_LearnIndex3</b> · 学习索引（三）</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_277_MotionBlockLab/screenshot.jpg" width="300" alt="_277_MotionBlockLab — 运动块掩码实验室"><br><sub><b>_277_MotionBlockLab</b> · 运动块掩码实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_278_MotionCodecLab/screenshot.jpg" width="300" alt="_278_MotionCodecLab — 运动编解码实验室"><br><sub><b>_278_MotionCodecLab</b> · 运动编解码实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_279_MotionFieldLab/screenshot.jpg" width="300" alt="_279_MotionFieldLab — 运动场实验室"><br><sub><b>_279_MotionFieldLab</b> · 运动场实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_280_MotionTrackLab/screenshot.jpg" width="300" alt="_280_MotionTrackLab — 运动跟踪实验室"><br><sub><b>_280_MotionTrackLab</b> · 运动跟踪实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_281_MotionStabilizerLab/screenshot.jpg" width="300" alt="_281_MotionStabilizerLab — 运动稳定实验室"><br><sub><b>_281_MotionStabilizerLab</b> · 运动稳定实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_282_ImageFitLab/screenshot.jpg" width="300" alt="_282_ImageFitLab — 图像适配实验室"><br><sub><b>_282_ImageFitLab</b> · 图像适配实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_283_ImageSamplingLab/screenshot.jpg" width="300" alt="_283_ImageSamplingLab — 图像采样实验室"><br><sub><b>_283_ImageSamplingLab</b> · 图像采样实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_284_ImageAtlasLab/screenshot.jpg" width="300" alt="_284_ImageAtlasLab — 图像图集实验室"><br><sub><b>_284_ImageAtlasLab</b> · 图像图集实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_285_ImageBlendLab/screenshot.jpg" width="300" alt="_285_ImageBlendLab — 图像混合实验室"><br><sub><b>_285_ImageBlendLab</b> · 图像混合实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_286_ImageWarpLab/screenshot.jpg" width="300" alt="_286_ImageWarpLab — 图像变形实验室"><br><sub><b>_286_ImageWarpLab</b> · 图像变形实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_287_ImageTileLab/screenshot.jpg" width="300" alt="_287_ImageTileLab — 图像平铺实验室"><br><sub><b>_287_ImageTileLab</b> · 图像平铺实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_288_SceneNodeLab/screenshot.jpg" width="300" alt="_288_SceneNodeLab — 场景节点实验室"><br><sub><b>_288_SceneNodeLab</b> · 场景节点实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_289_ImageNodeLab/screenshot.jpg" width="300" alt="_289_ImageNodeLab — 图像节点实验室"><br><sub><b>_289_ImageNodeLab</b> · 图像节点实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_290_NodeSwarmLab/screenshot.jpg" width="300" alt="_290_NodeSwarmLab — 节点群集"><br><sub><b>_290_NodeSwarmLab</b> · 节点群集</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_291_TrailChartLab/screenshot.jpg" width="300" alt="_291_TrailChartLab — 轨迹与信号"><br><sub><b>_291_TrailChartLab</b> · 轨迹与信号</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_292_PairTrailLab/screenshot.jpg" width="300" alt="_292_PairTrailLab — 成对轨迹"><br><sub><b>_292_PairTrailLab</b> · 成对轨迹</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_293_TrailWeightsLab/screenshot.jpg" width="300" alt="_293_TrailWeightsLab — 轨迹权重"><br><sub><b>_293_TrailWeightsLab</b> · 轨迹权重</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_294_SpeedRampLab/screenshot.jpg" width="300" alt="_294_SpeedRampLab — 速度渐变"><br><sub><b>_294_SpeedRampLab</b> · 速度渐变</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_295_PackRaceLab/screenshot.jpg" width="300" alt="_295_PackRaceLab — 群组竞速"><br><sub><b>_295_PackRaceLab</b> · 群组竞速</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_296_SideShooterLab/screenshot.jpg" width="300" alt="_296_SideShooterLab — 侧向射击"><br><sub><b>_296_SideShooterLab</b> · 侧向射击</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_297_AlphaTexGen/screenshot.jpg" width="300" alt="_297_AlphaTexGen — 透明纹理生成器"><br><sub><b>_297_AlphaTexGen</b> · 透明纹理生成器</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_298_ShadowCacheLab/screenshot.jpg" width="300" alt="_298_ShadowCacheLab — 阴影缓存场"><br><sub><b>_298_ShadowCacheLab</b> · 阴影缓存场</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_299_FlowFieldLab/screenshot.jpg" width="300" alt="_299_FlowFieldLab — 旋度流场"><br><sub><b>_299_FlowFieldLab</b> · 旋度流场</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_300_VoronoiLab/screenshot.jpg" width="300" alt="_300_VoronoiLab — 沃罗诺伊碎裂"><br><sub><b>_300_VoronoiLab</b> · 沃罗诺伊碎裂</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_301_MetaballLab/screenshot.jpg" width="300" alt="_301_MetaballLab — 融球等值线"><br><sub><b>_301_MetaballLab</b> · 融球等值线</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_302_SpectrumLab/screenshot.jpg" width="300" alt="_302_SpectrumLab — 频谱瀑布图"><br><sub><b>_302_SpectrumLab</b> · 频谱瀑布图</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_303_BoidsLab/screenshot.jpg" width="300" alt="_303_BoidsLab — 哈希加速的 Boids 群集"><br><sub><b>_303_BoidsLab</b> · 哈希加速的 Boids 群集</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_304_RibbonLab/screenshot.jpg" width="300" alt="_304_RibbonLab — Catmull-Rom 飘带"><br><sub><b>_304_RibbonLab</b> · Catmull-Rom 飘带</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_305_ReactionLab/screenshot.jpg" width="300" alt="_305_ReactionLab — 格雷-斯科特反应扩散场"><br><sub><b>_305_ReactionLab</b> · 格雷-斯科特反应扩散场</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_306_PathLab/screenshot.jpg" width="300" alt="_306_PathLab — 网格 A* 寻路"><br><sub><b>_306_PathLab</b> · 网格 A* 寻路</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_307_LSystemLab/screenshot.jpg" width="300" alt="_307_LSystemLab — L 系统花园"><br><sub><b>_307_LSystemLab</b> · L 系统花园</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_308_ClothLab/screenshot.jpg" width="300" alt="_308_ClothLab — Verlet 布料"><br><sub><b>_308_ClothLab</b> · Verlet 布料</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_309_TerrainLab/screenshot.jpg" width="300" alt="_309_TerrainLab — 等高线地形"><br><sub><b>_309_TerrainLab</b> · 等高线地形</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_310_HullLab/screenshot.jpg" width="300" alt="_310_HullLab — 凸包扫描"><br><sub><b>_310_HullLab</b> · 凸包扫描</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_311_WaveLab/screenshot.jpg" width="300" alt="_311_WaveLab — 波的干涉"><br><sub><b>_311_WaveLab</b> · 波的干涉</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_312_LifeLab/screenshot.jpg" width="300" alt="_312_LifeLab — 网格生命游戏"><br><sub><b>_312_LifeLab</b> · 网格生命游戏</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_313_CircleLab/screenshot.jpg" width="300" alt="_313_CircleLab — 最小包围圆"><br><sub><b>_313_CircleLab</b> · 最小包围圆</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_314_KMeansLab/screenshot.jpg" width="300" alt="_314_KMeansLab — K 均值聚类"><br><sub><b>_314_KMeansLab</b> · K 均值聚类</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_315_SortLab/screenshot.jpg" width="300" alt="_315_SortLab — 排序竞赛"><br><sub><b>_315_SortLab</b> · 排序竞赛</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_316_DelaunayLab/screenshot.jpg" width="300" alt="_316_DelaunayLab — Delaunay 三角网"><br><sub><b>_316_DelaunayLab</b> · Delaunay 三角网</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_317_HilbertLab/screenshot.jpg" width="300" alt="_317_HilbertLab — 希尔伯特曲线范围"><br><sub><b>_317_HilbertLab</b> · 希尔伯特曲线范围</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_318_ContourLab/screenshot.jpg" width="300" alt="_318_ContourLab — 移动正方形等值线"><br><sub><b>_318_ContourLab</b> · 移动正方形等值线</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_319_RaycastLab/screenshot.jpg" width="300" alt="_319_RaycastLab — 光线投射走廊"><br><sub><b>_319_RaycastLab</b> · 光线投射走廊</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_320_JuliaLab/screenshot.jpg" width="300" alt="_320_JuliaLab — 朱利亚集光栅图"><br><sub><b>_320_JuliaLab</b> · 朱利亚集光栅图</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_321_FourierLab/screenshot.jpg" width="300" alt="_321_FourierLab — 傅里叶本轮"><br><sub><b>_321_FourierLab</b> · 傅里叶本轮</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_322_Coord3DLab/screenshot.jpg" width="300" alt="_322_Coord3DLab — 三维坐标实验室"><br><sub><b>_322_Coord3DLab</b> · 三维坐标实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_323_ShadowWallLab/screenshot.jpg" width="300" alt="_323_ShadowWallLab — 阴影墙实验室"><br><sub><b>_323_ShadowWallLab</b> · 阴影墙实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_324_Scene3DGraph/screenshot.jpg" width="300" alt="_324_Scene3DGraph — 三维场景图"><br><sub><b>_324_Scene3DGraph</b> · 三维场景图</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_325_Scene3DStage/screenshot.jpg" width="300" alt="_325_Scene3DStage — 三维场景舞台"><br><sub><b>_325_Scene3DStage</b> · 三维场景舞台</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_326_UIKitchen/screenshot.jpg" width="300" alt="_326_UIKitchen — 界面厨房"><br><sub><b>_326_UIKitchen</b> · 界面厨房</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_327_WindowStack/screenshot.jpg" width="300" alt="_327_WindowStack — 窗口堆栈"><br><sub><b>_327_WindowStack</b> · 窗口堆栈</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_328_TextStudio/screenshot.jpg" width="300" alt="_328_TextStudio — 文本工作室"><br><sub><b>_328_TextStudio</b> · 文本工作室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_329_FormFlow/screenshot.jpg" width="300" alt="_329_FormFlow — 表单流"><br><sub><b>_329_FormFlow</b> · 表单流</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_330_MenuLab/screenshot.jpg" width="300" alt="_330_MenuLab — 菜单实验室"><br><sub><b>_330_MenuLab</b> · 菜单实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_331_ClipLab/screenshot.jpg" width="300" alt="_331_ClipLab — 裁剪实验室"><br><sub><b>_331_ClipLab</b> · 裁剪实验室</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_332_ItemList/screenshot.jpg" width="300" alt="_332_ItemList — 条目列表"><br><sub><b>_332_ItemList</b> · 条目列表</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_333_Gallery/screenshot.jpg" width="300" alt="_333_Gallery — 图廊"><br><sub><b>_333_Gallery</b> · 图廊</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_334_FlyIn/screenshot.jpg" width="300" alt="_334_FlyIn — 飞入效果"><br><sub><b>_334_FlyIn</b> · 飞入效果</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_335_AppShell/screenshot.jpg" width="300" alt="_335_AppShell — 应用外壳"><br><sub><b>_335_AppShell</b> · 应用外壳</sub></p>
<p><img src="demo/Lazarus/Render_Demo/_336_AutoSize/screenshot.jpg" width="300" alt="_336_AutoSize — 自适应尺寸"><br><sub><b>_336_AutoSize</b> · 自适应尺寸</sub></p>

### Lazarus · CVTool_Demo（78 台）

<p><img src="demo/Lazarus/CVTool_Demo/_601_CvTool_Overview/screenshot.jpg" width="300" alt="_601_CvTool_Overview — CVTool 能力总览板"><br><sub><b>_601_CvTool_Overview</b> · CVTool 能力总览板</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_602_CvTool_GrayThreshold/screenshot.jpg" width="300" alt="_602_CvTool_GrayThreshold — 灰度、彩色与阈值"><br><sub><b>_602_CvTool_GrayThreshold</b> · 灰度、彩色与阈值</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_603_CvTool_Filters/screenshot.jpg" width="300" alt="_603_CvTool_Filters — 降噪滤波"><br><sub><b>_603_CvTool_Filters</b> · 降噪滤波</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_604_CvTool_Edges/screenshot.jpg" width="300" alt="_604_CvTool_Edges — 边缘算子"><br><sub><b>_604_CvTool_Edges</b> · 边缘算子</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_605_CvTool_Morphology/screenshot.jpg" width="300" alt="_605_CvTool_Morphology — 形态学算子"><br><sub><b>_605_CvTool_Morphology</b> · 形态学算子</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_606_CvTool_Components/screenshot.jpg" width="300" alt="_606_CvTool_Components — 连通域与矩"><br><sub><b>_606_CvTool_Components</b> · 连通域与矩</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_607_CvTool_Geometry/screenshot.jpg" width="300" alt="_607_CvTool_Geometry — 重采样与形变"><br><sub><b>_607_CvTool_Geometry</b> · 重采样与形变</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_608_CvTool_Corners/screenshot.jpg" width="300" alt="_608_CvTool_Corners — 角点检测器"><br><sub><b>_608_CvTool_Corners</b> · 角点检测器</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_609_CvTool_Matching/screenshot.jpg" width="300" alt="_609_CvTool_Matching — ORB 与 BRISK 匹配"><br><sub><b>_609_CvTool_Matching</b> · ORB 与 BRISK 匹配</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_610_CvTool_SiftSurf/screenshot.jpg" width="300" alt="_610_CvTool_SiftSurf — SIFT 与 SURF"><br><sub><b>_610_CvTool_SiftSurf</b> · SIFT 与 SURF</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_611_CvTool_Hough/screenshot.jpg" width="300" alt="_611_CvTool_Hough — 霍夫圆检测"><br><sub><b>_611_CvTool_Hough</b> · 霍夫圆检测</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_612_CvTool_TemplateMatch/screenshot.jpg" width="300" alt="_612_CvTool_TemplateMatch — 模板匹配"><br><sub><b>_612_CvTool_TemplateMatch</b> · 模板匹配</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_613_CvTool_Codes/screenshot.jpg" width="300" alt="_613_CvTool_Codes — 二维码与 EAN-13 条码"><br><sub><b>_613_CvTool_Codes</b> · 二维码与 EAN-13 条码</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_614_CvTool_InpaintClahe/screenshot.jpg" width="300" alt="_614_CvTool_InpaintClahe — 图像修复与 CLAHE"><br><sub><b>_614_CvTool_InpaintClahe</b> · 图像修复与 CLAHE</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_615_CvTool_MserBlobHog/screenshot.jpg" width="300" alt="_615_CvTool_MserBlobHog — MSER、斑点与 HOG"><br><sub><b>_615_CvTool_MserBlobHog</b> · MSER、斑点与 HOG</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_616_CvTool_Pipeline/screenshot.jpg" width="300" alt="_616_CvTool_Pipeline — 一条端到端流水线"><br><sub><b>_616_CvTool_Pipeline</b> · 一条端到端流水线</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_617_CvTool_Invariants/screenshot.jpg" width="300" alt="_617_CvTool_Invariants — 不变量与精确性"><br><sub><b>_617_CvTool_Invariants</b> · 不变量与精确性</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_618_CvTool_Resample/screenshot.jpg" width="300" alt="_618_CvTool_Resample — 重采样：核函数、混叠与金字塔"><br><sub><b>_618_CvTool_Resample</b> · 重采样：核函数、混叠与金字塔</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_619_CvTool_BinaryDesc/screenshot.jpg" width="300" alt="_619_CvTool_BinaryDesc — 二值描述子：BRISK 与 ORB"><br><sub><b>_619_CvTool_BinaryDesc</b> · 二值描述子：BRISK 与 ORB</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_620_CvTool_ColorRange/screenshot.jpg" width="300" alt="_620_CvTool_ColorRange — 色彩空间与范围掩码"><br><sub><b>_620_CvTool_ColorRange</b> · 色彩空间与范围掩码</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_621_CvTool_Arithmetic/screenshot.jpg" width="300" alt="_621_CvTool_Arithmetic — 像素算术、查找表与归一化"><br><sub><b>_621_CvTool_Arithmetic</b> · 像素算术、查找表与归一化</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_622_CvTool_Border/screenshot.jpg" width="300" alt="_622_CvTool_Border — 边界外推与极坐标形变"><br><sub><b>_622_CvTool_Border</b> · 边界外推与极坐标形变</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_623_CvTool_Contours/screenshot.jpg" width="300" alt="_623_CvTool_Contours — 轮廓、凸包与形状匹配"><br><sub><b>_623_CvTool_Contours</b> · 轮廓、凸包与形状匹配</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_624_CvTool_ShapeFit/screenshot.jpg" width="300" alt="_624_CvTool_ShapeFit — 轮廓几何拟合"><br><sub><b>_624_CvTool_ShapeFit</b> · 轮廓几何拟合</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_625_CvTool_Histogram/screenshot.jpg" width="300" alt="_625_CvTool_Histogram — 直方图、统计与归约"><br><sub><b>_625_CvTool_Histogram</b> · 直方图、统计与归约</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_626_CvTool_Segment/screenshot.jpg" width="300" alt="_626_CvTool_Segment — 漫水填充、K 均值、分水岭与 GrabCut"><br><sub><b>_626_CvTool_Segment</b> · 漫水填充、K 均值、分水岭与 GrabCut</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_627_CvTool_GeometryOps/screenshot.jpg" width="300" alt="_627_CvTool_GeometryOps — 翻转、转置、旋转、拼接与亚像素"><br><sub><b>_627_CvTool_GeometryOps</b> · 翻转、转置、旋转、拼接与亚像素</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_628_CvTool_Filters2D/screenshot.jpg" width="300" alt="_628_CvTool_Filters2D — 自定义核、可分离滤波、方差滤波与 Gabor"><br><sub><b>_628_CvTool_Filters2D</b> · 自定义核、可分离滤波、方差滤波与 Gabor</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_629_CvTool_Motion3D/screenshot.jpg" width="300" alt="_629_CvTool_Motion3D — 相位相关、光流、单应与投影"><br><sub><b>_629_CvTool_Motion3D</b> · 相位相关、光流、单应与投影</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_630_CvTool_PhotoColor/screenshot.jpg" width="300" alt="_630_CvTool_PhotoColor — 大津阈值、霍夫直线、无缝克隆与 HLS"><br><sub><b>_630_CvTool_PhotoColor</b> · 大津阈值、霍夫直线、无缝克隆与 HLS</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_631_CvTool_ChannelsAlg/screenshot.jpg" width="300" alt="_631_CvTool_ChannelsAlg — 通道与线性代数"><br><sub><b>_631_CvTool_ChannelsAlg</b> · 通道与线性代数</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_632_CvTool_DerivModes/screenshot.jpg" width="300" alt="_632_CvTool_DerivModes — 导数核、阈值模式与去畸变"><br><sub><b>_632_CvTool_DerivModes</b> · 导数核、阈值模式与去畸变</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_633_CvTool_Pyramid/screenshot.jpg" width="300" alt="_633_CvTool_Pyramid — 高斯金字塔的精确重建"><br><sub><b>_633_CvTool_Pyramid</b> · 高斯金字塔的精确重建</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_634_CvTool_Clahe/screenshot.jpg" width="300" alt="_634_CvTool_Clahe — 逐块 CLAHE"><br><sub><b>_634_CvTool_Clahe</b> · 逐块 CLAHE</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_635_CvTool_FloodFill/screenshot.jpg" width="300" alt="_635_CvTool_FloodFill — 按规则漫水填充"><br><sub><b>_635_CvTool_FloodFill</b> · 按规则漫水填充</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_636_CvTool_GrabCut/screenshot.jpg" width="300" alt="_636_CvTool_GrabCut — GrabCut 收敛性"><br><sub><b>_636_CvTool_GrabCut</b> · GrabCut 收敛性</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_637_CvTool_Bilateral/screenshot.jpg" width="300" alt="_637_CvTool_Bilateral — 双边滤波参数逐项调校"><br><sub><b>_637_CvTool_Bilateral</b> · 双边滤波参数逐项调校</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_638_CvTool_HoughGrid/screenshot.jpg" width="300" alt="_638_CvTool_HoughGrid — 霍夫累加器分辨率"><br><sub><b>_638_CvTool_HoughGrid</b> · 霍夫累加器分辨率</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_639_CvTool_CannyParams/screenshot.jpg" width="300" alt="_639_CvTool_CannyParams — Canny：孔径、滞后阈值、L1 或 L2"><br><sub><b>_639_CvTool_CannyParams</b> · Canny：孔径、滞后阈值、L1 或 L2</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_640_CvTool_KMeans/screenshot.jpg" width="300" alt="_640_CvTool_KMeans — K 均值量化：分多少级？"><br><sub><b>_640_CvTool_KMeans</b> · K 均值量化：分多少级？</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_641_CvTool_Watershed/screenshot.jpg" width="300" alt="_641_CvTool_Watershed — 分水岭：标记决定分水盆地"><br><sub><b>_641_CvTool_Watershed</b> · 分水岭：标记决定分水盆地</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_642_CvTool_HuMatch/screenshot.jpg" width="300" alt="_642_CvTool_HuMatch — Hu 矩：旋转、缩放与匹配"><br><sub><b>_642_CvTool_HuMatch</b> · Hu 矩：旋转、缩放与匹配</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_643_CvTool_Surf/screenshot.jpg" width="300" alt="_643_CvTool_Surf — SURF：阈值、组数与不变性"><br><sub><b>_643_CvTool_Surf</b> · SURF：阈值、组数与不变性</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_644_CvTool_Inpaint/screenshot.jpg" width="300" alt="_644_CvTool_Inpaint — 图像修复：半径、孔宽与方法"><br><sub><b>_644_CvTool_Inpaint</b> · 图像修复：半径、孔宽与方法</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_645_CvTool_QrRobust/screenshot.jpg" width="300" alt="_645_CvTool_QrRobust — 二维码：模糊、缩放、静区与噪声"><br><sub><b>_645_CvTool_QrRobust</b> · 二维码：模糊、缩放、静区与噪声</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_646_CvTool_BarcodeWalls/screenshot.jpg" width="300" alt="_646_CvTool_BarcodeWalls — 条码：模块宽度、行数、模糊与倾斜"><br><sub><b>_646_CvTool_BarcodeWalls</b> · 条码：模块宽度、行数、模糊与倾斜</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_647_CvTool_HogGrid/screenshot.jpg" width="300" alt="_647_CvTool_HogGrid — HOG：单元格、块步长与方向区间数"><br><sub><b>_647_CvTool_HogGrid</b> · HOG：单元格、块步长与方向区间数</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_648_CvTool_FlowParams/screenshot.jpg" width="300" alt="_648_CvTool_FlowParams — 光流：窗口、层数与阈值"><br><sub><b>_648_CvTool_FlowParams</b> · 光流：窗口、层数与阈值</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_649_CvTool_ThresholdModes/screenshot.jpg" width="300" alt="_649_CvTool_ThresholdModes — 阈值：阈值、自动与极性"><br><sub><b>_649_CvTool_ThresholdModes</b> · 阈值：阈值、自动与极性</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_650_CvTool_MorphShapes/screenshot.jpg" width="300" alt="_650_CvTool_MorphShapes — 形态学：形状、尺寸与迭代次数"><br><sub><b>_650_CvTool_MorphShapes</b> · 形态学：形状、尺寸与迭代次数</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_651_CvTool_ComponentLabels/screenshot.jpg" width="300" alt="_651_CvTool_ComponentLabels — 连通域：连通性、面积与统计"><br><sub><b>_651_CvTool_ComponentLabels</b> · 连通域：连通性、面积与统计</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_652_CvTool_HoughBins/screenshot.jpg" width="300" alt="_652_CvTool_HoughBins — 霍夫变换：ρ 步长、θ 步长与票数"><br><sub><b>_652_CvTool_HoughBins</b> · 霍夫变换：ρ 步长、θ 步长与票数</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_653_CvTool_ResizeMethods/screenshot.jpg" width="300" alt="_653_CvTool_ResizeMethods — 缩放：最近邻、线性、区域与三次插值"><br><sub><b>_653_CvTool_ResizeMethods</b> · 缩放：最近邻、线性、区域与三次插值</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_654_CvTool_BlurKernels/screenshot.jpg" width="300" alt="_654_CvTool_BlurKernels — 模糊：方框、高斯、中值与双边"><br><sub><b>_654_CvTool_BlurKernels</b> · 模糊：方框、高斯、中值与双边</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_655_CvTool_RemapWarp/screenshot.jpg" width="300" alt="_655_CvTool_RemapWarp — 重映射与仿射变换对比"><br><sub><b>_655_CvTool_RemapWarp</b> · 重映射与仿射变换对比</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_656_CvTool_DistanceFields/screenshot.jpg" width="300" alt="_656_CvTool_DistanceFields — 距离变换：L1、L2 与倒角距离"><br><sub><b>_656_CvTool_DistanceFields</b> · 距离变换：L1、L2 与倒角距离</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_657_CvTool_ChannelPlanes/screenshot.jpg" width="300" alt="_657_CvTool_ChannelPlanes — 通道：分离、合并与透明通道"><br><sub><b>_657_CvTool_ChannelPlanes</b> · 通道：分离、合并与透明通道</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_658_CvTool_AffineFit/screenshot.jpg" width="300" alt="_658_CvTool_AffineFit — 仿射与透视拟合"><br><sub><b>_658_CvTool_AffineFit</b> · 仿射与透视拟合</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_659_CvTool_FilterExtra/screenshot.jpg" width="300" alt="_659_CvTool_FilterExtra — 可分离滤波、平方方框与 Gabor"><br><sub><b>_659_CvTool_FilterExtra</b> · 可分离滤波、平方方框与 Gabor</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_660_CvTool_PolarShift/screenshot.jpg" width="300" alt="_660_CvTool_PolarShift — 极坐标：旋转化为平移"><br><sub><b>_660_CvTool_PolarShift</b> · 极坐标：旋转化为平移</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_661_CvTool_Accumulators/screenshot.jpg" width="300" alt="_661_CvTool_Accumulators — 累加、归约与排序"><br><sub><b>_661_CvTool_Accumulators</b> · 累加、归约与排序</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_662_CvTool_ShapeMetric/screenshot.jpg" width="300" alt="_662_CvTool_ShapeMetric — 形状匹配：它忽略了什么"><br><sub><b>_662_CvTool_ShapeMetric</b> · 形状匹配：它忽略了什么</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_663_CvTool_GreyMorph/screenshot.jpg" width="300" alt="_663_CvTool_GreyMorph — 灰度形态学：探针胜出"><br><sub><b>_663_CvTool_GreyMorph</b> · 灰度形态学：探针胜出</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_664_CvTool_ColorSpaces/screenshot.jpg" width="300" alt="_664_CvTool_ColorSpaces — 色彩空间：HSV、HLS 与转回原空间"><br><sub><b>_664_CvTool_ColorSpaces</b> · 色彩空间：HSV、HLS 与转回原空间</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_665_CvTool_PyramidRecon/screenshot.jpg" width="300" alt="_665_CvTool_PyramidRecon — 金字塔：拉普拉斯还原了什么"><br><sub><b>_665_CvTool_PyramidRecon</b> · 金字塔：拉普拉斯还原了什么</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_666_CvTool_MomentOrientation/screenshot.jpg" width="300" alt="_666_CvTool_MomentOrientation — 矩：斑块朝向哪里"><br><sub><b>_666_CvTool_MomentOrientation</b> · 矩：斑块朝向哪里</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_667_CvTool_TransformAlgebra/screenshot.jpg" width="300" alt="_667_CvTool_TransformAlgebra — 仿射代数：顺序、基准点与逆变换"><br><sub><b>_667_CvTool_TransformAlgebra</b> · 仿射代数：顺序、基准点与逆变换</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_668_CvTool_StatsNorms/screenshot.jpg" width="300" alt="_668_CvTool_StatsNorms — 统计：范数、并列与 64 位求和"><br><sub><b>_668_CvTool_StatsNorms</b> · 统计：范数、并列与 64 位求和</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_669_CvTool_NormalizeModes/screenshot.jpg" width="300" alt="_669_CvTool_NormalizeModes — 归一化：Alpha、Beta 与四种范数"><br><sub><b>_669_CvTool_NormalizeModes</b> · 归一化：Alpha、Beta 与四种范数</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_670_CvTool_BlobFilters/screenshot.jpg" width="300" alt="_670_CvTool_BlobFilters — 斑点：阈值、面积与圆度"><br><sub><b>_670_CvTool_BlobFilters</b> · 斑点：阈值、面积与圆度</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_671_CvTool_MserScale/screenshot.jpg" width="300" alt="_671_CvTool_MserScale — MSER：delta、变化量与双极性"><br><sub><b>_671_CvTool_MserScale</b> · MSER：delta、变化量与双极性</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_672_CvTool_TemplateAlgebra/screenshot.jpg" width="300" alt="_672_CvTool_TemplateAlgebra — 模板匹配：六种方法，一个峰值"><br><sub><b>_672_CvTool_TemplateAlgebra</b> · 模板匹配：六种方法，一个峰值</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_673_CvTool_SvdRank/screenshot.jpg" width="300" alt="_673_CvTool_SvdRank — PCA 与 SVD：秩、能量与条件数"><br><sub><b>_673_CvTool_SvdRank</b> · PCA 与 SVD：秩、能量与条件数</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_674_CvTool_HomographyFit/screenshot.jpg" width="300" alt="_674_CvTool_HomographyFit — 单应估计：四点、外点与退化情形"><br><sub><b>_674_CvTool_HomographyFit</b> · 单应估计：四点、外点与退化情形</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_675_CvTool_CameraModel/screenshot.jpg" width="300" alt="_675_CvTool_CameraModel — 相机模型：罗德里格斯、投影与去畸变"><br><sub><b>_675_CvTool_CameraModel</b> · 相机模型：罗德里格斯、投影与去畸变</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_676_CvTool_SiftScale/screenshot.jpg" width="300" alt="_676_CvTool_SiftScale — SIFT：尺度、方向与描述子"><br><sub><b>_676_CvTool_SiftScale</b> · SIFT：尺度、方向与描述子</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_677_CvTool_FastArc/screenshot.jpg" width="300" alt="_677_CvTool_FastArc — FAST：圆弧、门限与非极大抑制"><br><sub><b>_677_CvTool_FastArc</b> · FAST：圆弧、门限与非极大抑制</sub></p>
<p><img src="demo/Lazarus/CVTool_Demo/_678_CvTool_FlipAxis/screenshot.jpg" width="300" alt="_678_CvTool_FlipAxis — 翻转与转置：镜像、坐标轴与手性"><br><sub><b>_678_CvTool_FlipAxis</b> · 翻转与转置：镜像、坐标轴与手性</sub></p>

### Lazarus · Chart_Demo（18 台）

<p><img src="demo/Lazarus/Chart_Demo/_280_Chart_Overview/screenshot.jpg" width="300" alt="_280_Chart_Overview — 图表能力总览"><br><sub><b>_280_Chart_Overview</b> · 图表能力总览</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_281_Chart_Trends/screenshot.jpg" width="300" alt="_281_Chart_Trends — 趋势、缺失与堆叠"><br><sub><b>_281_Chart_Trends</b> · 趋势、缺失与堆叠</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_282_Chart_Distribution/screenshot.jpg" width="300" alt="_282_Chart_Distribution — 分布与不确定性"><br><sub><b>_282_Chart_Distribution</b> · 分布与不确定性</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_283_Chart_Classifier/screenshot.jpg" width="300" alt="_283_Chart_Classifier — 分类器证据"><br><sub><b>_283_Chart_Classifier</b> · 分类器证据</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_284_Chart_Financial/screenshot.jpg" width="300" alt="_284_Chart_Financial — 行情与投资组合视图"><br><sub><b>_284_Chart_Financial</b> · 行情与投资组合视图</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_285_Chart_Dashboard/screenshot.jpg" width="300" alt="_285_Chart_Dashboard — 十一组小多图"><br><sub><b>_285_Chart_Dashboard</b> · 十一组小多图</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_286_Chart_ThemeLab/screenshot.jpg" width="300" alt="_286_Chart_ThemeLab — 主题实验室"><br><sub><b>_286_Chart_ThemeLab</b> · 主题实验室</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_287_Chart_StressLab/screenshot.jpg" width="300" alt="_287_Chart_StressLab — 密集数据压力实验室"><br><sub><b>_287_Chart_StressLab</b> · 密集数据压力实验室</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_288_Chart_AnalyticsLab/screenshot.jpg" width="300" alt="_288_Chart_AnalyticsLab — 分析工作台"><br><sub><b>_288_Chart_AnalyticsLab</b> · 分析工作台</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_289_Chart_Solid3D/screenshot.jpg" width="300" alt="_289_Chart_Solid3D — 实体 3D 图表长廊"><br><sub><b>_289_Chart_Solid3D</b> · 实体 3D 图表长廊</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_290_Chart_Depth3D/screenshot.jpg" width="300" alt="_290_Chart_Depth3D — 深度 3D 图表长廊"><br><sub><b>_290_Chart_Depth3D</b> · 深度 3D 图表长廊</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_291_Chart_Effects2D/screenshot.jpg" width="300" alt="_291_Chart_Effects2D — 2D 效果长廊"><br><sub><b>_291_Chart_Effects2D</b> · 2D 效果长廊</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_292_Chart_Effects3D/screenshot.jpg" width="300" alt="_292_Chart_Effects3D — 3D 效果长廊"><br><sub><b>_292_Chart_Effects3D</b> · 3D 效果长廊</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_293_Chart_Effects2D_More/screenshot.jpg" width="300" alt="_293_Chart_Effects2D_More — 2D 效果长廊（二）"><br><sub><b>_293_Chart_Effects2D_More</b> · 2D 效果长廊（二）</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_294_Chart_Effects2D_Flow/screenshot.jpg" width="300" alt="_294_Chart_Effects2D_Flow — 2D 效果长廊（三）"><br><sub><b>_294_Chart_Effects2D_Flow</b> · 2D 效果长廊（三）</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_295_Chart_Effects3D_More/screenshot.jpg" width="300" alt="_295_Chart_Effects3D_More — 3D 效果长廊（二）"><br><sub><b>_295_Chart_Effects3D_More</b> · 3D 效果长廊（二）</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_296_ScriptChart_Overview/screenshot.jpg" width="300" alt="_296_ScriptChart_Overview — ScriptChart 总览"><br><sub><b>_296_ScriptChart_Overview</b> · ScriptChart 总览</sub></p>
<p><img src="demo/Lazarus/Chart_Demo/_297_Chart_CameraLab/screenshot.jpg" width="300" alt="_297_Chart_CameraLab — 图表相机实验室"><br><sub><b>_297_Chart_CameraLab</b> · 图表相机实验室</sub></p>

### Lazarus · Learn_Demo（38 台）

<p><img src="demo/Lazarus/Learn_Demo/_178_Learn_PageRank/screenshot.jpg" width="300" alt="_178_Learn_PageRank — 页面排名"><br><sub><b>_178_Learn_PageRank</b> · 页面排名</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_179_Learn_AnomalyDetection/screenshot.jpg" width="300" alt="_179_Learn_AnomalyDetection — 异常检测"><br><sub><b>_179_Learn_AnomalyDetection</b> · 异常检测</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_181_Learn_ChurnScoring/screenshot.jpg" width="300" alt="_181_Learn_ChurnScoring — 客户流失评分"><br><sub><b>_181_Learn_ChurnScoring</b> · 客户流失评分</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_182_Learn_CreditScoring/screenshot.jpg" width="300" alt="_182_Learn_CreditScoring — 信用评分"><br><sub><b>_182_Learn_CreditScoring</b> · 信用评分</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_183_Learn_DemandForecast/screenshot.jpg" width="300" alt="_183_Learn_DemandForecast — 需求预测"><br><sub><b>_183_Learn_DemandForecast</b> · 需求预测</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_184_Learn_DocumentClustering/screenshot.jpg" width="300" alt="_184_Learn_DocumentClustering — 文档聚类"><br><sub><b>_184_Learn_DocumentClustering</b> · 文档聚类</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_185_Learn_FormulaLab/screenshot.jpg" width="300" alt="_185_Learn_FormulaLab — 公式实验室"><br><sub><b>_185_Learn_FormulaLab</b> · 公式实验室</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_186_Learn_FraudScoring/screenshot.jpg" width="300" alt="_186_Learn_FraudScoring — 欺诈评分"><br><sub><b>_186_Learn_FraudScoring</b> · 欺诈评分</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_187_Learn_GameDecisionTree/screenshot.jpg" width="300" alt="_187_Learn_GameDecisionTree — 博弈决策树"><br><sub><b>_187_Learn_GameDecisionTree</b> · 博弈决策树</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_188_Learn_GeoHotspotDBSCAN/screenshot.jpg" width="300" alt="_188_Learn_GeoHotspotDBSCAN — 地理热点 DBSCAN"><br><sub><b>_188_Learn_GeoHotspotDBSCAN</b> · 地理热点 DBSCAN</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_189_Learn_ImageRetrieval/screenshot.jpg" width="300" alt="_189_Learn_ImageRetrieval — 图像检索"><br><sub><b>_189_Learn_ImageRetrieval</b> · 图像检索</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_190_Learn_LogisticsKDTree/screenshot.jpg" width="300" alt="_190_Learn_LogisticsKDTree — 物流 KD 树"><br><sub><b>_190_Learn_LogisticsKDTree</b> · 物流 KD 树</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_191_Learn_MarketBasket/screenshot.jpg" width="300" alt="_191_Learn_MarketBasket — 购物篮分析"><br><sub><b>_191_Learn_MarketBasket</b> · 购物篮分析</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_192_Learn_PortfolioVaR/screenshot.jpg" width="300" alt="_192_Learn_PortfolioVaR — 投资组合 VaR"><br><sub><b>_192_Learn_PortfolioVaR</b> · 投资组合 VaR</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_193_Learn_PredictiveMaintenance/screenshot.jpg" width="300" alt="_193_Learn_PredictiveMaintenance — 预测性维护"><br><sub><b>_193_Learn_PredictiveMaintenance</b> · 预测性维护</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_194_Learn_PricingElasticity/screenshot.jpg" width="300" alt="_194_Learn_PricingElasticity — 价格弹性"><br><sub><b>_194_Learn_PricingElasticity</b> · 价格弹性</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_195_Learn_ProcessCapability/screenshot.jpg" width="300" alt="_195_Learn_ProcessCapability — 过程能力"><br><sub><b>_195_Learn_ProcessCapability</b> · 过程能力</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_196_Learn_QualityInspection/screenshot.jpg" width="300" alt="_196_Learn_QualityInspection — 质量检验"><br><sub><b>_196_Learn_QualityInspection</b> · 质量检验</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_197_Learn_Recommend/screenshot.jpg" width="300" alt="_197_Learn_Recommend — 推荐系统"><br><sub><b>_197_Learn_Recommend</b> · 推荐系统</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_198_Learn_RecommendMovies/screenshot.jpg" width="300" alt="_198_Learn_RecommendMovies — 电影推荐"><br><sub><b>_198_Learn_RecommendMovies</b> · 电影推荐</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_199_Learn_RecommendNews/screenshot.jpg" width="300" alt="_199_Learn_RecommendNews — 新闻推荐"><br><sub><b>_199_Learn_RecommendNews</b> · 新闻推荐</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_200_Learn_RouteOptimizer/screenshot.jpg" width="300" alt="_200_Learn_RouteOptimizer — 路径优化"><br><sub><b>_200_Learn_RouteOptimizer</b> · 路径优化</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_201_Learn_SafetyStock/screenshot.jpg" width="300" alt="_201_Learn_SafetyStock — 安全库存"><br><sub><b>_201_Learn_SafetyStock</b> · 安全库存</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_202_Learn_SentimentClassifier/screenshot.jpg" width="300" alt="_202_Learn_SentimentClassifier — 情感分类器"><br><sub><b>_202_Learn_SentimentClassifier</b> · 情感分类器</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_203_Learn_SpamFilter/screenshot.jpg" width="300" alt="_203_Learn_SpamFilter — 垃圾邮件过滤"><br><sub><b>_203_Learn_SpamFilter</b> · 垃圾邮件过滤</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_204_Learn_SurvivalChurn/screenshot.jpg" width="300" alt="_204_Learn_SurvivalChurn — 生存分析流失"><br><sub><b>_204_Learn_SurvivalChurn</b> · 生存分析流失</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_205_Learn_SVMKernelLab/screenshot.jpg" width="300" alt="_205_Learn_SVMKernelLab — SVM 核函数实验室"><br><sub><b>_205_Learn_SVMKernelLab</b> · SVM 核函数实验室</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_206_Learn_LDAClassifier/screenshot.jpg" width="300" alt="_206_Learn_LDAClassifier — LDA 分类器"><br><sub><b>_206_Learn_LDAClassifier</b> · LDA 分类器</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_207_Learn_FFTSpectrum/screenshot.jpg" width="300" alt="_207_Learn_FFTSpectrum — FFT 频谱"><br><sub><b>_207_Learn_FFTSpectrum</b> · FFT 频谱</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_208_Learn_StatsTestLab/screenshot.jpg" width="300" alt="_208_Learn_StatsTestLab — 统计检验实验室"><br><sub><b>_208_Learn_StatsTestLab</b> · 统计检验实验室</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_209_Learn_DistortionCalibration/screenshot.jpg" width="300" alt="_209_Learn_DistortionCalibration — 畸变标定"><br><sub><b>_209_Learn_DistortionCalibration</b> · 畸变标定</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_210_Learn_PCAImageCompression/screenshot.jpg" width="300" alt="_210_Learn_PCAImageCompression — PCA 图像压缩"><br><sub><b>_210_Learn_PCAImageCompression</b> · PCA 图像压缩</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_211_Learn_SpectralClustering/screenshot.jpg" width="300" alt="_211_Learn_SpectralClustering — 谱聚类"><br><sub><b>_211_Learn_SpectralClustering</b> · 谱聚类</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_212_Learn_OptimizationPath/screenshot.jpg" width="300" alt="_212_Learn_OptimizationPath — 优化路径"><br><sub><b>_212_Learn_OptimizationPath</b> · 优化路径</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_213_Learn_HOGFeatureLab/screenshot.jpg" width="300" alt="_213_Learn_HOGFeatureLab — HOG 特征实验室"><br><sub><b>_213_Learn_HOGFeatureLab</b> · HOG 特征实验室</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_214_Learn_DistributionFit/screenshot.jpg" width="300" alt="_214_Learn_DistributionFit — 分布拟合"><br><sub><b>_214_Learn_DistributionFit</b> · 分布拟合</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_215_Learn_ChiSquareIndependence/screenshot.jpg" width="300" alt="_215_Learn_ChiSquareIndependence — 卡方独立性检验"><br><sub><b>_215_Learn_ChiSquareIndependence</b> · 卡方独立性检验</sub></p>
<p><img src="demo/Lazarus/Learn_Demo/_216_Learn_LatentSemanticAnalysis/screenshot.jpg" width="300" alt="_216_Learn_LatentSemanticAnalysis — 潜在语义分析"><br><sub><b>_216_Learn_LatentSemanticAnalysis</b> · 潜在语义分析</sub></p>

### Lazarus · Industry_Demo（187 台）

<p><img src="demo/Lazarus/Industry_Demo/_297_Industry_SpcControl/screenshot.jpg" width="300" alt="_297_Industry_SpcControl — 行业 SPC 控制室"><br><sub><b>_297_Industry_SpcControl</b> · 行业 SPC 控制室</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_298_Industry_VisionGauge/screenshot.jpg" width="300" alt="_298_Industry_VisionGauge — 机器视觉量测"><br><sub><b>_298_Industry_VisionGauge</b> · 机器视觉量测</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_299_Industry_CreditScorecard/screenshot.jpg" width="300" alt="_299_Industry_CreditScorecard — 信用评分卡：分箱、WOE、逻辑回归拟合、评分刻度与 PSI"><br><sub><b>_299_Industry_CreditScorecard</b> · 信用评分卡：分箱、WOE、逻辑回归拟合、评分刻度与 PSI</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_300_Industry_RetailOps/screenshot.jpg" width="300" alt="_300_Industry_RetailOps — 零售运营：品类组合控制、间歇需求、定价与购物篮关联"><br><sub><b>_300_Industry_RetailOps</b> · 零售运营：品类组合控制、间歇需求、定价与购物篮关联</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_301_Commerce_GrowthDesk/screenshot.jpg" width="300" alt="_301_Commerce_GrowthDesk — 电商增长台"><br><sub><b>_301_Commerce_GrowthDesk</b> · 电商增长台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_302_Finance_PerformanceDesk/screenshot.jpg" width="300" alt="_302_Finance_PerformanceDesk — 业绩与归因台"><br><sub><b>_302_Finance_PerformanceDesk</b> · 业绩与归因台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_303_Ops_OEEPlant/screenshot.jpg" width="300" alt="_303_Ops_OEEPlant — OEE 与工厂经济性台"><br><sub><b>_303_Ops_OEEPlant</b> · OEE 与工厂经济性台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_304_Project_EVMControl/screenshot.jpg" width="300" alt="_304_Project_EVMControl — 挣值分析与关键路径控制台"><br><sub><b>_304_Project_EVMControl</b> · 挣值分析与关键路径控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_305_Insurance_Reserve/screenshot.jpg" width="300" alt="_305_Insurance_Reserve — 非寿险准备金台"><br><sub><b>_305_Insurance_Reserve</b> · 非寿险准备金台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_306_SaaS_Subscription/screenshot.jpg" width="300" alt="_306_SaaS_Subscription — 订阅经常性收入台"><br><sub><b>_306_SaaS_Subscription</b> · 订阅经常性收入台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_307_Logistics_Picking/screenshot.jpg" width="300" alt="_307_Logistics_Picking — 物流拣货台"><br><sub><b>_307_Logistics_Picking</b> · 物流拣货台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_308_Support_Triage/screenshot.jpg" width="300" alt="_308_Support_Triage — 客服工单分诊台"><br><sub><b>_308_Support_Triage</b> · 客服工单分诊台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_309_Maintenance_Strategy/screenshot.jpg" width="300" alt="_309_Maintenance_Strategy — 维修策略台"><br><sub><b>_309_Maintenance_Strategy</b> · 维修策略台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_310_Vision_Inspect/screenshot.jpg" width="300" alt="_310_Vision_Inspect — 视觉检测台"><br><sub><b>_310_Vision_Inspect</b> · 视觉检测台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_311_Inventory_Replenish/screenshot.jpg" width="300" alt="_311_Inventory_Replenish — 库存补货台"><br><sub><b>_311_Inventory_Replenish</b> · 库存补货台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_312_Peak_Shaving/screenshot.jpg" width="300" alt="_312_Peak_Shaving — 削峰台（纯算术）"><br><sub><b>_312_Peak_Shaving</b> · 削峰台（纯算术）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_313_Pricing_Desk/screenshot.jpg" width="300" alt="_313_Pricing_Desk — 定价台（纯算术）"><br><sub><b>_313_Pricing_Desk</b> · 定价台（纯算术）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_314_Changeover_Desk/screenshot.jpg" width="300" alt="_314_Changeover_Desk — 换型台（纯算术）"><br><sub><b>_314_Changeover_Desk</b> · 换型台（纯算术）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_315_Plant_Cash/screenshot.jpg" width="300" alt="_315_Plant_Cash — 工厂现金台（纯算术）"><br><sub><b>_315_Plant_Cash</b> · 工厂现金台（纯算术）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_316_Promise_Desk/screenshot.jpg" width="300" alt="_316_Promise_Desk — 交付承诺的代价"><br><sub><b>_316_Promise_Desk</b> · 交付承诺的代价</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_317_Order_Book/screenshot.jpg" width="300" alt="_317_Order_Book — 订单簿及其结算结果"><br><sub><b>_317_Order_Book</b> · 订单簿及其结算结果</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_318_Patch_Board/screenshot.jpg" width="300" alt="_318_Patch_Board — 二十四块地块，三种评判方式，一本账"><br><sub><b>_318_Patch_Board</b> · 二十四块地块，三种评判方式，一本账</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_319_Gradation_Tray/screenshot.jpg" width="300" alt="_319_Gradation_Tray — 三盘骨料、一台相机、一条级配曲线"><br><sub><b>_319_Gradation_Tray</b> · 三盘骨料、一台相机、一条级配曲线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_320_Rebar_Count/screenshot.jpg" width="300" alt="_320_Rebar_Count — 数桩截面中的钢筋根数（VCL）"><br><sub><b>_320_Rebar_Count</b> · 数桩截面中的钢筋根数（VCL）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_321_Fabric_Grade/screenshot.jpg" width="300" alt="_321_Fabric_Grade — 布卷评级（VCL）"><br><sub><b>_321_Fabric_Grade</b> · 布卷评级（VCL）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_322_Crack_Grade/screenshot.jpg" width="300" alt="_322_Crack_Grade — 裂缝测量（VCL）"><br><sub><b>_322_Crack_Grade</b> · 裂缝测量（VCL）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_323_Rebar_Photo/screenshot.jpg" width="300" alt="_323_Rebar_Photo — 钢材锈蚀程度评估（VCL）"><br><sub><b>_323_Rebar_Photo</b> · 钢材锈蚀程度评估（VCL）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_324_Fabric_Holes/screenshot.jpg" width="300" alt="_324_Fabric_Holes — 针织片破洞检测（VCL 场景的 LCL 移植版）"><br><sub><b>_324_Fabric_Holes</b> · 针织片破洞检测（VCL 场景的 LCL 移植版）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_325_Crack_Shape/screenshot.jpg" width="300" alt="_325_Crack_Shape — 裂缝形态揭示开裂原因（LCL 移植版）"><br><sub><b>_325_Crack_Shape</b> · 裂缝形态揭示开裂原因（LCL 移植版）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_326_Defect_Class/screenshot.jpg" width="300" alt="_326_Defect_Class — 六类布面疵点：按形状而非颜色分类（LCL）"><br><sub><b>_326_Defect_Class</b> · 六类布面疵点：按形状而非颜色分类（LCL）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_327_Corrugated/screenshot.jpg" width="300" alt="_327_Corrugated — 瓦楞楞形的压扁程度（LCL 移植版）"><br><sub><b>_327_Corrugated</b> · 瓦楞楞形的压扁程度（LCL 移植版）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_328_Rice/screenshot.jpg" width="300" alt="_328_Rice — 大米"><br><sub><b>_328_Rice</b> · 大米</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_329_Honeycomb/screenshot.jpg" width="300" alt="_329_Honeycomb — 蜂窝"><br><sub><b>_329_Honeycomb</b> · 蜂窝</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_330_Abrasive/screenshot.jpg" width="300" alt="_330_Abrasive — 磨料"><br><sub><b>_330_Abrasive</b> · 磨料</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_331_Mesh/screenshot.jpg" width="300" alt="_331_Mesh — 网孔"><br><sub><b>_331_Mesh</b> · 网孔</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_332_PartPick/screenshot.jpg" width="300" alt="_332_PartPick — 一句话完成零件选型"><br><sub><b>_332_PartPick</b> · 一句话完成零件选型</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_333_Chart_Board/screenshot.jpg" width="300" alt="_333_Chart_Board — 精简重建的图表面板"><br><sub><b>_333_Chart_Board</b> · 精简重建的图表面板</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_333_TalentFit/screenshot.jpg" width="300" alt="_333_TalentFit — 一句话生成招聘短名单"><br><sub><b>_333_TalentFit</b> · 一句话生成招聘短名单</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_334_CustomsDoc/screenshot.jpg" width="300" alt="_334_CustomsDoc — 四份贸易单证，一块一致性核对板"><br><sub><b>_334_CustomsDoc</b> · 四份贸易单证，一块一致性核对板</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_335_FreshWaste/screenshot.jpg" width="300" alt="_335_FreshWaste — 损耗来自哪里，先砍哪条线"><br><sub><b>_335_FreshWaste</b> · 损耗来自哪里，先砍哪条线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_336_MenuEng/screenshot.jpg" width="300" alt="_336_MenuEng — 十二道菜的菜单工程（独立实现，不共享 UI 单元）"><br><sub><b>_336_MenuEng</b> · 十二道菜的菜单工程（独立实现，不共享 UI 单元）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_337_DispatchSeq/screenshot.jpg" width="300" alt="_337_DispatchSeq — 配送顺序（移植自 `<demos>`\Industry_Demo\_337_DispatchSeq）"><br><sub><b>_337_DispatchSeq</b> · 配送顺序（移植自 `<demos>`\Industry_Demo\_337_DispatchSeq）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_338_LabTrend/screenshot.jpg" width="300" alt="_338_LabTrend — 检验序列与遮蔽它的区间带（移植自 `<demos>`\Industry_Demo\_338_LabTrend）"><br><sub><b>_338_LabTrend</b> · 检验序列与遮蔽它的区间带（移植自 `<demos>`\Industry_Demo\_338_LabTrend）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_339_LoadDev/screenshot.jpg" width="300" alt="_339_LoadDev — 七天负荷预测，每天五个成因，一个净值掩盖了问题的规模（移植自 `<demos>`\Industry_Demo\_339_LoadDev）"><br><sub><b>_339_LoadDev</b> · 七天负荷预测，每天五个成因，一个净值掩盖了问题的规模（移植自 `<demos>`\Industry_Demo\_339_LoadDev）</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_340_ColdChain/screenshot.jpg" width="300" alt="_340_ColdChain — 一周冷库温度：按网格读，而不是只看周均值"><br><sub><b>_340_ColdChain</b> · 一周冷库温度：按网格读，而不是只看周均值</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_341_QueueStaff/screenshot.jpg" width="300" alt="_341_QueueStaff — 呼叫中心排班：一个下午时段决定整张排班表"><br><sub><b>_341_QueueStaff</b> · 呼叫中心排班：一个下午时段决定整张排班表</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_342_DowntimePareto/screenshot.jpg" width="300" alt="_342_DowntimePareto — 一个月停机事件的帕累托图：横着读"><br><sub><b>_342_DowntimePareto</b> · 一个月停机事件的帕累托图：横着读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_343_CutNest/screenshot.jpg" width="300" alt="_343_CutNest — 服装裁片排料"><br><sub><b>_343_CutNest</b> · 服装裁片排料</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_344_PumpDuty/screenshot.jpg" width="300" alt="_344_PumpDuty — 泵工况点与结垢系统"><br><sub><b>_344_PumpDuty</b> · 泵工况点与结垢系统</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_345_Yield/screenshot.jpg" width="300" alt="_345_Yield — 良率级联"><br><sub><b>_345_Yield</b> · 良率级联</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_346_Pill/screenshot.jpg" width="300" alt="_346_Pill — 数相互粘连的药片"><br><sub><b>_346_Pill</b> · 数相互粘连的药片</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_347_Apple/screenshot.jpg" width="300" alt="_347_Apple — 白色输送带上的苹果：按颜色和面积分级"><br><sub><b>_347_Apple</b> · 白色输送带上的苹果：按颜色和面积分级</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_348_Doc/screenshot.jpg" width="300" alt="_348_Doc — 放歪的片材，以及把它摆正的行投影"><br><sub><b>_348_Doc</b> · 放歪的片材，以及把它摆正的行投影</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_349_Honey/screenshot.jpg" width="300" alt="_349_Honey — 蜂窝纸芯：在真实照片上测量"><br><sub><b>_349_Honey</b> · 蜂窝纸芯：在真实照片上测量</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_350_Rope/screenshot.jpg" width="300" alt="_350_Rope — 钢丝绳捻角：从照片上测量"><br><sub><b>_350_Rope</b> · 钢丝绳捻角：从照片上测量</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_351_Tile/screenshot.jpg" width="300" alt="_351_Tile — 瓷砖墙：缝隙占比与透视强度"><br><sub><b>_351_Tile</b> · 瓷砖墙：缝隙占比与透视强度</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_352_Steel/screenshot.jpg" width="300" alt="_352_Steel — 一个痛点，三条路线"><br><sub><b>_352_Steel</b> · 一个痛点，三条路线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_353_Mesh/screenshot.jpg" width="300" alt="_353_Mesh — 一个痛点，三条路线，同窗对比"><br><sub><b>_353_Mesh</b> · 一个痛点，三条路线，同窗对比</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_354_Crack/screenshot.jpg" width="300" alt="_354_Crack — 一个痛点，三条路线，同窗对比"><br><sub><b>_354_Crack</b> · 一个痛点，三条路线，同窗对比</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_356_Halftone/screenshot.jpg" width="300" alt="_356_Halftone — 印刷网点扩大：五条路线、一条色带"><br><sub><b>_356_Halftone</b> · 印刷网点扩大：五条路线、一条色带</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_357_Flash/screenshot.jpg" width="300" alt="_357_Flash — 注塑件飞边宽度：五条路线、六个区域"><br><sub><b>_357_Flash</b> · 注塑件飞边宽度：五条路线、六个区域</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_358_Coating/screenshot.jpg" width="300" alt="_358_Coating — 锂电极膜宽方向的涂布量：五条路线"><br><sub><b>_358_Coating</b> · 锂电极膜宽方向的涂布量：五条路线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_359_Recsys/screenshot.jpg" width="300" alt="_359_Recsys — 内容信息流推荐排序器：五条路线"><br><sub><b>_359_Recsys</b> · 内容信息流推荐排序器：五条路线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_360_Wind/screenshot.jpg" width="300" alt="_360_Wind — 风力发电机功率曲线：五条路线"><br><sub><b>_360_Wind</b> · 风力发电机功率曲线：五条路线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_361_Dga/screenshot.jpg" width="300" alt="_361_Dga — 油中溶解气体分析：五条路线，一个已知真值"><br><sub><b>_361_Dga</b> · 油中溶解气体分析：五条路线，一个已知真值</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_362_Wwt/screenshot.jpg" width="300" alt="_362_Wwt — 污水厂氨氮预测：五条路线，提前四小时"><br><sub><b>_362_Wwt</b> · 污水厂氨氮预测：五条路线，提前四小时</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_363_Pue/screenshot.jpg" width="300" alt="_363_Pue — 数据中心冷冻水设定值：五种策略，一整年"><br><sub><b>_363_Pue</b> · 数据中心冷冻水设定值：五种策略，一整年</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_364_Dye/screenshot.jpg" width="300" alt="_364_Dye — 印染车间配方：五种求法，一台色差仪"><br><sub><b>_364_Dye</b> · 印染车间配方：五种求法，一台色差仪</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_365_Dma/screenshot.jpg" width="300" alt="_365_Dma — 三十个独立计量分区、九十夜数据、五种判断要不要派人开挖的方法"><br><sub><b>_365_Dma</b> · 三十个独立计量分区、九十夜数据、五种判断要不要派人开挖的方法</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_366_Coat/screenshot.jpg" width="300" alt="_366_Coat — 锂电极箔涂布线：1200 米、30 条道、一台架在模头下游六十米处的面密度仪，以及一个靠停机才能回答、代价三千元的问题"><br><sub><b>_366_Coat</b> · 锂电极箔涂布线：1200 米、30 条道、一台架在模头下游六十米处的面密度仪，以及一个靠停机才能回答、代价三千元的问题</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_367_Cold/screenshot.jpg" width="300" alt="_367_Cold — 八个药柜、九十天、每半小时一个温度读数，以及药剂师唯一真正关心的问题：这批药还能不能发出？"><br><sub><b>_367_Cold</b> · 八个药柜、九十天、每半小时一个温度读数，以及药剂师唯一真正关心的问题：这批药还能不能发出？</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_368_Ticket/screenshot.jpg" width="300" alt="_368_Ticket — 六百条服务台工单、四类故障，以及钱"><br><sub><b>_368_Ticket</b> · 六百条服务台工单、四类故障，以及钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_369_Shelf/screenshot.jpg" width="300" alt="_369_Shelf — 四个货架四十个陈列面、三十天、每分钟一帧画面"><br><sub><b>_369_Shelf</b> · 四个货架四十个陈列面、三十天、每分钟一帧画面</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_370_RealShelf/screenshot.jpg" width="300" alt="_370_RealShelf — 从照片读懂货架"><br><sub><b>_370_RealShelf</b> · 从照片读懂货架</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_371_Parking/screenshot.jpg" width="300" alt="_371_Parking — 一座停车场、120 个车位、三十天、五种售卖方式"><br><sub><b>_371_Parking</b> · 一座停车场、120 个车位、三十天、五种售卖方式</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_372_Rebar/screenshot.jpg" width="300" alt="_372_Rebar — 钢筋加工店接到 200 份下料单，原料全部是 12 米定尺钢筋"><br><sub><b>_372_Rebar</b> · 钢筋加工店接到 200 份下料单，原料全部是 12 米定尺钢筋</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_373_Crop/screenshot.jpg" width="300" alt="_373_Crop — 240 块麦田、一个三十天的季节、五种决定何时浇水与何时追肥的方法"><br><sub><b>_373_Crop</b> · 240 块麦田、一个三十天的季节、五种决定何时浇水与何时追肥的方法</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_374_Container/screenshot.jpg" width="300" alt="_374_Container — 算术"><br><sub><b>_374_Container</b> · 算术</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_375_Pothole/screenshot.jpg" width="300" alt="_375_Pothole — 算术"><br><sub><b>_375_Pothole</b> · 算术</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_376_Net/screenshot.jpg" width="300" alt="_376_Net — 算术"><br><sub><b>_376_Net</b> · 算术</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_377_Mold/screenshot.jpg" width="300" alt="_377_Mold — 窗口"><br><sub><b>_377_Mold</b> · 窗口</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_379_Bare/screenshot.jpg" width="300" alt="_379_Bare — 裸坡照片检测控制台"><br><sub><b>_379_Bare</b> · 裸坡照片检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_380_Peel/screenshot.jpg" width="300" alt="_380_Peel — 剥落混凝土面检测控制台"><br><sub><b>_380_Peel</b> · 剥落混凝土面检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_381_Cure/screenshot.jpg" width="300" alt="_381_Cure — 混凝土养护检测控制台"><br><sub><b>_381_Cure</b> · 混凝土养护检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_382_Weed/screenshot.jpg" width="300" alt="_382_Weed — 绿化地杂草侵入检测控制台"><br><sub><b>_382_Weed</b> · 绿化地杂草侵入检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_383_Mud/screenshot.jpg" width="300" alt="_383_Mud — 运输道路泥浆检测控制台"><br><sub><b>_383_Mud</b> · 运输道路泥浆检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_384_Honey/screenshot.jpg" width="300" alt="_384_Honey — 混凝土蜂窝麻面检测控制台"><br><sub><b>_384_Honey</b> · 混凝土蜂窝麻面检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_385_Pond/screenshot.jpg" width="300" alt="_385_Pond — 停机坪积水检测控制台"><br><sub><b>_385_Pond</b> · 停机坪积水检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_386_Oil/screenshot.jpg" width="300" alt="_386_Oil — 车间地面油污检测控制台"><br><sub><b>_386_Oil</b> · 车间地面油污检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_387_Streak/screenshot.jpg" width="300" alt="_387_Streak — 立面水渍流痕检测控制台"><br><sub><b>_387_Streak</b> · 立面水渍流痕检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_388_Board/screenshot.jpg" width="300" alt="_388_Board — 黑板面字迹缺陷检测控制台"><br><sub><b>_388_Board</b> · 黑板面字迹缺陷检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_389_Rug/screenshot.jpg" width="300" alt="_389_Rug — 地毯面渗入污渍检测控制台"><br><sub><b>_389_Rug</b> · 地毯面渗入污渍检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_390_Kitchen/screenshot.jpg" width="300" alt="_390_Kitchen — 商用灶台积油检测控制台"><br><sub><b>_390_Kitchen</b> · 商用灶台积油检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_391_Doodle/screenshot.jpg" width="300" alt="_391_Doodle — 墙板涂鸦覆盖检测控制台"><br><sub><b>_391_Doodle</b> · 墙板涂鸦覆盖检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_392_White/screenshot.jpg" width="300" alt="_392_White — 白板残留笔迹检测控制台"><br><sub><b>_392_White</b> · 白板残留笔迹检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_393_LlmPlan/screenshot.jpg" width="300" alt="_393_LlmPlan — 班次控制台：外层界面重建为真正的 VCL 窗体"><br><sub><b>_393_LlmPlan</b> · 班次控制台：外层界面重建为真正的 VCL 窗体</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_393_Lumber/screenshot.jpg" width="300" alt="_393_Lumber — 锯材缺陷检测控制台"><br><sub><b>_393_Lumber</b> · 锯材缺陷检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_393_new_llmplan/screenshot.jpg" width="300" alt="_393_new_llmplan — 393 新版 LLM 规划：依据留存版本重建"><br><sub><b>_393_new_llmplan</b> · 393 新版 LLM 规划：依据留存版本重建</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_394_Algae/screenshot.jpg" width="300" alt="_394_Algae — 水库岸线藻华检测控制台"><br><sub><b>_394_Algae</b> · 水库岸线藻华检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_395_Leaf/screenshot.jpg" width="300" alt="_395_Leaf — 烟叶叶斑检测控制台"><br><sub><b>_395_Leaf</b> · 烟叶叶斑检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_396_MudCoat/screenshot.jpg" width="300" alt="_396_MudCoat — 泥浆涂层"><br><sub><b>_396_MudCoat</b> · 泥浆涂层</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_397_Cloth/screenshot.jpg" width="300" alt="_397_Cloth — 机织物起毛起球检测控制台"><br><sub><b>_397_Cloth</b> · 机织物起毛起球检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_398_Turf/screenshot.jpg" width="300" alt="_398_Turf — 草坪干斑检测控制台"><br><sub><b>_398_Turf</b> · 草坪干斑检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_399_Litter/screenshot.jpg" width="300" alt="_399_Litter — 铺装步道落叶检测控制台"><br><sub><b>_399_Litter</b> · 铺装步道落叶检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_400_Ceil/screenshot.jpg" width="300" alt="_400_Ceil — 吊顶潮渍检测控制台"><br><sub><b>_400_Ceil</b> · 吊顶潮渍检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_401_Snow/screenshot.jpg" width="300" alt="_401_Snow — 厂区道路积雪检测控制台"><br><sub><b>_401_Snow</b> · 厂区道路积雪检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_402_Foxing/screenshot.jpg" width="300" alt="_402_Foxing — 装订纸页霉斑（褐色斑点）检测控制台"><br><sub><b>_402_Foxing</b> · 装订纸页霉斑（褐色斑点）检测控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_403_StockGuard/screenshot.jpg" width="300" alt="_403_StockGuard — 备件该备多少"><br><sub><b>_403_StockGuard</b> · 备件该备多少</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_404_ShiftPlan/screenshot.jpg" width="300" alt="_404_ShiftPlan — 每个班次需要多少人"><br><sub><b>_404_ShiftPlan</b> · 每个班次需要多少人</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_405_ProcureTco/screenshot.jpg" width="300" alt="_405_ProcureTco — 同一零件、三份报价，钱花在哪里"><br><sub><b>_405_ProcureTco</b> · 同一零件、三份报价，钱花在哪里</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_406_ReturnLoss/screenshot.jpg" width="300" alt="_406_ReturnLoss — 退货消耗多少毛利，又来自哪里"><br><sub><b>_406_ReturnLoss</b> · 退货消耗多少毛利，又来自哪里</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_407_PickRoute/screenshot.jpg" width="300" alt="_407_PickRoute — 一次拣货行走到底花掉多少米和多少秒"><br><sub><b>_407_PickRoute</b> · 一次拣货行走到底花掉多少米和多少秒</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_408_EnergySplit/screenshot.jpg" width="300" alt="_408_EnergySplit — 共用楼宇里到底谁在为电费买单"><br><sub><b>_408_EnergySplit</b> · 共用楼宇里到底谁在为电费买单</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_409_ReceivableDun/screenshot.jpg" width="300" alt="_409_ReceivableDun — 先催哪一笔逾期账款"><br><sub><b>_409_ReceivableDun</b> · 先催哪一笔逾期账款</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_410_MoldChange/screenshot.jpg" width="300" alt="_410_MoldChange — 一台压机、八个任务、三种排产方式"><br><sub><b>_410_MoldChange</b> · 一台压机、八个任务、三种排产方式</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_411_TruckLoad/screenshot.jpg" width="300" alt="_411_TruckLoad — 一辆 17.5 米挂车、八条线路，以及怎么算都对不上的账单"><br><sub><b>_411_TruckLoad</b> · 一辆 17.5 米挂车、八条线路，以及怎么算都对不上的账单</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_412_AqlSample/screenshot.jpg" width="300" alt="_412_AqlSample — 同一批货：正常检验放行，加严检验拒收"><br><sub><b>_412_AqlSample</b> · 同一批货：正常检验放行，加严检验拒收</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_413_FreshReplenish/screenshot.jpg" width="300" alt="_413_FreshReplenish — 叶菜不是订多了，是保质期太短"><br><sub><b>_413_FreshReplenish</b> · 叶菜不是订多了，是保质期太短</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_414_SupplyChase/screenshot.jpg" width="300" alt="_414_SupplyChase — 晚三天不算事，晚十七天停产线"><br><sub><b>_414_SupplyChase</b> · 晚三天不算事，晚十七天停产线</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_415_PeakDemand/screenshot.jpg" width="300" alt="_415_PeakDemand — 申报 2600 千瓦，实拉 3345 千瓦，超出部分加倍计费"><br><sub><b>_415_PeakDemand</b> · 申报 2600 千瓦，实拉 3345 千瓦，超出部分加倍计费</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_416_SlotAssign/screenshot.jpg" width="300" alt="_416_SlotAssign — 螺栓与桥架共用一条通道，每天来回多走四百米"><br><sub><b>_416_SlotAssign</b> · 螺栓与桥架共用一条通道，每天来回多走四百米</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_417_PromoMix/screenshot.jpg" width="300" alt="_417_PromoMix — 亏的不是销量，是毛利"><br><sub><b>_417_PromoMix</b> · 亏的不是销量，是毛利</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_418_ClaimRoute/screenshot.jpg" width="300" alt="_418_ClaimRoute — 最近的剐蹭车与即将超时的冒烟车，不可能同时优先处理"><br><sub><b>_418_ClaimRoute</b> · 最近的剐蹭车与即将超时的冒烟车，不可能同时优先处理</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_419_NoShowSeat/screenshot.jpg" width="300" alt="_419_NoShowSeat — 号源全部放出，诊椅仍会空着"><br><sub><b>_419_NoShowSeat</b> · 号源全部放出，诊椅仍会空着</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_420_HotelYield/screenshot.jpg" width="300" alt="_420_HotelYield — 大床房超售五间，无障碍房却空着"><br><sub><b>_420_HotelYield</b> · 大床房超售五间，无障碍房却空着</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_421_FabricInspect/screenshot.jpg" width="300" alt="_421_FabricInspect — 二十四块布样切成 864 个视场"><br><sub><b>_421_FabricInspect</b> · 二十四块布样切成 864 个视场</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_422_SteelRust/screenshot.jpg" width="300" alt="_422_SteelRust — 二十五个锈蚀钢样切成 900 个视场"><br><sub><b>_422_SteelRust</b> · 二十五个锈蚀钢样切成 900 个视场</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_423_PlatePit/screenshot.jpg" width="300" alt="_423_PlatePit — 二十五个钢样切成 900 个视场，在亮点通道上评级"><br><sub><b>_423_PlatePit</b> · 二十五个钢样切成 900 个视场，在亮点通道上评级</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_424_Ballast/screenshot.jpg" width="300" alt="_424_Ballast — 道床检测：六张现场照片切成三十个检测带，同一组检测带跑三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_424_Ballast</b> · 道床检测：六张现场照片切成三十个检测带，同一组检测带跑三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_425_Tread/screenshot.jpg" width="300" alt="_425_Tread — 轮胎胎面检测：六张真实胎面照片（新胎、块状花纹、深度尺、轻微磨损、老化裂纹、接近磨平）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_425_Tread</b> · 轮胎胎面检测：六张真实胎面照片（新胎、块状花纹、深度尺、轻微磨损、老化裂纹、接近磨平）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_426_Marking/screenshot.jpg" width="300" alt="_426_Marking — 道路标线检测：六张真实路面标线照片（新漆、洁净标线、雨后、街道标线、褪色黄线、缺失标线）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_426_Marking</b> · 道路标线检测：六张真实路面标线照片（新漆、洁净标线、雨后、街道标线、褪色黄线、缺失标线）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_427_Blade/screenshot.jpg" width="300" alt="_427_Blade — 涡轮叶片检测：六张真实叶片照片（新叶片、轻微侵蚀、边缘缺口、涂层剥落、积灰、严重侵蚀）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_427_Blade</b> · 涡轮叶片检测：六张真实叶片照片（新叶片、轻微侵蚀、边缘缺口、涂层剥落、积灰、严重侵蚀）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_428_Blade/screenshot.jpg" width="300" alt="_428_Blade — 叶片剩余寿命控制台"><br><sub><b>_428_Blade</b> · 叶片剩余寿命控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_428_Rubber/screenshot.jpg" width="300" alt="_428_Rubber — 模压橡胶件检测：六张真实零件照片（新表面、轻微龟裂、老化硬化、油污、划伤、分层）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_428_Rubber</b> · 模压橡胶件检测：六张真实零件照片（新表面、轻微龟裂、老化硬化、油污、划伤、分层）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_429_GrainMold/screenshot.jpg" width="300" alt="_429_GrainMold — 粮仓表面检测：六张真实粮面照片（新粮、轻微霉点、结块、虫害、热变色斑块、重度霉变）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_429_GrainMold</b> · 粮仓表面检测：六张真实粮面照片（新粮、轻微霉点、结块、虫害、热变色斑块、重度霉变）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_430_FinDust/screenshot.jpg" width="300" alt="_430_FinDust — 冷凝器翅片检测：六张真实翅片组照片（洁净翅片、轻度积灰、中度积灰、柳絮堵塞、油污、严重结垢）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_430_FinDust</b> · 冷凝器翅片检测：六张真实翅片组照片（洁净翅片、轻度积灰、中度积灰、柳絮堵塞、油污、严重结垢）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_431_Efflor/screenshot.jpg" width="300" alt="_431_Efflor — 砌体泛碱检测：六张真实墙面照片（新墙、轻度泛白、白色霜层、起泡、粉化、重度盐析）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱"><br><sub><b>_431_Efflor</b> · 砌体泛碱检测：六张真实墙面照片（新墙、轻度泛白、白色霜层、起泡、粉化、重度盐析）切成三十个检测带，三条评级路线，一本台账把每个检测带折算成钱</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_432_Fefo/screenshot.jpg" width="300" alt="_432_Fefo — 药品批次效期控制台"><br><sub><b>_432_Fefo</b> · 药品批次效期控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_433_WipPace/screenshot.jpg" width="300" alt="_433_WipPace — 在制品节拍控制台"><br><sub><b>_433_WipPace</b> · 在制品节拍控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_434_YardShuffle/screenshot.jpg" width="300" alt="_434_YardShuffle — 堆场翻箱控制台"><br><sub><b>_434_YardShuffle</b> · 堆场翻箱控制台</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_435_SheetScratch/screenshot.jpg" width="300" alt="_435_SheetScratch — 十张板材照片切成 360 个视场，按三条四分点评级路线判读"><br><sub><b>_435_SheetScratch</b> · 十张板材照片切成 360 个视场，按三条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_436_LeatherHide/screenshot.jpg" width="300" alt="_436_LeatherHide — 十张皮革照片切成 360 个视场，按三条四分点评级路线判读"><br><sub><b>_436_LeatherHide</b> · 十张皮革照片切成 360 个视场，按三条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_437_WoodKnot/screenshot.jpg" width="300" alt="_437_WoodKnot — 十二块木材与胶合板切成 432 个视场，按三条四分点评级路线判读"><br><sub><b>_437_WoodKnot</b> · 十二块木材与胶合板切成 432 个视场，按三条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_438_TileGlaze/screenshot.jpg" width="300" alt="_438_TileGlaze — 九块釉面砖面切成 324 个视场，按三条四分点评级路线判读"><br><sub><b>_438_TileGlaze</b> · 九块釉面砖面切成 324 个视场，按三条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_439_MarbleSlab/screenshot.jpg" width="300" alt="_439_MarbleSlab — 六块大理石板切成 216 个视场，按三条四分点评级路线判读"><br><sub><b>_439_MarbleSlab</b> · 六块大理石板切成 216 个视场，按三条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_440_DenimWeave/screenshot.jpg" width="300" alt="_440_DenimWeave — 十一段牛仔布切成 396 个视场，按八条四分点评级路线判读"><br><sub><b>_440_DenimWeave</b> · 十一段牛仔布切成 396 个视场，按八条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_441_Concrete/screenshot.jpg" width="300" alt="_441_Concrete — 九块预制板切成 324 个视场，按七条四分点评级路线判读"><br><sub><b>_441_Concrete</b> · 九块预制板切成 324 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_442_BrushedSteel/screenshot.jpg" width="300" alt="_442_BrushedSteel — 六块拉丝板切成 216 个视场，按八条四分点评级路线判读"><br><sub><b>_442_BrushedSteel</b> · 六块拉丝板切成 216 个视场，按八条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_443_SolarCell/screenshot.jpg" width="300" alt="_443_SolarCell — 八片太阳能电池切成 288 个视场，按七条四分点评级路线判读"><br><sub><b>_443_SolarCell</b> · 八片太阳能电池切成 288 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_444_WeldBead/screenshot.jpg" width="300" alt="_444_WeldBead — 六道焊缝切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_444_WeldBead</b> · 六道焊缝切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_445_TileGlaze/screenshot.jpg" width="300" alt="_445_TileGlaze — 六块釉面砖面切成 216 个视场，按八条四分点评级路线判读"><br><sub><b>_445_TileGlaze</b> · 六块釉面砖面切成 216 个视场，按八条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_446_MarbleSlab/screenshot.jpg" width="300" alt="_446_MarbleSlab — 六块大理石板切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_446_MarbleSlab</b> · 六块大理石板切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_447_LeatherHide/screenshot.jpg" width="300" alt="_447_LeatherHide — 六张皮革切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_447_LeatherHide</b> · 六张皮革切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_448_WoodKnot/screenshot.jpg" width="300" alt="_448_WoodKnot — 六块木板切成 216 个视场，按八条四分点评级路线判读"><br><sub><b>_448_WoodKnot</b> · 六块木板切成 216 个视场，按八条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_449_Tread/screenshot.jpg" width="300" alt="_449_Tread — 六条轮胎胎面切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_449_Tread</b> · 六条轮胎胎面切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_450_PaintOrange/screenshot.jpg" width="300" alt="_450_PaintOrange — 八块车漆样板切成 288 个视场，按八条四分点评级路线判读"><br><sub><b>_450_PaintOrange</b> · 八块车漆样板切成 288 个视场，按八条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_451_Corrugated/screenshot.jpg" width="300" alt="_451_Corrugated — 六块瓦楞板切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_451_Corrugated</b> · 六块瓦楞板切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_452_BladeErosion/screenshot.jpg" width="300" alt="_452_BladeErosion — 六个叶片段切成 216 个视场，按八条四分点评级路线判读"><br><sub><b>_452_BladeErosion</b> · 六个叶片段切成 216 个视场，按八条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_453_RunwayRubber/screenshot.jpg" width="300" alt="_453_RunwayRubber — 六段跑道切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_453_RunwayRubber</b> · 六段跑道切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_454_RugStain/screenshot.jpg" width="300" alt="_454_RugStain — 六块地毯面切成 216 个视场，按七条四分点评级路线判读"><br><sub><b>_454_RugStain</b> · 六块地毯面切成 216 个视场，按七条四分点评级路线判读</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_460_WeaveEnd/screenshot.jpg" width="300" alt="_460_WeaveEnd — 窗口窗体：布局在 _460_WeaveForm.lfm 中定义，本单元负责绘制两张卡片"><br><sub><b>_460_WeaveEnd</b> · 窗口窗体：布局在 _460_WeaveForm.lfm 中定义，本单元负责绘制两张卡片</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_461_RollMark/screenshot.jpg" width="300" alt="_461_RollMark — 是哪根导辊在膜面上印下了痕迹"><br><sub><b>_461_RollMark</b> · 是哪根导辊在膜面上印下了痕迹</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_462_GearContact/screenshot.jpg" width="300" alt="_462_GearContact — 窗口窗体：布局在 _462_GearForm.lfm 中定义，本单元负责绘制两张卡片"><br><sub><b>_462_GearContact</b> · 窗口窗体：布局在 _462_GearForm.lfm 中定义，本单元负责绘制两张卡片</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_463_FabricDefect/screenshot.jpg" width="300" alt="_463_FabricDefect — 布面疵点：五十个行业名称、八个物理量、一张照片、六页"><br><sub><b>_463_FabricDefect</b> · 布面疵点：五十个行业名称、八个物理量、一张照片、六页</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_464_LineRate/screenshot.jpg" width="300" alt="_464_LineRate — 验布线每个像素的成本，以及这台机器能跟得上什么速度"><br><sub><b>_464_LineRate</b> · 验布线每个像素的成本，以及这台机器能跟得上什么速度</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_465_Fast/screenshot.jpg" width="300" alt="_465_Fast — 两级布面检测：先用低成本全幅发现，再只在发现框内执行 464 的九阶段测量"><br><sub><b>_465_Fast</b> · 两级布面检测：先用低成本全幅发现，再只在发现框内执行 464 的九阶段测量</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_469_PrintRegister/screenshot.jpg" width="300" alt="_469_PrintRegister — 四色胶印套准"><br><sub><b>_469_PrintRegister</b> · 四色胶印套准</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_470_CableSag/screenshot.jpg" width="300" alt="_470_CableSag — 架空线路弧垂与净空"><br><sub><b>_470_CableSag</b> · 架空线路弧垂与净空</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_471_TorqueAudit/screenshot.jpg" width="300" alt="_471_TorqueAudit — 一颗螺栓，三条判据"><br><sub><b>_471_TorqueAudit</b> · 一颗螺栓，三条判据</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_472_Pinhole/screenshot.jpg" width="300" alt="_472_Pinhole — 背光下的铝箔针孔"><br><sub><b>_472_Pinhole</b> · 背光下的铝箔针孔</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_473_SolderAOI/screenshot.jpg" width="300" alt="_473_SolderAOI — SMT 焊点 AOI：一块 96 个焊盘的电路板、八处植入缺陷，以及区分虚焊与良好焊点的四个测量量"><br><sub><b>_473_SolderAOI</b> · SMT 焊点 AOI：一块 96 个焊盘的电路板、八处植入缺陷，以及区分虚焊与良好焊点的四个测量量</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_474_ToolWear/screenshot.jpg" width="300" alt="_474_ToolWear — 车刀片后刀面磨损：按刀具室的方式测量"><br><sub><b>_474_ToolWear</b> · 车刀片后刀面磨损：按刀具室的方式测量</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_475_SteelGrade/screenshot.jpg" width="300" alt="_475_SteelGrade — 冷轧带钢：一套按判定树而非阈值做的表面检测"><br><sub><b>_475_SteelGrade</b> · 冷轧带钢：一套按判定树而非阈值做的表面检测</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_476_VialInspect/screenshot.jpg" width="300" alt="_476_VialInspect — 安瓿瓶灯检机：按其真实判定树绘制"><br><sub><b>_476_VialInspect</b> · 安瓿瓶灯检机：按其真实判定树绘制</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_477_PthInspect/screenshot.jpg" width="300" alt="_477_PthInspect — 镀通孔（PTH）检测，按线路板厂实际争论的方式来：一块板、六个孔、每孔四个视角，难点不在阈值，而在把四个视角重新对回同一个孔"><br><sub><b>_477_PthInspect</b> · 镀通孔（PTH）检测，按线路板厂实际争论的方式来：一块板、六个孔、每孔四个视角，难点不在阈值，而在把四个视角重新对回同一个孔</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_478_XrayCast/screenshot.jpg" width="300" alt="_478_XrayCast — 铸件射线探伤，按铸造厂实际争论的方式来：一张底片、壁厚有三种不同厚度、一处缺陷看不见并不是算法差，而是对比度低于底片噪声"><br><sub><b>_478_XrayCast</b> · 铸件射线探伤，按铸造厂实际争论的方式来：一张底片、壁厚有三种不同厚度、一处缺陷看不见并不是算法差，而是对比度低于底片噪声</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_479_ScratchDig/screenshot.jpg" width="300" alt="_479_ScratchDig — 双暗场灯下的镀膜镜片，按规格书实际的评定方式分级：划痕号与麻点号、通光孔径与边缘两套不同限值，以及按区域计的总长预算"><br><sub><b>_479_ScratchDig</b> · 双暗场灯下的镀膜镜片，按规格书实际的评定方式分级：划痕号与麻点号、通光孔径与边缘两套不同限值，以及按区域计的总长预算</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_480_CoatShift/screenshot.jpg" width="300" alt="_480_CoatShift — 同一镜片镀膜前后各拍一次，问题不是“它是什么等级”，而是“它还是同一个零件吗”"><br><sub><b>_480_CoatShift</b> · 同一镜片镀膜前后各拍一次，问题不是“它是什么等级”，而是“它还是同一个零件吗”</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_481_BatchDrift/screenshot.jpg" width="300" alt="_481_BatchDrift — 看批，不看件"><br><sub><b>_481_BatchDrift</b> · 看批，不看件</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_482_StationAgree/screenshot.jpg" width="300" alt="_482_StationAgree — 两个工位、同一批货，一个人人心里想却不肯明说的问题"><br><sub><b>_482_StationAgree</b> · 两个工位、同一批货，一个人人心里想却不肯明说的问题</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_483_ArchivePick/screenshot.jpg" width="300" alt="_483_ArchivePick — 一个零件、三个数值，记录里只留下其中一个"><br><sub><b>_483_ArchivePick</b> · 一个零件、三个数值，记录里只留下其中一个</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_484_NullPass/screenshot.jpg" width="300" alt="_484_NullPass — 有五个零件从未测量，记录却说它们合格"><br><sub><b>_484_NullPass</b> · 有五个零件从未测量，记录却说它们合格</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_485_Tamper/screenshot.jpg" width="300" alt="_485_Tamper — 操作员对每件都做调整，工序反而越来越差"><br><sub><b>_485_Tamper</b> · 操作员对每件都做调整，工序反而越来越差</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_486_Recheck/screenshot.jpg" width="300" alt="_486_Recheck — 零件检验、被判退、再检验，然后照样出货"><br><sub><b>_486_Recheck</b> · 零件检验、被判退、再检验，然后照样出货</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_487_CpkGap/screenshot.jpg" width="300" alt="_487_CpkGap — 报告写着 Cpk 1.67，客户却把零件退了回来"><br><sub><b>_487_CpkGap</b> · 报告写着 Cpk 1.67，客户却把零件退了回来</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_488_Window/screenshot.jpg" width="300" alt="_488_Window — 同样的 2400 件产品、两张抽样表、两个过程能力数值"><br><sub><b>_488_Window</b> · 同样的 2400 件产品、两张抽样表、两个过程能力数值</sub></p>
<p><img src="demo/Lazarus/Industry_Demo/_489_TolStack/screenshot.jpg" width="300" alt="_489_TolStack — 三个零件各自都合格，装到一起却装不下"><br><sub><b>_489_TolStack</b> · 三个零件各自都合格，装到一起却装不下</sub></p>

---

## 授权与法律风险自评清单

> 本清单为工程自评，不构成法律意见，也不构成权利无瑕疵担保；使用或分发前请阅读根 `LICENSE`、`THIRD_PARTY_NOTICES.md` 与 `LICENSES/`。

- **根许可**：GPL-3.0（见根目录 `LICENSE`）；第三方组件保留其原许可，已尽量登记在 `THIRD_PARTY_NOTICES.md` 与 `LICENSES/`。
- **源码再分发**：保留根 `LICENSE`、版权声明、源文件头归属与第三方许可提示；修改第三方文件须保留原声明并注明修改。
- **二进制与模型分发**：随包附带本仓库的许可与第三方声明；若 Release 附件包含第三方库/模型，按上游要求附带其许可全文与归属。
- **商业/闭源分发**：GPL 代码及其衍生作品不得改为闭源专有许可；须按 GPL 提供对应源码并保留归属。第三方组件须逐项核对兼容性；未完成的以替换或取得授权为准。
- **专利与标准**：如涉及编解码、算法、模型或行业标准，仓库许可不授予专利许可，商业分发前自行做 FTO/专利评估。
- **无担保**：软件按“现状”提供，不附带适销性、特定用途适用性或不侵权担保，使用风险自担。
- **结论**：如不能接受上述任一残余风险，请先替换相关组件、取得授权或停止使用/分发。

## 关于作者

**老张（QQ: 600585）** — 独立开发者（PassByYou888），长期维护 Z 系开源项目。项目与反馈：<https://github.com/PassByYou888>。
