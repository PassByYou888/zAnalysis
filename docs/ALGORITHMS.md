# zAnalysis 算法与解决方案全景清单

> 适用版本：2026-12-20 重建版（v2.0.0）。
> 统计口径：本清单逐个单元扫描 `Source/` 得到，单元数量、类型名与 API 名称均与仓库源码一致；与旧版知识库中按早期目录统计的数字如有出入，以本清单与当前源码为准。
> 阅读方法：第 1 章看全景，第 2–8 章看通用算法底座，第 9–11 章看 CVTools / Chart / 渲染引擎三大专业体系，第 12–13 章看行业解决方案与领域模型，第 14 章看可运行示例。

---

## 1. 全景：六层体系

| 层 | 目录 | 规模 | 解决什么问题 |
|---|---|---:|---|
| 核心底座 | `Source/`（57 单元 + 48 inc + 21 篇单元文档） | 131 个顶层文件 | 字符串、内存流、容器、表达式、JSON/DFE、几何、运动、压缩、加密、线程调度 |
| 数值与统计学习 | `Source/Learn/`（142 单元 + 45 inc） | 187 个文件 | 线性代数、概率分布与假设检验、拟合与插值、回归/分类/聚类、优化器、时间序列、运筹模型 |
| 行业解决方案 | `Source/Learn/Z.Industry.*` + 8 个领域单元 | 79 + 8 个单元 | 机器视觉质检、纺织/造纸/包装/钢铁/建材、能源、制造、仓储物流、零售、客服、金融、信用等“像素/文本进，金额/决策出” |
| 计算机视觉 | `Source/Render/Z.MemoryRaster.CVTOOL.*` | 60 个单元 | 图像处理、特征、几何、标定、分割、光流、模板匹配、条码/二维码、图像增强 |
| 图表体系 | `Source/Render/Z.DrawEngine.Chart.*` | 32 个单元，85 个系列类 | 2D 统计图、层级/关系图、3D 柱体/圆盘/曲面/散点、图表配方、仪表板与 ScriptBoard |
| Z 轴渲染引擎 | `Source/Render/` 其余部分 | 396 个文件（顶层 354 + 子目录 42） | 光栅 `Z.MemoryRaster`、AGG 矢量光栅化、PNG/JPEG/JPEG-LS/WEBP/Motion 编解码、形态学、字体、DrawEngine UI、3D 场景、FMX/VCL/LCL-OpenGL 平台接口 |

全仓库为纯 Pascal，无第三方依赖，Delphi 与 FPC（Lazarus）双编译器、跨平台、可并行。

---

## 2. 核心底座（`Source/`）

### 2.1 字符串、容器与内存

| 单元 | 能力 |
|---|---|
| `Z.Core` | 运行时基础设施：内存池、对象生命周期、哈希、线程/任务、平台抽象（127 KB 的使用文档见 `Z.Core.md`） |
| `Z.PascalStrings` / `Z.UPascalStrings` / `Z.UnicodeMixedLib` | Ansi/Unicode 字符串、编码转换、混合编码处理 |
| `Z.MemoryStream` / `Z.FragmentBuffer` | 内存流、分片缓冲与零拷贝拼接 |
| `Z.ListEngine` / `Z.HashList.Templet` / `Z.Matched.Templet` / `Z.Line2D.Templet` / `Z.HashHours.Templet` / `Z.HashMinutes.Templet` | 过滤/索引引擎、哈希表、匹配器、线段、时间分桶模板 |
| `Z.TextDataEngine` | 轻量键值文本数据引擎 |
| `Z.Number` / `Z.Int128` | 数值工具、128 位整数 |

### 2.2 表达式、解析与数据交换

| 单元 | 能力 |
|---|---|
| `Z.Expression` / `Z.Expression.Sequence` | 表达式引擎、表达式序列化与求值（见 `Z.Expression.md`） |
| `Z.Parsing` | 通用解析器基础设施 |
| `Z.Json` / `Z.Delphi.JsonDataObjects` | JSON 解析、生成与 DOM（见 `Z.Json.md`） |
| `Z.DFE` / `Z.OpCode` | 数据格式交换、字节码/操作码支持 |

### 2.3 几何与运动

| 单元 | 能力 |
|---|---|
| `Z.Geometry.Low` / `Z.Geometry.Rotation` / `Z.Geometry2D` / `Z.Geometry3D` | 低层向量/矩阵原语、旋转（四元数/欧拉角）、2D 与 3D 几何（81 KB 文档 `Z.Geometry2D.md`） |
| `Z.MovementEngine` / `Z.BulletMovementEngine` | 通用运动引擎与子弹-刚体运动学 |
| `Z.Opti_Distance_D` / `Z.Opti_Distance_S` | 距离优化辅助（Double / Single 版本） |

### 2.4 压缩、校验与加密

| 单元 | 能力 |
|---|---|
| `Z.Compress` / `Z.LZ4_Pas` / `Z.Snappy_Pas` | 压缩门面、纯 Pascal 的 LZ4 与 Snappy 编解码（各带自测单元） |
| `Z.Cipher` / `Z.AES` / `Z.MD5` / `Z.Int128` | 密码学基础设施（82 KB 文档 `Z.Cipher.md`）、AES、MD5、128 位整数运算 |

### 2.5 调度与诊断

| 单元 | 能力 |
|---|---|
| `Z.IOThread` / `Z.Cadencer` / `Z.Notify` / `Z.LinearAction` | IO 线程、节奏器、通知、线性动作 |
| `Z.Instance.Tool` / `Z.ShellRunner` | 实例管理、外部命令执行 |
| `Z.Status` / `Z.Status.Exception_Helper` / `Z.Diagnostics` | 状态、异常辅助、诊断 |

---

## 3. 线性代数与数值算法（`Z.Learn.pas` 及 `*.inc`）

| 类别 | 算法 / API |
|---|---|
| 稠密线性代数 | BLAS / ABLAS（`ABLASBlockSize` 等）、复数运算、`VectorNorm2`、`VectorIdxAbsMax`、`ColumnIdxAbsMax`、`RowIdxAbsMax` |
| 矩阵分解 | LU / LUP；Cholesky（SPD / HPD）；QR / LQ / BlockReflector（Householder）；`UpperHessenberg`（Hessenberg 化）；双对角化（`BidiagonalSVDDecomposition`）；`RMatrixBDSVD` / `RMatrixSVD`（SVD）；`SMatrixEVD` / `SMatrixEVDR` / `SMatrixEVDI`（对称特征值）；`RMatrixEVD`（非对称实矩阵）；`HMatrixEVD*`（复 Hermitian）；`SMatrixTDEVD*`（三对角）；`RMatrixSchur` / `UpperHessenbergSchurDecomposition`（Schur） |
| 线性方程组 / 最小二乘 | 实数/复数/SPD/HPD 稠密求解；最小二乘；`safesolve`；Cholesky 求解 |
| 条件数/数值安全 | `RMatrixRCond1/Inf`、`CMatrixRCond1/Inf`、`SPDMatrixRCond`、`HPDMatrixRCond`、三角与 LU 的条件数、`RCondThreshold` |
| 随机与测试矩阵 | `HQRNDUniformR/I`、`HQRNDNormal`、`HQRNDExponential`（高质量随机数）、`matgen.inc`（随机矩阵）、`HQRND` 计划 |
| FFT | `FFTC1D` / `FFTR1D` / 逆变换 / `FHT`（实数 FFT 计划） |
| 数值积分（求积） | Gauss-Legendre、Gauss-Jacobi、Gauss-Laguerre、Gauss-Hermite、Gauss-Lobatto、Radau、Gauss-Kronrod；`gaussintegral.inc`、`gq*.inc` |
| 迭代优化 | `MinLBFGS`（`lbfgs.inc`）、Levenberg–Marquardt（`minlm.inc`）、`linmin.inc`（共轭梯度/线性搜索） |
| 基础函数 | `XFastPow`、`Pythag2`、`Log1P`、`ExpM1`、`CosM1`、`Gamma`、`LnGamma` |

---

## 4. 统计学算法

### 4.1 描述统计与矩

- `Z.Learn.pas`：`PCA` 配套的矩计算 `CalculateMoments` / `ADev` / `Median` / `Percentile`；局部库 `Z.Learn.Patch.pas`：块均值、积分图均值、局部分位/归一化、Otsu、矩。
- `Z.Learn.Texture.pas`：33 个纹理统计量（局部均值/σ/中位/鲁棒σ/能量/周期/相位等）。
- `Z.Industry.Common`：行业共享原语 `IndSum / IndMean / IndVariance / IndStdDev / IndMinValue / IndMaxValue / IndRange / IndMedian / IndQuantile / IndMovingRange` 等。

### 4.2 概率分布（直方/累积/逆函数）

| 分布族 | API |
|---|---|
| 正态分布 | `NormalDistribution`、`NormalCDistribution`、`InvNormalDistribution`、`Erf` / `ErfC` / `InvErf` |
| 二项分布 | `BinomialDistribution`、`BinomialCDistribution`、`InvBinomialDistribution` |
| 卡方分布 | `ChiSquareDistribution`、`ChiSquareCDistribution`、`InvChiSquareDistribution` |
| F 分布 | `FDistribution`、`FCDistribution`、`InvFDistribution` |
| Student-t | `StudentTDistribution`、`InvStudentTDistribution` |
| Beta / 不完全 Beta | `IncompleteBeta`、`InvIncompleteBeta` |
| Gamma / 不完全 Gamma | `Gamma`、`LnGamma`、`IncompleteGamma`、`IncompleteGammaC`、`InvIncompleteGammaC` |
| Poisson | `PoissonDistribution`、`PoissonCDistribution`、`InvPoissonDistribution` |

### 4.3 假设检验

| 检验 | API |
|---|---|
| 单样本符号检验 | `OneSampleSignTest` |
| 单样本方差检验（卡方） | `OneSampleVarianceTest` |
| 两样本方差 F 检验 | `FTest` |
| 单样本 / 双样本 / 异方差 t 检验 | `StudentTTest1`、`StudentTTest2`、`UnequalVarianceTTest` |
| 相关显著性（Pearson / Spearman） | `PearsonCorrelation`、`SpearmanRankCorrelation`、`SpearmanRank` 及显著性 |
| 非参数：Mann-Whitney U | `MannWhitneyUTest` |
| 非参数：Wilcoxon 符号秩 | `WilcoxonSignedRankTest` |
| 正态性：Jarque-Bera | `JarqueBeraStatistic`、`JarqueBeraTest` |
| 方差检验汇总 | `statistics_vartests.inc` 等 |

### 4.4 相关、距离与相似度

- 相关：`PearsonCorrelation`、`SpearmanRankCorrelation`、`Z.Learn.SearchMemoryPearson`、`SearchMemorySpearman`、`SearchMemoryDistance`。
- 距离：Euclidean / Minkowski / Manhattan / Distance_Sum / Mean / Weight_Mean / Regression、`Min_Distance`、`Max_Distance`、`LDistance`、`LMin_Distance`、`LHamming`、`LClamp`、`Silhouette` 分数。

### 4.5 统计过程控制（SPC）与测量系统

- `Z.Industry.SPC`：`BuildIMRChart`（I-MR 控制图）、`BuildXbarRChart`（Xbar-R）、`BuildPChart`（P 图）、`SPCRuleFlags`（判异规则）、`ComputeCapability`（Cp/Cpk 等过程能力）、`ComputeGRR`（GR&R 测量系统分析）、`SPCd2/A2/E2/D3/D4` 控制图系数。
- `Z.Industry.VisionMeasure`：亚像素边缘、距离、灰度均值、斑点测量（像素→计量）。
- `Z.Industry.LabTrend`：检验指标参考区间与趋势拟合。

### 4.6 时间序列、预测与生存分析

| 单元 | 算法 |
|---|---|
| `Z.Learn.Periodic` | 周期检测/排序、周期直方图、梳状评分、相位拟合、周期细化、齿距提取 |
| `Z.Industry.RetailOps` | Croston 间歇需求预测、季节指数、安全库存、再订货点、EOQ、价格弹性与 R²、最优定价、ABC 分类、购物篮提升 |
| `Z.Industry.Inventory` | EOQ、安全库存、再订货点、周期服务水平 Z、缺货损失、订单频率、持有成本 |
| `Z.Learn.Survival` | Kaplan-Meier 生存曲线、Log-Rank 检验、中位生存期 |
| `Z.Learn.BayesAB` | Beta-Binomial A/B 实验：后验概率、可信区间、样本量/功效、决策 |
| `Z.Industry.LoadDev` | 负荷预测偏差归因（总净额被平均掩盖的毛因分析） |
| `Z.Industry.QueueStaff` | Erlang B、等待概率、服务水平、坐席需求与排班 |

---

## 5. 曲线拟合与插值（`fitting.inc` / `*fit*`）

| 算法族 | API / 细节 |
|---|---|
| 线性最小二乘 | `LSFitLinear`、`LSFitLinearW`（带权）、`LSFitLinearWC`（带权+约束）、`LSFitLinearC`（带约束） |
| 非线性最小二乘 | `LSFitNonlinearWFG` / `FG` / `WFGH` / `FGH`（带权/带梯度/两者皆带）；`LSFitNonlinearIteration` |
| 多项式拟合 | `PolynomialFit`、`PolynomialFitWC`；基函数 `PolynomialBuildEqDist`（等距）、`Cheb1`、`Cheb2`（第一/二类切比雪夫）；`PolynomialCalcEqDist/Cheb1/Cheb2` |
| 有理重心插值 | `BarycentricFitFloaterHormann` / `WC`（Floater–Hormann 重心有理拟合）、`BarycentricCalc` |
| 样条 | 构建：Linear、Cubic、Catmull-Rom、Hermite、Akima；拟合：`Spline1DFitCubicWC`、`Spline1DFitHermiteWC`；计算：`Spline1DCalc`、`Spline1DDiff`、`Spline1DIntegrate` |
| 内置迭代器 | Levenberg–Marquardt（`MinLMIteration`）、L-BFGS（`MinLBFGSIteration`） |
| 公式拟合 | `Z.Learn.Formula`：`FitFormula`（选模型/选求解器）、`EvaluateFormula`、`BuildFormulaText`、`BuildExcelFormula`、`ParseXYSeries` |
| 畸变标定拟合 | `Z.Learn.Distortion`：`BuildDistortionModel_Polynomial`（径向/多项式畸变建模）、`ProcessDistortionRaster_Polynomial` |

> 行业套件大量使用“数据生成 + 高斯/峰形拟合 + 真值对比”的路线做设备/工艺分析：`Z.Industry.Coat`（涂布面密度）、`Cold`（冷链温度）、`Dma`（DMA 漏损）、`DyeMatch`（光谱配方）、`PueOpt`（PUE 曲线）、`PvClean`（光伏清洗损失）、`WindCurve`（风机功率曲线 `WcFit` / `WcAEP`）、`Wwt`（氨氮预测）、`Corrugated`（`CgFitResidual`）、`RollMark`（周期拟合）等。

---

## 6. 回归分析

| 回归类型 | 入口 / 单元 | 说明 |
|---|---|---|
| 一般线性回归（OLS，一元/多元，带权/带约束） | `Z.Learn.pas`：`LSFitLinear*`；`CreateRegression` | 连续目标，最小二乘 |
| 非线性回归 | `Z.Learn.pas`：`LSFitNonlinear*`；`MinLM`、`MinLBFGS` | 任意可参数化函数 |
| 非线性最小二乘（Levenberg–Marquardt） | `Z.Learn` 的 `ltLM` / `ltLM_MT` / `ltLM_Ensemble` / `ltLM_Ensemble_MT` | 神经网络与通用非线性拟合训练 |
| 拟牛顿回归（L-BFGS） | `ltLBFGS` / `ltLBFGS_MT` / `ltLBFGS_MT_Mod` / `ltLBFGS_Ensemble` / `ltLBFGS_Ensemble_MT` | 大规模参数、带正则/集成 |
| 蒙特卡洛交叉验证回归 | `ltMonteCarlo` | 随机重采样训练与验证 |
| 逻辑回归（二分类 / 评分卡） | `Z.Industry.CreditScore`：`FitLogistic`、`PredictLogit`；`Z.Learn` 的 `ltLogit` | 分箱 + WOE + 逻辑回归 + 概率→信用分（`MakeScoreScale`、`ProbabilityToScore`、`ScoreToProbability`） |
| 多项逻辑回归（多分类） | `logit.inc`：`MNLTrainH` 等 | 多项 Logit，含 `MNLAvgCE / MNLRelClsError / MNLRMSError / MNLAvgError` 评估 |
| 线性/二次判别 | `LDA.inc`（Fisher LDA）、`Z.Learn.LDA`、`Z.Learn PCA` | 降维与判别方向 |
| 正则化/收缩 | 各 `*_Ensemble`、带权/带约束最小二乘、`ltLBFGS_MT_Mod` | 集成与约束回归 |
| 模型评估 | `CrossValidateTrainer`、`KFoldCV`、`MLPRMSError`、`MLPError`、`MLPAvgError`、`MLPAvgRelError`，以及 `CreditScore`：`ScoreAUC`、`ScoreGini`、`ScoreKS`、`PopulationStabilityIndex`、`BinningValid` | 回归/分类的误差、AUC、Gini、KS、PSI 等 |

`Z.Learn.pas` 的统一学习器 `TLearn` 通过 `CreateRegression` / `CreateClassifier` 与 `TLearnType`（`ltKDT / ltKM / ltForest / ltLogit / ltLM / ltLM_MT / ltLBFGS / ltLBFGS_MT / ltLBFGS_MT_Mod / ltMonteCarlo / ltLM_Ensemble / ltLM_Ensemble_MT / ltLBFGS_Ensemble / ltLBFGS_Ensemble_MT`）选择算法，支持保存/加载模型、`SearchMemoryPearson / Spearman / Distance` 相似检索。

---

## 7. 机器学习、分类、聚类与决策智能

### 7.1 近邻与距离索引

- `Z.Learn.KDTree`、`Z.Learn.FastKDTree*`（C / D / E / I8 / I16 / I32 / I64 / S 九种存储形态，支持 1–24、48、52、56、64、72、96、128、156、192、256、384、512、800、1024 等高维），`TLearnType.ltKDT` 统一分类/回归，`Fast_Search_Nearest_K*`、候选池、矩阵批量检索。

### 7.2 聚类

| 算法 | 实现 |
|---|---|
| K-Means | `Z.Learn.KM`（`KMeansCluster`）、`TLearnType.ltKM`；`Z.MemoryRaster.CVTOOL.KMeans`（图像 KMeans 量化） |
| DBSCAN | `Z.Learn.DBSCAN`（Ester 1996 密度聚类，自动邻域、`CalculateSilhouetteScore`） |
| 层次/自动聚类 | `Z.Learn.Auto_Cluster`、`KMean_Cluster`、`BuildKDTree_Cluster` |
| 高维投影 | PCA（`PCABuildBasis` 等） |

### 7.3 决策树、森林、Logit、SVM、神经网络

| 模型 | 单元 / API |
|---|---|
| CART 决策树 | `Z.Learn.DecisionTree`：Gini、`Fit / Predict / PredictClass / Explain / ToText`、节点/叶子/深度统计 |
| 随机决策森林 | `forest.inc`：`DFBuildRandomDecisionForest`，`TLearnType.ltForest` |
| 多项 Logit | `logit.inc`：`MNLTrainH` |
| SVM | `Z.Learn.SVM`：C-SVC、Nu-SVC、多分类 `TrainMultiClassSVM`、SVR `TrainSVR/PredictSVR`、单类 `TrainOneClassSVM/PredictOneClassSVM`、`CrossValidateTrainer`、随机样本生成与鲁棒性测试 `Test_*_Robust` |
| 多层感知机（MLP） | `trainbase.inc` / `train.inc` / `trainEnsemble.inc`：0/1/2 隐层、B0–B2（二分类）、R0–R2（回归）、C0–C2（多分类）；`MLPTrainLM`、`MLPTrainLBFGS`、`MLPTrainMonteCarlo`、`KFoldCV`、`MLPE` 集成与 Bagging（LM/LBFGS）；评估：`MLPError`、`MLPClsError`、`MLPAvgCE`、`MLPRMSError`、`MLPERelClsError` 等 |
| LDA | `LDA.inc`：Fisher 线性判别 |
| PCA | `PCA.inc`：主成分基 `PCABuildBasis`、矩/中位/分位辅助 |
| 朴素贝叶斯（文本） | `Z.Learn.TextBayes`（多项式 NB，`Tokenize` 支持 CJK）与 `Z.Industry.SupportTriage`（分词、训练、预测、混淆矩阵、Top tokens、概率校准） |

### 7.4 图、推荐、规则与组合优化

| 算法 | 单元 / API |
|---|---|
| PageRank | `Z.Learn.PageRank`：`ComputePageRank`（幂迭代）、`InDegreeArray` |
| 协同过滤/推荐 | `Z.Learn.Recommend`：ItemCF 相似度、SVD / 隐式反馈 SVD `TrainSVDImplicit`、内容特征亲和度、基线、冷启动、`PredictSVD / ScoreItem / Evaluate` |
| 关联规则 | `Z.Learn.AssociationRules`：Apriori（1–3 项集）、`MineAssociationRules`、`RecommendItems`、`RuleText` |
| TSP 旅行商 | `Z.Learn.TSP`：最近邻构造 + 2-opt 改进、路径校验 |
| 决策评分卡 | `Z.Industry.CreditScore`：分箱、WOE、IV、Logistic、AUC/Gini/KS/PSI、信用分刻度 |

### 7.5 特征工程与模式识别

- `Z.Learn.SIFT`：尺度空间金字塔、极值检测、关键点、主方向、描述子、`MatchL2 / Lowe` 匹配、DataFrame 保存/加载。
- `Z.Learn.Patch`：块统计（均值、积分图均值、局部分位、Otsu、形态学、矩、覆盖 span95）。
- `Z.Learn.Texture`：33 个纹理特征函数（局部能量、梯度、结构、Laplacian、峰、行/列均值、去趋势、周期/相位偏差等）。
- `Z.MemoryRaster.Histogram`（位于 Learn 目录）：HOG 方向梯度直方图（`THOG`）。

---

## 8. 最优化算法

### 8.1 内置优化器

| 优化器 | 单元 |
|---|---|
| L-BFGS（有限内存拟牛顿，含迭代回调） | `lbfgs.inc`、`MinLBFGSIteration` |
| Levenberg–Marquardt（非线性最小二乘，含迭代回调） | `minlm.inc`、`MinLMIteration` |
| 共轭梯度/线性搜索 | `linmin.inc` |
| 神经网络训练优化 | `train.inc`：LM / L-BFGS / Monte-Carlo 交叉验证、集成 Bagging |

### 8.2 NLOPT 全家桶（`Z.Learn.NLOPT.pas` + 24 个子单元）

统一门面 `TNloptOpt`（构造 `Create(alg, n)`、`Dispatch`、`Clone_As`、`Ensure_Local_Optimizer`、`Run_Elimdim`，提供目标函数/梯度/约束/边界/容差/迭代回调/参数界面），`TNloptAlgorithm` 共 **45 个算法值**（枚举序号与 C 版 nlopt 对齐，`Ord()` 即 nlopt 算法号）：

| 家族 | 算法 |
|---|---|
| 全局 DIRECT 族 | `GN_DIRECT`、`GN_DIRECT_L`、`GN_DIRECT_L_RAND`、`GN_DIRECT_NOSCAL`、`GN_DIRECT_L_NOSCAL`、`GN_DIRECT_L_RAND_NOSCAL`、`GN_ORIG_DIRECT`、`GN_ORIG_DIRECT_L` |
| 全局进化/随机族 | `GD_STOGO`、`GD_STOGO_RAND`、`GN_CRS2_LM`（CRS2 控制随机搜索）、`GN_ISRES`（改进随机搜索进化策略）、`GN_ESCH`（进化搜索）、`GN_AGS`（自适应全局搜索） |
| 全局+局部混合 | `GN_MLSL`、`GD_MLSL`、`GN_MLSL_LDS`、`GD_MLSL_LDS`、`G_MLSL`、`G_MLSL_LDS`（多级单链接 + 低差异序列） |
| 无导数局部 | `LN_NELDERMEAD`（单纯形）、`LN_SBPLX`（Subplex）、`LN_PRAXIS`（主轴线）、`LN_COBYLA`（线性逼近约束）、`LN_BOBYQA`、`LN_NEWUOA`、`LN_NEWUOA_BOUND` |
| 梯度类局部 | `LD_LBFGS`、`LD_LBFGS_NOCEDAL`、`LD_VAR1`、`LD_VAR2`（截断牛顿变体）、`LD_TNEWTON`、`LD_TNEWTON_RESTART`、`LD_TNEWTON_PRECOND`、`LD_TNEWTON_PRECOND_RESTART`、`LD_MMA`（移动渐近线）、`LD_CCSAQ`、`LD_SLSQP`（序列二次规划） |
| 增广拉格朗日约束包装 | `LN_AUGLAG`、`LD_AUGLAG`、`LN_AUGLAG_EQ`、`LD_AUGLAG_EQ`、`AUGLAG`、`AUGLAG_EQ` |
| Luksan 系列（4 个子单元） | `Z.Learn.NLOPT.Luksan_PLIP`（VAR1/VAR2）、`Luksan_PLIS`（LBFGS）、`Luksan_PNET`（TNEWTON 4 变体）、`Luksan_Subs` |
| 其余子单元 | `AGS`、`AUGLAG`、`BOBYQA`、`CCSAQ`、`COBYLA`、`CRS`、`DIRECT`、`ESCH`、`ISRES`、`MLSL`、`MMA`、`NelderMead`、`NEWUOA`、`OrigDirect`、`PRAXIS`、`SBPLX`、`SLSQP`、`StoGO`、`Sobol`（低差异序列）、`Types` |

### 8.3 运筹与管理科学模型（可执行的“决策算法”）

| 问题域 | 单元 / 算法 |
|---|---|
| 库存与补货 | EOQ / 经济批量、安全库存、再订货点、周期服务水平、缺货损失、补货频率、EOQ 成本（`Z.Industry.Inventory`）；Croston 间歇需求、季节指数、ABC 分类（`Z.Industry.RetailOps`） |
| 生产与换型 | `Z.Industry.Changeover`：换型成本/持有成本、剩余运行小时、最小可行批量、经济批量、最优批量、回收期；`Z.Ops.Manufacturing`：OEE、节拍时间 Takt、产线平衡、MTBF/MTTR、可用率、换型感知批量 |
| 设施与拣选路径 | `Z.Industry.Warehouse`：仓库点位/行程、S 形巡回、最优巡回、按动销率分配货位（Velocity Slotting）、库区经济性、批量拣选、巡回校验 |
| 路径与排程 | `Z.Learn.TSP`（NN+2-opt）；`Z.Industry.DispatchSeq`（8 站点、人工/最近邻/时间窗三方案对比）；`Z.Industry.QueueStaff`（Erlang B / Erlang C 服务水平与坐席） |
| 排样与切割 | `Z.Industry.CutNest`：一维卷材/胎面套料（货架式装箱） |
| 定价与收益 | `Z.Industry.Pricing`：单位边际、毛利率、弹性阈值、销量/盈亏平衡提升、最优折扣（网格搜索）、现金折扣成本；`Z.Learn.BayesAB` A/B 决策 |
| 设备维护 | `Z.Industry.Maintenance`：Weibull 可靠度/CDF/风险率/MTTF、`MtGamma` 期望寿命、年龄维修成本率、最优维修间隔、故障成本率、可用率 |
| 项目与现金流 | `Z.Industry.PlantFlow`：周期库存、库存现金、启动现金、月度节省、盈亏平衡月数、累计现金、交叉月、库存周转/天数、现金周期、资金缺口、余量小时；`Z.Project.EVM`：挣值、关键路径、延期赔偿、保留金 |
| 能源与设备 | `Z.Industry.Energy`（分时电价/需量/移峰负荷/电费）、`PueOpt`（PUE/COP/小时功率）、`PumpDuty`（泵扬程/系统管阻/功率/求解工况/调速/阀阻）、`WindCurve`（功率曲线拟合 + AEP + 分箱查表）、`PvClean`（清洗损失模拟与收益）、`Cold` / `ColdChain`（冷链预警/温度网格）、`Wwt`（出水氨氮预测与超标计数） |
| 选址/产线平衡 | `Z.Industry.CutNest`、`Changeover`、`PlantFlow`、`Z.Industry.LineBalance`（`Z.Ops.Manufacturing.LineBalance`） |

---

## 9. 计算机视觉：`Z.MemoryRaster.CVTOOL.*`（60 单元）

所有 CV 工具共享 `Z.MemoryRaster` 的 `TRasterPlane` 像素平面与 `TMRaster` 光栅容器，纯 CPU 实现，覆盖 OpenCV 常见模块的 Pascal 等价物并做了大量 Z 系扩展。

| 类别 | 单元 | 主要算法 / API |
|---|---|---|
| 像素与算术 | `Base`、`Arithmetic`、`Channels`、`LUT`、`Normalize`、`CoreExtra`、`Stats` | `Add/Sub/AbsDiff/AddWeighted/Min/Max/Bitwise/ComparePlane`；`Split/Merge/Swap`；`MinMaxLoc/MeanStdDev/CountNonZero/Sum/Norm/NormDiff`；`ConvertScaleAbs/Accumulate/Reduce/Sort/HistogramEMD` |
| 色彩 | `Color`、`HLS`、`Threshold`、`Histogram`、`Clahe` | RGB↔HSV/HLS、`InRange`、全局/自适应/Otsu/三角阈值、直方图计算/掩膜/均衡化/归一化/反投影/比较、CLAHE |
| 滤波与去噪 | `Blur`、`Gaussian`、`Bilateral`、`Filter2D`、`FilterExtra`、`Border`、`Photo` | 方框/中值/高斯/双边滤波、可分离滤波、SqrBox、Gabor 核与 Gabor 滤波、`CopyMakeBorder`、`FastNlMeansDenoising`、SeamlessClone、光照/色彩/纹理修改 |
| 导数与边缘 | `Deriv`、`Canny`、`Laplacian`、`Sobel`、`Pyr`、`Remap`、`Resize`、`Geometry`、`GeometryExtra`、`Warp`、`WarpPolar` | Sobel/Laplacian、Canny、金字塔上下采样、重映射、缩放、翻转/转置、旋转/拼接/裁剪、仿射/透视变换矩阵与 Warp、极坐标变换 |
| 角点 | `Corner`、`CornerExtra` | Harris 响应、MinEigenVal、`GoodFeaturesToTrack`、`CornerSubPix`、`PreCornerDetect` |
| 特征点与描述子 | `Sift`、`Surf`、`Orb`、`Brisk`、`Fast`、`Features`、`HOG` | SIFT/SURF/ORB/BRISK/FAST 检测与描述、`MatchDescriptorsL2`、`DescriptorDistanceSquared`、`Norm`、HOG 描述子（`HOGDescriptorLength / HOGDescriptorPlane / HOGGrid`） |
| 几何与标定 | `Homography`、`Calib3D`、`Contours`、`Shape`、`Moments`、`MatchShapes` | `FindHomography`、`EstimateAffine2D/AffinePartial2D`、`RodriguesToMatrix/FromMatrix`、`ProjectPoints`、`UndistortPoints`、`CVTOOLZeroDistortion`；轮廓查找/面积/周长/外接矩形/质心/凸包/凸性缺陷/多边形逼近/点在多边形内；最小外接圆/最小面积矩形/FitLine(L2)/FitEllipse/最小外接三角形/凸凸相交；轮廓矩/Hu 矩/形状匹配 |
| 连通域与斑点 | `ConnectedComponents`、`BlobDetector`、`DistanceTransform`、`FloodFill` | 连通域标签与统计、斑点检测、距离变换、漫水填充 |
| 形态学 | `Morph`、`Mser` | 结构元（矩形/十字/椭圆/自定义）、腐蚀/膨胀/开闭/梯度/顶帽/黑帽、MSER 区域 |
| 分割 | `Segmentation`、`GrabCut`、`Contours`、`Threshold` | 分水岭、金字塔均值漂移、GrabCut（掩膜/提取/光栅） |
| 直线与圆检测 | `Hough` | `HoughCircles`、`HoughLines`、`HoughLinesP` |
| 模板匹配 | `TemplateMatch` | SQDIFF / CCORR / CCOEFF 归一化模板匹配、`BestMatch`、`FindMatches`、绘制匹配框 |
| 运动与配准 | `OpticalFlow`、`PhaseCorrelate` | 金字塔 Lucas-Kanade、稠密 LK、Farneback 稠密光流、相位相关 |
| 统计降维 | `Statistical`、`KMeans` | PCA/SVD：`Compute / Project / BackProject / GetMean / GetEigenvalue / GetEigenvector / GetU / GetS / GetVt / Reconstruct`；`SolveLinearSystem`、`InvertMatrix`；一维 KMeans 与颜色量化 |
| 编码识别 | `Barcode`、`QRCode` | 一维条码线/平面解码；QR 网格/平面解码、初始化与模块写入 |
| 修复与增强 | `Inpaint`、`Photo`、`Clahe`、`Normalize` | 修复、无缝克隆、光照/色彩/纹理修改、NL-Means 去噪、CLAHE、归一化 |

补充：`Z.MemoryRaster.MorphologyExpression`（形态学表达式 DSL）、`MorphologyBinaryzation`、`Morphomatics`、`MorphologySegmentation`（`BuildGeometryV1/V2`，两篇论文实现）、`Z.MemoryRaster.DocumentTextDetector`（文档文本/版面检测）、`Z.MemoryRaster.SigmaGaussian`。

---

## 10. 图表体系：`Z.DrawEngine.Chart.*`（32 单元，85 个系列类）

### 10.1 2D 统计与业务图表

| 单位 | 系列类型 |
|---|---|
| Line / Area | `TChartLineSeries`、`TChartAreaSeries` |
| Bar（6） | `TChartBarSeries`、`TChartParetoSeries`、`TChartLollipopSeries`、`TChartDivergingSeries`、`TChartStack100Series`、`TChartGanttSeries` |
| Pie / 仪表（3） | `TChartPieSeries`（切片 `TChartPieSlice`）、`TChartGaugeSeries`、`TChartProgressRingSeries` |
| Scatter / Bubble | `TChartScatterSeries`、`TChartBubbleSeries` |
| 分布与区间 | `TChartHistogramSeries`、`TChartBoxSeries`（容器 `TChartBoxGroup`）、`TChartCandleSeries`、`TChartOhlcSeries`、`TChartErrorBarSeries` |
| 矩阵与评估 | `TChartHeatmapSeries`、`TChartRocSeries`（`TChartRocPoint`） |
| 复合/对比（9） | `TChartWaterfallSeries`、`TChartDumbbellSeries`、`TChartBulletSeries`、`TChartGroupedSeries`、`TChartViolinSeries`、`TChartBeeswarmSeries`、`TChartHexbinSeries`、`TChartRangeAreaSeries`、`TChartSlopeSeries`（容器 `TChartCompositeGroup`） |
| 层级/流向/关系（16） | `TChartMultiColumnSeries`、`TChartRadarSeries`、`TChartStreamGraphSeries`、`TChartArea100Series`、`TChartMekkoSeries`、`TChartClusterSeries`、`TChartChordSeries`、`TChartRadialBarSeries`、`TChartRoseSeries`、`TChartTreemapSeries`、`TChartFunnelSeries`、`TChartPyramidSeries`、`TChartSankeySeries`、`TChartSunburstSeries`、`TChartBumpSeries`、`TChartParallelSeries` |

### 10.2 3D 图表（真深度排序 + 透视/正交投影 + 光照/雾）

| 文件 | 系列类型 |
|---|---|
| Depth3D | `TChartGrid3DSeries`（网格 3D 系列），配套 `TChartDepthFrame` / `TChartGridAxis` / `TChartGridData` 深度框架 |
| Disc3D（4） | `TChartPie3DSeries`、`TChartDonut3DSeries`、`TChartFunnel3DSeries`、`TChartGauge3DSeries` |
| Solid3D（6） | `TChartBar3DSeries`、`TChartStack1003DSeries`、`TChartPyramid3DSeries`、`TChartBars3DSeries`、`TChartWaterfall3DSeries`、`TChartVoxel3DSeries` |
| Project3D（9） | `TChartBar3DProjSeries`、`TChartStack1003DProjSeries`、`TChartCylinder3DProjSeries`、`TChartCone3DProjSeries`、`TChartPyramid3DProjSeries`、`TChartBars3DProjSeries`、`TChartWaterfall3DProjSeries`、`TChartVoxel3DProjSeries`、`TChartFunnel3DProjSeries` |
| ProjectDisc（3） | `TChartDisc3DProjSeries`、`TChartDonut3DProjSeries`、`TChartGauge3DProjSeries` |
| Surface3D（17） | Area3D/Area3DProj、Ribbon3D/Ribbon3DProj、Matrix3D、Surface3D/Surface3DProj、Mesh3D/Mesh3DProj、Contour3D/Contour3DProj、Ridge3D/Ridge3DProj、Cloud3D/Cloud3DProj、Scatter3D/Scatter3DProj |

### 10.3 图表引擎能力

- **数据与坐标**：`TChart` 门面、`TChartAxis / TChartAxisScale / Edge / Tick`、`Base`（Theme / Stack / CoordMode / Range）、`Data`（表格）、`Series` 注册表、`Legend`、`Reference`（参考线/标注）。
- **3D 空间**：`Space`（Camera / ProjectionMode / Light）、`Scene`（`TChartScene`、`TChartSceneItem`，近平面裁剪 `FClipped` 统计，背面剔除、雾）。
- **主题与仪表板**：`Window`（`TChartBoard`、KPI、Memo、Chart 角色、Cell、Title）、`Canvas`、`All` 一键引入。
- **数据配方（Chart.Learn，12 个）**：`Correlation`、`Normal`、`Describe`、`KMeans`、`SPC`、`Survival`、`LogRank`、`Xbar`、`Elbow`、`Pareto`、`Trend`、`Xbar`/`SPC` 图——直接调用 `Z.Learn / Z.Industry` 统计结果生成图。
- **ScriptChart 体系**：`Z.DrawEngine.ScriptChart`、`ScriptChart.ChartDoc`、`ScriptChart.Markdown`（图表脚本 / Markdown 渲染图表）；`ScriptBoard` 支持 `script`、`learn`、`diagram`、`spark` 及注册的系列类型（如 `bar`、`bars3d`、`surface3d`），窗口支持 `kpi`、`sparkline` 等单元格。

---

## 11. Z 轴渲染引擎（`Source/Render/`）

### 11.1 分层架构

`Z.DrawEngine`（场景/图层/文本/特效/UI）→ `Z.MemoryRaster`（像素容器/绘制/采样/形态学/字体）→ `Z.Agg.*`（矢量路径→扫描线→Span→像素）+ 编解码器；平台层 `DrawInterfaceInFMX / DrawInterfaceInVCL / LCL_Opengl / LCLDrawEngineControl / LCLDrawEngineImage` 负责把像素帧呈现到 FMX/VCL/LCL-OpenGL 窗口。

### 11.2 光栅核心 `Z.MemoryRaster`

- 像素容器 `TMRaster`、`TSequenceMemoryRaster`、`TRasterPlane`，支持 RGBA/BGRA/ARGB/ABGR/RGB24/BGR24/Gray8/RGB555/RGB565/Alpha32/Cubl32 等像素编码（含 Pre 预乘与 Gamma 变体）。
- 绘制、采样、混合、几何、裁剪、序列帧、字体光栅 `TFontRaster`（`MemoryRaster_DefaultFont.RES` / `MemoryRaster_LargeFont.RES`，`MemoryRasterFont.zFont`）。
- 内部序列化：ZLib / Deflate / BRRC / YV12 / HalfYUV / QuartYUV 等 `TMRaster_Format`。
- 形态学：`MorphologyExpression`（DSL 表达式）、`MorphologyBinaryzation`、`Morphomatics`、`MorphologySegmentation`（含 V1/V2 两篇论文实现）、`SigmaGaussian`。
- 文档文本检测：`DocumentTextDetector`。

### 11.3 编解码器

| 格式 | 单元族 | 要点 |
|---|---|---|
| PNG | `Z.MemoryRaster.PNG`（+ Checksum/Chunks/Common/Compress/Decode/Encode/Filter/Raster） | Gray/RGB/Palette/Gray+Alpha/RGBA，1/2/4/8/16 位，Adam7 隔行、五种行滤波、Deflate 压缩级别、输出格式选择 |
| JPEG | `Z.MemoryRaster.JPEG`（+ BitStream/Coder/ColorTransforms/DICT/Huffman/Image_LIB/Lossless/MapIterator/Marker/Type_LIB） | baseline / progressive / extended / lossless，YCbCr/Gray/CMYK/YCCK/RGB，8/16 位内部精度，1/2·1/4·1/8 缩放解码，IDCT/Huffman/色彩变换 |
| JPEG-LS | `Z.JLS.*`（BaseCodec/BitIO/Codec/Decoder/Encoder/Global/Jpegmark/Lossless/Lossy/Melcode） | LOCO-I 预测 + Golomb 编码 + 游程，无损 / 近无损（`AllowedLossyError`），单色/多分量，8/16 位，行/像素/平面交织 |
| WEBP | `Z.MemoryRaster.WEBP`（+ Alpha/BitReader/Common/Container/Encode/Huffman/Raster/VP8/VP8Enc/VP8L/VP8Tables） | VP8 有损、VP8L 无损、Alpha、容器封装与编码器 |
| Motion | `Z.MemoryRaster.Motion` | Motion 帧/序列格式 |
| 视频/图像序列 | `Z.MemoryRaster`（Y4M、H264 IO 接口） | YUV 序列读写与 H264 接入（见知识库 03 章） |

### 11.4 AGG 矢量光栅化（`Z.Agg.*`，133 个单元 + 24 个 PixelFormat `.inc`）

AGG 2.4 的完整 Pascal 移植并做 Z 系改造。核心组成：路径存储（`Z.Agg.PathStorage` 等）、曲线（Bezier）、坐标转换器（`ConvTransform` / `ConvCurve` / `ConvContour` / `ConvDash` / `ConvSmooth` 等）、光栅化器（`RasterizerScanlineAA` 抗锯齿扫描线、`RasterizerCellsAA`、`RasterizerSlCLIP` 裁剪、`RasterizerOutline`）、扫描线/跨度（`ScanlineBin` / `ScanlineU8` / `Scanline32*` / `Span**`）、渲染器（`RenderBase`、`RenderScanlineAA`、`RenderOutline`、`RenderScanline`）、渐变、仿射/透视/双线性变换（`TransAffine` / `TransPerspective` / `TransBilinear`）、Gamma、箭头、渲染缓冲（`RenderingBuffer`）、像素格式访问器（`PixelFormat*`，含 RGBA/BGRA/ARGB/ABGR/RGB24/BGR24/Gray8/RGB555/RGB565/Alpha32/Cubl32 及其 Pre/Gamma 变体）。

### 11.5 DrawEngine 与 UI

- `Z.DrawEngine`（335 KB）：画布、图层、绘制命令、文本、矢量、阴影、混合、缓存、动画、特效等核心。
- `Z.DrawEngine.UI.*`（12 单元）：`Core`、`App`、`Widgets`、`Window`、`List`、`Combo`、`Popup`、`Text`、`Image`、`Anim`、`Theme`、`Types`——即时模式/保留式混合的桌面 UI 控件库，配套 `Z.DrawEngine.UI.README.md`。
- 3D 与场景：`Z.DrawEngine.Coord3D`、`Coord3D.Scene`、`Node` 场景图；平台接口见 11.6。
- 其它工具：`PictureViewer`（图片查看器）、`BoxListTool`（盒式列表工具）、`ScriptChart` 体系（图表脚本/Markdown）。
- 配套文档：`Source/Render/知识库/` 26 篇（总览、渲染引擎、光栅核心、图像编码、AGG、附录、Demo 实战与实测、UI 体系）。


### 11.6 平台接口

| 目录 | 内容 |
|---|---|
| `DrawInterfaceInFMX`（4） | FireMonkey 绘图接口（Windows / macOS / iOS / Android） |
| `DrawInterfaceInVCL`（1） | VCL 绘图接口 |
| `LCL_Opengl`（4） | FPC / Lazarus 下 OpenGL 绘图接口与包（含 21 KB README） |
| `LCLDrawEngineControl`（2）、`LCLDrawEngineImage`（2） | LCL 绘图控件 / 图像承载 |

---

## 12. 行业解决方案：`Z.Industry.*`（79 单元）

所有行业单元遵循同一方法论：**输入真实照片/传感器数据 → 视觉或统计读数 → 物理/经济换算 → 判定与金额（`*Release`、`*Verdict`、`*Money`、`*Cost`）**，并且几乎每个单元都配有独立可运行的 `Industry_Demo` 演示（187 台，另有 `Z.Industry.*` 之外的 8 个领域单元）。

### 12.1 视觉质检与计量（通用）

| 单元 | 解决的问题 |
|---|---|
| `BatchVision` | 整目录批量视觉巡检：`BvSpec / BvCueName / BvRouteName / RunBatchVision / BvToCsv / BvSummary / BvVerdictText` |
| `VisionMeasure` | 计量级测量：亚像素边缘（行/列）、边缘距离、灰度均值、斑点 |
| `Inspect` | 视觉质检经济性：检出率、阈值截断点、质检收益最优化 |
| `DefectClass` | 织物缺陷分类：HOG + SURF 特征、SVM、混淆矩阵 |
| `Surface` | 表面缺陷批次分析：24 个 64×64 涂覆钢板 patch、四类缺陷族 |
| `PhotoAudit` | 照片审计共用读数核心（水平条带 → 列级在架判定） |
| `BatchVision` / `RealShelf` / `Shelf` / `PhotoAudit` | 货架照片审计：空缺、在架率、货位与金额 |
| `VisionMeasure` | 亚像素测量 |

### 12.2 纺织、服装、印染

| 单元 | 解决的问题 |
|---|---|
| `Fabric` | 面料瑕疵分级、成卷计划与扣分 |
| `FabricDefect` | 布面缺陷测量（blotch/hole/line/bump/band/speck） |
| `FabricFast` | 高速在线布检：级联、实时性能预算（MPx/s）、覆盖 |
| `FabricLine` | 整线幅面/条带分析、命中计数与覆盖 |
| `WeaveColor` | 织物色差：错经、双光源对比 |
| `WeaveGeom` | 织物组织几何：经纬密度、截面、缺经检测 |
| `Holes` | 针织布破洞检测与裁损 |
| `DyeMatch` | 染料配方匹配：反射光谱、K/S、三染料浓度 |
| `CutNest` | 一维卷材/裁片套料排样 |
| `Abrasive` | 涂附磨具：粒度分布、植砂密度、返工与砂带成本 |
| `RopeLay` | 钢丝绳捻距/捻角测量 |
| `WeaveGeom` 等 | 与 `Z.Learn.Texture / Patch` 共同服务于纹理类质检 |

### 12.3 造纸、包装、印刷、涂层与薄膜

| 单元 | 解决的问题 |
|---|---|
| `Corrugated` | 瓦楞纸板截面楞高、楞距、抗压指数与判定 |
| `CorrPitch` | 瓦楞纸板楞距（flute pitch）五路线测量 |
| `Honeycomb` | 蜂窝纸板：芯格边长、壁厚、开孔率、克重/成本 |
| `HoneyCore` | 蜂窝纸芯实拍测量（腔体、开孔率、成图） |
| `Mesh` | 丝网/筛网目数、丝径、开孔率、筛分损失 |
| `MeshOpen` | 网孔开孔率图像测量 |
| `Coating` | 涂层测厚：条带、区域、释放判定 |
| `Flash` | 注塑件飞边宽度（关模面磨损） |
| `Halftone` | 印刷网点/阶调分析 |
| `RollMark` | 辊印溯源：缺陷周期→定位脏辊 |
| `TileJoint` | 瓷砖/板材接缝测量 |

### 12.4 钢铁、建材、基建与矿业

| 单元 | 解决的问题 |
|---|---|
| `SteelScratch` | 带钢划伤检测（梯度/暗通道/残差） |
| `RebarCount` | 钢筋计数与规格/重量核算 |
| `RebarEnds` | 钢筋端面计数（灰度/Otsu/距离/峰值） |
| `Crack` | 裂缝分级、墨水权重、维修成本 |
| `CrackShape` | 裂缝形态（连续度、宽度、修补成本） |
| `CrackWidth` | 墙面裂缝宽度多路线测量 |
| `Gradation` | 集料级配：颗粒分割/筛分曲线 |
| `GearContact` | 齿轮接触斑点（红丹粉）图像判读 |
| `Abrasive`、`CutNest` | 磨具与排料 |

### 12.5 食品、农业、生鲜

| 单元 | 解决的问题 |
|---|---|
| `Rice` | 整精米率 |
| `AppleGrade` | 苹果外观分级（色度/Otsu/形态） |
| `FreshWaste` | 生鲜损耗归因与削减点 |
| `Cold` / `ColdChain` | 药品冷链温度越限预警；冷库温度网格分析 |

### 12.6 能源、水务、环保、设备

| 单元 | 解决的问题 |
|---|---|
| `Energy` | 分时电价 + 需量电费、峰值削减与移峰经济性 |
| `PueOpt` | 数据中心 PUE 优化、COP、小时功率排序 |
| `WindCurve` | 风机功率曲线拟合、AEP、分箱查表 |
| `PvClean` | 光伏清洗：损失模拟与收益 |
| `PumpDuty` | 泵工况：扬程/管阻/功率/调速/阀阻求解 |
| `Dma` | 供水 DMA 漏损检测 |
| `Wwt` | 污水厂出水氨氮预测与超标次数 |
| `Dga` | 变压器油中溶解气体（DGA）规则诊断 |
| `ColdChain` | 冷库温度网格 |

### 12.7 制造运营、质量、供应链与仓储

| 单元 | 解决的问题 |
|---|---|
| `SPC` | 控制图（I-MR、Xbar-R、P）+ 判异规则 + 过程能力 + GR&R |
| `Changeover` | 换型经济批量、剩余运行时间、回收期 |
| `PlantFlow` | 产线物流与库存现金、技改回收、现金周期 |
| `DowntimePareto` | 停机帕累托分析 |
| `LoadDev` | 负荷预测偏差归因 |
| `OrderBook` | 订单本：承诺/实际/数量/价格、运费、毛利、逾期、结算、重新定价 |
| `Promise` | 交期承诺成本（需求/在库/在途/运费/缺货） |
| `Inventory` | EOQ/安全库存/再订货点/服务水平/缺货成本 |
| `Warehouse` | 拣选路径（S 形/最优）、动销率货位分配、库区经济性、批量拣选 |
| `DispatchSeq` | 8 站点配送顺序（手动/最近邻/时间窗） |
| `QueueStaff` | 呼叫中心坐席与服务水平（Erlang B、等待概率） |
| `LabTrend` | 检验指标参考区间与趋势拟合 |
| `PartPick` | 备件选型自然语言前端（分词、槽位、余弦/层次排序） |
| `CustomsDoc` | 四类贸易单据一致性核对 |
| `CorrPitch` / `GearContact` | 设备/工艺测量 |

### 12.8 零售、餐饮、客服、人力、金融与信用

| 单元 | 解决的问题 |
|---|---|
| `RetailOps` | 间歇需求 Croston、季节指数、安全库存、EOQ、价格弹性、最优定价、ABC、购物篮提升 |
| `Pricing` | 边际/毛利率、弹性阈值、最优折扣、现金折扣成本 |
| `MenuEng` | 菜单工程四象限 |
| `Shelf` / `RealShelf` / `PhotoAudit` | 货架可用率与照片审计 |
| `Recommend` | 推荐系统模型/主题/分层/矩阵评估 |
| `SupportTriage` | 工单分流：CJK 分词 + 多项式朴素贝叶斯 + 校准 |
| `Ticket` | 售后工单文本分类与成本 |
| `TalentFit` | 招聘短名单六维匹配 |
| `CreditScore` | 信用评分卡：分箱、WOE、IV、Logistic、AUC/Gini/KS/PSI、刻度 |
| `YieldFunnel` | 良率漏斗 |
| `PillCount` | 药片计数与包装成本 |
| `Shelf`、`PillCount` | 图像计数/分级/金额 |

---

## 13. 领域管理科学模型（8 个单元）

| 单元 | 能力 |
|---|---|
| `Z.Commerce.Growth` | 增长漏斗、GMV 分解、双比例 A/B 检验（`ABTwoProportion`）、每组样本量、给定样本的检验功效、双侧 Z 临界值、RFM 评分与分群、CLV、CAC、CAC 回收月数、库存周转、GMROI、售罄率、退货率 |
| `Z.Cost.LlmPlan` | LLM 成本规划：`ComputePlan / BuildPlan / TierCost` 等 13 个 API（分层成本估算） |
| `Z.Finance.Performance` | 绩效统计、相对绩效、Brinson 归因、历史 VaR、CVaR、最大回撤、下行偏差 |
| `Z.Insurance.Actuarial` | 保险精算：链梯法（Chain Ladder）、赔付率、费用率、综合成本率、承保利润率、免赔额期望损失、超额期望损失、续保率 |
| `Z.Ops.Manufacturing` | OEE、Takt 时间、产线平衡、MTBF/MTTR、故障可用率、换型感知批量 |
| `Z.Project.EVM` | 挣值管理（EVM 状态）、关键路径、延期赔偿、保留金 |
| `Z.SaaS.Subscription` | MRR 桥、Rule of 40、Magic Number、队列留存（Cohort Retention） |
| `Z.MemoryRaster.Histogram` | HOG 方向梯度直方图特征（`THOG`），供 CV/质检使用 |

---

## 14. 示例工程索引（`demo/`）

仓库的 `demo/` 收录 5 套可运行示例，Delphi 427 台、Lazarus 439 台，合计 866 台。每台 demo 都有独立的 `README.md`（用途、源码入口、编译命令）与 `screenshot.jpg`，每个套件有 `README.md` 索引与 `pmmake.pms` 脚本；整体说明见 `demo/README.md`，全部 866 张截图铺在仓库根目录 `README.md` 的“完整截图”一节。

- **Render_Demo**（Delphi 107 台 / Lazarus 118 台）：`Z.DrawEngine`、`Z.MemoryRaster`、`Z.Agg`、编解码、UI、3D、图表与 ScriptChart 的可运行验证套件。
- **CVTool_Demo**（Delphi 78 台 / Lazarus 78 台）：`Z.MemoryRaster.CVTOOL.*`（60 单元）的计算机视觉工具演示。
- **Chart_Demo**（Delphi 17 台 / Lazarus 18 台）：`Z.DrawEngine.Chart.*`（32 单元、85 个系列类）的 2D/3D 图表族演示。
- **Learn_Demo**（Delphi 38 台 / Lazarus 38 台）：`Z.Learn.*` 的统计学习演示，含 NLOPT、SVM、KDTree、推荐、文本贝叶斯等。
- **Industry_Demo**（Delphi 187 台 / Lazarus 187 台）：`Z.Industry.*`（79 单元）的 187 个行业解决方案演示。
- **合计**：Delphi 427 台、Lazarus 439 台，共 866 台。

说明：

- 以上 5 套为 `<core-lib>\Demos`（原 `<demos>` 盘，Delphi）与 `<core-lib>\Demo_FPC`（原 `<demos>` 盘，Lazarus）中只依赖 zAnalysis 自身单元的全部示例工程；两个源目录里其余属于 Sam3、laya、ffmpeg、ZNet、Nav、NLP、脚本引擎、网络与独立媒体库的示例不依赖本仓库，因此未收入。
- 仓库只收源码与文档兼截图，不含 `Binary/`、`binary/`、`Temp/`、`units/`、`__history/` 等构建产物。
- 每台 demo 的用途、源码入口与编译方式见该目录的 `README.md`；套件索引见 `demo/Delphi/<Suite>/README.md` 与 `demo/Lazarus/<Suite>/README.md`；`Chart_Demo` 的 17 篇详细笔记以 `NOTES.md` 保留在各台目录。
- 截图统一压缩为宽 720 px 的 JPEG；Delphi 与 Lazarus 分别使用各自构建的运行截图，少量缺失条目由程序运行时自动捕获或以同编号同源构建补齐，并在对应 `README.md` 中注明。

---

## 15. 平台与编译

- **编译器**：Delphi RAD Studio 10.2.1+（本轮以 Delphi 13 / 37.0 Win64 验证）；FPC 3.2.2 + Lazarus（本轮以 Lazarus 4.8 / x86_64-win64 验证）。
- **PascalMake**：10 份 `pmmake.pms`（5 套 × 2 平台）用 `enumerate` 枚举 `_*` 主源码，为全部 866 台 demo 生成或矫正工程文件（427 个 `.dproj` + 439 个 `.lpi`），零失败；单元路径、输出目录与构建模式全部相对化，不含盘符路径。Release 可执行文件输出到套件 `Binary/`，中间文件输出到 `Temp/lib/`，均不入库。用法：`pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release`。
- **本轮实编验证**：Delphi 与 Lazarus 两侧各覆盖各套代表工程；Delphi 侧包含 Render_Demo（FMX）与 Industry_Demo（VCL），Lazarus 侧包含依赖 `LazOpenGLContext` 的 `_333_Gallery`，均编译链接通过。2026-12-21 完成数据库层与本轮范围收敛、清理对应示例后，10 份脚本重新生成 427 个 `.dproj` 与 439 个 `.lpi`，Delphi `_217_PrimitiveLanguage` 与 Lazarus `_333_Gallery` 复编通过。
- **编译门禁（2026-12-20，FPC 3.2.2 x86_64-win64）**：`uses Z.Core, Z.PascalStrings, Z.Learn, Z.MemoryRaster, Z.DrawEngine, Z.Json` 的 smoke 工程编译 499670 行并运行输出 `zAnalysis smoke ok`。
- **许可**：GPL-3.0，不限制商业使用、拷贝与二次开发。

---

## 附录 A：按任务找算法速查

| 我要解决…… | 直接看 |
|---|---|
| 描述统计、分布分位、假设检验 | 第 4 章：`Z.Learn.pas`、`statistics_*.inc` |
| 线性/非线性最小二乘、多项式、样条、有理插值 | 第 5 章：`fitting.inc`、`Z.Learn.Formula` |
| 多元回归、Logistic 评分卡、L1/L2/集成/交叉验证 | 第 6 章：`LSFit*`、`TLearn`、`CreditScore` |
| 聚类（KMeans/DBSCAN）、分类（SVM/森林/MLP/NB）、推荐、PageRank、关联规则、TSP | 第 7 章：`Z.Learn.*` |
| 全局/局部/约束优化、曲面积分、FFT、SVD/特征值 | 第 3、8 章：NLOPT、`linalg`、`fft`、`gauleg` 等 |
| 图像滤波、边缘、特征、标定、分割、模板、光流、二维码 | 第 9 章：`Z.MemoryRaster.CVTOOL.*`（60 单元） |
| 画 2D/3D 图表、仪表板、数据配方 | 第 10 章：`Z.DrawEngine.Chart.*`（32 单元 / 85 系列） |
| 图像编解码、矢量渲染、UI、平台窗口 | 第 11 章：`Source/Render/` 及 `知识库/` |
| 某个行业的检测/判定/成本模型 | 第 12 章：`Z.Industry.*`（79 单元） |
| 增长、金融绩效、保险、制造 OEE、EVM、SaaS 订阅 | 第 13 章：8 个领域单元 |

## 附录 B：目录速览

```
Source/                         核心底座（131 文件，57 单元 + 48 inc + 21 md）
Source/Render/                  渲染引擎（顶层 354 文件；7 个子目录 + 知识库 26 篇文档）
Source/Learn/                   统计学习与行业方案（187 文件，142 单元 + 45 inc）
demo/Delphi/                    5 套 Delphi 示例（427 台，427 份 README + 427 张截图）
demo/Lazarus/                   5 套 FPC/Lazarus 示例（439 台，439 份 README + 439 张截图）
docs/                           算法与解决方案文档（ALGORITHMS.md / ALGORITHMS_en.md）
```
