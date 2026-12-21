# Learn_Demo — Delphi 示例套件

Z.Learn.* 统计学习与机器学习演示：PageRank、异常检测、分类、聚类、回归、降维与最优化器等。

本套件在当前平台共收录 38 台 demo，每台都有独立的 `README.md` 与 `screenshot.jpg`；上层的 [demo/README.md](../../README.md) 汇总全部 5 套，仓库根目录的 [README.md](../../../README.md) 底部铺开了全部截图。

## 生成工程与编译

本套件用 PascalMake 脚本 `pmmake.pms` 维护全部 `.dpr/.dproj` 或 `.lpr/.lpi` 工程文件，单元路径全部相对化，不依赖机器上的全局库路径。在本目录执行：

```
pmmake pmmake.pms --build --mode=Release
```

脚本会枚举 `_*\*.dpr`，对缺失工程生成、对已有工程按脚本矫正；可执行文件输出到套件下的 `Binary/`，中间文件输出到 `Temp/lib/`（均不入库）。

## 示例索引

### 178 · Learn.PageRank

`_178_Learn_PageRank` — Learn.PageRank (16-node influence graph). 算法： Z.Learn.PageRank power iteration, damping 0.85, 1e-9 tolerance.

[查看说明与截图](_178_Learn_PageRank/README.md)

### 179 · Learn.AnomalyDetection

`_179_Learn_AnomalyDetection` — Learn.AnomalyDetection (normal-only training cloud). 算法： Z.Learn.SVM one-class boundary, nu=0.05, gamma=0.60, ROC/AUC sweep.

[查看说明与截图](_179_Learn_AnomalyDetection/README.md)


### 181 · Learn.ChurnScoring

`_181_Learn_ChurnScoring` — Learn.ChurnScoring (700 synthetic subscribers, 6 features). 算法： Z.Learn SVM propensity ranking, top-20% contact budget.

[查看说明与截图](_181_Learn_ChurnScoring/README.md)

### 182 · Learn.CreditScoring

`_182_Learn_CreditScoring` — Learn.CreditScoring (800 synthetic applicants, 5 risk factors). 算法： Z.Learn ltLogit scorecard, AUC/KS at the KS threshold.

[查看说明与截图](_182_Learn_CreditScoring/README.md)

### 183 · Learn.DemandForecast

`_183_Learn_DemandForecast` — Learn.DemandForecast (730 synthetic days, 540/190 split). 算法： Z.Learn linear regression over 12 calendar/weather features.

[查看说明与截图](_183_Learn_DemandForecast/README.md)

### 184 · Learn.DocumentClustering

`_184_Learn_DocumentClustering` — Learn.DocumentClustering (480 tickets, 6 planted topics). 算法： TF-IDF -> Z.Learn.KM KMeans++ -> PCA 2-D projection.

[查看说明与截图](_184_Learn_DocumentClustering/README.md)

### 185 · Learn.FormulaLab

`_185_Learn_FormulaLab` — Learn.FormulaLab (24-point synthetic series). 算法： Z.Learn.Formula cubic fit, stable solver vs normal equation.

[查看说明与截图](_185_Learn_FormulaLab/README.md)

### 186 · Learn.FraudScoring

`_186_Learn_FraudScoring` — Learn.FraudScoring (1400 synthetic card transactions). 算法： Z.Learn logit model, cost-optimal alert threshold, PR-AUC.

[查看说明与截图](_186_Learn_FraudScoring/README.md)

### 187 · Learn.GameDecisionTree

`_187_Learn_GameDecisionTree` — Learn.GameDecisionTree (1800 samples, 5 actions, 240 battles). 算法： Z.Learn.DecisionTree CART policy blended with tactical utility.

[查看说明与截图](_187_Learn_GameDecisionTree/README.md)

### 188 · Learn.GeoHotspotDBSCAN

`_188_Learn_GeoHotspotDBSCAN` — Learn.GeoHotspotDBSCAN (560 points, 4 hotspots, eps = 350 m, minPts = 8). 算法： Z.Learn.DBSCAN over WGS84 coordinates projected to local metres.

[查看说明与截图](_188_Learn_GeoHotspotDBSCAN/README.md)

### 189 · Learn.ImageRetrieval

`_189_Learn_ImageRetrieval` — Learn.ImageRetrieval (6 synthetic classes, rotated and rescaled queries). 算法： binary descriptor + KD-tree index from Z.Learn, then vote scoring.

[查看说明与截图](_189_Learn_ImageRetrieval/README.md)

### 190 · Learn.LogisticsKDTree

`_190_Learn_LogisticsKDTree` — Learn.LogisticsKDTree (synthetic facilities and delivery points). 算法： Z.Learn KD-tree nearest neighbour, checked against brute force.

[查看说明与截图](_190_Learn_LogisticsKDTree/README.md)

### 191 · Learn.MarketBasket

`_191_Learn_MarketBasket` — Learn.MarketBasket (synthetic transactions, planted affinities). 算法： association rules with support, confidence and lift ranking.

[查看说明与截图](_191_Learn_MarketBasket/README.md)

### 192 · Learn.PortfolioVaR

`_192_Learn_PortfolioVaR` — Learn.PortfolioVaR (correlated synthetic daily returns). 算法： empirical VaR/CVaR plus per-asset risk contribution decomposition.

[查看说明与截图](_192_Learn_PortfolioVaR/README.md)

### 193 · Learn.PredictiveMaintenance

`_193_Learn_PredictiveMaintenance` — Learn.PredictiveMaintenance (320 synthetic machine records). 算法： regression on telemetry with a held-out MAE / RMSE / R2 report.

[查看说明与截图](_193_Learn_PredictiveMaintenance/README.md)

### 194 · Learn.PricingElasticity

`_194_Learn_PricingElasticity` — Learn.PricingElasticity (synthetic price/units observations). 算法： log-log demand fit, point elasticity, revenue optimum.

[查看说明与截图](_194_Learn_PricingElasticity/README.md)

### 195 · Learn.ProcessCapability

`_195_Learn_ProcessCapability` — Learn.ProcessCapability (synthetic part measurements with drift). 算法： Cp / Cpk / Ppk, expected PPM and 3-sigma control limits.

[查看说明与截图](_195_Learn_ProcessCapability/README.md)

### 196 · Learn.QualityInspection

`_196_Learn_QualityInspection` — Learn.QualityInspection (synthetic part images, 3 defect classes). 算法： HOG features plus multi-class classification, with a centroid baseline.

[查看说明与截图](_196_Learn_QualityInspection/README.md)

### 197 · Learn.Recommend

`_197_Learn_Recommend` — Learn.Recommend (synthetic retail rating matrix). 算法： item-CF, user-CF, SVD and hybrid ranking on one held-out split.

[查看说明与截图](_197_Learn_Recommend/README.md)

### 198 · Learn.RecommendMovies

`_198_Learn_RecommendMovies` — Learn.RecommendMovies (synthetic movie rating matrix). 算法： item-CF, SVD factors and popularity blend on one held-out split.

[查看说明与截图](_198_Learn_RecommendMovies/README.md)

### 199 · Learn.RecommendNews

`_199_Learn_RecommendNews` — Learn.RecommendNews (synthetic reading events over a small catalogue). 算法： TF-IDF content ranker against a popularity baseline, plus cold start.

[查看说明与截图](_199_Learn_RecommendNews/README.md)

### 200 · Learn.RouteOptimizer

`_200_Learn_RouteOptimizer` — Learn.RouteOptimizer (synthetic depot and stops). 算法： nearest neighbour construction followed by 2-opt local search.

[查看说明与截图](_200_Learn_RouteOptimizer/README.md)

### 201 · Learn.SafetyStock

`_201_Learn_SafetyStock` — Learn.SafetyStock (synthetic daily demand with seasonality). 算法： z-based safety stock, EOQ, reorder point and fill-rate back-test.

[查看说明与截图](_201_Learn_SafetyStock/README.md)

### 202 · Learn.SentimentClassifier

`_202_Learn_SentimentClassifier` — Learn.SentimentClassifier (synthetic labelled review corpus). 算法： TF-IDF logistic regression, training-only vocabulary and IDF.

[查看说明与截图](_202_Learn_SentimentClassifier/README.md)

### 203 · Learn.SpamFilter

`_203_Learn_SpamFilter` — Learn.SpamFilter (180 training mails, 60 test mails). 算法： multinomial naive Bayes over a training-only vocabulary.

[查看说明与截图](_203_Learn_SpamFilter/README.md)

### 204 · Learn.SurvivalChurn

`_204_Learn_SurvivalChurn` — Learn.SurvivalChurn (3 synthetic cohorts, 12 months of retention). 算法： Kaplan-Meier survival curves plus a log-rank comparison.

[查看说明与截图](_204_Learn_SurvivalChurn/README.md)

### 205 · Learn.SVMKernelLab

`_205_Learn_SVMKernelLab` — Learn.SVMKernelLab (160 concentric-ring samples). 算法： C-SVM with linear and RBF kernels from Z.Learn.SVM.

[查看说明与截图](_205_Learn_SVMKernelLab/README.md)

### 206 · Learn.LDAClassifier

`_206_Learn_LDAClassifier` — Learn.LDAClassifier (3 classes, 60 points per class). 算法： multiclass FisherLDAN from Z.Learn, nearest-centroid decision rule.

[查看说明与截图](_206_Learn_LDAClassifier/README.md)

### 207 · Learn.FFTSpectrum

`_207_Learn_FFTSpectrum` — Learn.FFTSpectrum (1024 samples, three off-bin tones plus noise). 算法： FFTR1D from Z.Learn, peak search and noise-floor estimate.

[查看说明与截图](_207_Learn_FFTSpectrum/README.md)

### 208 · Learn.StatsTestLab

`_208_Learn_StatsTestLab` — Learn.StatsTestLab (two synthetic samples, 120 observations each). 算法： t test, Mann-Whitney U, variance test and Jarque-Bera from Z.Learn.

[查看说明与截图](_208_Learn_StatsTestLab/README.md)

### 209 · Learn.DistortionCalibration

`_209_Learn_DistortionCalibration` — Learn.DistortionCalibration (synthetic dot-grid and ring target). 算法： polynomial forward-radius fit followed by a radial inverse warp.

[查看说明与截图](_209_Learn_DistortionCalibration/README.md)

### 210 · Learn.PCAImageCompression

`_210_Learn_PCAImageCompression` — Learn.PCAImageCompression (96 x 96 target, 8 x 8 patches). 算法： PCABuildBasis on patches with overlap-averaged reconstruction.

[查看说明与截图](_210_Learn_PCAImageCompression/README.md)

### 211 · Learn.SpectralClustering

`_211_Learn_SpectralClustering` — Learn.SpectralClustering (two interleaving moons, 160 points). 算法： symmetric kNN graph, normalized Laplacian, SMatrixEVD, KMeans.

[查看说明与截图](_211_Learn_SpectralClustering/README.md)

### 212 · Learn.OptimizationPath

`_212_Learn_OptimizationPath` — Learn.OptimizationPath (Rosenbrock valley, Levenberg-Marquardt). 算法： Z.Learn MinLM with analytic gradient and Hessian.

[查看说明与截图](_212_Learn_OptimizationPath/README.md)

### 213 · Learn.HOGFeatureLab

`_213_Learn_HOGFeatureLab` — Learn.HOGFeatureLab (96 x 96 synthetic target, 8 x 8 cells). 算法： per-cell signed / unsigned gradient histograms from THOGTable.

[查看说明与截图](_213_Learn_HOGFeatureLab/README.md)

### 214 · Learn.DistributionFit

`_214_Learn_DistributionFit` — Learn.DistributionFit (contaminated normal sample, fixed seed).

[查看说明与截图](_214_Learn_DistributionFit/README.md)

### 215 · Learn.ChiSquareIndependence

`_215_Learn_ChiSquareIndependence` — Learn.ChiSquareIndependence (3 x 4 contingency table). 算法： Pearson chi-square, df=(r-1)(c-1), tail from ChiSquareCDistribution.

[查看说明与截图](_215_Learn_ChiSquareIndependence/README.md)

### 216 · Learn.LatentSemanticAnalysis

`_216_Learn_LatentSemanticAnalysis` — Learn.LatentSemanticAnalysis (10 documents x 12 terms). 算法： Z.Learn RMatrixSVD, rank-3 LSA, rank-k reconstruction error.

[查看说明与截图](_216_Learn_LatentSemanticAnalysis/README.md)
