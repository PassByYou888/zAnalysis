# Learn_Demo — Lazarus 示例套件

Z.Learn.* 统计学习与机器学习演示：PageRank、异常检测、分类、聚类、回归、降维与最优化器等。

本套件在当前平台共收录 38 台 demo，每台都有独立的 `README.md` 与 `screenshot.jpg`；上层的 [demo/README.md](../../README.md) 汇总全部 5 套，仓库根目录的 [README.md](../../../README.md) 底部铺开了全部截图。

## 生成工程与编译

本套件用 PascalMake 脚本 `pmmake.pms` 维护全部 `.dpr/.dproj` 或 `.lpr/.lpi` 工程文件，单元路径全部相对化，不依赖机器上的全局库路径。在本目录执行：

```
pmmake pmmake.pms --build --mode=Release
```

脚本会枚举 `_*\*.lpr`，对缺失工程生成、对已有工程按脚本矫正；可执行文件输出到套件下的 `Binary/`，中间文件输出到 `Temp/lib/`（均不入库）。

## 示例索引

### 178 · Learn.PageRank

`_178_Learn_PageRank` — Learn.PageRank (16-node influence graph). 算法： Z.Learn.PageRank power iteration, damping 0.85, 1e-9 tolerance.

[查看说明与截图](_178_Learn_PageRank/README.md)

### 179 · Learn.AnomalyDetection

`_179_Learn_AnomalyDetection` — Learn.AnomalyDetection (One-Class SVM on a 2-D sensor cloud). 算法： Z.Learn.SVM TrainOneClassSVM (RBF), nu 0.05, gamma 0.60, rho recalibrated on held-out normals.

[查看说明与截图](_179_Learn_AnomalyDetection/README.md)


### 181 · Learn.ChurnScoring

`_181_Learn_ChurnScoring` — Learn.ChurnScoring (700 synthetic subscribers, logit propensity). 算法： Z.Learn logit classifier, stratified 70/30 split, top-20% contact budget.

[查看说明与截图](_181_Learn_ChurnScoring/README.md)

### 182 · Learn.CreditScoring

`_182_Learn_CreditScoring` — Learn.CreditScoring (800 synthetic applicants, 5-D default model). 算法： Z.Learn ltLogit, stratified 70/30 split, F1 operating point plus KS annotation.

[查看说明与截图](_182_Learn_CreditScoring/README.md)

### 183 · Learn.DemandForecast

`_183_Learn_DemandForecast` — Learn.DemandForecast (730 synthetic days, 12 seasonal features). 算法： Z.Learn ltLBFGS regression, chronological 540/190 split, seasonal-naive baseline.

[查看说明与截图](_183_Learn_DemandForecast/README.md)

### 184 · Learn.DocumentClustering

`_184_Learn_DocumentClustering` — Learn.DocumentClustering (480 synthetic tickets, 6 planted topics). 算法： TF-IDF + L2 rows, Z.Learn KMeans++ (8 restarts), Z.Learn PCA for the 2-D view.

[查看说明与截图](_184_Learn_DocumentClustering/README.md)

### 185 · Learn.FormulaLab

`_185_Learn_FormulaLab` — Learn.FormulaLab (24 sampled points, cubic fit with holdout). 算法： Z.Learn.Formula ParseXYSeries / FitFormula / EvaluateFormulaSet.

[查看说明与截图](_185_Learn_FormulaLab/README.md)

### 186 · Learn.FraudScoring

`_186_Learn_FraudScoring` — Learn.FraudScoring (1400 synthetic payments, 6 transaction features). 算法： Z.Learn logit, threshold chosen on the training cost curve, PR-AUC on the holdout.

[查看说明与截图](_186_Learn_FraudScoring/README.md)

### 187 · Learn.GameDecisionTree

`_187_Learn_GameDecisionTree` — Learn.GameDecisionTree (1800 tactical samples, 5 actions, CART tree). 算法： Z.Learn.DecisionTree fit, leaf posterior blended with a tactical utility model,

[查看说明与截图](_187_Learn_GameDecisionTree/README.md)

### 188 · Learn.GeoHotspotDBSCAN

`_188_Learn_GeoHotspotDBSCAN` — Learn.GeoHotspotDBSCAN (560 GPS points, 4 planted hotspots plus noise). 算法： Z.Learn.DBSCAN, eps = 350 m in local metric coordinates, min points = 8.

[查看说明与截图](_188_Learn_GeoHotspotDBSCAN/README.md)

### 189 · Learn.ImageRetrieval

`_189_Learn_ImageRetrieval` — Learn.ImageRetrieval (synthetic cards with six geometric symbols). 算法： Z.Learn.SIFT descriptors, Z.Learn.KDTree voting, one-to-one matcher inliers.

[查看说明与截图](_189_Learn_ImageRetrieval/README.md)

### 190 · Learn.LogisticsKDTree

`_190_Learn_LogisticsKDTree` — Learn.LogisticsKDTree (96 facilities, 600 deliveries, 6 hubs). 算法： Z.Learn.KDTree on an equirectangular projection, validated against Haversine.

[查看说明与截图](_190_Learn_LogisticsKDTree/README.md)

### 191 · Learn.MarketBasket

`_191_Learn_MarketBasket` — Learn.MarketBasket (650 synthetic baskets, 14 items). 算法： Z.Learn.AssociationRules, support / confidence / lift ranking.

[查看说明与截图](_191_Learn_MarketBasket/README.md)

### 192 · Learn.PortfolioVaR

`_192_Learn_PortfolioVaR` — Learn.PortfolioVaR (500 days, 4 correlated assets, 1,000,000 notional). 算法： historical and Gaussian VaR/CVaR, w_i * Cov(r_i, r_p) / Var(r_p) risk split.

[查看说明与截图](_192_Learn_PortfolioVaR/README.md)

### 193 · Learn.PredictiveMaintenance

`_193_Learn_PredictiveMaintenance` — Learn.PredictiveMaintenance (vibration / temperature / load -> RUL). 算法： Z.Learn regression on a chronological 75/25 split (no lifetime leakage).

[查看说明与截图](_193_Learn_PredictiveMaintenance/README.md)

### 194 · Learn.PricingElasticity

`_194_Learn_PricingElasticity` — Learn.PricingElasticity (56 price/demand observations). 算法： Z.Learn.Formula quadratic demand fit, closed-form revenue vertex.

[查看说明与截图](_194_Learn_PricingElasticity/README.md)

### 195 · Learn.ProcessCapability

`_195_Learn_ProcessCapability` — Learn.ProcessCapability (240 parts, LSL 9.40 / target 10.00 / USL 10.60). 算法： within and overall sigma, normal-tail expected PPM, Cp/Cpk/Pp/Ppk.

[查看说明与截图](_195_Learn_ProcessCapability/README.md)

### 196 · Learn.QualityInspection

`_196_Learn_QualityInspection` — Learn.QualityInspection (synthetic parts: OK / Scratch / Stain). 算法： 6x6 HOG grid flattened to a spatial vector, one-vs-one linear SVM.

[查看说明与截图](_196_Learn_QualityInspection/README.md)

### 197 · Learn.Recommend

`_197_Learn_Recommend` — Learn.Recommend (120 users, 40 items, 5 categories). 算法： Z.Learn.Recommend collaborative and content/popularity blends.

[查看说明与截图](_197_Learn_Recommend/README.md)

### 198 · Learn.RecommendMovies

`_198_Learn_RecommendMovies` — Learn.RecommendMovies (150 users, 60 titles, 6 genres). 算法： Z.Learn.Recommend collaborative channel plus genre content channel.

[查看说明与截图](_198_Learn_RecommendMovies/README.md)

### 199 · Learn.RecommendNews

`_199_Learn_RecommendNews` — Learn.RecommendNews (90 readers, 80 stories, 8 topics). 算法： Z.Learn.Recommend content ranking compared with a popularity baseline.

[查看说明与截图](_199_Learn_RecommendNews/README.md)

### 200 · Learn.RouteOptimizer

`_200_Learn_RouteOptimizer` — Learn.RouteOptimizer (14 stops, nearest neighbour plus 2-opt). 算法： Z.Learn.TSP nearest-neighbour seed, 2-opt improvement passes.

[查看说明与截图](_200_Learn_RouteOptimizer/README.md)

### 201 · Learn.SafetyStock

`_201_Learn_SafetyStock` — Learn.SafetyStock (365 days of synthetic demand, 95% target service). 算法： empirical demand, normal z-quantile, safety stock + EOQ + reorder point.

[查看说明与截图](_201_Learn_SafetyStock/README.md)

### 202 · Learn.SentimentClassifier

`_202_Learn_SentimentClassifier` — Learn.SentimentClassifier (800 synthetic reviews, TF-IDF + logistic loss). 算法： sublinear TF, smooth IDF, L2 rows, Z.Learn logistic regression.

[查看说明与截图](_202_Learn_SentimentClassifier/README.md)

### 203 · Learn.SpamFilter

`_203_Learn_SpamFilter` — Learn.SpamFilter (180 training and 60 test messages). 算法： Z.Learn.TextBayes multinomial naive Bayes with token evidence ranking.

[查看说明与截图](_203_Learn_SpamFilter/README.md)

### 204 · Learn.SurvivalChurn

`_204_Learn_SurvivalChurn` — Learn.SurvivalChurn (3 cohorts x 120 users, 12 monthly periods). 算法： Z.Learn.Survival Kaplan-Meier estimates with right censoring.

[查看说明与截图](_204_Learn_SurvivalChurn/README.md)

### 205 · Learn.SVMKernelLab

`_205_Learn_SVMKernelLab` — Learn.SVMKernelLab (160 concentric-ring samples). 算法： Z.Learn.SVM linear kernel versus RBF kernel on one shared budget.

[查看说明与截图](_205_Learn_SVMKernelLab/README.md)

### 206 · Learn.LDAClassifier

`_206_Learn_LDAClassifier` — Learn.LDAClassifier (3 classes, 60 points per class). 算法： multiclass FisherLDAN from Z.Learn, nearest-centroid decision rule.

[查看说明与截图](_206_Learn_LDAClassifier/README.md)

### 207 · Learn.FFTSpectrum

`_207_Learn_FFTSpectrum` — Learn.FFTSpectrum (1024 samples, three off-bin tones plus noise). 算法： FFTR1D and AbsComplex from Z.Learn, peak search on both spectra.

[查看说明与截图](_207_Learn_FFTSpectrum/README.md)

### 208 · Learn.StatsTestLab

`_208_Learn_StatsTestLab` — Learn.StatsTestLab (two samples of 120 observations).

[查看说明与截图](_208_Learn_StatsTestLab/README.md)

### 209 · Learn.DistortionCalibration

`_209_Learn_DistortionCalibration` — Learn.DistortionCalibration (synthetic dot-grid and ring target). 算法： polynomial radial model fitted from calibration pairs, inverse warp applied.

[查看说明与截图](_209_Learn_DistortionCalibration/README.md)

### 210 · Learn.PCAImageCompression

`_210_Learn_PCAImageCompression` — Learn.PCAImageCompression (overlapping 8x8 patches, 64-D basis).

[查看说明与截图](_210_Learn_PCAImageCompression/README.md)

### 211 · Learn.SpectralClustering

`_211_Learn_SpectralClustering` — Learn.SpectralClustering (160 points, two interleaved moons). 算法： kNN graph, symmetric normalised Laplacian, SMatrixEVD, KMeans labelling.

[查看说明与截图](_211_Learn_SpectralClustering/README.md)

### 212 · Learn.OptimizationPath

`_212_Learn_OptimizationPath` — Learn.OptimizationPath (Levenberg-Marquardt on the Rosenbrock function).

[查看说明与截图](_212_Learn_OptimizationPath/README.md)

### 213 · Learn.HOGFeatureLab

`_213_Learn_HOGFeatureLab` — Learn.HOGFeatureLab (synthetic gradient target, 14x14 cells, 18 bins).

[查看说明与截图](_213_Learn_HOGFeatureLab/README.md)

### 214 · Learn.DistributionFit

`_214_Learn_DistributionFit` — Learn.DistributionFit (heavy-tailed sample, fixed seed). 算法： moment-matched normal versus grid-searched t, Kolmogorov-Smirnov distance.

[查看说明与截图](_214_Learn_DistributionFit/README.md)

### 215 · Learn.ChiSquareIndependence

`_215_Learn_ChiSquareIndependence` — Learn.ChiSquareIndependence (3 x 4 contingency table). 算法： Pearson chi-square, Z.Learn ChiSquareCDistribution for the p value, Cramer V.

[查看说明与截图](_215_Learn_ChiSquareIndependence/README.md)

### 216 · Learn.LatentSemanticAnalysis

`_216_Learn_LatentSemanticAnalysis` — Learn.LatentSemanticAnalysis (term-document matrix, rank-3 truncation).

[查看说明与截图](_216_Learn_LatentSemanticAnalysis/README.md)
