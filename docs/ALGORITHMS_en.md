# zAnalysis — Algorithms & Solutions Reference (English Summary)

> Applies to the 2026-12-20 rebuilt release (v2.0.0). Every unit count, type name and API name below was extracted from the source tree in this repository. The full Chinese reference with per-unit tables is [ALGORITHMS.md](ALGORITHMS.md).

## 1. At a glance

| Layer | Location | Size | Role |
|---|---|---:|---|
| Core runtime | `Source/` | 131 top-level files (57 units, 48 `.inc`, 21 unit docs) | strings, streams, containers, expressions, JSON/DFE, geometry, motion, compression, crypto, threading |
| Statistics / learning / optimisation | `Source/Learn/` | 187 files (142 units, 45 `.inc`) | linear algebra, distributions and tests, fitting, regression, ML, 45 NLOPT algorithms, industry kits |
| Industry solutions | `Source/Learn/Z.Industry.*` + 8 domain units | 79 + 8 units | pixel/text in, verdict/cost/money out: vision QC, textile, paper, steel, energy, manufacturing, logistics, retail, support, finance |
| Computer vision | `Source/Render/Z.MemoryRaster.CVTOOL.*` | 60 units | filters, edges, features, geometry, calibration, segmentation, optical flow, templates, barcodes/QR |
| Charts | `Source/Render/Z.DrawEngine.Chart.*` | 32 units, 85 series classes | 2D statistical charts, hierarchy/flow, 3D bars/discs/surfaces/scatter, chart recipes, dashboards, ScriptBoard |
| Z rendering engine | rest of `Source/Render/` | 487 files | raster `Z.MemoryRaster`, AGG vector rasteriser, PNG/JPEG/JPEG-LS/WEBP/Motion codecs, morphology, fonts, DrawEngine + UI, 3D scene, FMX/VCL/LCL-OpenGL hosts |

Pure Pascal, no third-party dependencies, Delphi + FPC (Lazarus), cross-platform and parallel.

## 2. Core foundation (`Source/`)

- **Strings / memory / containers**: `Z.Core`, `Z.PascalStrings`, `Z.UPascalStrings`, `Z.UnicodeMixedLib`, `Z.MemoryStream`, `Z.FragmentBuffer`, `Z.ListEngine`, `Z.HashList.Templet`, `Z.Matched.Templet`, `Z.Line2D.Templet`, `Z.HashHours/Minutes.Templet`, `Z.TextDataEngine`, `Z.Number`, `Z.Int128`.
- **Expression / parsing / data**: `Z.Expression`, `Z.Expression.Sequence`, `Z.Parsing`, `Z.Json`, `Z.Delphi.JsonDataObjects`, `Z.DFE`, `Z.OpCode`.
- **Geometry / motion**: `Z.Geometry.Low`, `Z.Geometry.Rotation`, `Z.Geometry2D`, `Z.Geometry3D`, `Z.MovementEngine`, `Z.BulletMovementEngine`, `Z.Opti_Distance_D/S`.
- **Compression / crypto**: `Z.Compress`, `Z.LZ4_Pas`, `Z.Snappy_Pas`, `Z.Cipher`, `Z.AES`, `Z.MD5`, `Z.Int128`.
- **Scheduling and diagnostics**: `Z.IOThread`, `Z.Cadencer`, `Z.Notify`, `Z.LinearAction`, `Z.Instance.Tool`, `Z.ShellRunner`, `Z.Status`, `Z.Diagnostics`.

## 3. Linear algebra & numerics (`Z.Learn.pas` + `*.inc`)

- Dense BLAS/ABLAS, complex arithmetic, vector/matrix norms; LU/LUP, Cholesky (SPD/HPD), QR/LQ/Householder, Hessenberg reduction, bidiagonalisation, SVD (`RMatrixBDSVD`, `RMatrixSVD`), EVD (symmetric, non-symmetric, tridiagonal, complex Hermitian), Schur (`RMatrixSchur`).
- Dense solvers (real/complex/SPD/HPD, least squares), safe solve, condition-number estimators (`RCond*`), thresholded safety.
- Random numbers `HQRND*` (uniform/normal/exponential), random matrix generator `matgen.inc`.
- FFT (`FFTC1D/FFTR1D`/inverse) and `FHT` real FFT plans.
- Gauss quadrature: Legendre, Jacobi, Laguerre, Hermite, Lobatto, Radau, Gauss-Kronrod.
- Iterative engines: `MinLBFGS`, Levenberg–Marquardt (`minlm.inc`), `linmin.inc`; base functions `Gamma`, `LnGamma`, `Log1P`, `ExpM1`, `CosM1`, `Pythag2`, `XFastPow`.

## 4. Statistics

- **Descriptive**: moments, ADev, median, percentile, local patch statistics, `Z.Learn.Texture` (33 texture statistics), `Z.Industry.Common` primitives (sum, mean, variance, std-dev, min/max, range, median, quantile, moving range).
- **Distributions**: Normal (+Erf/ErfC/InvErf), Binomial, Chi-square, F, Student-t, Incomplete Beta, Gamma/Incomplete Gamma, Poisson — PDF, CDF, inverse CDF.
- **Hypothesis tests**: one-sample sign, one-sample variance (chi-square), F-test, one-/two-sample and unequal-variance t-tests, Pearson/Spearman correlation with significance, Mann-Whitney U, Wilcoxon signed-rank, Jarque-Bera normality.
- **SPC & metrology** (`Z.Industry.SPC`, `VisionMeasure`, `LabTrend`): I-MR, Xbar-R, P charts; Western Electric-style rule flags; Cp/Cpk capability; GR&R; sub-pixel edges; trend vs reference band.
- **Time series / prediction / survival**: `Periodic` (period detection, phase fit, comb scores), Croston intermittent demand + seasonal index + safety stock + EOQ + price elasticity r² + ABC + basket lift (`RetailOps`), inventory models (`Inventory`), Kaplan-Meier + Log-Rank (`Survival`), Beta-Binomial A/B tests (`BayesAB`), forecasting attribution (`LoadDev`), Erlang queue staffing (`QueueStaff`).
- **Distance / similarity**: Euclidean, Minkowski, Manhattan, Hamming, Pearson/Spearman memory search, silhouette.

## 5. Curve fitting & interpolation

| Family | API |
|---|---|
| Linear least squares | `LSFitLinear`, `LSFitLinearW`, `LSFitLinearWC`, `LSFitLinearC` |
| Nonlinear least squares | `LSFitNonlinearWFG/FG/WFGH/FGH`, `LSFitNonlinearIteration` |
| Polynomial | `PolynomialFit/WC`; bases `EqDist`, Chebyshev 1st/2nd kind; `PolynomialCalc*` |
| Barycentric rational | `BarycentricFitFloaterHormann/WC`, `BarycentricCalc` |
| Splines | build Linear / Cubic / Catmull-Rom / Hermite / Akima; `Spline1DFitCubicWC`, `Spline1DFitHermiteWC`; `Spline1DCalc`, `Spline1DDiff`, `Spline1DIntegrate` |
| Formula fitting | `Z.Learn.Formula`: `FitFormula`, `EvaluateFormula`, `BuildFormulaText`, `BuildExcelFormula` |
| Distortion calibration | `Z.Learn.Distortion`: `BuildDistortionModel_Polynomial`, `ProcessDistortionRaster_Polynomial` |

Industry kits add domain fits: coating areal density, cold-chain temperature, DMA leak, dye spectrum, PUE curve, PV cleaning loss, wind power curve + AEP, effluent ammonia forecast, corrugated flute fit, roller-mark period.

## 6. Regression

- **OLS** (`LSFitLinear*`) one/multi-variable, weighted, constrained; unified `CreateRegression` in `Z.Learn`.
- **Nonlinear regression**: `LSFitNonlinear*`, LM (`ltLM`, `_MT`, ensembles), L-BFGS (`ltLBFGS`, `_MT`, `_MT_Mod`, ensembles), Monte-Carlo CV (`ltMonteCarlo`).
- **Logistic regression**: scorecard binning + WOE + `FitLogistic` + scaling (`Z.Industry.CreditScore`), `ltLogit`; multinomial logit `MNLTrainH` in `logit.inc`.
- **Discriminant / projection**: Fisher LDA (`LDA.inc`), PCA (`PCA.inc`).
- **Regularisation / ensembles**: weighted & constrained LS, `ltLBFGS_MT_Mod`, bagging/LM/LBFGS ensembles (`trainEnsemble.inc`).
- **Model evaluation**: `CrossValidateTrainer`, `KFoldCV`, RMSE/avg-error/rel-error/CE metrics; AUC, Gini, KS, PSI, binning validity for scorecards.

## 7. Machine learning, classification, clustering, decision intelligence

- **Neighbours**: `Z.Learn.KDTree`, `FastKDTree*` (C/D/E/I8/I16/I32/I64/S; dimensions 1–24, 48, 52 … 1024), nearest-K search, candidate pools, matrix batch search; `ltKDT`.
- **Clustering**: K-Means (`Z.Learn.KM`, `ltKM`, CVTOOL KMeans quantisation), DBSCAN with silhouette, auto/k-means cluster helpers, PCA projection.
- **Trees & forests**: CART (`DecisionTree`: Gini, Fit/Predict/Explain), random decision forest (`DFBuildRandomDecisionForest`, `ltForest`).
- **SVM**: C-SVC, Nu-SVC, multiclass, SVR, One-Class SVM, cross-validation, robustness tests (`Z.Learn.SVM`).
- **MLP**: 0/1/2 hidden layers, binary (B0–B2), regression (R0–R2), classification (C0–C2); LM / L-BFGS / Monte-Carlo training; K-fold CV; ensembles with bagging; full error metrics (`trainbase.inc`, `train.inc`, `trainEnsemble.inc`).
- **Naive Bayes**: multinomial text Bayes with CJK tokenisation (`TextBayes`), ticket triage with calibration (`SupportTriage`).
- **Graph / recommendation / rules / routing**: PageRank power iteration; recommender with ItemCF, SVD and implicit-feedback SVD, content affinity, cold start, evaluation (`Recommend`); Apriori 1–3 itemsets (`AssociationRules`); nearest-neighbour + 2-opt TSP (`TSP`).
- **Features**: SIFT pyramid/keypoints/descriptors/Lowe matching (`SIFT`), HOG (`Z.MemoryRaster.Histogram`), patch statistics (`Patch`), 33 texture features (`Texture`).

## 8. Optimisation

- **Built-in**: L-BFGS, Levenberg–Marquardt, `linmin`, MLP training optimisers.
- **NLOPT**: façade `TNloptOpt` + 24 sub-units exposing **45 algorithm values** in `TNloptAlgorithm`, enumeration values equal to nlopt's C constants:
  - Global DIRECT family: `GN_DIRECT`, `_L`, `_L_RAND`, `_NOSCAL`, `_L_NOSCAL`, `_L_RAND_NOSCAL`, `GN_ORIG_DIRECT`, `GN_ORIG_DIRECT_L`.
  - Global stochastic: `GD_STOGO`, `GD_STOGO_RAND`, `GN_CRS2_LM`, `GN_ISRES`, `GN_ESCH`, `GN_AGS`.
  - Global+local hybrids: `GN_MLSL`, `GD_MLSL`, `GN_MLSL_LDS`, `GD_MLSL_LDS`, `G_MLSL`, `G_MLSL_LDS`.
  - Derivative-free local: `LN_NELDERMEAD`, `LN_SBPLX`, `LN_PRAXIS`, `LN_COBYLA`, `LN_BOBYQA`, `LN_NEWUOA`, `LN_NEWUOA_BOUND`.
  - Gradient-based local: `LD_LBFGS`, `LD_LBFGS_NOCEDAL`, `LD_VAR1`, `LD_VAR2`, `LD_TNEWTON` (+ `_RESTART`, `_PRECOND`, `_PRECOND_RESTART`), `LD_MMA`, `LD_CCSAQ`, `LD_SLSQP`.
  - Augmented-Lagrangian wrappers: `LN_AUGLAG`, `LD_AUGLAG`, `LN_AUGLAG_EQ`, `LD_AUGLAG_EQ`, `AUGLAG`, `AUGLAG_EQ`.
  - Plus Luksan PLIP/PLIS/PNET/Subs units, Sobol low-discrepancy sequences and the algo→key tables in `Types`.
- **Operations research models**: EOQ / safety stock / reorder point, economic lot size with changeover, warehouse tour & slotting, TSP + dispatch sequencing, one-dimensional nesting, price elasticity & optimal discount, Weibull maintenance interval, cash flow / inventory turns, energy time-of-use and peak shaving, pump duty, wind AEP, PV cleaning ROI, queue staffing.

## 9. CVTools — `Z.MemoryRaster.CVTOOL.*` (60 units)

| Area | Units | Highlights |
|---|---|---|
| Pixel / arithmetic / stats | Base, Arithmetic, Channels, LUT, Normalize, CoreExtra, Stats | add/sub/absdiff/weighted/min/max/bitwise/compare; split/merge/swap; min-max-loc, mean-std-dev, norms, EMD, reduce/sort/accumulate |
| Colour & histogram | Color, HLS, Threshold, Histogram, Clahe | RGB↔HSV/HLS, in-range, global/adaptive/Otsu/triangle threshold, calc/mask/equalize/normalize/back-project/compare histograms, CLAHE |
| Filtering & borders | Blur, Gaussian, Bilateral, Filter2D, FilterExtra, Border, Photo | box/median/Gaussian/bilateral, separable & sqr-box, Gabor kernels/filter, copy-make-border, non-local-means denoise, seamless clone, illumination/colour/texture change |
| Edges / geometry | Deriv, Canny, Pyr, Remap, Resize, Geometry, GeometryExtra, Warp, WarpPolar | Sobel/Laplacian, Canny, pyramids, remap, resize, flip/transpose, rotate/concat/crop, affine & perspective matrices and warps, log-polar warp |
| Corners | Corner, CornerExtra | Harris, min-eigenvalue, GoodFeaturesToTrack, sub-pixel refinement, pre-corner detect |
| Keypoints & descriptors | Sift, Surf, Orb, Brisk, Fast, Features, HOG | SIFT/SURF/ORB/BRISK/FAST detect & compute, L2 matching, descriptor distance, HOG descriptor/grid |
| Geometry & calibration | Homography, Calib3D, Contours, Shape, Moments, MatchShapes | find homography, affine 2D / partial affine, Rodrigues, project/undistort points; contour area/perimeter/bbox/centroid/convex hull/defects/polygon approx/point-in-polygon; min circle/rotated rect/fit line/fit ellipse/min triangle; Hu moments, shape matching |
| Components & blobs | ConnectedComponents, BlobDetector, DistanceTransform, FloodFill | labels & stats, blob detector, distance transform, flood fill |
| Morphology | Morph, Mser | rect/cross/ellipse/custom structuring elements, erode/dilate/open/close/gradient/top-hat/black-hat, MSER |
| Segmentation | Segmentation, GrabCut, Threshold, Contours | watershed, pyramidal mean-shift, GrabCut mask/extract/raster |
| Detection & registration | Hough, TemplateMatch, OpticalFlow, PhaseCorrelate | circles/lines/probabilistic lines; SQDIFF/CCORR/CCOEFF normalised template matching; pyramidal LK, dense LK, Farneback; phase correlation |
| Statistical | Statistical, KMeans | PCA/SVD compute/project/back-project, mean/eigen-values/vectors/U/S/Vt, reconstruct, linear system solve, matrix inverse; 1-D KMeans and colour quantisation |
| Codes & restoration | Barcode, QRCode, Inpaint, Photo | 1-D barcode line/plane decode; QR grid/plane decode/encode; inpainting |

Extras: `MorphologyExpression` (DSL), `MorphologyBinaryzation`, `Morphomatics`, `MorphologySegmentation` (BuildGeometry V1/V2), `DocumentTextDetector`, `SigmaGaussian`.

## 10. Charts — `Z.DrawEngine.Chart.*` (32 units, 85 series classes)

- **2D**: line; area; bar family (bar, pareto, lollipop, diverging, stack100, gantt); pie, gauge, progress ring; scatter, bubble; histogram; box group; candle & OHLC; error bar; heatmap; ROC; composite group (waterfall, dumbbell, bullet, grouped, violin, beeswarm, hexbin, range-area, slope); hierarchy/flow (multi-column, radar, stream-graph, area100, mekko, cluster, chord, radial bar, rose, treemap, funnel, pyramid, sankey, sunburst, bump, parallel).
- **3D**: depth frame + grid3D; disc3D (pie, donut, funnel, gauge); solid3D (bar, stack100, pyramid, bars, waterfall, voxel); projected 3D (bar, stack100, cylinder, cone, pyramid, bars, waterfall, voxel, funnel); projected disc (disc, donut, gauge); surface3D (area, ribbon, matrix, surface, mesh, contour, ridge, cloud, scatter — each with 3D and projected variants); camera, projection mode, light, fog, near-plane clipping, back-face culling.
- **Engine**: `TChart` façade, axes/scales/ticks, themes, stacks, range, data table, series registry, legend, reference lines/annotations, dashboard `TChartBoard` with KPI/memo cells.
- **Chart.Learn recipes**: correlation, normal, describe, KMeans, SPC, survival, log-rank, Xbar, elbow, pareto, trend.
- **ScriptChart**: chart script, chart document, Markdown board; `ScriptBoard` kinds `script`, `learn`, `diagram`, `spark` plus registered series kinds and `kpi` / `sparkline` windows.

## 11. Z rendering engine (`Source/Render/`)

- **Raster `Z.MemoryRaster`**: pixel formats RGBA/BGRA/ARGB/ABGR/RGB24/BGR24/Gray8/RGB555/RGB565/Alpha32/Cubl32 (plain/Pre/Gamma); drawing, sampling, blending, clipping, sequences, font raster (`TFontRaster`, `.RES`/`.zFont`); internal formats ZLib/Deflate/BRRC/YV12/HalfYUV/QuartYUV; morphology family; document text detector.
- **Codecs**: PNG (all colour types, 1/2/4/8/16-bit, Adam7, 5 filters, deflate levels); JPEG (baseline/progressive/extended/lossless, YCbCr/Gray/CMYK/YCCK/RGB, scaled decode 1/2·1/4·1/8); JPEG-LS (`Z.JLS.*`, LOCO-I + Golomb + run mode, lossless/near-lossless, 8/16-bit, 3 interleavings); WEBP (VP8 lossy, VP8L lossless, alpha, container, encoder); Motion; Y4M/H264 IO.
- **AGG**: full Pascal port of AGG 2.4 — 133 units + 24 pixel-format `.inc`: path storage, Bezier curves, converters (transform/curve/contour/dash/smooth), anti-aliased scanline rasteriser, cells, clipping, outline rasteriser, bin/U8/32-bit scanlines and spans, renderers, gradients, affine/perspective/bilinear transforms, gamma, rendering buffer, arrowheads.
- **DrawEngine & UI**: `Z.DrawEngine` (335 KB: canvas, layers, draw commands, text, vectors, shadows, blending, caches, animation, effects); `Z.DrawEngine.UI.*` 12 units (Core, App, Widgets, Window, List, Combo, Popup, Text, Image, Anim, Theme, Types); `Coord3D`, `Coord3D.Scene`, `Node` scene graph; `PictureViewer`, `BoxListTool`; ScriptChart family; 27 design docs under `Source/Render/知识库/`.
- **Hosts**: `DrawInterfaceInFMX` (4), `DrawInterfaceInVCL` (1), `LCL_Opengl` (4, OpenGL for Lazarus), `LCLDrawEngineControl` (2), `LCLDrawEngineImage` (2).

## 12. Industry solutions — `Z.Industry.*` (79 units)

All follow the same pattern: real photo/sensor data in → vision/statistical reading → physical/economic conversion → verdict and cost (`*Release`, `*Verdict`, `*Money`, `*Cost`). Each is exercised by an `Industry_Demo` program (187 demos in total).

- **General vision & metrology**: BatchVision (folder batch inspection, CSV), VisionMeasure (sub-pixel), Inspect (inspection economics / cut-off optimisation), DefectClass (HOG+SURF+SVM+confusion), Surface (24 coated-sheet patches, 4 defect families), PhotoAudit / RealShelf / Shelf (shelf photos → availability & money).
- **Textile & apparel**: Fabric, FabricDefect, FabricFast (real-time cascade), FabricLine, WeaveColor, WeaveGeom, Holes, DyeMatch (spectral recipe), CutNest (1-D nesting), Abrasive (grit distribution), RopeLay.
- **Paper, packaging, printing, coating**: Corrugated (flute geometry & crush), CorrPitch (five routes), Honeycomb, HoneyCore, Mesh, MeshOpen, Coating, Flash (injection-mould flash), Halftone, RollMark (which roller), TileJoint.
- **Steel, construction, aggregates**: SteelScratch, RebarCount, RebarEnds, Crack, CrackShape, CrackWidth, Gradation (sieve curve), GearContact.
- **Food & agriculture**: Rice (head rice), AppleGrade, FreshWaste, Cold / ColdChain.
- **Energy, water, environment, assets**: Energy (TOU + demand charge), PueOpt, WindCurve (fit + AEP), PvClean, PumpDuty, Dma (leak detection), Wwt (6-hour ammonia forecast), Dga (transformer gas), ColdChain.
- **Manufacturing, quality, supply chain, warehouse**: SPC, Changeover, PlantFlow, DowntimePareto, LoadDev, OrderBook, Promise, Inventory, Warehouse, DispatchSeq, QueueStaff, LabTrend, PartPick (NL spare-part picking), CustomsDoc.
- **Retail, service, HR, finance**: RetailOps, Pricing, MenuEng, Shelf/RealShelf, Recommend, SupportTriage, Ticket, TalentFit, CreditScore, YieldFunnel, PillCount.

Eight domain units sit beside them: `Z.Commerce.Growth` (funnel, GMV bridge, two-proportion A/B, sample size, power, RFM, CLV, CAC, payback, inventory turns, GMROI, sell-through, return rate), `Z.Cost.LlmPlan`, `Z.Finance.Performance` (stats, relative performance, Brinson attribution, historical VaR/CVaR, max drawdown, downside deviation), `Z.Insurance.Actuarial` (chain ladder, loss/expense/combined ratio, deductibles, excess loss, renewal), `Z.Ops.Manufacturing` (OEE, takt, line balance, MTBF/MTTR, availability, setup-aware lot size), `Z.Project.EVM` (earned value, critical path, delay damages, retention), `Z.SaaS.Subscription` (MRR bridge, Rule of 40, magic number, cohort retention), `Z.MemoryRaster.Histogram` (HOG).

## 13. Demo projects (`demo/`)

The `demo/` tree contains five runnable suites: 866 demos in total, 427 for Delphi and 439 for FPC / Lazarus. Every demo has its own `README.md` (purpose, source entry, build command) and `screenshot.jpg`; every suite has an index `README.md` and a `pmmake.pms` script. See `demo/README.md` for the overall guide and the "Full screenshot gallery" section of the root `README.md` for all 866 screenshots.

- **Render_Demo** (Delphi 107 / Lazarus 118): DrawEngine, raster, AGG, codecs, UI, 3D, charts and ScriptChart.
- **CVTool_Demo** (Delphi 78 / Lazarus 78): the 60 `Z.MemoryRaster.CVTOOL.*` computer-vision units.
- **Chart_Demo** (Delphi 17 / Lazarus 18): the `Z.DrawEngine.Chart.*` family (32 units, 85 series classes).
- **Learn_Demo** (Delphi 38 / Lazarus 38): `Z.Learn.*` including NLOPT, SVM, KDTree, recommendation and text Bayes.
- **Industry_Demo** (Delphi 187 / Lazarus 187): 79 `Z.Industry.*` units exercised by 187 industry scenarios.
- **Total**: 427 Delphi demos and 439 Lazarus demos, 866 in all.

These six suites are every demo under `<core-lib>\Demos` and `<core-lib>\Demo_FPC` that depends only on zAnalysis units. Other folders there belong to Sam3, laya, ffmpeg, ZNet, Nav, NLP, the script engine, networking and standalone media libraries and are intentionally not included. Build outputs (`Binary/`, `Binary/`, `Temp/`, `units/`, `__history/`) are excluded. Screenshots are compressed to 720 px wide JPEG; Delphi and Lazarus use their own captures, with a few missing captures generated at runtime or borrowed from the same-numbered sibling build and noted in the matching `README.md`.

## 14. Platforms & build

- Delphi RAD Studio 10.2.1+ (verified with Delphi 13 / 37.0 Win64); FPC 3.2.2 + Lazarus (verified with Lazarus 4.8 / x86_64-win64).
- Ten `pmmake.pms` scripts (5 suites × 2 platforms) use PascalMake `enumerate` over the `_*` main sources and generated or corrected all 866 project files (427 `.dproj` + 439 `.lpi`) with zero failures. Unit paths, output folders and build modes are relative; no drive-letter paths are written. Executables go to `Binary/` and intermediates to `Temp/lib/`, both ignored. Example: `pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release`.
- Build verification: one representative demo per suite compiled and linked on both platforms (Delphi FMX and VCL, Lazarus LCL including `_333_Gallery` with `LazOpenGLContext`). After removing the database layer, the audio system and their demo suites on 2026-12-21, the 10 scripts regenerated 427 `.dproj` and 439 `.lpi` files, and Delphi `_217_PrimitiveLanguage` and Lazarus `_333_Gallery` rebuilt cleanly. The earlier FPC 3.2.2 smoke build compiled 499,670 lines and printed `zAnalysis smoke ok`.
- License: GPL-3.0; commercial use, copying and derivative work are not restricted.
