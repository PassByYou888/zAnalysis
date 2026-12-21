# CVTool_Demo — Lazarus 示例套件

计算机视觉工具演示，对应 Z.MemoryRaster.CVTOOL.* 的 60 个单元：阈值、滤波、边缘、形态学、特征、模板匹配、光流、二维码等。

本套件在当前平台共收录 78 台 demo，每台都有独立的 `README.md` 与 `screenshot.jpg`；上层的 [demo/README.md](../../README.md) 汇总全部 7 套，仓库根目录的 [README.md](../../../README.md) 底部铺开了全部截图。

## 生成工程与编译

本套件用 PascalMake 脚本 `pmmake.pms` 维护全部 `.dpr/.dproj` 或 `.lpr/.lpi` 工程文件，单元路径全部相对化，不依赖机器上的全局库路径。在本目录执行：

```
pmmake pmmake.pms --build --mode=Release
```

脚本会枚举 `_*\*.lpr`，对缺失工程生成、对已有工程按脚本矫正；可执行文件输出到套件下的 `Binary/`，中间文件输出到 `Temp/lib/`（均不入库）。

## 示例索引

### 601 · CVTOOL capability board

`_601_CvTool_Overview` — Five algorithm families in one page, plus the inventory of the ported library.

[查看说明与截图](_601_CvTool_Overview/README.md)

### 602 · Grey, colour and threshold

`_602_CvTool_GrayThreshold` — Two ingest policies, three threshold policies and one HSV range mask on real data.

[查看说明与截图](_602_CvTool_GrayThreshold/README.md)

### 603 · Denoise filters

`_603_CvTool_Filters` — Box, median, gaussian and bilateral on one impulse-noise sample, scored against the clean plate.

[查看说明与截图](_603_CvTool_Filters/README.md)

### 604 · Edge operators

`_604_CvTool_Edges` — Sobel on both axes, the combined magnitude, then Canny over two threshold pairs and a Scharr variant.

[查看说明与截图](_604_CvTool_Edges/README.md)

### 605 · Morphology operators

`_605_CvTool_Morphology` — Erode, dilate, open, close and gradient on a known shapes plate, then tophat and blackhat on two grey plates.

[查看说明与截图](_605_CvTool_Morphology/README.md)

### 606 · Components and moments

`_606_CvTool_Components` — Labelling at two connectivities, component statistics, largest blob mask, distance transforms and moments.

[查看说明与截图](_606_CvTool_Components/README.md)

### 607 · Resample and warp

`_607_CvTool_Geometry` — Four resize methods at 4x, a pyramid round trip, an affine rotation and a sine remap.

[查看说明与截图](_607_CvTool_Geometry/README.md)

### 608 · Corner detectors

`_608_CvTool_Corners` — Harris and minimum eigenvalue response fields, goodFeaturesToTrack at both measures, and three FAST settings.

[查看说明与截图](_608_CvTool_Corners/README.md)

### 609 · ORB and BRISK matching

`_609_CvTool_Matching` — A rotated copy of one plate, matched by ORB with and without cross check, then by BRISK.

[查看说明与截图](_609_CvTool_Matching/README.md)

### 610 · SIFT and SURF

`_610_CvTool_SiftSurf` — Scale space keypoints on a rotated copy, SIFT with the Lowe ratio test, SURF with the descriptor matcher.

[查看说明与截图](_610_CvTool_SiftSurf/README.md)

### 611 · Hough circles

`_611_CvTool_Hough` — HOUGH_GRADIENT over an accumulator sweep, scored against the four circles the plate was drawn with.

[查看说明与截图](_611_CvTool_Hough/README.md)

### 612 · Template matching

`_612_CvTool_TemplateMatch` — Six matching formulas on a known template, the score surfaces themselves, and a threshold swept instance search on a colour plate.

[查看说明与截图](_612_CvTool_TemplateMatch/README.md)

### 613 · QR and EAN-13

`_613_CvTool_Codes` — Reading a QR payload twice (image path and module grid), the rotations the unit does and does not support, and an EAN-13 scanline with one bar erased.

[查看说明与截图](_613_CvTool_Codes/README.md)

### 614 · Inpaint and CLAHE

`_614_CvTool_InpaintClahe` — Two inpainting methods with the invented region measured against the damaged source, and CLAHE on a low contrast scan with its contrast actually quantified.

[查看说明与截图](_614_CvTool_InpaintClahe/README.md)

### 615 · MSER, blobs and HOG

`_615_CvTool_MserBlobHog` — Region detectors drawn back onto their input with the ellipse geometry the unit reports, three blob selections on one image, and the raw HOG descriptor as a strip.

[查看说明与截图](_615_CvTool_MserBlobHog/README.md)

### 616 · One pipeline, end to end

`_616_CvTool_Pipeline` — Grey, Otsu, an open that has to be rejected, a close that is kept, connected components, a text line grouping built from those boxes, Canny checked against the same boxes, and the measured cost of every stage.

[查看说明与截图](_616_CvTool_Pipeline/README.md)

### 617 · Invariants and exactness

`_617_CvTool_Invariants` — Hu moments under rotation, scale and mirror; three distance metrics

[查看说明与截图](_617_CvTool_Invariants/README.md)

### 618 · Resampling: kernels, aliasing, pyramids

`_618_CvTool_Resample` — Four resize methods on a 4x enlargement, the Nyquist test at 0.27x,

[查看说明与截图](_618_CvTool_Resample/README.md)

### 619 · Binary descriptors: Brisk and Orb

`_619_CvTool_BinaryDesc` — Keypoint maps for both families, per byte bit occupancy, the measured

[查看说明与截图](_619_CvTool_BinaryDesc/README.md)

### 620 · Colour spaces and range masks

`_620_CvTool_ColorRange` — HSV channel split, the same skin selection through an HSV box, an RGB box

[查看说明与截图](_620_CvTool_ColorRange/README.md)

### 621 · Pixel arithmetic, LUT, normalise

`_621_CvTool_Arithmetic` — Saturating add and subtract, weighted blend, set operations on masks,

[查看说明与截图](_621_CvTool_Arithmetic/README.md)

### 622 · Border extrapolation and polar warp

`_622_CvTool_Border` — Four border modes on a checkerboard, the reflect/reflect101 one-pixel

[查看说明与截图](_622_CvTool_Border/README.md)

### 623 · Contours, hulls and shape matching

`_623_CvTool_Contours` — Five shapes traced once: area, hull and defects, Douglas-Peucker at four

[查看说明与截图](_623_CvTool_Contours/README.md)

### 624 · Fitting geometry to contours

`_624_CvTool_ShapeFit` — Minimum circle, minimum rectangle and BoxPoints, an inverse ellipse fit,

[查看说明与截图](_624_CvTool_ShapeFit/README.md)

### 625 · Histograms, statistics, reductions

`_625_CvTool_Histogram` — Counting pixels into 256 bins, what the mean hides, how equalisation flattens

[查看说明与截图](_625_CvTool_Histogram/README.md)

### 626 · Flood fill, k-means, watershed, grabcut

`_626_CvTool_Segment` — Two fill policies and the tolerance that decides extent, one dimensional k-means

[查看说明与截图](_626_CvTool_Segment/README.md)

### 627 · Flip, transpose, rotate, concat, subpix

`_627_CvTool_GeometryOps` — Right angle transforms that copy pixels instead of interpolating: three flips,

[查看说明与截图](_627_CvTool_GeometryOps/README.md)

### 628 · Custom kernels, separable, variance, gabor

`_628_CvTool_Filters2D` — Correlation against convolution on an antisymmetric kernel, a separable box that

[查看说明与截图](_628_CvTool_Filters2D/README.md)

### 629 · Phase correlate, optical flow, homography, projection

`_629_CvTool_Motion3D` — One global shift found in the frequency domain, a sparse pyramidal flow, a dense

[查看说明与截图](_629_CvTool_Motion3D/README.md)

### 630 · Otsu, Hough lines, seamless clone, HLS

`_630_CvTool_PhotoColor` — Automatic threshold levels, geometry read out of an edge map, gradient domain

[查看说明与截图](_630_CvTool_PhotoColor/README.md)

### 631 · Channels and linear algebra

`_631_CvTool_ChannelsAlg` — Four packed bytes taken apart and put back without a loss, a pixel cloud

[查看说明与截图](_631_CvTool_ChannelsAlg/README.md)

### 632 · Derivative kernels, threshold modes, undistortion

`_632_CvTool_DerivModes` — The exported derivative kernels and what their aperture does to an edge,

[查看说明与截图](_632_CvTool_DerivModes/README.md)

### 633 · Gaussian pyramid, exactly

`_633_CvTool_Pyramid` — PyrDown and PyrUp are integer filter banks: sizes, rounding and the edge

[查看说明与截图](_633_CvTool_Pyramid/README.md)

### 634 · CLAHE, tile by tile

`_634_CvTool_Clahe` — Two knobs, tiles and clip limit. Each card sweeps one of them and measures

[查看说明与截图](_634_CvTool_Clahe/README.md)

### 635 · Flood fill, by the rules

`_635_CvTool_FloodFill` — Fixed or floating range, a mask that is a wall, and a rect that must match

[查看说明与截图](_635_CvTool_FloodFill/README.md)

### 636 · GrabCut convergence

`_636_CvTool_GrabCut` — The rectangle seeds, the iterations cut. Card one scores foreground pixels

[查看说明与截图](_636_CvTool_GrabCut/README.md)

### 637 · Bilateral, knob by knob

`_637_CvTool_Bilateral` — SigmaSpace sets the reach, SigmaColor decides who may vote, D only truncates.

[查看说明与截图](_637_CvTool_Bilateral/README.md)

### 638 · Hough accumulator resolution

`_638_CvTool_HoughGrid` — The theta step is in radians, so a one degree step is Pi/180. Each card moves one knob and measures it against three lines whose polar normal is known before the call runs.

[查看说明与截图](_638_CvTool_HoughGrid/README.md)

### 639 · Canny: aperture, hysteresis, L1 or L2

`_639_CvTool_CannyParams` — The Sobel aperture decides how much noise the gradient sees, the threshold pair decides how much of the chain survives, and L2 changes the measure the ratio is applied to. Each card runs on the same plate.

[查看说明与截图](_639_CvTool_CannyParams/README.md)

### 640 · K-means quantization: how many levels?

`_640_CvTool_KMeans` — CVTOOL.KMeans - histogram k-means as a tone budget

[查看说明与截图](_640_CvTool_KMeans/README.md)

### 641 · Watershed: markers decide the basins

`_641_CvTool_Watershed` — CVTOOL.Segmentation - marker controlled flooding

[查看说明与截图](_641_CvTool_Watershed/README.md)

### 642 · Hu moments: rotate, scale, match

`_642_CvTool_HuMatch` — CVTOOL.Moments and CVTOOL.MatchShapes - what invariance survives the grid

[查看说明与截图](_642_CvTool_HuMatch/README.md)

### 643 · SURF: threshold, octaves and invariance

`_643_CvTool_Surf` — Hessian threshold, octave ladder, Upright rotation blindness and the extended descriptor, all measured.

[查看说明与截图](_643_CvTool_Surf/README.md)

### 644 · Inpaint: radius, hole width and method

`_644_CvTool_Inpaint` — Telea against Navier-Stokes, the radius as reach of evidence, and the structures diffusion cannot invent.

[查看说明与截图](_644_CvTool_Inpaint/README.md)

### 645 · QR: blur, scale, quiet zone, noise

`_645_CvTool_QrRobust` — Where the decoder breaks: module separation, pixels per module, quiet zone and centre sample noise.

[查看说明与截图](_645_CvTool_QrRobust/README.md)

### 646 · Barcode: module width, rows, blur, tilt

`_646_CvTool_BarcodeWalls` — One EAN-13 strip, four ways to break it, and the decoded digits as the only pass criterion.

[查看说明与截图](_646_CvTool_BarcodeWalls/README.md)

### 647 · HOG: cell, block stride, bins

`_647_CvTool_HogGrid` — Grid arithmetic, block overlap, bin count and the L2-Hys clamp, checked against the vector that comes back.

[查看说明与截图](_647_CvTool_HogGrid/README.md)

### 648 · Optical flow: window, levels, threshold

`_648_CvTool_FlowParams` — A translated pair with a known offset, so every knob is scored against the truth.

[查看说明与截图](_648_CvTool_FlowParams/README.md)

### 649 · Threshold: level, auto, polarity

`_649_CvTool_ThresholdModes` — One document plate, four ways to decide which pixels are ink.

[查看说明与截图](_649_CvTool_ThresholdModes/README.md)

### 650 · Morphology: shape, size, iteration

`_650_CvTool_MorphShapes` — One stamp, three dials, read off a ladder of stroke widths.

[查看说明与截图](_650_CvTool_MorphShapes/README.md)

### 651 · Components: connectivity, area, stats

`_651_CvTool_ComponentLabels` — A mask becomes a numbered list; four questions about the numbering.

[查看说明与截图](_651_CvTool_ComponentLabels/README.md)

### 652 · Hough: rho step, theta step, votes

`_652_CvTool_HoughBins` — Five known lines, three knobs on the vote table.

[查看说明与截图](_652_CvTool_HoughBins/README.md)

### 653 · Resize: nearest, linear, area, cubic

`_653_CvTool_ResizeMethods` — Four kernels on one resolution chart, shrinking and growing.

[查看说明与截图](_653_CvTool_ResizeMethods/README.md)

### 654 · Blur: box, gaussian, median, bilateral

`_654_CvTool_BlurKernels` — Same 5 x 5 window, four different answers.

[查看说明与截图](_654_CvTool_BlurKernels/README.md)

### 655 · Remap vs warpAffine

`_655_CvTool_RemapWarp` — One 30 degree turn, three ways to resample it.

[查看说明与截图](_655_CvTool_RemapWarp/README.md)

### 656 · Distance: L1, L2 and chamfer

`_656_CvTool_DistanceFields` — One disc, two chamfer masks, one closed form to check them.

[查看说明与截图](_656_CvTool_DistanceFields/README.md)

### 657 · Channels: split, merge, alpha

`_657_CvTool_ChannelPlanes` — Four planes in, the same bytes out.

[查看说明与截图](_657_CvTool_ChannelPlanes/README.md)

### 658 · Affine and perspective fit

`_658_CvTool_AffineFit` — Known matrix, minimum points, the error back.

[查看说明与截图](_658_CvTool_AffineFit/README.md)

### 659 · Separable, squared box, Gabor

`_659_CvTool_FilterExtra` — One kernel in two passes, one moment in two maps, one orientation.

[查看说明与截图](_659_CvTool_FilterExtra/README.md)

### 660 · Polar: rotation becomes a shift

`_660_CvTool_PolarShift` — Unwrap the disc and the transforms turn into translations.

[查看说明与截图](_660_CvTool_PolarShift/README.md)

### 661 · Accumulate, reduce, sort

`_661_CvTool_Accumulators` — The arithmetic under every estimator, checked by hand.

[查看说明与截图](_661_CvTool_Accumulators/README.md)

### 662 · MatchShapes: what it ignores

`_662_CvTool_ShapeMetric` — Hu moments see shape, not size, pose or position.

[查看说明与截图](_662_CvTool_ShapeMetric/README.md)

### 663 · Grey morphology: the probe wins

`_663_CvTool_GreyMorph` — Erode takes a minimum, dilate a maximum, and the element decides what is a feature.

[查看说明与截图](_663_CvTool_GreyMorph/README.md)

### 664 · Colour spaces: HSV, HLS, back

`_664_CvTool_ColorSpaces` — Same colour spelled three ways, and what the round trip keeps.

[查看说明与截图](_664_CvTool_ColorSpaces/README.md)

### 665 · Pyramids: what Laplacian puts back

`_665_CvTool_PyramidRecon` — Four levels, the detail images between them, and the error when they meet.

[查看说明与截图](_665_CvTool_PyramidRecon/README.md)

### 666 · Moments: which way the blob points

`_666_CvTool_MomentOrientation` — Four known ellipses, and the three central moments that describe them.

[查看说明与截图](_666_CvTool_MomentOrientation/README.md)

### 667 · Affine algebra: order, pivot, inverse

`_667_CvTool_TransformAlgebra` — Three rows of numbers, checked on the matrix and on the pixels.

[查看说明与截图](_667_CvTool_TransformAlgebra/README.md)

### 668 · Statistics: norms, ties, 64 bit sums

`_668_CvTool_StatsNorms` — Six numbers, each with a type or an ordering trap behind it.

[查看说明与截图](_668_CvTool_StatsNorms/README.md)

### 669 · Normalize: Alpha, Beta and four norms

`_669_CvTool_NormalizeModes` — One signature, four formulas, and a Beta that only one mode reads.

[查看说明与截图](_669_CvTool_NormalizeModes/README.md)

### 670 · Blobs: threshold, area, circularity

`_670_CvTool_BlobFilters` — Four knobs on one detector, measured from the outside.

[查看说明与截图](_670_CvTool_BlobFilters/README.md)

### 671 · MSER: delta, variation, both polarities

`_671_CvTool_MserScale` — A parameter search that returns regions, measured four ways.

[查看说明与截图](_671_CvTool_MserScale/README.md)

### 672 · Template match: six methods, one peak

`_672_CvTool_TemplateAlgebra` — Three formulas, two normalisations, and two degenerate cases.

[查看说明与截图](_672_CvTool_TemplateAlgebra/README.md)

### 673 · PCA and SVD: rank, energy, conditioning

`_673_CvTool_SvdRank` — The linear algebra under the rest of the library, checked by hand.

[查看说明与截图](_673_CvTool_SvdRank/README.md)

### 674 · Homography: four points, outliers, degenerate sets

`_674_CvTool_HomographyFit` — What a projective fit can and cannot absorb, measured on one scene.

[查看说明与截图](_674_CvTool_HomographyFit/README.md)

### 675 · Camera model: Rodrigues, project, undistort

`_675_CvTool_CameraModel` — The chain from a 3D point to a pixel, walked forwards and backwards.

[查看说明与截图](_675_CvTool_CameraModel/README.md)

### 676 · SIFT: scale, orientation, descriptor

`_676_CvTool_SiftScale` — Where a key is, how big it is, and the 128 numbers that survive both.

[查看说明与截图](_676_CvTool_SiftScale/README.md)

### 677 · FAST: the arc, the gate, the suppression

`_677_CvTool_FastArc` — What nine bright pixels in a row buy, and what they cost.

[查看说明与截图](_677_CvTool_FastArc/README.md)

### 678 · Flip and transpose: mirrors, axes, handedness

`_678_CvTool_FlipAxis` — Three flips form a group of four; a transpose is not in it.

[查看说明与截图](_678_CvTool_FlipAxis/README.md)
