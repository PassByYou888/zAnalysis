# 示例工程与文档体系（demo/）

本目录收录 zAnalysis 在 Delphi 与 FPC / Lazarus 两个平台上的全部可运行示例：共 5 套、Delphi 427 台、Lazarus 439 台，合计 866 台 demo。每台 demo 都保留源码目录，并配齐 `README.md`（用途、源码入口、编译方式）与 `screenshot.jpg`（界面截图）；每个套件还有自己的总索引 `README.md`，仓库根目录的 README 最下方铺开了全部 866 张截图。

## 目录组织

- `Delphi/`：Delphi（FMX / VCL）工程，共 427 台，分布为 Render_Demo 107、CVTool_Demo 78、Chart_Demo 17、Learn_Demo 38、Industry_Demo 187。
- `Lazarus/`：FPC / Lazarus（LCL）工程，共 439 台，分布为 Render_Demo 118、CVTool_Demo 78、Chart_Demo 18、Learn_Demo 38、Industry_Demo 187。
- 每套目录下的 `Common/` 是公共单元，`pmmake.pms` 是该套件的 PascalMake 脚本文档；`_数字_名称/` 是单台 demo。

## 文档与截图约定

每台 demo 目录内的 `README.md` 写明编号、套件、平台、用途说明、源码入口与编译命令，并嵌入同目录的 `screenshot.jpg`。套件级的 `README.md` 给出该套全部 demo 的索引和一句话说明。原先随 Chart_Demo 附带的 17 篇说明文档保留为各目录下的 `NOTES.md`，从对应 `README.md` 链接。

截图来自 `<demos>`/Q: 两个源目录的 `Binary/` 运行截屏；缺失的 Render UI 截图由可执行程序运行时自动捕获，少量 Delphi 行业 demo 的截图取自同编号 Lazarus 同源构建，均在对应 `README.md` 中注明。截图统一压缩为宽 720 px 的 JPEG，既保留可读性，也避免仓库体积膨胀。

## 用 PascalMake 生成工程与编译

每个平台、每个套件的根目录都有一个 `pmmake.pms`。脚本使用 PascalMake（pmmake）的 `enumerate` 枚举 `_*` 目录下的主源码，自动生成或矫正 `.dproj/.lpi`，写入相对单元搜索路径、输出目录和构建模式，不写任何盘符绝对路径。典型用法：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

生成的项目文件默认包含 Debug 与 Release 两种构建模式（默认 Release），Release 可执行文件写入各套件的 `Binary/`，中间文件写入 `Temp/lib/`。

## 五套示例是什么

- **Render_Demo**：Z 轴渲染引擎的可运行验证套件，覆盖光栅与编解码、AGG 抗锯齿矢量、DrawEngine 2D/3D、ZUI 控件、图表与 ScriptChart。 Delphi 107 台、Lazarus 118 台；索引见 [Delphi](Delphi/Render_Demo/README.md) 与 [Lazarus](Lazarus/Render_Demo/README.md)。
- **CVTool_Demo**：计算机视觉工具演示，对应 Z.MemoryRaster.CVTOOL.* 的 60 个单元：阈值、滤波、边缘、形态学、特征、模板匹配、光流、二维码等。 Delphi 78 台、Lazarus 78 台；索引见 [Delphi](Delphi/CVTool_Demo/README.md) 与 [Lazarus](Lazarus/CVTool_Demo/README.md)。
- **Chart_Demo**：Z.DrawEngine.Chart.* 图表族演示：2D/3D 图表、趋势与分布、金融与仪表板、主题、压力测试、数据分析与 ScriptChart。 Delphi 17 台、Lazarus 18 台；索引见 [Delphi](Delphi/Chart_Demo/README.md) 与 [Lazarus](Lazarus/Chart_Demo/README.md)。
- **Learn_Demo**：Z.Learn.* 统计学习与机器学习演示：PageRank、异常检测、分类、聚类、回归、降维与最优化器等。 Delphi 38 台、Lazarus 38 台；索引见 [Delphi](Delphi/Learn_Demo/README.md) 与 [Lazarus](Lazarus/Learn_Demo/README.md)。
- **Industry_Demo**：Z.Industry.* 行业解决方案演示：制造、质检、纺织、食品、能源、供应链、零售、金融等 187 个行业场景。 Delphi 187 台、Lazarus 187 台；索引见 [Delphi](Delphi/Industry_Demo/README.md) 与 [Lazarus](Lazarus/Industry_Demo/README.md)。

## 截图总览

全部 866 张 demo 截图（Delphi 427 张 + Lazarus 439 张）集中在仓库根目录 [README.md](../README.md#完整截图) 的“完整截图”一节，按平台与套件分组铺开。
