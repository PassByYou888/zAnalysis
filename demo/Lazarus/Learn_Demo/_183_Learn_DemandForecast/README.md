# _183_Learn_DemandForecast · Learn.DemandForecast

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：183　**类型**：FMX

![_183_Learn_DemandForecast — Learn.DemandForecast](screenshot.jpg)

Learn.DemandForecast (730 synthetic days, 12 seasonal features). 算法： Z.Learn ltLBFGS regression, chronological 540/190 split, seasonal-naive baseline.

- 源码入口：`_183_Learn_DemandForecast.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_183_Learn_DemandForecast.lpi`（先运行一次上述脚本生成或矫正）。
