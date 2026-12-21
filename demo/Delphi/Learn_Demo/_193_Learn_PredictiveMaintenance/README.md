# _193_Learn_PredictiveMaintenance · Learn.PredictiveMaintenance

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：193　**类型**：FMX

![_193_Learn_PredictiveMaintenance — Learn.PredictiveMaintenance](screenshot.jpg)

Learn.PredictiveMaintenance (320 synthetic machine records). 算法： regression on telemetry with a held-out MAE / RMSE / R2 report.

- 源码入口：`_193_Learn_PredictiveMaintenance.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_193_Learn_PredictiveMaintenance.dproj`（先运行一次上述脚本生成或矫正）。
