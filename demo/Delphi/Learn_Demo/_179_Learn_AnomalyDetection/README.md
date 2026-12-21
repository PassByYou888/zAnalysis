# _179_Learn_AnomalyDetection · Learn.AnomalyDetection

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：179　**类型**：FMX

![_179_Learn_AnomalyDetection — Learn.AnomalyDetection](screenshot.jpg)

Learn.AnomalyDetection (normal-only training cloud). 算法： Z.Learn.SVM one-class boundary, nu=0.05, gamma=0.60, ROC/AUC sweep.

- 源码入口：`_179_Learn_AnomalyDetection.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_179_Learn_AnomalyDetection.dproj`（先运行一次上述脚本生成或矫正）。
