# _179_Learn_AnomalyDetection · Learn.AnomalyDetection

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：179　**类型**：FMX

![_179_Learn_AnomalyDetection — Learn.AnomalyDetection](screenshot.jpg)

Learn.AnomalyDetection (One-Class SVM on a 2-D sensor cloud). 算法： Z.Learn.SVM TrainOneClassSVM (RBF), nu 0.05, gamma 0.60, rho recalibrated on held-out normals.

- 源码入口：`_179_Learn_AnomalyDetection.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_179_Learn_AnomalyDetection.lpi`（先运行一次上述脚本生成或矫正）。
