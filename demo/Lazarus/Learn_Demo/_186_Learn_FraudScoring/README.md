# _186_Learn_FraudScoring · Learn.FraudScoring

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：186　**类型**：FMX

![_186_Learn_FraudScoring — Learn.FraudScoring](screenshot.jpg)

Learn.FraudScoring (1400 synthetic payments, 6 transaction features). 算法： Z.Learn logit, threshold chosen on the training cost curve, PR-AUC on the holdout.

- 源码入口：`_186_Learn_FraudScoring.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_186_Learn_FraudScoring.lpi`（先运行一次上述脚本生成或矫正）。
