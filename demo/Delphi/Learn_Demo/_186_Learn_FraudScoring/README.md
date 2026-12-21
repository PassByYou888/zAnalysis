# _186_Learn_FraudScoring · Learn.FraudScoring

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：186　**类型**：FMX

![_186_Learn_FraudScoring — Learn.FraudScoring](screenshot.jpg)

Learn.FraudScoring (1400 synthetic card transactions). 算法： Z.Learn logit model, cost-optimal alert threshold, PR-AUC.

- 源码入口：`_186_Learn_FraudScoring.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_186_Learn_FraudScoring.dproj`（先运行一次上述脚本生成或矫正）。
