# _181_Learn_ChurnScoring · Learn.ChurnScoring

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：181　**类型**：FMX

![_181_Learn_ChurnScoring — Learn.ChurnScoring](screenshot.jpg)

Learn.ChurnScoring (700 synthetic subscribers, logit propensity). 算法： Z.Learn logit classifier, stratified 70/30 split, top-20% contact budget.

- 源码入口：`_181_Learn_ChurnScoring.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_181_Learn_ChurnScoring.lpi`（先运行一次上述脚本生成或矫正）。
