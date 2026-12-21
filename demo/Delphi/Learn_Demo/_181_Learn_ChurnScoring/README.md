# _181_Learn_ChurnScoring · Learn.ChurnScoring

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：181　**类型**：FMX

![_181_Learn_ChurnScoring — Learn.ChurnScoring](screenshot.jpg)

Learn.ChurnScoring (700 synthetic subscribers, 6 features). 算法： Z.Learn SVM propensity ranking, top-20% contact budget.

- 源码入口：`_181_Learn_ChurnScoring.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_181_Learn_ChurnScoring.dproj`（先运行一次上述脚本生成或矫正）。
