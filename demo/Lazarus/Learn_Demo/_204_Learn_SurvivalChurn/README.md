# _204_Learn_SurvivalChurn · Learn.SurvivalChurn

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：204　**类型**：FMX

![_204_Learn_SurvivalChurn — Learn.SurvivalChurn](screenshot.jpg)

Learn.SurvivalChurn (3 cohorts x 120 users, 12 monthly periods). 算法： Z.Learn.Survival Kaplan-Meier estimates with right censoring.

- 源码入口：`_204_Learn_SurvivalChurn.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_204_Learn_SurvivalChurn.lpi`（先运行一次上述脚本生成或矫正）。
