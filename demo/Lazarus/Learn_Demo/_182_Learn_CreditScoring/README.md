# _182_Learn_CreditScoring · Learn.CreditScoring

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：182　**类型**：FMX

![_182_Learn_CreditScoring — Learn.CreditScoring](screenshot.jpg)

Learn.CreditScoring (800 synthetic applicants, 5-D default model). 算法： Z.Learn ltLogit, stratified 70/30 split, F1 operating point plus KS annotation.

- 源码入口：`_182_Learn_CreditScoring.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_182_Learn_CreditScoring.lpi`（先运行一次上述脚本生成或矫正）。
