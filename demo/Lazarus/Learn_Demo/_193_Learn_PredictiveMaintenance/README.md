# _193_Learn_PredictiveMaintenance · Learn.PredictiveMaintenance

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：193　**类型**：FMX

![_193_Learn_PredictiveMaintenance — Learn.PredictiveMaintenance](screenshot.jpg)

Learn.PredictiveMaintenance (vibration / temperature / load -> RUL). 算法： Z.Learn regression on a chronological 75/25 split (no lifetime leakage).

- 源码入口：`_193_Learn_PredictiveMaintenance.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_193_Learn_PredictiveMaintenance.lpi`（先运行一次上述脚本生成或矫正）。
