# _303_Ops_OEEPlant · OEE and plant economics desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：303　**类型**：FPC / Lazarus

![_303_Ops_OEEPlant — OEE and plant economics desk](screenshot.jpg)

one shift on a five station line. The shift was planned for 480 minutes, actually ran 420, made 700 pieces against a 0.5 minute ideal cycle, and 665 of them were good. That is an OEE of 69.3 percent, and the three losses behind it are 60 minutes of downtime, 70 minutes of running slower than the ideal cycle, and 17.5 minutes spent making scrap.

- 源码入口：`_303_Ops_OEEPlant.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_303_Ops_OEEPlant.lpi`（先运行一次上述脚本生成或矫正）。
