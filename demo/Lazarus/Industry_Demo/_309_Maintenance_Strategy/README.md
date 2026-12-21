# _309_Maintenance_Strategy · maintenance strategy desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：309　**类型**：FPC / Lazarus

![_309_Maintenance_Strategy — maintenance strategy desk](screenshot.jpg)

five hundred air compressors, a wear-out life of Weibull shape 3.4 and characteristic life 60 months, a planned replacement bill of 1630 and a corrective one of 8220 (part plus eight hours of lost output). The supplier says replace every 18 months. The model says that is not the cheapest interval, and the gap is quantified.

- 源码入口：`_309_Maintenance_Strategy.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_309_Maintenance_Strategy.lpi`（先运行一次上述脚本生成或矫正）。
