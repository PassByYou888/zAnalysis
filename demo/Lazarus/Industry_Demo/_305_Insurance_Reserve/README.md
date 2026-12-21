# _305_Insurance_Reserve · non life reserving desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：305　**类型**：FPC / Lazarus

![_305_Insurance_Reserve — non life reserving desk](screenshot.jpg)

five accident years, five development periods, cumulative paid loss. The oldest year is fully developed; the youngest has one year of payments and four years still to come. The chain ladder turns that triangle into an ultimate per year and an IBNR per year, and the IBNR is the number the balance sheet needs.

- 源码入口：`_305_Insurance_Reserve.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_305_Insurance_Reserve.lpi`（先运行一次上述脚本生成或矫正）。
