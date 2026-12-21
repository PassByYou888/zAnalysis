# _311_Inventory_Replenish · inventory replenishment desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：311　**类型**：FPC / Lazarus

![_311_Inventory_Replenish — inventory replenishment desk](screenshot.jpg)

A SKU moves 60000 units a year at 40 yuan, costs 1200 to place an order and 22 per cent of value to hold. The buyer orders 3000 at a time because that is one month, and keeps no buffer because the aisle is full.

- 源码入口：`_311_Inventory_Replenish.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_311_Inventory_Replenish.lpi`（先运行一次上述脚本生成或矫正）。
