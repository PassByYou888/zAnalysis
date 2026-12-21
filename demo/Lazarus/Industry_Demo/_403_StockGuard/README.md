# _403_StockGuard · how many spare parts to keep

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：403　**类型**：FPC / Lazarus

![_403_StockGuard — how many spare parts to keep](screenshot.jpg)

A four-panel console over eight spare parts: a KPI strip, a ranked table (order value per part), a "who won" panel, three route pages that recompute the same eight parts under a different service level, and a closing page that writes the order book to a ledger CSV.

- 源码入口：`_403_StockGuard.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_403_StockGuard.lpi`（先运行一次上述脚本生成或矫正）。
