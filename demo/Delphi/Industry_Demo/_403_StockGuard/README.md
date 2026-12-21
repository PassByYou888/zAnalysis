# _403_StockGuard · how many spare parts to keep

**套件**：`Industry_Demo`　**平台**：Delphi / VCL　**编号**：403　**类型**：VCL

![_403_StockGuard — how many spare parts to keep](screenshot.jpg)

The lost build left its exe, five page PNGs and rows.csv behind. The part list, the three routes and the recorded order values come from that CSV; the arithmetic (order point, stockout probability, order quantity) is recomputed here.

- 源码入口：`_403_StockGuard.dpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_403_StockGuard.dproj`（先运行一次上述脚本生成或矫正）。
