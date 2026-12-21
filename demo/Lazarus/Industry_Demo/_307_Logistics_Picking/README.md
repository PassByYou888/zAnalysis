# _307_Logistics_Picking · Logistics picking desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：307　**类型**：FPC / Lazarus

![_307_Logistics_Picking — Logistics picking desk](screenshot.jpg)

a manual pick area of four aisles and six bay sections per aisle, twenty four SKUs, three hundred orders of six lines per day. Pick travel is most of the order labour, so three levers are quantified separately against today's practice: 1. routing - the S-shape most sites run versus 2-opt on the same lines; 2. slotting - fast movers to the front bays, same position pool; 3. batch picking- three orders per trip, so one walk serves eighteen lines.

- 源码入口：`_307_Logistics_Picking.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_307_Logistics_Picking.lpi`（先运行一次上述脚本生成或矫正）。
