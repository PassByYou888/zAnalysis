# _469_PrintRegister · four colour offset register

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：469　**类型**：FPC / Lazarus

![_469_PrintRegister — four colour offset register](screenshot.jpg)

One press run: 24 sheets, four plates (C M Y K). K is the reference plate, so every C/M/Y mark is read against the K cross at the same sheet position. What the demo is about is the difference between "the average offset is small" and "the plate is stable": a plate can sit close to zero and still keep walking, and a plate can keep walking and still pass a single sheet.

- 源码入口：`_469_PrintRegister.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_469_PrintRegister.lpi`（先运行一次上述脚本生成或矫正）。
