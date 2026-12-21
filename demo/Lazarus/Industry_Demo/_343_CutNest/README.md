# _343_CutNest · garment lay nesting

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：343　**类型**：FPC / Lazarus

![_343_CutNest — garment lay nesting](screenshot.jpg)

A 150 cm roll, 61 pieces in 12 styles. Two readings of the same cut: sort by width and you get 36 rows / 21.05 m / 73.7%; sort by length and you get 37 rows / 20.55 m / 75.5%. More rows, shorter cloth - the row count is the number people quote, the metres are the number you pay for.

- 源码入口：`_343_CutNest.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_343_CutNest.lpi`（先运行一次上述脚本生成或矫正）。
