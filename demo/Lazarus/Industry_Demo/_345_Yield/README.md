# _345_Yield · the yield cascade

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：345　**类型**：FPC / Lazarus

![_345_Yield — the yield cascade](screenshot.jpg)

Five steps, every one of them above 97.8 %: 99.2 / 98.6 / 97.9 / 98.4 / 98.1. Multiply them and the line ships 92.4 % of the boards, so 1000 boards means 76 scrap. Nothing on the line is "bad"; the multiplication is.

- 源码入口：`_345_Yield.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_345_Yield.lpi`（先运行一次上述脚本生成或矫正）。
