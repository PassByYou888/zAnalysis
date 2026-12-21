# _280_Chart_Overview · Overview

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：280　**类型**：FMX

![_280_Chart_Overview — Overview](screenshot.jpg)

`_280_Chart_Overview` is the entry point of the suite. Four representative cards share one `TChart` facade and the header prints the registered-type inventory, so a reader sees the whole library before opening the other sixteen pages.

- 源码入口：`_280_Chart_Overview.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_280_Chart_Overview.dproj`（先运行一次上述脚本生成或矫正）。
