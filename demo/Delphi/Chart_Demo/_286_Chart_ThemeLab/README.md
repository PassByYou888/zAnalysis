# _286_Chart_ThemeLab · Chart theme laboratory

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：286　**类型**：FMX

![_286_Chart_ThemeLab — Chart theme laboratory](screenshot.jpg)

`_286_Chart_ThemeLab` is the visual proof page for the thirty-theme registry. It paints three charts and one audit panel, and all four react to the live theme.

- 源码入口：`_286_Chart_ThemeLab.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_286_Chart_ThemeLab.dproj`（先运行一次上述脚本生成或矫正）。
