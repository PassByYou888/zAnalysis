# _302_SpectrumLab · SPECTRUM WATERFALL

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：302　**类型**：FMX

![_302_SpectrumLab — SPECTRUM WATERFALL](screenshot.jpg)

synthesised signal -> direct DFT over half the bins -> magnitude bars -> waterfa

- 源码入口：`_302_SpectrumLab.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_302_SpectrumLab.lpi`（先运行一次上述脚本生成或矫正）。
