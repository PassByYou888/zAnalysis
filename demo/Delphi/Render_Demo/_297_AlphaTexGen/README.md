# _297_AlphaTexGen · Alpha Texture Generator

**套件**：`Render_Demo`　**平台**：Delphi / FMX　**编号**：297　**类型**：FMX

![_297_AlphaTexGen — Alpha Texture Generator](screenshot.jpg)

Generates six RGBA cards with alpha silhouettes (512x192, rounded with a die-cut top-right corner) for the shadow and cache-field demos; the Lazarus build shows the cards and their alpha masks instead of only writing files.

- 源码入口：`_297_AlphaTexGen.dpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图取自同编号 Lazarus 构建（源码同源的 LCL 版本），Delphi 二进制未留存对应屏幕截图。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_297_AlphaTexGen.dproj`（先运行一次上述脚本生成或矫正）。
