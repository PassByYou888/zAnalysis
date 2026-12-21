# _323_ShadowWallLab · Shadow Wall Lab

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：323　**类型**：FMX

![_323_ShadowWallLab — Shadow Wall Lab](screenshot.jpg)

The original Delphi demo casts a blurred shadow of every photo card with D.BeginCaptureShadow; the Lazarus backend has no such call, so each card alpha is lifted into a padded buffer, blurred with three box passes per axis, and drawn under the card as a dark plate.

- 源码入口：`_323_ShadowWallLab.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_323_ShadowWallLab.lpi`（先运行一次上述脚本生成或矫正）。
