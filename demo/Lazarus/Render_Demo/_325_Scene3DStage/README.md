# _325_Scene3DStage · 3D Scene Stage

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：325　**类型**：FMX

![_325_Scene3DStage — 3D Scene Stage](screenshot.jpg)

Second page for Z.DrawEngine.Coord3D.Scene. _324 shows the node tree; this one shows what the graph does to a frame: fit a camera, sort far to near, flush the world pass, then flush the overlay pass so a label survives the solid in front of it.

- 源码入口：`_325_Scene3DStage.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_325_Scene3DStage.lpi`（先运行一次上述脚本生成或矫正）。
