# _324_Scene3DGraph · 3D Scene Graph

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：324　**类型**：FMX

![_324_Scene3DGraph — 3D Scene Graph](screenshot.jpg)

Z.DrawEngine.Coord3D.Scene adds a persistent node tree with one world matrix per node, per-node culling, picking and a two-pass flush (world then overlay), shown across three panels: tree inheritance, transform stack, and cull/pick.

- 源码入口：`_324_Scene3DGraph.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_324_Scene3DGraph.lpi`（先运行一次上述脚本生成或矫正）。
