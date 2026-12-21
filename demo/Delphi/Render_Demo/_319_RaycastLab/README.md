# _319_RaycastLab · RAYCAST CORRIDOR

**套件**：`Render_Demo`　**平台**：Delphi / FMX　**编号**：319　**类型**：FMX

![_319_RaycastLab — RAYCAST CORRIDOR](screenshot.jpg)

hash walls on a 32 grid -> a bfs route of open cells -> the camera walks it -> o

- 源码入口：`_319_RaycastLab.dpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_319_RaycastLab.dproj`（先运行一次上述脚本生成或矫正）。
