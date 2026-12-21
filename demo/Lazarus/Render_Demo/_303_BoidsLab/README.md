# _303_BoidsLab · BOIDS WITH A HASH

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：303　**类型**：FMX

![_303_BoidsLab — BOIDS WITH A HASH](screenshot.jpg)

spatial hash grid -> nine cell neighbour scan -> separation alignment cohesion -

- 源码入口：`_303_BoidsLab.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_303_BoidsLab.lpi`（先运行一次上述脚本生成或矫正）。
