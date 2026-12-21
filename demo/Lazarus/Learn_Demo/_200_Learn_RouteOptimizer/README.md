# _200_Learn_RouteOptimizer · Learn.RouteOptimizer

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：200　**类型**：FMX

![_200_Learn_RouteOptimizer — Learn.RouteOptimizer](screenshot.jpg)

Learn.RouteOptimizer (14 stops, nearest neighbour plus 2-opt). 算法： Z.Learn.TSP nearest-neighbour seed, 2-opt improvement passes.

- 源码入口：`_200_Learn_RouteOptimizer.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_200_Learn_RouteOptimizer.lpi`（先运行一次上述脚本生成或矫正）。
