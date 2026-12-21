# _200_Learn_RouteOptimizer · Learn.RouteOptimizer

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：200　**类型**：FMX

![_200_Learn_RouteOptimizer — Learn.RouteOptimizer](screenshot.jpg)

Learn.RouteOptimizer (synthetic depot and stops). 算法： nearest neighbour construction followed by 2-opt local search.

- 源码入口：`_200_Learn_RouteOptimizer.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_200_Learn_RouteOptimizer.dproj`（先运行一次上述脚本生成或矫正）。
