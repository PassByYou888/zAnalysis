# _211_Learn_SpectralClustering · Learn.SpectralClustering

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：211　**类型**：FMX

![_211_Learn_SpectralClustering — Learn.SpectralClustering](screenshot.jpg)

Learn.SpectralClustering (two interleaving moons, 160 points). 算法： symmetric kNN graph, normalized Laplacian, SMatrixEVD, KMeans.

- 源码入口：`_211_Learn_SpectralClustering.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_211_Learn_SpectralClustering.dproj`（先运行一次上述脚本生成或矫正）。
