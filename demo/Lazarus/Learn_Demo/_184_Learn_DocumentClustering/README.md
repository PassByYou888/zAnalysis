# _184_Learn_DocumentClustering · Learn.DocumentClustering

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：184　**类型**：FMX

![_184_Learn_DocumentClustering — Learn.DocumentClustering](screenshot.jpg)

Learn.DocumentClustering (480 synthetic tickets, 6 planted topics). 算法： TF-IDF + L2 rows, Z.Learn KMeans++ (8 restarts), Z.Learn PCA for the 2-D view.

- 源码入口：`_184_Learn_DocumentClustering.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_184_Learn_DocumentClustering.lpi`（先运行一次上述脚本生成或矫正）。
