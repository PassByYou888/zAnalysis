# _178_Learn_PageRank · Learn.PageRank

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：178　**类型**：FMX

![_178_Learn_PageRank — Learn.PageRank](screenshot.jpg)

Learn.PageRank (16-node influence graph). 算法： Z.Learn.PageRank power iteration, damping 0.85, 1e-9 tolerance.

- 源码入口：`_178_Learn_PageRank.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_178_Learn_PageRank.lpi`（先运行一次上述脚本生成或矫正）。
