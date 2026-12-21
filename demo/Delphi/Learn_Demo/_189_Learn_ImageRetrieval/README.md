# _189_Learn_ImageRetrieval · Learn.ImageRetrieval

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：189　**类型**：FMX

![_189_Learn_ImageRetrieval — Learn.ImageRetrieval](screenshot.jpg)

Learn.ImageRetrieval (6 synthetic classes, rotated and rescaled queries). 算法： binary descriptor + KD-tree index from Z.Learn, then vote scoring.

- 源码入口：`_189_Learn_ImageRetrieval.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_189_Learn_ImageRetrieval.dproj`（先运行一次上述脚本生成或矫正）。
