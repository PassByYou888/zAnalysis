# _189_Learn_ImageRetrieval · Learn.ImageRetrieval

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：189　**类型**：FMX

![_189_Learn_ImageRetrieval — Learn.ImageRetrieval](screenshot.jpg)

Learn.ImageRetrieval (synthetic cards with six geometric symbols). 算法： Z.Learn.SIFT descriptors, Z.Learn.KDTree voting, one-to-one matcher inliers.

- 源码入口：`_189_Learn_ImageRetrieval.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_189_Learn_ImageRetrieval.lpi`（先运行一次上述脚本生成或矫正）。
