# _196_Learn_QualityInspection · Learn.QualityInspection

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：196　**类型**：FMX

![_196_Learn_QualityInspection — Learn.QualityInspection](screenshot.jpg)

Learn.QualityInspection (synthetic parts: OK / Scratch / Stain). 算法： 6x6 HOG grid flattened to a spatial vector, one-vs-one linear SVM.

- 源码入口：`_196_Learn_QualityInspection.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_196_Learn_QualityInspection.lpi`（先运行一次上述脚本生成或矫正）。
