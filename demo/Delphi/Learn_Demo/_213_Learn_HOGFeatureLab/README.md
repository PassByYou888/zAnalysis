# _213_Learn_HOGFeatureLab · Learn.HOGFeatureLab

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：213　**类型**：FMX

![_213_Learn_HOGFeatureLab — Learn.HOGFeatureLab](screenshot.jpg)

Learn.HOGFeatureLab (96 x 96 synthetic target, 8 x 8 cells). 算法： per-cell signed / unsigned gradient histograms from THOGTable.

- 源码入口：`_213_Learn_HOGFeatureLab.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_213_Learn_HOGFeatureLab.dproj`（先运行一次上述脚本生成或矫正）。
