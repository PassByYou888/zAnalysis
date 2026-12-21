# _210_Learn_PCAImageCompression · Learn.PCAImageCompression

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：210　**类型**：FMX

![_210_Learn_PCAImageCompression — Learn.PCAImageCompression](screenshot.jpg)

Learn.PCAImageCompression (96 x 96 target, 8 x 8 patches). 算法： PCABuildBasis on patches with overlap-averaged reconstruction.

- 源码入口：`_210_Learn_PCAImageCompression.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_210_Learn_PCAImageCompression.dproj`（先运行一次上述脚本生成或矫正）。
