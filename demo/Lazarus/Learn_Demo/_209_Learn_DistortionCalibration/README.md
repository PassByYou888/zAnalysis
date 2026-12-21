# _209_Learn_DistortionCalibration · Learn.DistortionCalibration

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：209　**类型**：FMX

![_209_Learn_DistortionCalibration — Learn.DistortionCalibration](screenshot.jpg)

Learn.DistortionCalibration (synthetic dot-grid and ring target). 算法： polynomial radial model fitted from calibration pairs, inverse warp applied.

- 源码入口：`_209_Learn_DistortionCalibration.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_209_Learn_DistortionCalibration.lpi`（先运行一次上述脚本生成或矫正）。
