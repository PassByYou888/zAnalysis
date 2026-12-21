# _613_CvTool_Codes · QR and EAN-13

**套件**：`CVTool_Demo`　**平台**：Lazarus / FMX　**编号**：613　**类型**：FMX

![_613_CvTool_Codes — QR and EAN-13](screenshot.jpg)

Reading a QR payload twice (image path and module grid), the rotations the unit does and does not support, and an EAN-13 scanline with one bar erased.

- 源码入口：`_613_CvTool_Codes.lpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_613_CvTool_Codes.lpi`（先运行一次上述脚本生成或矫正）。
