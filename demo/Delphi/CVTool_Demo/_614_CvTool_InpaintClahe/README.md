# _614_CvTool_InpaintClahe · Inpaint and CLAHE

**套件**：`CVTool_Demo`　**平台**：Delphi / FMX　**编号**：614　**类型**：FMX

![_614_CvTool_InpaintClahe — Inpaint and CLAHE](screenshot.jpg)

Two inpainting methods with the invented region measured against the damaged source, and CLAHE on a low contrast scan with its contrast actually quantified.

- 源码入口：`_614_CvTool_InpaintClahe.dpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_614_CvTool_InpaintClahe.dproj`（先运行一次上述脚本生成或矫正）。
