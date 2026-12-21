# _377_Mold · the window

**套件**：`Industry_Demo`　**平台**：Delphi / VCL　**编号**：377　**类型**：VCL

![_377_Mold — the window](screenshot.jpg)

the window. Layout lives in _377_MoldForm.dfm; the band analysis lives in _377_MoldCore. This unit only fills the controls, paints the three charts and writes the evidence files.

- 源码入口：`_377_Mold.dpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_377_Mold.dproj`（先运行一次上述脚本生成或矫正）。
