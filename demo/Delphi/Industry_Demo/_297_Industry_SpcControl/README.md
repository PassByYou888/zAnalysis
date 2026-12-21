# _297_Industry_SpcControl · industry SPC control room

**套件**：`Industry_Demo`　**平台**：Delphi / VCL　**编号**：297　**类型**：VCL

![_297_Industry_SpcControl — industry SPC control room](screenshot.jpg)

a bearing-seat bore is measured once per part on a gauged line. The process starts centred and then drifts, which is exactly the situation SPC was invented for: the last ten points are still inside the drawing tolerance, yet the chart already says "special cause". The demo shows both answers at once, because conflating "in tolerance" with "in control" is the single most common quality mistake on a shop floor.

- 源码入口：`_297_Industry_SpcControl.dpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_297_Industry_SpcControl.dproj`（先运行一次上述脚本生成或矫正）。
