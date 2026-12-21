# _471_TorqueAudit · one bolt, three criteria

**套件**：`Industry_Demo`　**平台**：Delphi / VCL　**编号**：471　**类型**：VCL

![_471_TorqueAudit — one bolt, three criteria](screenshot.jpg)

A flange joint is tightened to 120 Nm with the torque-angle method. The torque alone is not enough: a bolt that was hit twice reaches the number with almost no angle, and a bolt that relaxed after tightening still reads right on the wrench. So every bolt is judged on peak torque, the angle turned after the snug point, and the residual torque 24 h later.

- 源码入口：`_471_TorqueAudit.dpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

本图取自同编号 Lazarus 构建（源码同源的 LCL 版本），Delphi 二进制未留存对应屏幕截图。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_471_TorqueAudit.dproj`（先运行一次上述脚本生成或矫正）。
