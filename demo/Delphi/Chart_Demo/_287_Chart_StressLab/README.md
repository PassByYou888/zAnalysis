# _287_Chart_StressLab · Dense data stress lab

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：287　**类型**：FMX

![_287_Chart_StressLab — Dense data stress lab](screenshot.jpg)

`_287_Chart_StressLab` puts four large synthetic datasets through the same chart facade and reports the measured render time in the footer.

- 源码入口：`_287_Chart_StressLab.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_287_Chart_StressLab.dproj`（先运行一次上述脚本生成或矫正）。
