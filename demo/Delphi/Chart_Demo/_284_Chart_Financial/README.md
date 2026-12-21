# _284_Chart_Financial · Financial views

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：284　**类型**：FMX

![_284_Chart_Financial — Financial views](screenshot.jpg)

`_284_Chart_Financial` shows market-style series on category axes: OHLC candles with a moving average, stacked traded volume, an equity band around an explicit base and a negative drawdown area.

- 源码入口：`_284_Chart_Financial.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_284_Chart_Financial.dproj`（先运行一次上述脚本生成或矫正）。
