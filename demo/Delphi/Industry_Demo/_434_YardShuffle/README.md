# _434_YardShuffle · life console: outer UI rebuilt on top of the surviving exe

**套件**：`Industry_Demo`　**平台**：Delphi / VCL　**编号**：434　**类型**：VCL

![_434_YardShuffle — life console: outer UI rebuilt on top of the surviving exe](screenshot.jpg)

life console: outer UI rebuilt on top of the surviving exe. Nine batches are pulled through a 180 day horizon by three picking rules; whichever batch is left standing when it expires is a write-off. Every number comes from the run itself, not from the deck.

- 源码入口：`_434_YardShuffle.dpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

本图取自同编号 Lazarus 构建（源码同源的 LCL 版本），Delphi 二进制未留存对应屏幕截图。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_434_YardShuffle.dproj`（先运行一次上述脚本生成或矫正）。
