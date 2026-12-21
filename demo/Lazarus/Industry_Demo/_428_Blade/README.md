# _428_Blade · blade remaining-life console

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：428　**类型**：FPC / Lazarus

![_428_Blade — blade remaining-life console](screenshot.jpg)

blade remaining-life console. Eight blades are pulled through a 180 day horizon by three picking rules; whichever blade is still standing when it expires has to come off the tower early. Every number comes from the run itself, not from the deck.

- 源码入口：`_428_Blade.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_428_Blade.lpi`（先运行一次上述脚本生成或矫正）。
