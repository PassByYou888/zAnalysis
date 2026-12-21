# _432_Fefo · drug batch expiry console

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：432　**类型**：FPC / Lazarus

![_432_Fefo — drug batch expiry console](screenshot.jpg)

drug batch expiry console. Nine batches are pulled through a 180 day horizon by three picking rules; whichever batch is still on the shelf when the clock runs out has to be written off. Every number comes from the run itself, not from the deck.

- 源码入口：`_432_Fefo.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_432_Fefo.lpi`（先运行一次上述脚本生成或矫正）。
