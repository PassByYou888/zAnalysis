# _433_WipPace · work in progress pacing console

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：433　**类型**：FPC / Lazarus

![_433_WipPace — work in progress pacing console](screenshot.jpg)

work in progress pacing console. Six assembly stations are pulled through a 180 day horizon by three release rules; whichever station is still loaded when the line is due has to be expedited. Every number comes from the run itself, not from the deck.

- 源码入口：`_433_WipPace.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_433_WipPace.lpi`（先运行一次上述脚本生成或矫正）。
