# _346_Pill · counting tablets that touch

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：346　**类型**：FPC / Lazarus

![_346_Pill — counting tablets that touch](screenshot.jpg)

The picture is a real overhead shot: white oblong tablets on a black tray. They touch, so one connected region can hold three tablets. The demo runs the honest chain and keeps every intermediate number:

- 源码入口：`_346_Pill.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_346_Pill.lpi`（先运行一次上述脚本生成或矫正）。
