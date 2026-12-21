# _335_AppShell · App Shell

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：335　**类型**：FMX

![_335_AppShell — App Shell](screenshot.jpg)

A working back-office application window built from the ZUI layer: ORDERS/STOCK/SETTINGS tabs, live search filtering, record details with picture, SYNC toast, NEW draft row and a modal CANCEL ORDER confirmation.

- 源码入口：`_335_AppShell.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_335_AppShell.lpi`（先运行一次上述脚本生成或矫正）。
