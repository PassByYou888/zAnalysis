# _323_UIWindowLab · UI Window Lab

**套件**：`Render_Demo`　**平台**：Delphi / FMX　**编号**：323　**类型**：FMX

![_323_UIWindowLab — UI Window Lab](screenshot.jpg)

A scene root holds windows, a window holds a content panel, and the window frame is the cheapest proof that pointer capture works.

- 源码入口：`_323_UIWindowLab.dpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_323_UIWindowLab.dproj`（先运行一次上述脚本生成或矫正）。
