# _334_FlyIn · Fly-in

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：334　**类型**：FMX

![_334_FlyIn — Fly-in](screenshot.jpg)

Entrance and exit animation: solid pieces travel from outside the panel to their layout home one after another, with FlyInChildren, RememberHome, mirrored exit and easing choices (out-cubic, out-back, in-cubic).

- 源码入口：`_334_FlyIn.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_334_FlyIn.lpi`（先运行一次上述脚本生成或矫正）。
