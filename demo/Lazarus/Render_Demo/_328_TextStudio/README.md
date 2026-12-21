# _328_TextStudio · Text Studio

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：328　**类型**：FMX

![_328_TextStudio — Text Studio](screenshot.jpg)

Typography, editing and the glyph cache: an edit box with caret, selection, clipboard and navigation keys, a specimen size slider from 12 to 40 px, an accent toggle, F3 glyph-cache switching and measured ink boxes printed at startup.

- 源码入口：`_328_TextStudio.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_328_TextStudio.lpi`（先运行一次上述脚本生成或矫正）。
