# _329_FormFlow · Form Flow

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：329　**类型**：FMX

![_329_FormFlow — Form Flow](screenshot.jpg)

A form that validates: Tab focus ring, text fields, radio plan selector, seat drop-down, duration slider, name and email validation with inline errors under the failing field, SUBMIT and RESET.

- 源码入口：`_329_FormFlow.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_329_FormFlow.lpi`（先运行一次上述脚本生成或矫正）。
