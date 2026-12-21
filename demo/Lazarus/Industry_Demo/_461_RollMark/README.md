# _461_RollMark · which guide roller printed the marks on the web

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：461　**类型**：FPC / Lazarus

![_461_RollMark — which guide roller printed the marks on the web](screenshot.jpg)

which guide roller printed the marks on the web. Ported verbatim from `<demos>`\Industry_Demo\_461_RollMark\_461_RollScene.pas (VCL); nothing in here was tied to VCL, so only the uses clause changed: IndustryDemo.Files was carried but never called, and it is dropped here.

- 源码入口：`_461_RollMark.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_461_RollMark.lpi`（先运行一次上述脚本生成或矫正）。
