# _477_PthInspect · plated through-hole (PTH) inspection, the way a fab actually argues about it: one board, six holes, four views of each hole, and the hard part is not the threshold, it is putting four views back onto the same hole

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：477　**类型**：FPC / Lazarus

![_477_PthInspect — plated through-hole (PTH) inspection, the way a fab actually argues about it: one board, six holes, four views of each hole, and the hard part is not the threshold, it is putting four views back onto the same hole](screenshot.jpg)

plated through-hole (PTH) inspection, the way a fab actually argues about it: one board, six holes, four views of each hole, and the hard part is not the threshold, it is putting four views back onto the same hole.

- 源码入口：`_477_PthInspect.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_477_PthInspect.lpi`（先运行一次上述脚本生成或矫正）。
