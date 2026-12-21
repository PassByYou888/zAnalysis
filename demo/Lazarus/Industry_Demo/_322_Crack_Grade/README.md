# _322_Crack_Grade · measuring a crack (VCL)

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：322　**类型**：FPC / Lazarus

![_322_Crack_Grade — measuring a crack (VCL)](screenshot.jpg)

Three close-up strips of concrete, a hairline crack in each. The width is read column by column out of the mask, corrected for the slope of the crack, and then judged against the limit of the exposure class the inspector picks. The same crack passes class one and fails class two-a; that is the whole point.

- 源码入口：`_322_Crack_Grade.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_322_Crack_Grade.lpi`（先运行一次上述脚本生成或矫正）。
