# _310_Vision_Inspect · visual inspection desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：310　**类型**：FPC / Lazarus

![_310_Vision_Inspect — visual inspection desk](screenshot.jpg)

a panel line runs 12000 units a day and every unit is looked at by a person. A vision station can look at all of them instead, but it flags things: some flags are real defects, some are good parts about to be scrapped. The two mistakes are priced differently - 45 yuan to scrap a good part, 180 yuan to let a defect reach a customer - so the cut-off is not 0.5, it is wherever the money is highest.

- 源码入口：`_310_Vision_Inspect.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_310_Vision_Inspect.lpi`（先运行一次上述脚本生成或矫正）。
