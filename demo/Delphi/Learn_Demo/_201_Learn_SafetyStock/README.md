# _201_Learn_SafetyStock · Learn.SafetyStock

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：201　**类型**：FMX

![_201_Learn_SafetyStock — Learn.SafetyStock](screenshot.jpg)

Learn.SafetyStock (synthetic daily demand with seasonality). 算法： z-based safety stock, EOQ, reorder point and fill-rate back-test.

- 源码入口：`_201_Learn_SafetyStock.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_201_Learn_SafetyStock.dproj`（先运行一次上述脚本生成或矫正）。
