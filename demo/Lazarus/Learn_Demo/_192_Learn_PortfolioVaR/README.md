# _192_Learn_PortfolioVaR · Learn.PortfolioVaR

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：192　**类型**：FMX

![_192_Learn_PortfolioVaR — Learn.PortfolioVaR](screenshot.jpg)

Learn.PortfolioVaR (500 days, 4 correlated assets, 1,000,000 notional). 算法： historical and Gaussian VaR/CVaR, w_i * Cov(r_i, r_p) / Var(r_p) risk split.

- 源码入口：`_192_Learn_PortfolioVaR.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_192_Learn_PortfolioVaR.lpi`（先运行一次上述脚本生成或矫正）。
