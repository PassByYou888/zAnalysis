# _306_SaaS_Subscription · recurring revenue desk

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：306　**类型**：FPC / Lazarus

![_306_SaaS_Subscription — recurring revenue desk](screenshot.jpg)

a company opens the month at 1000 MRR, adds 200 from new logos, expands 150 inside the base, loses 50 to downgrades and 100 to churn, and closes at 1200. Net retention lands on 100 percent, gross retention on 85, and the quick ratio on 2.3 - growth bought for every dollar that leaked.

- 源码入口：`_306_SaaS_Subscription.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_306_SaaS_Subscription.lpi`（先运行一次上述脚本生成或矫正）。
