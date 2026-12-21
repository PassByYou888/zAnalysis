# _308_Support_Triage · support ticket triage desk

**套件**：`Industry_Demo`　**平台**：Delphi / VCL　**编号**：308　**类型**：VCL

![_308_Support_Triage — support ticket triage desk](screenshot.jpg)

four service queues, one thousand tickets a day, 6.5 minutes of agent time each. The model reads Chinese text, sorts the ticket into a queue and reports how sure it is. Tickets it is sure about are answered without an agent; tickets it is unsure about go to a human queue, unchanged.

- 源码入口：`_308_Support_Triage.dpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_308_Support_Triage.dproj`（先运行一次上述脚本生成或矫正）。
