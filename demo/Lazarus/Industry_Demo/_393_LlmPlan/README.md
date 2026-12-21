# _393_LlmPlan · shift console: the outer UI rebuilt as a real VCL form

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：393　**类型**：FPC / Lazarus

![_393_LlmPlan — shift console: the outer UI rebuilt as a real VCL form](screenshot.jpg)

shift console: the outer UI rebuilt as a real VCL form. Four price tiers share a 500 CNY monthly budget; the plan is the mix that keeps weighted quality at 6.97 while the blended price lands at 0.99 CNY/M. All readings come from the run, not from the deck.

- 源码入口：`_393_LlmPlan.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_393_LlmPlan.lpi`（先运行一次上述脚本生成或矫正）。
