# _323_Rebar_Photo · how rusty is the steel (VCL)

**套件**：`Industry_Demo`　**平台**：Lazarus / FPC / Lazarus　**编号**：323　**类型**：FPC / Lazarus

![_323_Rebar_Photo — how rusty is the steel (VCL)](screenshot.jpg)

Three patches of rebar surface straight off the truck. Rust is not darker than steel, it is redder than steel, so the mask is built on R minus G and not on brightness; a brightness threshold cannot tell the two apart, and the self test proves it. The share of the patch that is rust sets the grade.

- 源码入口：`_323_Rebar_Photo.lpr`
- 套件索引：[Industry_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Industry_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_323_Rebar_Photo.lpi`（先运行一次上述脚本生成或矫正）。
