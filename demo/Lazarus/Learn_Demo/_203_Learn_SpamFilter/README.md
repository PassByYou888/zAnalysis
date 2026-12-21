# _203_Learn_SpamFilter · Learn.SpamFilter

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：203　**类型**：FMX

![_203_Learn_SpamFilter — Learn.SpamFilter](screenshot.jpg)

Learn.SpamFilter (180 training and 60 test messages). 算法： Z.Learn.TextBayes multinomial naive Bayes with token evidence ranking.

- 源码入口：`_203_Learn_SpamFilter.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_203_Learn_SpamFilter.lpi`（先运行一次上述脚本生成或矫正）。
