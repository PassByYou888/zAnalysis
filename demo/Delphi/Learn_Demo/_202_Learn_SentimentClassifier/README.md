# _202_Learn_SentimentClassifier · Learn.SentimentClassifier

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：202　**类型**：FMX

![_202_Learn_SentimentClassifier — Learn.SentimentClassifier](screenshot.jpg)

Learn.SentimentClassifier (synthetic labelled review corpus). 算法： TF-IDF logistic regression, training-only vocabulary and IDF.

- 源码入口：`_202_Learn_SentimentClassifier.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_202_Learn_SentimentClassifier.dproj`（先运行一次上述脚本生成或矫正）。
