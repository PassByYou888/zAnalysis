# _202_Learn_SentimentClassifier · Learn.SentimentClassifier

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：202　**类型**：FMX

![_202_Learn_SentimentClassifier — Learn.SentimentClassifier](screenshot.jpg)

Learn.SentimentClassifier (800 synthetic reviews, TF-IDF + logistic loss). 算法： sublinear TF, smooth IDF, L2 rows, Z.Learn logistic regression.

- 源码入口：`_202_Learn_SentimentClassifier.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_202_Learn_SentimentClassifier.lpi`（先运行一次上述脚本生成或矫正）。
