# _199_Learn_RecommendNews · Learn.RecommendNews

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：199　**类型**：FMX

![_199_Learn_RecommendNews — Learn.RecommendNews](screenshot.jpg)

Learn.RecommendNews (synthetic reading events over a small catalogue). 算法： TF-IDF content ranker against a popularity baseline, plus cold start.

- 源码入口：`_199_Learn_RecommendNews.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_199_Learn_RecommendNews.dproj`（先运行一次上述脚本生成或矫正）。
