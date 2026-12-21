# _207_Learn_FFTSpectrum · Learn.FFTSpectrum

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：207　**类型**：FMX

![_207_Learn_FFTSpectrum — Learn.FFTSpectrum](screenshot.jpg)

Learn.FFTSpectrum (1024 samples, three off-bin tones plus noise). 算法： FFTR1D and AbsComplex from Z.Learn, peak search on both spectra.

- 源码入口：`_207_Learn_FFTSpectrum.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_207_Learn_FFTSpectrum.lpi`（先运行一次上述脚本生成或矫正）。
