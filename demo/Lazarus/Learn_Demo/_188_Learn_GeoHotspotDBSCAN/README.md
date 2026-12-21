# _188_Learn_GeoHotspotDBSCAN · Learn.GeoHotspotDBSCAN

**套件**：`Learn_Demo`　**平台**：Lazarus / FMX　**编号**：188　**类型**：FMX

![_188_Learn_GeoHotspotDBSCAN — Learn.GeoHotspotDBSCAN](screenshot.jpg)

Learn.GeoHotspotDBSCAN (560 GPS points, 4 planted hotspots plus noise). 算法： Z.Learn.DBSCAN, eps = 350 m in local metric coordinates, min points = 8.

- 源码入口：`_188_Learn_GeoHotspotDBSCAN.lpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_188_Learn_GeoHotspotDBSCAN.lpi`（先运行一次上述脚本生成或矫正）。
