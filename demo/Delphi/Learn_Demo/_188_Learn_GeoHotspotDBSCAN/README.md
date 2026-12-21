# _188_Learn_GeoHotspotDBSCAN · Learn.GeoHotspotDBSCAN

**套件**：`Learn_Demo`　**平台**：Delphi / FMX　**编号**：188　**类型**：FMX

![_188_Learn_GeoHotspotDBSCAN — Learn.GeoHotspotDBSCAN](screenshot.jpg)

Learn.GeoHotspotDBSCAN (560 points, 4 hotspots, eps = 350 m, minPts = 8). 算法： Z.Learn.DBSCAN over WGS84 coordinates projected to local metres.

- 源码入口：`_188_Learn_GeoHotspotDBSCAN.dpr`
- 套件索引：[Learn_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Learn_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_188_Learn_GeoHotspotDBSCAN.dproj`（先运行一次上述脚本生成或矫正）。
