# zAnalysis 平台、编译器与兼容性统一规范

> 适用项目：`zAnalysis`（GitHub：`PassByYou888/zAnalysis`）
> 规范版本：Z 系 GitHub 开源项目《平台与编译器兼容性统一规范》v1.0（2026-12-21）
> 整理基线：`main` 分支提交 `bc564de`（整理前 HEAD）；证据来自仓库 README、`docs/`、`THIRD_PARTY_NOTICES.md` 与本次文件扫描。

## 1. 规范摘要

- 项目定位：Object Pascal 数据分析、统计、渲染与算法综合库 + 866 台演示
- 实现语言：Object Pascal（Delphi 与 FPC Delphi 模式）
- 已验证平台与编译器：见第 3 节（只列仓库有记录者）。
- 源码设计或可移植目标：1 条，见第 4 节。
- 明确不支持或未实测：2 条，见第 4 节。
- 统一结论：Windows x86_64 上 Delphi 37 与 Lazarus 4.8/FPC 3.2.2 抽台编译与 FPC 全路径 smoke 通过；866 台未全量编译，其他平台未验证。

## 2. 兼容性分级图例

- L1 运行级验证：已在目标 OS/CPU 上编译并实际运行测试、演示或自测通过。
- L2 编译级验证：已在目标 OS/CPU 上编译链接通过，但未运行或仅少量运行。
- L3 源码可用、未记录实测：源码或构建脚本面向该目标，但仓库内没有可核实的构建/运行记录；对外不宣称已支持。
- L4 明确不支持/不适用：编译期拒绝、文档明确不支持或不在项目职责范围。

## 3. 已验证环境

- Windows x86_64：Delphi 37.0（Delphi 13）与 Lazarus 4.8 / FPC 3.2.2。2026-12-20 对各示例套件分别抽一台实编；2026-12-21 复验 Delphi `_217_PrimitiveLanguage` 与 Lazarus `_333_Gallery` 编译链接通过。
- FPC 3.2.2 全路径 smoke 编译（`Z.Core`、`Z.PascalStrings`、`Z.Learn`、`Z.MemoryRaster`、`Z.DrawEngine`、`Z.Json`）499,670 行，输出 `zAnalysis smoke ok`。
- 工程生成：10 份 `pmmake.pms` 重新生成 427 个 `.dproj` 与 439 个 `.lpi`，保留 5 套示例。

## 4. 源码设计目标、未验证平台与不支持项

源码设计或可移植目标：

- 源码按 Delphi / FPC 双编译器维护；Linux、macOS、ARM 等平台未在仓库记录验证。

未验证或明确不支持：

- Linux、macOS、移动端与非 x86_64 目标：未实测。
- 866 台演示并未在最终版本全量逐台编译；仅保留示例套件抽样复验与 FPC 核心 smoke 结论。

## 5. 编译器、语言模式与构建链

- Delphi 37.0（Delphi 13）与 Lazarus 4.8 / FPC 3.2.2；README 未声明更早编译器兼容。
- 保持 `Source/`、`Source/Render/`、`Source/Learn/` 相对层级，许多单元以 `{$I ..\Z.Define.inc}` 引用上级公共定义。
- 工程文件由 pmmake 生成，含 Delphi `.dproj` 与 Lazarus `.lpi`。

## 6. 运行时与外部依赖

- 纯 Pascal 为主；FMX/VCL/LCL 与 OpenGL 绘制接口取决于目标 UI 框架。
- 无强制第三方动态库；部分历史测试图与字体资源随仓提供。

## 7. 兼容性边界与已知限制

- 最终版本仅做示例套件抽台编译复验、FPC 全路径 smoke 与工程生成检查；不宣称 866 台全部编译或运行通过。
- 来源与许可风险未全部关闭，详见许可统一说明。

## 8. 构建与验证入口

- 示例工程已随仓；在仓库根用 pmmake 重新生成/构建：`pmmake demos\...pms --build-tree=... --mode=Release`（具体 pms 见各示例套件目录）。
- FPC 命令行需把 `Source`、`Source/Render`、`Source/Learn` 及依赖目录加入 `-Fu` 与 `-Fi`。

## 9. 复核记录与维护规则

- 本文件整理日期：2026-12-21；整理前基线提交：`bc564de`。
- 本次整理只新增说明文档，不改动源码、工程文件或构建脚本，不把 L2/L3 结论升级为运行级验证。
- 若在目标平台完成真实运行验证，请补充：OS 与版本、CPU 架构、编译器与版本、构建命令、运行或自测结果、日期，再把相应目标从 L2/L3 上调。
- 新增目标平台、编译器版本或条件编译分支时，须同步更新本文件与 README；若只记录理论可移植性，必须明确标注 L3 而非“已支持”。
