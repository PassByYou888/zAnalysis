# zAnalysis 许可协议统一说明

> 适用项目：`zAnalysis`（GitHub：`PassByYou888/zAnalysis`）
> 规范版本：Z 系 GitHub 开源项目《许可协议统一规范》v1.0（2026-12-21）
> 整理基线：`main` 分支提交 `bc564de`（整理前 HEAD）；本文件只汇总许可事实，不替代根 `LICENSE` 与第三方许可原文，也不构成法律意见。

## 1. 结论速览

- 项目定位：Object Pascal 数据分析、统计、渲染与算法综合库 + 866 台演示
- 根许可：**GPL-3.0-or-later**
- SPDX 标识：`GPL-3.0-or-later`
- 版权归属：Copyright (C) 2026 老张（PassByYou888）；第三方版权归各权利人
- 根许可全文：`LICENSE`（带项目归属头的 GPLv3 全文，README 明确 or later）
- 第三方材料登记：无独立 `THIRD_PARTY_NOTICES.md` 或 `LICENSES/`；第三方来源在 README「版权与授权协议」段列明
- 许可结构：GPL-3.0-or-later 主许可 + 大量第三方/派生组件原许可（未附独立全文目录）
- 商业分发关注度：**高**。GPL 项目叠加 OpenCV 派生、ALGLIB 商业授权要求、NLopt、历史 AES/Int128 来源未清、字体与测试图未留档；缺少独立第三方清单与许可全文目录。

## 2. 原创部分与许可范围

仓库的原创源码、示例、截图与文档由老张编写整理，按根目录 GPL-3.0-or-later 发布；再分发或修改（含二进制）须遵守 GPLv3，提供对应源码并保留版权与第三方归属。

## 3. 第三方组件与派生来源

- CVTool 60 单元（`Source/Render/ZW.MemoryRaster.CVTOOL.*` 等）：57 个文件头引用 OpenCV `modules/...` 源码路径或标注 `Ported from`；OpenCV 4.x 为 Apache-2.0（早期 3.x 为 BSD-3-Clause），须保留上游版权、NOTICE、修改声明与许可全文。
- 图形与图像：AGG 2.4 / AggPasMod（AGG 2.4 Public License）、IJG JPEG（IJG License，Thomas G. Lane）、pascal_jls（MIT）、CharLS 参考（BSD-3-Clause）、libwebp 派生（BSD-3-Clause，Google）、JsonDataObjects（MIT，Andreas Hausladen）。
- 密码与压缩：mbed TLS Blowfish（Apache-2.0，ARM Limited）、MD5 汇编（Peter Sawatzki / Maxim Masiutin，MPL-2.0 或 LGPL-3.0-or-later）、Serpent 参考实现（上游未附明确许可，列为残余风险）。
- 数值与优化：`Z.Learn.*` / `Z.Alg.*` 部分数值核源自 ALGLIB Free Edition（GPL-2.0-or-later；商业授权需另行取得），含 Cephes/Moshier 特殊函数版权；`Z.Learn.NLOPT.*` 来自 NLopt 2.8.0（主体 MIT，Luksan PLIP/PLIS/PNET 子算法 LGPL-2.1-or-later）。
- 历史 AES / Int128：`Source/Z.AES.pas`、`Source/Z.Int128.pas` 仍保留 EldoS / Alexander Ionov 与 eStreamSoftware/delphi-int128 的历史来源注释，尚未替换为洁净实现。

## 4. 非代码资产、预编译产物与外部依赖

- 内置位图字体 `MemoryRaster_DefaultFont.RES`、`MemoryRaster_LargeFont.RES` 等与演示测试图片的原始许可未逐项留档。
- 866 台演示的截图与示例数据；不包含第三方商业数据库或商业控件。

## 5. 专利、标准与名称

- SIFT/SURF、GrabCut、二维码/条码等算法可能涉及独立专利或商标；GPLv3 只授予著作权许可，不提供专利授权或 FTO 分析。
- ALGLIB 商业授权、NLopt 子算法 LGPL 条款与 OpenCV 归属需逐项遵守。

## 6. 分发义务与使用前自评

- 分发源码或二进制前：保留 `LICENSE`、版权声明与源文件头归属；本仓库目前没有独立 `THIRD_PARTY_NOTICES.md` 或 `LICENSES/`，正式分发前须按第 7 节补齐第三方声明与全文。如项目为 GPL 许可，须按 GPLv3 提供对应源码并沿用同一许可。
- 修改第三方文件时：保留原版权头与许可声明，并注明修改内容与日期。
- 商业分发、闭源集成、应用商店或硬件内置前：逐项核对第 3、4、5 节的第三方条款与专利状态；GPL 项目不得把衍生作品改为闭源专有许可。
- 不接受任一残余风险时：先替换相关组件或取得授权，否则不要使用或分发。

## 7. 残余风险与待办

- 历史 AES/Int128 来源与许可状态需继续复核，商业分发前应替换为洁净实现或取得明确授权。
- ALGLIB Free Edition 为 GPL-2.0-or-later；若需商业授权必须另行向 ALGLIB 取得，不能仅依赖本仓库的 GPLv3。
- Serpent、内置字体与测试图片许可未决；OpenCV 派生单元的 NOTICE、修改声明与许可全文未随仓集中提供。
- 无独立 `THIRD_PARTY_NOTICES.md` 与 `LICENSES/`，分发前需按 README 列出项逐项补齐许可全文。

## 8. 维护规则

- 根 `LICENSE` 是根许可的唯一权威文本；本文件只做汇总，冲突时以根许可与第三方原文为准。
- 新增或升级第三方代码、资源、预编译产物时，同步更新 `THIRD_PARTY_NOTICES.md`、`LICENSES/`、源文件头与本文件。
- 第三方许可不得被根许可覆盖或重写；不得删除上游版权头与许可文本。
- 修改本文件须更新整理日期与基线提交。

## 9. 声明

本文件不构成法律意见，不提供专利 FTO 分析，也不构成权利无瑕疵担保。采用前请按自身使用场景核对全部许可原文；有商业或合规疑问时咨询专业律师。
