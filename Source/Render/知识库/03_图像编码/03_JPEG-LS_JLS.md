# 图像编码知识库 · JPEG-LS（JLS）编解码

> **覆盖**：`Z.JLS.Codec` 两个函数、`TJlsParameters`、10 个 JLS 单元、LOCO-I 预测/上下文建模/Golomb/Run 模式、近无损量化、颜色交织、8/16 位、标记格式。
> **承诺**：给出“输入流是什么、参数怎么填、输出是什么、哪些地方不兼容”；照此可替换阅读约 200KB 的 JLS 家族源码。
> **前置**：`03_图像编码/02_JPEG_编解码.md`（JPEG 与 JPEG-LS 是两种不同标准）。

---

## 第 0 章 最重要的一句话

**JLS 是一个“裸样本流”编解码器，不是 `TMRaster` 插件。**

- 输入：按颜色模式排列的原始样本字节（8 位 1 字节/样本，16 位 2 字节/样本）。
- 输出：同样排列的原始样本字节。
- 它**不做** PNG/BMP 那种文件头解析，也**不认** `TMRaster` 的 BGRA 布局。
- 要把它接到 `TMRaster`，必须自己拆通道、写临时流、再重组。

---

## 第 1 章 公开 API

```pascal
// Z.JLS.Global
TJlsCustomParameters = record
  MaxVal: Integer;   // 最大样本值（不是位深！）
  t1, t2, t3: Integer; // 阈值，0 = 自动
  Reset: Integer;    // 上下文重置，0 = 默认 64
end;

TJlsParameters = record
  width, height: Integer;
  BitsPerSample: Integer;   // 解码时被回填；编码时基本不用
  Components: Integer;      // 1..6
  AllowedLossyError: Integer; // 0 = 无损，>0 = 近无损 NEAR
  Custom: TJlsCustomParameters;
end;

// Z.JLS.Codec
function jpegls_decompress(Source, Output: TCore_Stream; Info: PJlsParameters): Boolean;
function jpegls_compress(Source, Output: TCore_Stream; Info: PJlsParameters): Boolean;
```

### 1.1 参数契约

| 字段 | 编码 | 解码 |
|---|---|---|
| `width/height` | 必填，>0 | 被回填 |
| `BitsPerSample` | **被忽略**（编码器用 `Custom.MaxVal` 推导） | 被回填（实际 bpp） |
| `Components` | 1..6 | 被回填 |
| `AllowedLossyError` | 0=无损；>0=NEAR | 被回填 |
| `Custom.MaxVal` | **真正决定位深**：0→255（8 位），65535→16 位 | 被回填 |
| `Custom.t1/t2/t3` | 0=自动；否则必须满足 `NEAR+1 <= t1 <= t2 <= t3 < MaxVal+1` | 被回填 |
| `Custom.Reset` | 0=默认 64 | 被回填 |

**陷阱**：
- `jpegls_compress` **不检查 `Info=nil`**，直接 `Info^.width`，传 nil 会崩溃。
- 只填 `BitsPerSample=16` 而不填 `MaxVal=65535`，编码器仍按 8 位处理（`MaxVal=0→alpha=256`）。
- `MaxVal` 必须是 `2^bpp - 1`；非 2 的幂会写 LSE 标记，兼容性下降。

### 1.2 返回值与异常

- 成功返回 True；`Execute` 失败返回 False。
- 绝大多数错误走 `error()` → `RaiseInfo` **抛异常**，不是返回 False。
- 截断输入：`read_one_line` 读不满就 `error('Input file is truncated')`。
- 因此调用方要 `try/except`，不能只看 Boolean。

---

## 第 2 章 文件格式与标记

```mermaid
flowchart TB
  SOI[SOI2 $FF8D<br/>本实现写的私有 SOI] --> SOF[SOF_LS $FFF7<br/>帧头]
  SOF --> LSE[LSE $FFF8<br/>参数/映射表 可选]
  LSE --> DRI[DRI 可选]
  DRI --> SOS[SOS $FFDA<br/>扫描头]
  SOS --> ENT[熵编码数据]
  ENT --> EOI[EOI2 $FF9D<br/>本实现写的私有 EOI]
```

| 标记 | 值 | 说明 |
|---|---|---|
| `JPEGLS_MARKER_SOI` | `$FFD8` | 标准 SOI（解码接受） |
| `JPEGLS_MARKER_SOI2` | `$FF8D` | **本实现编码写出**，非标准 |
| `JPEGLS_MARKER_EOI` | `$FFD9` | 标准 EOI（解码接受） |
| `JPEGLS_MARKER_EOI2` | `$FF9D` | **本实现编码写出**，非标准 |
| `SOF_LS` | `$FFF7` | JPEG-LS 帧（SOF55） |
| `LSE` | `$FFF8` | 扩展参数/映射表 |
| `SOS` | `$FFDA` | 扫描 |
| `RSTm` | `$FFD0..D7` | 重启 |

### 2.1 兼容性警告

编码器 `write_marker(FOutputStream, JPEGLS_MARKER_SOI2)` 写出 `FF8D`，结束写 `FF9D`。标准 JPEG-LS 解码器只认 `FFD8/FFD9`，因此：

- 本实现生成的 `.jls` **可能无法被其它 JPEG-LS 工具打开**；
- 本实现能读标准 `FFD8` 文件（`read_marker` 接受两种）；
- 需要标准输出时，把首尾两字节改成 `FF D8` / `FF D9`（若后续标记不受影响）。

### 2.2 LSE 何时出现

- `MaxVal` 不是 `2^bpp-1`；
- 自定义 `t1/t2/t3` 非默认；
- 需要映射表（palette）；
- `Reset` 非默认。
否则不写 LSE，解码器用默认值。

### 2.3 帧头字段

`write_jpegls_frame`：
- `marker_len = 8 + 3*Components`
- `bpp = ceil(log2(alpha))`，`alpha = MaxVal+1`
- 写 `width/height`、`Components`、每分量 `samplingx/samplingy`（本实现恒 1）、`comp_ids=i+1`

---

## 第 3 章 颜色模式与输入布局

```pascal
PLANE_INT = 0;   // 逐平面
LINE_INT  = 1;   // 逐行交织（默认）
PIXEL_INT = 2;   // 逐像素交织
DEFAULT_COLOR_MODE = LINE_INT;
```

| 模式 | 扫描数 | 输入流布局 | 适用 |
|---|---|---|---|
| `PLANE_INT` | `Components` 个扫描 | 先整个 R 平面，再 G，再 B | 多分量、可分平面 |
| `LINE_INT` | 1 个扫描 | 每行 `Components*width` 个样本，按 R,G,B,R,G,B… | 默认，推荐 |
| `PIXEL_INT` | 1 个扫描 | 全图按像素交错 | 单扫描像素交织 |

- 单分量时，`LINE_INT/PIXEL_INT` 会被强制改为 `PLANE_INT`。
- 8 位：每样本 1 字节；16 位：每样本 2 字节（本机字节序，`Pixel=Word`）。
- 编码器 `read_one_line(..., Components*width)` 一次读一整行所有分量。
- 解码器 `write_one_line(..., Components*width)` 原样写回。

**含义**：如果你的 `TMRaster` 是 BGRA，想编码成 RGB 3 分量，需要先写一个 `width*height*3` 的临时流，按 `B,G,R` 或 `R,G,B` 排列（取决于你后续如何解释），再调用 `jpegls_compress`。

---

## 第 4 章 算法核心（LOCO-I）

```mermaid
flowchart TB
  A[当前像素 x 的邻居 a,b,c,d] --> B[MED 预测 Px]
  B --> C[误差 e = x - Px]
  C --> D[梯度 g1=b-d, g2=a-b, g3=c-a]
  D --> E[量化到 9 级 → 365 上下文]
  E --> F[上下文偏置 C[q] 修正]
  F --> G[Golomb-Rice 编码]
  G --> H[更新 A/B/C/N 统计]
  H --> I[每 RESET 步重置]
```

### 4.1 MED 预测

```pascal
function predict(rb, RA, RC: Word): Word;
begin
  MinX := Min(RA, rb); MaxX := Max(RA, rb);
  if RC >= MaxX then Result := MinX
  else if RC <= MinX then Result := MaxX
  else Result := RA + rb - RC;
end;
```

- 这就是 JPEG-LS 的 Median Edge Detector（MED）。
- 邻居：`a=左`、`b=上`、`c=左上`、`d=右上`。
- 边缘处复制上一行/当前行边界样本。

### 4.2 上下文建模

- 三个梯度 `g1=b-d`、`g2=a-b`、`g3=c-a`，各量化到 `-4..4` 九级。
- `9^3=729` 组合，利用符号对称合并为 **365 个上下文**（`CONTEXTS=(729+1)/2=365`）。
- 每个上下文维护：
  - `A[q]`：绝对误差累加；
  - `B[q]`：偏置累加；
  - `C[q]`：偏置修正值；
  - `N[q]`：计数。
- `k = ceil(log2(A/N))` 决定 Golomb 参数。
- 每 `RESET=64` 个样本，`A/B/N` 减半，`C` 相应调整，防止统计漂移。

### 4.3 Golomb-Rice 与 Run 模式

- 普通模式：误差映射到非负 `MErrval`，用 Golomb-Rice 编码；商用一元码，余数用 k 位。
- 平坦区域（`g1=g2=g3=0`）走 **Run 模式**：
  - 连续同值像素游程，`MAXRUN=64`；
  - 游程长度用分级一元码；
  - 中断像素再用 Golomb 编码。
- 位流上限 `MAXCODELEN=24`；`Limit` 控制一元码最大长度，超过走 escape。

### 4.4 阈值

默认 `BASIC_T1=3`、`BASIC_T2=7`、`BASIC_T3=21`。`set_thresholds` 按 `alpha` 缩放：

```
ilambda = 256 div alpha
LAMBDA  = (alpha + 127) div 256
T1 = LAMBDA*(3-2)+2  或  max(3 div ilambda, 2)
T2 = LAMBDA*(7-3)+3  或  max(7 div ilambda, 3)
T3 = LAMBDA*(21-4)+4 或  max(21 div ilambda, 4)
```

近无损时再叠加：
```
T1 += 3*NEAR
T2 += 5*NEAR
T3 += 7*NEAR
```
并强制 `NEAR+1 <= T1 <= T2 <= T3 < alpha`。不满足时退化为相邻阈值。

---

## 第 5 章 近无损（Near-Lossless）

- `AllowedLossyError = NEAR`，`NEAR=0` 为无损。
- 量化步长 `quant = 2*NEAR + 1`。
- 编码误差量化：
```
qdiff = (NEAR + Diff) div quant       (Diff >= 0)
qdiff = -((NEAR - Diff) div quant)    (Diff < 0)
```
- 解码重建：
```
Diff' = quant * qdiff
x' = clip(Px + Diff', 0, MaxVal)
```
- 保证 `|x - x'| <= NEAR`。
- `NEAR` 越大压缩率越高，但细节丢失；常见 1..3。
- `check_compatibility` 要求 `t1 >= NEAR+1`；`NEAR >= alpha-1` 会让梯度上下文失效。

---

## 第 6 章 8 位 / 16 位

| 项 | 8 位 | 16 位 |
|---|---|---|
| `MaxVal` | 255（或 0 默认） | 65535 |
| `alpha` | 256 | 65536 |
| `bpp16` | False | True |
| 每样本字节 | 1 | 2 |
| 内部 `Pixel` | `Word`，高字节 0 | `Word` |
| 输出端序 | `ENDIAN8` 单字节 | 原机端序（小端） |

- 编码器根据 `alpha` 判断：`alpha <= 256` → 8 位；`256 < alpha <= 65536` → 16 位。
- `MaxVal` 必须 <= 65535；`alpha=65536` 是 16 位上限。
- 16 位输入流按本机 `Word` 直接读，跨平台交换需自行转端序。

---

## 第 7 章 使用范式

### 7.1 编码一张 RGB 图（手动拆通道）

```pascal
var
  raw, jls: TMS64;
  p: PRColorEntry;
  i: Integer;
  opt: TJlsParameters;
begin
  raw := TMS64.Create;
  jls := TMS64.Create;
  try
    // 写 LINE_INT 布局：每行 R,G,B...
    mr.ReadyBits;
    p := @mr.Bits^[0];
    for i := 0 to mr.Width * mr.Height - 1 do
    begin
      raw.WriteByte(p^.R);
      raw.WriteByte(p^.G);
      raw.WriteByte(p^.B);
      Inc(p);
    end;
    raw.Position := 0;

    FillChar(opt, SizeOf(opt), 0);
    opt.width := mr.Width;
    opt.height := mr.Height;
    opt.Components := 3;
    opt.BitsPerSample := 8;
    opt.AllowedLossyError := 0;
    opt.Custom.MaxVal := 255;      // 关键
    // t1/t2/t3/Reset 留 0 = 自动

    if not jpegls_compress(raw, jls, @opt) then
      raise Exception.Create('JLS compress failed');
    jls.SaveToFile('out.jls');
  finally
    DisposeObject(raw);
    DisposeObject(jls);
  end;
end;
```

### 7.2 解码回 TMRaster

```pascal
jls.Position := 0;
opt.width := 0; opt.height := 0;
FillChar(opt, SizeOf(opt), 0);
if jpegls_decompress(jls, raw, @opt) then
begin
  // raw 中是 width*height*Components 个样本
  mr.SetSize(opt.width, opt.height);
  // 按 LINE_INT 读回并写 BGRA
end;
```

---

## 第 8 章 反例与错误表

| 反例 | 后果 | 正确做法 |
|---|---|---|
| 只设 `BitsPerSample=16`，不设 `MaxVal` | 按 8 位编码，样本被截断 | `Custom.MaxVal := 65535` |
| 传 `Info=nil` 给 `jpegls_compress` | 空指针崩溃 | 必须传初始化后的 record |
| 用 `TMRaster.Bits` 直接当输入流 | BGRA 4 通道被当 3 通道，错位 | 手动拆 R/G/B 写临时流 |
| 期望输出是 PNG/BMP | 输出是裸样本 + JLS 标记 | 需要容器就自己包 |
| 用标准工具打开本实现 `.jls` | 首标记 `FF8D` 不被识别 | 改成 `FFD8`，尾改 `FFD9` |
| `Components > 6` | 超出 `MAX_COMPONENTS` | 拆成多幅/多扫描 |
| `NEAR` 大于 `MaxVal/2` | 上下文/阈值退化，质量极差 | 用 1..3 |
| `t1/t2/t3` 顺序错误 | `check_compatibility` 返回 10（但编码器忽略返回值） | 保证 `NEAR+1 <= t1 <= t2 <= t3 < alpha` |
| 依赖 Boolean 判断所有失败 | 异常路径不返回 False | `try/except` |
| 16 位流跨平台直接复用 | 端序不同 | 显式转小端/大端 |

| 现象 | 根因 | 修正 |
|---|---|---|
| 解码图像颜色错乱 | 分量顺序/交织模式不匹配 | 统一 `LINE_INT` 的 R,G,B 顺序 |
| 图像只有 1/3 高度 | 输入流按行读，行数不足 | 确保 `height` 行、每行 `Components*width` 样本 |
| 压缩后比原图大 | 图像噪声大/NEAR=0 | 用 NEAR=1..3，或换 JPEG |
| 解码报 “Bad thresholds” | 自定义阈值非法 | 留 0 自动，或按约束设 |
| 16 位图变 8 位 | `MaxVal` 没设 | 设 65535 |
| 解码宽高为 0 | `Info` 未接收/解码失败 | 检查返回值与 `Info` 回填 |

---

## 第 9 章 诚实的不确定清单

| 项 | 依据 | 不确定点 | 建议 |
|---|---|---|---|
| `SOI2=$FF8D` 的来历 | `Jpegmark.pas` | 作者私有修改，非标准 | 视为不兼容标准 |
| `check_compatibility` 返回值被忽略 | `Encoder.Execute` | 可能仍写出非法流 | 自己预校验参数 |
| 16 位端序 | `write_one_line` | 原机端序，未做网络序 | 跨平台显式转换 |
| `PIXEL_INT` 的具体扫描布局 | `Encoder` | 未逐行读像素交织分支 | 需要时回查 |
| 解码 `Info` 的 `Custom` 是否完整 | `Codec.pas` | 只回填 t1/t2/t3/Reset/MaxVal | 其余字段自己初始化 |
| 映射表（palette）支持 | `LSE_MAPTABLE` | 编码器未暴露调色板入口 | 视为不支持调色板编码 |

---

## 结语

- **一句话**：JPEG-LS 用 MED 预测 + 365 上下文 + Golomb-Rice + Run 模式，做到“无损/近无损、低复杂度”；本实现是裸样本流编解码器，不是图像文件库。
- **已纠正的常见幻觉**：
  - “JLS 是 JPEG 的一种扩展，可直接读 jpg” ❌（独立标准、独立标记）。
  - “设 `BitsPerSample` 就能选位深” ❌（看 `MaxVal`）。
  - “输入是 TMRaster” ❌（裸样本流）。
  - “输出能被标准工具打开” ❌（私有 `FF8D/FF9D`）。
  - “`NEAR` 越大越好” ❌（细节换压缩率）。
  - “返回 False 就是全部失败” ❌（多数错误抛异常）。
- **给 AI 的使用规则**：
  1. 先定 `Components` 与交织模式。
  2. 先定 `MaxVal`，再谈位深。
  3. 自己拆/组通道，别直接喂 BGRA。
  4. 参数非法先自检，别依赖 `check_compatibility`。
  5. 需要标准文件时改首尾标记。
