# Z.Cipher 完整知识库 v1（AI 自包含权威版）

> **目标读者**：AI、维护者、安全工程师。  
> **承诺**：读完本文档，无需阅读 `.inc` 源码即可正确调用 Z.Cipher 的全部 API、理解内部实现、避开所有已知陷阱、安全维护代码。  
> **来源**：逐行核对 `Z.Cipher.pas` 及其全部 `.inc`（含 `imp_test.inc` / `imp_BaseDefine.inc` / `imp_TCipher.inc` / `imp_TCipher_Tool.inc` / `imp_TParallelCipher.inc` / `imp_TBlowfish.inc` / `imp_TDES.inc` / `imp_TSHA1.inc` / `imp_TSHA256.inc` / `imp_TSHA512.inc` / `imp_TSHA3.inc` / `imp_TLBC.inc` / `imp_THashMD5.inc` / `imp_Misc.inc` / `imp_XXTEA.inc` / `imp_TRC6.inc` / `imp_TSerpent.inc` / `imp_TMars.inc` / `imp_TRijndael.inc` / `imp_TTwofish.inc` / `imp_QuantumCryptography.inc` / `intf_TRijndael_Tables.inc`）。  
> **版本**：基于源码当前状态（含所有 FPC -O2 优化安全修复）。

---

## 目录

- [第 0 章 快速定位与设计哲学](#第-0-章-快速定位与设计哲学)
- [第 1 章 文件清单与依赖](#第-1-章-文件清单与依赖)
- [第 2 章 类型系统（密钥/块/上下文/摘要）](#第-2-章-类型系统)
- [第 3 章 枚举：THashSecurity 与 TCipherSecurity](#第-3-章-枚举)
- [第 4 章 哈希算法详解](#第-4-章-哈希算法详解)
- [第 5 章 块密码详解](#第-5-章-块密码详解)
- [第 6 章 流密码详解](#第-6-章-流密码详解)
- [第 7 章 TMISC 工具类](#第-7-章-tmisc-工具类)
- [第 8 章 TCipher 静态门面类](#第-8-章-tcipher-静态门面类)
- [第 9 章 TCipher_Tool_Base 与实例类](#第-9-章-tcipher_tool_base-与实例类)
- [第 10 章 TParallelCipher 并行加密](#第-10-章-tparallelcipher-并行加密)
- [第 11 章 密码学辅助函数](#第-11-章-密码学辅助函数)
- [第 12 章 量子抗性密码与流加密](#第-12-章-量子抗性密码与流加密)
- [第 13 章 自测试框架](#第-13-章-自测试框架)
- [第 14 章 已知修复与 FPC -O2 兼容性](#第-14-章-已知修复与-fpc--o2-兼容性)
- [第 15 章 常见错误对照表](#第-15-章-常见错误对照表)
- [第 16 章 维护指南](#第-16-章-维护指南)
- [第 17 章 不确定清单](#第-17-章-不确定清单)
- [第 18 章 自我检查问答](#第-18-章-自我检查问答)

---

## 第 0 章 快速定位与设计哲学

### 0.1 Z.Cipher 是什么

Z.Cipher 是 Z 框架的密码学与哈希基础设施，为 Delphi / FPC 提供统一的对称加密、哈希、密钥派生、密码校验、流加密能力。

```mermaid
flowchart TD
    L0["应用层：业务/密码校验/文件加密"] --> L1["门面层：TCipher / TCipher_Tool_Base / 全局函数"]
    L1 --> L2["算法层：哈希 / 块密码 / 流密码 / 量子抗性"]
    L2 --> L3["原语层：MD5/SHA-1/SHA-2/SHA-3/DES/Blowfish/LBC/AES/..."]
    L3 --> L4["依赖：Z.Core（内存/原子/线程池）/ Z.AES / Z.UnicodeMixedLib"]
```

### 0.2 核心设计取舍

| # | 取舍 | 说明 |
|:-:|---|---|
| 1 | **跨编译器** | Delphi / FPC 均支持；`Z.Define.inc` 抹平宏差异 |
| 2 | **无 Move / 无 FillChar** | 项目约定用 `CopyPtr` / `FillPtr`，避免 FPC -O2 下别名分析问题 |
| 3 | **对齐安全** | 所有块密码在入口/出口用 `CopyPtr` 通过本地对齐 DWORD 数组中转，避免 `PDWORD(@byteArray[0])` 的未对齐访问 |
| 4 | **归零敏感数据** | 密钥、明文、中间状态在函数返回前用 `FillPtr` 擦除 |
| 5 | **静态门面 + 实例类** | `TCipher` 提供无状态静态 API；`TCipher_Tool_Base` 提供有状态实例 API |
| 6 | **多模式支持** | ECB（默认）、CBC（用全局 `SystemCBC` 加盐）、tail 处理 |
| 7 | **可选并行** | `{$IFDEF Parallel}` 时启用 `TParallelCipher`，小数据自动降级串行 |
| 8 | **密钥风格自描述** | `TCipherKeyBuffer` 第一个字节是 `TCipherKeyStyle`，后面是密钥材料 |
| 9 | **量子抗性** | `GenerateQuantumCryptographyPassword` 用 SHAKE256 生成 512-bit 派生密码 |
| 10 | **自测试** | `TestCoreCipher` 运行全部标准向量（RFC 1321 / FIPS 180-4 / FIPS 202 / FIPS 46-3 / FIPS 197） |

---

## 第 1 章 文件清单与依赖

### 1.1 `Z.Cipher.pas` 的 includes 顺序（implementation 段）

```pascal
{$I Z.Cipher.imp_BaseDefine.inc}         // 常量/查表/类型（Blowfish S-box、Pi2048、Mars S-box、SHA1 常量、BCSalts）
{$I Z.Cipher.imp_TCipher.inc}            // TCipher 静态类实现
{$I Z.Cipher.imp_TParallelCipher.inc}    // TParallelCipher + 全局 Sequential 加密函数
{$I Z.Cipher.imp_TBlowfish.inc}          // Blowfish
{$I Z.Cipher.imp_TDES.inc}               // DES / Triple DES
{$I Z.Cipher.imp_TSHA1.inc}              // SHA-1
{$I Z.Cipher.imp_TSHA256.inc}            // SHA-256
{$I Z.Cipher.imp_TSHA512.inc}            // SHA-512
{$I Z.Cipher.imp_TSHA3.inc}              // SHA-3 / SHAKE
{$I Z.Cipher.imp_TLBC.inc}               // LBC / LQC
{$I Z.Cipher.imp_THashMD5.inc}           // MD5
{$I Z.Cipher.imp_Misc.inc}               // LMD / LSC / RNG / ELF / Mix128 / Transform
{$I Z.Cipher.imp_XXTEA.inc}              // XXTEA
{$I Z.Cipher.imp_TRC6.inc}               // RC6
{$I Z.Cipher.imp_TSerpent.inc}           // Serpent
{$I Z.Cipher.imp_TMars.inc}              // MARS
{$I Z.Cipher.imp_TRijndael.inc}          // Rijndael（含 intf_TRijndael_Tables.inc 的 T1..T8/U1..U4/S5/rcon）
{$I Z.Cipher.imp_TTwofish.inc}           // Twofish
{$I Z.Cipher.imp_TCipher_Tool.inc}       // TCipher_Tool_Base 及所有子类 + 工厂
{$I Z.Cipher.imp_QuantumCryptography.inc}// 量子抗性密码 / 流加密
{$I Z.Cipher.imp_test.inc}               // TestCoreCipher 自测试
```

### 1.2 外部依赖

```pascal
uses
  Types, SysUtils, Math, TypInfo,
{$IFDEF FastMD5}
  Z.MD5,
{$ENDIF}
  Z.Core,                // 内存、原子、线程池、MT19937
  Z.AES,                 // AES 加解密原语
  Z.UnicodeMixedLib,     // umlBase64EncodeBytes / umlMD5 / umlCRC16 / umlCRC32 / ...
  Z.MemoryStream,        // TMS64 / TMem64
  Z.PascalStrings,       // TCipherString / TListPascalString
  Z.UPascalStrings,      // U_String
  Z.ListEngine;          // THashStringList / TListString
```

### 1.3 `initialization` / `finalization`

```pascal
initialization
  InitSysCBCAndDefaultKey(Int64($F0F0F0F0F0F00F0F));
finalization
  SetLength(SystemCBC, 0);
```

`InitSysCBCAndDefaultKey` 做两件事：
1. 创建 64 KB 的 `SystemCBC` 加盐流（用 `TMISC.Random64` 从 `TInt64` 种子生成）。
2. `{$IFDEF Parallel}` 时设置 `DefaultParallelDepth := Get_Parallel_Granularity`（来自 Z.Core）和 `ParallelTriggerCondition := 1024`。

---

## 第 2 章 类型系统

### 2.1 密钥类型

```pascal
TKey64  = array [0..7]  of Byte;   // 64-bit
TKey128 = array [0..15] of Byte;   // 128-bit
TKey256 = array [0..31] of Byte;   // 256-bit
PKey64/PKey128/PKey256 = ^...;
```

**契约**：字节数组，仅 1 字节对齐保证。**禁止**直接 `PDWORD(@key[0])^` 访问（除非在同一函数内先 `CopyPtr` 到本地对齐数组）。

### 2.2 块类型

```pascal
TDESBlock      = array [0..7]  of Byte;   // DES/Blowfish 8-byte block
TBFBlock       = array [0..1]  of DWORD;  // Blowfish 8-byte block (2 DWORD)
TLBCBlock      = array [0..3]  of DWORD;  // LBC 16-byte block (4 DWORD)
TLQCBlock      = array [0..1]  of DWORD;  // LQC 8-byte block (2 DWORD)
TXXTEABlock    = array [0..63] of Byte;   // XXTEA 64-byte block
TRC6Block      = array [0..15] of Byte;   // RC6 16-byte block
TSerpentBlock  = array [0..15] of Byte;   // Serpent 16-byte block
TMarsBlock     = array [0..15] of Byte;   // MARS 16-byte block
TRijndaelBlock = array [0..15] of Byte;   // Rijndael 16-byte block
TTwofishBlock  = array [0..15] of Byte;   // Twofish 16-byte block
```

### 2.3 上下文类型

```pascal
TBFContext = packed record
  PBox: array [0..(BFRounds+1)] of DWORD;  // 18 DWORD
  SBox: array [0..3, 0..255] of DWORD;     // 4x256 DWORD
end;

TDESContext = packed record
  TransformedKey: array [0..31] of DWORD;
  Encrypt: Boolean;
end;

TTripleDESContext      = array [0..1] of TDESContext;    // K1,K2,K1
TTripleDESContext3Key  = array [0..2] of TDESContext;    // K1,K2,K3

TLBCContext = packed record
  Encrypt: Boolean;
  Dummy: array [0..2] of Byte;
  Rounds: Integer;
  case Byte of
    0: (SubKeys64: array [0..15] of TKey64);
    1: (SubKeysInts: array [0..3, 0..7] of DWORD);
end;

TLSCContext = packed record
  index: Integer;
  Accumulator: Integer;
  SBox: array [0..255] of Byte;
end;

TRNG32Context = array [0..3] of Byte;
TRNG64Context = array [0..7] of Byte;

TRC6Key    = array [0..((cRC6_NumRounds*2)+3)] of DWORD;  // 44 DWORD for Rounds=20
TSerpentkey= array [0..131] of DWORD;                      // 132 DWORD
TMarskey   = array [0..39] of DWORD;                       // 40 DWORD

TRijndaelkey = packed record
  NumRounds: DWORD;
  rk, drk: array [0..14, 0..7] of DWORD;
end;

TTwofishKey = record
  ExpandedKey: array [0..39] of DWORD;
  SBoxKey: array [0..3] of DWORD;
  SBox0: array [0..255] of Byte;
  SBox1: array [0..255] of Byte;
  SBox2: array [0..255] of Byte;
  SBox3: array [0..255] of Byte;
  KeyLen: Integer;
end;
```

### 2.4 摘要类型

```pascal
TMD5Digest       = array [0..15] of Byte;   // 16 bytes
TSHA1Digest      = array [0..19] of Byte;   // 20 bytes
TSHA256Digest    = array [0..31] of Byte;   // 32 bytes
TSHA512Digest    = array [0..63] of Byte;   // 64 bytes
TSHA3_224_Digest = array [0..27] of Byte;   // 28 bytes
TSHA3_256_Digest = array [0..31] of Byte;   // 32 bytes
TSHA3_384_Digest = array [0..47] of Byte;   // 48 bytes
TSHA3_512_Digest = array [0..63] of Byte;   // 64 bytes
```

### 2.5 增量哈希上下文

```pascal
TMD5Context = packed record
  Count: array [0..1] of DWORD;   // 64-bit bit counter
  State: TTransformOutput;        // 4 DWORD chaining state
  Buf: array [0..63] of Byte;
end;

TSHA1Context = packed record
  sdHi, sdLo: DWORD;              // 64-bit bit counter
  sdIndex: NativeUInt;
  sdHash: array [0..4] of DWORD;  // 5 DWORD chaining state
  sdBuf: array [0..63] of Byte;
end;

TLMDContext = packed record
  DigestIndex: Integer;
  Digest: array [0..255] of Byte;
  KeyIndex: Integer;
  case Byte of
    0: (KeyInts: array [0..3] of DWORD);
    1: (key: TKey128);
end;

TSHA3Context = record  // TSHA3 私有嵌套类型
  HashLength: DWORD;
  BlockLen: DWORD;
  Buffer: array of Byte;
  BufSize: DWORD;
  a, b: array [0..24] of UInt64;
  c, d: array [0..4] of UInt64;
end;
```

### 2.6 密钥缓冲区

```pascal
TCipherKeyStyle = (cksNone, cksKey64, cks3Key64, cksKey128, cksKey256,
                   cks2IntKey, cksIntKey, ckyDynamicKey);
TCipherKeyBuffer = TBytes;  // 第一个字节是 TCipherKeyStyle
PCipherKeyBuffer = ^TCipherKeyBuffer;
```

**布局**：
| Style | 总长 | 布局 |
|---|---|---|
| `cksNone` | 1 | `[style]` |
| `cksKey64` | 9 | `[style][8 bytes key]` |
| `cksKey128` | 17 | `[style][16 bytes key]` |
| `cksKey256` | 33 | `[style][32 bytes key]` |
| `cks3Key64` | 25 | `[style][3 x 8 bytes]` |
| `cks2IntKey` | 9 | `[style][2 x 4 bytes]` |
| `cksIntKey` | 5 | `[style][4 bytes]` |
| `ckyDynamicKey` | 5+N | `[style][4 bytes keySize][N bytes key]` |

---

## 第 3 章 枚举

### 3.1 THashSecurity

```pascal
THashSecurity = (
  hsNone,
  hsFastMD5, hsMD5, hsSHA1, hsSHA256, hsSHA512,
  hsSHA3_224, hsSHA3_256, hsSHA3_384, hsSHA3_512,
  hs256, hs128, hs64, hs32, hs16,
  hsELF, hsELF64, hsMix128,
  hsCRC16, hsCRC32);
THashSecuritys = set of THashSecurity;
```

**`CAllHash`** 包含全部 20 项。

**输出长度表**：
| 枚举 | 名称 | 字节数 |
|---|---|---|
| `hsNone` | None | 0 |
| `hsFastMD5` | FastMD5 | 16 |
| `hsMD5` | MD5 | 16 |
| `hsSHA1` | SHA1 | 20 |
| `hsSHA256` | SHA256 | 32 |
| `hsSHA512` | SHA512 | 64 |
| `hsSHA3_224` | SHA3_224 | 28 |
| `hsSHA3_256` | SHA3_256 | 32 |
| `hsSHA3_384` | SHA3_384 | 48 |
| `hsSHA3_512` | SHA3_512 | 64 |
| `hs256` | 256 | 256 |
| `hs128` | 128 | 128 |
| `hs64` | 64 | 64 |
| `hs32` | 32 | 32 |
| `hs16` | 16 | 16 |
| `hsELF` | ELF | 4 |
| `hsELF64` | ELF64 | 8 |
| `hsMix128` | Mix128 | 4 |
| `hsCRC16` | CRC16 | 2 |
| `hsCRC32` | CRC32 | 4 |

### 3.2 TCipherSecurity

```pascal
TCipherSecurity = (
  csNone,
  csDES64, csDES128, csDES192,
  csBlowfish, csLBC, csLQC, csRNG32, csRNG64, csLSC,
  csXXTea512,
  csRC6, csSerpent, csMars, csRijndael, csTwoFish,
  csAES128, csAES192, csAES256);
TCipherSecurityArray = array of TCipherSecurity;
```

**`AllCipher`** 返回 19 个元素的数组（含 `csNone`）。

**密钥风格映射 `CCipherKeyStyle`**：

| 密码 | KeyStyle | 说明 |
|---|---|---|
| `csNone` | `cksNone` | 无密钥 |
| `csDES64` | `cksKey64` | 8 字节 |
| `csDES128` | `cksKey128` | 16 字节 |
| `csDES192` | `cks3Key64` | 24 字节 |
| `csBlowfish` | `cksKey128` | 16 字节 |
| `csLBC` | `cksKey128` | 16 字节 |
| `csLQC` | `cksKey128` | 16 字节 |
| `csRNG32` | `cksIntKey` | 4 字节 |
| `csRNG64` | `cks2IntKey` | 8 字节 |
| `csLSC` | `ckyDynamicKey` | 动态 |
| `csXXTea512` | `cksKey128` | 16 字节 |
| `csRC6` | `ckyDynamicKey` | 动态（内部 LMD-256 派生） |
| `csSerpent` | `ckyDynamicKey` | 动态 |
| `csMars` | `ckyDynamicKey` | 动态 |
| `csRijndael` | `ckyDynamicKey` | 动态 |
| `csTwoFish` | `ckyDynamicKey` | 动态 |
| `csAES128` | `ckyDynamicKey` | 动态 |
| `csAES192` | `ckyDynamicKey` | 动态 |
| `csAES256` | `ckyDynamicKey` | 动态 |

### 3.3 块大小速查

| 密码 | 块字节 | 密钥风格 |
|---|---|---|
| DES64/128/192 | 8 | 固定 |
| Blowfish | 8 | 128-bit |
| LBC | 16 | 128-bit |
| LQC | 8 | 128-bit |
| XXTea512 | 64 | 128-bit |
| RC6 | 16 | 256-bit 派生 |
| Serpent | 16 | 256-bit 派生 |
| Mars | 16 | 256-bit 派生 |
| Rijndael | 16 | 256-bit 派生 |
| TwoFish | 16 | 256-bit 派生 |
| AES128/192/256 | 16 | 128/192/256-bit 派生 |
| RNG32 | 1（流） | 4 字节 |
| RNG64 | 1（流） | 8 字节 |
| LSC | 1（流） | 动态 |

---

## 第 4 章 哈希算法详解

### 4.1 MD5（`imp_THashMD5.inc` + `imp_Misc.inc` 的 `Transform`）

**API**：
```pascal
class procedure THashMD5.GenerateMD5Key(var key: TKey128; const Bytes_: TBytes);
class procedure THashMD5.HashMD5(var Digest: TMD5Digest; const Buf; BufSize: NativeInt);
class procedure THashMD5.ByteBuffHashMD5(var Digest: TMD5Digest; const Bytes_: TBytes);
class procedure THashMD5.InitMD5(var Context: TMD5Context);
class procedure THashMD5.UpdateMD5(var Context: TMD5Context; const Buf; BufSize: NativeInt);
class procedure THashMD5.FinalizeMD5(var Context: TMD5Context; var Digest: TMD5Digest);
```

**标准向量**（`imp_test.inc` 验证）：
- `MD5("")` = `d41d8cd98f00b204e9800998ecf8427e`
- `MD5("abc")` = `900150983cd24fb0d6963f7d28e17f72`
- `MD5("message digest")` = `f96b697d7cb7938d525a2f31aaf161d0`
- `MD5("a..z")` = `c3fcd3d76192e4007dfb496cca67e13b`
- `MD5(A-Z a-z 0-9)` = `d174ab98d277d9f5a5611c2c9f419d9f`
- `MD5(80 digits)` = `57edf4a22be3c955ac49da2e2107b67a`

**关键修复**：
1. `GenerateMD5Key` 原代码只计算 `d` 但**从不写回 key**。已修复为 `CopyPtr(@d, @key, 16)`。
2. 空输入时 `Bytes_[0]` 越界访问。已修复：`Length(Bytes_) = 0` 时 `FillPtr(@key, 16, 0)` 并返回。
3. `FinalizeMD5` 删除了 `CopyPtr(@Context, @Context, ...)` 自拷贝（FPC -O2 下 UB）。
4. `UpdateMD5` 的进位检测改为 RFC 1321 标准模式：
   ```pascal
   AddLo := DWORD(BufSize) shl 3;
   OldLo := Context.Count[0];
   inc(Context.Count[0], AddLo);
   if Context.Count[0] < OldLo then inc(Context.Count[1]);
   inc(Context.Count[1], DWORD(BufSize) shr 29);
   ```
5. 循环计数器从 `Word` 改为 `Integer`。

### 4.2 SHA-1（`imp_TSHA1.inc`）

**API**：
```pascal
class procedure TSHA1.SHA1(var Digest: TSHA1Digest; const Buf; BufSize: NativeUInt);
class procedure TSHA1.ByteBuffSHA1(var Digest: TSHA1Digest; const Bytes_: TBytes);
class procedure TSHA1.InitSHA1(var Context: TSHA1Context);
class procedure TSHA1.UpdateSHA1(var Context: TSHA1Context; const Buf; BufSize: NativeUInt);
class procedure TSHA1.FinalizeSHA1(var Context: TSHA1Context; var Digest: TSHA1Digest);
```

**标准向量**：
- `SHA1("")` = `da39a3ee5e6b4b0d3255bfef95601890afd80709`
- `SHA1("abc")` = `a9993e364706816aba3e25717850c26c9cd0d89d`
- `SHA1(56 chars)` = `84983e441c3bd26ebaae4aa1f95129e5e54670f1`
- `SHA1(112 chars)` = `a49b2446a02c645bf419f995b67091253a04a259`

**关键修复**：
- `SHA1Hash` 中 `CopyPtr(@sdBuf, @w, SizeOf(w))` 从 64 字节缓冲区读了 320 字节，溢出 256 字节。已修复为 `CopyPtr(@sdBuf[0], @w[0], SizeOf(sdBuf))`。
- `w[]` 数组显式 `FillPtr` 清零。
- `SHA1UpdateLen` 用显式 `DWORD()` 转换避免 64 位宽度问题。

### 4.3 SHA-256（`imp_TSHA256.inc`）

**API**：
```pascal
class procedure TSHA256.SHA256(var Digest: TSHA256Digest; const Buf; BufSize: NativeUInt);
```

**标准向量**：
- `SHA256("")` = `e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855`
- `SHA256("abc")` = `ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad`
- `SHA256(56 chars)` = `248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1`

**关键修复**：
- 循环计数器 `ShortInt` → `Integer`。
- `Digest` 状态通过本地 `State: array[0..7] of DWORD` 中转（`CopyPtr`），避免 8 字节对齐假设。
- `ChunkBuf` 显式 `FillPtr` 清零。
- `w[]` 消息调度显式清零。

### 4.4 SHA-512（`imp_TSHA512.inc`）

**API**：
```pascal
class procedure TSHA512.SHA512(var Digest: TSHA512Digest; const Buf; BufSize: UInt64);
```

**标准向量**：
- `SHA512("")` = `cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e`
- `SHA512("abc")` = `ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f`

**关键修复**：
- `Digest` 通过本地 `State: array[0..7] of UInt64` 中转。
- `ChunkBuf` 显式清零。
- `w[]` 显式清零。

### 4.5 SHA-3 / SHAKE（`imp_TSHA3.inc`）

**API**：
```pascal
class procedure TSHA3.SHA224(var Digest: TSHA3_224_Digest; Buf: PByte; BufSize: NativeInt);
class procedure TSHA3.SHA256(var Digest: TSHA3_256_Digest; Buf: PByte; BufSize: NativeInt);
class procedure TSHA3.SHA384(var Digest: TSHA3_384_Digest; Buf: PByte; BufSize: NativeInt);
class procedure TSHA3.SHA512(var Digest: TSHA3_512_Digest; Buf: PByte; BufSize: NativeInt);
class procedure TSHA3.SHAKE128(const Digest: PCCByteArray; Buf: PByte; BufSize: NativeInt; Limit: Integer);
class procedure TSHA3.SHAKE256(const Digest: PCCByteArray; Buf: PByte; BufSize: NativeInt; Limit: Integer);
```

**标准向量**：
- `SHA3-256("")` = `a7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a`
- `SHA3-256("abc")` = `3a985da74fe225b2045c172d6bd390bd855f086e3e9d525b46bfe24511431532`
- `SHAKE128("")` 256-bit = `7f9c2ba4e88f827d616045507605853ed73b8093f6efbc88eb1a6eacfa66ef26`
- `SHAKE256("")` 256-bit = `46b9dd2b0ba88d13233b3feb743eeb243fcd52ea62b81b82b50c27646ed5762f`

**关键修复**：
1. **CRITICAL**：`FinalizeSHA3` 和 `FinalizeSHAKE` 的填充长度公式从 `(BlockLen - 2) - (BufSize + 1)` 改为 `BlockLen - BufSize - 2`。原公式少填 1 字节，导致 `BlockLen - 2` 处的字节保留旧值，哈希不确定。
2. **CRITICAL**：`FinalizeSHA3` 按整 8 字节 lane 写入，SHA3-224（HashLength=28）会越界写 4 字节。已修复为 `bytes := Min(8, HashLength - i)`。
3. **CRITICAL**：`FinalizeSHAKE` 的 chunk 长度计算 `Min(Size, Limit - k)` 从第二轮起为负数（无符号回绕成巨大值），导致越界写。已修复为 `ChunkSize := Min(Remaining, BlockLen)`。
4. **SEVERE**：`PUInt64(@Context.Buffer[i])^` 和 `PUInt64(@output^[i])^` 假设 8 字节对齐。已修复为通过本地 `UInt64` + `CopyPtr`。
5. **SEVERE**：`Context.Buffer` 未清零。已修复：`SetLength` 后立即 `FillPtr`。
6. `Context.Buffer` 在 `SetLength(_, 0)` 前显式清零。
7. `FillPtrByte` → `FillPtr`。

### 4.6 LMD 自定义哈希（`imp_Misc.inc`）

**API**：
```pascal
class procedure THashMD.GenerateLMDKey(var key; KeySize: Integer; const Bytes_: TBytes);
class procedure THashMD.HashLMD(var Digest; DigestSize: Integer; const Buf; BufSize: NativeInt);
class procedure THashMD.ByteBuffHashLMD(var Digest; DigestSize: Integer; const Bytes_: TBytes);
class procedure THashMD.InitLMD(var Context: TLMDContext);
class procedure THashMD.UpdateLMD(var Context: TLMDContext; const Buf; BufSize: NativeInt);
class procedure THashMD.FinalizeLMD(var Context: TLMDContext; var Digest; DigestSize: Integer);
```

**算法**：
- 内部 256 字节 `Digest` 环 + 128-bit `key`。
- 初始 `Digest` = Pi2048 常数表（256 字节）。
- `Update` 逐字节 XOR 到 `Digest` 和 `key`；`key` 满 8 字节时执行 4 轮 Mix128 混合。
- `Finalize` 用 `TLBC.InitEncryptLBC` + 8 轮加密 `Digest`。

**契约**：
- `DigestSize` 可小于 256；大于 256 时用 0 填充到 `DigestSize`。
- 常用 `DigestSize`：16/32/64/128/256。

### 4.7 ELF / ELF64 / Mix128（`imp_Misc.inc`）

```pascal
class procedure TMISC.HashELF(var Digest: DWORD; const Buf; BufSize: NativeUInt);
class procedure TMISC.HashELF64(var Digest: Int64; const Buf; BufSize: NativeUInt);
class procedure TMISC.HashMix128(var Digest: DWORD; const Buf; BufSize: NativeInt);
class procedure TMISC.Mix128(var x: T128Bit);
```

**ELF**：`Digest := (Digest shl 4) + byte`；`x := Digest and $F0000000`；`if x <> 0 then Digest := Digest xor (x shr 24)`；`Digest := Digest and (not x)`。

**Mix128**：对 `T128Bit`（4 DWORD）做 4 轮混合，每轮 8 步（`inc AA,DD; AA xor AA shr 7; ...`）。

### 4.8 CRC16 / CRC32

来自 `Z.UnicodeMixedLib`：
- `umlCRC16(PByte, NativeUInt): Word`
- `umlCRC32(PByte, NativeUInt): Cardinal`

### 4.9 增量哈希 API 一致性

所有哈希算法均支持增量：
```pascal
Init...; Update...(buf1, size1); Update...(buf2, size2); Finalize...;
```
等价于 `Hash...(整个连续缓冲区)`。`imp_test.inc` 对 SHA-1、MD5、LMD 均做了验证。

---

## 第 5 章 块密码详解

### 5.1 DES / Triple DES（`imp_TDES.inc`）

**API**：
```pascal
class procedure TDES.EncryptDES(const Context: TDESContext; var Block: TDESBlock);
class procedure TDES.EncryptTripleDES(const Context: TTripleDESContext; var Block: TDESBlock);
class procedure TDES.EncryptTripleDES3Key(const Context: TTripleDESContext3Key; var Block: TDESBlock);
class procedure TDES.InitEncryptDES(const key: TKey64; var Context: TDESContext; Encrypt: Boolean);
class procedure TDES.InitEncryptTripleDES(const key: TKey128; var Context: TTripleDESContext; Encrypt: Boolean);
class procedure TDES.InitEncryptTripleDES3Key(const Key1, Key2, Key3: TKey64; var Context: TTripleDESContext3Key; Encrypt: Boolean);
class procedure TDES.ShrinkDESKey(var key: TKey64);
```

**标准向量**（FIPS 46-3）：
- Key = `133457799BBCDFF1`，Plain = `0123456789ABCDEF`，Cipher = `85E813540F0AB405`。

**关键修复**：
- `EncryptDES` 用 `CopyPtr` 把 `Context.TransformedKey` 拷到本地对齐 `localKey: array[0..31] of DWORD`，避免未对齐 DWORD 读取。
- `InitEncryptDES` 用本地 `localKey: array[0..31] of DWORD` 构建调度，再 `CopyPtr` 到 `Context.TransformedKey`。
- `JoinBlock` / `SplitBlock` 显式字节展开，避免 `TInt64` 联合体的对齐假设。
- `ShrinkDESKey` 用本地 `Lo, Hi: DWORD` 中转。

**Triple DES 结构**：
- 2-key：`E(K1) D(K2) E(K1)`（`TTripleDESContext` 只存两个 context，用 `Encrypt` 标志决定方向）。
- 3-key：`E(K3) D(K2) E(K1)`（`EncryptTripleDES3Key` 按 `[2],[1],[0]` 顺序调用）。

### 5.2 Blowfish（`imp_TBlowfish.inc`）

**API**：
```pascal
class procedure TBlowfish.EncryptBF(const Context: TBFContext; var Block: TBFBlock; Encrypt: Boolean);
class procedure TBlowfish.InitEncryptBF(key: TKey128; var Context: TBFContext);
```

**标准向量**：128-bit 零密钥 / 零明文 → `4EF997456198DD78`。

**实现要点**：
- 忠实移植 mbed TLS 实现。
- `F(x)` 函数：`((SBox[0,a] + SBox[1,b]) xor SBox[2,c]) + SBox[3,d]`。
- 入口/出口用 `Endian()` 做 big-endian 转换。
- `InitEncryptBF` 中密钥逐字节 XOR 到 P-array，然后连续用 Blowfish 自身生成 P/S-box。

### 5.3 LBC / LQC（`imp_TLBC.inc`）

**API**：
```pascal
class procedure TLBC.EncryptLBC(const Context: TLBCContext; var Block: TLBCBlock);
class procedure TLBC.EncryptLQC(const key: TKey128; var Block: TLQCBlock; Encrypt: Boolean);
class procedure TLBC.InitEncryptLBC(const key: TKey128; var Context: TLBCContext; Rounds: Integer; Encrypt: Boolean);
```

**LBC**：16 字节块（4 DWORD），`Rounds` 必须是偶数且在 `[4,16]`。每轮用 `SubKeys64[R]` 作为密钥。

**LQC**：8 字节块（2 DWORD），固定 4 轮，用 `CKeyBox[Encrypt, R, col]` 查表选择密钥字。

**关键修复**：
1. **CRITICAL**：`EncryptLBC` 直接 `TBCHalfBlock(Context.SubKeys64[R])[0]` 未对齐读 32 位。已修复为 `CopyPtr(@Context.SubKeys64[R], @keyHalf[0], 8)`。
2. **SEVERE**：`InitEncryptLBC` 接受奇数 `Rounds`，破坏解密 key schedule 对称性。已修复：`if Odd(effRounds) then inc(effRounds)`。
3. **SEVERE**：`Temp: TDCPTFSubKeys` 未初始化。已修复：入口/出口显式 `FillPtr`。
4. **SEVERE**：`InitEncryptLBC` 通过未对齐 `PDWordArray` 访问 key。已修复为本地 `KeyDWords: array[0..3] of DWORD`。

**BCSalts**：`($55555555, $AAAAAAAA, $33333333, $CCCCCCCC)`。

### 5.4 XXTEA-512（`imp_XXTEA.inc`）

**API**：
```pascal
procedure XXTEAEncrypt(var key: TKey128; var Block: TXXTEABlock);
procedure XXTEADecrypt(var key: TKey128; var Block: TXXTEABlock);
```

**算法**：64 字节块（16 DWORD），n=15，q = 6 + 52/(n+1) = 9。

**MX 函数**：
```pascal
Result := (((Z shr 5) xor (y shl 2)) + ((y shr 3) xor (Z shl 4))) xor ((Sum xor y) + (k^[p and 3 xor E] xor Z));
```

**关键修复**：
- 所有 4 字节读写通过本地 `keyD: array[0..3] of DWORD` 和 `vD: array[0..15] of DWORD`，用 `CopyPtr` 进出。
- 返回前 `FillPtr` 擦除两个本地数组。

### 5.5 RC6（`imp_TRC6.inc`）

**API**：
```pascal
class function TRC6.LRot32(x, c: DWORD): DWORD;
class function TRC6.RRot32(x, c: DWORD): DWORD;
class procedure TRC6.InitKey(buff: Pointer; Size: Integer; var KeyContext: TRC6Key);
class procedure TRC6.Encrypt(var KeyContext: TRC6Key; var Data: TRC6Block);
class procedure TRC6.Decrypt(var KeyContext: TRC6Key; var Data: TRC6Block);
```

**配置**：`cRC6_NumRounds = 20`，密钥调度 `(2*20+4) = 44` DWORD。

**关键修复**：
1. **CRITICAL**：密钥调度循环 `for k := 1 to k` 使用循环变量自身作为上界，FPC -O2 下寄存器提升导致循环只跑一次。已修复为独立计数器 `kk` 和界限 `kCount`。
2. **CRITICAL**：`InitKey` 顶部 `Size := Size div 8`，但调用者传字节数（32）。后续 `xKeyLen := Size div 4` 得到 1 而非 8，丢弃 7/8 密钥材料。已修复为删除除以 8。
3. **CRITICAL**：`Encrypt/Decrypt` 通过 `PDWORD(@Data[0])` 访问字节数组，未对齐。已修复为本地 `w: array[0..3] of DWORD`。
4. `xKeyD: array[0..63] of DWORD` 有 256 字节上限，入参 `copySize` 被钳制。
5. `xKeyD` 和 `w` 返回前 `FillPtr`。

**Encrypt 算法**：
```pascal
w[1] := w[1] + K[0];
w[3] := w[3] + K[1];
for i := 1 to 20 do
  begin
    t := LRot32(w[1] * (2*w[1]+1), 5);
    u := LRot32(w[3] * (2*w[3]+1), 5);
    w[0] := LRot32(w[0] xor t, u) + K[2*i];
    w[2] := LRot32(w[2] xor u, t) + K[2*i+1];
    // 旋转 w
  end;
w[0] := w[0] + K[42];
w[2] := w[2] + K[43];
```

### 5.6 Serpent（`imp_TSerpent.inc`）

**API**：
```pascal
class procedure TSerpent.InitKey(buff: Pointer; Size: Integer; var KeyContext: TSerpentkey);
class procedure TSerpent.Encrypt(var KeyContext: TSerpentkey; var Data: TSerpentBlock);
class procedure TSerpent.Decrypt(var KeyContext: TSerpentkey; var Data: TSerpentBlock);
```

**标准向量**：128-bit 零密钥 / 零明文 → `3620B17AE6A993D09618B8768266BAE9`。

**实现**：
- 32 轮，132 DWORD 子密钥。
- S-box 用 bitslice 实现（`SerpentRND00..RND07` 和 `SerpentInvRND00..InvRND07`，来自 `serpentsboxes.h`）。
- 线性变换 `SerpentLT` / `SerpentLTInv`。
- 块用 little-endian 加载/存储。

**密钥调度**：
- `PHI = $9E3779B9`。
- 先扩展 `rawW[0..139]`：`rawW[i+8] := ROL32(rawW[i] xor rawW[i+3] xor rawW[i+5] xor rawW[i+7] xor PHI xor i, 11)`。
- 对 33 个子密钥组，用 nibble S-box 表 `SerpentSBox` 生成。

### 5.7 MARS（`imp_TMars.inc`）

**API**：
```pascal
class procedure TMars.gen_mask(var x, m: DWORD);
class procedure TMars.InitKey(buff: Pointer; Size: Integer; var KeyContext: TMarskey);
class procedure TMars.Encrypt(var KeyContext: TMarskey; var Data: TMarsBlock);
class procedure TMars.Decrypt(var KeyContext: TMarskey; var Data: TMarsBlock);
```

**关键修复**：
1. **CRITICAL**：`t: array[-7..39] of DWORD` 是 47 元素（188 字节）。原 `FillPtr(@t[0], SizeOf(t), 0)` 从 `t[0]` 开始写 188 字节，越界到 `t[46]`，覆盖相邻栈变量。已修复为 `FillPtr(@t[Low(t)], SizeOf(t), 0)`（即 `@t[-7]`）。
2. **CRITICAL**：`Encrypt/Decrypt` 通过 `PDWORD(@Data[0])` 访问字节数组。已修复为本地 `w: array[0..3] of DWORD`。
3. **CRITICAL**：`siz4 := Size div 4` 对于 <4 字节密钥为 0，后续 `KeyB[i mod siz4]` 除零。已修复：`if siz4 = 0 then siz4 := 1`。
4. **CRITICAL**：最终密钥调度 `KeyContext[i + 3]` 在 i=37 时越界到 `KeyContext[40]`。已修复为 `KeyContext[(i + 3) mod 40]`。
5. 本地 `KeyB`、`t`、`w` 返回前擦除。

**结构**：
- 16 字节块，40 DWORD 轮密钥。
- 前 8 轮 forward mixing，中间 16 轮 core（乘法 + 数据相关旋转），后 8 轮 backward mixing。
- `Mars_SBox[0..511]` 是公开常数表。

### 5.8 Rijndael / AES（`imp_TRijndael.inc` + `intf_TRijndael_Tables.inc`）

**API**：
```pascal
class procedure TRijndael.InitKey(buff: Pointer; Size: Integer; var KeyContext: TRijndaelkey);
class procedure TRijndael.Encrypt(var KeyContext: TRijndaelkey; var Data: TRijndaelBlock); overload;
class procedure TRijndael.Encrypt(var KeyContext: TRijndaelkey; var B1, B2, B3, B4: DWORD); overload;
class procedure TRijndael.Decrypt(var KeyContext: TRijndaelkey; var Data: TRijndaelBlock); overload;
class procedure TRijndael.Decrypt(var KeyContext: TRijndaelkey; var B1, B2, B3, B4: DWORD); overload;
```

**标准向量**（FIPS-197）：
- AES-128：Key=`000102...0F`，Plain=`00112233...EEFF`，Cipher=`69C4E0D86A7B0430D8CDB78070B4C55A`
- AES-192：Cipher=`DDA97CA4864CDFE06EAF70A0EC0D7191`
- AES-256：Cipher=`8EA2B7CA516745BFEAFC49904B496089`

**实现**：
- `T1..T4`：正变换表（每列位置一张）。
- `T5..T8`：逆变换表。
- `S5`：逆 S-box（256 字节）。
- `U1..U4`：InvMixColumns 表。
- `rcon`：30 个轮常数。
- 所有 DWORD 读取用宿主 native 字节序；state 和 round key 用同一路径。

**密钥调度**：
- `Size <= 16`：KC=4, Rounds=10。
- `Size <= 24`：KC=6, Rounds=12。
- 否则：KC=8, Rounds=14。
- `InitKey` 中 `tk: array[0..7, 0..3] of Byte`，用 `PDWORD(@tk[j])^` 做 AddRoundKey。
- 最后 `CopyPtr(@KeyContext.rk, @KeyContext.drk, ...)`，对 `R := 1 to Rounds-1` 做 `InvMixColumn`。

**注意**：`imp_TCipher.inc` 中 `TCipher.Rijndael` 用 `k256: TBytes`（32 字节）作为密钥，调用 `TRijndael.InitKey(@k256[0], 32, d)`，即 AES-256。

### 5.9 Twofish（`imp_TTwofish.inc`）

**API**：
```pascal
class procedure TTwofish.InitKey(buff: PCCByteArray; Size: Integer; var KeyContext: TTwofishKey);
class procedure TTwofish.Encrypt(var KeyContext: TTwofishKey; var Data: TTwofishBlock);
class procedure TTwofish.Decrypt(var KeyContext: TTwofishKey; var Data: TTwofishBlock);
```

**标准向量**：128-bit 零密钥 / 零明文 → `9F589F5CF6122C32B6BFEC2F2AE8C35A`。

**关键修复**：
1. **CRITICAL**：`Cnt := (Size shl 3 + 63) shr 6`。Size < 16 时 Cnt < 2，`SBoxKey[1]` 未初始化，但 `TwofishCalculateSBoxes` 会读 L 的 4..7 字节。已修复：`effSize` 钳制到 `[16, 32]`。
2. **CRITICAL**：`KeyContext.KeyLen` 从原始 Size 计算。已修复为从 `effSize` 计算。
3. **SEVERE**：`SBoxKey`、`KE`、`KO`、`ExpandedKey` 显式 `FillPtr` 清零。
4. `Cnt` 钳制到 4。

**结构**：
- 128/192/256-bit 密钥。
- `ExpandedKey[0..39]`：40 DWORD。
- `SBoxKey[0..3]`：4 DWORD（MDS 变换后的密钥字）。
- `SBox0..3[0..255]`：预计算的 4 个 S-box。
- `P8x8[0..1, 0..255]`：两个 8x8 置换表。
- `MDS[0..3, 0..7]`：MDS 矩阵系数。
- `Arr5B[0..255]`、`ArrEF[0..255]`：GF(2^8) 乘法表。

**`TwofishH(x, L, KeySize)`**：根据 `KeySize > 192` / `> 128` 分支做不同的 S-box 置换。

**`MultiplyMDS(E, O)`**：用 `RSMDSMul`（GF(2^8) 乘 `$14D` 多项式）计算 4x8 MDS 变换。

### 5.10 AES（来自 `Z.AES` 单元）

**API**（在 Z.AES 中定义，`imp_TCipher.inc` 调用）：
```pascal
type
  TAESKey128 = array [0..15] of Byte;
  TAESKey192 = array [0..23] of Byte;
  TAESKey256 = array [0..31] of Byte;
  TAESExpandedKey128 = ...;
  TAESExpandedKey192 = ...;
  TAESExpandedKey256 = ...;
  TAESBuffer = array [0..15] of Byte;

procedure ExpandAESKeyForEncryption(const Key: TAESKey128; var ExpandedKey: TAESExpandedKey128);
procedure ExpandAESKeyForDecryption(const Key: TAESKey128; var ExpandedKey: TAESExpandedKey128);
procedure EncryptAES(const InBuf: TAESBuffer; const Key: TAESExpandedKey128; var OutBuf: TAESBuffer);
procedure DecryptAES(const InBuf: TAESBuffer; const Key: TAESExpandedKey128; var OutBuf: TAESBuffer);
// 192 / 256 同理
```

**契约**：`EncryptAES` / `DecryptAES` 支持 `InBuf` 和 `OutBuf` 是同一缓冲区（原地加密）。

### 5.11 块密码对照表

| 密码 | 块字节 | 密钥 | Rounds | 标准 |
|---|---|---|---|---|
| DES | 8 | 8 字节 | 16 | FIPS 46-3 |
| Triple DES (2-key) | 8 | 16 字节 | 3x16 | NIST SP 800-67 |
| Triple DES (3-key) | 8 | 24 字节 | 3x16 | NIST SP 800-67 |
| Blowfish | 8 | 16 字节 | 16 | Schneier 1993 |
| LBC | 16 | 16 字节 | 4..16（偶数） | Z 框架自定义 |
| LQC | 8 | 16 字节 | 4 | Z 框架自定义 |
| XXTEA-512 | 64 | 16 字节 | 9 | Corrected B-TEA |
| RC6 | 16 | 44 DWORD | 20 | AES finalist |
| Serpent | 16 | 132 DWORD | 32 | AES finalist |
| MARS | 16 | 40 DWORD | 16+8 | AES finalist |
| Rijndael | 16 | 10/12/14 轮 | 10/12/14 | AES submission |
| Twofish | 16 | 40 DWORD | 16 | AES finalist |
| AES-128/192/256 | 16 | 16/24/32 | 10/12/14 | FIPS 197 |

---

## 第 6 章 流密码详解

### 6.1 RNG32（`imp_Misc.inc`）

```pascal
class procedure TRNG.InitEncryptRNG32(key: DWORD; var Context: TRNG32Context);
class procedure TRNG.EncryptRNG32(var Context: TRNG32Context; var Buf; BufSize: Integer);
```

**算法**：
- 用 `TMISC.Random32Byte`（基于 `Ran01`，即 Park-Miller 最小标准生成器 `IA=16807, IQ=127773, IR=2836`）。
- 逐字节 XOR。

### 6.2 RNG64（`imp_Misc.inc`）

```pascal
class procedure TRNG.InitEncryptRNG64(KeyHi, KeyLo: DWORD; var Context: TRNG64Context);
class procedure TRNG.EncryptRNG64(var Context: TRNG64Context; var Buf; BufSize: Integer);
```

**算法**：用 `TMISC.Random64`（双 `Ran01` 混合）。

### 6.3 LSC（`imp_Misc.inc`）

```pascal
class procedure TLSC.InitEncryptLSC(const key; KeySize: Integer; var Context: TLSCContext);
class procedure TLSC.EncryptLSC(var Context: TLSCContext; var Buf; BufSize: Integer);
```

**算法**：
- 初始化：SBox = 0..255 置换；3 轮打乱，用 key 字节 XOR。
- 加密：逐字节生成密钥流，与输入 XOR。

**关键修复**（`imp_TCipher_Tool.inc`）：
- `TCipher_Tool_LSC.Create` 中 `GetKey` 返回 False 或空 key 时，回退到单字节 0 key。
- `key > 255` 时用 `THashMD.GenerateLMDKey` 派 255 字节。

### 6.4 LSC 与 TCipher_Tool_LSC 的关系

`TCipher_Tool_LSC` 是实例包装：
- 构造时从 `TCipherKeyBuffer` 提取动态 key，截断/派生到 ≤255 字节。
- `Encrypt` / `Decrypt` 都用 `TLSC.EncryptLSC`（对称流密码）。

---

## 第 7 章 TMISC 工具类

### 7.1 完整 API

```pascal
TMISC = class(TCore_Object_Intermediate)
public
  class procedure Mix128(var x: T128Bit); static;
  class function Ran0Prim(var Seed: Integer; IA, IQ, IR: Integer): Integer; static;
  class function Random64(var Seed: TInt64): Integer; static;
  class procedure Transform(var OutputBuffer: TTransformOutput; var InBuf: TTransformInput); static;
  class procedure GenerateRandomKey(var key; KeySize: Integer); static;
  class procedure HashELF(var Digest: DWORD; const Buf; BufSize: NativeUInt); static;
  class procedure HashELF64(var Digest: Int64; const Buf; BufSize: NativeUInt); static;
  class procedure HashMix128(var Digest: DWORD; const Buf; BufSize: NativeInt); static;
  class function Ran01(var Seed: Integer): Integer; static;
  class function Ran02(var Seed: Integer): Integer; static;
  class function Ran03(var Seed: Integer): Integer; static;
  class function Random32Byte(var Seed: Integer): Byte; static;
  class function Random64Byte(var Seed: TInt64): Byte; static;
  class function RolX(i, c: DWORD): DWORD; static;
  class procedure ByteBuffHashELF(var Digest: DWORD; const Bytes_: TBytes); static;
  class procedure ByteBuffHashMix128(var Digest: DWORD; const Bytes_: TBytes); static;
  class procedure XorMem(var Mem1; const Mem2; Count: NativeInt); static;
end;
```

### 7.2 `Transform`（MD5 核心）

```pascal
class procedure TMISC.Transform(var OutputBuffer: TTransformOutput; var InBuf: TTransformInput);
```

执行 MD5 的 64 步变换。`OutputBuffer` 是 4 DWORD chaining state，`InBuf` 是 16 DWORD 消息块。

**内部 FF / GG / hh / II** 宏：
```pascal
FF: a := RolX(a + ((b and c) or (not b and d)) + x + AC, s) + b;
GG: a := RolX(a + ((b and d) or (c and not d)) + x + AC, s) + b;
hh: a := RolX(a + (b xor c xor d) + x + AC, s) + b;
II: a := RolX(a + (c xor (b or not d)) + x + AC, s) + b;
```

### 7.3 `Ran0Prim`（Park-Miller）

```pascal
class function TMISC.Ran0Prim(var Seed: Integer; IA, IQ, IR: Integer): Integer;
const IM = 2147483647; MA = 123459876;
begin
  i := Seed xor MA;
  k := i div IQ;
  i := (IA * (i - (k * IQ))) - (IR * k);
  if i < 0 then i := i + IM;
  Result := i xor MA;
  Seed := Result;
end;
```

**三组参数**：
| 函数 | IA | IQ | IR |
|---|---|---|---|
| `Ran01` | 16807 | 127773 | 2836 |
| `Ran02` | 48271 | 44488 | 3399 |
| `Ran03` | 69621 | 30845 | 23902 |

### 7.4 `RolX`

```pascal
class function TMISC.RolX(i, c: DWORD): DWORD;
begin
  Result := (i shl (c and 31)) or (i shr (32 - (c and 31)));
end;
```

**注意**：`c and 31` 若为 0，则 `i shr 32` 在 x86 上是未定义行为（实际为 `i shr 0`），但左移 `i shl 0 = i`，所以结果正确。

### 7.5 `XorMem`

```pascal
class procedure TMISC.XorMem(var Mem1; const Mem2; Count: NativeInt);
```

按 `SizeOf(NativeUInt)` 块 XOR，剩余字节逐字节。**不处理重叠**。

---

## 第 8 章 TCipher 静态门面类

### 8.1 类定义

```pascal
TCipher = class(TCore_Object_Intermediate)
public const
  CAllHash: THashSecuritys = [全部 20 项];
  CHashName: array [THashSecurity] of TCipherSystemString = (...);
  CCipherSecurityName: array [TCipherSecurity] of TCipherSystemString = (...);
  CCipherKeyStyle: array [TCipherSecurity] of TCipherKeyStyle = (...);
public
  class function AllCipher: TCipherSecurityArray;
  class function Random_Select_Cipher(const arry: TCipherSecurityArray): TCipherSecurity;
  class function NameToHashSecurity(n: TCipherSystemString; var hash: THashSecurity): Boolean;
  // ... 哈希、密钥、加密 API
end;
```

### 8.2 哈希 API

```pascal
class function GenerateMD5Hash(sour: Pointer; Size: NativeInt): TMD5Digest;
class function GenerateSHA1Hash(sour: Pointer; Size: NativeInt): TSHA1Digest;
class function GenerateSHA256Hash(sour: Pointer; Size: NativeInt): TSHA256Digest;
class function GenerateSHA512Hash(sour: Pointer; Size: NativeInt): TSHA512Digest;
class function GenerateSHA3_224Hash(sour: Pointer; Size: NativeInt): TSHA3_224_Digest;
class function GenerateSHA3_256Hash(sour: Pointer; Size: NativeInt): TSHA3_256_Digest;
class function GenerateSHA3_384Hash(sour: Pointer; Size: NativeInt): TSHA3_384_Digest;
class function GenerateSHA3_512Hash(sour: Pointer; Size: NativeInt): TSHA3_512_Digest;
class procedure GenerateMDHash(sour: Pointer; Size: NativeInt; OutHash: Pointer; HashSize: NativeInt);
class procedure GenerateHashByte(hs: THashSecurity; sour: Pointer; Size: NativeInt; var output: TBytes);
class function GenerateHashString(hs: THashSecurity; sour: Pointer; Size: NativeInt): TCipherString;
```

**`GenerateHashByte` 契约**：
- `Size <= 0` 或 `sour = nil`：返回空 `output`。
- `Size < 6`：**强制用 MD5**（16 字节），忽略 `hs`。
- 其他：按 `hs` 分发。

**小数据 MD5 fallback 的原因**：某些哈希（如 LMD/Mix128）对极短输入行为不佳。

### 8.3 密钥生成 API

**从字符串**：
```pascal
class procedure GenerateKey64(const s: TCipherString; var output: TCipherKeyBuffer);
class procedure GenerateKey128(const s: TCipherString; var output: TCipherKeyBuffer);
class procedure GenerateKey256(const s: TCipherString; var output: TCipherKeyBuffer);
class procedure Generate3Key64(const s: TCipherString; var output: TCipherKeyBuffer);
class procedure Generate2IntKey(const s: TCipherString; var output: TCipherKeyBuffer);
class procedure GenerateIntKey(const s: TCipherString; var output: TCipherKeyBuffer);
class procedure GenerateBytesKey(const s: TCipherString; KeySize: DWORD; var output: TCipherKeyBuffer);
```

**契约**：空字符串等价于全零密钥（显式 `FillPtr`，不调用 `GenerateLMDKey`，避免越界）。

**从指针**：
```pascal
class procedure GenerateKey64(sour: Pointer; Size: NativeInt; var output: TCipherKeyBuffer);
// ... 同理
```

**契约**：`Size <= 0` 或 `sour = nil` 时全零。

**从类型化密钥**：
```pascal
class procedure GenerateKey(const k: TKey64; var output: TCipherKeyBuffer);
class procedure GenerateKey(const k1, k2, k3: TKey64; var output: TCipherKeyBuffer);
class procedure GenerateKey(const k: TKey128; var output: TCipherKeyBuffer);
class procedure GenerateKey(const k: TKey256; var output: TCipherKeyBuffer);
class procedure GenerateKey(const k1, k2: DWORD; var output: TCipherKeyBuffer);
class procedure GenerateKey(const k: DWORD; var output: TCipherKeyBuffer);
class procedure GenerateKey(const key: PByte; Size: DWORD; var output: TCipherKeyBuffer);
class procedure GenerateKey(cs: TCipherSecurity; buffPtr: Pointer; Size: NativeInt; var output: TCipherKeyBuffer);
class procedure GenerateKey(cs: TCipherSecurity; s: TCipherString; var output: TCipherKeyBuffer);
```

**`GenerateKey(cs, ...)` 分发**：按 `CCipherKeyStyle[cs]` 调用对应的 `GenerateKeyXX`。

### 8.4 密钥提取 API

```pascal
class function GetKeyStyle(const p: PCipherKeyBuffer): TCipherKeyStyle;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var k: TKey64): Boolean;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var k1, k2, k3: TKey64): Boolean;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var k: TKey128): Boolean;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var k: TKey256): Boolean;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var k1, k2: DWORD): Boolean;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var k: DWORD): Boolean;
class function GetKey(const KeyBuffPtr: PCipherKeyBuffer; var key: TBytes): Boolean;
```

**契约**：
- 每个 `GetKey` 都检查 `KeyBuffPtr <> nil`、`Length(KeyBuffPtr^) >= 1`、`GetKeyStyle` 匹配。
- 不匹配返回 `False`，`k` 保持不变。

### 8.5 加密 API

```pascal
class function EncryptBuffer(cs: TCipherSecurity; sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean;
class function EncryptBufferCBC(cs: TCipherSecurity; sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean;
```

**`EncryptBuffer` 分发**：
- `csNone`：`True`，无操作。
- 其他：调用对应的 `DES64/DES128/.../AES256`。

**`EncryptBufferCBC`**：
- 加密时：先 `EncryptBuffer`，再 `BlockCBC`（用 `SystemCBC` 加盐）。
- 解密时：先 `BlockCBC`，再 `EncryptBuffer`。

### 8.6 单密码 API

```pascal
class function DES64(sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean;
class function DES128(...): Boolean;
class function DES192(...): Boolean;
class function Blowfish(...): Boolean;
class function LBC(...): Boolean;
class function LQC(...): Boolean;
class function RNG32(sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer): Boolean;
class function RNG64(...): Boolean;
class function LSC(...): Boolean;
class function XXTea512(...): Boolean;
class function RC6(...): Boolean;
class function Serpent(...): Boolean;
class function Mars(...): Boolean;
class function Rijndael(...): Boolean;
class function TwoFish(...): Boolean;
class function AES128(...): Boolean;
class function AES192(...): Boolean;
class function AES256(...): Boolean;
```

**每个函数的通用结构**：
```pascal
Result := False;
if Size <= 0 then Exit;

if Size >= BlockSize then
  begin
    if not GetKey(KeyBuff, k) then Exit;
    InitContext(k, ctx, Encrypt);
    p := 0;
    repeat
      EncryptBlock(ctx, PBlock(NativeUInt(sour) + p)^);
      p := p + BlockSize;
    until p + BlockSize > Size;
  end
else
  p := 0;

if (ProcessTail) and (Size - p > 0) then
  EncryptTail(Pointer(NativeUInt(sour) + p), Size - p);

Result := True;
```

**`EncryptTail`**：
```pascal
class procedure TCipher.EncryptTail(TailPtr: Pointer; TailSize: NativeInt);
begin
  if TailSize <= 0 then Exit;
  BlockCBC(TailPtr, TailSize, @SystemCBC[0], Length(SystemCBC));
end;
```

**`BlockCBC`**：
- `boxSiz >= Size`：`XorMem` 一次。
- 否则：按 `boxSiz` 分块 XOR，最后递归处理尾部。

### 8.7 Hash 字符串辅助

```pascal
class function BuffToString(buff: Pointer; Size: NativeInt): TCipherString;
class function StringToBuff(const Hex: TCipherString; var Buf; BufSize: Cardinal): Boolean;
class function BufferToHex(const Buf; BufSize: Cardinal): TCipherString;
class function HexToBuffer(const Hex: TCipherString; var Buf; BufSize: Cardinal): Boolean;

class procedure HashToString(hash: Pointer; Size: NativeInt; var output: TCipherString); overload;
class procedure HashToString(hash: TSHA3_224_Digest; var output: TCipherString); overload;
// ... 14 个重载
class procedure HashToString(hash: TBytes; var output: TCipherSystemString); overload;
```

**契约**：
- `HashToString` 空输入时 `output.Len := 0`。
- 十六进制小写。

### 8.8 CompareHash / CompareKey

```pascal
class function CompareHash(h1, h2: TSHA3_224_Digest): Boolean; overload;
// ... 8 个类型化重载
class function CompareHash(h1, h2: Pointer; Size: NativeInt): Boolean; overload;
class function CompareHash(h1, h2: TBytes): Boolean; overload;
class function CompareKey(k1, k2: TCipherKeyBuffer): Boolean;
```

**契约**：
- `Size <= 0` 时返回 `True`（两个空视为相等）。
- `TBytes` 版本长度不等返回 `False`。

---

## 第 9 章 TCipher_Tool_Base 与实例类

### 9.1 TCipher_Tool_Base

```pascal
TCipher_Tool_Base = class(TCore_Object)
protected
  FCipherSecurity: TCipherSecurity;
  FLastGenerateKey: TCipherKeyBuffer;
  FLevel: Integer;
  FProcessTail: Boolean;
  FCBC: Boolean;
public
  property CipherSecurity: TCipherSecurity read FCipherSecurity;
  property LastGenerateKey: TCipherKeyBuffer read FLastGenerateKey;
  property Level: Integer read FLevel write FLevel;
  property ProcessTail: Boolean read FProcessTail write FProcessTail;
  property CBC: Boolean read FCBC write FCBC;
  constructor Create(KeyBuffer_: TCipherKeyBuffer); virtual;
  destructor Destroy; override;
  procedure Encrypt(sour: Pointer; Size: NativeInt); virtual;
  procedure Decrypt(sour: Pointer; Size: NativeInt); virtual;
  procedure Process(sour: Pointer; Size: NativeInt; Level_: Integer; Encrypt_, ProcessTail_, CBC_: Boolean);
  function Text_Encrypt(Data_: U_String): U_String;
  function Text_Decrypt(Data_: U_String): U_String;
  procedure Test; virtual;
end;
```

**契约**：
- `Create` 默认 `FLevel := 1`，`FProcessTail := True`，`FCBC := False`。
- `Destroy` 前 `FillPtr` 擦除 `FLastGenerateKey`。
- `Process` 中 `Level_ < 1` 钳制为 1。
- `Test` 保存/恢复 `FProcessTail` / `FLevel`。
- `Text_Encrypt` / `Text_Decrypt` 用 Base64 包装。

### 9.2 具体子类

| 类 | 密码 | 块字节 | 密钥 |
|---|---|---|---|
| `TCipher_Tool_DES64` | DES | 8 | `TKey64` |
| `TCipher_Tool_DES128` | 3DES 2-key | 8 | `TKey128` |
| `TCipher_Tool_DES192` | 3DES 3-key | 8 | 3x `TKey64` |
| `TCipher_Tool_BlowFish` | Blowfish | 8 | `TKey128` |
| `TCipher_Tool_LBC` | LBC | 16 | `TKey128` |
| `TCipher_Tool_LQC` | LQC | 8 | `TKey128` |
| `TCipher_Tool_RNG32` | RNG32 | 1 | `DWORD` |
| `TCipher_Tool_RNG64` | RNG64 | 1 | 2x `DWORD` |
| `TCipher_Tool_LSC` | LSC | 1 | 动态 |
| `TCipher_Tool_XXTea512` | XXTEA-512 | 64 | `TKey128` |
| `TCipher_Tool_RC6` | RC6 | 16 | 44 DWORD |
| `TCipher_Tool_Serpent` | Serpent | 16 | 132 DWORD |
| `TCipher_Tool_Mars` | MARS | 16 | 40 DWORD |
| `TCipher_Tool_Rijndael` | Rijndael | 16 | 256-bit |
| `TCipher_Tool_TwoFish` | Twofish | 16 | 256-bit |
| `TCipher_Tool_AES128` | AES-128 | 16 | 128-bit |
| `TCipher_Tool_AES192` | AES-192 | 16 | 192-bit |
| `TCipher_Tool_AES256` | AES-256 | 16 | 256-bit |

**关键修复**：所有构造函数都用 `FillPtr` 预置零本地 key，检查 `GetKey` 结果，避免 key style 不匹配时读取未初始化栈。

### 9.3 工厂函数

```pascal
function CreateCipherClass(cs: TCipherSecurity; KeyBuffer_: TCipherKeyBuffer): TCipher_Tool_Base;
function CreateCipherClassFromPassword(cs: TCipherSecurity; password_: TCipherString): TCipher_Tool_Base;
function CreateCipherClassFromBuffer(cs: TCipherSecurity; key: TCipherKeyBuffer): TCipher_Tool_Base; overload;
function CreateCipherClassFromBuffer(cs: TCipherSecurity; buffPtr: Pointer; Size: NativeInt): TCipher_Tool_Base; overload;
```

**契约**：
- `CreateCipherClass` 按 `cs` 分发；`csNone` 返回 `TCipher_Tool_Base`。
- `CreateCipherClassFromPassword` 先 `TCipher.GenerateKey(cs, password_, k)`，再 `CreateCipherClass`。
- `CreateCipherClassFromBuffer` 空 key 时用 `TCipher.GenerateKey(cs, '', k)` 派生空密码 key。
- 工厂函数返回的对象 `FCipherSecurity` 被设为 `cs`。

### 9.4 使用范式

```pascal
var
  c: TCipher_Tool_Base;
  buff: TBytes;
begin
  c := CreateCipherClassFromPassword(csAES256, 'my password');
  try
    c.ProcessTail := True;
    c.CBC := False;
    c.Level := 1;

    buff := LoadFile('plain.bin');
    c.Encrypt(@buff[0], Length(buff));
    SaveFile('cipher.bin', buff);

    c.Decrypt(@buff[0], Length(buff));
    // buff 恢复为明文
  finally
    disposeObject(c);
  end;
end;
```

---

## 第 10 章 TParallelCipher 并行加密

### 10.1 类定义

```pascal
{$IFDEF Parallel}
TParallelCipherFunc = procedure(Job, buff, key: Pointer; Size: NativeInt) of object;

PParallelCipherJobData = ^TParallelCipherJobData;
TParallelCipherJobData = record
  cipherFunc: TParallelCipherFunc;
  KeyBuffer: Pointer;
  OriginBuffer: Pointer;
  L: NativeInt;              // block size
  TotalBlock: NativeInt;
  CompletedBlock: Int64;
  Encrypt: Boolean;
end;

TParallelCipher = class(TCore_Object_Intermediate)
public
  BlockDepth: Integer;
  constructor Create;
  destructor Destroy; override;
  function DES64(sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean;
  // ... 全部 18 个密码
  procedure BlockCBC(sour: Pointer; Size: NativeInt; boxBuff: Pointer; boxSiz: NativeInt);
  function EncryptBuffer(cs: TCipherSecurity; sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean;
  function EncryptBufferCBC(cs: TCipherSecurity; sour: Pointer; Size: NativeInt; KeyBuff: PCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean;
end;
{$ENDIF}
```

### 10.2 关键修复

1. **CRITICAL**：每个方法的 tail 计算 `tailSiz := Size mod JobData.L`，但 `JobData.L` 只在 `Size >= BlockSize` 分支赋值。当 `0 < Size < BlockSize` 时 `JobData.L` 是未初始化栈值（可能为 0），除零异常。已修复：用本地 `BlockSize` 常量，`tailSiz := Size mod BlockSize`。
2. **SEVERE**：`JobData^.CompletedBlock` 多线程并发 `inc` 丢更新。已修复：用 `AtomInc`。
3. **SEVERE**：`ParallelCipher_C` 可能被调用 `ToIndex <= FromIndex`，产生 `newBuffSiz <= 0`。已修复：`blockCount <= 0` 时直接 Exit。
4. `BlockCBC_Parallel` 同样防除零。
5. `RunParallel` 增加 `Total <= 0` 早退，`stepW <= 0` 早退。

### 10.3 全局 Sequential 加密函数

```pascal
procedure InitSysCBCAndDefaultKey(rand: Int64);

function SequEncryptWithDirect(const cs: TCipherSecurity; sour: Pointer; Size: NativeInt; const key: TCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean; overload;
function SequEncryptWithDirect(const ca: TCipherSecurityArray; sour: Pointer; Size: NativeInt; const key: TCipherKeyBuffer; Encrypt, ProcessTail: Boolean): Boolean; overload;

{$IFDEF Parallel}
function SequEncryptWithParallel(const cs: TCipherSecurity; ...): Boolean; overload;
function SequEncryptWithParallel(const ca: TCipherSecurityArray; ...): Boolean; overload;
{$ENDIF}

function SequEncrypt(const ca: TCipherSecurityArray; ...): Boolean; overload;
function SequEncrypt(const cs: TCipherSecurity; ...): Boolean; overload;

function SequEncryptCBCWithDirect(const cs: TCipherSecurity; ...): Boolean; overload;
function SequEncryptCBCWithDirect(const ca: TCipherSecurityArray; ...): Boolean; overload;
{$IFDEF Parallel}
function SequEncryptCBCWithParallel(...): Boolean; overload;
{$ENDIF}
function SequEncryptCBC(const ca: TCipherSecurityArray; ...): Boolean; overload;
function SequEncryptCBC(const cs: TCipherSecurity; ...): Boolean; overload;
```

**`SequEncrypt` 分发**：
- `Size >= ParallelTriggerCondition`（默认 1024）且 `{$IFDEF Parallel}`：走 `SequEncryptWithParallel`。
- 否则：走 `SequEncryptWithDirect`。

**链式加密**：
- 加密：`ca[0], ca[1], ..., ca[N-1]`。
- 解密：`ca[N-1], ..., ca[0]`（反向）。

### 10.4 CBC 模式

`SequEncryptCBC` 在 `SequEncrypt` 基础上额外做 `BlockCBC`：
- 加密：先 `EncryptBuffer`，再 `BlockCBC`。
- 解密：先 `BlockCBC`，再 `EncryptBuffer`。

`SystemCBC` 是 64 KB 全局加盐流。

---

## 第 11 章 密码学辅助函数

### 11.1 序列哈希

```pascal
function GenerateSequHash(hssArry: THashSecuritys; sour: Pointer; Size: NativeInt): TCipherString; overload;
procedure GenerateSequHash(hssArry: THashSecuritys; sour: Pointer; Size: NativeInt; output: TListPascalString); overload;
procedure GenerateSequHash(hssArry: THashSecuritys; sour: Pointer; Size: NativeInt; output: TCore_Stream); overload;

function CompareSequHash(HashVL: THashStringList; sour: Pointer; Size: NativeInt): Boolean; overload;
function CompareSequHash(hashData: TCipherString; sour: Pointer; Size: NativeInt): Boolean; overload;
function CompareSequHash(hashData: TListPascalString; sour: Pointer; Size: NativeInt): Boolean; overload;
function CompareSequHash(hashData: TCore_Stream; sour: Pointer; Size: NativeInt): Boolean; overload;
```

**格式**：每个哈希一行，形如 `HashName=(hexdigest)`。

### 11.2 内存指纹

```pascal
function GenerateMemoryHash(hssArry: THashSecuritys; sour: Pointer; Size: NativeInt): TCipherString;
function CompareMemoryHash(sour: Pointer; Size: NativeInt; const hashBuff: TCipherString): Boolean;
```

**格式**：Base64 编码的 `GenerateSequHash` 结果，外层包 `( )`。

### 11.3 密码哈希（无加密）

```pascal
function GeneratePasswordHash(hssArry: THashSecuritys; const passwd: TCipherString): TCipherString;
function ComparePasswordHash(const passwd, hashBuff: TCipherString): Boolean;
```

**契约**：
- 空密码时 `GenerateSequHash(hssArry, nil, 0, m64)`。
- 格式 `(base64)`。

### 11.4 密码加密

```pascal
function GeneratePassword(const ca: TCipherSecurityArray; const passwd: TCipherString): TCipherString; overload;
function ComparePassword(const ca: TCipherSecurityArray; const passwd, passwdDataSource: TCipherString): Boolean; overload;
function GeneratePassword(const cs: TCipherSecurity; const passwd: TCipherString): TCipherString; overload;
function ComparePassword(const cs: TCipherSecurity; const passwd, passwdDataSource: TCipherString): Boolean; overload;
```

**契约**：
- 空密码返回 `'()'`。
- 用 `SequEncryptCBC` 加密密码字节，Base64 编码，外层包 `( )`。
- `ComparePassword` 解码后 `SequEncryptCBC` 解密，与 `passwd.Bytes` 比较。

### 11.5 量子抗性密码

```pascal
function GenerateQuantumCryptographyPassword(const passwd: TCipherString): TCipherString;
function CompareQuantumCryptographyPassword(const passwd, passwdDataSource: TCipherString): Boolean;
```

**算法**：
- `SHAKE256(@cryptBuff[0], pBuff, nBuff, 512)` 生成 512-bit 派生密码。
- Base64 编码，外层包 `( )`。
- 空密码用 dummy 指针。

**关键修复**：
- 空输入 `@buff[0]` 越界。已修复用 `dummy: array[0..0] of Byte`。

### 11.6 量子流加密

```pascal
procedure QuantumEncrypt(input, output: TCore_Stream; SecurityLevel: Integer; key: TCipherKeyBuffer);
function QuantumDecrypt(input, output: TCore_Stream; key: TCipherKeyBuffer): Boolean;
```

**头部结构**：
```pascal
TQuantumEncryptHead = packed record
  CipherSecurity: Byte;    // csRijndael
  Level: Word;
  Size: Int64;
  hash: TSHA3_512_Digest;  // 2x SHA3-512 of plaintext
end;
```

**流程**：
1. 读入整个 `input` 到 `m64`。
2. 2x SHA3-512 计算明文哈希，存头部。
3. `Level` 轮 Rijndael-CBC 加密。
4. 写头部 + 密文。

**解密**：
1. 读头部。
2. 校验 `Size >= 0`、`CipherSecurity <= High(TCipherSecurity)`、`cs = csRijndael`。
3. 读密文。
4. `Level` 轮 Rijndael-CBC 解密。
5. 2x SHA3-512 重算哈希，与头部比较。
6. 匹配则写明文到 `output`。

**关键修复**：
- nil 流保护。
- 空 key 保护。
- 负 `SecurityLevel` 钳制为 0。
- `CipherSecurity` 字节范围校验。
- 空 payload 用 dummy 指针。

---

## 第 12 章 自测试框架

### 12.1 入口

```pascal
procedure TestCoreCipher;
```

### 12.2 覆盖范围

| 段 | 内容 |
|---|---|
| A.1 | 哈希标准向量（RFC 1321 / FIPS 180-4 / FIPS 202） |
| A.2 | 块密码标准向量（FIPS 46-3 / FIPS 197 / 参考实现） |
| A.3 | 增量哈希 API（Init/Update/Finalize） |
| A.4 | 低级密码类直测 |
| B | 全部 `THashSecurity` 输出长度检查 |
| C | 全部 `TCipherSecurity` x 多尺寸 round-trip |
| D | 密码 / 密码哈希 / 量子抗性密码 |
| E | 序列哈希 / 序列加密 / 内存指纹 |
| F | 量子流加密/解密 |
| G | 实例类 API（`CreateCipherClass` 和工厂） |
| H | 流哈希一致性（stream vs pointer） |
| I | 并行密码 API（仅 `{$DEFINE Parallel}`） |
| J | 性能摘要（1 MB 每密码/哈希） |
| K | Hex / buffer / `HashToString` 辅助 |
| L | 密钥生成/提取（每个重载） |
| M | 应用级 `TCipher_Base` 方法覆盖 |
| N | 边界和边缘用例 |
| O | 标准合规矩阵 |
| P | 报告头/尾 |

### 12.3 输出格式

```
================================================================================
                     Z.CIPHER COMPREHENSIVE TEST REPORT
================================================================================
  Compiler : FPC 3.2.0 64 bit
  Platform : 64-bit
  Date     : 2024-01-01 12:00:00
  Scope    : TCipher / TCipher_Base / all THashSecurity / all
             TCipherSecurity / Quantum / Sequence / Parallel
================================================================================

--- [A.1] Hash standard vectors ---
[PASS] MD5("") = d41d8cd98f00b204e9800998ecf8427e
[PASS] MD5("a") = 0cc175b9c0f1b6a831c399e269772661
...
================================================================================
                                 SUMMARY
================================================================================
  Total tests   : 342
  Passed        : 342
  Failed        : 0
  Overall       : PASS
================================================================================
```

### 12.4 自测试的 4 个内部辅助

- `_CT_Log(S)`：`DoStatus(S)`。
- `_CT_HexToBytes(H)`：十六进制字符串 → `TBytes`。
- `_CT_BytesToHex(B)`：`TBytes` → 十六进制字符串。
- `_CT_AStr(S)`：`AnsiString` → `TBytes`。
- `_CT_Ptr(Data)`：`TBytes` → `Pointer`（空时用 `_CT_Dummy`）。
- `_CT_Pass` / `_CT_Fail`：计数并输出。
- `_CT_CompareHex` / `_CT_CompareHexFixed`：比较十六进制。

---

## 第 13 章 已知修复与 FPC -O2 兼容性

### 13.1 修复汇总表

| 文件 | 严重性 | 问题 | 修复 |
|---|---|---|---|
| `imp_THashMD5.inc` | CRITICAL | `GenerateMD5Key` 不写回 key | `CopyPtr(@d, @key, 16)` |
| `imp_THashMD5.inc` | SEVERE | 空 `Bytes_` 越界 | `Length = 0` 早退 |
| `imp_THashMD5.inc` | SEVERE | `UpdateMD5` 进位检测错误 | RFC 1321 模式 |
| `imp_TSHA1.inc` | CRITICAL | `SHA1Hash` 从 64B 读 320B | `CopyPtr(@sdBuf[0], @w[0], 64)` |
| `imp_TSHA256.inc` | CRITICAL | `ShortInt` 循环计数器 | `Integer` |
| `imp_TSHA256.inc` | CRITICAL | `PDWORD(@Digest[0])` 未对齐 | 本地 `State` 中转 |
| `imp_TSHA512.inc` | CRITICAL | `PUInt64(@Digest[0])` 未对齐 | 本地 `State` 中转 |
| `imp_TSHA3.inc` | CRITICAL | 填充长度少 1 字节 | `BlockLen - BufSize - 2` |
| `imp_TSHA3.inc` | CRITICAL | SHA3-224 越界写 4 字节 | `Min(8, HashLength - i)` |
| `imp_TSHA3.inc` | CRITICAL | SHAKE chunk 长度回绕 | `Min(Remaining, BlockLen)` |
| `imp_TSHA3.inc` | SEVERE | 8 字节 lane 未对齐 | 本地 `UInt64` + `CopyPtr` |
| `imp_TLBC.inc` | CRITICAL | SubKeys64 未对齐 32 位读 | 本地 `keyHalf` + `CopyPtr` |
| `imp_TLBC.inc` | SEVERE | 奇数 Rounds 破坏对称 | 向上取偶 |
| `imp_TLBC.inc` | SEVERE | `Temp` 未初始化 | 入口/出口 `FillPtr` |
| `imp_TMars.inc` | CRITICAL | `FillPtr(@t[0], 188, 0)` 越界 7 DWORD | `FillPtr(@t[Low(t)], 188, 0)` |
| `imp_TMars.inc` | CRITICAL | `PDWORD(@Data[0])` 未对齐 | 本地 `w` |
| `imp_TMars.inc` | CRITICAL | `siz4 = 0` 除零 | `if siz4 = 0 then siz4 := 1` |
| `imp_TMars.inc` | CRITICAL | `KeyContext[i+3]` 越界 | `KeyContext[(i+3) mod 40]` |
| `imp_TRC6.inc` | CRITICAL | `for k := 1 to k` 只跑一次 | 独立 `kk` / `kCount` |
| `imp_TRC6.inc` | CRITICAL | `Size := Size div 8` 丢弃密钥 | 删除除以 8 |
| `imp_TRC6.inc` | CRITICAL | `PDWORD(@Data[0])` 未对齐 | 本地 `w` |
| `imp_TTwofish.inc` | CRITICAL | Size < 16 时 `SBoxKey[1]` 未初始化 | 钳制 `effSize` 到 `[16, 32]` |
| `imp_TTwofish.inc` | CRITICAL | `KeyLen` 从原始 Size 计算 | 从 `effSize` 计算 |
| `imp_XXTEA.inc` | CRITICAL | `PDWordArray(@key[0])` 未对齐 | 本地 `keyD` / `vD` |
| `imp_TParallelCipher.inc` | CRITICAL | tail 计算 `Size mod JobData.L` 除零 | `Size mod BlockSize` |
| `imp_TParallelCipher.inc` | SEVERE | `CompletedBlock` 并发 `inc` | `AtomInc` |
| `imp_TParallelCipher.inc` | SEVERE | 空范围 `newBuffSiz <= 0` | `blockCount <= 0` 早退 |
| `imp_TCipher_Tool.inc` | CRITICAL | 构造函数忽略 `GetKey` 结果 | `FillPtr` + 检查 |
| `imp_TCipher_Tool.inc` | CRITICAL | `Test` 中 `m64.Size = 999` 不整除 4 | `1000` |
| `imp_TCipher_Tool.inc` | CRITICAL | `CreateCipherClassFromBuffer` 空 key 越界 | 长度检查 |
| `imp_TCipher_Tool.inc` | SEVERE | `Process` 未钳制 `Level_` | `if Level_ < 1 then FLevel := 1` |
| `imp_QuantumCryptography.inc` | SEVERE | 空输入 `@buff[0]` 越界 | dummy 指针 |
| `imp_QuantumCryptography.inc` | SEVERE | nil 流 / 空 key / 负 Level | 显式检查 |
| `imp_TCipher.inc` | SEVERE | `Random_Select_Cipher` 空数组 | 返回 `csNone` |
| `imp_TCipher.inc` | SEVERE | `HashToString` 空 TBytes | 早退 |
| `imp_TCipher.inc` | SEVERE | `GenerateKeyXX` 空字符串 | `FillPtr` 全零 |
| `imp_TDES.inc` | SEVERE | `Context.TransformedKey` 未对齐 | 本地 `localKey` |

### 13.2 FPC -O2 通用规则

1. **禁止** `PDWORD(@byteArray[0])`、`PUInt64(@byteArray[0])`、`PDWordArray(@byteArray[0])`。
2. **必须**通过本地对齐数组（`array of DWORD` / `array of UInt64`）+ `CopyPtr` 中转。
3. **循环计数器**用 `Integer`，不用 `ShortInt` / `Word`。
4. **循环上界**用独立变量，不用循环变量自身。
5. **本地栈数组**入口处 `FillPtr` 清零，避免 -O2 下寄存器/栈复用。
6. **敏感数据**返回前 `FillPtr` 擦除。

---

## 第 14 章 常见错误对照表

| 错误 | 后果 | 修正 |
|---|---|---|
| 用 `TCipher.GenerateHashByte(hsSHA3_256, ...)` 处理 <6 字节 | 得到 MD5 结果 | 数据长度 <6 时预期为 MD5 |
| `TCipherKeyBuffer` 长度与 `GetKeyStyle` 不匹配 | `GetKey` 返回 False | 用工厂函数生成 |
| 直接 `PDWORD(@TKey128[0])` 访问密钥 | FPC -O2 下错误结果 / ARM 崩溃 | 用 `CopyPtr` 到本地 `DWORD` 数组 |
| 忘记 `DisposeObject(c)` | 内存泄漏 | 用 `try...finally` |
| `TCipher_Tool_Base.CBC := True` 后忘记解密也用 True | 解密失败 | 加解密 CBC 标志必须一致 |
| `QuantumEncrypt` 后错误 key 调用 `QuantumDecrypt` | 返回 False（头部哈希校验失败） | 检查 key 一致性 |
| `GeneratePassword` 空密码 | 返回 `'()'` | 显式处理空字符串 |
| `TestCoreCipher` 在无 `DoStatus` 的环境 | 运行时异常 | 确保 `Z.Status` 已加载 |
| `TParallelCipher.EncryptBuffer` 未设 `BlockDepth` | 默认 `DefaultParallelDepth`（CPU*2） | 按需设置 |
| `SequEncrypt` 数据 < 1024 字节 | 走串行路径 | 正常行为 |
| 用 `GenerateHashString(hsNone, ...)` | 返回空字符串 | 无意义 |
| `CompareHash(h1, h2, 0)` | 返回 True | 空视为相等 |
| `GetKeyStyle` 对 nil 指针 | 崩溃 | 调用者需保证非 nil |
| 自定义 `SequEncryptCBC` 链式加密后忘记反向解密 | 解密失败 | 解密需反向遍历 cipher 数组 |
| `TLBC.InitEncryptLBC` 传奇数 Rounds | 自动向上取偶 | 传入偶数 |
| `TMars.InitKey` 传 <4 字节 key | 内部 `siz4 = 1`，不会除零 | 可用但密钥空间小 |
| `TRC6.InitKey` 传 >256 字节 key | 截断到 256 字节 | 无警告 |
| `TTwofish.InitKey` 传 <16 或 >32 字节 key | 自动钳制到 [16,32] | 短 key 零填充 |
| `TCipher.GenerateKey(csRijndael, '', k)` | 派生全零密钥 | 确定性但不安全 |
| `QuantumEncrypt` 的 `input.Position` 非 0 | 从当前位置读取 | 调用前 `input.Position := 0` |

---

## 第 15 章 维护指南

### 15.1 修改规则

1. **保持跨编译器**：Delphi / FPC 均能编译。注意 `PDWORD` 在 FPC 下是 `^DWORD`，Delphi 下同样。
2. **对齐安全第一**：任何 4/8 字节访问前，先 `CopyPtr` 到本地 `DWORD` / `UInt64` 数组。
3. **零初始化**：本地栈数组入口 `FillPtr`，出口 `FillPtr`。
4. **异常吞噬**：`DisposeObject` 内部 `try...except`，不要改成抛出。
5. **敏感数据擦除**：密钥、明文、中间状态返回前 `FillPtr`。
6. **新增算法**：遵循 `imp_TXXX.inc` 模式：`InitKey` / `Encrypt` / `Decrypt` 三个 class 方法，块数据通过本地 DWORD 数组中转。
7. **新增哈希**：遵循 `imp_TSHAXXX.inc` 模式：`Init` / `Update` / `Finalize` + 一次性 `HashXXX`。
8. **测试**：在 `imp_test.inc` 中加入标准向量。

### 15.2 性能调优

1. **小数据**：`SequEncrypt` 自动降级串行（< 1024 字节）。
2. **大数据**：`{$IFDEF Parallel}` 时用 `TParallelCipher`，`BlockDepth := Get_Parallel_Granularity`。
3. **哈希**：`GenerateHashByte` 对小数据用 MD5 fallback，可避免 LMD 的慢速。
4. **流密码**：LSC/RNG32/RNG64 只适合短数据；长数据用块密码 + CBC。
5. **AES 硬件加速**：`Z.AES` 单元可能利用 AES-NI，具体取决于编译配置。

### 15.3 调试技巧

- 运行 `TestCoreCipher` 检查标准向量。
- 用 `TCipher.State()`（若有）查看统计。
- `TParallelCipher.BlockDepth := 1` 强制串行以排除并行问题。
- 检查 `TCipher.GenerateHashByte` 的输出长度是否匹配 `CHashName`。

### 15.4 安全考量

1. **默认 `SystemCBC`** 是固定种子 `$F0F0F0F0F0F0F00F0F` 生成的，**不是密钥**，只用于 CBC 加盐。安全性依赖密码。
2. **`GeneratePassword`** 用 `SequEncryptCBC` 加密密码本身，不是标准的 password hashing。生产环境建议用 `GeneratePasswordHash` + 慢哈希。
3. **`GenerateQuantumCryptographyPassword`** 用 SHAKE256 生成 512-bit 派生密码，比普通哈希更安全。
4. **`QuantumEncrypt`** 提供认证加密（2x SHA3-512 哈希校验），是推荐的流加密方案。
5. **DES / 3DES / RC6 / MARS / Serpent** 已过时或非标准，新项目优先 AES-256 + CBC + 认证。
6. **`TMISC.Random64`** 是 Park-Miller 生成器，**不是密码学安全**。仅用于 `GenerateRandomKey` 的非安全场景。

---

## 第 16 章 不确定清单

1. **`SystemCBC` 的具体内容**：依赖 `TMISC.Random64` 和种子 `$F0F0F0F0F0F0F00F0F`，未做进一步分析。
2. **`Z.AES` 的 AES-NI 支持**：取决于编译配置，本文档未展开。
3. **`Z.MD5` 的 FastMD5 实现细节**：`{$IFDEF FastMD5}` 时 `GenerateMD5Hash` 调用 `FastMD5(sour, Size)`，具体优化未分析。
4. **`TCipher.GenerateHashByte` 的 `Size < 6` fallback**：源码强制用 MD5，可能是历史遗留。是否有意为之不确定。
5. **`TParallelCipher` 的并行度选择**：`DefaultParallelDepth := Get_Parallel_Granularity`，具体值取决于 Z.Core 配置。
6. **`QuantumEncrypt` 的 `Level` 上限**：`Word` 类型，理论最大 65535，实际建议 1-8。
7. **`TCipher_Tool_Base.Test` 的 `DoStatus` 依赖**：需要 `Z.Status` 已初始化。
8. **`TRijndael.InitKey` 对 `Size < 16` 的行为**：按 `KC=4, Rounds=10` 处理，但 `tk` 未满 16 字节时的行为未明确。
9. **`TTwofish.InitKey` 对 `Size = 0` 的行为**：`effSize = 16`，全零 key。
10. **`TCipher.Rijndael` 是否真的执行 AES-256**：`imp_TCipher.inc` 中 `TRijndael.InitKey(@k256[0], 32, d)`，按 `Size=32` 走 `KC=8, Rounds=14`，是 AES-256。
11. **`TMISC.RolX(i, 0)` 的行为**：`i shr 32` 在 x86 上实际是 `i shr 0`，结果正确，但严格 UB。
12. **`imp_TCipher.inc` 的 `GenerateKey(cs, s)` 用 128 字节 MD 哈希**：为什么是 128 而不是直接派生？可能是历史原因。

---

## 第 17 章 自我检查问答

### A. 架构与设计（1-10）

1. Z.Cipher 的设计哲学有哪 6 条？
   **答**：跨编译器、无 Move/FillChar、对齐安全、归零敏感数据、静态门面 + 实例类、多模式支持。

2. `TCipherKeyBuffer` 的第一个字节是什么？
   **答**：`TCipherKeyStyle` 枚举值。

3. `ckyDynamicKey` 的布局？
   **答**：`[style(1)][keySize(4)][key(N)]`。

4. `TCipher.AllCipher` 返回多少个元素？
   **答**：19 个（含 `csNone`）。

5. `TCipher.CAllHash` 包含哪些？
   **答**：全部 20 个 `THashSecurity`。

6. `csRijndael` 的密钥风格？
   **答**：`ckyDynamicKey`。

7. `csDES192` 的密钥风格？
   **答**：`cks3Key64`。

8. `csLQC` 的块大小？
   **答**：8 字节。

9. `csXXTea512` 的块大小？
   **答**：64 字节。

10. `DefaultParallelDepth` 默认值？
    **答**：`Get_Parallel_Granularity`（来自 Z.Core，通常是 CPU*2）。

### B. 哈希（11-25）

11. `TCipher.GenerateMD5Hash` 的别名是什么？
    **答**：`FastMD5` 开启时调用 `FastMD5`，否则 `THashMD5.HashMD5`。

12. SHA-1 标准向量 `SHA1("abc")`？
    **答**：`a9993e364706816aba3e25717850c26c9cd0d89d`。

13. SHA-256 标准向量 `SHA256("abc")`？
    **答**：`ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad`。

14. SHA3-256 标准向量 `SHA3-256("")`？
    **答**：`a7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a`。

15. `TCipher.GenerateHashByte` 对 <6 字节输入做什么？
    **答**：强制用 MD5（16 字节），忽略 `hs`。

16. LMD 的 DigestSize 常用值？
    **答**：16/32/64/128/256。

17. `hsELF` 输出多少字节？
    **答**：4 字节。

18. `hsCRC16` 输出多少字节？
    **答**：2 字节。

19. `hsSHA3_224` 输出多少字节？
    **答**：28 字节。

20. `THashMD.GenerateLMDKey` 空输入时？
    **答**：在 `TCipher.GenerateKeyXX` 中显式 `FillPtr` 全零，不调用 `GenerateLMDKey`。

21. SHA-1 增量 API 三步？
    **答**：`InitSHA1` / `UpdateSHA1` / `FinalizeSHA1`。

22. `TMISC.Transform` 的用途？
    **答**：MD5 的 64 步变换。

23. `TMISC.HashELF` 的算法？
    **答**：`Digest := (Digest shl 4) + byte`；`x := Digest and $F0000000`；`if x <> 0 then Digest := Digest xor (x shr 24)`；`Digest := Digest and (not x)`。

24. `TMISC.Ran01` 的参数？
    **答**：`IA=16807, IQ=127773, IR=2836`。

25. `TMISC.RolX(i, c)` 的 c 如何处理？
    **答**：`c and 31`。

### C. 块密码（26-45）

26. DES 标准向量 Key/Plain/Cipher？
    **答**：Key=`133457799BBCDFF1`，Plain=`0123456789ABCDEF`，Cipher=`85E813540F0AB405`。

27. Blowfish 128-bit 零密钥/零明文？
    **答**：`4EF997456198DD78`。

28. Serpent 128-bit 零密钥/零明文？
    **答**：`3620B17AE6A993D09618B8768266BAE9`。

29. Twofish 128-bit 零密钥/零明文？
    **答**：`9F589F5CF6122C32B6BFEC2F2AE8C35A`。

30. AES-128 FIPS-197 C.1 的输出？
    **答**：`69C4E0D86A7B0430D8CDB78070B4C55A`。

31. AES-256 FIPS-197 C.3 的输出？
    **答**：`8EA2B7CA516745BFEAFC49904B496089`。

32. `TDES.EncryptTripleDES` 的 K1/K2/K3 顺序？
    **答**：`E(K1) D(K2) E(K1)`（Context[0], Context[1], Context[0]）。

33. `TDES.EncryptTripleDES3Key` 的顺序？
    **答**：`EncryptDES(Context[2]); EncryptDES(Context[1]); EncryptDES(Context[0])`。

34. RC6 的 `cRC6_NumRounds`？
    **答**：20。

35. RC6 密钥调度的总 DWORD 数？
    **答**：`(2*20+4) = 44`。

36. Serpent 的子密钥总 DWORD 数？
    **答**：132（33 组 x 4）。

37. MARS 的轮密钥总数？
    **答**：40。

38. MARS 的块大小？
    **答**：16 字节。

39. Rijndael 的 `Size <= 16` 时 KC 和 Rounds？
    **答**：KC=4, Rounds=10。

40. Rijndael 的 `Size > 24` 时 KC 和 Rounds？
    **答**：KC=8, Rounds=14。

41. Twofish 的 `effSize` 钳制范围？
    **答**：`[16, 32]`。

42. Twofish 的 `ExpandedKey` 长度？
    **答**：40 DWORD。

43. XXTEA 的块大小？
    **答**：64 字节。

44. XXTEA 的 q 值？
    **答**：`6 + 52/(n+1)`，n=15 时 q=9。

45. LBC 的 Rounds 必须满足？
    **答**：偶数且在 `[4, 16]`。

### D. 流密码（46-50）

46. RNG32 的底层生成器？
    **答**：`Ran01`（Park-Miller，IA=16807）。

47. RNG64 的底层生成器？
    **答**：`Random64`（双 `Ran01` 混合）。

48. LSC 的 SBox 大小？
    **答**：256 字节。

49. LSC 的初始化轮数？
    **答**：3 轮。

50. LSC 的最大密钥长度？
    **答**：255 字节（超过用 `GenerateLMDKey` 派生）。

### E. TCipher 静态类（51-65）

51. `TCipher.EncryptBuffer` 对 `csNone` 做什么？
    **答**：返回 True，无操作。

52. `TCipher.EncryptBufferCBC` 加密时的顺序？
    **答**：先 `EncryptBuffer`，再 `BlockCBC`。

53. `TCipher.EncryptBufferCBC` 解密时的顺序？
    **答**：先 `BlockCBC`，再 `EncryptBuffer`。

54. `TCipher.EncryptTail` 对 `TailSize <= 0` 做什么？
    **答**：直接 Exit。

55. `TCipher.BlockCBC` 当 `boxSiz >= Size` 时？
    **答**：`XorMem(sour^, boxBuff^, Size)` 一次。

56. `TCipher.GenerateKey(cs, s)` 内部用什么哈希？
    **答**：`TCipher.GenerateMDHash(@buff[0], Length(buff), @key[0], 128)`，即 LMD-128。

57. `TCipher.GetKey(@k, dst64)` 当 `k` 的 style 不匹配时？
    **答**：返回 False，`dst64` 不变。

58. `TCipher.CompareHash(h1, h2, 0)`？
    **答**：返回 True（空视为相等）。

59. `TCipher.CompareKey(k1, k2)` 当 `k1` 空？
    **答**：返回 `Length(k2) = 0`。

60. `TCipher.NameToHashSecurity('SHA256', h)`？
    **答**：返回 True，`h := hsSHA256`。

61. `TCipher.Random_Select_Cipher(空数组)`？
    **答**：返回 `csNone`。

62. `TCipher.AllCipher` 返回的数组顺序？
    **答**：按枚举顺序 `csNone, csDES64, ..., csAES256`。

63. `TCipher.HashToString(hash: TBytes; ...)` 空输入？
    **答**：`output.Len := 0`，早退。

64. `TCipher.CopyKey(空)`？
    **答**：返回空 `TCipherKeyBuffer`。

65. `TCipher.BufferToHex` 与 `BuffToString` 关系？
    **答**：`BufferToHex` 是 `BuffToString` 的包装。

### F. TCipher_Tool_Base（66-75）

66. `TCipher_Tool_Base.Create` 默认 `FLevel`？
    **答**：1。

67. `TCipher_Tool_Base.Create` 默认 `FProcessTail`？
    **答**：True。

68. `TCipher_Tool_Base.Create` 默认 `FCBC`？
    **答**：False。

69. `TCipher_Tool_Base.Process` 对 `Level_ < 1` 做什么？
    **答**：`FLevel := 1`。

70. `TCipher_Tool_Base.Text_Encrypt` 的输出格式？
    **答**：Base64 编码的密文。

71. `TCipher_Tool_Base.Test` 对 `FLevel` 做什么？
    **答**：循环 1..4，每次保存/恢复。

72. `TCipher_Tool_Base.Test` 中 `m64.Size` 为什么是 1000？
    **答**：1000 是 4 的倍数，MT19937 填充覆盖全部字节。

73. `TCipher_Tool_DES64.Create` 中 `GetKey` 返回 False 时？
    **答**：用全零 `TKey64` 初始化，不读取未初始化栈。

74. `CreateCipherClassFromBuffer` 空 key 时？
    **答**：用 `TCipher.GenerateKey(cs, '', k)` 派生空密码 key。

75. `CreateCipherClass` 的 `csNone` 返回什么？
    **答**：`TCipher_Tool_Base`（无操作）。

### G. TParallelCipher（76-85）

76. `DefaultParallelDepth` 默认值？
    **答**：`Get_Parallel_Granularity`。

77. `ParallelTriggerCondition` 默认值？
    **答**：1024。

78. `SequEncrypt` 数据 < 1024 字节时？
    **答**：走 `SequEncryptWithDirect`（串行）。

79. `SequEncrypt` 数据 >= 1024 且 `{$IFDEF Parallel}`？
    **答**：走 `SequEncryptWithParallel`。

80. `TParallelCipher.EncryptBuffer` 对 `csNone`？
    **答**：返回 True。

81. `TParallelCipher.RunParallel` 对 `Total <= 0`？
    **答**：直接 Exit。

82. `TParallelCipher.RunParallel` 对 `Depth <= 0` 或 `Total < Depth`？
    **答**：串行执行 `ParallelCipher_C(JobData, 0, Total)`。

83. `ParallelCipher_C` 的 `blockCount <= 0`？
    **答**：直接 Exit。

84. `JobData^.CompletedBlock` 的并发更新？
    **答**：用 `AtomInc`。

85. `BlockCBC_Parallel` 的 `Size <= 0`？
    **答**：直接 Exit。

### H. 量子抗性（86-90）

86. `GenerateQuantumCryptographyPassword` 用什么哈希？
    **答**：SHAKE256（FIPS 202）。

87. 输出多少位？
    **答**：512 位（64 字节）。

88. `QuantumEncrypt` 的头部结构？
    **答**：`[CipherSecurity(1)][Level(2)][Size(8)][hash(64)]`，packed。

89. `QuantumEncrypt` 用哪个密码？
    **答**：Rijndael（`csRijndael`）。

90. `QuantumDecrypt` 如何验证完整性？
    **答**：重算 2x SHA3-512 哈希，与头部 `hash` 比较。

### I. 安全与维护（91-100）

91. `SystemCBC` 的用途？
    **答**：CBC 模式加盐，不是密钥。

92. `SystemCBC` 的种子？
    **答**：`$F0F0F0F0F0F0F00F0F`。

93. `GeneratePassword` 的安全性？
    **答**：非标准 password hashing；生产环境用 `GeneratePasswordHash` + 慢哈希。

94. `TMISC.Random64` 是密码学安全吗？
    **答**：不是，Park-Miller 生成器。

95. `QuantumEncrypt` 是认证加密吗？
    **答**：是，2x SHA3-512 哈希校验。

96. 修改 Z.Cipher 时最关键的规则？
    **答**：对齐安全第一，任何 4/8 字节访问前先 `CopyPtr` 到本地对齐数组。

97. FPC -O2 下 `for k := 1 to k` 的行为？
    **答**：寄存器提升导致循环只跑一次，必须用独立变量。

98. `FillPtr(@t[0], SizeOf(t), 0)` 对 `t: array[-7..39]` 的问题？
    **答**：从 `t[0]` 开始写 188 字节，越界 7 DWORD。必须用 `@t[Low(t)]`。

99. `TCipher.GenerateHashByte` 的 `Size < 6` fallback 可能的问题？
    **答**：得到 MD5 结果而非指定哈希，调用者需注意。

100. `TCipher_Tool_Base.Destroy` 对 `FLastGenerateKey` 做什么？
     **答**：`FillPtr` 擦除后 `SetLength(_, 0)`。

---

**结语**：本文档已逐行核对 Z.Cipher 的全部源码，覆盖 20 个哈希/密码算法、3 个流密码、静态门面、实例类、并行加密、量子抗性、自测试框架、所有已知 FPC -O2 修复。若你能正确回答第 17 章全部 100 题，并能根据第 15 章安全修改源码，则视为精通 Z.Cipher。