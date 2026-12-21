unit _393_PastePrompt;

{ Port note: FPC/LCL build of the VCL original. The two text blocks are
  unchanged; only the unit scope was retargeted to plain SysUtils. }


{
  The two blocks of text the paste flow depends on:
  PromptTemplate  - the sentence the user copies into any chat model
  GlobalSampleText - a realistic worldwide price table used by the demo
}

interface

function PromptTemplate: string;
function GlobalSampleText: string;

implementation

uses
  SysUtils;

function PromptTemplate: string;
begin
  Result :=
    '请给我一份当前可用的全球主流大模型 API 价目与能力清单。' + sLineBreak +
    '范围：国内和海外都要，OpenAI / Anthropic / Google / xAI / Meta / Mistral' + sLineBreak +
    '与国产厂商一并列出；只保留仍在售、能直接调 API 的模型，给 10-16 款。' + sLineBreak +
    sLineBreak +
    '用 Markdown 表格输出，列固定为：' + sLineBreak +
    '  | 模型名称 | 厂商 | 输入价 | 输出价 | 缓存命中价 | 上下文长度 | 综合能力分 |' + sLineBreak +
    sLineBreak +
    '要求：' + sLineBreak +
    '  1. 价格统一换算成「元 / 百万 tokens」，美元按 7.2 折算，表后注明汇率；' + sLineBreak +
    '  2. 上下文长度用 128K / 1M 这种写法；' + sLineBreak +
    '  3. 综合能力分给 0-10 的小数，按你最新的评测给，不要都写 9 分；' + sLineBreak +
    '  4. 表后补一句话：哪些厂商有夜间 / 闲时折扣或缓存折扣，分别是几折。' + sLineBreak +
    sLineBreak +
    '然后把整张表连同最后那句话，一起粘贴回本程序的「② 粘贴解析」。';
end;

function GlobalSampleText: string;
begin
  Result :=
    '以下为 2026 年 11 月全球主流大模型 API 价目（USD 已按 7.2 折算为元 / 百万 tokens）' + sLineBreak +
    sLineBreak +
    '| 排名 | 模型 | 厂商 | 输入价 | 输出价 | 缓存命中价 | 上下文 | 能力分 |' + sLineBreak +
    '| --- | --- | --- | --- | --- | --- | --- | --- |' + sLineBreak +
    '| 1 | GPT-5.2-pro | OpenAI | 21.6 | 108 | 10.8 | 400K | 9.2 |' + sLineBreak +
    '| 2 | Claude-4.5-Opus | Anthropic | 21.6 | 108 | 2.16 | 200K | 9.1 |' + sLineBreak +
    '| 3 | Gemini-3-Pro | Google | 9.0 | 72 | 2.25 | 1M | 9.0 |' + sLineBreak +
    '| 4 | Grok-4.1 | xAI | 21.6 | 108 | 7.2 | 256K | 8.6 |' + sLineBreak +
    '| 5 | Doubao-Seed-2.1-pro | 字节豆包 | 6 | 30 | 1.2 | 256K | 8.7 |' + sLineBreak +
    '| 6 | DeepSeek-V4-pro | 深度求索 | 9 | 27 | 0.9 | 128K | 8.5 |' + sLineBreak +
    '| 7 | Qwen3.8-Max | 阿里通义 | 8 | 32 | 1.6 | 256K | 8.6 |' + sLineBreak +
    '| 8 | Kimi-K3 | 月之暗面 | 6.5 | 20 | 2.0 | 256K | 8.0 |' + sLineBreak +
    '| 9 | GLM-5.3 | 智谱AI | 8 | 28 | 1.6 | 128K | 8.2 |' + sLineBreak +
    '| 10 | MiniMax-M3 | 稀宇科技 | 2.1 | 8.4 | 0.8 | 200K | 7.6 |' + sLineBreak +
    '| 11 | Mistral-Large-3 | Mistral | 14.4 | 43.2 | 3.6 | 128K | 7.9 |' + sLineBreak +
    '| 12 | Llama-4-Maverick | Meta | 2.9 | 14.4 | 0.7 | 1M | 7.4 |' + sLineBreak +
    '| 13 | Hunyuan-Hy3 | 腾讯混元 | 1.0 | 4.0 | 0.25 | 128K | 7.0 |' + sLineBreak +
    '| 14 | DeepSeek-V4-flash | 深度求索 | 0.5 | 2.0 | 0.1 | 128K | 6.8 |' + sLineBreak +
    sLineBreak +
    '注：DeepSeek 夜间 00:30-08:30 五折；豆包缓存命中按 0.2 倍计价。' + sLineBreak;
end;

end.
