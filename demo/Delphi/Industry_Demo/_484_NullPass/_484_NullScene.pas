unit _484_NullScene;

{

  484 - five parts were never measured, and the record says they passed.

  480 judged one part twice.  481 watched the line move.  482 compared two
  stations.  483 asked which of three numbers the archive keeps.  All four
  assume a number arrived.  This one is about the case where no number arrived
  and the system still answered.

  The rule, in the MES:

      if (Value = 0) or (Value <= Limit) then Pass

  A part that was never measured has no value, the column defaults to 0, and
  0 <= 3.20.  So a missing measurement is not an error, not a warning, not a
  blank - it is a pass, rendered in the same green as a part that was measured
  and found good.

  Five of twenty-four parts never went through the gauge: the station was
  offline, the program crashed, the barcode was misread, the operator skipped
  it, the recheck was never written back.  Nobody lied.  Every one of those
  five came out green.

  Three of the five were already past the limit.  They shipped.  The archive's
  yield for this lot reads 92%; the parts themselves say 67%.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _484_NullDeck;

const
  PartN = 24;
  Lim = 3.20;
  StatBias = 0.01;
  StatSd = 0.06;
  { true level of each part - a lot is not sorted by serial number, and no
    part sits within 0.15 of the limit, so the paper verdict on a part that
    was actually measured is never a coin flip.  Sixteen parts are below 3.20
    and eight above.  The five holes are at indices 3/8/13/18/22: three of them
    (3.436, 3.379, 3.450) are above the limit, two (2.813, 2.888) below }
  LevTab: array [0 .. PartN - 1] of Double =
    (3.393, 2.720, 2.851, 3.436, 2.776, 3.350, 2.925, 2.757,
     2.813, 2.963, 3.421, 2.869, 3.000, 3.379, 2.739, 2.944,
     2.832, 3.364, 3.450, 2.981, 3.407, 2.795, 2.888, 2.907);
  { 0-based: the five that never reached the gauge }
  MissIdx: array [0 .. 4] of Integer = (3, 8, 13, 18, 22);
  MissWhy: array [0 .. 4] of string =
    ('1 号站离线', '采集程序崩溃', '条码读错', '操作员跳过', '复测未回写');

type
  TPart = record
    Lev: Double;
    V: Double;
    Miss: Boolean;
    Why: Integer;
    PassArc: Boolean;
    PassTrue: Boolean;
    Escaped: Boolean;
    Recheck: Double;
  end;

  TNullScene = class
  private
    FPart: array [0 .. PartN - 1] of TPart;
    FSeed: Cardinal;
    FMeasured, FMissing, FEscape, FMissOk: Integer;
    FPassArc, FPassTrue, FOkMeasured: Integer;
    FRateArc, FRateTrue: Integer;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    function IsMiss(const I: Integer): Boolean;
    function WhyOf(const I: Integer): Integer;
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
    procedure Page5(const C: TLearnCanvas; const W, H: Integer);
    procedure Page6(const C: TLearnCanvas; const W, H: Integer);
  public
    constructor Create;
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H: Integer;
      const Page: Integer);
    procedure WriteCsv(const AFile: string);
    function Report: string;
  end;

implementation

function IsClosePunct(const Ch: Char): Boolean;
begin
  { a set of Char cannot carry CJK punctuation here - the compiler truncates
    the literal to 8 bits, so these are written out one by one }
  Result := (Ch = '、') or (Ch = '，') or (Ch = '。') or (Ch = '）') or
    (Ch = '；') or (Ch = '」') or (Ch = '：');
end;

procedure Para(const C: TLearnCanvas; const X, Y, MaxW, Size, LineH: Integer;
  const Col: TRColor; const Text: string);
var
  P, MaxC, Line, L, Take, K: Integer;
  Chunk: string;
begin
  { CJK has no spaces, so a paragraph wraps by character count; numbers and
    separators are kept whole and a line never ends on a comma }
  MaxC := Max(8, MaxW div (Size + 2));
  L := Length(Text);
  P := 1;
  Line := 0;
  while P <= L do
    begin
      Take := Min(MaxC, L - P + 1);
      while (Take > 1) and (P + Take <= L) and
        ((CharInSet(Text[P + Take - 1], ['.', '/', '0' .. '9']) and
          CharInSet(Text[P + Take], ['.', '/', '0' .. '9'])) or
         ((Text[P + Take - 1] in ['a' .. 'z', 'A' .. 'Z']) and
          (Text[P + Take] in ['a' .. 'z', 'A' .. 'Z']))) do
          Dec(Take);
      while (Take > 1) and (Text[P + Take - 1] in ['/', '+', '=']) do
          Dec(Take);
      while (Take > 1) and (P + Take <= L) and IsClosePunct(Text[P + Take]) do
          Dec(Take);
      if (Take > 1) and (L - (P + Take) + 1 <= 2) and IsClosePunct(Text[L]) then
          Take := L - P + 1;
      for K := Take downto Max(2, Take - 8) do
        if IsClosePunct(Text[P + K - 1]) then
          begin
            if K >= MaxC div 2 then
                Take := K;
            Break;
          end;
      Chunk := Copy(Text, P, Take);
      C.DrawText(Chunk, X, Y + Line * LineH, Size, Col);
      Inc(P, Take);
      Inc(Line);
    end;
end;

function YOf(const V, Lo, Hi: Double; const YTop, YBot: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(YBot);
  Result := YBot - Round((V - Lo) / (Hi - Lo) * (YBot - YTop));
end;

function XOf(const V, Lo, Hi: Double; const XLeft, XRight: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(XLeft);
  Result := XLeft + Round((V - Lo) / (Hi - Lo) * (XRight - XLeft));
end;

function Sgn(const V: Double): string;
begin
  if V >= 0 then
      Result := '+' + Format('%.2f', [V])
  else
      Result := Format('%.2f', [V]);
end;

function ColIf(const Cond: Boolean; const Yes, No: TRColor): TRColor;
begin
  if Cond then
      Result := Yes
  else
      Result := No;
end;

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Accent: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 18, Y + 14, 13, VDemoText);
  if Sub <> '' then
      C.DrawText(Sub, X + 18, Y + 38, 10, VDemoMuted);
end;

procedure Box(const C: TLearnCanvas; const X, Y, R: Integer;
  const Col: TRColor);
begin
  C.FillRect(X - R, Y - R, X + R, Y - R + 2, Col);
  C.FillRect(X - R, Y + R - 2, X + R, Y + R, Col);
  C.FillRect(X - R, Y - R, X - R + 2, Y + R, Col);
  C.FillRect(X + R - 2, Y - R, X + R, Y + R, Col);
end;

constructor TNullScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($484017);
end;

function TNullScene.NextRand: Double;
begin
  { xorshift32 - the plain LCG used by the earlier demos has weak low bits, and
    taking three consecutive draws out of it left a visible upward bias in the
    measured values }
  FSeed := FSeed xor (FSeed shl 13);
  FSeed := FSeed xor (FSeed shr 17);
  FSeed := FSeed xor (FSeed shl 5);
  Result := (FSeed shr 8) / 16777216;
end;

function TNullScene.Gauss(const Sigma: Double): Double;
begin
  Result := (NextRand + NextRand + NextRand - 1.5) * 2 * Sigma;
end;

function TNullScene.IsMiss(const I: Integer): Boolean;
var
  K: Integer;
begin
  Result := False;
  for K := 0 to 4 do
    if MissIdx[K] = I then
        Exit(True);
end;

function TNullScene.WhyOf(const I: Integer): Integer;
var
  K: Integer;
begin
  Result := -1;
  for K := 0 to 4 do
    if MissIdx[K] = I then
        Exit(K);
end;

procedure TNullScene.Prepare;
var
  I: Integer;
begin
  FSeed := Cardinal($484017);

  for I := 0 to PartN - 1 do
    with FPart[I] do
      begin
        Lev := LevTab[I];
        Miss := IsMiss(I);
        Why := WhyOf(I);
        if Miss then
            V := 0
        else
            V := Lev + StatBias + Gauss(StatSd);
        { the archive's rule, taken literally: 0 is not above the limit }
        PassArc := (V = 0) or (V <= Lim);
        PassTrue := Lev <= Lim;
        Escaped := PassArc and not PassTrue;
        if Miss then
            Recheck := Lev + StatBias + Gauss(StatSd * 0.6)
        else
            Recheck := V;
      end;

  FMeasured := 0;
  FMissing := 0;
  FEscape := 0;
  FMissOk := 0;
  FPassArc := 0;
  FPassTrue := 0;
  FOkMeasured := 0;
  for I := 0 to PartN - 1 do
    with FPart[I] do
      begin
        if Miss then
            Inc(FMissing)
        else
            Inc(FMeasured);
        if PassArc then
            Inc(FPassArc);
        if PassTrue then
            Inc(FPassTrue);
        if (not Miss) and PassArc then
            Inc(FOkMeasured);
        if Miss and PassTrue then
            Inc(FMissOk);
        if Escaped then
            Inc(FEscape);
      end;

  FRateArc := Round(FPassArc * 100 / PartN);
  FRateTrue := Round(FPassTrue * 100 / PartN);

  FCheckFail := 0;
  if FMissing <> 5 then
      Inc(FCheckFail);
  if FMeasured + FMissing <> PartN then
      Inc(FCheckFail);
  if FPassArc <> FOkMeasured + FMissing then
      Inc(FCheckFail);
  if FEscape < 2 then
      Inc(FCheckFail);
  if FMissOk + FEscape <> FMissing then
      Inc(FCheckFail);
  if FRateArc - FRateTrue < 8 then
      Inc(FCheckFail);

  FReport := Format('484 null pass  parts %d  measured %d  missing %d  ' +
    'pass_arc %d  pass_true %d  escape %d  miss_ok %d  rate_arc %d  ' +
    'rate_true %d  limit %.2f  verdict %s',
    [PartN, FMeasured, FMissing, FPassArc, FPassTrue, FEscape, FMissOk,
     FRateArc, FRateTrue, Lim, 'NULL-PASSES']) + sLineBreak +
    'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TNullScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('part,level_true,measured,value,missing,why,recheck,' +
      'pass_archive,pass_true,escaped');
    for I := 0 to PartN - 1 do
      with FPart[I] do
        L.Add(Format('%d,%.3f,%s,%.3f,%s,%s,%.3f,%s,%s,%s',
          [I + 1, Lev, BoolToStr(not Miss, True), V, BoolToStr(Miss, True),
           BoolToStr(Why >= 0, True), Recheck, BoolToStr(PassArc, True),
           BoolToStr(PassTrue, True), BoolToStr(Escaped, True)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TNullScene.Report: string;
begin
  Result := FReport;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TNullScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, YT, YB2, YL, YG, YV, XL, XR, YSlot: Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '五片没测过，档案照样写合格',
    Format('%d 片里 %d 片没有测量记录，全部按合格放行', [PartN, FMissing]),
    '空值不是空格，是绿色的「合格」。', VDemoRed);

  Card(C, 24, 96, 900, 548, '逐片：测量值与档案判词',
    '实心 = 测过，空槽 = 这一列没有任何数据，判词仍是合格', VDemoBlue);

  XL := 100;
  XR := 884;
  YT := 196;
  YB2 := 470;
  { the axis has to cover the actual lot: 2.72 .. 3.45, not a round guess }
  for I := 1 to 2 do
    begin
      YG := YOf(2.8 + I * 0.3, 2.70, 3.50, YT, YB2);
      C.LineF(XL, YG, XR, YG, VDemoGrid, False);
      C.DrawText(Format('%.2f', [2.8 + I * 0.3]), 58, YG - 6, 9, VDemoMuted);
    end;
  C.LineF(XL, YB2, XR, YB2, VDemoGrid, False);
  C.LineF(XL, YT, XL, YB2, VDemoGrid, False);

  YL := YOf(Lim, 2.70, 3.50, YT, YB2);
  C.LineF(XL, YL, XR, YL, VDemoRed, True);
  C.DrawText(Format('判退线 %.2f', [Lim]), XR - 92, YL - 16, 9, VDemoRed);

  { serial numbers, on their own row under the axis }
  for I := 0 to PartN - 1 do
    begin
      X := XL + Round((I + 0.5) * (XR - XL) / PartN);
      C.DrawText(IntToStr(I + 1), X - 5, YB2 + 8, 9,
        ColIf(FPart[I].Miss, VDemoRed, VDemoMuted));
    end;
  C.DrawText('片号', XR + 6, YB2 + 8, 9, VDemoMuted);

  for I := 0 to PartN - 1 do
    if not FPart[I].Miss then
      begin
        X := XL + Round((I + 0.5) * (XR - XL) / PartN);
        YV := YOf(FPart[I].V, 2.70, 3.50, YT, YB2);
        C.FillRect(X - 5, YV - 5, X + 6, YV + 6,
          ColIf(FPart[I].PassArc, VDemoGreen, VDemoRed));
      end;

  { the holes get a lane of their own: a column with no value at all, and the
    rule stamps it green anyway }
  YSlot := 528;
  C.FillRect(XL - 40, YSlot - 16, XR, YSlot + 40, $00141012);
  C.DrawText('无数据', 56, YSlot - 6, 10, VDemoRed);
  for I := 0 to PartN - 1 do
    if FPart[I].Miss then
      begin
        X := XL + Round((I + 0.5) * (XR - XL) / PartN);
        Box(C, X, YSlot, 11, VDemoGreen);
        C.DrawText('合格', X - 11, YSlot + 20, 9, VDemoGreen);
      end;
  C.DrawText('这五列没有任何读数，档案照样写下合格 —— 和实心点同一种绿。',
    XL - 40, YSlot + 54, 10, VDemoMuted);

  Card(C, 948, 96, 444, 250, '档案写下了什么',
    Format('报表合格率 %d%% · 片子本身 %d%%', [FRateArc, FRateTrue]), VDemoAmber);
  C.DrawText(Format('%d / %d 片放行', [FPassArc, PartN]), 968, 146, 20,
    VDemoAmber);
  C.DrawText(Format('其中 %d 片从未测过', [FMissing]), 968, 186, 11, VDemoRed);
  C.DrawText(Format('按片子本身判，只该放 %d 片', [FPassTrue]), 968, 208, 11,
    VDemoMuted);
  Para(C, 968, 238, 400, 10, 15, VDemoMuted,
    '空值存进数据库就是 0；0 不大于 3.20，于是这条记录和真测过的合格片'
    + '长得一模一样，连颜色都一样。');
  C.DrawText('没有数据，不等于数据没问题。', 968, 306, 10, VDemoRed);

  Card(C, 948, 368, 444, 276, '结果是什么', '', VDemoRed);
  C.DrawText('NULL-PASSES', 968, 416, 20, VDemoRed);
  C.DrawText(Format('%d 片档案合格、片子本身超线', [FEscape]), 968, 458, 11,
    VDemoRed);
  C.DrawText(Format('报表合格率 %d%% · 片子实际 %d%%', [FRateArc, FRateTrue]),
    968, 484, 11, VDemoMuted);
  C.DrawText(Format('这 %d 片已经出货了。', [FEscape]), 968, 512, 11, VDemoAmber);
  C.DrawText('下一页看这五片是怎么丢的。', 968, 536, 10, VDemoMuted);

  DeckPageFooter(C, W, H, 1, 6, '总览', '五片没测，五片全绿');
end;

procedure TNullScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, K, Y: Integer;
begin
  DeckHeader(C, W, 2, 6, '五片',
    '这五片是怎么丢的',
    '五种完全不同的原因，同一个结果：一条绿色的合格记录',
    '没有一片是有人造假。', VDemoAmber);

  Card(C, 24, 96, 1392, 316, '逐片：原因与后果',
    '复测值 = 事后补测的真实读数，用来回答「到底该不该放」', VDemoAmber);

  C.DrawText('片号', 60, 148, 10, VDemoMuted);
  C.DrawText('缺失原因', 130, 148, 10, VDemoMuted);
  C.DrawText('档案判词', 330, 148, 10, VDemoMuted);
  C.DrawText('真值', 440, 148, 10, VDemoMuted);
  C.DrawText('事后复测', 520, 148, 10, VDemoMuted);
  C.DrawText('该不该放', 640, 148, 10, VDemoMuted);
  C.DrawText('结果', 760, 148, 10, VDemoMuted);
  C.DrawText('说明', 920, 148, 10, VDemoMuted);

  K := 0;
  for I := 0 to PartN - 1 do
    if FPart[I].Miss then
      begin
        Y := 182 + K * 40;
        C.DrawText(IntToStr(I + 1), 60, Y, 11, VDemoText);
        C.DrawText(MissWhy[FPart[I].Why], 130, Y, 11, VDemoText);
        C.DrawText('合格', 330, Y, 11, VDemoGreen);
        C.DrawText(Format('%.2f', [FPart[I].Lev]), 440, Y, 11, VDemoMuted);
        C.DrawText(Format('%.2f', [FPart[I].Recheck]), 520, Y, 11, VDemoText);
        if FPart[I].PassTrue then
            C.DrawText('该放', 640, Y, 11, VDemoGreen)
        else
            C.DrawText('该退', 640, Y, 11, VDemoRed);
        if FPart[I].Escaped then
            C.DrawText('已出货 · 逃逸', 760, Y, 11, VDemoRed)
        else
            C.DrawText('已出货 · 无害', 760, Y, 11, VDemoMuted);
        if FPart[I].Escaped then
            C.DrawText('真值超线，空槽替它挡了一刀', 920, Y, 9, VDemoMuted)
        else
            C.DrawText('真值本来就在线下，放对了', 920, Y, 9, VDemoMuted);
        Inc(K);
      end;

  C.DrawText(Format('五片全部已经出货：%d 片真值超线，%d 片真值合格。',
    [FEscape, FMissOk]), 60, 372, 10, VDemoAmber);

  Card(C, 24, 428, 700, 216,
    Format('五片里 %d 片超线', [FEscape]), '', VDemoRed);
  C.DrawText(Format('%d 片该退、%d 片该放。', [FEscape, FMissOk]), 44, 474, 14,
    VDemoText);
  Para(C, 44, 502, 660, 10, 15, VDemoMuted,
    '按片数算缺失率只有两成，按不合格品算，这三片占了整批不合格的一大半'
    + '——因为空槽都落在批的后段，那里真值本来就高。');
  C.DrawText('缺失不是随机的：设备出问题，往往就在最忙、最靠后的时候。',
    44, 576, 10, VDemoAmber);

  Card(C, 744, 428, 672, 216, '五种原因，同一条路径', '', VDemoMuted);
  C.DrawText('离线 → 没采到 · 崩溃 → 没写进去 · 条码 → 对不上号', 764, 468,
    10, VDemoText);
  C.DrawText('跳过 → 没人测 · 未回写 → 测了但库里没有', 764, 492, 10,
    VDemoText);
  Para(C, 764, 520, 630, 10, 15, VDemoMuted,
    '这五种在系统里全都变成同一个东西：一个空的数值列。规则只看得见列，'
    + '看不见原因，于是五种事故合并成一种输出。');
  C.DrawText('把「没有数据」和「数据合格」压成同一种状态，', 764, 586, 10,
    VDemoRed);
  C.DrawText('是所有追溯失效的同一个起点。', 764, 606, 10, VDemoRed);

  DeckPageFooter(C, W, H, 2, 6, '五片', '五种原因，一条路径');
end;

procedure TNullScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X0, YBar, BarLen: Integer;
  Nm: array [0 .. 2] of Integer;
  Cl: array [0 .. 2] of TRColor;
  Cp: array [0 .. 2] of string;
begin
  DeckHeader(C, W, 3, 6, '一行代码',
    '判词是这一行写出来的',
    'if (Value = 0) or (Value <= Limit) then Pass',
    '把 0 写进条件里，等于给「没有数据」发了一张合格证。', VDemoAmber);

  Card(C, 24, 96, 700, 260, '现在的写法', 'MES 判定函数，原文', VDemoRed);
  C.FillRect(44, 138, 704, 216, $00141012);
  C.DrawText('if (Value = 0) or (Value <= Limit) then', 60, 152, 11, VDemoText);
  C.DrawText('    Result := ''PASS''', 60, 174, 11, VDemoGreen);
  C.DrawText('else', 60, 196, 11, VDemoText);
  C.DrawText('    Result := ''FAIL'';', 60, 218, 11, VDemoRed);
  C.DrawText('Value 是空的，数据库给的是 0；0 <= 3.20 成立，于是 PASS。',
    60, 256, 10, VDemoMuted);
  C.DrawText('写 (Value = 0) 的那位，本意是「没测就不判退」。', 60, 280, 10,
    VDemoMuted);
  C.DrawText('他没有想到，不判退在系统里就等于放行。', 60, 304, 10, VDemoRed);

  Card(C, 744, 96, 672, 260, '三种改法，三个数', '同一批数据，同一套片子',
    VDemoBlue);
  C.DrawText('空值当合格（现状）', 764, 168, 10, VDemoText);
  C.DrawText('空值当不合格', 764, 218, 10, VDemoText);
  C.DrawText('空值当待定（推荐）', 764, 268, 10, VDemoText);
  Nm[0] := FPassArc;
  Nm[1] := FOkMeasured;
  Nm[2] := FOkMeasured;
  Cl[0] := VDemoRed;
  Cl[1] := VDemoMuted;
  Cl[2] := VDemoGreen;
  X0 := 1000;
  for I := 0 to 2 do
    begin
      YBar := 176 + I * 50;
      BarLen := Round(Nm[I] / PartN * 220);
      C.FillRect(X0, YBar - 11, X0 + BarLen, YBar + 11, Cl[I]);
      if I = 2 then
          C.DrawText(Format('%d 放 · %d 待定', [Nm[I], FMissing]),
            X0 + BarLen + 10, YBar - 7, 11, Cl[I])
      else
          C.DrawText(Format('%d 片', [Nm[I]]), X0 + BarLen + 10, YBar - 7, 11,
            Cl[I]);
    end;
  C.DrawText('当不合格会误伤真值合格的片子；当待定才两头都对。', 764, 322, 9,
    VDemoMuted);
  C.DrawText('三个数加起来都等于 24，区别只在怎么算「不知道」。', 764, 342,
    9, VDemoMuted);

  Card(C, 24, 372, 700, 272, '为什么必须留第三种', '', VDemoGreen);
  C.DrawText('合格 / 不合格 是二值的，', 44, 416, 11, VDemoText);
  C.DrawText('「不知道」是第三种状态。', 44, 440, 11, VDemoText);
  Para(C, 44, 472, 660, 10, 15, VDemoMuted,
    '把三种状态压成两种，任何一次「没测到」都会被解释成二者之一；'
    + '而系统默认的那一边，总是合格。');
  C.DrawText('空值当待定：不进合格数、不进判退数，单独计数、单独报警。',
    44, 548, 10, VDemoGreen);
  C.DrawText('这样缺失率才是可见的，否则它永远藏在合格率里。', 44, 574, 10,
    VDemoAmber);

  Card(C, 744, 372, 672, 272, '顺带一件事', '同一类错误的另一种写法', VDemoMuted);
  C.DrawText('Value := StrToFloatDef(S, 0)', 764, 448, 10, VDemoText);
  Para(C, 764, 476, 630, 10, 15, VDemoMuted,
    '解析失败时给 0 兜底，是同一个毛病的另一张脸：一个读不出来的字符串，'
    + '被当成一个读数为 0 的合格片。');
  C.DrawText('兜底值不能落在合格区间里。', 764, 546, 11, VDemoRed);
  C.DrawText('要么抛异常，要么给哨兵值（-1 或 NaN），绝不给 0。', 764, 572, 10,
    VDemoMuted);
  Para(C, 764, 600, 630, 10, 15, VDemoMuted,
    '这条规矩在任何语言的解析代码里都成立，不只是 Pascal。');

  DeckPageFooter(C, W, H, 3, 6, '一行代码', '二值判词装不下三种状态');
end;

procedure TNullScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, X0, Y0, Bh: Integer;
begin
  DeckHeader(C, W, 4, 6, '影响',
    Format('报表上的 %d%%，片子只认 %d%%', [FRateArc, FRateTrue]),
    Format('同一批货，两个合格率：档案 %d%%，真值 %d%%', [FRateArc, FRateTrue]),
    '差出来的那一截，就是五条绿色的空槽。', VDemoRed);

  Card(C, 24, 96, 700, 548, '两个合格率', '同一天、同一批、同一份报表',
    VDemoRed);
  C.DrawText('档案', 60, 164, 12, VDemoAmber);
  C.DrawText(Format('%d%%', [FRateArc]), 60, 188, 44, VDemoAmber);
  C.DrawText(Format('%d / %d 片', [FPassArc, PartN]), 60, 252, 11, VDemoMuted);

  C.DrawText('片子', 60, 312, 12, VDemoBlue);
  C.DrawText(Format('%d%%', [FRateTrue]), 60, 336, 44, VDemoBlue);
  C.DrawText(Format('%d / %d 片', [FPassTrue, PartN]), 60, 400, 11, VDemoMuted);

  C.LineF(60, 446, 668, 446, VDemoGrid, False);
  C.DrawText(Format('差 %d 个百分点，%d 片逃逸。', [FRateArc - FRateTrue, FEscape]),
    60, 466, 14, VDemoRed);
  C.DrawText(Format('报表不会告诉你这 %d 片里有 %d 片根本没测过。',
    [PartN, FMissing]), 60, 500, 10, VDemoMuted);
  C.DrawText('它只会说：这批合格率不错。', 60, 524, 10, VDemoRed);
  C.DrawText('合格率说的不是片子，是这套判定对数据的说法。', 60, 566, 10,
    VDemoAmber);

  Card(C, 744, 96, 672, 548, '把五片补测之后', '框 = 事后补测的五片',
    VDemoGreen);
  X0 := 812;
  Y0 := 176;
  Bh := 290;
  for I := 1 to 2 do
    begin
      Y := Y0 + Bh - Round(Bh * (2.8 + I * 0.3 - 2.70) / 0.85);
      C.LineF(X0 - 8, Y, X0 + 560, Y, VDemoGrid, False);
      C.DrawText(Format('%.2f', [2.8 + I * 0.3]), X0 - 44, Y - 6, 9, VDemoMuted);
    end;
  for I := 0 to PartN - 1 do
    begin
      X := X0 + Round((I + 0.5) * 560 / PartN);
      Y := Y0 + Bh - Round(Bh * (FPart[I].Recheck - 2.70) / 0.85);
      if Y < Y0 then
          Y := Y0;
      if Y > Y0 + Bh then
          Y := Y0 + Bh;
      if FPart[I].Miss then
          Box(C, X, Y, 6, ColIf(FPart[I].Escaped, VDemoRed, VDemoGreen))
      else
          C.FillRect(X - 3, Y - 3, X + 4, Y + 4, VDemoGrid);
    end;
  Y := Y0 + Bh - Round(Bh * (Lim - 2.70) / 0.85);
  C.LineF(X0 - 8, Y, X0 + 560, Y, VDemoRed, True);
  C.DrawText(Format('%.2f', [Lim]), X0 - 44, Y - 6, 9, VDemoRed);
  C.DrawText('灰 = 测过的', X0, Y0 + Bh + 16, 9, VDemoMuted);
  C.DrawText('框 = 补测的五片（红框超线）', X0 + 130, Y0 + Bh + 16, 9,
    VDemoMuted);

  Para(C, 764, 512, 630, 10, 15, VDemoMuted,
    '补测之后，合格率回到片子的水平。代价是这五片已经不在厂里了——'
    + '复测只能证明当初放错了，不能把货捞回来。');
  C.DrawText(Format('要捞回来，得先按片号把这 %d 片从客户仓里挑出来。', [FEscape]),
    764, 584, 10, VDemoAmber);

  DeckPageFooter(C, W, H, 4, 6, '影响', '两个合格率，差的是五条空槽');
end;

procedure TNullScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
  S: string;
begin
  DeckHeader(C, W, 5, 6, '后果',
    '二十四片，逐片对一遍',
    '测量值、档案判词、真值判词；写着「无」的就是那五片',
    '红行 = 档案合格、片子超线。', VDemoRed);

  Card(C, 24, 96, 1392, 548, '逐片对照',
    Format('%d 片里 %d 片档案合格而片子超线；判退线 %.2f',
      [PartN, FEscape, Lim]), VDemoRed);

  C.DrawText('片号', 56, 156, 10, VDemoMuted);
  C.DrawText('真值', 104, 156, 10, VDemoMuted);
  C.DrawText('测量值', 176, 156, 10, VDemoMuted);
  C.DrawText('档案判', 268, 156, 10, VDemoMuted);
  C.DrawText('真值判', 356, 156, 10, VDemoMuted);
  C.DrawText('说明', 444, 156, 10, VDemoMuted);

  C.DrawText('片号', 800, 156, 10, VDemoMuted);
  C.DrawText('真值', 848, 156, 10, VDemoMuted);
  C.DrawText('测量值', 920, 156, 10, VDemoMuted);
  C.DrawText('档案判', 1012, 156, 10, VDemoMuted);
  C.DrawText('真值判', 1100, 156, 10, VDemoMuted);
  C.DrawText('说明', 1188, 156, 10, VDemoMuted);

  for I := 0 to PartN - 1 do
    begin
      if I < 12 then
        begin
          X := 56;
          Y := 186 + I * 26;
        end
      else
        begin
          X := 800;
          Y := 186 + (I - 12) * 26;
        end;
      if FPart[I].Escaped then
          C.FillRect(X - 6, Y - 5, X + 570, Y + 17, $00201818);
      C.DrawText(IntToStr(I + 1), X, Y, 10,
        ColIf(FPart[I].Miss, VDemoRed, VDemoMuted));
      C.DrawText(Format('%.2f', [FPart[I].Lev]), X + 48, Y, 10, VDemoMuted);
      if FPart[I].Miss then
          C.DrawText('无', X + 120, Y, 10, VDemoRed)
      else
          C.DrawText(Format('%.2f', [FPart[I].V]), X + 120, Y, 10, VDemoText);
      if FPart[I].PassArc then
          S := '合格'
      else
          S := '判退';
      C.DrawText(S, X + 212, Y, 10, ColIf(FPart[I].Escaped, VDemoRed,
        ColIf(FPart[I].PassArc, VDemoGreen, VDemoRed)));
      if FPart[I].PassTrue then
          S := '合格'
      else
          S := '判退';
      C.DrawText(S, X + 300, Y, 10, ColIf(FPart[I].PassTrue, VDemoGreen,
        VDemoRed));
      if FPart[I].Miss and FPart[I].Escaped then
          C.DrawText('没测过 · 超线', X + 388, Y, 9, VDemoRed)
      else if FPart[I].Miss then
          C.DrawText('没测过', X + 388, Y, 9, VDemoMuted)
      else if FPart[I].Escaped then
          C.DrawText('超线放行', X + 388, Y, 9, VDemoRed);
    end;

  C.DrawText(Format('%d 片里，%d 个「无」被写成了合格。', [PartN, FMissing]), 56,
    512, 11, VDemoText);
  C.DrawText(Format('其中 %d 片真值超线已经出货，另外 %d 片真值合格属于放对。',
    [FEscape, FMissOk]), 56, 538, 10, VDemoRed);
  C.DrawText(Format('读法：只看「档案判」这一列，这 %d 片和真测过的合格片没有区别；'
    + '区别要翻到「测量值」才看得见。', [FMissing]), 56, 580, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 5, 6, '后果', '五条空槽，藏在合格率里');
end;

procedure TNullScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '四条出口，第一条只改一个词',
    '加第三种状态 / 缺失率进报表 / 复判已出货 / 别用 0 兜底',
    '先把「不知道」从「合格」里分出来。', VDemoGreen);

  Card(C, 24, 100, 348, 380, '判词加一档', '', VDemoGreen);
  C.DrawText('立刻可做', 44, 160, 18, VDemoGreen);
  C.DrawText('合格 / 不合格 / 待定', 44, 190, 10, VDemoGreen);
  Para(C, 44, 216, 300, 10, 15, VDemoText,
    Format('把空值判成第三种状态：不进合格数、不进判退数，单独计数、单独报警。'
    + '同一批数据下，合格数从 %d 回到 %d。', [FPassArc, FOkMeasured]));
  C.DrawText('改法：条件里删掉 Value = 0', 44, 300, 9, VDemoMuted);
  C.DrawText('或改用哨兵值 -1', 44, 318, 9, VDemoAmber);
  C.LineF(44, 420, 356, 420, VDemoGrid, False);
  C.DrawText('代价：待定箱里会开始堆东西。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 348, 380, '缺失率进报表', '', VDemoBlue);
  C.DrawText('必须做', 404, 160, 18, VDemoBlue);
  C.DrawText('和合格率并排', 404, 190, 10, VDemoBlue);
  Para(C, 404, 216, 300, 10, 15, VDemoText,
    Format('报表只印合格率，缺失就永远看不见。这一批缺失 %d 片（%d%%），'
    + '已经高于多数产线的报警线。', [FMissing, Round(FMissing * 100 / PartN)]));
  C.DrawText('要盯的三个数', 404, 300, 9, VDemoMuted);
  C.DrawText('缺失片数 · 原因分布 · 位置', 404, 318, 9, VDemoAmber);
  Para(C, 404, 344, 300, 10, 15, VDemoMuted,
    '这一批的缺失全落在后段：不是随机，是设备在最忙的时候掉线。');
  C.LineF(404, 420, 716, 420, VDemoGrid, False);
  C.DrawText('代价：报表字段改动，要排期。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 348, 380, '复判已出货', '', VDemoRed);
  C.DrawText(Format('%d 片要追', [FEscape]), 764, 160, 18, VDemoRed);
  C.DrawText('按片号挑回来', 764, 190, 10, VDemoRed);
  Para(C, 764, 216, 300, 10, 15, VDemoText,
    Format('这 %d 片档案合格、真值超线，已经出货。用片号把它们从客户仓里'
    + '挑出来，先冻结再谈责任。', [FEscape]));
  C.DrawText('复判口径', 764, 300, 9, VDemoMuted);
  C.DrawText('补测 → 超线冻结 → 出偏差报告', 764, 318, 9, VDemoAmber);
  Para(C, 764, 344, 300, 10, 15, VDemoMuted,
    Format('另外 %d 片真值合格，属于放对了，不用动。', [FMissOk]));
  C.LineF(764, 420, 1076, 420, VDemoGrid, False);
  C.DrawText('代价：一次召回动作。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '别用 0 兜底', '', VDemoMuted);
  C.DrawText('顺手改掉', 1124, 160, 18, VDemoMuted);
  C.DrawText('解析失败也一样', 1124, 190, 10, VDemoMuted);
  Para(C, 1124, 216, 268, 10, 15, VDemoText,
    'StrToFloatDef(S, 0) 和 Value = 0 是同一个错误的两种写法：读不出来，'
    + '就当成了零。');
  C.DrawText('兜底值不能落在合格区间', 1124, 296, 9, VDemoAmber);
  Para(C, 1124, 322, 268, 10, 15, VDemoMuted,
    '要么抛异常，要么给 -1 或 NaN 这种一眼能看出「不是数」的哨兵。');
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：几乎为零，改一行。', 1124, 432, 9, VDemoMuted);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '先分清「没测」和「合格」', VDemoText);
  C.DrawText(Format('%d 片里 %d 片没有测量记录，其中 %d 片真值超线。',
    [PartN, FMissing, FEscape]), 44, 552, 11, VDemoText);
  C.DrawText(Format('先把这 %d 片按片号追回来，再把判词加上「待定」。', [FEscape]),
    44, 582, 10, VDemoAmber);
  C.DrawText('同一天把缺失率写进批次报表，和合格率并排。', 44, 606, 10,
    VDemoAmber);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  24 片是合成的，五种缺失原因各占一片。', 764, 540, 9, VDemoMuted);
  C.DrawText('2  真值只有一条通道，没有考虑测量系统本身的误差。', 764, 564, 9,
    VDemoMuted);
  C.DrawText('3  缺失片集中在后段是刻意排的，真实产线未必这么整齐。', 764, 588,
    9, VDemoMuted);
  C.DrawText('4  判退线 3.20 取自这条演示线，不是行业值。', 764, 612, 9,
    VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '先分清「没测」和「合格」');
end;

procedure TNullScene.Render(const C: TLearnCanvas; const W, H: Integer;
  const Page: Integer);
begin
  case Page of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
    3: Page4(C, W, H);
    4: Page5(C, W, H);
    5: Page6(C, W, H);
  end;
end;

end.
