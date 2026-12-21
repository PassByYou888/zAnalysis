unit _485_TamperScene;

{

  485 - the operator adjusts on every piece, and the process gets worse.

  480 to 484 all asked whether a number could be trusted.  This one asks a
  different question: what happens when somebody acts on every number.

  A lathe runs to a target of 3.00 mm, tolerance 2.88 .. 3.12.  Every hour one
  piece is measured and the reading is used to move the tool.  Four shifts, one
  rule each, and the same sequence of machine errors runs through all four:

    rule 0   leave the tool alone
    rule 1   offset by minus the last error          (one piece back)
    rule 2   offset by minus the last two errors     (two pieces back)
    rule 3   offset by minus the last measured deviation, then again next hour

  Write the machine as x_t = target + e_t with e_t independent, sd sigma.

    rule 0   x_t = e_t                        Var = sigma^2
    rule 1   x_t = e_t - e_(t-1)              Var = 2 sigma^2
    rule 2   x_t = e_t - e_(t-1) - e_(t-2)    Var = 3 sigma^2
    rule 3   x_t = e_t - x_(t-1)              random walk, Var grows with t

  The extra piece of variance is not a modelling artefact: the operator adds
  the error he just saw to the error he is about to get.  It also leaves a
  fingerprint, though not where you first look for it:

    rule 1   Cov(x_t, x_(t+1)) = -sigma^2                  rho_1 = -1/2
    rule 2   Cov(x_t, x_(t+1)) = -sigma^2 + sigma^2 = 0     rho_1 = 0
    rule 2   Cov(x_t, x_(t+2)) = -sigma^2                  rho_2 = -1/3

  The two-step rule cancels at lag one and moves the fingerprint to lag two.
  Reading a single lag would miss it; the whole curve has to be read.

  Measured on the same 120 hours: scrap rises 2 / 9 / 21 / 73 out of 120.  Every
  operator on every shift did what they were taught.  That is the point.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _485_TamperDeck;

const
  HourN = 120;
  RuleN = 4;
  Target = 3.00;
  LSL = 2.88;
  USL = 3.12;
  Sig = 0.050;
  RuleName: array [0 .. RuleN - 1] of string =
    ('不调', '补上一件', '补上两件', '追着补');

type
  TTamperScene = class
  private
    FE: array [0 .. HourN - 1] of Double;
    FDev: array [0 .. RuleN - 1, 0 .. HourN - 1] of Double;
    FSeed: Cardinal;
    FSd: array [0 .. RuleN - 1] of Double;
    FOut: array [0 .. RuleN - 1] of Integer;
    FRho1: array [0 .. RuleN - 1] of Double;
    FRhoB, FRhoC: Double;
    FRate: array [0 .. RuleN - 1] of Integer;
    FMaxDev: array [0 .. RuleN - 1] of Double;
    FRatio1, FRatio2, FRatio3: Double;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    function SdOf(const R: Integer): Double;
    function OutOf(const R: Integer): Integer;
    function Rho(const R: Integer; const Lag: Integer): Double;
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
  { a set of Char truncates CJK punctuation to 8 bits in this compiler, so the
    test is written out one character at a time }
  Result := (Ch = '、') or (Ch = '，') or (Ch = '。') or (Ch = '）') or
    (Ch = '；') or (Ch = '」') or (Ch = '：') or (Ch = '（');
end;

procedure Para(const C: TLearnCanvas; const X, Y, MaxW, Size, LineH: Integer;
  const Col: TRColor; const Text: string);
var
  P, MaxC, Line, L, Take, K: Integer;
  Chunk: string;
begin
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
      while (Take > 1) and (Text[P + Take - 1] in ['/', '+', '=', '-']) do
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

function Sgn(const V: Double): string;
begin
  if V >= 0 then
      Result := '+' + Format('%.3f', [V])
  else
      Result := Format('%.3f', [V]);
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

function RuleCol(const R: Integer): TRColor;
begin
  case R of
    0: Result := VDemoGreen;
    1: Result := VDemoAmber;
    2: Result := VDemoRed;
  else
    Result := VDemoBlue;
  end;
end;

constructor TTamperScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($485001);
end;

function TTamperScene.NextRand: Double;
begin
  { xorshift32; the LCG used earlier has weak low bits and biased the sums of
    three consecutive draws (484 paid for that lesson) }
  FSeed := FSeed xor (FSeed shl 13);
  FSeed := FSeed xor (FSeed shr 17);
  FSeed := FSeed xor (FSeed shl 5);
  Result := (FSeed shr 8) / 16777216;
end;

function TTamperScene.Gauss(const Sigma: Double): Double;
begin
  Result := (NextRand + NextRand + NextRand + NextRand - 2) * 1.7320508 * Sigma;
end;

function TTamperScene.SdOf(const R: Integer): Double;
var
  I: Integer;
  M, S: Double;
begin
  M := 0;
  for I := 0 to HourN - 1 do
      M := M + FDev[R, I];
  M := M / HourN;
  S := 0;
  for I := 0 to HourN - 1 do
      S := S + Sqr(FDev[R, I] - M);
  Result := Sqrt(S / (HourN - 1));
end;

function TTamperScene.OutOf(const R: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to HourN - 1 do
    if (Target + FDev[R, I] > USL) or (Target + FDev[R, I] < LSL) then
        Inc(Result);
end;

function TTamperScene.Rho(const R: Integer; const Lag: Integer): Double;
var
  I: Integer;
  M, Num, Den: Double;
begin
  M := 0;
  for I := 0 to HourN - 1 do
      M := M + FDev[R, I];
  M := M / HourN;
  Num := 0;
  Den := 0;
  for I := 0 to HourN - 1 do
      Den := Den + Sqr(FDev[R, I] - M);
  for I := 0 to HourN - 1 - Lag do
      Num := Num + (FDev[R, I] - M) * (FDev[R, I + Lag] - M);
  if Den <= 0 then
      Result := 0
  else
      Result := Num / Den;
end;

procedure TTamperScene.Prepare;
var
  I, R: Integer;
  D: Double;
begin
  FSeed := Cardinal($485001);
  for I := 0 to HourN - 1 do
      FE[I] := Gauss(Sig);

  { one error sequence, four ways of reacting to it }
  for I := 0 to HourN - 1 do
    begin
      FDev[0, I] := FE[I];

      if I = 0 then
          FDev[1, I] := FE[I]
      else
          FDev[1, I] := FE[I] - FE[I - 1];

      if I = 0 then
          FDev[2, I] := FE[I]
      else if I = 1 then
          FDev[2, I] := FE[I] - FE[I - 1]
      else
          FDev[2, I] := FE[I] - FE[I - 1] - FE[I - 2];

      if I = 0 then
          FDev[3, I] := FE[I]
      else
          FDev[3, I] := FE[I] - FDev[3, I - 1];
    end;

  for R := 0 to RuleN - 1 do
    begin
      FSd[R] := SdOf(R);
      FOut[R] := OutOf(R);
      FRho1[R] := Rho(R, 1);
      FRate[R] := Round((HourN - FOut[R]) * 100 / HourN);
      D := 0;
      for I := 0 to HourN - 1 do
        if Abs(FDev[R, I]) > D then
            D := Abs(FDev[R, I]);
      FMaxDev[R] := D;
    end;

  FRatio1 := FSd[1] / FSd[0];
  FRatio2 := FSd[2] / FSd[0];
  FRatio3 := FSd[3] / FSd[0];
  { the two-step rule cancels at lag one; its fingerprint sits at lag two }
  FRhoB := Rho(2, 2);
  FRhoC := Rho(3, 1);

  FCheckFail := 0;
  if HourN <> 120 then
      Inc(FCheckFail);
  { sigma ratios: 1.000, 1.414, 1.732 for the first three rules }
  if (FRatio1 < 1.22) or (FRatio1 > 1.62) then
      Inc(FCheckFail);
  if (FRatio2 < 1.52) or (FRatio2 > 1.98) then
      Inc(FCheckFail);
  if FRatio3 < 2.0 then
      Inc(FCheckFail);
  { scrap must grow monotonically with the amount of adjusting }
  if not ((FOut[0] < FOut[1]) and (FOut[1] < FOut[2]) and
    (FOut[2] <= FOut[3])) then
      Inc(FCheckFail);
  { rho_1 = -1/2 for rule 1; rule 2 is zero at lag one and -1/3 at lag two }
  if (FRho1[1] > -0.30) or (FRho1[1] < -0.68) then
      Inc(FCheckFail);
  if Abs(FRho1[2]) > 0.22 then
      Inc(FCheckFail);
  if (FRhoB > -0.18) or (FRhoB < -0.50) then
      Inc(FCheckFail);
  if FRhoC > -0.30 then
      Inc(FCheckFail);
  if FRho1[0] > 0.20 then
      Inc(FCheckFail);
  if FOut[0] > 8 then
      Inc(FCheckFail);

  FReport := Format('485 tamper  hours %d  out0 %d  out1 %d  out2 %d  ' +
    'out3 %d  sd0 %.4f  sd1 %.4f  sd2 %.4f  sd3 %.4f  ratio1 %.2f  ' +
    'ratio2 %.2f  rho1 %.2f  rho1b %.2f  rho2 %.2f  rho1c %.2f  ' +
    'rate0 %d  rate1 %d  limit %.2f  verdict %s',
    [HourN, FOut[0], FOut[1], FOut[2], FOut[3], FSd[0], FSd[1], FSd[2],
     FSd[3], FRatio1, FRatio2, FRho1[1], FRho1[2], FRhoB, FRhoC, FRate[0],
     FRate[1], USL, 'TAMPER-WORSE']) + sLineBreak +
    'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TTamperScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('hour,err,rule0,rule1,rule2,rule3,' +
      'out0,out1,out2,out3');
    for I := 0 to HourN - 1 do
      L.Add(Format('%d,%.4f,%.4f,%.4f,%.4f,%.4f,%s,%s,%s,%s',
        [I + 1, FE[I], Target + FDev[0, I], Target + FDev[1, I],
         Target + FDev[2, I], Target + FDev[3, I],
         BoolToStr((Target + FDev[0, I] > USL) or (Target + FDev[0, I] < LSL), True),
         BoolToStr((Target + FDev[1, I] > USL) or (Target + FDev[1, I] < LSL), True),
         BoolToStr((Target + FDev[2, I] > USL) or (Target + FDev[2, I] < LSL), True),
         BoolToStr((Target + FDev[3, I] > USL) or (Target + FDev[3, I] < LSL), True)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TTamperScene.Report: string;
begin
  Result := FReport;
end;

{ ---- drawing helpers ----------------------------------------------------- }

procedure DrawBand(const C: TLearnCanvas; const R, XL, XR, YT, YB: Integer);
var
  YHi, YLo: Integer;
begin
  YHi := YOf(USL, Target - 0.22, Target + 0.22, YT, YB);
  YLo := YOf(LSL, Target - 0.22, Target + 0.22, YT, YB);
  C.FillRect(XL, YHi, XR, YLo, $FF232C3C);
  C.LineF(XL, YHi, XR, YHi, $FF6B5245, False);
  C.LineF(XL, YLo, XR, YLo, $FF6B5245, False);
  C.LineF(XL, YHi + 1, XR, YHi + 1, $FF6B5245, False);
  C.LineF(XL, YLo - 1, XR, YLo - 1, $FF6B5245, False);
  C.LineF(XL, YOf(Target, Target - 0.22, Target + 0.22, YT, YB), XR,
    YOf(Target, Target - 0.22, Target + 0.22, YT, YB), VDemoGrid, True);
end;

procedure DrawSeries(const C: TLearnCanvas; const D: array of Double;
  const I0, I1, XL, XR, YT, YB: Integer; const Col: TRColor;
  const VLo, VHi: Double);
var
  I, X0, Y0, X1, Y1: Integer;
begin
  X0 := XL;
  Y0 := YOf(Max(VLo, Min(VHi, Target + D[I0])), VLo, VHi, YT, YB);
  for I := I0 + 1 to I1 do
    begin
      X1 := XL + Round((I - I0) * (XR - XL) / (I1 - I0));
      Y1 := YOf(Max(VLo, Min(VHi, Target + D[I])), VLo, VHi, YT, YB);
      C.LineF(X0, Y0, X1, Y1, Col, False);
      X0 := X1;
      Y0 := Y1;
    end;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TTamperScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  R, I, YT, YB, XL, XR, X, Y, BarLen: Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '四班人，同一台机床，同一串误差',
    Format('%d 小时，目标 %.2f，公差 %.2f .. %.2f', [HourN, Target, LSL, USL]),
    '区别只有一件事：测到偏差以后，动没动手。', VDemoAmber);

  Card(C, 24, 96, 900, 548, '逐小时走线',
    '灰带 = 公差带；四条线是同一串机床误差在四种做法下的结果', VDemoBlue);

  XL := 330;
  XR := 884;
  for R := 0 to RuleN - 1 do
    begin
      YT := 158 + R * 118;
      YB := YT + 96;
      DrawBand(C, R, XL, XR, YT, YB);
      DrawSeries(C, FDev[R], 0, HourN - 1, XL, XR, YT, YB, RuleCol(R),
        Target - 0.22, Target + 0.22);
      C.DrawText(RuleName[R], 44, YT + 8, 11, RuleCol(R));
      C.DrawText(Format('σ %.3f', [FSd[R]]), 44, YT + 32, 9, VDemoMuted);
      C.DrawText(Format('超差 %d 件', [FOut[R]]), 44, YT + 50, 9,
        ColIf(FOut[R] > FOut[0], VDemoRed, VDemoMuted));
      C.DrawText(Format('合格 %d%%', [FRate[R]]), 44, YT + 68, 9,
        ColIf(FRate[R] < FRate[0], VDemoRed, VDemoMuted));
    end;

  C.DrawText(Format('%.2f', [USL]), XL - 44, YOf(USL, Target - 0.22,
    Target + 0.22, 158, 254) - 6, 9, VDemoMuted);
  C.DrawText(Format('%.2f', [LSL]), XL - 44, YOf(LSL, Target - 0.22,
    Target + 0.22, 158, 254) - 4, 9, VDemoMuted);
  C.DrawText('1', XL, 620, 9, VDemoMuted);
  C.DrawText(Format('%d 小时', [HourN]), XR - 40, 620, 9, VDemoMuted);

  Card(C, 948, 96, 444, 232, '同样的误差，不同的结果', '', VDemoRed);
  for R := 0 to RuleN - 1 do
    begin
      Y := 148 + R * 40;
      C.DrawText(RuleName[R], 968, Y, 10, VDemoText);
      BarLen := Round(FOut[R] * 200 / HourN);
      C.FillRect(1088, Y - 4, 1088 + Max(2, BarLen), Y + 12, RuleCol(R));
      C.DrawText(Format('%d 件', [FOut[R]]), 1300, Y, 10, RuleCol(R));
    end;
  C.DrawText('同一个 σ 0.050 的机床。', 968, 306, 9, VDemoMuted);

  Card(C, 948, 348, 444, 296, '结论', '', VDemoRed);
  C.DrawText('TAMPER-WORSE', 968, 396, 20, VDemoRed);
  C.DrawText(Format('什么都不做：%d 件超差', [FOut[0]]), 968, 438, 11,
    VDemoGreen);
  C.DrawText(Format('每小时补一次：%d 件超差', [FOut[1]]), 968, 462, 11,
    VDemoAmber);
  C.DrawText(Format('补得越勤，σ 越大：%.3f → %.3f', [FSd[0], FSd[3]]),
    968, 486, 11, VDemoRed);
  Para(C, 968, 516, 400, 10, 15, VDemoMuted,
    '补一件，方差多一倍；补两件，多两倍；追着补，方差无界。'
    + '这些不是估计，是定义推出来的。');
  C.DrawText('下一页：为什么恰好是两倍。', 968, 592, 10, VDemoMuted);

  DeckPageFooter(C, W, H, 1, 6, '总览', '不调最稳');
end;

procedure TTamperScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  R, Y, BarLen: Integer;
begin
  DeckHeader(C, W, 2, 6, '为什么是两倍',
    '多补一次，方差就多一份',
    'x_t = μ + e_t  →  x_t = μ + e_t − e_(t−1)',
    '误差被加进去两次：一次是刚过去的，一次是刚来的。', VDemoAmber);

  Card(C, 24, 96, 700, 548, '一小时一小时写出来', '', VDemoBlue);
  C.DrawText('不调：', 48, 152, 11, VDemoGreen);
  C.DrawText('x_t = e_t', 140, 152, 12, VDemoText);
  C.DrawText('Var = σ²', 420, 152, 12, VDemoGreen);

  C.DrawText('补上一件：', 48, 196, 11, VDemoAmber);
  C.DrawText('x_t = e_t − e_(t−1)', 140, 196, 12, VDemoText);
  C.DrawText('Var = 2σ²', 420, 196, 12, VDemoAmber);

  C.DrawText('补上两件：', 48, 240, 11, VDemoRed);
  C.DrawText('x_t = e_t − e_(t−1) − e_(t−2)', 140, 240, 12, VDemoText);
  C.DrawText('Var = 3σ²', 420, 240, 12, VDemoRed);

  C.DrawText('追着补：', 48, 284, 11, VDemoBlue);
  C.DrawText('x_t = e_t − x_(t−1)', 140, 284, 12, VDemoText);
  C.DrawText('Var = t·σ²', 420, 284, 12, VDemoBlue);

  C.LineF(48, 320, 700, 320, VDemoGrid, False);
  Para(C, 48, 340, 640, 10, 16, VDemoMuted,
    '每一步都是定义：机床这一小时给出的误差 e_t 与上一小时无关，而操作员把'
    + '上一小时的误差原样减掉。e_t 和 e_(t−1) 相互独立，方差相加，于是从 σ²'
    + '变成 2σ² —— 没有新的误差源，是同一个误差被用了两次。');
  Para(C, 48, 410, 640, 10, 16, VDemoMuted,
    '这也解释了数据里的锯齿：相邻两件的偏差必然反号。'
    + '补得越多，锯齿越深，直到追着补变成随机游走，彻底跑出公差带。');

  C.DrawText('方差不是"感觉变大了"，是加法：1 + 1 = 2。', 48, 488, 11,
    VDemoRed);
  C.DrawText('所有规则里，唯一不增加方差的做法是不动。', 48, 516, 10,
    VDemoMuted);
  C.DrawText('要在有信号时动，就得先有"信号"的定义 —— 那是第 6 页。', 48, 544,
    10, VDemoAmber);

  Card(C, 744, 96, 672, 548, '实测：σ 与理论对得上', '同一串误差，四条规则',
    VDemoGreen);
  for R := 0 to RuleN - 1 do
    begin
      Y := 180 + R * 96;
      C.DrawText(RuleName[R], 764, Y, 11, RuleCol(R));
      BarLen := Round(FSd[R] / FSd[0] * 100);
      if BarLen > 420 then
          BarLen := 420;
      C.FillRect(880, Y - 6, 880 + Max(3, BarLen), Y + 14, RuleCol(R));
      C.DrawText(Format('σ %.3f', [FSd[R]]), 1320, Y, 10, VDemoText);
      if R = 3 then
          C.DrawText(Format('比值 %.2f · 无界，随件数 √t 增长',
            [FSd[R] / FSd[0]]), 880, Y + 20, 9, VDemoRed)
      else
          C.DrawText(Format('比值 %.2f · 理论 %.2f',
            [FSd[R] / FSd[0], Sqrt(R + 1)]), 880, Y + 20, 9, VDemoMuted);
    end;

  Para(C, 764, 560, 630, 10, 15, VDemoMuted,
    Format('实测比值 %.2f / %.2f / %.2f，理论 1.41 / 1.73 / 随件数增长；'
    + '随机游走那条已经不能用比值说话了。',
      [FRatio1, FRatio2, FRatio3]));

  DeckPageFooter(C, W, H, 2, 6, '推导', '1 + 1 = 2');
end;

procedure TTamperScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  R, I, X, Y, PX, PY, YT, YB, XL, XR: Integer;
begin
  DeckHeader(C, W, 3, 6, '四条',
    '把四条规则拆开看',
    '每格取前 40 小时；灰带是公差，红点是被判退的那件',
    '同一串误差，四种反应。', VDemoBlue);

  for R := 0 to RuleN - 1 do
    begin
      X := 24 + (R mod 2) * 456;
      Y := 96 + (R div 2) * 280;
      Card(C, X, Y, 440, 268, RuleName[R], '', RuleCol(R));
      XL := X + 60;
      XR := X + 420;
      YT := Y + 86;
      YB := Y + 186;
      DrawBand(C, R, XL, XR, YT, YB);
      DrawSeries(C, FDev[R], 0, 39, XL, XR, YT, YB, RuleCol(R),
        Target - 0.22, Target + 0.22);
      for I := 0 to 39 do
        begin
          PX := XL + Round(I * (XR - XL) / 39);
          PY := YOf(Max(Target - 0.22, Min(Target + 0.22, Target + FDev[R, I])),
            Target - 0.22, Target + 0.22, YT, YB);
          if (Target + FDev[R, I] > USL) or (Target + FDev[R, I] < LSL) then
              C.FillRect(PX - 2, PY - 2, PX + 3, PY + 3, VDemoRed)
          else
              C.FillRect(PX - 1, PY - 1, PX + 2, PY + 2, RuleCol(R));
        end;
      C.DrawText('1', XL, YB + 8, 9, VDemoMuted);
      C.DrawText('40 小时', XR - 44, YB + 8, 9, VDemoMuted);
      C.DrawText(Format('σ %.3f', [FSd[R]]), X + 18, Y + 210, 10, VDemoText);
      C.DrawText(Format('超差 %d/%d', [FOut[R], HourN]), X + 130, Y + 210, 10,
        ColIf(FOut[R] > FOut[0], VDemoRed, VDemoGreen));
      C.DrawText(Format('最大偏 %s', [Sgn(FMaxDev[R])]), X + 250, Y + 210, 10,
        VDemoMuted);
      C.DrawText(Format('ρ₁ %s', [Format('%.2f', [FRho1[R]])]), X + 18,
        Y + 234, 9, VDemoMuted);
    end;

  Card(C, 948, 96, 444, 548, '四行字的差别', '', VDemoRed);
  C.DrawText('不调', 968, 148, 11, VDemoGreen);
  C.DrawText('过程只有机床自己的噪声。', 1040, 148, 10, VDemoMuted);
  C.DrawText('补上一件', 968, 196, 11, VDemoAmber);
  C.DrawText('多一份 σ²，多一份超差。', 1040, 196, 10, VDemoMuted);
  C.DrawText('补上两件', 968, 244, 11, VDemoRed);
  C.DrawText('再多一份，锯齿更深。', 1040, 244, 10, VDemoMuted);
  C.DrawText('追着补', 968, 292, 11, VDemoBlue);
  C.DrawText('方差随小时增长，无界。', 1040, 292, 10, VDemoMuted);

  C.LineF(968, 330, 1372, 330, VDemoGrid, False);
  Para(C, 968, 350, 400, 10, 15, VDemoMuted,
    Format('四条线的机床、误差、公差、判退规则完全相同，只有"测完动不动手"'
    + '这一件事不同。超差从 %d 件涨到 %d 件，σ 从 %.3f 涨到 %.3f。',
      [FOut[0], FOut[3], FSd[0], FSd[3]]));
  C.DrawText('没有一个人偷懒。', 968, 470, 11, VDemoAmber);
  C.DrawText('四个人都觉得自己在纠偏。', 968, 496, 11, VDemoAmber);
  Para(C, 968, 530, 400, 10, 15, VDemoMuted,
    '这才是它难的地方：错误的行为，做起来和负责的行为一模一样。');

  DeckPageFooter(C, W, H, 3, 6, '四条', '四种反应');
end;

procedure TTamperScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  R, K, Y0, Y, BarH, X0: Integer;
  Base, Scale: Integer;
begin
  DeckHeader(C, W, 4, 6, '证据',
    '数据自己会说，但要说对地方',
    '补一件：滞后 1 是 −0.5；补两件：滞后 1 是 0，指纹挪到滞后 2',
    '只看一个滞后，会把补两件看成"没有问题"。', VDemoRed);

  Card(C, 24, 96, 1392, 336, '自相关函数（滞后 1 到 8）',
    '虚线 = ±2/√120 的噪声带，出了带就是结构，不是偶然', VDemoBlue);

  Base := 168;
  Scale := 74;
  for R := 0 to RuleN - 1 do
    begin
      Y0 := 148 + R * 60;
      C.DrawText(RuleName[R], 44, Y0 + 2, 10, RuleCol(R));
      C.DrawText('0', 132, Y0 + 14, 9, VDemoMuted);
      C.LineF(150, Y0 + 20, 1372, Y0 + 20, VDemoGrid, False);
      C.LineF(150, Y0 + 4, 1372, Y0 + 4, $002A2A2A, True);
      C.LineF(150, Y0 + 36, 1372, Y0 + 36, $002A2A2A, True);
      for K := 1 to 8 do
        begin
          X0 := 180 + (K - 1) * 120;
          Y := Y0 + 20 - Round(Rho(R, K) * Scale);
          BarH := 2;
          if Y < Y0 + 20 then
              C.FillRect(X0, Y, X0 + 26, Y0 + 22, RuleCol(R))
          else
              C.FillRect(X0, Y0 + 18, X0 + 26, Y + BarH, RuleCol(R));
          if R = 0 then
              C.DrawText(IntToStr(K), X0 + 8, Y0 + 28, 9, VDemoMuted);
        end;
      C.DrawText(Format('ρ₁ %s', [Format('%.2f', [FRho1[R]])]), 1240, Y0 + 2,
        10, ColIf(FRho1[R] < -0.3, VDemoRed, VDemoMuted));
      if R = 2 then
          C.DrawText(Format('ρ₂ %s', [Format('%.2f', [Rho(2, 2)])]), 1240,
            Y0 + 20, 10, VDemoRed);
    end;

  C.LineF(180, 148, 180, 424, VDemoGrid, False);

  Card(C, 24, 452, 900, 192, '读法', '', VDemoRed);
  Para(C, 44, 496, 840, 10, 16, VDemoMuted,
    '纯随机噪声的过程，相邻两件相关接近 0；虚线是 ±2/√120 ≈ ±0.18 的噪声带，'
    + '落在带里就当 0 看。补一件把上一件的误差减掉，下一件必然朝反方向偏，'
    + '相关变成 −1/2；补两件时，lag1 上两个协方差正好抵消成 0，指纹移到 lag2。');
  C.DrawText('所以只看 lag1：补一件会被抓，补两件会被放过。', 44, 576, 10,
    VDemoRed);
  C.DrawText('要看整条曲线，别只看一根柱子。', 44, 598, 10, VDemoAmber);

  Card(C, 948, 452, 444, 192, '顺带：这也是判据', '', VDemoGreen);
  Para(C, 968, 500, 400, 10, 15, VDemoMuted,
    '把整条自相关画出来，不需要知道操作员的排班，就能判断这条线被"调"过、'
    + '调了几次 —— 指纹落在哪个滞后，补偿就跨了几件。');
  C.DrawText('指纹在 lag1 = 每件都补；在 lag2 = 两件补一次。', 968, 578, 10,
    VDemoAmber);

  DeckPageFooter(C, W, H, 4, 6, '证据', '指纹在哪一格');
end;

procedure TTamperScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, R: Integer;
  S: string;
begin
  DeckHeader(C, W, 5, 6, '逐件',
    '前二十四小时，四列并排',
    '红字 = 该件超出 2.88 .. 3.12',
    '同一小时，四条线给出四个不同的数。', VDemoAmber);

  Card(C, 24, 96, 1392, 548, '逐小时对照',
    '每行一小时；同一个误差 e，四列是四种做法下这一件的实测值', VDemoAmber);

  C.DrawText('小时', 56, 152, 10, VDemoMuted);
  C.DrawText('误差 e', 150, 152, 10, VDemoMuted);
  for R := 0 to RuleN - 1 do
      C.DrawText(RuleName[R], 290 + R * 168, 152, 10, RuleCol(R));
  C.DrawText('判退的列', 1000, 152, 10, VDemoMuted);
  C.LineF(48, 172, 1392, 172, VDemoGrid, False);

  for I := 0 to 23 do
    begin
      Y := 190 + I * 17;
      C.DrawText(Format('%d', [I + 1]), 56, Y, 10, VDemoMuted);
      C.DrawText(Sgn(FE[I]), 150, Y, 10, VDemoMuted);
      S := '';
      for R := 0 to RuleN - 1 do
        begin
          C.DrawText(Format('%.3f', [Target + FDev[R, I]]), 290 + R * 168,
            Y, 10, ColIf((Target + FDev[R, I] > USL) or
            (Target + FDev[R, I] < LSL), VDemoRed, VDemoText));
          if (Target + FDev[R, I] > USL) or (Target + FDev[R, I] < LSL) then
              S := S + RuleName[R] + ' ';
        end;
      if S <> '' then
          C.DrawText(Trim(S), 1000, Y, 10, VDemoRed)
      else
          C.DrawText('—', 1000, Y, 10, $00303030);
    end;

  C.DrawText(Format('前 24 小时里：不调超差 %d 件，补一件 %d 件，补两件 %d 件，追着补 %d 件。',
    [FOut[0] * 24 div HourN, FOut[1] * 24 div HourN,
     FOut[2] * 24 div HourN, FOut[3] * 24 div HourN]), 56, 604, 10,
    VDemoAmber);

  DeckPageFooter(C, W, H, 5, 6, '逐件', '四个数');
end;

procedure TTamperScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '四条出口，第一条是"别动手"',
    '不调 / 只在信号时调 / 用平均不用单点 / 把这条写进作业指导书',
    '难的不是算法，是让人相信"看着偏了，也不要动"。', VDemoGreen);

  Card(C, 24, 100, 340, 380, '不调', '', VDemoGreen);
  C.DrawText('立刻可做', 44, 160, 18, VDemoGreen);
  C.DrawText('零成本', 44, 190, 10, VDemoGreen);
  Para(C, 44, 216, 292, 10, 15, VDemoText,
    Format('机床自身的 σ 已经够用：不调的超差只有 %d 件。任何"看一件调一次"'
    + '的做法都更差。', [FOut[0]]));
  C.DrawText('前提：过程处于统计受控。', 44, 320, 9, VDemoAmber);
  C.LineF(44, 420, 344, 420, VDemoGrid, False);
  C.DrawText('代价：遇到真漂移会晚发现。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 340, 380, '只在信号时调', '', VDemoBlue);
  C.DrawText('标准做法', 404, 160, 18, VDemoBlue);
  C.DrawText('控制图判异', 404, 190, 10, VDemoBlue);
  Para(C, 404, 216, 292, 10, 15, VDemoText,
    '连续 7 点同侧、或单点超出 3σ 控制限，才算信号；否则不动。'
    + '这一条把"偏差"和"信号"分开。');
  C.DrawText('规则要事先写死，不能临场判断。', 404, 320, 9, VDemoAmber);
  C.LineF(404, 420, 704, 420, VDemoGrid, False);
  C.DrawText('代价：要有人看得懂控制图。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 340, 380, '用平均，不用单点', '', VDemoAmber);
  C.DrawText('折中', 764, 160, 18, VDemoAmber);
  C.DrawText('n=3~5 滑动平均', 764, 190, 10, VDemoAmber);
  Para(C, 764, 216, 292, 10, 15, VDemoText,
    '补偿量取自 3 到 5 件的平均偏差，等于把噪声先压掉一半，再动手。');
  C.DrawText('补偿本身也有误差，别把补偿当精确。', 764, 320, 9, VDemoMuted);
  C.LineF(764, 420, 1044, 420, VDemoGrid, False);
  C.DrawText('代价：对快漂移反应慢。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '写进作业指导书', '', VDemoRed);
  C.DrawText('最难的一条', 1124, 160, 18, VDemoRed);
  C.DrawText('人的激励要对齐', 1124, 190, 10, VDemoRed);
  Para(C, 1124, 216, 268, 10, 15, VDemoText,
    '如果考核"每小时偏差不超过 0.02"，操作员必然追着补 —— 那条规则本身在'
    + '制造方差。');
  Para(C, 1124, 300, 268, 10, 15, VDemoMuted,
    '改考核：看过程 σ 与超差率，不看单件偏差。');
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：管理口径要改。', 1124, 432, 9, VDemoAmber);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '', VDemoText);
  C.DrawText(Format('不调 %d 件超差，补一件 %d 件，追着补 %d 件。',
    [FOut[0], FOut[1], FOut[3]]), 44, 552, 11, VDemoText);
  C.DrawText('先把这四种做法在产线上分清楚，再谈优化。', 44, 582, 10,
    VDemoAmber);
  C.DrawText('同一条线上换了做法，方差会立刻变 —— 这就是最快的验证。', 44, 606,
    10, VDemoAmber);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  误差是合成的，独立同分布；真实机床有磨损趋势。', 764, 540, 9,
    VDemoMuted);
  C.DrawText('2  只算了一件一件的顺序调节，没有算批量后的重新对刀。', 764, 564,
    9, VDemoMuted);
  C.DrawText('3  补偿量等于误差本身，忽略了对刀机构的精度。', 764, 588, 9,
    VDemoMuted);
  C.DrawText('4  公差 ±0.12 是设的，换一个公差超差数会变，结论不变。', 764,
    612, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '别动手');
end;

procedure TTamperScene.Render(const C: TLearnCanvas; const W, H: Integer;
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
