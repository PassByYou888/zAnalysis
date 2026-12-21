unit _489_TolStackScene;

{

  489 - three parts, each in tolerance, and one stack that will not fit.

  Three sleeves, each 5.000 mm +-0.05, stacked into a slot 15.050 wide.  The
  stack is 15.000 nominal, so the margin is 0.050 - and nothing else is wrong:
  no burr, no out-of-round, no operator.

  Two hundred assemblies, every part measured on receipt:

      per part sd     about 0.014       Cp 1.2 to 1.3      none out of tol
      stack sd        0.035
      assemblies jam  20 of 200  = 100,000 ppm

  Three ways to predict that, and three different answers:

      worst case   3 x 0.05 = 0.150 > 0.050   "this can never fit"
      RSS          sqrt(3) x sd = 0.025       ->  about 2 percent
      with rho     sqrt(3(1+2 rho)) x sd      ->  about 10 percent

  RSS assumes the three parts are independent.  They are not: one heat lot, one
  shop temperature, one grinder, so the three deviations move together.  For a
  stack that adds (all signs the same) the variance is

      sd^2 = sum sd_i^2 + 2 sum over i<j of rho_ij sd_i sd_j

  and with equal parts and one rho that is 3 sd^2 (1 + 2 rho): at rho = 0.7 the
  stack is 1.6 times wider than RSS says, and that factor is the whole story
  between 2 percent and 10 percent.

  Note the sign: if the requirement is a difference (gap = A - B - C) the same
  positive correlation cancels instead, and the assembly fits better than the
  independent model thinks.  Correlation is not "bad" or "good"; it follows the
  signs of the stack.

  Six layers:
    overview    the histogram of 200 stacks, RSS and correlated curves on it
    why         the covariance term, and two root curves against rho
    curve       jam rate against available margin, three models
    paper       the three incoming inspection sheets and the measured rho
    per unit    twenty-four stacks, part by part, three verdicts each
    exit        measure rho first / signs decide / size the margin on the
                combined sd / keep worst case for safety parts

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _489_TolStackDeck;

const
  Count = 200;
  Nominal = 15.000;
  Margin = 0.050;
  TolP = 0.05;
  SigP = 0.014286;
  RhoD = 0.70;
  BinN = 20;
  RowN = 24;

type
  TTolStackScene = class
  private
    FA: array [0 .. Count - 1] of Double;
    FB: array [0 .. Count - 1] of Double;
    FC: array [0 .. Count - 1] of Double;
    FS: array [0 .. Count - 1] of Double;
    FSdA, FSdB, FSdC: Double;
    FCpA, FCpB, FCpC: Double;
    FRhoAB, FRhoAC, FRhoBC, FRhoMean: Double;
    FSdSum, FSdRss, FSdCor, FPpmRss, FPpmCor, FPpmAct: Double;
    FMarginNeed, FMarginRss, FSdRatio: Double;
    FOutN: Integer;
    FSeed: Cardinal;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    function NCdf(const Z: Double): Double;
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
      if (Take <= MaxC) and (P + Take <= L) and (Text[P + Take] = '%') then
          Inc(Take);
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

function XOf(const V, Lo, Hi: Double; const XL, XR: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(XL);
  Result := XL + Round((V - Lo) / (Hi - Lo) * (XR - XL));
end;

function ColIf(const Cond: Boolean; const Yes, No: TRColor): TRColor;
begin
  if Cond then
      Result := Yes
  else
      Result := No;
end;

function StrIf(const Cond: Boolean; const Yes, No: string): string;
begin
  if Cond then
      Result := Yes
  else
      Result := No;
end;

function Sgn3(const V: Double): string;
begin
  { '%+.3f' comes back empty in this compiler, so the sign is written by hand }
  if V >= 0 then
      Result := '+' + Format('%.3f', [V])
  else
      Result := Format('%.3f', [V]);
end;

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Accent: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 18, Y + 14, 13, VDemoText);
  if Sub <> '' then
      C.DrawText(Sub, X + 18, Y + 38, 10, VDemoMuted);
  C.LineF(X + 18, Y + 58, X + W - 18, Y + 58, VDemoGrid, False);
end;

constructor TTolStackScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($489007);
end;

function TTolStackScene.NextRand: Double;
begin
  FSeed := FSeed xor (FSeed shl 13);
  FSeed := FSeed xor (FSeed shr 17);
  FSeed := FSeed xor (FSeed shl 5);
  Result := (FSeed shr 8) / 16777216;
end;

function TTolStackScene.Gauss(const Sigma: Double): Double;
var
  U1, U2: Double;
begin
  { Box-Muller: summing uniforms would clip the tails this page measures }
  U1 := NextRand;
  if U1 < 1E-9 then
      U1 := 1E-9;
  U2 := NextRand;
  Result := Sigma * Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

function TTolStackScene.NCdf(const Z: Double): Double;
var
  X, T, Y: Double;
begin
  { Abramowitz and Stegun 26.2.17, absolute error below 1.5e-7 }
  X := Abs(Z) / Sqrt(2);
  T := 1 / (1 + 0.3275911 * X);
  Y := 1 - (((((1.061405429 * T - 1.453152027) * T) + 1.421413741) * T
    - 0.284496736) * T + 0.254829592) * T * Exp(-X * X);
  if Z < 0 then
      Result := 0.5 * (1 - Y)
  else
      Result := 0.5 * (1 + Y);
end;

procedure TTolStackScene.Prepare;
var
  I: Integer;
  Common, K, Q, MA, MB, MC: Double;
  SS, SAB, SAC, SBC: Double;
begin
  K := Sqrt(RhoD);
  Q := Sqrt(1 - RhoD);
  FOutN := 0;
  for I := 0 to Count - 1 do
    begin
      Common := Gauss(1);
      FA[I] := SigP * (K * Common + Q * Gauss(1));
      FB[I] := SigP * (K * Common + Q * Gauss(1));
      FC[I] := SigP * (K * Common + Q * Gauss(1));
      { the stack adds: all three signs the same }
      FS[I] := FA[I] + FB[I] + FC[I];
      if FS[I] > Margin then
          Inc(FOutN);
    end;

  MA := 0; MB := 0; MC := 0;
  for I := 0 to Count - 1 do
    begin
      MA := MA + FA[I];
      MB := MB + FB[I];
      MC := MC + FC[I];
    end;
  MA := MA / Count; MB := MB / Count; MC := MC / Count;
  SS := 0; SAB := 0; SAC := 0; SBC := 0;
  for I := 0 to Count - 1 do
    begin
      SS := SS + Sqr(FA[I] - MA) + Sqr(FB[I] - MB) + Sqr(FC[I] - MC);
      SAB := SAB + (FA[I] - MA) * (FB[I] - MB);
      SAC := SAC + (FA[I] - MA) * (FC[I] - MC);
      SBC := SBC + (FB[I] - MB) * (FC[I] - MC);
    end;
  FSdA := 0; FSdB := 0; FSdC := 0;
  for I := 0 to Count - 1 do
    begin
      FSdA := FSdA + Sqr(FA[I] - MA);
      FSdB := FSdB + Sqr(FB[I] - MB);
      FSdC := FSdC + Sqr(FC[I] - MC);
    end;
  FSdA := Sqrt(FSdA / (Count - 1));
  FSdB := Sqrt(FSdB / (Count - 1));
  FSdC := Sqrt(FSdC / (Count - 1));
  FCpA := (2 * TolP) / (6 * FSdA);
  FCpB := (2 * TolP) / (6 * FSdB);
  FCpC := (2 * TolP) / (6 * FSdC);

  FRhoAB := SAB / ((Count - 1) * FSdA * FSdB);
  FRhoAC := SAC / ((Count - 1) * FSdA * FSdC);
  FRhoBC := SBC / ((Count - 1) * FSdB * FSdC);
  FRhoMean := (FRhoAB + FRhoAC + FRhoBC) / 3;

  SS := 0;
  MA := 0;
  for I := 0 to Count - 1 do
      MA := MA + FS[I];
  MA := MA / Count;
  for I := 0 to Count - 1 do
      SS := SS + Sqr(FS[I] - MA);
  FSdSum := Sqrt(SS / (Count - 1));

  FSdRss := SigP * Sqrt(3);
  FSdCor := SigP * Sqrt(3 * (1 + 2 * FRhoMean));
  FSdRatio := FSdSum / FSdRss;
  FPpmRss := 1E6 * (1 - NCdf(Margin / FSdRss));
  FPpmCor := 1E6 * (1 - NCdf(Margin / FSdCor));
  FPpmAct := 1E6 * FOutN / Count;
  { the margin that takes each model down to 1000 ppm (3.09 sigma) }
  FMarginNeed := FSdCor * 3.09;
  FMarginRss := FSdRss * 3.09;
end;

procedure TTolStackScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, B, XL, XR, YT, YB, X, Y, Top, Cnt: Integer;
  Lo, Hi, BinW, MaxC, Den, PX, PY, Z: Double;
  NB: array [0 .. BinN - 1] of Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    Format('三段都合格，两百组装起来 %d 组塞不进', [FOutN]),
    Format('%d 组装配，每段 %.3f ±%.2f，槽宽 %.3f，余量只有 %.3f；每件进厂都量过',
      [Count, 5.0, TolP, Nominal + Margin, Margin]),
    '没有毛刺，没有磕碰，只有三段一起偏。', VDemoRed);

  Card(C, 24, 96, 900, 548, '两百组总长偏差',
    '蓝柱 = 实测；灰线 = 独立假设（RSS）；琥珀线 = 量了相关之后；红线 = 槽口',
    VDemoBlue);

  XL := 84;
  XR := 892;
  YT := 210;
  YB := 520;
  Lo := -0.06;
  Hi := 0.14;
  BinW := (Hi - Lo) / BinN;

  for B := 0 to BinN - 1 do
      NB[B] := 0;
  for I := 0 to Count - 1 do
    begin
      B := Trunc((FS[I] - Lo) / BinW);
      if B < 0 then
          B := 0;
      if B > BinN - 1 then
          B := BinN - 1;
      Inc(NB[B]);
    end;
  MaxC := 1;
  for B := 0 to BinN - 1 do
    if NB[B] > MaxC then
        MaxC := NB[B];
  { the vertical scale is set by the narrowest model, so that curve stays in
    frame: it is the one the picture is arguing against }
  Den := 0.86 * (YB - YT) * (2.5066 * FSdRss);

  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);
  for I := 0 to 4 do
    begin
      X := XOf(Lo + I * 0.05, Lo, Hi, XL, XR);
      C.DrawText(Format('%.2f', [Lo + I * 0.05]), X - 12, YB + 10, 9,
        VDemoMuted);
      C.LineF(X, YB, X, YB - 5, VDemoAxis, False);
    end;

  for B := 0 to BinN - 1 do
    begin
      X := XOf(Lo + B * BinW, Lo, Hi, XL, XR);
      Y := YB - Round((YB - YT) * NB[B] / MaxC);
      Top := XOf(Lo + (B + 1) * BinW, Lo, Hi, XL, XR) - 2;
      C.FillRect(X + 2, Y, Top, YB, $FF3C5566);
    end;

  { the two models drawn at the same vertical scale as the bars }
  PX := XL;
  PY := YB;
  for I := 0 to 160 do
    begin
      Z := Lo + (Hi - Lo) * I / 160;
      X := XOf(Z, Lo, Hi, XL, XR);
      Y := YB - Round(Exp(-0.5 * Sqr(Z / FSdRss)) / (2.5066 * FSdRss) * Den);
      if (I > 0) and (Y < YB) and (Y > YT) and (PY < YB) then
          C.LineF(PX, PY, X, Y, $FF8794A2, False);
      PX := X;
      PY := Y;
    end;
  PX := XL;
  PY := YB;
  for I := 0 to 160 do
    begin
      Z := Lo + (Hi - Lo) * I / 160;
      X := XOf(Z, Lo, Hi, XL, XR);
      Y := YB - Round(Exp(-0.5 * Sqr(Z / FSdCor)) / (2.5066 * FSdCor) * Den);
      if (I > 0) and (Y < YB) and (Y > YT) and (PY < YB) then
          C.LineF(PX, PY, X, Y, VDemoAmber, False);
      PX := X;
      PY := Y;
    end;

  X := XOf(Margin, Lo, Hi, XL, XR);
  C.LineF(X, YT - 10, X, YB, VDemoRed, False);
  C.DrawText(Format('槽口 %.3f', [Margin]), X + 6, YT - 26, 10, VDemoRed);

  C.DrawText(Format('直方图一共 %d 组，红线右边 %d 组 —— 就是装不进去的。',
    [Count, FOutN]), XL, YB + 40, 10, VDemoRed);
  C.DrawText('横轴 = 三段叠起来比 15.000 长出多少（毫米）', XL, YB + 64, 9,
    VDemoMuted);

  Card(C, 948, 96, 444, 262, '三张进厂检验单', '每段两百件，各自都合格', VDemoGreen);
  C.DrawText(Format('A   σ %.4f   Cp %.2f   超差 0', [FSdA, FCpA]),
    968, 158, 10, VDemoText);
  C.DrawText(Format('B   σ %.4f   Cp %.2f   超差 0', [FSdB, FCpB]),
    968, 184, 10, VDemoText);
  C.DrawText(Format('C   σ %.4f   Cp %.2f   超差 0', [FSdC, FCpC]),
    968, 210, 10, VDemoText);
  Para(C, 968, 248, 400, 10, 16, VDemoMuted,
    '三家都按图验收，三家都没超差，三张证书都能签。问题不在零件上。');
  C.DrawText(Format('装配 %d / %d 装不进。', [FOutN, Count]), 968, 306,
    12, VDemoRed);

  Card(C, 948, 372, 444, 272, '三种算法，三个答案', '', VDemoAmber);
  C.DrawText('最坏情况  3 × 0.05 = 0.150 > 0.050', 968, 424, 10, VDemoMuted);
  C.DrawText('           判"永远装不进"', 968, 444, 9, VDemoMuted);
  C.DrawText(Format('RSS      σ %.4f  →  %.1f%%', [FSdRss, FPpmRss / 10000]),
    968, 474, 10, VDemoText);
  C.DrawText(Format('相关     σ %.4f  →  %.1f%%', [FSdCor, FPpmCor / 10000]),
    968, 502, 10, VDemoAmber);
  C.DrawText(Format('实测     %d 组  →  %.1f%%', [FOutN, FPpmAct / 10000]),
    968, 530, 11, VDemoRed);
  C.DrawText(Format('RSS 少算了 %.1f 倍。', [FPpmAct / Max(1E-6, FPpmRss)]),
    968, 572, 10, VDemoRed);

  DeckPageFooter(C, W, H, 1, 6, '总览', '三段都合格');
end;

procedure TTolStackScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, XL, XR, YT, YB, X, Y, PX, PY: Integer;
  R, Up, Dn: Double;
begin
  DeckHeader(C, W, 2, 6, '为什么',
    '方差不是相加，是相加再加协方差',
    '三段一起偏：同炉料、同车间温度、同一台磨床',
    '相关不是坏事，它跟着符号走。', VDemoAmber);

  Card(C, 24, 96, 660, 400, '叠加的方差', '', VDemoBlue);
  C.DrawText('σΣ² = Σσi² + 2·Σ(i<j) ρij·σi·σj', 48, 152, 13, VDemoText);
  C.DrawText('三段等 σ、同一个 ρ：  σΣ² = 3σ²(1 + 2ρ)', 48, 186, 12,
    VDemoAmber);
  C.LineF(48, 214, 660, 214, VDemoGrid, False);
  Para(C, 48, 232, 596, 11, 17, VDemoText,
    '零件独立时 ρ = 0，方差直接相加，σΣ = 1.73σ。零件一起偏时 ρ = 1，'
    + '三段完全同向，σΣ = 3σ —— 方差是九倍。');
  C.DrawText(Format('本批 σ = %.4f，ρ = %.2f → 解析 σΣ = %.4f（RSS 是 %.4f）',
    [SigP, FRhoMean, FSdCor, FSdRss]), 48, 302, 10, VDemoAmber);
  Para(C, 48, 336, 596, 10, 16, VDemoMuted,
    '为什么同向：同炉料热膨胀一样，同车间温度一样，同台磨床砂轮磨损一样。'
    + '这三个"一样"就是 ρ。');
  C.DrawText(Format('实测 σΣ = %.4f，比 RSS 宽 %.2f 倍。', [FSdSum, FSdRatio]),
    48, 410, 10, VDemoRed);

  Card(C, 708, 96, 708, 400, 'σΣ / σ 对 ρ：两条曲线，两个符号',
    '琥珀 = 三段相加（A+B+C）；灰 = 三段相减（A−B−C）', VDemoAmber);

  XL := 790;
  XR := 1370;
  YT := 210;
  YB := 440;
  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);
  for I := 0 to 4 do
    begin
      Y := YOf(1.0 + I * 0.5, 1.0, 3.0, YT, YB);
      C.LineF(XL, Y, XR, Y, VDemoGrid, False);
      C.DrawText(Format('%.1f', [1.0 + I * 0.5]), 756, Y - 6, 9, VDemoMuted);
      X := XOf(I * 0.25, 0, 1, XL, XR);
      C.DrawText(Format('%.2f', [I * 0.25]), X - 10, YB + 10, 9, VDemoMuted);
    end;

  PX := XL;
  PY := YOf(Sqrt(3), 1.0, 3.0, YT, YB);
  for I := 1 to 80 do
    begin
      R := I / 80;
      Up := Sqrt(3 * (1 + 2 * R));
      X := XOf(R, 0, 1, XL, XR);
      Y := YOf(Up, 1.0, 3.0, YT, YB);
      C.LineF(PX, PY, X, Y, VDemoAmber, False);
      PX := X;
      PY := Y;
    end;
  PX := XL;
  PY := YOf(Sqrt(3), 1.0, 3.0, YT, YB);
  for I := 1 to 80 do
    begin
      R := I / 80;
      Dn := Sqrt(3 - 2 * R);
      X := XOf(R, 0, 1, XL, XR);
      Y := YOf(Dn, 1.0, 3.0, YT, YB);
      C.LineF(PX, PY, X, Y, $FF8794A2, False);
      PX := X;
      PY := Y;
    end;

  X := XOf(FRhoMean, 0, 1, XL, XR);
  C.LineF(X, YT, X, YB, VDemoRed, False);
  C.DrawText(Format('ρ̂ = %.2f', [FRhoMean]), X + 8, YT + 6, 9, VDemoRed);
  C.DrawText('相加：1.73 → 3.00', XL + 10, YOf(2.95, 1.0, 3.0, YT, YB), 9,
    VDemoAmber);
  C.DrawText('相减：1.73 → 1.00', XL + 10, YOf(1.16, 1.0, 3.0, YT, YB), 9,
    $FF8794A2);

  Card(C, 24, 512, 1392, 132, '一句话', '', VDemoRed);
  C.DrawText('RSS 的分母里没有 ρ；同炉同温同机床的三段，ρ 不会等于 0。', 44, 556,
    12, VDemoText);
  C.DrawText(Format('本例 ρ̂ = %.2f，σΣ 从 %.4f 变成 %.4f，干涉率从 %.1f%% 变成 %.1f%%。',
    [FRhoMean, FSdRss, FSdSum, FPpmRss / 10000, FPpmAct / 10000]), 44, 588,
    11, VDemoRed);

  DeckPageFooter(C, W, H, 2, 6, '为什么', '协方差那一项');
end;

procedure TTolStackScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, XL, XR, YT, YB, X, Y, PX, PY: Integer;
  M, Ppm, Lg, Sd: Double;

  function JamPpm(const MM, ASd: Double): Double;
  var
    Z: Double;
  begin
    Z := 1E6 * (1 - NCdf(MM / ASd));
    if Z < 1 then
        Z := 1;
    Result := Z;
  end;

begin
  DeckHeader(C, W, 3, 6, '曲线',
    '余量留多少，取决于你信哪个 σ',
    '横轴 = 槽比总长多出多少（毫米），纵轴 = 装不进的比率（对数）',
    '同一张图，三条线，三个采购决定。', VDemoRed);

  Card(C, 24, 96, 1392, 400, '干涉率对余量',
    '琥珀 = 相关模型；灰 = RSS；暗红 = 最坏情况（阶跃）', VDemoAmber);

  XL := 130;
  XR := 1340;
  YT := 190;
  YB := 430;
  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);
  for I := 0 to 6 do
    begin
      Y := YOf(I, 0, 6, YT, YB);
      C.LineF(XL, Y, XR, Y, VDemoGrid, False);
      case I of
        0: C.DrawText('1', 106, Y - 6, 9, VDemoMuted);
        1: C.DrawText('10', 100, Y - 6, 9, VDemoMuted);
        2: C.DrawText('100', 94, Y - 6, 9, VDemoMuted);
        3: C.DrawText('1k', 100, Y - 6, 9, VDemoMuted);
        4: C.DrawText('10k', 94, Y - 6, 9, VDemoMuted);
        5: C.DrawText('100k', 88, Y - 6, 9, VDemoMuted);
        6: C.DrawText('1M', 100, Y - 6, 9, VDemoMuted);
      end;
      if I <= 5 then
        begin
          X := XOf(I * 0.03, 0, 0.15, XL, XR);
          C.DrawText(Format('%.2f', [I * 0.03]), X - 10, YB + 10, 9,
            VDemoMuted);
        end;
    end;

  PX := XL;
  PY := YB;
  for I := 1 to 120 do
    begin
      M := 0.15 * I / 120;
      Ppm := JamPpm(M, FSdCor);
      Lg := Ln(Ppm) / Ln(10);
      X := XOf(M, 0, 0.15, XL, XR);
      Y := YOf(Lg, 0, 6, YT, YB);
      C.LineF(PX, PY, X, Y, VDemoAmber, False);
      PX := X;
      PY := Y;
    end;
  PX := XL;
  PY := YB;
  for I := 1 to 120 do
    begin
      M := 0.15 * I / 120;
      Ppm := JamPpm(M, FSdRss);
      Lg := Ln(Ppm) / Ln(10);
      X := XOf(M, 0, 0.15, XL, XR);
      Y := YOf(Lg, 0, 6, YT, YB);
      C.LineF(PX, PY, X, Y, $FF8794A2, False);
      PX := X;
      PY := Y;
    end;

  { the worst case is a step: 100 percent until the margin reaches 3 tol }
  C.LineF(XL, YT, XOf(3 * TolP, 0, 0.15, XL, XR), YT, $FF7A3B32, False);
  C.LineF(XOf(3 * TolP, 0, 0.15, XL, XR), YT, XOf(3 * TolP, 0, 0.15, XL, XR),
    YB, $FF7A3B32, True);
  C.DrawText('最坏情况 100%（余量 < 0.15）',
    XOf(3 * TolP, 0, 0.15, XL, XR) - 190, YT + 12, 9, $FF7A3B32);

  X := XOf(Margin, 0, 0.15, XL, XR);
  C.LineF(X, YT, X, YB, VDemoRed, False);
  C.DrawText(Format('余量 %.3f', [Margin]), X + 8, YB - 24, 9, VDemoRed);
  C.DrawText(Format('实测 %.1f%%', [FPpmAct / 10000]), X + 8,
    YOf(Ln(Max(1.0, FPpmAct)) / Ln(10), 0, 6, YT, YB) - 18, 9, VDemoRed);
  C.DrawText(Format('RSS %.1f%%', [FPpmRss / 10000]),
    XOf(0.078, 0, 0.15, XL, XR),
    YOf(Ln(Max(1.0, JamPpm(0.078, FSdRss))) / Ln(10), 0, 6, YT, YB) - 16, 9,
    $FF8794A2);

  Card(C, 24, 512, 700, 132, 'RSS 说 0.050 够', '', VDemoMuted);
  C.DrawText(Format('按 RSS，余量留到 %.3f 就压到 1000 ppm；现在是 %.1f%%。',
    [FMarginRss, FPpmRss / 10000]), 44, 556, 10, VDemoText);
  C.DrawText('按这个数去签采购单，签完就知道错了。', 44, 588, 10, VDemoMuted);

  Card(C, 744, 512, 672, 132, '相关说 0.050 不够', '', VDemoAmber);
  C.DrawText(Format('要压到 1000 ppm，余量得留到 %.3f —— 比现在多 %.0f%%。',
    [FMarginNeed, 100 * (FMarginNeed / Margin - 1)]), 764, 556, 10, VDemoText);
  C.DrawText('要么放开槽，要么收紧三段公差。', 764, 588, 10, VDemoAmber);

  DeckPageFooter(C, W, H, 3, 6, '曲线', '三个采购决定');
end;

procedure TTolStackScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, X: Integer;
begin
  DeckHeader(C, W, 4, 6, '证书',
    '三张检验单都合格，缺的是那张相关矩阵',
    '每段两百件的实测 σ 与 Cp；下面是三段之间的相关系数',
    '没有人造假，只是没人量过 ρ。', VDemoGreen);

  Card(C, 24, 96, 660, 468, '进厂检验（每段 200 件）', '公差 ±0.05，判据 Cp ≥ 1.00',
    VDemoGreen);
  C.DrawText('件', 56, 180, 10, VDemoMuted);
  C.DrawText('名义', 130, 180, 10, VDemoMuted);
  C.DrawText('实测 σ', 240, 180, 10, VDemoMuted);
  C.DrawText('Cp', 380, 180, 10, VDemoMuted);
  C.DrawText('超差', 480, 180, 10, VDemoMuted);
  C.DrawText('结论', 570, 180, 10, VDemoMuted);
  C.LineF(48, 200, 660, 200, VDemoGrid, False);

  C.DrawText('A', 56, 222, 11, VDemoText);
  C.DrawText('5.000', 130, 222, 11, VDemoText);
  C.DrawText(Format('%.4f', [FSdA]), 240, 222, 11, VDemoText);
  C.DrawText(Format('%.2f', [FCpA]), 380, 222, 11, VDemoGreen);
  C.DrawText('0', 480, 222, 11, VDemoGreen);
  C.DrawText('合格', 570, 222, 11, VDemoGreen);

  C.DrawText('B', 56, 258, 11, VDemoText);
  C.DrawText('5.000', 130, 258, 11, VDemoText);
  C.DrawText(Format('%.4f', [FSdB]), 240, 258, 11, VDemoText);
  C.DrawText(Format('%.2f', [FCpB]), 380, 258, 11, VDemoGreen);
  C.DrawText('0', 480, 258, 11, VDemoGreen);
  C.DrawText('合格', 570, 258, 11, VDemoGreen);

  C.DrawText('C', 56, 294, 11, VDemoText);
  C.DrawText('5.000', 130, 294, 11, VDemoText);
  C.DrawText(Format('%.4f', [FSdC]), 240, 294, 11, VDemoText);
  C.DrawText(Format('%.2f', [FCpC]), 380, 294, 11, VDemoGreen);
  C.DrawText('0', 480, 294, 11, VDemoGreen);
  C.DrawText('合格', 570, 294, 11, VDemoGreen);

  C.LineF(48, 326, 660, 326, VDemoGrid, False);

  { the only evidence a certificate carries: two hundred dots inside the band }
  C.FillRect(130, 340, 306, 508, $FF2C3D56);
  C.LineF(130, 340, 306, 340, $FF8A7259, False);
  C.LineF(130, 508, 306, 508, $FF8A7259, False);
  C.LineF(130, 340, 130, 508, $FF8A7259, False);
  C.LineF(306, 340, 306, 508, $FF8A7259, False);
  C.LineF(XOf(-0.05, -0.05, 0.05, 130, 306), YOf(-0.05, -0.05, 0.05, 340, 508),
    XOf(0.05, -0.05, 0.05, 130, 306), YOf(0.05, -0.05, 0.05, 340, 508),
    $FF8794A2, False);
  C.DrawText('A 偏差', 196, 512, 9, VDemoMuted);
  C.DrawText('B', 112, 424, 9, VDemoMuted);
  for I := 0 to Count - 1 do
    begin
      X := XOf(FA[I], -0.05, 0.05, 130, 306);
      C.FillRect(X - 1, YOf(FB[I], -0.05, 0.05, 340, 508) - 1, X + 1,
        YOf(FB[I], -0.05, 0.05, 340, 508) + 1, VDemoBlue);
    end;

  Para(C, 340, 352, 296, 11, 18, VDemoText,
    '把 A 和 B 的偏差画在一起：两百个点不是一团圆，是一条斜带。');
  Para(C, 340, 424, 296, 10, 16, VDemoMuted,
    '证书只证明每个点都在框内，从不问这条带子有多斜。斜度就是 ρ，它决定三段叠起来'
    + '的散布是 1.7 倍还是 3.3 倍。');
  C.DrawText(Format('A-B %.2f   B-C %.2f   A-C %.2f', [FRhoAB, FRhoBC,
    FRhoAC]), 340, 500, 11, VDemoAmber);
  Card(C, 708, 96, 708, 468, '相关矩阵（同一批 200 组）',
    '从数据里量出来的，不是假设的', VDemoAmber);
  C.FillRect(800, 176, 1030, 348, VDemoPanelAlt);
  C.DrawText('A', 860, 192, 10, VDemoMuted);
  C.DrawText('B', 930, 192, 10, VDemoMuted);
  C.DrawText('C', 1000, 192, 10, VDemoMuted);
  C.DrawText('A', 770, 236, 10, VDemoMuted);
  C.DrawText('B', 770, 280, 10, VDemoMuted);
  C.DrawText('C', 770, 324, 10, VDemoMuted);

  C.DrawText('1.00', 844, 236, 11, VDemoMuted);
  C.DrawText('1.00', 914, 280, 11, VDemoMuted);
  C.DrawText('1.00', 984, 324, 11, VDemoMuted);
  C.DrawText(Format('%.2f', [FRhoAB]), 844, 280, 11, VDemoRed);
  C.DrawText(Format('%.2f', [FRhoAB]), 914, 236, 11, VDemoRed);
  C.DrawText(Format('%.2f', [FRhoAC]), 844, 324, 11, VDemoRed);
  C.DrawText(Format('%.2f', [FRhoAC]), 984, 236, 11, VDemoRed);
  C.DrawText(Format('%.2f', [FRhoBC]), 914, 324, 11, VDemoRed);
  C.DrawText(Format('%.2f', [FRhoBC]), 984, 280, 11, VDemoRed);

  C.DrawText(Format('平均 ρ̂ = %.2f', [FRhoMean]), 1060, 232, 14, VDemoAmber);
  C.DrawText('设计时按 0 取，', 1060, 272, 10, VDemoMuted);
  C.DrawText(Format('实际 %.2f，', [FRhoMean]), 1060, 292, 10, VDemoMuted);
  C.DrawText(Format('σΣ 大 %.1f 倍。', [FSdCor / FSdRss]), 1060, 312, 10,
    VDemoAmber);

  Para(C, 748, 372, 600, 10, 16, VDemoMuted,
    '量 ρ 很便宜：一段时间的进厂数据，按批对齐，算三个相关系数就行。'
    + '比它贵的，是装不进去的那几十条线。');

  C.DrawText(Format('装配 200 组，装不进 %d 组。', [FOutN]), 748, 520, 11,
    VDemoRed);

  Para(C, 748, 448, 620, 10, 16, VDemoMuted,
    'ρ 不是常数：换料、换机床、换班次都会变。它得每批量一次，'
    + '不能在设计文件里写死一个 0。');

  Card(C, 24, 580, 1392, 84, '一句话', '', VDemoGreen);
  C.DrawText('三张证书证明"每段都稳"，相关系数证明"三段一起偏"——装不上的那条线，缺的是后者。',
    44, 614, 12, VDemoText);

  DeckPageFooter(C, W, H, 4, 6, '证书', '缺的是 ρ');
end;

procedure TTolStackScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, Shown: Integer;
  RssOk: Boolean;
begin
  DeckHeader(C, W, 5, 6, '逐件',
    '前二十四组，一件一件摆出来',
    '每行三段的偏差、总长、余量；三种算法各自的判定',
    'RSS 判"过"的那些组，实测常常是红的。', VDemoAmber);

  Card(C, 24, 96, 1392, 548, '前二十四组装配',
    '红底 = 实测装不进；RSS 列按 ±2.5σ_rss 判，相关列按 ±1.2σΣ 判', VDemoAmber);

  C.DrawText('组', 56, 166, 10, VDemoMuted);
  C.DrawText('A', 130, 166, 10, VDemoMuted);
  C.DrawText('B', 240, 166, 10, VDemoMuted);
  C.DrawText('C', 350, 166, 10, VDemoMuted);
  C.DrawText('总长偏差', 460, 166, 10, VDemoMuted);
  C.DrawText('比槽口', 620, 166, 10, VDemoMuted);
  C.DrawText('RSS 判', 780, 166, 10, VDemoMuted);
  C.DrawText('相关判', 920, 166, 10, VDemoMuted);
  C.DrawText('实测', 1060, 166, 10, VDemoMuted);
  C.DrawText('占 σΣ 几倍', 1150, 166, 10, VDemoMuted);
  C.LineF(48, 188, 1392, 188, VDemoGrid, False);

  Shown := 0;
  for I := 0 to RowN - 1 do
    begin
      Y := 200 + I * 17;
      if FS[I] > Margin then
        begin
          C.FillRect(48, Y - 3, 1392, Y + 15, $FF3A2323);
          Inc(Shown);
        end;
      C.DrawText(IntToStr(I + 1), 56, Y, 9, VDemoMuted);
      C.DrawText(Sgn3(FA[I]), 130, Y, 9, VDemoText);
      C.DrawText(Sgn3(FB[I]), 240, Y, 9, VDemoText);
      C.DrawText(Sgn3(FC[I]), 350, Y, 9, VDemoText);
      C.DrawText(Sgn3(FS[I]), 460, Y, 9,
        ColIf(FS[I] > Margin, VDemoRed, VDemoText));
      C.DrawText(Sgn3(Margin - FS[I]), 620, Y, 9,
        ColIf(FS[I] > Margin, VDemoRed, VDemoMuted));
      RssOk := FS[I] < 2.5 * FSdRss;
      C.DrawText(StrIf(RssOk, '过', '悬'), 780, Y, 9,
        ColIf(RssOk, VDemoGreen, VDemoMuted));
      C.DrawText(StrIf(FS[I] < 1.2 * FSdCor, '过', '悬'), 920, Y, 9,
        ColIf(FS[I] < 1.2 * FSdCor, VDemoGreen, VDemoMuted));
      C.DrawText(StrIf(FS[I] > Margin, '卡', '进'), 1060, Y, 9,
        ColIf(FS[I] > Margin, VDemoRed, VDemoGreen));
      C.DrawText(Format('%.2f', [FS[I] / FSdCor]), 1150, Y, 9, VDemoMuted);
    end;

  if (RowN > 0) and (FS[0] > Margin) then
      C.DrawText('第一组就卡住了：三段都只偏了 1.5 个 σ 以内。', 56, 620, 10,
        VDemoRed)
  else
      C.DrawText(Format('二十四组里实测卡住 %d 组。', [Shown]), 56, 620, 10,
        VDemoRed);

  DeckPageFooter(C, W, H, 5, 6, '逐件', '一件一件对');
end;

procedure TTolStackScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '先量 ρ，再看符号，最后才谈公差',
    '同炉同温同机床 → ρ 不为 0；相加的叠加放大它，相减的叠加抵消它',
    '问题不在公差大小，在算法里少了那一项。', VDemoRed);

  Card(C, 24, 100, 340, 380, '先量 ρ', '', VDemoAmber);
  C.DrawText('立刻可做', 44, 160, 18, VDemoAmber);
  C.DrawText('一次进厂数据就够', 44, 190, 10, VDemoAmber);
  Para(C, 44, 216, 292, 10, 15, VDemoText,
    '按批对齐三段实测值，算三个相关系数。同炉料、同车间、同机床，ρ 通常落在'
    + ' 0.5 到 0.9 之间。');
  C.DrawText(Format('本批 ρ̂ = %.2f。', [FRhoMean]), 44, 330, 10, VDemoAmber);
  C.LineF(44, 420, 344, 420, VDemoGrid, False);
  C.DrawText('代价：一次数据整理。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 340, 380, '看符号', '', VDemoBlue);
  C.DrawText('治本', 404, 160, 18, VDemoBlue);
  C.DrawText('相加才放大', 404, 190, 10, VDemoBlue);
  Para(C, 404, 216, 292, 10, 15, VDemoText,
    '叠长、叠高、叠厚这类同号叠加，正相关让 σΣ 从 1.73σ 涨到 3σ。'
    + '间隙、壁厚这类一正一负的差，正相关反而让它变小。');
  C.DrawText('先看符号，再决定要不要管 ρ。', 404, 336, 10, VDemoBlue);
  C.LineF(404, 420, 684, 420, VDemoGrid, False);
  C.DrawText('代价：一张叠加链的符号表。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 340, 380, '按合并 σ 定余量', '', VDemoGreen);
  C.DrawText('细节', 764, 160, 18, VDemoGreen);
  C.DrawText('σΣ 用实测的', 764, 190, 10, VDemoGreen);
  Para(C, 764, 216, 292, 10, 15, VDemoText,
    '拿两百组的实测 σΣ，直接查 ppm 定余量。本批要 1000 ppm，余量得留到'
    + ' 0.12 上下，是现在的两倍多。');
  C.DrawText(Format('现在 %.3f，需要 %.3f。', [Margin, FMarginNeed]), 764, 336,
    10, VDemoGreen);
  C.LineF(764, 420, 1044, 420, VDemoGrid, False);
  C.DrawText('代价：槽要改，或公差收三成。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '最坏情况留给安全件', '', VDemoRed);
  C.DrawText('最难的一条', 1124, 160, 18, VDemoRed);
  C.DrawText('别拿它当唯一判据', 1124, 190, 10, VDemoRed);
  Para(C, 1124, 216, 268, 10, 15, VDemoText,
    '3 × 0.05 判所有装配，等于把每条线都判死：本例直接判 100% 装不进，'
    + '而实际是 10%。');
  Para(C, 1124, 306, 268, 10, 15, VDemoMuted,
    '安全件、单点失效、人身风险：用它。批量配合：用统计法。');
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：两套判据要写清适用面。', 1124, 432, 9, VDemoAmber);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '', VDemoText);
  C.DrawText(Format('三张进厂单都合格，装配 %d/%d 卡住 —— 责任不在供应商。',
    [FOutN, Count]), 44, 552, 11, VDemoText);
  C.DrawText('先放开槽 0.07，或把三段公差各收 0.02，二选一。', 44, 582, 10,
    VDemoAmber);
  C.DrawText('同时把 ρ 写进设计输入：下次算叠加，别再当 0。', 44, 606, 10,
    VDemoRed);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  三段按一元共因建模（同炉同温），真实还有二阶交互。', 764, 534,
    9, VDemoMuted);
  C.DrawText('2  ρ 按常数 0.7 生成，实际会随批次与环境变。', 764, 558, 9,
    VDemoMuted);
  C.DrawText('3  尺寸按正态，真实有偏态与截尾（超差件被挑走）。', 764, 582, 9,
    VDemoMuted);
  C.DrawText('4  两百组是小样本，ρ̂ 的置信区间约 ±0.06。', 764, 606, 9,
    VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '先量 ρ');
end;

procedure TTolStackScene.Render(const C: TLearnCanvas; const W, H: Integer;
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

procedure TTolStackScene.WriteCsv(const AFile: string);
var
  I: Integer;
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add('asm,a,b,c,sum,margin,jam');
    for I := 0 to Count - 1 do
        L.Add(Format('%d,%.5f,%.5f,%.5f,%.5f,%.5f,%d',
          [I + 1, FA[I], FB[I], FC[I], FS[I], Margin - FS[I],
           Ord(FS[I] > Margin)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TTolStackScene.Report: string;
var
  Fail: Integer;
  S: string;

  procedure Chk(const Name: String; const Ok: Boolean; const Note: String);
  begin
    if Ok then
        S := S + 'PASS ' + Name + '  ' + Note + #13#10
    else
      begin
        S := S + 'FAIL ' + Name + '  ' + Note + #13#10;
        Inc(Fail);
      end;
  end;

begin
  Fail := 0;
  S := '';
  Chk('parts', (FCpA > 0.95) and (FCpA < 1.45) and (FCpB > 0.95) and
    (FCpB < 1.45) and (FCpC > 0.95) and (FCpC < 1.45),
    Format('three parts, Cp %.2f %.2f %.2f', [FCpA, FCpB, FCpC]));
  Chk('rho', (FRhoMean > 0.45) and (FRhoMean < 0.85),
    Format('measured rho %.2f', [FRhoMean]));
  Chk('sum-sd', (FSdSum > 0.028) and (FSdSum < 0.045),
    Format('stack sd %.4f against rss %.4f', [FSdSum, FSdRss]));
  Chk('rss-model', (FPpmRss > 12000) and (FPpmRss < 40000),
    Format('rss predicts %.0f ppm', [FPpmRss]));
  Chk('cor-model', (FPpmCor > 50000) and (FPpmCor < 160000),
    Format('correlated predicts %.0f ppm', [FPpmCor]));
  Chk('jammed', (FOutN >= 14) and (FOutN <= 26),
    Format('%d of %d stacks jam', [FOutN, Count]));
  Chk('ratio', FPpmAct / Max(1, FPpmRss) >= 3.0,
    Format('measured is %.1f x the rss prediction',
      [FPpmAct / Max(1, FPpmRss)]));
  Chk('margin-need', (FMarginNeed > 0.10) and (FMarginNeed < 0.14),
    Format('1000 ppm needs %.3f of margin', [FMarginNeed]));
  S := S + Format('489 tolstack parts 3 count %d sda %.5f sdb %.5f sdc %.5f '
    + 'cpa %.2f cpb %.2f cpc %.2f rho %.3f ssum %.5f srss %.5f scor %.5f '
    + 'ppmrss %.0f ppmcor %.0f ppmact %.0f out %d margin %.3f verdict %s',
    [Count, FSdA, FSdB, FSdC, FCpA, FCpB, FCpC, FRhoMean, FSdSum, FSdRss,
     FSdCor, FPpmRss, FPpmCor, FPpmAct, FOutN, Margin, 'RSS-BLIND']) + #13#10;
  S := S + Format('TOTAL_FAIL=%d', [Fail]) + #13#10;
  Result := S;
end;

end.
