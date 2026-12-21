unit _488_WindowScene;

{

  488 - the same 2400 pieces, two sampler forms, two capability numbers.

  A lathe runs to 3.00 mm, tolerance +-0.12, one piece every two minutes for
  eighty hours.  The spindle is steady: piece to piece noise sd = 0.020.  On top
  of that the whole machine breathes - a four hour thermal cycle, amplitude
  0.045 - so every piece carries

      x(t) = eps + A sin(2 pi t / T + phi),   eps ~ N(0, 0.020^2)

  Nothing here is a defect.  There is no drift to a target, no tool offset, no
  operator.  There is only a periodic wander that never leaves the tolerance.

  Now cut the same pieces into subgroups, two ways:

      sampler A   5 pieces per subgroup   (10 minutes)   Cp = 1.99
      sampler B   100 pieces per subgroup (3h20m)        Cp = 1.07

  Both numbers are computed correctly from the same 2400 pieces.  The within
  subgroup sd is not a property of the machine; it is a property of the window:

      sd_w(n)^2 = sd_eps^2 + (A^2/2) [ 1 - sinc^2(pi f w) ],  w = n dt, f = 1/T

  because the average of a sinusoid over a window of width w has variance
  (A^2/2)(1 - sinc^2).  Short windows see the noise; long windows see the
  breathing.  At w = T the bracket saturates at 1 and no subgroup size can make
  the number worse - the floor is

      Cp(floor) = tol / (6 sqrt(sd_eps^2 + A^2/2)) = 1.06

  Six layers:
    overview    eighty hours of pieces, and the two windows drawn to scale
    why         the window-average variance, and what sinc does to it
    curve       Cp against window length: it falls, then it stops falling
    two         the two certificates, side by side, same lot
    per group   twelve windows of one hundred: sd(100) next to sd(5) of the
                same pieces
    exit        write the sampler form / keep the window under a tenth of the
                cycle / use s not R / report the interval

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _488_WindowDeck;

const
  Count = 2400;
  DeltaMin = 2;
  Tcyc = 240.0;
  Sn = 0.020;
  Amp = 0.045;
  Target = 3.00;
  LSL = 2.88;
  USL = 3.12;
  Tol = 0.12;
  PlanN = 6;
  WinN = 24;

type
  TWindowScene = class
  private
    FV: array [0 .. Count - 1] of Double;
    FSig: array [0 .. PlanN - 1] of Double;
    FCpP: array [0 .. PlanN - 1] of Double;
    FAnal: array [0 .. PlanN - 1] of Double;
    FCpA: array [0 .. PlanN - 1] of Double;
    FW100: array [0 .. WinN - 1] of Double;
    FW5: array [0 .. WinN - 1] of Double;
    FTot, FCpTot, FPhi, FWinRatio, FCrossMin: Double;
    FSeed: Cardinal;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    function PooledSd(const Start, N, K: Integer): Double;
    function AnalyticSd(const N: Integer): Double;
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

const
  PlanList: array [0 .. PlanN - 1] of Integer = (5, 10, 25, 50, 100, 200);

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
end;

constructor TWindowScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($488003);
end;

function TWindowScene.NextRand: Double;
begin
  FSeed := FSeed xor (FSeed shl 13);
  FSeed := FSeed xor (FSeed shr 17);
  FSeed := FSeed xor (FSeed shl 5);
  Result := (FSeed shr 8) / 16777216;
end;

function TWindowScene.Gauss(const Sigma: Double): Double;
var
  U1, U2: Double;
begin
  { Box-Muller: four uniforms summed would clip the tail this page measures }
  U1 := NextRand;
  if U1 < 1E-9 then
      U1 := 1E-9;
  U2 := NextRand;
  Result := Sigma * Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

function TWindowScene.PooledSd(const Start, N, K: Integer): Double;
var
  G, J, Idx: Integer;
  M, SS: Double;
begin
  SS := 0;
  for G := 0 to K - 1 do
    begin
      M := 0;
      for J := 0 to N - 1 do
        begin
          Idx := Start + G * N + J;
          if Idx > Count - 1 then
              Idx := Count - 1;
          M := M + FV[Idx];
        end;
      M := M / N;
      for J := 0 to N - 1 do
        begin
          Idx := Start + G * N + J;
          if Idx > Count - 1 then
              Idx := Count - 1;
          SS := SS + Sqr(FV[Idx] - M);
        end;
    end;
  if K * (N - 1) <= 0 then
      Exit(0);
  Result := Sqrt(SS / (K * (N - 1)));
end;

function TWindowScene.AnalyticSd(const N: Integer): Double;
var
  W, X, Sinc: Double;
begin
  { the variance of a sinusoid averaged over a window of width w }
  W := N * DeltaMin;
  X := Pi * W / Tcyc;
  if Abs(X) < 1E-9 then
      Sinc := 1
  else
      Sinc := Sin(X) / X;
  Result := Sqrt(Sqr(Sn) + (Sqr(Amp) / 2) * (1 - Sqr(Sinc)));
end;

procedure TWindowScene.Prepare;
var
  I, P, WI: Integer;
  Sum, SStot, Mean: Double;
  K: Integer;
begin
  Sum := 0;
  FPhi := NextRand * 2 * Pi;
  for I := 0 to Count - 1 do
    begin
      FV[I] := Gauss(Sn) + Amp * Sin(2 * Pi * I * DeltaMin / Tcyc + FPhi);
      Sum := Sum + FV[I];
    end;
  Mean := Sum / Count;
  SStot := 0;
  for I := 0 to Count - 1 do
      SStot := SStot + Sqr(FV[I] - Mean);
  FTot := Sqrt(SStot / (Count - 1));
  FCpTot := (USL - LSL) / (6 * FTot);

  for P := 0 to PlanN - 1 do
    begin
      K := Count div PlanList[P];
      FSig[P] := PooledSd(0, PlanList[P], K);
      FCpP[P] := (USL - LSL) / (6 * FSig[P]);
      FAnal[P] := AnalyticSd(PlanList[P]);
      FCpA[P] := (USL - LSL) / (6 * FAnal[P]);
    end;

  { twenty-four windows of one hundred, each also cut into twenty of five }
  FWinRatio := 0;
  for WI := 0 to WinN - 1 do
    begin
      FW100[WI] := PooledSd(WI * 100, 100, 1);
      FW5[WI] := PooledSd(WI * 100, 5, 20);
      FWinRatio := FWinRatio + FW100[WI] / Max(0.0001, FW5[WI]);
    end;
  FWinRatio := FWinRatio / WinN;

  { the window at which the analytic curve crosses 1.33, in minutes }
  FCrossMin := 0;
  I := 1;
  while I <= 720 do
    begin
      if (USL - LSL) / (6 * Sqrt(Sn * Sn + (Sqr(Amp) / 2) *
        (1 - Sqr(Sin(Pi * I / Tcyc) / (Pi * I / Tcyc))))) <= 1.33 then
        begin
          FCrossMin := I;
          Break;
        end;
      Inc(I);
    end;

  FCheckFail := 0;
  if (Count <> 2400) or (WinN <> 24) then
      Inc(FCheckFail);
  { five pieces see the noise, one hundred see the breathing }
  if (FCpP[0] < 1.90) or (FCpP[0] > 2.06) then
      Inc(FCheckFail);
  if (FCpP[4] < 1.00) or (FCpP[4] > 1.14) then
      Inc(FCheckFail);
  if (FCpP[0] / Max(0.01, FCpP[4]) < 1.70) or
     (FCpP[0] / Max(0.01, FCpP[4]) > 2.10) then
      Inc(FCheckFail);
  { the floor: at two hundred pieces the window is longer than a cycle and the
    bracket has saturated, so the number stops falling }
  if Abs(FCpP[5] - FCpP[4]) > 0.04 then
      Inc(FCheckFail);
  { every measured sd must agree with the window integral within five percent }
  for P := 0 to PlanN - 1 do
    if Abs(FSig[P] / FAnal[P] - 1) > 0.05 then
        Inc(FCheckFail);
  { the outgoing spread does not care how the pieces were cut }
  if Abs(FTot / Sqrt(Sqr(Sn) + Sqr(Amp) / 2) - 1) > 0.04 then
      Inc(FCheckFail);
  if (FCpTot < 1.00) or (FCpTot > 1.12) then
      Inc(FCheckFail);
  { and the floor is that number: the window integral saturates at the total }
  if Abs(FCpP[5] - FCpTot) > 0.04 then
      Inc(FCheckFail);

  FReport := Format('488 window  pieces %d  hours %.0f  cp5 %.3f  cp10 %.3f  ' +
    'cp25 %.3f  cp50 %.3f  cp100 %.3f  cp200 %.3f  s5 %.4f  s100 %.4f  ' +
    'stot %.4f  cptot %.3f  tol %.2f  verdict %s',
    [Count, Count * DeltaMin / 60, FCpP[0], FCpP[1], FCpP[2], FCpP[3],
     FCpP[4], FCpP[5], FSig[0], FSig[4], FTot, FCpTot, Tol,
     'WINDOW-RULES']) + sLineBreak + 'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TWindowScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('piece,minute,dev');
    for I := 0 to Count - 1 do
        L.Add(Format('%d,%d,%.4f', [I + 1, I * DeltaMin, FV[I]]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TWindowScene.Report: string;
begin
  Result := FReport;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TWindowScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, XL, XR, YT, YB, PX, PY, YTop, YBot: Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '同样的件，抽五件一组是 1.99，抽一百件一组是 1.07',
    Format('%d 件，每 %d 分钟一件，%d 小时；件间 σ %.3f，热周期 %.0f 分钟，振幅 %.3f',
      [Count, DeltaMin, Count * DeltaMin div 60, Sn, Tcyc, Amp]),
    '没有偏移，没有调刀，只有一台在呼吸的机床。', VDemoRed);

  Card(C, 24, 96, 900, 548, '八十小时，一点一件',
    '灰带 = 公差；括号 = 两种子组窗口（按真实时长画）', VDemoBlue);

  XL := 84;
  XR := 892;
  YT := 246;
  YB := 548;

  YTop := YOf(Tol, -0.15, 0.15, YT, YB);
  YBot := YOf(-Tol, -0.15, 0.15, YT, YB);
  C.FillRect(XL, YTop, XR, YBot, $FF2C3D56);
  C.LineF(XL, YTop, XR, YTop, $FF8A7259, False);
  C.LineF(XL, YBot, XR, YBot, $FF8A7259, False);
  C.LineF(XL, YOf(0, -0.15, 0.15, YT, YB), XR,
    YOf(0, -0.15, 0.15, YT, YB), VDemoGrid, True);

  PX := XL;
  PY := YOf(FV[0], -0.15, 0.15, YT, YB);
  for I := 1 to Count - 1 do
    begin
      X := XOf(I, 0, Count - 1, XL, XR);
      Y := YOf(FV[I], -0.15, 0.15, YT, YB);
      if X <> PX then
        begin
          C.LineF(PX, PY, X, Y, $FF8FA6B8, False);
          PX := X;
          PY := Y;
        end;
    end;

  { the breathing itself, drawn from the model: the band of points is the
    noise, this line is the cycle that the long window can see }
  PX := XL;
  PY := YOf(Amp * Sin(FPhi), -0.15, 0.15, YT, YB);
  for I := 1 to 240 do
    begin
      X := XOf(I * (Count - 1) div 240, 0, Count - 1, XL, XR);
      Y := YOf(Amp * Sin(2 * Pi * (I * (Count - 1) div 240) * DeltaMin / Tcyc
        + FPhi), -0.15, 0.15, YT, YB);
      C.LineF(PX, PY, X, Y, $FFFFB45F, True);
      PX := X;
      PY := Y;
    end;
  C.DrawText('琥珀线 = 热周期本身（模型）', XL + 8, YB - 18, 9, $FFFFB45F);

  { the two windows, drawn where they would actually start }
  C.LineF(XL, 206, XOf(5, 0, Count - 1, XL, XR), 206, VDemoGreen, False);
  C.LineF(XL, 200, XL, 212, VDemoGreen, False);
  C.LineF(XOf(5, 0, Count - 1, XL, XR), 200, XOf(5, 0, Count - 1, XL, XR),
    212, VDemoGreen, False);
  C.DrawText('5 件 = 10 分钟', XOf(5, 0, Count - 1, XL, XR) + 10, 196, 9,
    VDemoGreen);
  C.LineF(XL, 230, XOf(100, 0, Count - 1, XL, XR), 230, VDemoRed, False);
  C.LineF(XL, 224, XL, 236, VDemoRed, False);
  C.LineF(XOf(100, 0, Count - 1, XL, XR), 224,
    XOf(100, 0, Count - 1, XL, XR), 236, VDemoRed, False);
  C.DrawText('100 件 = 3 小时 20 分（不到一个热周期）',
    XOf(100, 0, Count - 1, XL, XR) + 10, 220, 9, VDemoRed);

  C.DrawText('0 h', XL - 6, YB + 12, 9, VDemoMuted);
  C.DrawText(Format('%d h', [Count * DeltaMin div 60]), XR - 30, YB + 12, 9,
    VDemoMuted);
  C.DrawText(Format('+%.2f', [Tol]), 44, YOf(Tol, -0.15, 0.15, YT, YB) - 6, 9,
    VDemoMuted);
  C.DrawText(Format('%.2f', [-Tol]), 44, YOf(-Tol, -0.15, 0.15, YT, YB) - 6, 9,
    VDemoMuted);
  C.DrawText('整批没有一件超差 —— 每一件都在带子里。', 84, 584, 10, VDemoAmber);

  Card(C, 948, 96, 444, 262, '两份报表，同一批件', '', VDemoRed);
  C.DrawText('抽 5 件一组', 968, 146, 11, VDemoGreen);
  C.DrawText(Format('Cp = %.2f', [FCpP[0]]), 968, 168, 24, VDemoGreen);
  C.DrawText(Format('组内 σ %.4f，480 组', [FSig[0]]), 1160, 180, 10,
    VDemoMuted);
  C.DrawText('抽 100 件一组', 968, 222, 11, VDemoRed);
  C.DrawText(Format('Cp = %.2f', [FCpP[4]]), 968, 244, 24, VDemoRed);
  C.DrawText(Format('组内 σ %.4f，24 组', [FSig[4]]), 1160, 256, 10,
    VDemoMuted);
  C.DrawText(Format('同一批 %d 件，同一台机床，差 %.0f%%。',
    [Count, 100 * (FCpP[0] / Max(0.01, FCpP[4]) - 1)]), 968, 306, 10,
    VDemoText);

  Card(C, 948, 372, 444, 272, '真正出货的那个分布', '', VDemoAmber);
  C.DrawText(Format('总 σ = %.4f', [FTot]), 968, 418, 12, VDemoText);
  C.DrawText(Format('Cp(总) = %.2f', [FCpTot]), 968, 446, 12, VDemoAmber);
  Para(C, 968, 484, 400, 10, 16, VDemoMuted,
    '每件都合格，但整批的散布是 0.038 而不是 0.020。客户拿到的是 0.038，'
    + '不是 0.020。');
  C.DrawText(Format('地板 = %.2f，抽多大都掉不下去。', [FCpP[5]]), 968, 578,
    11, VDemoRed);

  DeckPageFooter(C, W, H, 1, 6, '总览', '两个窗口');
end;

procedure TWindowScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, XL, XR, YT, YB, X0, Y0, X1, Y1, PrevX, PrevY: Integer;
  R, Bracket: Double;
begin
  DeckHeader(C, W, 2, 6, '为什么',
    '窗口一长，平均值的方差就冒出来',
    'x(t) = ε + A·sin(2πt/T + φ)：窗口内取平均，正弦那部分不再抵掉',
    '机床在呼吸，窗口就是气管。', VDemoAmber);

  Card(C, 24, 96, 660, 400, '窗口平均的方差', '', VDemoBlue);
  C.DrawText('σ窗²(n) = σε² + (A²/2)·[1 − sinc²(π·n·Δt/T)]', 48, 152, 13,
    VDemoText);
  C.DrawText('sinc(x) = sin x / x', 48, 178, 10, VDemoMuted);
  C.LineF(48, 202, 660, 202, VDemoGrid, False);
  Para(C, 48, 218, 600, 11, 17, VDemoText,
    '一段正弦在宽度 w 里平均，平均值的方差 = (A²/2)·括号。'
    + 'w 很小时 sinc≈1，括号≈0，窗口只看到噪声；w 接近一个周期，'
    + '括号→1，窗口看到整个振幅。');
  C.DrawText(Format('本批：σε = %.3f，A = %.3f，A²/2 = %.6f', [Sn, Amp,
    Sqr(Amp) / 2]), 48, 300, 10, VDemoMuted);
  C.DrawText(Format('一个周期后封顶：√(σε²+A²/2) = %.4f',
    [Sqrt(Sqr(Sn) + Sqr(Amp) / 2)]), 48, 326, 10, VDemoAmber);
  C.DrawText('所以窗口不再是"抽多少"的问题，是"抽多长"的问题。', 48, 360, 11,
    VDemoText);
  C.DrawText(Format('n=5 的括号 = %.2f%%，n=100 = %.0f%%。',
    [100 * (1 - Sqr(Sin(Pi * 5 * DeltaMin / Tcyc) / (Pi * 5 * DeltaMin / Tcyc))),
     100 * (1 - Sqr(Sin(Pi * 100 * DeltaMin / Tcyc) / (Pi * 100 * DeltaMin / Tcyc)))]),
    48, 396, 10, VDemoRed);

  Card(C, 708, 96, 708, 400, '1 − sinc²：括号里那个因子',
    '横轴 = 窗口宽度 / 热周期；纵轴 = 已"看到"的振幅比例', VDemoAmber);

  XL := 760;
  XR := 1380;
  YT := 168;
  YB := 440;

  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);
  for I := 0 to 5 do
    begin
      Y0 := YOf(I * 20, 0, 100, YT, YB);
      C.LineF(XL, Y0, XR, Y0, VDemoGrid, False);
      C.DrawText(Format('%d%%', [I * 20]), 716, Y0 - 6, 9, VDemoMuted);
      X0 := XOf(I * 0.5, 0, 3, XL, XR);
      C.DrawText(Format('%.1f', [I * 0.5]), X0 - 8, YB + 10, 9, VDemoMuted);
    end;

  PrevX := 0;
  PrevY := 0;
  for I := 0 to 120 do
    begin
      R := I * 3 / 120;
      if R < 1E-6 then
          Bracket := 0
      else
          Bracket := 1 - Sqr(Sin(Pi * R) / (Pi * R));
      X1 := XOf(R, 0, 3, XL, XR);
      Y1 := YOf(Bracket * 100, 0, 100, YT, YB);
      if I > 0 then
          C.LineF(PrevX, PrevY, X1, Y1, VDemoAmber, False);
      PrevX := X1;
      PrevY := Y1;
    end;

  X0 := XOf(1, 0, 3, XL, XR);
  C.LineF(X0, YT, X0, YB, $FF404040, False);
  C.DrawText('一个周期', X0 + 8, YT + 4, 9, VDemoMuted);
  C.DrawText('曲线到 1 就平了 —— 再长的窗口也不会更差。', 760, 480, 10,
    VDemoText);

  Card(C, 24, 512, 1392, 132, '一句话', '', VDemoRed);
  C.DrawText('Cp 的分子是公差，分母是窗口的函数；送检单不写窗口，'
    + '分母就是别人随便选的。', 44, 556, 12, VDemoText);
  C.DrawText('同一批件，窗口 10 分钟报 1.99，窗口 3 小时 20 分报 1.07。',
    44, 588, 11, VDemoRed);

  DeckPageFooter(C, W, H, 2, 6, '为什么', '窗口定分母');
end;

procedure TWindowScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, P, XL, XR, YT, YB, X0, Y0, X1, Y1, PrevX, PrevY: Integer;
  Wh, Sd, Cp: Double;
begin
  DeckHeader(C, W, 3, 6, '曲线',
    'Cp 随窗口掉下去，然后在 1.06 停住',
    '横轴 = 子组窗口（小时），纵轴 = Cp；红点是六种常见的抽样单',
    '掉是必然的，停是定理。', VDemoRed);

  Card(C, 24, 96, 1392, 400, 'Cp 与窗口长度',
    '绿线 = 解析曲线；红点 = 同一批件按该窗口实际算出来的 Cp', VDemoRed);

  XL := 110;
  XR := 1330;
  YT := 168;
  YB := 440;

  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);
  for I := 0 to 5 do
    begin
      Y0 := YOf(0.8 + I * 0.3, 0.8, 2.3, YT, YB);
      C.LineF(XL, Y0, XR, Y0, VDemoGrid, False);
      C.DrawText(Format('%.1f', [0.8 + I * 0.3]), 78, Y0 - 6, 9, VDemoMuted);
      X0 := XOf(I * 2.4, 0, 12, XL, XR);
      C.DrawText(Format('%.0f', [I * 2.4]), X0 - 4, YB + 10, 9, VDemoMuted);
    end;

  { the acceptance line everybody quotes }
  C.LineF(XL, YOf(1.33, 0.8, 2.3, YT, YB), XR, YOf(1.33, 0.8, 2.3, YT, YB),
    $FF6B5245, True);
  C.DrawText('1.33 验收线', XL + 8, YOf(1.33, 0.8, 2.3, YT, YB) - 16, 9,
    $FF9A8570);

  PrevX := 0;
  PrevY := 0;
  for I := 0 to 120 do
    begin
      Wh := I * 12 / 120;
      if Wh < 1E-6 then
          Sd := AnalyticSd(1)
      else
          Sd := Sqrt(Sqr(Sn) + (Sqr(Amp) / 2) * (1 - Sqr(Sin(Pi * Wh * 60 / Tcyc)
            / (Pi * Wh * 60 / Tcyc))));
      Cp := (USL - LSL) / (6 * Sd);
      X1 := XOf(Wh, 0, 12, XL, XR);
      Y1 := YOf(Cp, 0.8, 2.3, YT, YB);
      if I > 0 then
          C.LineF(PrevX, PrevY, X1, Y1, VDemoGreen, False);
      PrevX := X1;
      PrevY := Y1;
    end;

  for P := 0 to PlanN - 1 do
    begin
      X0 := XOf(PlanList[P] * DeltaMin / 60, 0, 12, XL, XR);
      Y0 := YOf(FCpP[P], 0.8, 2.3, YT, YB);
      C.FillRect(X0 - 4, Y0 - 4, X0 + 5, Y0 + 5, VDemoRed);
      if P = 0 then
          C.DrawText(Format('%d件 %.2f', [PlanList[P], FCpP[P]]), X0 + 8,
            Y0 - 26, 9, VDemoText)
      else
          C.DrawText(Format('%d件 %.2f', [PlanList[P], FCpP[P]]), X0 + 8,
            Y0 - 6, 9, VDemoText);
    end;

  C.DrawText('窗口（小时）', 680, 456, 9, VDemoMuted);

  Card(C, 24, 512, 700, 132, '停住的地方', '', VDemoAmber);
  C.DrawText(Format('窗口 = 3.3 小时（不到一个周期）时 Cp 已到 %.2f；'
    + '窗口 = 6.7 小时（1.7 个周期）是 %.2f。', [FCpP[4], FCpP[5]]),
    44, 556, 10, VDemoText);
  C.DrawText('地板 = 公差 / 6√(σε²+A²/2)：呼吸本身也是一部分散布。', 44, 588,
    10, VDemoAmber);

  Card(C, 744, 512, 672, 132, '跨过 1.33 的那一档', '', VDemoRed);
  C.DrawText(Format('窗口约 %.0f 分钟（%.1f 小时）时 Cp 落到 1.33；'
    + '换一张抽样单，结论就从"合格"变"不合格"。', [FCrossMin,
    FCrossMin / 60]), 764, 556, 10, VDemoText);
  C.DrawText('没有人改工艺，只有人改了采检单。', 764, 588, 11, VDemoRed);

  DeckPageFooter(C, W, H, 3, 6, '曲线', '掉然后停');
end;

procedure TWindowScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  P, X, Y, Base, BarH: Integer;
  V: Double;
begin
  DeckHeader(C, W, 4, 6, '两张证书',
    '抽五件：1.99 合格。抽一百件：1.07 不合格',
    '同一批 2400 件，同一台机床，两份都能签字的采检报告',
    '客户按第二份收货。', VDemoRed);

  Card(C, 24, 96, 660, 400, '组内 σ（六种窗口）',
    '琥珀虚线 = 只看噪声 σ = 0.020；柱子越高，窗口看到的越多', VDemoBlue);
  Base := 420;
  for P := 0 to PlanN - 1 do
    begin
      X := 78 + P * 96;
      Y := YOf(FSig[P], 0, 0.045, 190, Base);
      C.FillRect(X, Y, X + 62, Base,
        ColIf(FSig[P] > Sn * 1.4, VDemoRed, VDemoGreen));
      C.DrawText(Format('%.4f', [FSig[P]]), X - 2, Y - 16, 9, VDemoText);
      C.DrawText(Format('%d件', [PlanList[P]]), X + 12, Base + 10, 9,
        VDemoMuted);
    end;
  C.LineF(60, Base, 640, Base, VDemoAxis, False);
  C.LineF(60, YOf(Sn, 0, 0.045, 190, Base), 640,
    YOf(Sn, 0, 0.045, 190, Base), VDemoAmber, True);
  C.DrawText('窗口越长，σ 越靠总散布，而不是靠机床的重复性。', 70, 456, 9,
    VDemoMuted);

  Card(C, 708, 96, 708, 400, 'Cp（同一批件，不同窗口）', '', VDemoRed);
  Base := 420;
  for P := 0 to PlanN - 1 do
    begin
      X := 764 + P * 100;
      V := FCpP[P];
      Y := YOf(V, 0.6, 2.2, 190, Base);
      C.FillRect(X, Y, X + 66, Base, ColIf(V < 1.33, VDemoRed, VDemoGreen));
      C.DrawText(Format('%.2f', [V]), X + 18, Y - 18, 11, VDemoText);
      C.DrawText(Format('%d件', [PlanList[P]]), X + 22, Base + 10, 9,
        VDemoMuted);
    end;
  C.LineF(750, Base, 1370, Base, VDemoAxis, False);
  C.LineF(750, YOf(1.33, 0.6, 2.2, 190, Base), 1370,
    YOf(1.33, 0.6, 2.2, 190, Base), $FF6B5245, False);
  C.DrawText('1.33', 1374, YOf(1.33, 0.6, 2.2, 190, Base) - 6, 9, $FF9A8570);
  C.DrawText(Format('前四档绿、后两档红；两端差 %.0f%%。',
    [100 * (FCpP[0] / Max(0.01, FCpP[4]) - 1)]), 760, 456, 9, VDemoMuted);

  Card(C, 24, 512, 1392, 132, '两份证书长什么样', '', VDemoText);
  C.DrawText(Format('A：子组 5 件（10 分钟），480 组，组内 σ %.4f，Cp %.2f —— 签。',
    [FSig[0], FCpP[0]]), 44, 550, 10, VDemoGreen);
  C.DrawText(Format('B：子组 100 件（3 小时 20 分），24 组，组内 σ %.4f，Cp %.2f —— 拒。',
    [FSig[4], FCpP[4]]), 44, 576, 10, VDemoRed);
  C.DrawText('两张纸上的每一个数都对。差别只有一行：子组怎么写。', 44, 606, 10,
    VDemoAmber);

  DeckPageFooter(C, W, H, 4, 6, '两张证书', '同一批件');
end;

procedure TWindowScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, X0: Integer;
begin
  DeckHeader(C, W, 5, 6, '逐窗口',
    '每 100 件一个窗口，再把它拆成 20 个 5 件',
    '同一百件：按 100 件算一个 σ，按 5 件算另一个 σ，两个 Cp 一起列出来',
    '一段数据，两种切法。', VDemoAmber);

  Card(C, 24, 96, 1392, 548, '前十二个窗口',
    '起止小时 / σ(100) / σ(5，同一百件) / Cp(100) / Cp(5)', VDemoAmber);

  C.DrawText('窗口', 56, 152, 10, VDemoMuted);
  C.DrawText('起止（小时）', 170, 152, 10, VDemoMuted);
  C.DrawText('σ(100)', 400, 152, 10, VDemoMuted);
  C.DrawText('σ(5) 同一百件', 560, 152, 10, VDemoMuted);
  C.DrawText('倍数', 800, 152, 10, VDemoMuted);
  C.DrawText('Cp(100)', 940, 152, 10, VDemoMuted);
  C.DrawText('Cp(5)', 1110, 152, 10, VDemoMuted);
  C.LineF(48, 172, 1392, 172, VDemoGrid, False);

  for I := 0 to 11 do
    begin
      Y := 190 + I * 30;
      C.DrawText(IntToStr(I + 1), 56, Y, 10, VDemoMuted);
      C.DrawText(Format('%.1f – %.1f', [I * 100 * DeltaMin / 60,
        (I + 1) * 100 * DeltaMin / 60]), 170, Y, 10, VDemoMuted);
      C.DrawText(Format('%.4f', [FW100[I]]), 400, Y, 10,
        ColIf(FW100[I] > Sn * 1.4, VDemoRed, VDemoText));
      C.DrawText(Format('%.4f', [FW5[I]]), 560, Y, 10, VDemoGreen);
      C.DrawText(Format('%.2f×', [FW100[I] / Max(0.0001, FW5[I])]), 800, Y, 10,
        VDemoRed);
      C.DrawText(Format('%.2f', [(USL - LSL) / (6 * FW100[I])]), 940, Y, 10,
        VDemoRed);
      C.DrawText(Format('%.2f', [(USL - LSL) / (6 * FW5[I])]), 1110, Y, 10,
        VDemoGreen);
    end;

  C.DrawText(Format('十二个窗口里，σ(100)/σ(5) 平均 %.2f 倍；'
    + 'Cp 一个在 1.3 以下，一个在 1.9 以上。',
    [FWinRatio]), 56, 588, 11, VDemoAmber);

  DeckPageFooter(C, W, H, 5, 6, '逐窗口', '同一百件');
end;

procedure TWindowScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '采检单上必须有三样：件/组、间隔、窗口时长',
    '窗口压到周期十分之一 / 用 s 不用 R / 报告写区间 / 把呼吸算进 Pp',
    '问题不在算，在"分母是谁选的"。', VDemoGreen);

  Card(C, 24, 100, 340, 380, '写清窗口', '', VDemoGreen);
  C.DrawText('立刻可做', 44, 160, 18, VDemoGreen);
  C.DrawText('三样东西一起写', 44, 190, 10, VDemoGreen);
  Para(C, 44, 216, 292, 10, 15, VDemoText,
    '件/组、采样间隔、子组覆盖的时间。少写一样，Cp 的分母就是别人替你选的。');
  C.DrawText(Format('本批：5 件 → %.2f；100 件 → %.2f。', [FCpP[0], FCpP[4]]),
    44, 320, 9, VDemoAmber);
  C.LineF(44, 420, 344, 420, VDemoGrid, False);
  C.DrawText('代价：表单要改，培训一次。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 340, 380, '窗口 ≤ 周期 1/10', '', VDemoBlue);
  C.DrawText('治本', 404, 160, 18, VDemoBlue);
  C.DrawText('先量一次热周期', 404, 190, 10, VDemoBlue);
  Para(C, 404, 216, 292, 10, 15, VDemoText,
    '在空转时打表，量出温升周期 T。子组窗口 ≤ T/10，括号里的因子就不到 3%，'
    + 'Cp 才近似在测重复性。');
  C.DrawText(Format('本批 T = %.0f 分钟，窗口应 ≤ %.0f 分钟（≤ %.0f 件）。',
    [Tcyc, Tcyc / 10, Tcyc / 10 / DeltaMin]), 404, 306, 9, VDemoAmber);
  C.DrawText('代价：一次打表，半天。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 340, 380, '用 s，不用 R', '', VDemoAmber);
  C.DrawText('细节', 764, 160, 18, VDemoAmber);
  C.DrawText('n > 10 就别用极差', 764, 190, 10, VDemoAmber);
  Para(C, 764, 216, 292, 10, 15, VDemoText,
    '极差只用两个端点。n=5 时它还有 s 的九成效率，n=20 只剩七成，n=50 不到六成。'
    + '大子组用 s。');
  C.DrawText('R 图在大子组上噪声大，会伪造出"失控"。', 764, 320, 9, VDemoMuted);
  C.LineF(764, 420, 1044, 420, VDemoGrid, False);
  C.DrawText('代价：老工人要换个图看。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '报告写区间', '', VDemoRed);
  C.DrawText('最难的一条', 1124, 160, 18, VDemoRed);
  C.DrawText('Cp 后面必须挂 CI', 1124, 190, 10, VDemoRed);
  Para(C, 1124, 216, 268, 10, 15, VDemoText,
    '24 组 100 件与 480 组 5 件，σ̂ 的不确定度差三倍半。只写一个 1.99，'
    + '等于把区间藏起来。');
  Para(C, 1124, 300, 268, 10, 15, VDemoMuted,
    '写 Cp 1.99 [1.94, 2.04] 或 Cp 1.07 [1.04, 1.10]。');
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：数字变长，说服力变强。', 1124, 432, 9, VDemoAmber);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '', VDemoText);
  C.DrawText(Format('按 5 件抽样单，Cp %.2f 看着很漂亮；按整批散布，Cp %.2f。',
    [FCpP[0], FCpTot]), 44, 552, 11, VDemoText);
  C.DrawText('先问：客户拿到的是一段还是整批？整批就按整批报。', 44, 582, 10,
    VDemoAmber);
  C.DrawText('呼吸不是缺陷，但它确实是散布 —— 要么缩短窗口，要么改工艺。',
    44, 606, 10, VDemoRed);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  呼吸按纯正弦建模，真实热漂移有阶跃和不对称。', 764, 540, 9,
    VDemoMuted);
  C.DrawText('2  噪声按独立同分布，没算刀具磨损这类单向趋势。', 764, 564, 9,
    VDemoMuted);
  C.DrawText('3  窗口是按连续件切的，真实抽检有停机空档。', 764, 588, 9,
    VDemoMuted);
  C.DrawText('4  公差 ±0.12 是设的；变公差只改绝对值，窗口效应不变。',
    764, 612, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '写清窗口');
end;

procedure TWindowScene.Render(const C: TLearnCanvas; const W, H: Integer;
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
