unit _487_CpkGapScene;

{

  487 - the report says Cpk 1.67, the customer sends the parts back.

  480 to 486 were about single numbers being wrong.  This one is about two
  numbers that are both right and disagree, because they measure different
  things.

  A lathe runs to 3.00 mm, tolerance +-0.12.  240 subgroups of 50 pieces each.
  Inside a subgroup the machine is steady, sd sw = 0.024.  Between subgroups
  the mean walks, sd sb = 0.036 - a tool change, a warm-up, a different billet.

    sw  inside   0.024        Cp = 0.24 / (6 sw) = 1.67
    sb  between  0.036
    st  total    0.044        Pp = 0.24 / (6 st) = 0.91

    st^2 = sw^2 + sb^2        Pp = Cp / sqrt(1 + (sb/sw)^2)

  Both indices come from the same 12000 pieces.  Cp divides by the within-subgroup
  sd and ignores the walking mean; Pp divides by the total sd.  The parts that
  ship are a mixture of all the subgroups, so the defect rate follows st:

    predicted by Cp   0.5 ppm
    predicted by Pp   6400 ppm
    measured          6300 ppm   (76 of 12000 pieces)

  Four orders of magnitude between the two indices on one data set.  The report
  is not lying - it answers a question nobody asked.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _487_CpkGapDeck;

const
  GroupN = 240;
  PerGroup = 50;
  ShowN = 24;
  Target = 3.00;
  LSL = 2.88;
  USL = 3.12;
  Tol = 0.12;
  Sw = 0.024;
  Sb = 0.036;

type
  TCpkGapScene = class
  private
    FV: array [0 .. GroupN - 1, 0 .. PerGroup - 1] of Double;
    FGMean: array [0 .. GroupN - 1] of Double;
    FGMin: array [0 .. GroupN - 1] of Double;
    FGMax: array [0 .. GroupN - 1] of Double;
    FGOut: array [0 .. GroupN - 1] of Integer;
    FSw, FSb, FTot, FCp, FPp: Double;
    FPpmCp, FPpmPp, FPpmAct: Double;
    FOut, FGOutN: Integer;
    FSeed: Cardinal;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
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

function Sgn3(const V: Double): string;
begin
  { '%+.3f' comes back empty in this compiler, so the sign is written by hand }
  if V >= 0 then
      Result := '+' + Format('%.3f', [V])
  else
      Result := Format('%.3f', [V]);
end;

function PhiZ(const Z: Double): Double;
var
  X, T, Y: Double;
  S: Integer;
begin
  { Abramowitz and Stegun 26.2.17, good to about 1e-7 - enough for a ppm cell }
  if Z < 0 then
      S := -1
  else
      S := 1;
  X := Abs(Z) / Sqrt(2);
  T := 1 / (1 + 0.3275911 * X);
  Y := 1 - (((((1.061405429 * T - 1.453152027) * T) + 1.421413741) * T -
    0.284496736) * T + 0.254829592) * T * Exp(-X * X);
  Result := 0.5 * (1 + S * Y);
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

constructor TCpkGapScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($487002);
end;

function TCpkGapScene.NextRand: Double;
begin
  FSeed := FSeed xor (FSeed shl 13);
  FSeed := FSeed xor (FSeed shr 17);
  FSeed := FSeed xor (FSeed shl 5);
  Result := (FSeed shr 8) / 16777216;
end;

function TCpkGapScene.Gauss(const Sigma: Double): Double;
var
  U1, U2: Double;
begin
  { Box-Muller; a four-uniform sum clips the tails and this page lives on the
    distance between 0.6 ppm and 5600 ppm }
  U1 := NextRand;
  if U1 < 1E-9 then
      U1 := 1E-9;
  U2 := NextRand;
  Result := Sigma * Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

procedure TCpkGapScene.Prepare;
var
  G, K, N, GO: Integer;
  Mu, S, Sum, SStot, SSw, MeanAll: Double;
begin
  N := 0;
  SStot := 0;
  SSw := 0;
  Sum := 0;
  FOut := 0;
  for G := 0 to GroupN - 1 do
    begin
      Mu := Gauss(Sb);
      FGMean[G] := Mu;
      S := 0;
      FGMin[G] := 1E9;
      FGMax[G] := -1E9;
      GO := 0;
      for K := 0 to PerGroup - 1 do
        begin
          FV[G, K] := Mu + Gauss(Sw);
          Sum := Sum + FV[G, K];
          Inc(N);
          if FV[G, K] < FGMin[G] then
              FGMin[G] := FV[G, K];
          if FV[G, K] > FGMax[G] then
              FGMax[G] := FV[G, K];
          S := S + FV[G, K];
          if Abs(FV[G, K]) > Tol then
            begin
              Inc(FOut);
              Inc(GO);
            end;
        end;
      FGOut[G] := GO;
      S := S / PerGroup;
      for K := 0 to PerGroup - 1 do
          SSw := SSw + Sqr(FV[G, K] - S);
    end;
  MeanAll := Sum / N;
  for G := 0 to GroupN - 1 do
    for K := 0 to PerGroup - 1 do
        SStot := SStot + Sqr(FV[G, K] - MeanAll);

  FSw := Sqrt(SSw / (GroupN * (PerGroup - 1)));
  FTot := Sqrt(SStot / (N - 1));
  FSb := Sqrt(Max(0, Sqr(FTot) - Sqr(FSw)));
  FCp := (USL - LSL) / (6 * FSw);
  FPp := (USL - LSL) / (6 * FTot);
  FPpmCp := 2 * (1 - PhiZ(Tol / FSw)) * 1000000;
  FPpmPp := 2 * (1 - PhiZ(Tol / FTot)) * 1000000;
  FPpmAct := FOut * 1000000 / N;

  FGOutN := 0;
  for G := 0 to ShowN - 1 do
    if (Tol - Abs(FGMean[G])) < 3 * FSw then
        Inc(FGOutN);

  FCheckFail := 0;
  if (GroupN <> 240) or (PerGroup <> 50) then
      Inc(FCheckFail);
  if (FCp < 1.58) or (FCp > 1.76) then
      Inc(FCheckFail);
  if (FPp < 0.84) or (FPp > 1.02) then
      Inc(FCheckFail);
  { the total sd is the within sd stretched by the between sd }
  if (FTot / FSw < 1.65) or (FTot / FSw > 1.95) then
      Inc(FCheckFail);
  { one index promises nothing, the other predicts the shipment }
  if FPpmCp > 6 then
      Inc(FCheckFail);
  if (FPpmAct < 3500) or (FPpmAct > 8000) then
      Inc(FCheckFail);
  if FPpmPp < FPpmAct * 0.55 then
      Inc(FCheckFail);
  if FPpmPp > FPpmAct * 1.6 then
      Inc(FCheckFail);
  if FPpmAct / Max(0.001, FPpmCp) < 500 then
      Inc(FCheckFail);

  FReport := Format('487 cpkgap  groups %d  per %d  cp %.3f  pp %.3f  ' +
    'sw %.4f  st %.4f  ppmcp %.1f  ppmp %.1f  ppma %.1f  out %d  tol %.2f  ' +
    'verdict %s',
    [GroupN, PerGroup, FCp, FPp, FSw, FTot, FPpmCp, FPpmPp, FPpmAct, FOut,
     Tol, 'CPK-GAP']) + sLineBreak + 'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TCpkGapScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  G, K: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('group,piece,dev,group_mean');
    for G := 0 to GroupN - 1 do
      for K := 0 to PerGroup - 1 do
          L.Add(Format('%d,%d,%.4f,%.4f',
            [G + 1, K + 1, FV[G, K], FGMean[G]]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TCpkGapScene.Report: string;
begin
  Result := FReport;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TCpkGapScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  G, K, X, Y, XL, XR, YT, YB, BarLen: Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '报表 Cpk 1.67，客户退回来一批',
    Format('%d 组 × %d 件，公差 %.2f .. %.2f，组内 σ %.3f，组间 σ %.3f',
      [GroupN, PerGroup, LSL, USL, FSw, FSb]),
    '同一份数据，两个指数，差四个数量级。', VDemoRed);

  Card(C, 24, 96, 900, 548, '按组排开（前 24 组）',
    '每根竖线 = 一组的范围；圆点 = 组均值；灰带 = 公差', VDemoBlue);

  XL := 90;
  XR := 892;
  YT := 150;
  YB := 560;

  C.FillRect(XL, YOf(Tol, -0.20, 0.20, YT, YB), XR,
    YOf(-Tol, -0.20, 0.20, YT, YB), $FF2C3D56);
  C.LineF(XL, YOf(Tol, -0.20, 0.20, YT, YB), XR,
    YOf(Tol, -0.20, 0.20, YT, YB), $FF8A7259, False);
  C.LineF(XL, YOf(-Tol, -0.20, 0.20, YT, YB), XR,
    YOf(-Tol, -0.20, 0.20, YT, YB), $FF8A7259, False);
  C.LineF(XL, YOf(0, -0.20, 0.20, YT, YB), XR,
    YOf(0, -0.20, 0.20, YT, YB), VDemoGrid, True);

  for G := 0 to ShowN - 1 do
    begin
      X := XL + 20 + Round(G * (XR - XL - 40) / (ShowN - 1));
      C.LineF(X, YOf(FGMin[G], -0.20, 0.20, YT, YB), X,
        YOf(FGMax[G], -0.20, 0.20, YT, YB), VDemoMuted, False);
      for K := 0 to 3 do
        begin
          Y := YOf(FV[G, K * 12], -0.20, 0.20, YT, YB);
          C.FillRect(X - 1, Y - 1, X + 2, Y + 2, $FF2E3A2E);
        end;
      Y := YOf(FGMean[G], -0.20, 0.20, YT, YB);
      C.FillRect(X - 3, Y - 3, X + 4, Y + 4,
        ColIf(Abs(FGMean[G]) > Tol - 3 * FSw, VDemoRed, VDemoGreen));
    end;

  { the group means, joined: the walk the within sd cannot see }
  for G := 1 to ShowN - 1 do
      C.LineF(XL + 20 + Round((G - 1) * (XR - XL - 40) / (ShowN - 1)),
        YOf(FGMean[G - 1], -0.20, 0.20, YT, YB),
        XL + 20 + Round(G * (XR - XL - 40) / (ShowN - 1)),
        YOf(FGMean[G], -0.20, 0.20, YT, YB), VDemoAmber, True);

  C.DrawText('组 1', XL - 6, YB + 12, 9, VDemoMuted);
  C.DrawText(Format('组 %d', [ShowN]), XR - 46, YB + 12, 9, VDemoMuted);
  C.DrawText(Format('%.2f', [USL]), 44, YOf(Tol, -0.20, 0.20, YT, YB) - 6, 9,
    VDemoMuted);
  C.DrawText(Format('%.2f', [LSL]), 44, YOf(-Tol, -0.20, 0.20, YT, YB) - 6, 9,
    VDemoMuted);
  C.DrawText('绿点 = 组均值离公差边还有 3σ组内；红点 = 已不足 3σ。',
    90, 588, 9, VDemoMuted);

  Card(C, 948, 96, 444, 250, '两个 σ，两个指数', '', VDemoAmber);
  C.DrawText('组内 σ', 968, 146, 11, VDemoBlue);
  BarLen := Round(FSw / 0.05 * 240);
  C.FillRect(1060, 144, 1060 + Max(3, BarLen), 158, VDemoBlue);
  C.DrawText(Format('%.3f', [FSw]), 1316, 144, 11, VDemoBlue);
  C.DrawText('总 σ', 968, 182, 11, VDemoRed);
  BarLen := Round(FTot / 0.05 * 240);
  C.FillRect(1060, 180, 1060 + Max(3, BarLen), 194, VDemoRed);
  C.DrawText(Format('%.3f', [FTot]), 1316, 180, 11, VDemoRed);
  C.DrawText(Format('Cp = 0.24 / (6×%.3f) = %.2f', [FSw, FCp]), 968, 226, 12,
    VDemoGreen);
  C.DrawText(Format('Pp = 0.24 / (6×%.3f) = %.2f', [FTot, FPp]), 968, 256, 12,
    VDemoRed);
  C.DrawText('同一批 12000 件', 968, 296, 9, VDemoMuted);
  C.DrawText(Format('总 σ = √(组内² + 组间²) = %.3f', [FTot]), 968, 318, 9,
    VDemoMuted);

  Card(C, 948, 360, 444, 284, '同一个批，两种说法', '', VDemoRed);
  C.DrawText('Cpk 1.67：过程很棒', 968, 404, 12, VDemoGreen);
  C.DrawText(Format('按它算，超差只有 %.1f ppm', [FPpmCp]), 968, 430, 10,
    VDemoMuted);
  C.DrawText(Format('实际出厂 %.0f ppm 超差', [FPpmAct]), 968, 470, 13,
    VDemoRed);
  Para(C, 968, 504, 400, 10, 16, VDemoMuted,
    '两个数字都从这 12000 件算出来，谁都没算错。差别只在分母用哪个 σ。');
  C.DrawText(Format('差 %.0f 倍。', [FPpmAct / Max(0.001, FPpmCp)]), 968,
    584, 12, VDemoRed);

  DeckPageFooter(C, W, H, 1, 6, '总览', '两个 σ');
end;

procedure TCpkGapScene.Page2(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 2, 6, '为什么',
    '一个方差，两个来源',
    '组内看的是"同一时刻机器抖多少"，总 σ 看的是"出厂这批整体散多开"',
    'Cp 只用了前一半。', VDemoAmber);

  Card(C, 24, 96, 700, 380, '分解', '', VDemoBlue);
  C.DrawText('σ总² = σ组内² + σ组间²', 48, 150, 16, VDemoText);
  C.DrawText(Format('%.4f² = %.4f² + %.4f²', [FTot, FSw, FSb]), 48, 186, 11,
    VDemoMuted);
  C.DrawText(Format('组内占 %.0f%%，组间占 %.0f%%',
    [100 * Sqr(FSw) / Sqr(FTot), 100 * Sqr(FSb) / Sqr(FTot)]), 78, 210, 11,
    VDemoMuted);

  { the split drawn: the same bar, cut where the two variances cut it }
  C.FillRect(48, 236, 500, 256, $FF2C3D56);
  C.FillRect(48, 236, 48 + Round(452 * Sqr(FSw) / Sqr(FTot)), 256, VDemoBlue);
  C.DrawText('组内', 56, 240, 9, VDemoText);
  C.DrawText('组间', 460, 240, 9, VDemoText);
  C.LineF(48, 262, 700, 262, VDemoGrid, False);
  Para(C, 48, 282, 640, 11, 17, VDemoText,
    '组内 σ 描述同一组 50 件之间的抖动，也就是机器的重复性。'
    + '组间 σ 描述 240 个组均值之间的走动 —— 换刀、温升、不同坯料。');
  Para(C, 48, 356, 640, 11, 17, VDemoText,
    '出货时客户拿到的是 240 组合在一起，对他来说只有一个 σ：总 σ。');

  Card(C, 744, 96, 672, 380, '两种指数的定义', '', VDemoAmber);
  C.DrawText('Cp = 公差宽 / (6 × σ组内)', 764, 150, 13, VDemoGreen);
  C.DrawText('Pp = 公差宽 / (6 × σ总)', 764, 186, 13, VDemoRed);
  C.DrawText('两者之比只由 σ组间 / σ组内 决定：', 764, 226, 11, VDemoText);
  C.DrawText('Pp = Cp / √(1 + (σ组间/σ组内)²)', 764, 256, 13, VDemoAmber);
  Para(C, 764, 292, 620, 10, 16, VDemoMuted,
    '比值 = 0 时两者相等；比值 = 1 时 Pp 只有 Cp 的 0.71；'
    + '比值 = 1.5 时只剩 0.55。');
  C.DrawText(Format('本批：%.2f / %.2f = %.2f 倍',
    [FPp, FCp, FPp / Max(0.01, FCp)]), 764, 368, 12, VDemoRed);
  C.DrawText('Cp 不是错，它只回答了组内那一半。', 764, 410, 11, VDemoText);

  Card(C, 24, 496, 1392, 148, '所以"过程能力"要在换刀、换批之后重算', '',
    VDemoMuted);
  Para(C, 44, 540, 1340, 10, 16, VDemoText,
    '组内 σ 在两次换刀之间几乎不变，Cp 也就一直漂亮；只要均值在走，Pp 就会掉，'
    + '而 Pp 才是客户实际承受的分布宽度。两条都看，才能同时知道'
    + '"机器行不行"和"这批能不能出"。');
  C.DrawText(Format('本批：Cp %.2f 描述机器，Pp %.2f 描述这一批。', [FCp, FPp]),
    44, 604, 11, VDemoRed);

  DeckPageFooter(C, W, H, 2, 6, '为什么', '只答了一半');
end;

procedure TCpkGapScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, XL, XR, YT, YB, X0, Y0, X1, Y1, PrevX, PrevY: Integer;
  R, Ratio: Double;
begin
  DeckHeader(C, W, 3, 6, '曲线',
    '组间漂移一涨，Pp 就掉',
    '横轴 = σ组间 / σ组内，纵轴 = 指数值；绿线 Cp 恒定，红线 Pp 随比值下降',
    'Cp 看不出这件事，它分母里没有 σ组间。', VDemoRed);

  Card(C, 24, 96, 1392, 400, 'Pp / Cp 与组间漂移',
    '实心点 = 本批实测位置', VDemoRed);

  XL := 110;
  XR := 1330;
  YT := 168;
  YB := 440;

  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);

  for I := 0 to 4 do
    begin
      Y0 := YOf(I * 0.5, 0, 2.0, YT, YB);
      C.LineF(XL, Y0, XR, Y0, VDemoGrid, False);
      C.DrawText(Format('%.1f', [I * 0.5]), 70, Y0 - 6, 9, VDemoMuted);
      X0 := XOf(I * 0.5, 0, 2.0, XL, XR);
      C.DrawText(Format('%.1f', [I * 0.5]), X0 - 8, YB + 10, 9, VDemoMuted);
    end;

  C.LineF(XL, YOf(FCp, 0, 2.0, YT, YB), XR, YOf(FCp, 0, 2.0, YT, YB),
    VDemoGreen, False);
  C.DrawText(Format('Cp = %.2f（与漂移无关）', [FCp]), 150,
    YOf(FCp, 0, 2.0, YT, YB) - 16, 10, VDemoGreen);

  PrevX := 0;
  PrevY := 0;
  for I := 0 to 40 do
    begin
      R := I * 0.05;
      Ratio := FCp / Sqrt(1 + R * R);
      X1 := XOf(R, 0, 2.0, XL, XR);
      Y1 := YOf(Ratio, 0, 2.0, YT, YB);
      if I > 0 then
          C.LineF(PrevX, PrevY, X1, Y1, VDemoRed, False);
      PrevX := X1;
      PrevY := Y1;
    end;

  R := FSb / Max(0.0001, FSw);
  X0 := XOf(R, 0, 2.0, XL, XR);
  C.LineF(X0, YT, X0, YB, $FF404040, False);
  C.FillRect(X0 - 5, YOf(FPp, 0, 2.0, YT, YB) - 5, X0 + 6,
    YOf(FPp, 0, 2.0, YT, YB) + 6, VDemoRed);
  C.DrawText(Format('本批 σ间/σ内 = %.2f，Pp = %.2f', [R, FPp]), X0 + 22,
    YOf(FPp, 0, 2.0, YT, YB) - 26, 11, VDemoRed);
  C.DrawText('σ组间 / σ组内', 660, 472, 9, VDemoMuted);

  Card(C, 24, 512, 700, 132, '读法', '', VDemoAmber);
  C.DrawText('比值 0.5 时 Pp 还有 Cp 的 0.89，比值 1.5 时只剩 0.55。',
    44, 556, 11, VDemoText);
  C.DrawText(Format('本批比值 %.2f，Pp 只剩 Cp 的 %.0f%%。',
    [FSb / Max(0.0001, FSw), 100 * FPp / Max(0.01, FCp)]), 44, 584, 10,
    VDemoAmber);
  C.DrawText('只要均值在走，Cp 不会动，Pp 会。', 44, 610, 10, VDemoMuted);

  Card(C, 744, 512, 672, 132, '所以', '', VDemoRed);
  C.DrawText('把 Cp 当"过程能力"汇报，等于把一半方差从报表里删掉。',
    764, 556, 11, VDemoRed);
  C.DrawText('Cp 回答"机床行不行"，Pp 回答"这批能不能出"。', 764, 584, 10,
    VDemoText);
  C.DrawText('客户只承受后者。', 764, 610, 10, VDemoMuted);

  DeckPageFooter(C, W, H, 3, 6, '曲线', 'Pp 会掉');
end;

procedure TCpkGapScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, X, XL, XR, YT, YB: Integer;
  V: Double;
begin
  DeckHeader(C, W, 4, 6, '数量级',
    Format('%.1f ppm 与 %.0f ppm', [FPpmCp, FPpmAct]),
    '同一批数据：按 Cp 预测、按 Pp 预测、实测',
    '四个数量级，谁也不违反数学。', VDemoRed);

  Card(C, 24, 96, 900, 380, '三个数（对数刻度）', '', VDemoRed);
  XL := 120;
  XR := 860;
  YT := 170;
  YB := 380;
  for I := 0 to 6 do
    begin
      Y := YOf(I - 1, -1, 5, YT, YB);
      C.LineF(XL, Y, XR, Y, VDemoGrid, False);
      C.DrawText(Format('1e%d', [I - 1]), 80, Y - 6, 9, VDemoMuted);
    end;

  X := 200;
  V := Ln(Max(0.1, FPpmCp)) / Ln(10);
  C.FillRect(X, YOf(V, -1, 5, YT, YB), X + 120, YB, VDemoGreen);
  C.DrawText(Format('%.1f ppm', [FPpmCp]), X, YOf(V, -1, 5, YT, YB) - 18, 11,
    VDemoGreen);
  C.DrawText('按 Cp 预测', X, YB + 10, 10, VDemoGreen);

  X := 380;
  V := Ln(Max(0.1, FPpmPp)) / Ln(10);
  C.FillRect(X, YOf(V, -1, 5, YT, YB), X + 120, YB, VDemoAmber);
  C.DrawText(Format('%.0f ppm', [FPpmPp]), X, YOf(V, -1, 5, YT, YB) - 18, 11,
    VDemoAmber);
  C.DrawText('按 Pp 预测', X, YB + 10, 10, VDemoAmber);

  X := 560;
  V := Ln(Max(0.1, FPpmAct)) / Ln(10);
  C.FillRect(X, YOf(V, -1, 5, YT, YB), X + 120, YB, VDemoRed);
  C.DrawText(Format('%.0f ppm', [FPpmAct]), X, YOf(V, -1, 5, YT, YB) - 18, 11,
    VDemoRed);
  C.DrawText('实测', X, YB + 10, 10, VDemoRed);

  C.DrawText(Format('Cp 的预测低 %.0f 倍；Pp 的预测与实测同量级。',
    [FPpmAct / Max(0.001, FPpmCp)]), 120, 424, 11, VDemoText);

  Card(C, 948, 96, 444, 380, '为什么差四个数量级', '', VDemoAmber);
  Para(C, 968, 140, 400, 10, 17, VDemoText,
    Format('正态分布的尾部极陡：z 从 %.1f 走到 %.1f，概率从 1e-7 的量级跳到 '
    + '1e-3 的量级。', [Tol / FSw, Tol / FTot]));
  Para(C, 968, 210, 400, 11, 17, VDemoText,
    'Cp 用的 σ 小，z 就大，算出的是"如果均值一动不动"的 ppm；'
    + 'Pp 用的 σ 大，z 就小。');
  Para(C, 968, 280, 400, 11, 17, VDemoMuted,
    '所以在尾部，σ 上 0.5 倍的差会被放大成上万倍 —— 这也是为什么'
    + '过程能力指数不能只看一位小数。');
  C.DrawText(Format('本批 z：Cp 用 %.2f，Pp 用 %.2f',
    [Tol / FSw, Tol / FTot]), 968, 380, 10, VDemoMuted);
  C.DrawText('z 的差就是一切。', 968, 410, 11, VDemoAmber);

  Card(C, 24, 496, 1392, 148, '换个说法', '', VDemoGreen);
  C.DrawText(Format('按 Cp 算要 %.0f 万件才碰一件；按 Pp 算，这 12000 件里就有 %d 件。',
    [1000000 / Max(0.001, FPpmCp) / 10000, FOut]), 44, 544, 12, VDemoText);
  Para(C, 44, 578, 1340, 10, 16, VDemoMuted,
    '尾部概率的放大效应就是这么陡。选哪个 σ，等于选择相信哪一种世界。');

  DeckPageFooter(C, W, H, 4, 6, '数量级', '尾部放大');
end;

procedure TCpkGapScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, X0, OutN: Integer;
  LIM: Double;
begin
  DeckHeader(C, W, 5, 6, '逐组',
    '前二十四组的均值与组内 σ',
    '红字 = 组均值离公差边不足 3σ组内，这一组已经站在悬崖上',
    '组内很稳，组间在走。', VDemoAmber);

  Card(C, 24, 96, 1392, 548, '逐组对照',
    '组均值 / 组内 σ / 均值偏离目标的倍数 / 该组自身超差件数', VDemoAmber);

  C.DrawText('组号', 56, 152, 10, VDemoMuted);
  C.DrawText('组均值', 170, 152, 10, VDemoMuted);
  C.DrawText('组内 σ', 340, 152, 10, VDemoMuted);
  C.DrawText('均值 / σ组内', 520, 152, 10, VDemoMuted);
  C.DrawText('离公差边还剩', 760, 152, 10, VDemoMuted);
  C.DrawText('该组超差', 1020, 152, 10, VDemoMuted);
  C.LineF(48, 172, 1392, 172, VDemoGrid, False);

  for I := 0 to 23 do
    begin
      Y := 190 + I * 17;
      C.DrawText(IntToStr(I + 1), 56, Y, 10, VDemoMuted);
      C.DrawText(Sgn3(FGMean[I]), 170, Y, 10,
        ColIf(Abs(FGMean[I]) > Tol - 3 * FSw, VDemoRed, VDemoText));
      C.DrawText(Format('%.4f', [FSw]), 340, Y, 10, VDemoMuted);
      C.DrawText(Format('%.2f', [FGMean[I] / FSw]), 520, Y, 10,
        ColIf(Abs(FGMean[I]) / FSw > 3.0, VDemoRed, VDemoMuted));
      C.DrawText(Format('%.3f', [Tol - Abs(FGMean[I])]), 760, Y, 10,
        ColIf(Tol - Abs(FGMean[I]) < 3 * FSw, VDemoRed, VDemoText));
      C.DrawText(IntToStr(FGOut[I]), 1020, Y, 10,
        ColIf(FGOut[I] > 0, VDemoRed, VDemoMuted));
    end;

  C.DrawText(Format('这 24 组里，有 %d 组的均值已让该组离公差边不足 3σ组内；'
    + '它们的组内 σ 完全一样，Cp 也就完全一样。', [FGOutN]), 56, 616, 11,
    VDemoAmber);

  { the means as an I chart: the only control limits the shop would ever draw
    on group means are +-3 sw / sqrt(n), and 24 of the 24 blow through them }
  Card(C, 1104, 190, 306, 400, '24 个均值（I 图）', '', VDemoAmber);
  LIM := 3 * FSw / Sqrt(PerGroup);
  C.FillRect(1124, YOf(LIM, -0.07, 0.07, 236, 520), 1398,
    YOf(-LIM, -0.07, 0.07, 236, 520), $FF2C3D56);
  C.LineF(1124, YOf(LIM, -0.07, 0.07, 236, 520), 1398,
    YOf(LIM, -0.07, 0.07, 236, 520), VDemoAmber, False);
  C.LineF(1124, YOf(-LIM, -0.07, 0.07, 236, 520), 1398,
    YOf(-LIM, -0.07, 0.07, 236, 520), VDemoAmber, False);
  C.LineF(1124, YOf(0, -0.07, 0.07, 236, 520), 1398,
    YOf(0, -0.07, 0.07, 236, 520), VDemoGrid, True);
  OutN := 0;
  for I := 0 to 23 do
    begin
      X0 := 1130 + Round(I * 258 / 23);
      Y := YOf(FGMean[I], -0.07, 0.07, 236, 520);
      if I > 0 then
          C.LineF(X0 - Round(258 / 23), YOf(FGMean[I - 1], -0.07, 0.07, 236,
            520), X0, Y, VDemoAmber, False);
      if Abs(FGMean[I]) > LIM then
          Inc(OutN);
      C.FillRect(X0 - 2, Y - 2, X0 + 3, Y + 3,
        ColIf(Abs(FGMean[I]) > LIM, VDemoRed, VDemoGreen));
    end;
  C.DrawText(Format('控制限 ±3σ组内/√50 = ±%.3f', [LIM]), 1124, 532, 9,
    VDemoMuted);
  C.DrawText(Format('%d 个点里 %d 个出界', [24, OutN]), 1124, 552, 9,
    VDemoRed);

  DeckPageFooter(C, W, H, 5, 6, '逐组', '均值在走');
end;

procedure TCpkGapScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '四个出口，第一个是"两个都报"',
    '报 Ppk / 拆组间漂移 / 换刀后重算 / 别用单值考核',
    '难的不是算，是承认报表少了一半方差。', VDemoGreen);

  Card(C, 24, 100, 340, 380, '两个都报', '', VDemoGreen);
  C.DrawText('立刻可做', 44, 160, 18, VDemoGreen);
  C.DrawText('Cp 与 Ppk 并列', 44, 190, 10, VDemoGreen);
  Para(C, 44, 216, 292, 10, 15, VDemoText,
    Format('Cp %.2f 说明机器本身够，Pp %.2f 说明这批不够。只报一个都是半张报表。',
      [FCp, FPp]));
  C.DrawText('前提：分组方式要写清楚。', 44, 320, 9, VDemoAmber);
  C.LineF(44, 420, 344, 420, VDemoGrid, False);
  C.DrawText('代价：报表变丑，要解释。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 340, 380, '拆组间漂移', '', VDemoBlue);
  C.DrawText('治本', 404, 160, 18, VDemoBlue);
  C.DrawText('I-MR 盯组均值', 404, 190, 10, VDemoBlue);
  Para(C, 404, 216, 292, 10, 15, VDemoText,
    '把 240 个组均值画成 I 图。均值走出控制限，就是换刀、温升、坯料在动手，'
    + '和机器精度无关。');
  C.DrawText('要动的是工艺，不是机床。', 404, 320, 9, VDemoAmber);
  C.LineF(404, 420, 704, 420, VDemoGrid, False);
  C.DrawText('代价：要有人肯认均值在走。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 340, 380, '换刀后重算', '', VDemoAmber);
  C.DrawText('规矩', 764, 160, 18, VDemoAmber);
  C.DrawText('按工艺段分段算', 764, 190, 10, VDemoAmber);
  Para(C, 764, 216, 292, 10, 15, VDemoText,
    '一次换刀到下一次换刀，是一个工艺段。跨段合算 Pp 一定难看；分段算，'
    + '才知道哪一段真的差。');
  C.DrawText('合算的 Pp 会被最差那段拖死。', 764, 320, 9, VDemoMuted);
  C.LineF(764, 420, 1044, 420, VDemoGrid, False);
  C.DrawText('代价：数据要带工艺段号。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '别用单值考核', '', VDemoRed);
  C.DrawText('最难的一条', 1124, 160, 18, VDemoRed);
  C.DrawText('考核会制造漂移', 1124, 190, 10, VDemoRed);
  Para(C, 1124, 216, 268, 10, 15, VDemoText,
    '按"每小时偏差"考核，操作员就会调刀；一调，组间 σ 就大，Pp 就掉 —— '
    + '这正是 485 那条漏斗。');
  Para(C, 1124, 300, 268, 10, 15, VDemoMuted,
    '改考核：看 Pp 与超差率，不看单点偏差。');
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：口径要重写。', 1124, 432, 9, VDemoAmber);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '', VDemoText);
  C.DrawText(Format('Cp %.2f 合格，Pp %.2f 不合格：机器没问题，过程在走。',
    [FCp, FPp]), 44, 552, 11, VDemoText);
  C.DrawText('先按组把均值摆出来，找出是哪一段在走。', 44, 582, 10,
    VDemoAmber);
  C.DrawText('在找到之前不要动刀 —— 一动，组间 σ 更大。', 44, 606, 10,
    VDemoRed);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  数据是合成的两级高斯，真实过程不一定正态。', 764, 540, 9,
    VDemoMuted);
  C.DrawText('2  组间漂移被当作独立同分布，没算趋势与阶跃。', 764, 564, 9,
    VDemoMuted);
  C.DrawText('3  每组 50 件是设的；组越小，组内 σ 越不稳。', 764, 588, 9,
    VDemoMuted);
  C.DrawText('4  公差 ±0.12 是设的；换公差绝对值变，"两个 σ"的关系不变。',
    764, 612, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '两个都报');
end;

procedure TCpkGapScene.Render(const C: TLearnCanvas; const W, H: Integer;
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
