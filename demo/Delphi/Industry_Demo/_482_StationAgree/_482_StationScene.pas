unit _482_StationScene;

{

  482 - two stations, one lot, and the question nobody asks out loud.

  480 asked "is this still the same place".  481 asked "is the line still where
  it was".  482 asks something duller and much more expensive: are the two
  stations measuring the same thing at all.

  The trap is a good correlation coefficient.  Two stations that both read a
  level will line up on a scatter plot almost no matter what, because the parts
  themselves span the whole range - the spread is the signal, and both stations
  see the same spread.  R squared 0.90 and everyone signs off on "they agree,
  just subtract the offset".

  They do not agree.  Three numbers say so and none of them is a correlation:

    bias      the mean difference.  A constant offset can be calibrated away,
              which is exactly why it is the least interesting of the three.
    width     the 95 per cent limits of agreement: bias +- 1.96 sigma of the
              difference.  Calibration cannot remove this, because it is
              scatter, not offset.  Here it is wider than the tolerance the
              two stations are supposed to share.
    flips     the count of parts whose pass/fail answer actually differs.  Not
              a statistic - a shipment.

  A fourth number explains the width: repeatability.  Station B re-reads the
  same part to 0.42 levels, station A to 0.06.  That is where the scatter comes
  from, and it is visible on the part, not in the analytics.

  Everything here is synthetic and says so.  What is not synthetic is the order
  of the argument: correlation, then bias, then width, then the count of parts
  that changed hands, then the decision.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _482_StationDeck;

const
  PartN = 24;
  { the line both stations are supposed to answer: at or under it, release }
  Lim = 3.20;
  { what the metrology plan allows the two stations to differ by }
  TolBand = 1.00;
  { and what it allows the mean difference to be }
  BiasMax = 0.25;
  { station B is the cheap one }
  SigA = 0.06;
  SigB = 0.48;
  TrueBias = 0.55;
  LevLo = 1.45;
  LevHi = 3.85;

type
  TPart = record
    Lev: Double;
    A1, A2, B1, B2: Double;
    MA, MB: Double;
    D: Double;
    DevA, DevB: Double;
    PassA, PassB: Boolean;
    Flip: Boolean;
  end;

  TStationScene = class
  private
    FPart: array [0 .. PartN - 1] of TPart;
    FSeed: Cardinal;
    FBias: Double;
    FSd: Double;
    FLoA0, FLoA1: Double;
    FRptA, FRptB: Double;
    FR2: Double;
    FR2Win: Double;
    FWinN: Integer;
    FMaxDev: Double;
    FWorst: Integer;
    FOutLoA: Integer;
    FFlips: Integer;
    FFlipCal: Integer;
    FVerdict: string;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    function SliceOf(const V: TArray<Double>): Double;
    function RmsOf(const V: TArray<Double>): Double;
    function CorrOf(const A, B: TArray<Double>): Double;
    procedure ComputeWindow;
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

procedure Para(const C: TLearnCanvas; const X, Y, MaxW, Size, LineH: Integer;
  const Col: TRColor; const Text: string);
var
  P, MaxC, Line, L: Integer;
begin
  { CJK has no spaces, so a paragraph wraps by character count }
  MaxC := Max(8, MaxW div (Size + 1));
  L := Length(Text);
  P := 1;
  Line := 0;
  while P <= L do
    begin
      C.DrawText(Copy(Text, P, MaxC), X, Y + Line * LineH, Size, Col);
      Inc(P, MaxC);
      Inc(Line);
    end;
end;

{ a value on a vertical axis: YTop is Lo, YBot is Hi }
function YOf(const V, Lo, Hi: Double; const YTop, YBot: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(YBot);
  Result := YBot - Round((V - Lo) / (Hi - Lo) * (YBot - YTop));
end;

{ a value on a horizontal axis }
function XOf(const V, Lo, Hi: Double; const XLeft, XRight: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(XLeft);
  Result := XLeft + Round((V - Lo) / (Hi - Lo) * (XRight - XLeft));
end;

{ Delphi's Format has no '+' flag; write the sign out }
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

{ a five pixel ring: a station A reading, so a filled dot can mean B }
procedure Ring(const C: TLearnCanvas; const X, Y: Integer; const Col: TRColor);
begin
  C.FillRect(X - 4, Y - 4, X + 4, Y - 2, Col);
  C.FillRect(X - 4, Y + 2, X + 4, Y + 4, Col);
  C.FillRect(X - 4, Y - 4, X - 2, Y + 4, Col);
  C.FillRect(X + 2, Y - 4, X + 4, Y + 4, Col);
end;

constructor TStationScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($482017);
end;

function TStationScene.NextRand: Double;
begin
  FSeed := Cardinal(Int64(FSeed) * 1103515245 + 12345);
  Result := ((FSeed shr 8) and $FFFFFF) / $1000000;
end;

{ three uniforms: the demo needs a bell, and this is enough of one }
function TStationScene.Gauss(const Sigma: Double): Double;
begin
  Result := (NextRand + NextRand + NextRand - 1.5) * 2 * Sigma;
end;

function TStationScene.SliceOf(const V: TArray<Double>): Double;
var
  I: Integer;
  M, S: Double;
begin
  Result := 0;
  if Length(V) < 2 then
      Exit;
  M := 0;
  for I := 0 to High(V) do
      M := M + V[I];
  M := M / Length(V);
  S := 0;
  for I := 0 to High(V) do
      S := S + Sqr(V[I] - M);
  Result := Sqrt(S / (Length(V) - 1));
end;

function TStationScene.RmsOf(const V: TArray<Double>): Double;
var
  I: Integer;
  S: Double;
begin
  Result := 0;
  if Length(V) = 0 then
      Exit;
  S := 0;
  for I := 0 to High(V) do
      S := S + Sqr(V[I]);
  Result := Sqrt(S / Length(V));
end;

function TStationScene.CorrOf(const A, B: TArray<Double>): Double;
var
  I: Integer;
  Ma, Mb, Sab, Saa, Sbb: Double;
begin
  Result := 0;
  if (Length(A) < 2) or (Length(A) <> Length(B)) then
      Exit;
  Ma := 0;
  Mb := 0;
  for I := 0 to High(A) do
    begin
      Ma := Ma + A[I];
      Mb := Mb + B[I];
    end;
  Ma := Ma / Length(A);
  Mb := Mb / Length(B);
  Sab := 0;
  Saa := 0;
  Sbb := 0;
  for I := 0 to High(A) do
    begin
      Sab := Sab + (A[I] - Ma) * (B[I] - Mb);
      Saa := Saa + Sqr(A[I] - Ma);
      Sbb := Sbb + Sqr(B[I] - Mb);
    end;
  if (Saa > 0) and (Sbb > 0) then
      Result := Sab / Sqrt(Saa * Sbb);
end;

{ the correlation over the whole lot is propped up by the range of the parts.
  Restricted to the band that actually decides release or reject, the same two
  stations are barely related - and that band is the only part of the lot
  anybody is making decisions about. }
procedure TStationScene.ComputeWindow;
var
  I, N: Integer;
  WA, WB: TArray<Double>;
begin
  SetLength(WA, PartN);
  SetLength(WB, PartN);
  N := 0;
  for I := 0 to PartN - 1 do
    if (FPart[I].Lev >= 2.30) and (FPart[I].Lev <= 3.30) then
      begin
        WA[N] := FPart[I].MA;
        WB[N] := FPart[I].MB;
        Inc(N);
      end;
  SetLength(WA, N);
  SetLength(WB, N);
  FWinN := N;
  FR2Win := Sqr(CorrOf(WA, WB));
end;


procedure TStationScene.Prepare;
var
  I: Integer;
  DA, DB, DD, DVA, DVB: TArray<Double>;
  PBC: Boolean;
begin
  FSeed := Cardinal($482017);

  { ---- the lot, read twice on each station ---- }
  for I := 0 to PartN - 1 do
    begin
      with FPart[I] do
        begin
          Lev := LevLo + (LevHi - LevLo) * I / (PartN - 1);
          A1 := Lev + Gauss(SigA);
          A2 := Lev + Gauss(SigA);
          B1 := Lev + TrueBias + Gauss(SigB);
          B2 := Lev + TrueBias + Gauss(SigB);
          MA := (A1 + A2) / 2;
          MB := (B1 + B2) / 2;
          D := MB - MA;
          DevA := Abs(A1 - A2);
          DevB := Abs(B1 - B2);
          PassA := MA <= Lim;
          PassB := MB <= Lim;
          Flip := PassA <> PassB;
        end;
    end;

  { ---- the three numbers ---- }
  SetLength(DA, PartN);
  SetLength(DB, PartN);
  SetLength(DD, PartN);
  SetLength(DVA, PartN);
  SetLength(DVB, PartN);
  for I := 0 to PartN - 1 do
    begin
      DA[I] := FPart[I].MA;
      DB[I] := FPart[I].MB;
      DD[I] := FPart[I].D;
      DVA[I] := FPart[I].DevA;
      DVB[I] := FPart[I].DevB;
    end;

  FBias := 0;
  for I := 0 to PartN - 1 do
      FBias := FBias + DD[I];
  FBias := FBias / PartN;

  FSd := SliceOf(DD);
  FLoA0 := FBias - 1.96 * FSd;
  FLoA1 := FBias + 1.96 * FSd;

  { two repeats: the difference of a pair has sigma * sqrt(2) }
  FRptA := RmsOf(DVA) / Sqrt(2);
  FRptB := RmsOf(DVB) / Sqrt(2);

  FR2 := Sqr(CorrOf(DA, DB));
  ComputeWindow;

  FMaxDev := 0;
  FWorst := 1;
  FOutLoA := 0;
  FFlips := 0;
  FFlipCal := 0;
  for I := 0 to PartN - 1 do
    begin
      if Abs(FPart[I].D) > FMaxDev then
        begin
          FMaxDev := Abs(FPart[I].D);
          FWorst := I + 1;
        end;
      if (FPart[I].D < FLoA0) or (FPart[I].D > FLoA1) then
          Inc(FOutLoA);
      if FPart[I].Flip then
          Inc(FFlips);
      PBC := (FPart[I].MB - FBias) <= Lim;
      if FPart[I].PassA <> PBC then
          Inc(FFlipCal);
    end;

  if (Abs(FBias) > BiasMax) or ((FLoA1 - FLoA0) > TolBand) or (FFlips > 0) then
      FVerdict := 'NOT-AGREE'
  else
      FVerdict := 'AGREE';

  { ---- the scene's own arithmetic, so a wrong constant cannot hide behind a
    pretty page ---- }
  FCheckFail := 0;
  if Abs((FLoA1 - FLoA0) - 2 * 1.96 * FSd) > 0.01 then
      Inc(FCheckFail);
  if (FBias < 0.40) or (FBias > 0.75) then
      Inc(FCheckFail);
  if FRptB < 2.5 * FRptA then
      Inc(FCheckFail);
  if FFlips < 3 then
      Inc(FCheckFail);
  if FVerdict <> 'NOT-AGREE' then
      Inc(FCheckFail);
  if FR2Win >= FR2 then
      Inc(FCheckFail);

  FReport := Format('482 station agreement  parts %d  bias %.2f  sd %.2f  ' +
    'loa %.2f  tol %.2f  flips %d  flips_cal %d  rpt_a %.2f  rpt_b %.2f  ' +
    'r2 %.3f  r2_win %.3f  win_n %d  worst %d  outliers %d  verdict %s',
    [PartN, FBias, FSd, FLoA1 - FLoA0, TolBand, FFlips, FFlipCal, FRptA, FRptB,
     FR2, FR2Win, FWinN, FWorst, FOutLoA, FVerdict]) + sLineBreak +
    'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TStationScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('part,level_true,a1,a2,b1,b2,mean_a,mean_b,diff,pass_a,pass_b,flip');
    for I := 0 to PartN - 1 do
      with FPart[I] do
        L.Add(Format('%d,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f,%s,%s,%s',
          [I + 1, Lev, A1, A2, B1, B2, MA, MB, D,
           BoolToStr(PassA, True), BoolToStr(PassB, True),
           BoolToStr(Flip, True)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TStationScene.Report: string;
begin
  Result := FReport;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TStationScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, YA, YB, XL, XR, YT, YB2, YG: Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '两个工位量的，到底是不是一回事',
    Format('%d 片，两工位各读两次；偏倚 %.2f 级，界宽 %.2f 级，%d 片结论相反',
      [PartN, FBias, FLoA1 - FLoA0, FFlips]),
    '相关性回答不了这个问题，一致性才能。', VDemoAmber);

  Card(C, 24, 96, 900, 548, '逐片对照',
    '空心 = A 工位，实心 = B 工位，竖线是同一片的两个读数', VDemoBlue);

  XL := 100;
  XR := 884;
  YT := 210;
  YB2 := 512;

  for I := 1 to 3 do
    begin
      YG := YOf(1.0 + I * 0.75, 1.2, 4.0, YT, YB2);
      C.LineF(XL, YG, XR, YG, VDemoGrid, False);
      C.DrawText(Format('%.2f', [1.0 + I * 0.75]), 62, YG - 6, 9, VDemoMuted);
    end;

  { the line both stations are supposed to answer, drawn last so the grid
    cannot paint over it }
  YG := YOf(Lim, 1.2, 4.0, YT, YB2);
  C.LineF(XL, YG, XR, YG, VDemoRed, True);
  C.DrawText(Format('退回线 %.2f', [Lim]), XR - 92, YG + 6, 9, VDemoRed);
  C.LineF(XL, YB2, XR, YB2, VDemoGrid, False);
  C.LineF(XL, YT, XL, YB2, VDemoGrid, False);

  for I := 0 to PartN - 1 do
    begin
      X := XL + Round((I + 0.5) * (XR - XL) / PartN);
      YA := YOf(FPart[I].MA, 1.2, 4.0, YT, YB2);
      YB := YOf(FPart[I].MB, 1.2, 4.0, YT, YB2);
      C.LineF(X, YA, X, YB, ColIf(FPart[I].Flip, VDemoRed, VDemoGrid), False);
      Ring(C, X, YA, VDemoBlue);
      C.FillRect(X - 3, YB - 3, X + 4, YB + 4,
        ColIf(FPart[I].Flip, VDemoRed, VDemoAmber));
      if (I mod 4 = 3) or (I = 0) then
          C.DrawText(IntToStr(I + 1), X - 5, YB2 + 8, 9, VDemoMuted);
    end;

  C.DrawText('片号', XR - 4, YB2 + 26, 9, VDemoMuted);

  Card(C, 948, 96, 444, 258, '看着像什么', '两条读数落在一条斜带上', VDemoGreen);
  C.DrawText(Format('R2 = %.3f（全批 %d 片）', [FR2, PartN]), 968, 146, 19,
    VDemoGreen);
  C.DrawText(Format('偏倚 %.2f 级，像只是一条平移', [FBias]), 968, 182, 11,
    VDemoText);
  C.DrawText(Format('只看判退线附近 %d 片：R2 = %.3f', [FWinN, FR2Win]), 968,
    204, 11, VDemoRed);
  Para(C, 968, 232, 400, 10, 15, VDemoMuted,
    '全批的 R2 是量程撑起来的：片子从 1.45 跨到 3.85，两条读数当然同向。'
    + '把眼睛挪到真正要判的那一段，相关性就没了。');
  C.DrawText('减掉偏倚就一致了吗？往下看。', 968, 306, 10, VDemoAmber);

  Card(C, 948, 368, 444, 276, '实际是什么', '三样里有两样不合格', VDemoRed);
  C.DrawText(FVerdict, 968, 418, 22, VDemoRed);
  C.DrawText(Format('1  偏倚 %.2f 级，允许 %.2f', [FBias, BiasMax]), 968, 464,
    11, VDemoText);
  C.DrawText(Format('2  界宽 %.2f 级，容差 %.2f', [FLoA1 - FLoA0, TolBand]),
    968, 490, 11, VDemoText);
  C.DrawText(Format('3  %d 片在两工位结论相反', [FFlips]), 968, 516, 11,
    VDemoRed);
  Para(C, 968, 548, 400, 10, 15, VDemoMuted,
    '偏倚可以校准掉；界宽来自 B 工位自己的重复性，校准不动它。');

  DeckPageFooter(C, W, H, 1, 6, '总览', '同一批片子，两个工位各读两次');
end;

procedure TStationScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, AX0, AX1, AY0, AY1: Integer;
  Slope, Icpt, Sa, Sb, Saa, Sab, FL0, FL1: Double;
begin
  DeckHeader(C, W, 2, 6, '散点',
    'R2 0.90，然后所有人都签了字',
    'A 读数对 B 读数；虚线是完全一致，实线是最小二乘拟合',
    '相关系数是量程的函数，一致性界限不是。', VDemoGreen);

  Card(C, 24, 96, 700, 548, 'A 对 B',
    '24 片，两工位各取两次重复的均值', VDemoGreen);

  AX0 := 110;
  AX1 := 646;
  AY0 := 200;
  AY1 := 520;

  C.FillRect(AX0, AY0, AX1, AY1, $00151512);
  C.LineF(AX0, AY1, AX1, AY1, VDemoGrid, False);
  C.LineF(AX0, AY0, AX0, AY1, VDemoGrid, False);

  C.LineF(AX0, AY1, AX1, AY0, VDemoMuted, True);

  Sa := 0;
  Sb := 0;
  Saa := 0;
  Sab := 0;
  for I := 0 to PartN - 1 do
    begin
      Sa := Sa + FPart[I].MA;
      Sb := Sb + FPart[I].MB;
      Saa := Saa + Sqr(FPart[I].MA);
      Sab := Sab + FPart[I].MA * FPart[I].MB;
    end;
  Slope := (PartN * Sab - Sa * Sb) / Max(1E-9, PartN * Saa - Sqr(Sa));
  Icpt := (Sb - Slope * Sa) / PartN;

  { clip the fit to the box: with a bias this size it leaves the top right }
  FL0 := Max(1.2, (1.2 - Icpt) / Max(1E-6, Slope));
  FL1 := Min(4.0, (4.0 - Icpt) / Max(1E-6, Slope));
  if FL1 > FL0 then
      C.LineF(XOf(FL0, 1.2, 4.0, AX0, AX1),
        YOf(Slope * FL0 + Icpt, 1.2, 4.0, AY0, AY1),
        XOf(FL1, 1.2, 4.0, AX0, AX1),
        YOf(Slope * FL1 + Icpt, 1.2, 4.0, AY0, AY1), VDemoAmber, False);

  for I := 0 to PartN - 1 do
    begin
      X := XOf(FPart[I].MA, 1.2, 4.0, AX0, AX1);
      Y := YOf(FPart[I].MB, 1.2, 4.0, AY0, AY1);
      if FPart[I].Flip then
          C.FillRect(X - 5, Y - 5, X + 6, Y + 6, VDemoRed)
      else
          Ring(C, X, Y, VDemoBlue);
    end;

  C.DrawText('A 工位读数', AX0 + 220, AY1 + 18, 10, VDemoMuted);
  C.DrawText('B 工位读数', 30, AY0 + 130, 10, VDemoMuted);
  { x axis: 1.2 under the origin, 4.0 under the right end }
  C.DrawText('1.2', AX0 - 10, AY1 + 4, 9, VDemoMuted);
  C.DrawText('4.0', AX1 - 22, AY1 + 4, 9, VDemoMuted);
  { y axis: 4.0 at the top, 1.2 at the bottom }
  C.DrawText('4.0', AX0 - 26, AY0 - 4, 9, VDemoMuted);
  C.DrawText('1.2', AX0 - 26, AY1 - 12, 9, VDemoMuted);
  C.DrawText(Format('R2 = %.3f', [FR2]), AX0 + 14, AY0 + 10, 13, VDemoGreen);
  C.DrawText(Format('斜率 %.3f  截距 %.2f', [Slope, Icpt]), AX0 + 14, AY0 + 30,
    9, VDemoMuted);
  C.DrawText('虚线 = 完全一致   实线 = 最小二乘拟合   ' +
    Format('红点 = %d 片结论相反的片', [FFlips]), AX0, AY1 + 40, 9, VDemoMuted);

  Card(C, 740, 96, 652, 548, '为什么相关系数会骗人', '', VDemoAmber);
  C.DrawText('1  R2 主要由量程决定', 760, 140, 12, VDemoText);
  Para(C, 760, 164, 610, 10, 15, VDemoMuted,
    Format('片子从 %.2f 跨到 %.2f 级，这个跨度两条读数共有。把 24 片换成 24 片'
    + '一模一样的片子，R2 立刻掉到 0，而两个工位一点没变。', [LevLo, LevHi]));
  C.DrawText('2  一收窄到判退线附近，它就掉下来', 760, 216, 12, VDemoText);
  Para(C, 760, 240, 610, 10, 15, VDemoMuted,
    Format('只看 %.1f 到 %.1f 之间的 %d 片，R2 从 %.3f 掉到 %.3f。同一批数据、'
    + '同一对工位，变的只是量程。', [2.3, 3.3, FWinN, FR2, FR2Win]));
  C.DrawText('3  相关系数看不见平移', 760, 300, 12, VDemoText);
  Para(C, 760, 324, 610, 10, 15, VDemoMuted,
    Format('B 整体高 %.2f 级。这点差落在 3.20 那条线上就是一句话：'
    + '同一片，A 放行、B 判退。', [FBias]));
  C.DrawText('4  它更看不见散', 760, 368, 12, VDemoText);
  Para(C, 760, 392, 610, 10, 15, VDemoMuted,
    Format('B 的重复性 %.2f 级，A 的 %.2f 级。散度进不了 r，却直接进一致性界限，'
    + '而界限才是「这一片能不能放」的那把尺子。', [FRptB, FRptA]));
  C.DrawText('所以真正要算的是差，不是相关：', 760, 460, 11, VDemoAmber);
  Para(C, 760, 484, 610, 10, 15, VDemoText,
    Format('24 片的差值均值 %.2f 级，标准差 %.2f 级。', [FBias, FSd]));
  Para(C, 760, 522, 610, 10, 15, VDemoText,
    Format('95%% 一致性界限从 %.2f 到 %.2f 级。下一页把这三个数画出来。',
    [FLoA0, FLoA1]));

  DeckPageFooter(C, W, H, 2, 6, '散点', '相关 0.9 与一致 0 可以同时成立');
end;

procedure TStationScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, XL, XR, YT, YB2, YZ, YTol, YTolB: Integer;
  V, YD0, YD1: Double;
begin
  DeckHeader(C, W, 3, 6, '一致性',
    '一致性界限比容差还宽，这就是结论',
    '差值对均值（Bland-Altman）：偏倚、95% 界限、容差带',
    '校准只能搬走偏倚，搬不走宽度。', VDemoRed);

  Card(C, 24, 96, 760, 548, '差值对均值',
    '横轴两工位均值，纵轴 B 减 A（级）；黄线偏倚，绿线 ±容差，红虚线 95% 界限', VDemoRed);

  XL := 110;
  XR := 720;
  YT := 200;
  YB2 := 500;

  { the axis has to hold the limits of agreement, which can sit outside
    +-1: a bias of 0.62 puts the upper limit at 1.18 }
  YD0 := Min(-0.35, FLoA0 - 0.20);
  YD1 := Max(0.35, FLoA1 + 0.20);
  YZ := YOf(0, YD0, YD1, YT, YB2);

  C.FillRect(XL, YT, XR, YB2, $00151512);

  { the tolerance band the plan allows }
  YTol := YOf(TolBand / 2, YD0, YD1, YT, YB2);
  YTolB := YOf(-TolBand / 2, YD0, YD1, YT, YB2);
  C.FillRect(XL, YTol, XR, YTolB, $00122A18);
  C.LineF(XL, YTol, XR, YTol, VDemoGreen, True);
  C.LineF(XL, YTolB, XR, YTolB, VDemoGreen, True);
  C.DrawText('容差 +0.50', XL + 6, YTol - 14, 9, VDemoGreen);
  C.DrawText('容差 -0.50', XL + 6, YTolB + 3, 9, VDemoGreen);

  C.LineF(XL, YZ, XR, YZ, VDemoGrid, False);
  C.DrawText('0', 92, YZ - 6, 9, VDemoMuted);
  C.DrawText(Format('%.2f', [YD1]), 74, YT - 4, 9, VDemoMuted);
  C.DrawText(Format('%.2f', [YD0]), 74, YB2 - 10, 9, VDemoMuted);

  Y := YOf(FBias, YD0, YD1, YT, YB2);
  C.LineF(XL, Y, XR, Y, VDemoAmber, False);

  Y := YOf(FLoA1, YD0, YD1, YT, YB2);
  C.LineF(XL, Y, XR, Y, VDemoRed, True);
  C.DrawText(Format('+1.96sd = %.2f', [FLoA1]), XL + 6, Y - 15, 10, VDemoRed);

  Y := YOf(FLoA0, YD0, YD1, YT, YB2);
  C.LineF(XL, Y, XR, Y, VDemoRed, True);
  C.DrawText(Format('-1.96sd = %.2f', [FLoA0]), XL + 6, Y + 4, 10, VDemoRed);

  for I := 0 to PartN - 1 do
    begin
      V := (FPart[I].MA + FPart[I].MB) / 2;
      X := XOf(V, 1.2, 4.0, XL, XR);
      Y := YOf(FPart[I].D, YD0, YD1, YT, YB2);
      if (FPart[I].D < FLoA0) or (FPart[I].D > FLoA1) then
        begin
          C.FillRect(X - 5, Y - 5, X + 6, Y + 6, VDemoRed);
          C.DrawText(IntToStr(I + 1), X - 4, Y + 8, 9, VDemoRed);
        end
      else if FPart[I].Flip then
          C.FillRect(X - 4, Y - 4, X + 5, Y + 5, VDemoAmber)
      else
          Ring(C, X, Y, VDemoBlue);
    end;

  C.DrawText('2.0', XOf(2.0, 1.2, 4.0, XL, XR) - 8, YB2 + 8, 9, VDemoMuted);
  C.DrawText('3.0', XOf(3.0, 1.2, 4.0, XL, XR) - 8, YB2 + 8, 9, VDemoMuted);
  C.DrawText('两工位均值（级）', 540, YB2 + 28, 9, VDemoMuted);

  Card(C, 800, 96, 592, 548, '怎么读这张图', '', VDemoAmber);
  C.DrawText(Format('偏倚 %.2f 级', [FBias]), 820, 142, 18, VDemoAmber);
  Para(C, 820, 176, 550, 10, 15, VDemoMuted,
    '均值线。整体平移，可以用标准片校准掉；校准之后下面两条红线不动。');
  C.DrawText(Format('界限 %.2f .. %.2f，宽 %.2f', [FLoA0, FLoA1,
    FLoA1 - FLoA0]), 820, 222, 18, VDemoRed);
  Para(C, 820, 258, 550, 10, 15, VDemoMuted,
    Format('95%% 的差值落在这两条线里。宽度 %.2f 级，而量测计划只允许 %.2f 级。'
    + '超出去的意思是：同一片压在边界附近，两工位给出的结论可以相反。',
    [FLoA1 - FLoA0, TolBand]));
  C.DrawText(Format('越界 %d 片（红方框）', [FOutLoA]), 820, 326, 18,
    VDemoRed);
  Para(C, 820, 360, 550, 10, 15, VDemoMuted,
    Format('最大的一个差值在 %d 号片，%.2f 级。它不是界宽的意外，'
    + '它本身就是界宽的一部分。', [FWorst, FMaxDev]));
  C.DrawText('界宽是从哪来的：', 820, 416, 11, VDemoAmber);
  Para(C, 820, 442, 550, 10, 15, VDemoText,
    Format('差值标准差 %.2f 级。两次重复各取均值后，'
    + 'sd 约等于 sqrt(%.2f 平方 + %.2f 平方) / sqrt(2)。'
    + 'B 工位一个人扛了几乎全部散度。', [FSd, FRptA, FRptB]));

  DeckPageFooter(C, W, H, 3, 6, '一致性', '界宽与容差，这才是判据');
end;

procedure TStationScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, YA, YB, XL, XR: Integer;
begin
  DeckHeader(C, W, 4, 6, '重复性',
    '同一片读两次，B 工位自己就能跨过退回线',
    '每片两次重复的极差；上排 A 工位，下排 B 工位',
    '重复性不是精度，它是「同一句话说得不一样」。', VDemoBlue);

  Card(C, 24, 96, 760, 548, '两次重复的极差',
    '横轴片号，纵轴「第一次减第二次」的绝对值，单位：级', VDemoBlue);

  XL := 110;
  XR := 720;

  { the A row and the B row carry different scales: A is ten times tighter,
    and pretending otherwise would hide the only thing this page says }
  C.FillRect(XL, 214, XR, 372, $00151512);
  C.LineF(XL, 372, XR, 372, VDemoGrid, False);
  C.DrawText('A 工位', 52, 274, 10, VDemoBlue);
  C.DrawText('0.30', XL + 6, 218, 9, VDemoMuted);
  C.DrawText('0', XL + 6, 360, 9, VDemoMuted);

  C.FillRect(XL, 404, XR, 562, $00151512);
  C.LineF(XL, 562, XR, 562, VDemoGrid, False);
  C.DrawText('B 工位', 52, 464, 10, VDemoAmber);
  C.DrawText('1.0', XL + 6, 408, 9, VDemoMuted);
  C.DrawText('0', XL + 6, 550, 9, VDemoMuted);

  for I := 0 to PartN - 1 do
    begin
      X := XL + Round((I + 0.5) * (XR - XL) / PartN);
      YA := 372 - Round(Min(1.0, FPart[I].DevA / 0.30) * 158);
      C.FillRect(X - 4, YA - 2, X + 4, YA + 2, VDemoBlue);
      YB := 562 - Round(Min(1.0, FPart[I].DevB) * 158);
      C.FillRect(X - 4, YB - 2, X + 4, YB + 2,
        ColIf(FPart[I].DevB > 0.6, VDemoRed, VDemoAmber));
      if (I mod 4 = 3) or (I = 0) then
          C.DrawText(IntToStr(I + 1), X - 5, 566, 9, VDemoMuted);
    end;

  C.DrawText(Format('上排 A：sigma %.2f 级，两次读数几乎重合；' +
    '下排 B：sigma %.2f 级，同一片两次能差半级', [FRptA, FRptB]),
    116, 614, 9, VDemoText);

  Card(C, 800, 96, 592, 548, Format('%.2f 级是什么概念', [FRptB]), '', VDemoAmber);
  C.DrawText(Format('B 比 A 差 %.0f 倍', [FRptB / Max(0.001, FRptA)]), 820, 142,
    24, VDemoRed);
  Para(C, 820, 186, 550, 11, 18, VDemoText,
    Format('退回线是 %.2f 级。B 工位同一片读两次，标准差 %.2f 级，'
    + '两个读数之间差半级是常事。一片真值恰好压在线上的片子，'
    + 'B 工位第二次读就可能把它从放行翻成退回。', [Lim, FRptB]));
  Para(C, 820, 284, 550, 10, 16, VDemoMuted,
    '这不是判定规则的问题：规则再严，也挡不住同一句话两次说得不一样。'
    + '重复性必须先压到容差的十分之一以内，判据才谈得上可信；'
    + '这一批容差 1.00 级，十分之一是 0.10，A 够，B 差四倍。');
  C.DrawText('重复性从哪来：', 820, 390, 11, VDemoAmber);
  Para(C, 820, 414, 550, 10, 16, VDemoMuted,
    '光源不稳、对焦浮动、算法对边缘的敏感度，三样都按「次」变化，不按「片」变化。'
    + '所以它进不了偏倚，只能进界限，而界限才是判定时真正用的那把尺子。');
  C.DrawText(Format('B %.2f 级  /  A %.2f 级  /  容差 %.2f 级', [FRptB, FRptA,
    TolBand]), 820, 508, 11, VDemoText);

  DeckPageFooter(C, W, H, 4, 6, '重复性', '同一片，两次，两个工位');
end;

procedure TStationScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
  S: string;
begin
  DeckHeader(C, W, 5, 6, '判定',
    Format('结论相反的不是统计量，是 %d 片货', [FFlips]),
    '逐片列：真值、两工位读数、差值、两工位的放行/退回',
    '统计写进报告，翻转的那几片写进出货单。', VDemoRed);

  Card(C, 24, 96, 1392, 548, '逐片判定',
    Format('红行 = 两工位结论相反（%d 片）；退回线 %.2f 级', [FFlips, Lim]),
    VDemoRed);

  C.DrawText('片号', 56, 146, 10, VDemoMuted);
  C.DrawText('真值', 112, 146, 10, VDemoMuted);
  C.DrawText('A', 190, 146, 10, VDemoMuted);
  C.DrawText('B', 262, 146, 10, VDemoMuted);
  C.DrawText('B-A', 332, 146, 10, VDemoMuted);
  C.DrawText('A 判', 408, 146, 10, VDemoMuted);
  C.DrawText('B 判', 484, 146, 10, VDemoMuted);

  C.DrawText('片号', 748, 146, 10, VDemoMuted);
  C.DrawText('真值', 804, 146, 10, VDemoMuted);
  C.DrawText('A', 882, 146, 10, VDemoMuted);
  C.DrawText('B', 954, 146, 10, VDemoMuted);
  C.DrawText('B-A', 1024, 146, 10, VDemoMuted);
  C.DrawText('A 判', 1100, 146, 10, VDemoMuted);
  C.DrawText('B 判', 1176, 146, 10, VDemoMuted);

  for I := 0 to PartN - 1 do
    begin
      if I < 12 then
        begin
          X := 56;
          Y := 178 + I * 26;
        end
      else
        begin
          X := 748;
          Y := 178 + (I - 12) * 26;
        end;
      if FPart[I].Flip then
          C.FillRect(X - 6, Y - 5, X + 570, Y + 17, $00201818);
      C.DrawText(IntToStr(I + 1), X, Y, 10,
        ColIf(FPart[I].Flip, VDemoRed, VDemoMuted));
      C.DrawText(Format('%.2f', [FPart[I].Lev]), X + 56, Y, 10, VDemoMuted);
      C.DrawText(Format('%.2f', [FPart[I].MA]), X + 134, Y, 10, VDemoText);
      C.DrawText(Format('%.2f', [FPart[I].MB]), X + 206, Y, 10, VDemoText);
      C.DrawText(Sgn(FPart[I].D), X + 276, Y, 10,
        ColIf(FPart[I].Flip, VDemoRed, VDemoMuted));
      if FPart[I].PassA then
          S := '放行'
      else
          S := '退回';
      C.DrawText(S, X + 352, Y, 10, ColIf(FPart[I].PassA, VDemoGreen, VDemoRed));
      if FPart[I].PassB then
          S := '放行'
      else
          S := '退回';
      C.DrawText(S, X + 428, Y, 10, ColIf(FPart[I].Flip, VDemoRed,
        ColIf(FPart[I].PassB, VDemoGreen, VDemoRed)));
    end;

  C.DrawText(Format('%d 片里，%d 片两工位给了相反的结论。', [PartN, FFlips]),
    56, 506, 11, VDemoText);
  C.DrawText('挑出来看：偏倚把 B 的判定线整体抬高了半级多，B 的噪声再推一把，'
    + '跨线的片就散在判退线下方一整段里，不是只有紧贴线的那几片。',
    56, 532, 10, VDemoMuted);
  C.DrawText(Format('把 %.2f 级偏倚校准掉之后，仍有 %d 片相反：那部分是 B 的重复性，'
    + '校不掉。', [FBias, FFlipCal]), 56, 558, 10, VDemoAmber);
  C.DrawText('读法：红行是「一片货两个答案」；B−A 全为正，因为偏倚 ' + Sgn(FBias) + ' 级——'
    + '这一列本身就该是常数。', 56, 596, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 5, 6, '判定', '统计量落到单片上才叫后果');
end;

procedure TStationScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '四条出口，一条比一条贵',
    '共用一套 / 校准后共用 / 分别建模 / 停用其一',
    '先修重复性，再谈校准；顺序反了就是白花钱。', VDemoAmber);

  Card(C, 24, 100, 348, 380, '共用一套', '偏倚与界宽都在允许内', VDemoGreen);
  C.DrawText('不适用', 44, 152, 20, VDemoMuted);
  Para(C, 44, 200, 300, 10, 15, VDemoText,
    '前提是偏倚不超过 0.25、界宽不超过容差、零片翻转。这一批三条全不成立。');
  Para(C, 44, 268, 300, 10, 15, VDemoMuted,
    '共用是默认项，不是奖励项：它省的是模板、门限与培训，不是精度。');
  C.DrawText('代价：省下一套标准，但要求零片翻转。', 44, 372, 9, VDemoAmber);

  Card(C, 384, 100, 348, 380, '校准后共用', '减掉偏倚，再看界宽', VDemoAmber);
  C.DrawText(Format('仍差 %.2f 级', [FLoA1 - FLoA0]), 404, 152, 20, VDemoRed);
  Para(C, 404, 200, 300, 10, 15, VDemoText,
    Format('减掉 %.2f 级偏倚，界宽一点不变：%.2f 级。宽度来自 B 的重复性 '
    + '%.2f 级，校准是减法，搬不动散度。', [FBias, FLoA1 - FLoA0, FRptB]));
  Para(C, 404, 310, 300, 10, 15, VDemoAmber,
    '校准只能让两工位平均起来一样，不能让它们对同一片说同一句话。');

  Card(C, 744, 100, 348, 380, '分别建模', '一套门限变成两套', VDemoBlue);
  C.DrawText('可行', 764, 152, 20, VDemoBlue);
  Para(C, 764, 200, 300, 10, 15, VDemoText,
    'A 按自己的重复性定门限，B 按自己的定，各自都能自洽。代价是两套标准、'
    + '两份记录，以及「同一条产线两种结论」的解释成本。');
  Para(C, 764, 306, 300, 10, 15, VDemoMuted,
    '只在 B 无法改进、且两工位的片子不混流时才成立。');
  C.DrawText('代价：两套留档、两次审核、两种结论。', 764, 386, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '停用其一', 'B 现在不能单独判', VDemoRed);
  C.DrawText('建议先做', 1124, 152, 20, VDemoRed);
  Para(C, 1124, 200, 268, 10, 15, VDemoText,
    Format('B 的重复性 %.2f 级，是容差 %.2f 级的四成；压线的片子，它自己'
    + '两次读数就能翻案，判据谈不上可信。', [FRptB, TolBand]));
  Para(C, 1124, 296, 268, 10, 15, VDemoAmber,
    '先修光路与对焦，把重复性压到 0.10 级以内，再回来算一致性。');
  C.DrawText('代价：产能减半，或改单工位双次读数。', 1124, 372, 9, VDemoMuted);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '统计与单片，两条一起读',
    VDemoText);
  C.DrawText(Format('%d 片里 %d 片结论相反；偏倚 %.2f、界宽 %.2f、重复性差 %.0f 倍。',
    [PartN, FFlips, FBias, FLoA1 - FLoA0, FRptB / Max(0.001, FRptA)]), 44, 548,
    11, VDemoText);
  C.DrawText('先按 B 的读数把这几片全部挑出复判，别走 A 的放行结论。', 44, 578,
    10, VDemoAmber);
  C.DrawText('同时开一张设备整改单：重复性不压下去，校准做完也白做。', 44, 600,
    10, VDemoAmber);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  24 片是合成的：真值线性铺开，两工位共用同一个量程。', 764, 526,
    9, VDemoMuted);
  C.DrawText('2  只做平移意义上的偏倚，不含温漂与批次间漂移。', 764, 548, 9,
    VDemoMuted);
  C.DrawText('3  容差 1.00 级与退回线 3.20 级取自这条演示线，不是行业值。', 764,
    570, 9, VDemoMuted);
  C.DrawText('4  重复性按两次重复估，真实产线要按 3x5 或 10x3 的 R&R 做。', 764,
    592, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '四条出口 + 一张设备整改单');
end;

procedure TStationScene.Render(const C: TLearnCanvas; const W, H: Integer;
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
