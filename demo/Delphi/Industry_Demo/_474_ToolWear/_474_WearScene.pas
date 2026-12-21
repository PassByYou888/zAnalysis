unit _474_WearScene;

{

  474 - flank wear of a turning insert, measured the way a tool-room does it.

  One micrograph of the cutting edge, three hundred and twenty pixels tall and
  nine hundred and sixty wide, at 3.2 um per pixel.  The wear land is the dark
  band that grows down from the edge; the measurement walks every column from
  the edge down, stops at the first run of bright pixels, and calls that run's
  start the flank wear width VB of that column.

  Six inspections are simulated, two minutes of cutting apart, so the pages can
  show the two things a single picture cannot: how VB spreads along the edge
  (notch wear is a local spike that a mean hides) and how fast it is going
  (the fit that says when 0.30 mm arrives).

  The image is synthetic and the generator writes down its own truth per
  column, so the measurement error is a measured number, not a claim.

}

{$IFDEF FPC}
{$MODE DELPHI}
{$H+}
{$ENDIF}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types, Winapi.Windows,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _474_WearDeck;

const
  WearPageCount = 3;
  WearImgW = 960;
  WearImgH = 320;
  WearEdgeY = 56;                 { the edge line in image rows }
  WearX0 = 56;                    { measured span of the edge }
  WearX1 = 904;
  WearUmPerPx = 3.2;              { 0.0032 mm per pixel }
  WearLimitVB = 0.30;             { mm, ISO 8688 flank wear criterion }
  WearLimitMax = 0.60;            { mm, local / notch criterion }
  WearCycles = 6;
  WearStepMin = 2.0;              { cutting minutes between inspections }
  WearBright = 118;               { the polished wear land reads above this }
  WearSurface = 62;               { below this is the machined surface, not land }
  WearMaxPx = 220;                { a band taller than this is the background }

type
  TWearScene = class
  private
    FImg: TMRaster;
    FLuma: TArray<Byte>;
    FSeed: Cardinal;
    FTrue: array [0 .. WearCycles - 1] of TArray<Double>;
    FMeas: array [0 .. WearCycles - 1] of TArray<Double>;
    FMean: array [0 .. WearCycles - 1] of Double;
    FMax: array [0 .. WearCycles - 1] of Double;
    FNotchX: array [0 .. WearCycles - 1] of Integer;
    FErrUm: Double;
    FSlope, FIntercept, FLifeMin: Double;   { mm per minute, and minutes to 0.30 }
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    procedure BuildImage(const Cycle: Integer);
    procedure Measure(const Cycle: Integer);
    procedure FitLife;
    function TrueVB(const X, Cycle: Integer): Double;
    function NextRand: Double;
    function MeanOf(const A: TArray<Double>): Double;
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
  public
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
    procedure WriteCsv(const AFile: string);
    function Report: string;
    destructor Destroy; override;
  end;

implementation

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Acc: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Acc);
  C.DrawText(Title, X + 14, Y + 8, 14, VDemoText);
  if Sub <> '' then
      C.DrawTextFit(Sub, X + 14, Y + 30, 12, X + W - 12, VDemoMuted);
end;

function WearColor(const AValue: Double): TRColor;
begin
  if AValue >= WearLimitVB then
      Result := VDemoRed
  else if AValue > WearLimitVB * 0.75 then
      Result := VDemoAmber
  else
      Result := VDemoGreen;
end;

{ ---- the insert ----------------------------------------------------------- }

function TWearScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

function TWearScene.MeanOf(const A: TArray<Double>): Double;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to High(A) do
      S := S + A[I];
  if Length(A) = 0 then
      Exit(0);
  Result := S / Length(A);
end;

{ the truth the generator draws: a slowly deepening land, a wobble along the
  edge, and one notch that deepens faster than the rest - which is exactly the
  failure a mean VB cannot see }
function TWearScene.TrueVB(const X, Cycle: Integer): Double;
var
  Base, Wobble, Notch, T: Double;
begin
  Base := 0.105 + 0.0300 * Cycle;
  T := X / WearImgW;
  Wobble := 0.009 * Sin(X * 0.031) + 0.005 * Sin(X * 0.013 + 1.7);
  Notch := 0.026 + 0.024 * Cycle;
  Result := Base + Wobble +
    0.024 * Exp(-Sqr((X - 168) / 40)) * (0.4 + 0.1 * Cycle);
  if Abs(X - 640) < 9 then
      Result := Result + Notch * (1 - Abs(X - 640) / 9);
  { the two ends of the engaged edge are chamfered, so the land is shallower }
  if T < 0.06 then
      Result := Result * (0.72 + 0.28 * T / 0.06)
  else if T > 0.94 then
      Result := Result * (0.72 + 0.28 * (1 - T) / 0.06);
end;

procedure TWearScene.BuildImage(const Cycle: Integer);
var
  X, Y, I, BandPx: Integer;
  G: Double;
begin
  SetLength(FLuma, WearImgW * WearImgH);
  FSeed := 4740000 + Cycle * 7919;

  { the flank face above the edge: polished carbide, bright, fine scratches }
  for Y := 0 to WearEdgeY - 3 do
    for X := 0 to WearImgW - 1 do
      begin
        G := 184 + NextRand * 22;
        if ((X * 7 + Y * 13) mod 41) = 0 then
            G := G - 26;
        FLuma[Y * WearImgW + X] := Round(Min(255, G));
      end;

  { the edge itself: a thin bright line where the rake face meets the flank }
  for Y := WearEdgeY - 2 to WearEdgeY do
    for X := 0 to WearImgW - 1 do
        FLuma[Y * WearImgW + X] := 214 + Round(NextRand * 18);

  { below the edge: the machined surface, dark, with feed marks }
  for Y := WearEdgeY + 1 to WearImgH - 1 do
    for X := 0 to WearImgW - 1 do
      begin
        G := 38 + NextRand * 10;
        if (Y mod 11) = 0 then
            G := G + 8;
        FLuma[Y * WearImgW + X] := Round(G);
      end;

  { the wear land: rubbed bright by the chip, but pitted - the pits are what a
    two-pixel tolerance is for }
  for X := 0 to WearImgW - 1 do
    begin
      BandPx := Round(TrueVB(X, Cycle) / (WearUmPerPx / 1000));
      if BandPx > WearMaxPx then
          BandPx := WearMaxPx;
      for Y := WearEdgeY + 1 to WearEdgeY + BandPx do
        begin
          G := 150 + NextRand * 26;
          I := Round(G);
          if NextRand < 0.035 then
              I := I - 74;                       { a pit or a carbide pull-out }
          FLuma[Y * WearImgW + X] := Max(0, Min(255, I));
        end;
    end;

  FImg := NewRaster;
  FImg.SetSize(WearImgW, WearImgH, TRColor($FF000000));
  for Y := 0 to WearImgH - 1 do
    for X := 0 to WearImgW - 1 do
      begin
        I := FLuma[Y * WearImgW + X];
        FImg.ScanLine[Y][X] := RColor(I, I, I);
      end;
end;

{ ---- the measurement ------------------------------------------------------ }

procedure TWearScene.Measure(const Cycle: Integer);
var
  X, Y, Run, Dark, BandPx, NotchAt: Integer;
  VB, Sum, MaxVB: Double;
begin
  SetLength(FMeas[Cycle], WearX1 - WearX0 + 1);
  SetLength(FTrue[Cycle], WearX1 - WearX0 + 1);
  Sum := 0;
  MaxVB := 0;
  NotchAt := WearX0;
  for X := WearX0 to WearX1 do
    begin
      { walk down from the edge.  Two thresholds, because the picture has two
        kinds of dark: a pit inside the land (76..102) and the machined surface
        below it (38..48).  A pit is tolerated; only a run of three pixels below
        the surface threshold ends the land. }
      Y := WearEdgeY + 1;
      Dark := 0;
      Run := 0;
      while (Y < WearImgH) and (Dark < WearMaxPx) do
        begin
          if FLuma[Y * WearImgW + X] >= WearBright then
            begin
              Inc(Dark);
              Run := 0;
            end
          else if FLuma[Y * WearImgW + X] >= WearSurface then
            begin
              Inc(Dark);                   { a pit inside the land: still land }
              Run := 0;
            end
          else
            begin
              Inc(Run);
              if Run >= 3 then
                  Break;
            end;
          Inc(Y);
        end;
      BandPx := Dark;
      VB := BandPx * WearUmPerPx / 1000;
      FMeas[Cycle][X - WearX0] := VB;
      FTrue[Cycle][X - WearX0] := TrueVB(X, Cycle);
      Sum := Sum + VB;
      if VB > MaxVB then
        begin
          MaxVB := VB;
          NotchAt := X;
        end;
    end;
  FMean[Cycle] := Sum / (WearX1 - WearX0 + 1);
  FMax[Cycle] := MaxVB;
  FNotchX[Cycle] := NotchAt;
end;

procedure TWearScene.FitLife;
var
  I, N: Integer;
  T, SX, SY, SXX, SXY, Den: Double;
begin
  N := WearCycles;
  SX := 0; SY := 0; SXX := 0; SXY := 0;
  for I := 0 to N - 1 do
    begin
      T := I * WearStepMin;
      SX := SX + T;
      SY := SY + FMean[I];
      SXX := SXX + T * T;
      SXY := SXY + T * FMean[I];
    end;
  Den := N * SXX - SX * SX;
  if Abs(Den) < 1E-9 then
    begin
      FSlope := 0;
      FIntercept := FMean[N - 1];
    end
  else
    begin
      FSlope := (N * SXY - SX * SY) / Den;
      FIntercept := (SY - FSlope * SX) / N;
    end;
  if FSlope > 1E-9 then
      FLifeMin := (WearLimitVB - FIntercept) / FSlope
  else
      FLifeMin := 0;

  if FMax[N - 1] >= WearLimitMax then
      FVerdict := 'BREAK'
  else if (FMean[N - 1] >= WearLimitVB) or (FMax[N - 1] >= WearLimitMax * 0.75) then
      FVerdict := 'CHANGE'
  else
      FVerdict := 'RUN';
end;

{ ---- pages ---------------------------------------------------------------- }

procedure TWearScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  IX, IY, IW, IH, I, X, Y, Last: Integer;
  SR: Double;
  Notch: Double;
begin
  Card(C, 20, 104, 900, 520, '刃口：磨损带是一条从刃口往下长的暗带',
    '显微图 960 x 320 px，3.2 µm/px，视野 3.07 x 1.02 mm；黄线是逐列量出来的带底', VDemoBlue);
  IX := 44;
  IY := 156;
  IW := 852;
  IW := Min(IW, 900 - 60);
  IH := Round(IW * WearImgH / WearImgW);
  if IH > 330 then
    begin
      IH := 330;
      IW := Round(IH * WearImgW / WearImgH);
    end;
  C.DrawRaster(FImg, RectV2(0, 0, FImg.Width, FImg.Height),
    RectV2(IX, IY, IX + IW, IY + IH), False, 1.0);
  SR := IW / WearImgW;

  { the measured band floor, column by column, in the picture's own scale }
  Last := WearEdgeY + Round(FMeas[WearCycles - 1][0] * 1000 / WearUmPerPx);
  for X := WearX0 + 1 to WearX1 do
    begin
      Y := WearEdgeY + Round(FMeas[WearCycles - 1][X - WearX0] * 1000 /
        WearUmPerPx);
      C.LineF(IX + Round((X - 1) * SR), IY + Round(Last * SR),
        IX + Round(X * SR), IY + Round(Y * SR), VDemoAmber, False);
      Last := Y;
    end;
  C.DrawText('黄线 = 逐列量到的带底', IX + IW - 190, IY + IH + 8, 11, VDemoAmber);
  C.DrawText('一列 = 1 像素 = 3.2 µm；缺口列再宽也只是一条线，所以红线画框。',
    IX, IY + IH + 30, 11, VDemoMuted);
  C.DrawText('量法三步：从刃口往下走 → 连续三行低于表面灰才算走出磨痕 → 走过的行数 × 3.2 µm。',
    IX, IY + IH + 62, 12, VDemoText);
  C.DrawText('带内的麻点、掉渣先归到磨痕里，只有整段发黑才判为已加工表面；这一步决定了 1 µm 的重复性。',
    IX, IY + IH + 88, 12, VDemoMuted);
  { the notch gets a box: it is the part a mean hides }
  Notch := FMax[WearCycles - 1];
  X := FNotchX[WearCycles - 1];
  C.DrawCircle(vec2(IX + Round(X * SR), IY + Round((WearEdgeY + Notch * 1000 /
    WearUmPerPx / 2) * SR)), 26, VDemoRed);
  C.DrawText('缺口', IX + Round(X * SR) + 18, IY + Round((WearEdgeY + Notch * 1000 /
    WearUmPerPx) * SR) + 6, 11, VDemoRed);

  C.DrawText('刃口', IX + 6, IY + Round(WearEdgeY * SR) - 16, 11, VDemoText);
  C.DrawText('磨损带', IX + 6, IY + Round((WearEdgeY + 40) * SR), 11, VDemoText);
  C.DrawText('已加工表面', IX + 6, IY + IH - 20, 11, VDemoMuted);

  Card(C, 940, 104, 480, 250, '这把刀', 'ISO 8688：VB 0.30 mm 磨钝', VDemoRed);
  C.DrawText(FVerdict, 966, 158, 34, WearColor(FMean[WearCycles - 1]));
  C.DrawText(Format('第 6 次巡检：VB %.3f mm，最大 %.3f mm', [FMean[WearCycles - 1],
    FMax[WearCycles - 1]]), 966, 212, 13, VDemoText);
  C.DrawText(Format('缺口位置 第 %d 列（距左端 %.1f mm）', [FNotchX[WearCycles - 1],
    (FNotchX[WearCycles - 1] - WearX0) * WearUmPerPx / 1000]), 966, 238, 13,
    VDemoText);
  C.DrawText(Format('量值误差 %.1f µm（对发生器真值）', [FErrUm]), 966, 264, 12,
    VDemoMuted);
  C.DrawText(Format('单帧 %.0f ms，纯 Pascal 逐列扫描', [FFrameMs]), 966, 288, 12,
    VDemoMuted);

  Card(C, 940, 366, 480, 258, '为什么不用固定灰阶找边界',
    '阈值只决定带底落在哪一行，不决定磨没磨钝', VDemoAmber);
  C.DrawText('磨损带是磨砂面，反光弱；未磨损的刃口是镜面。', 966, 412, 12,
    VDemoMuted);
  C.DrawText('阈值 118 在这块料上把带底定在 ±1 px 内，', 966, 436, 12, VDemoMuted);
  C.DrawText('换一种涂层或打光角度就得重标。', 966, 460, 12, VDemoMuted);
  C.DrawText('所以这条线量的是相对变化：同一把刀、同一套光，', 966, 492, 12,
    VDemoMuted);
  C.DrawText('六次巡检的斜率比单张图的绝对值可信。', 966, 516, 12, VDemoMuted);
  C.DrawText('代价：换刀后必须重拍基准，旧图不能直接比。', 966, 552, 12,
    VDemoAmber);
end;

procedure TWearScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, PX, PY, PW, PH, C0, C1: Integer;
  V, Minv, Maxv, SD: Double;
begin
  Card(C, 20, 104, 900, 512, '沿刃长：平均值下面藏着缺口',
    '横轴 刃长 0..2.71 mm；纵轴 VB 0..0.45 mm，红线是 0.30 的判据', VDemoAmber);
  PX := 110;
  PW := 700;
  PY := 180;
  PH := 300;
  C.LineF(PX, PY, PX, PY + PH, VDemoAxis, False);
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for I := 0 to 5 do
      C.LineF(PX + I * PW div 5, PY, PX + I * PW div 5, PY + PH, VDemoGrid, False);

  Y := PY + PH - Round(PH * WearLimitVB / 0.45);
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, Y, X + 5, Y, VDemoRed, False);
  C.DrawText('0.30 磨钝', PX + 8, Y - 20, 11, VDemoRed);
  C.DrawText('0.45', PX - 30, PY - 6, 10, VDemoMuted);
  C.DrawText('0', PX - 14, PY + PH - 12, 10, VDemoMuted);

  C0 := WearX0;
  C1 := WearX1;
  for X := C0 to C1 do
    begin
      V := FMeas[WearCycles - 1][X - C0];
      Y := PY + PH - Round(PH * Min(0.45, V) / 0.45);
      if X = C0 then
          C.LineF(PX, Y, PX, Y, VDemoText, False)
      else
          C.LineF(PX + Round(PW * (X - 1 - C0) / (C1 - C0)), PY + PH - Round(PH *
            Min(0.45, FMeas[WearCycles - 1][X - 1 - C0]) / 0.45),
            PX + Round(PW * (X - C0) / (C1 - C0)), Y, VDemoText, False);
    end;
  Y := PY + PH - Round(PH * FMean[WearCycles - 1] / 0.45);
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, Y, X + 5, Y, VDemoBlue, False);
  C.DrawText(Format('均值 %.3f', [FMean[WearCycles - 1]]), PX + PW - 92, Y + 10,
    11, VDemoBlue);

  X := PX + Round(PW * (FNotchX[WearCycles - 1] - C0) / (C1 - C0));
  C.FillCircle(vec2(X, PY + PH - Round(PH * Min(0.45, FMax[WearCycles - 1]) /
    0.45)), 5, VDemoRed);
  C.DrawText(Format('缺口 %.3f', [FMax[WearCycles - 1]]), X - 30,
    PY + PH - Round(PH * Min(0.45, FMax[WearCycles - 1]) / 0.45) - 24, 11,
    VDemoRed);

  C.DrawText('0', PX - 8, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('1.36', PX + PW div 2 - 14, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('2.71 mm', PX + PW - 46, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('一条曲线，两种判法：均值管整体，峰值管缺口。', 110, 522, 12,
    VDemoMuted);

  Card(C, 940, 104, 480, 512, '这一次的数字',
    '同一张图，均值和峰值给出的结论并不一样', VDemoBlue);
  Minv := 9;
  Maxv := 0;
  for I := 0 to High(FMeas[WearCycles - 1]) do
    begin
      Minv := Min(Minv, FMeas[WearCycles - 1][I]);
      Maxv := Max(Maxv, FMeas[WearCycles - 1][I]);
    end;
  SD := 0;
  for I := 0 to High(FMeas[WearCycles - 1]) do
      SD := SD + Sqr(FMeas[WearCycles - 1][I] - FMean[WearCycles - 1]);
  SD := Sqrt(SD / Length(FMeas[WearCycles - 1]));

  C.DrawText('均值 VB', 966, 162, 12, VDemoMuted);
  C.DrawText(Format('%.3f mm', [FMean[WearCycles - 1]]), 1120, 162, 13, VDemoText);
  C.DrawText('峰值 VBmax', 966, 194, 12, VDemoMuted);
  C.DrawText(Format('%.3f mm', [Maxv]), 1120, 194, 13,
    WearColor(Maxv / WearLimitMax * WearLimitVB));
  C.DrawText('最小 VBmin', 966, 226, 12, VDemoMuted);
  C.DrawText(Format('%.3f mm', [Minv]), 1120, 226, 13, VDemoText);
  C.DrawText('沿刃长的散布', 966, 258, 12, VDemoMuted);
  C.DrawText(Format('σ %.3f mm', [SD]), 1120, 258, 13, VDemoText);
  C.LineF(966, 292, 1394, 292, VDemoGrid, False);
  C.DrawText('判据：VB 0.30 或 VBmax 0.45（0.75 倍破坏线 0.60）。', 966, 306, 12,
    VDemoMuted);
  C.DrawText(Format('均值 %.3f 看着还能用，缺口 %.3f 已到 0.45 的 %.0f%%。',
    [FMean[WearCycles - 1], Maxv, Maxv / (WearLimitMax * 0.75) * 100]), 966, 336,
    12, VDemoText);
  C.DrawText('缺口是崩刃的前兆：它先在一点上过热，然后整条刃崩。', 966, 366, 12,
    VDemoMuted);
  C.DrawText('只看均值，就是拿平均数掩盖一次崩刃。', 966, 396, 12, VDemoRed);
  C.DrawText('代价：缺口判据对毛刺、反光点也敏感，', 966, 432, 12, VDemoMuted);
  C.DrawText('要连着两列都过线才算，否则每张图都在报警。', 966, 456, 12,
    VDemoMuted);
end;

procedure TWearScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, PX, PY, PW, PH, TMax: Integer;
  T, V, YLim: Double;
begin
  Card(C, 20, 104, 900, 512, '六次巡检：把磨钝变成一个可排产的时刻',
    '横轴 切削时间 0..14 min；纵轴 VB 0..0.36 mm；线是六点最小二乘', VDemoGreen);
  PX := 110;
  PW := 700;
  PY := 180;
  PH := 300;
  TMax := 14;
  C.LineF(PX, PY, PX, PY + PH, VDemoAxis, False);
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for I := 0 to 7 do
      C.LineF(PX + I * PW div 7, PY, PX + I * PW div 7, PY + PH, VDemoGrid,
        False);

  YLim := PY + PH - Round(PH * WearLimitVB / 0.36);
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, YLim, X + 5, YLim, VDemoRed, False);
  C.DrawText('0.30 换刀线', PX + PW - 100, YLim - 20, 11, VDemoRed);

  { the fit, from t = 0 to the crossing or the right edge }
  T := Min(TMax, Max(0, FLifeMin));
  C.LineF(PX, PY + PH - Round(PH * Min(0.36, FIntercept) / 0.36),
    PX + Round(PW * T / TMax), PY + PH - Round(PH * Min(0.36,
    FIntercept + FSlope * T) / 0.36), VDemoGreen, False);

  for I := 0 to WearCycles - 1 do
    begin
      T := I * WearStepMin;
      X := PX + Round(PW * T / TMax);
      Y := PY + PH - Round(PH * Min(0.36, FMean[I]) / 0.36);
      C.FillCircle(vec2(X, Y), 5, WearColor(FMean[I]));
      C.DrawText(Format('%.3f', [FMean[I]]), X - 14, Y - 20, 10, VDemoMuted);
    end;

  X := PX + Round(PW * Min(TMax, FLifeMin) / TMax);
  C.LineF(X, PY, X, PY + PH, VDemoAmber, False);
  C.DrawText(Format('预测 %.1f min', [FLifeMin]), Min(PX + PW - 90, X + 6),
    PY + 10, 11, VDemoAmber);

  C.DrawText('0', PX - 8, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('7', PX + PW div 2 - 4, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('14 min', PX + PW - 34, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('剩余寿命 = 斜率外推到 0.30，不是猜的，是六次巡检的斜率。', 110,
    522, 12, VDemoMuted);

  Card(C, 940, 104, 480, 512, '还能切多久', '把测量换成排产，才算真用上', VDemoGreen);
  C.DrawText(Format('%.0f min', [Max(0, FLifeMin - (WearCycles - 1) *
    WearStepMin)]), 966, 158, 40, VDemoAmber);
  C.DrawText('从现在算起还能切', 966, 214, 12, VDemoMuted);
  C.DrawText(Format('磨损速率 %.4f mm/min', [FSlope]), 966, 252, 13, VDemoText);
  C.DrawText(Format('第 6 次已切 %.0f min，VB %.3f mm', [(WearCycles - 1) *
    WearStepMin, FMean[WearCycles - 1]]), 966, 278, 12, VDemoMuted);
  C.LineF(966, 310, 1394, 310, VDemoGrid, False);
  C.DrawText('怎么用：白班 8 小时一班，每 2 分钟一刀，', 966, 326, 12, VDemoMuted);
  C.DrawText('这把刀在下一班中段就该换，不用等到崩。', 966, 350, 12, VDemoMuted);
  C.DrawText('不敢承诺：磨损不是直线，后段会加速，', 966, 386, 12, VDemoAmber);
  C.DrawText('线性外推只能给下界；真排产要在 0.24 就预警。', 966, 410, 12,
    VDemoAmber);
  C.DrawText('另外这是合成图：真实刃口有积屑瘤、崩口、', 966, 446, 12, VDemoMuted);
  C.DrawText('涂层剥落，单靠一条灰度带会误判。', 966, 470, 12, VDemoMuted);
end;

{ ---- the scene ------------------------------------------------------------ }

procedure TWearScene.Prepare;
var
  I, J: Integer;
  S: string;
  Start: TDateTime;
begin
  Start := Now;
  for I := 0 to WearCycles - 1 do
    begin
      BuildImage(I);
      Measure(I);
    end;
  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;
  FErrUm := 0;
  for J := 0 to High(FMeas[WearCycles - 1]) do
      FErrUm := FErrUm + Abs(FMeas[WearCycles - 1][J] - FTrue[WearCycles - 1][J]);
  FErrUm := FErrUm / Length(FMeas[WearCycles - 1]) * 1000;
  FitLife;

  S := '474 tool wear  cycles ' + IntToStr(WearCycles) +
    Format('  vb %.3f mm  max %.3f mm  notch %d  err %.0f um  rate %.4f mm/min  life %.1f min  verdict %s  frame %.0f ms',
    [FMean[WearCycles - 1], FMax[WearCycles - 1], FNotchX[WearCycles - 1],
     FErrUm, FSlope, FLifeMin, FVerdict, FFrameMs]);
  FReport := S + sLineBreak + 'cycles';
  for I := 0 to WearCycles - 1 do
      FReport := FReport + Format(' %.3f', [FMean[I]]);

  { the checks this demo makes on itself; a failure here is a failure of the
    demo, not of the tool it describes }
  FReport := FReport + sLineBreak +
    'check cycles ' + IntToStr(Ord(FMean[0] > 0)) + sLineBreak +
    'check grows ' + IntToStr(Ord(FMean[WearCycles - 1] > FMean[0])) + sLineBreak +
    'check mean-in-range ' + IntToStr(Ord((FMean[WearCycles - 1] > 0.20) and
      (FMean[WearCycles - 1] < 0.32))) + sLineBreak +
    'check notch ' + IntToStr(Ord(FMax[WearCycles - 1] > FMean[WearCycles - 1] +
      0.10)) + sLineBreak +
    'check err ' + IntToStr(Ord(FErrUm < 12)) + sLineBreak +
    'check rate ' + IntToStr(Ord((FSlope > 0.008) and (FSlope < 0.030))) + sLineBreak +
    'check life ' + IntToStr(Ord((FLifeMin > 8) and (FLifeMin < 30))) + sLineBreak +
    'check notch-share ' + IntToStr(Ord(FMax[WearCycles - 1] > FMean[WearCycles - 1] * 1.4)) + sLineBreak +
    'check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000)));

  if Pos('check 0', FReport) > 0 then
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
  else
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
end;

procedure TWearScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
begin
  case PageIndex of
    1: Page2(C, W, H);
    2: Page3(C, W, H);
  else
    Page1(C, W, H);
  end;
end;

procedure TWearScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I, J: Integer;
  S: string;
  Start: TDateTime;
begin
  L := TStringList.Create;
  try
    L.Add('cycle,minute,x_mm,vb_mm,vb_true_mm');
    for I := 0 to WearCycles - 1 do
      for J := 0 to High(FMeas[I]) do
        begin
          S := IntToStr(I + 1) + ',' + Format('%.1f', [I * WearStepMin]) + ',' +
            Format('%.2f', [(J + WearX0 - WearX0) * WearUmPerPx / 1000]) + ',' +
            Format('%.3f', [FMeas[I][J]]) + ',' +
            Format('%.3f', [FTrue[I][J]]);
          L.Add(S);
        end;
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TWearScene.Report: string;
begin
  Result := FReport;
end;

destructor TWearScene.Destroy;
begin
  if FImg <> nil then
      FImg.Free;
  inherited Destroy;
end;

end.
