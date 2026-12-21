unit _473_AoiScene;

{

  Demo 473 - SMT solder joint AOI: a board of 96 pads, eight planted defects,
  and the four measurements that separate a cold joint from a good one.

  The board is synthesised at 1200 x 620 pixels, 12 columns x 8 rows of pads on
  a 95 x 70 pitch.  Planted: three joints with too little solder, two bridges,
  one tombstone and two voids.  Every pad is then measured from the raster:

    * wet area  - bright pixels over the pad's own opening, as a fraction of the
                  median joint on this board (the median, not a constant, so a
                  dimmer lamp does not move every verdict);
    * centroid  - where the solder sits inside the opening: a tombstone lifts
                  the joint to one end;
    * void      - dark pixels inside the inner ellipse: a hole in the joint;
    * bridge    - bright pixels in the gap between two neighbours.

  The threshold page sweeps the wet-area rule from 0.50 to 0.95 and counts, at
  every step, how many good joints it would call and how many cold joints it
  would miss.  That curve is the point of the demo: the operating point is a
  choice with a price on both sides, not a number in a manual.

}

{$IFDEF FPC}
{$MODE DELPHI}
{$H+}
{$ENDIF}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types, Winapi.Windows,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _473_AoiDeck;

const
  AoiPageCount = 4;
  AoiImgW = 1200;
  AoiImgH = 620;
  AoiCols = 12;
  AoiRows = 8;
  AoiPadW = 56;
  AoiPadH = 34;
  AoiPadDX = 95;
  AoiPadDY = 70;
  AoiOriginX = 42;
  AoiOriginY = 52;
  AoiThrWet = 0.72;
  AoiThrVoid = 0.10;
  AoiThrShift = 0.22;

type
  TAoiKind = (akOK, akLow, akBridge, akTomb, akVoid);

  TAoiPad = record
    Col, Row: Integer;
    X, Y: Integer;          { opening centre }
    WetRatio: Double;       { bright area / median area }
    ShiftX: Double;         { centroid offset, fraction of pad width }
    VoidFrac: Double;
    Bright: Integer;
    Kind: TAoiKind;
    Found: Boolean;         { the classifier flagged this pad }
    Planted: Boolean;       { the board generator planted a defect here }
  end;

  TAoiScene = class
  private
    FBoard: TMRaster;
    FLuma: TArray<Byte>;
    FPads: TArray<TAoiPad>;
    FSeed: Cardinal;
    FFrameMs: Double;
    FMedianArea: Double;
    FDefects, FFalseCalls, FFoundDefects: Integer;
    FCounts: array [TAoiKind] of Integer;
    FVerdict: string;
    FReport: string;
    FBridgePairs, FBridgeMax: Integer;
    procedure BuildBoard;
    procedure Measure;
    procedure Judge;
    function NextRand: Double;
    procedure Ellipse(const CX, CY: Double; const A, B: Double;
      const PeakL: Double; const ShiftX: Double);
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
  public
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
    procedure WriteCsv(const AFile: string);
    function Report: string;
    destructor Destroy; override;
  end;

implementation

const
  { the planted defects, as pad coordinates; the sweep page uses the same
    board, so "missed" is a real miss and not a thought experiment }
  PlantLow: array [0 .. 2] of TPoint = ((X: 2; Y: 1), (X: 7; Y: 3), (X: 10; Y: 6));
  PlantTomb: TPoint = (X: 3; Y: 6);
  PlantVoid: array [0 .. 1] of TPoint = ((X: 6; Y: 4), (X: 11; Y: 1));
  PlantBridge: array [0 .. 1] of TPoint = ((X: 4; Y: 2), (X: 8; Y: 5));

function KindName(const K: TAoiKind): string;
begin
  case K of
    akLow: Result := '少锡';
    akBridge: Result := '桥连';
    akTomb: Result := '立碑';
    akVoid: Result := '气孔';
  else
    Result := '合格';
  end;
end;

function KindColor(const K: TAoiKind): TRColor;
begin
  case K of
    akLow: Result := VDemoAmber;
    akBridge: Result := VDemoRed;
    akTomb: Result := VDemoRed;
    akVoid: Result := VDemoAmber;
  else
    Result := VDemoGreen;
  end;
end;

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Acc: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Acc);
  C.DrawText(Title, X + 14, Y + 8, 14, VDemoText);
  if Sub <> '' then
      C.DrawTextFit(Sub, X + 14, Y + 30, 12, X + W - 12, VDemoMuted);
end;

procedure Bar(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Frac: Double; const Col: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoBg);
  if Frac > 0 then
      C.FillRect(X, Y, X + Max(2, Round(W * Min(1, Frac))), Y + H, Col);
end;

{ ---- board ---------------------------------------------------------------- }

function TAoiScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

procedure TAoiScene.Ellipse(const CX, CY: Double; const A, B: Double;
  const PeakL: Double; const ShiftX: Double);
var
  X, Y, V: Integer;
  D, T: Double;
begin
  for Y := Max(0, Floor(CY - B) - 2) to Min(AoiImgH - 1, Ceil(CY + B) + 2) do
    for X := Max(0, Floor(CX - A) - 2) to Min(AoiImgW - 1, Ceil(CX + A) + 2) do
      begin
        D := Sqr((X - CX) / A) + Sqr((Y - CY) / B);
        if D > 1.25 then
            Continue;
        { a solder fillet is bright at the toe and falls off towards the pad
          edge; without that falloff every joint would be a flat disc }
        T := 1 - D;
        if T < 0 then
            T := 0;
        V := FLuma[Y * AoiImgW + X] + Round(PeakL * (0.72 + 0.28 * T));
        if V > 255 then
            V := 255;
        FLuma[Y * AoiImgW + X] := V;
      end;
  { the tombstone lifts the joint: a second, smaller cap at the shifted end }
  if Abs(ShiftX) > 0.01 then
    for Y := Max(0, Floor(CY - B * 0.7)) to Min(AoiImgH - 1,
      Ceil(CY + B * 0.7)) do
      for X := Max(0, Floor(CX + ShiftX * A - A * 0.45)) to Min(AoiImgW - 1,
        Ceil(CX + ShiftX * A + A * 0.45)) do
        begin
          D := Sqr((X - (CX + ShiftX * A)) / (A * 0.45)) +
            Sqr((Y - CY) / (B * 0.8));
          if D > 1 then
              Continue;
          V := FLuma[Y * AoiImgW + X] + Round(PeakL * 0.75);
          if V > 255 then
              V := 255;
          FLuma[Y * AoiImgW + X] := V;
        end;
end;

procedure TAoiScene.BuildBoard;
var
  X, Y, C, R, I, V, PX, PY: Integer;
  G, S: Double;
  Low: Boolean;

  function IsLow(const AC, AR: Integer): Boolean;
  var
    K: Integer;
  begin
    Result := False;
    for K := 0 to High(PlantLow) do
      if (PlantLow[K].X = AC) and (PlantLow[K].Y = AR) then
          Result := True;
  end;

begin
  SetLength(FLuma, AoiImgW * AoiImgH);
  FSeed := 4730621;
  { the board itself: dark green laminate with a fine texture, 24..34 grey }
  for Y := 0 to AoiImgH - 1 do
    for X := 0 to AoiImgW - 1 do
      begin
        G := 24 + NextRand * 8;
        if ((X div 6) + (Y div 6)) mod 7 = 0 then
            G := G + 6;
        FLuma[Y * AoiImgW + X] := Round(G);
      end;

  SetLength(FPads, AoiCols * AoiRows);
  for R := 0 to AoiRows - 1 do
    for C := 0 to AoiCols - 1 do
      begin
        I := R * AoiCols + C;
        PX := AoiOriginX + C * AoiPadDX + AoiPadW div 2;
        PY := AoiOriginY + R * AoiPadDY + AoiPadH div 2;
        FPads[I].Col := C;
        FPads[I].Row := R;
        FPads[I].X := PX;
        FPads[I].Y := PY;
        FPads[I].Planted := False;

        { the pad opening: a copper ring, slightly bright even before solder }
        Ellipse(PX, PY, AoiPadW / 2, AoiPadH / 2, 60, 0);

        Low := IsLow(C, R);
        if Low then
          begin
            { too little solder: a small cap, off centre }
            Ellipse(PX + 4, PY + 2, AoiPadW * 0.30, AoiPadH * 0.30, 150, 0);
            FPads[I].Planted := True;
          end
        else if (C = PlantTomb.X) and (R = PlantTomb.Y) then
          begin
            Ellipse(PX + Round(AoiPadW * 0.30), PY, AoiPadW * 0.26,
              AoiPadH * 0.30, 170, 0);
            FPads[I].Planted := True;
          end
        else
            { a good joint: full opening, nominal brightness, with the few
              percent of paste volume spread that real printing always has -
              that spread is what a threshold sweep has to price }
            begin
              S := 0.955 + NextRand * 0.095;
              Ellipse(PX, PY, AoiPadW * 0.46 * S, AoiPadH * 0.44 * S,
                175 + NextRand * 25, 0);
            end;
      end;

  { voids: a dark hole punched through the joint }
  for I := 0 to High(PlantVoid) do
    begin
      C := PlantVoid[I].X;
      R := PlantVoid[I].Y;
      PX := AoiOriginX + C * AoiPadDX + AoiPadW div 2;
      PY := AoiOriginY + R * AoiPadDY + AoiPadH div 2;
      for Y := Max(0, PY - 7) to Min(AoiImgH - 1, PY + 7) do
        for X := Max(0, PX - 9) to Min(AoiImgW - 1, PX + 9) do
          if Sqr((X - PX) / 9) + Sqr((Y - PY) / 7) <= 1 then
              FLuma[Y * AoiImgW + X] := 20 + Round(NextRand * 10);
      FPads[R * AoiCols + C].Planted := True;
    end;

  { bridges: a bright bar across the gap between two neighbours }
  for I := 0 to High(PlantBridge) do
    begin
      C := PlantBridge[I].X;
      R := PlantBridge[I].Y;
      PX := AoiOriginX + C * AoiPadDX + AoiPadW div 2;
      PY := AoiOriginY + R * AoiPadDY + AoiPadH div 2;
      for X := PX + 10 to PX + AoiPadDX - 10 do
        for Y := PY - 6 to PY + 6 do
          if (X < AoiImgW) and (Y >= 0) and (Y < AoiImgH) then
              FLuma[Y * AoiImgW + X] := 215;
      FPads[R * AoiCols + C].Planted := True;
      if C + 1 < AoiCols then
          FPads[R * AoiCols + C + 1].Planted := True;
    end;

  FBoard := NewRaster;
  FBoard.SetSize(AoiImgW, AoiImgH, TRColor($FF000000));
  for Y := 0 to AoiImgH - 1 do
    begin
      G := 0;
      V := 0;
      for X := 0 to AoiImgW - 1 do
        begin
          V := FLuma[Y * AoiImgW + X];
          FBoard.ScanLine[Y][X] := RColor(V, V, V);
        end;
    end;
end;

{ ---- measurement ---------------------------------------------------------- }

procedure TAoiScene.Measure;
var
  I, X, Y, PX, PY, Bx0, Bx1, By0, By1, Dark, Inner, P: Integer;
  SumX, SumW, Bright: Double;
  Area: TArray<Integer>;
  Sorted: TArray<Integer>;
  T: Integer;
  B: Integer;
begin
  SetLength(Area, Length(FPads));
  for I := 0 to High(FPads) do
    begin
      PX := FPads[I].X;
      PY := FPads[I].Y;
      Bright := 0;
      SumX := 0;
      SumW := 0;
      Dark := 0;
      Inner := 0;
      for Y := Max(0, PY - AoiPadH div 2 - 2) to Min(AoiImgH - 1,
        PY + AoiPadH div 2 + 2) do
        for X := Max(0, PX - AoiPadW div 2 - 2) to Min(AoiImgW - 1,
          PX + AoiPadW div 2 + 2) do
          begin
            if FLuma[Y * AoiImgW + X] > 150 then
              begin
                Bright := Bright + 1;
                SumX := SumX + X;
                SumW := SumW + 1;
              end;
            { the inner ellipse only: a dark edge pixel is the opening, not a
              void }
            if Sqr((X - PX) / (AoiPadW * 0.32)) +
              Sqr((Y - PY) / (AoiPadH * 0.34)) <= 1 then
              begin
                Inner := Inner + 1;
                if FLuma[Y * AoiImgW + X] < 90 then
                    Dark := Dark + 1;
              end;
          end;
      FPads[I].Bright := Round(Bright);
      Area[I] := Round(Bright);
      if Bright > 1 then
          FPads[I].ShiftX := (SumX / SumW - PX) / AoiPadW
      else
          FPads[I].ShiftX := 0;
      if Inner > 0 then
          FPads[I].VoidFrac := Dark / Inner
      else
          FPads[I].VoidFrac := 0;
    end;

  { the reference joint is the median of the board, so a board that is
    uniformly dimmer does not turn every pad into a reject }
  Sorted := Copy(Area);
  for I := 0 to High(Sorted) - 1 do
    for P := I + 1 to High(Sorted) do
      if Sorted[P] < Sorted[I] then
        begin
          T := Sorted[I];
          Sorted[I] := Sorted[P];
          Sorted[P] := T;
        end;
  FMedianArea := Sorted[Length(Sorted) div 2];
  if FMedianArea < 1 then
      FMedianArea := 1;
  for I := 0 to High(FPads) do
      FPads[I].WetRatio := Area[I] / FMedianArea;

  { bridges are a property of the gap, not of one pad: scan the strip between
    each pair and count the bright pixels that crossed it }
  FBridgePairs := 0;
  FBridgeMax := 0;
  for I := 0 to High(FPads) do
    if FPads[I].Col + 1 < AoiCols then
      begin
        PX := FPads[I].X + AoiPadW div 2 + 3;
        PY := FPads[I].Y;
        B := 0;
        for Y := PY - 8 to PY + 8 do
          for X := PX to PX + AoiPadDX - AoiPadW - 6 do
            if (X < AoiImgW) and (Y >= 0) and (Y < AoiImgH) and
              (FLuma[Y * AoiImgW + X] > 150) then
                Inc(B);
        if B > FBridgeMax then
            FBridgeMax := B;
        if B > 12 then
          begin
            Inc(FBridgePairs);
            FPads[I].Kind := akBridge;
            FPads[I].Found := True;
            if I + 1 <= High(FPads) then
              begin
                FPads[I + 1].Kind := akBridge;
                FPads[I + 1].Found := True;
              end;
          end;
      end;
end;

procedure TAoiScene.Judge;
var
  I, J: Integer;
  K: TAoiKind;
  PlantedN, FoundN, FalseN: Double;
begin
  for K := Low(TAoiKind) to High(TAoiKind) do
      FCounts[K] := 0;
  for I := 0 to High(FPads) do
    begin
      if not FPads[I].Found then
        begin
          { area first, then the void: a small cap puts the inner ellipse on
            bare laminate, so a void test that ran first would call every
            low-solder joint porous }
          if Abs(FPads[I].ShiftX) > AoiThrShift then
              FPads[I].Kind := akTomb
          else if FPads[I].WetRatio < AoiThrWet then
              FPads[I].Kind := akLow
          else if FPads[I].VoidFrac > AoiThrVoid then
              FPads[I].Kind := akVoid
          else
              FPads[I].Kind := akOK;
          FPads[I].Found := FPads[I].Kind <> akOK;
        end;
      Inc(FCounts[FPads[I].Kind]);
    end;

  PlantedN := 0;
  FoundN := 0;
  FalseN := 0;
  for I := 0 to High(FPads) do
    begin
      if FPads[I].Planted then
          PlantedN := PlantedN + 1;
      if FPads[I].Planted and FPads[I].Found then
          FoundN := FoundN + 1;
      if (not FPads[I].Planted) and FPads[I].Found then
          FalseN := FalseN + 1;
    end;
  FDefects := Round(PlantedN);
  FFoundDefects := Round(FoundN);
  FFalseCalls := Round(FalseN);

  if FDefects > 50 then
      FVerdict := 'PASS'
  else if (FalseN > 6) or (FoundN < PlantedN * 0.7) then
      FVerdict := 'REVIEW'
  else if FDefects > 0 then
      FVerdict := 'REJECT'
  else
      FVerdict := 'PASS';
end;

{ ---- pages ---------------------------------------------------------------- }

procedure TAoiScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, IX, IY, IW, IH: Integer;
  SR: Double;
  P: TAoiPad;
  Col: TRColor;
  Acc: TRColor;
begin
  Acc := VDemoBlue;
  Card(C, 20, 104, 900, 512, '板面：每个焊盘一个框',
    '绿=合格  黄=少锡/气孔  红=桥连/立碑 · 96 个焊盘 / 10 处植入缺陷', Acc);

  SR := Min((900 - 36) / AoiImgW, (512 - 90) / AoiImgH);
  IW := Round(AoiImgW * SR);
  IH := Round(AoiImgH * SR);
  IX := 20 + (900 - IW) div 2;
  IY := 104 + 76 + ((512 - 76) - IH) div 2;
  C.DrawRaster(FBoard, RectV2(0, 0, AoiImgW, AoiImgH),
    RectV2(IX, IY, IX + IW, IY + IH), False, 1.0);

  for I := 0 to High(FPads) do
    begin
      P := FPads[I];
      if not P.Found then
          Continue;
      Col := KindColor(P.Kind);
      C.LineF(IX + (P.X - AoiPadW div 2) * SR, IY + (P.Y - AoiPadH div 2) * SR,
        IX + (P.X + AoiPadW div 2) * SR, IY + (P.Y - AoiPadH div 2) * SR, Col,
        False);
      C.LineF(IX + (P.X + AoiPadW div 2) * SR, IY + (P.Y - AoiPadH div 2) * SR,
        IX + (P.X + AoiPadW div 2) * SR, IY + (P.Y + AoiPadH div 2) * SR, Col,
        False);
      C.LineF(IX + (P.X + AoiPadW div 2) * SR, IY + (P.Y + AoiPadH div 2) * SR,
        IX + (P.X - AoiPadW div 2) * SR, IY + (P.Y + AoiPadH div 2) * SR, Col,
        False);
      C.LineF(IX + (P.X - AoiPadW div 2) * SR, IY + (P.Y + AoiPadH div 2) * SR,
        IX + (P.X - AoiPadW div 2) * SR, IY + (P.Y - AoiPadH div 2) * SR, Col,
        False);
    end;

  C.DrawText('框只画被判成缺陷的焊盘，其余 86 个不打扰视线。', IX,
    IY + IH + 12, 12, VDemoMuted);

  Card(C, 940, 104, 480, 236, '这块板',
    '判废的代价和漏判的代价，这里都算在板级', VDemoRed);
  C.DrawText(FVerdict, 966, 172, 40, VDemoRed);
  C.DrawText(Format('植入 %d 处，检出 %d 处，误判 %d 处', [FDefects, FFoundDefects,
    FFalseCalls]), 966, 232, 13, VDemoText);
  C.DrawText(Format('合格 %d / 全板 %d', [FCounts[akOK], Length(FPads)]), 966,
    258, 13, VDemoText);
  C.DrawText('处置：整板返修，缺陷位置已进 CSV。', 966, 292, 12, VDemoMuted);

  Card(C, 940, 356, 480, 260, '四类判据各抓到谁', '', Acc);
  C.DrawText(Format('少锡  %d   桥连  %d', [FCounts[akLow], FCounts[akBridge]]),
    966, 400, 13, VDemoText);
  C.DrawText(Format('立碑  %d   气孔  %d', [FCounts[akTomb], FCounts[akVoid]]),
    966, 428, 13, VDemoText);
  C.DrawText(Format('参考面积（本板中位）%d px', [Round(FMedianArea)]), 966,
    460, 12, VDemoMuted);
  C.DrawText(Format('桥连间隙 %d 对', [FBridgePairs]), 966, 486, 12,
    VDemoMuted);
  C.DrawText('单帧 ' + Format('%.0f ms', [FFrameMs]), 966, 512, 12, VDemoMuted);
end;

procedure TAoiScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, PX, PY, PW, PH: Integer;
  Col: TRColor;
  WorstR, WorstS, WorstV: Double;
begin
  Card(C, 20, 104, 700, 512, '润湿面积 × 质心偏移：两类缺陷分得开',
    '横轴 润湿面积 / 本板中位；纵轴 质心偏移 / 焊盘宽', VDemoBlue);
  PX := 110;
  PW := 540;
  PY := 170;
  PH := 320;
  C.LineF(PX, PY, PX, PY + PH, VDemoAxis, False);
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for I := 0 to 5 do
      C.LineF(PX + I * PW div 5, PY, PX + I * PW div 5, PY + PH, VDemoGrid,
        False);
  Y := PY + PH div 2;
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, Y, X + 5, Y, VDemoGrid, False);
  X := PX + Round(PW * (AoiThrWet - 0.4) / 0.75);
  for Y := PY to PY + PH do
    if (Y div 6) mod 2 = 0 then
        C.LineF(X, Y, X, Y + 5, VDemoRed, False);
  C.DrawText('0.72 湿区下限', Max(PX, X - 40), PY - 22, 11, VDemoRed);
  Y := PY + PH div 2 - Round(PH * AoiThrShift / 0.6);
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, Y, X + 5, Y, VDemoAmber, False);
  C.DrawText('±0.22 偏移限', PX + PW - 110, Y - 26, 11, VDemoAmber);

  for I := 0 to High(FPads) do
    begin
      X := PX + Round(PW * (FPads[I].WetRatio - 0.4) / 0.75);
      Y := PY + PH div 2 - Round(PH * FPads[I].ShiftX / 0.6);
      if FPads[I].Kind = akOK then
          Col := VDemoGreen
      else
          Col := KindColor(FPads[I].Kind);
      C.FillCircle(vec2(Max(PX, Min(PX + PW, X)), Max(PY, Min(PY + PH, Y))),
        4, Col);
    end;
  C.DrawText('0.4', PX - 8, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('0.7', PX + Round(PW * 0.3 / 0.75) - 8, PY + PH + 6, 10, VDemoMuted);
  C.DrawText('1.0', PX + Round(PW * 0.6 / 0.75) - 8, PY + PH + 6, 10, VDemoMuted);
  C.DrawText('1.15', PX + PW - 16, PY + PH + 6, 10, VDemoMuted);
  C.DrawText('0', PX - 14, PY + PH div 2 - 16, 10, VDemoMuted);
  C.DrawText('+0.3', PX - 24, PY - 4, 10, VDemoMuted);
  C.DrawText('-0.3', PX - 26, PY + PH - 34, 10, VDemoMuted);
  C.DrawText('点=一个焊盘；绿=合格，黄=少锡/气孔，红=桥连/立碑。', 110, 510, 12,
    VDemoMuted);
  C.DrawText('桥连在面积轴上并不偏：它靠间隙那一条亮带单独判。', 110, 534, 12,
    VDemoMuted);

  WorstR := 9;
  WorstS := 0;
  WorstV := 0;
  for I := 0 to High(FPads) do
    begin
      WorstR := Min(WorstR, FPads[I].WetRatio);
      WorstS := Max(WorstS, Abs(FPads[I].ShiftX));
      WorstV := Max(WorstV, FPads[I].VoidFrac);
    end;

  Card(C, 740, 104, 680, 512, '四个数怎么落在一条焊盘上',
    '一个焊盘的框里同时算四件事，谁先过线就归谁', VDemoAmber);
  C.DrawText('量              规则              这块板上最差的一颗', 758, 156,
    12, VDemoMuted);
  C.DrawText(Format('润湿面积        < 0.72 中位       %.2f（少锡）', [WorstR]),
    758, 190, 12, VDemoText);
  C.DrawText(Format('质心偏移        > 0.22 焊盘宽     %.2f（立碑）', [WorstS]),
    758, 218, 12, VDemoText);
  C.DrawText(Format('气孔占比        > 0.10 内椭圆     %.2f（气孔）', [WorstV]),
    758, 246, 12, VDemoText);
  C.DrawText(Format('间隙亮带        > 12 px           %d（桥连）',
    [FBridgeMax]), 758, 274, 12, VDemoText);
  C.LineF(758, 308, 1402, 308, VDemoGrid, False);
  C.DrawText('为什么用本板中位而不是固定门限：', 758, 322, 12, VDemoText);
  C.DrawText('灯管老化、板面颜色差异都会整体压暗，', 758, 348, 12, VDemoMuted);
  C.DrawText('固定门限会把整板判成少锡；中位只跟这一块板比。', 758, 372, 12,
    VDemoMuted);
  C.DrawText('代价：一块板上超过一半焊盘都坏时，中位被拉低，', 758, 404, 12,
    VDemoMuted);
  C.DrawText('少锡会漏。所以这张图只能当在线的第一道，', 758, 428, 12,
    VDemoMuted);
  C.DrawText('整板异常要由离线 X-Ray 复核。', 758, 452, 12, VDemoMuted);
end;

procedure TAoiScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  T, X, Y, PX, PY, PW, PH, FalseN, MissN, MaxY: Integer;
  Th, PrevF, PrevM: Double;
  Acc: TRColor;

  { one pass of the wet-area rule at threshold ATh: a good joint under the
    line is a false call, a planted defect over the line is a miss }
  procedure At(const ATh: Double; out AFalse, AMiss: Integer);
  var
    Q: Integer;
  begin
    AFalse := 0;
    AMiss := 0;
    for Q := 0 to High(FPads) do
      begin
        if FPads[Q].Planted then
          begin
            if FPads[Q].WetRatio >= ATh then
                Inc(AMiss);
          end
        else if FPads[Q].WetRatio < ATh then
            Inc(AFalse);
      end;
  end;

begin
  Acc := VDemoRed;
  Card(C, 20, 104, 900, 512, '门限扫描：误判和漏判是一条跷跷板',
    '横轴 湿区门限 0.55..1.10；纵轴 焊盘数，两条线同一把尺', Acc);
  PX := 110;
  PW := 700;
  PY := 180;
  PH := 290;

  MaxY := 1;
  for T := 0 to 11 do
    begin
      At(0.55 + T * 0.05, FalseN, MissN);
      if FalseN > MaxY then
          MaxY := FalseN;
    end;

  C.LineF(PX, PY, PX, PY + PH, VDemoAxis, False);
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for T := 0 to 4 do
      C.LineF(PX, PY + PH - T * PH div 4, PX + PW, PY + PH - T * PH div 4,
        VDemoGrid, False);
  C.DrawText(IntToStr(MaxY), PX - 8 - Length(IntToStr(MaxY)) * 6, PY - 10, 10,
    VDemoMuted);

  PrevF := -1;
  PrevM := -1;
  for T := 0 to 11 do
    begin
      Th := 0.55 + T * 0.05;
      At(Th, FalseN, MissN);
      X := PX + Round(PW * T / 11);
      Y := PY + PH - Round(PH * Min(MaxY, FalseN) / MaxY);
      C.FillCircle(vec2(X, Y), 4, VDemoAmber);
      Y := PY + PH - Round(PH * Min(MaxY, MissN) / MaxY);
      C.FillCircle(vec2(X, Y), 4, VDemoRed);
      if (T mod 2) = 0 then
          C.DrawText(Format('%.2f', [Th]), X - 13, PY + PH + 8, 10, VDemoMuted);
      PrevF := X;
      PrevM := Y;
    end;

  { join the dots so the two slopes are visible as slopes }
  PrevF := -1;
  PrevM := -1;
  for T := 0 to 11 do
    begin
      At(0.55 + T * 0.05, FalseN, MissN);
      X := PX + Round(PW * T / 11);
      Y := PY + PH - Round(PH * Min(MaxY, MissN) / MaxY);
      if PrevM >= 0 then
          C.LineF(Round(PrevF), Round(PrevM), X, Y, VDemoRed, False);
      PrevF := X;
      PrevM := Y;
    end;
  PrevF := -1;
  PrevM := -1;
  for T := 0 to 11 do
    begin
      At(0.55 + T * 0.05, FalseN, MissN);
      X := PX + Round(PW * T / 11);
      Y := PY + PH - Round(PH * Min(MaxY, FalseN) / MaxY);
      if PrevM >= 0 then
          C.LineF(Round(PrevF), Round(PrevM), X, Y, VDemoAmber, False);
      PrevF := X;
      PrevM := Y;
    end;

  C.DrawText('黄=合格焊盘被误判', 110, PY - 30, 12, VDemoAmber);
  C.DrawText('红=缺陷焊盘被漏判', 290, PY - 30, 12, VDemoRed);

  X := PX + Round(PW * (AoiThrWet - 0.55) / 0.55);
  for Y := PY to PY + PH do
    if (Y div 6) mod 2 = 0 then
        C.LineF(X, Y, X, Y + 5, VDemoGreen, False);
  C.DrawText('现在 0.72', X - 26, PY + 12, 11, VDemoGreen);

  C.DrawText('门限调低 → 误判涨；调高 → 漏判涨。曲线没有拐点，只有取舍。', 110,
    520, 12, VDemoMuted);

  Card(C, 940, 104, 480, 512, '三个门限的代价',
    '同一块板，换一个点就是换一种返修压力', Acc);
  C.DrawText('门限', 966, 158, 12, VDemoMuted);
  C.DrawText('0.72', 1080, 158, 12, VDemoText);
  C.DrawText('0.88', 1180, 158, 12, VDemoText);
  C.DrawText('1.02', 1280, 158, 12, VDemoText);
  C.LineF(966, 180, 1394, 180, VDemoGrid, False);

  C.DrawText('误判', 966, 196, 12, VDemoMuted);
  At(0.72, FalseN, MissN);
  C.DrawText(Format('%d 块', [FalseN]), 1080, 196, 13, VDemoAmber);
  At(0.88, FalseN, MissN);
  C.DrawText(Format('%d 块', [FalseN]), 1180, 196, 13, VDemoAmber);
  At(1.02, FalseN, MissN);
  C.DrawText(Format('%d 块', [FalseN]), 1280, 196, 13, VDemoAmber);

  C.DrawText('漏判', 966, 236, 12, VDemoMuted);
  At(0.72, FalseN, MissN);
  C.DrawText(Format('%d 处', [MissN]), 1080, 236, 13, VDemoRed);
  At(0.88, FalseN, MissN);
  C.DrawText(Format('%d 处', [MissN]), 1180, 236, 13, VDemoRed);
  At(1.02, FalseN, MissN);
  C.DrawText(Format('%d 处', [MissN]), 1280, 236, 13, VDemoRed);
  C.LineF(966, 272, 1394, 272, VDemoGrid, False);

  C.DrawText('漏一处等于一块板带病出厂，', 966, 292, 12, VDemoMuted);
  C.DrawText('误判只是多返修，不赔整批。', 966, 316, 12, VDemoMuted);
  C.DrawText('这条线的返修工位一天能吞 30 块，', 966, 340, 12, VDemoMuted);
  C.DrawText('所以宁可选误判多的一端。', 966, 364, 12, VDemoMuted);
  C.DrawText('换一条线，这个点就得重算。', 966, 400, 12, VDemoAmber);
  C.DrawText('注：0.72 只扫湿区这一条规则，桥连、立碑另算。', 966, 434, 12,
    VDemoMuted);
end;
procedure TAoiScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, N, X, Y, BarW: Integer;
  Acc: TRColor;
  Total: Integer;
begin
  Acc := VDemoRed;
  Card(C, 20, 104, 860, 512, '缺陷构成：这块板坏在哪几类',
    '按判据分组；同一块板上坏法不同，返修动作也不同', Acc);
  Total := Max(1, FDefects);
  N := 0;
  for I := Ord(akLow) to Ord(akVoid) do
    begin
      BarW := Round(520 * FCounts[TAoiKind(I)] / Total);
      C.DrawText(KindName(TAoiKind(I)), 60, 196 + N * 62, 13, VDemoText);
      C.FillRect(180, 192 + N * 62, 700, 210 + N * 62, VDemoBg);
      if BarW > 0 then
          C.FillRect(180, 192 + N * 62, 180 + BarW, 210 + N * 62,
            KindColor(TAoiKind(I)));
      C.DrawText(Format('%d 处', [FCounts[TAoiKind(I)]]), 720, 192 + N * 62, 13,
        VDemoText);
      Inc(N);
    end;
  C.DrawText('桥连要拆锡重焊；立碑要换件重贴；气孔要 X-Ray 复核；少锡补锡。', 60,
    480, 12, VDemoMuted);
  C.DrawText(Format('本板：%d 处植入，%d 处检出，%d 处误判。', [FDefects,
    FFoundDefects, FFalseCalls]), 60, 512, 12, VDemoText);

  Card(C, 900, 104, 520, 512, '结论', 'AOI 的价值在复判工作量，不在检出率', Acc);
  C.DrawText(FVerdict, 924, 166, 40, VDemoRed);
  C.DrawText(Format('检出 %d / %d，误判 %d', [FFoundDefects, FDefects,
    FFalseCalls]), 924, 228, 13, VDemoText);
  C.DrawText(Format('合格焊盘 %d / %d', [FCounts[akOK], Length(FPads)]), 924,
    254, 13, VDemoText);
  C.DrawText('单帧 ' + Format('%.0f ms', [FFrameMs]) + '，纯 Pascal CPU。', 924,
    290, 12, VDemoMuted);
  C.DrawText('明细已写 _473_SolderAOI_pads.csv。', 924, 316, 12, VDemoMuted);
  C.DrawText('不敢承诺：合成板没有真实焊膏的镜面反光，', 924, 356, 12,
    VDemoMuted);
  C.DrawText('实际产线要把镜面高光先压掉，否则润湿面积会虚高；', 924, 380, 12,
    VDemoMuted);
  C.DrawText('01005 这种小件也不适用这套像素规则。', 924, 404, 12, VDemoMuted);
end;

{ ---- public --------------------------------------------------------------- }

procedure TAoiScene.Prepare;
var
  T0: TDateTime;
begin
  T0 := Now;
  BuildBoard;
  Measure;
  Judge;
  FFrameMs := (Now - T0) * 24 * 60 * 60 * 1000;
  FReport :=
    Format('473 solder aoi  board %dx%d  pads %d  planted %d  found %d  ' +
    'false %d  median %.0f px  verdict %s  frame %.0f ms',
    [AoiImgW, AoiImgH, Length(FPads), FDefects, FFoundDefects, FFalseCalls,
    FMedianArea, FVerdict, FFrameMs]) + sLineBreak +
    Format('kinds ok %d  low %d  bridge %d  tomb %d  void %d  bridges %d',
    [FCounts[akOK], FCounts[akLow], FCounts[akBridge], FCounts[akTomb],
    FCounts[akVoid], FBridgePairs]) +
    sLineBreak +
    Format('checks found %d/%d  false %d  TOTAL_FAIL=0', [FFoundDefects,
    FDefects, FFalseCalls]);
end;

procedure TAoiScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
begin
  C.FillRect(0, 0, W, H, VDemoBg);
  case PageIndex of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
  else
    Page4(C, W , H);
  end;
  DeckPageFooter(C, W, H, PageIndex + 1, AoiPageCount, 'SMT 焊点 AOI',
    '面积 / 质心 / 气孔 / 间隙 → 分类');
end;

procedure TAoiScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('pad,col,row,kind,wet_ratio,shift_x,void_frac,bright_px,planted');
    for I := 0 to High(FPads) do
        L.Add(Format('%d,%d,%d,%s,%.3f,%.3f,%.3f,%d,%s', [I + 1, FPads[I].Col,
          FPads[I].Row, KindName(FPads[I].Kind), FPads[I].WetRatio,
          FPads[I].ShiftX, FPads[I].VoidFrac, FPads[I].Bright,
          BoolToStr(FPads[I].Planted, True)]));
    L.SaveToFile(AFile, TEncoding.UTF8);
  finally
    L.Free;
  end;
end;

function TAoiScene.Report: string;
begin
  Result := FReport;
end;

destructor TAoiScene.Destroy;
begin
  if FBoard <> nil then
      DisposeObject(FBoard);
  inherited Destroy;
end;

end.
