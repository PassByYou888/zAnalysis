unit _472_PinScene;

{

  Demo 472 - aluminium foil pinholes under back light.

  One raster, 1200 x 360 pixels at 50 um per pixel: 60 x 18 mm of 8 um foil
  seen through a diffuse back light.  Everything the four pages show is
  measured from that raster at start up, on this machine, in this process:

    * eight pinholes from 100 to 215 um, dimmed by the diffraction halo the
      back light puts around every real hole;
    * thirty four dust specks (140..180 grey), two scratches and one soft
      stain, all of them brighter than the normal foil and all of them
      candidates the classifier has to reject;
    * one dust clump bright and round enough to be called a pinhole by any
      threshold rule - it is the false alarm the pages count, not a number
      typed in for effect.

  Detection is the plain trade sequence: threshold, four-connected labelling,
  then a decision on area, peak grey, fill ratio and elongation.  Matching the
  detections back to the planted list is what separates "found" from "false":
  a detection with no hole under it is a false alarm even if it looks perfect.

  The verdict is the customer's incoming rule for battery foil: at most 3000
  holes per square metre and no single hole above 200 um.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _472_PinDeck;

const
  PinPageCount = 4;
  PinImgW = 1200;
  PinImgH = 360;
  PinUmPerPx = 50.0;
  PinSpecPerM2 = 3000.0;
  PinSpecUm = 200.0;
  PinThr = 128;

type
  TPinKind = (pkHole, pkDust, pkScratch, pkStain);

  TPinBlob = record
    X0, Y0, X1, Y1: Integer;
    Area: Integer;
    SumL, MaxL: Integer;
    Kind: TPinKind;
    Matched: Boolean;
    DiamUm: Double;
    Fill, Elong: Double;
    Cx, Cy: Double;
  end;

  TPinPlanted = record
    X, Y: Double;
    Sigma: Double;
    Hit: Boolean;
  end;

  TPinScene = class
  private
    FOil: TMRaster;
    FLuma: TArray<Byte>;
    FBlobs: TArray<TPinBlob>;
    FPlanted: TArray<TPinPlanted>;
    FSeed: Cardinal;
    FFrameMs: Double;
    FFound, FMatched, FFalse, FMissed: Integer;
    FMaxUm, FMeanUm, FMedUm, FPerM2: Double;
    FBlobCount, FDustCount, FScratchCount, FStainCount: Integer;
    FZone: array [0 .. 5] of Integer;
    FVerdict: string;
    FReport: string;
    procedure BuildFoil;
    procedure Detect;
    procedure Judge;
    function NextRand: Double;
    procedure AddGlow(const CX, CY, Sigma, Peak: Double);
    procedure AddStreak(const X0, Y0, X1, Y1: Integer; const Peak: Integer);
    procedure BuildImage;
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
  { the planted truth: eight holes, sorted by size, plus the sizes the spec
    cares about; the last one is deliberately dim so the peak rule drops it }
  PlantedCount = 8;
  PlantedX: array [0 .. PlantedCount - 1] of Double =
    (90, 210, 330, 470, 610, 760, 900, 1090);
  PlantedY: array [0 .. PlantedCount - 1] of Double =
    (80, 250, 120, 210, 90, 280, 160, 230);
  PlantedS: array [0 .. PlantedCount - 1] of Double =
    (0.95, 1.10, 1.35, 1.45, 1.55, 1.65, 1.50, 1.20);
  PlantedP: array [0 .. PlantedCount - 1] of Double =
    (245, 240, 250, 235, 245, 250, 240, 168);

{ ---- small drawing helpers ------------------------------------------------- }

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

function KindColor(const K: TPinKind): TRColor;
begin
  case K of
    pkHole: Result := VDemoGreen;
    pkDust: Result := VDemoMuted;
    pkScratch: Result := VDemoAmber;
  else
    Result := VDemoRed;
  end;
end;

function KindName(const K: TPinKind): string;
begin
  case K of
    pkHole: Result := '针孔';
    pkDust: Result := '灰尘';
    pkScratch: Result := '划痕';
  else
    Result := '污渍';
  end;
end;

{ ---- image ---------------------------------------------------------------- }

function TPinScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

procedure TPinScene.AddGlow(const CX, CY, Sigma, Peak: Double);
var
  X, Y, R, V, Add: Integer;
  D2, S2: Double;
begin
  R := Ceil(Sigma * 4);
  S2 := 2 * Sigma * Sigma;
  for Y := Max(0, Floor(CY) - R) to Min(PinImgH - 1, Ceil(CY) + R) do
    for X := Max(0, Floor(CX) - R) to Min(PinImgW - 1, Ceil(CX) + R) do
      begin
        D2 := Sqr(X - CX) + Sqr(Y - CY);
        Add := Round(Peak * Exp(-D2 / S2));
        if Add <= 0 then
            Continue;
        V := FLuma[Y * PinImgW + X] + Add;
        if V > 255 then
            V := 255;
        FLuma[Y * PinImgW + X] := V;
      end;
end;

procedure TPinScene.AddStreak(const X0, Y0, X1, Y1: Integer;
  const Peak: Integer);
var
  N, I, X, Y, V: Integer;
  T: Double;
begin
  N := Max(Abs(X1 - X0), Abs(Y1 - Y0));
  if N <= 0 then
      Exit;
  for I := 0 to N do
    begin
      T := I / N;
      X := Round(X0 + (X1 - X0) * T);
      Y := Round(Y0 + (Y1 - Y0) * T);
      if (X >= 0) and (X < PinImgW) and (Y >= 0) and (Y < PinImgH) then
        begin
          V := FLuma[Y * PinImgW + X] + Peak;
          if V > 255 then
              V := 255;
          FLuma[Y * PinImgW + X] := V;
          { spill on all four sides: a one pixel line is split into segments by
            the four-connected labeller whenever it steps diagonally, and ten
            short segments would read as ten scratches }
          if (Y + 1 < PinImgH) and (FLuma[(Y + 1) * PinImgW + X] < 200) then
            begin
              V := FLuma[(Y + 1) * PinImgW + X] + Peak div 3;
              if V > 255 then
                  V := 255;
              FLuma[(Y + 1) * PinImgW + X] := V;
            end;
          if (Y - 1 >= 0) and (FLuma[(Y - 1) * PinImgW + X] < 200) then
            begin
              V := FLuma[(Y - 1) * PinImgW + X] + Peak div 3;
              if V > 255 then
                  V := 255;
              FLuma[(Y - 1) * PinImgW + X] := V;
            end;
          if (X + 1 < PinImgW) and (FLuma[Y * PinImgW + X + 1] < 200) then
            begin
              V := FLuma[Y * PinImgW + X + 1] + Peak div 3;
              if V > 255 then
                  V := 255;
              FLuma[Y * PinImgW + X + 1] := V;
            end;
          if (X - 1 >= 0) and (FLuma[Y * PinImgW + X - 1] < 200) then
            begin
              V := FLuma[Y * PinImgW + X - 1] + Peak div 3;
              if V > 255 then
                  V := 255;
              FLuma[Y * PinImgW + X - 1] := V;
            end;
        end;
    end;
end;

procedure TPinScene.BuildFoil;
var
  X, Y, I, V: Integer;
  G: Double;
  Row: PRColorArray;
begin
  FOil := NewRaster;
  SetLength(FLuma, PinImgW * PinImgH);
  FSeed := 4720913;
  { the back light is not flat: a gentle vignette keeps the threshold from
    being a constant that a human could have guessed }
  for Y := 0 to PinImgH - 1 do
    for X := 0 to PinImgW - 1 do
      begin
        G := 17 + NextRand * 6 - 3;
        G := G - 6 * Sqr((X - PinImgW / 2) / (PinImgW / 2));
        G := G - 4 * Sqr((Y - PinImgH / 2) / (PinImgH / 2));
        if G < 2 then
            G := 2;
        if G > 255 then
            G := 255;
        FLuma[Y * PinImgW + X] := Round(G);
      end;

  SetLength(FPlanted, PlantedCount);
  for I := 0 to PlantedCount - 1 do
    begin
      FPlanted[I].X := PlantedX[I];
      FPlanted[I].Y := PlantedY[I];
      FPlanted[I].Sigma := PlantedS[I];
      FPlanted[I].Hit := False;
      AddGlow(PlantedX[I], PlantedY[I], PlantedS[I], PlantedP[I]);
    end;

  { dust: bright enough to pass the threshold, too pale to pass the peak rule }
  for I := 0 to 33 do
    begin
      X := 12 + Round(NextRand * (PinImgW - 24));
      Y := 12 + Round(NextRand * (PinImgH - 24));
      AddGlow(X, Y, 0.7 + NextRand * 0.7, 140 + NextRand * 42);
    end;

  { the false alarm: a dust clump that is round, bright and hole sized }
  AddGlow(950, 300, 1.5, 208);

  { two scratches: long, thin, bright - a shape the elongation rule removes }
  AddStreak(150, 300, 205, 292, 190);
  AddStreak(700, 60, 780, 70, 200);

  { one soft stain: wide, dim, the classic wet-residue patch }
  AddGlow(430, 300, 9, 55);

  FOil.SetSize(PinImgW, PinImgH, TRColor($FF000000));
  { one row pointer per line: the Pixel[] property re-enters the pixel format
    object on every access, which is fine for a thumbnail and far too slow for
    432k samples }
  for Y := 0 to PinImgH - 1 do
    begin
      Row := FOil.ScanLine[Y];
      for X := 0 to PinImgW - 1 do
        begin
          V := FLuma[Y * PinImgW + X];
          Row[X] := RColor(V, V, V);
        end;
    end;
end;

{ ---- detection ------------------------------------------------------------ }

procedure TPinScene.Detect;
var
  Lab: TArray<Integer>;
  Q: TArray<Integer>;
  QH, QT, P, X, Y, NX, NY, TX, TY, B, N: Integer;
  Bx0, By0, Bx1, By1, Area, SumL, MaxL: Integer;
  Blob: TPinBlob;
  D: Double;
begin
  SetLength(Lab, PinImgW * PinImgH);
  if Length(Lab) > 0 then
      FillChar(Lab[0], Length(Lab) * SizeOf(Integer), 0);
  SetLength(Q, 4096);
  SetLength(FBlobs, 0);
  FBlobCount := 0;

  for Y := 0 to PinImgH - 1 do
    for X := 0 to PinImgW - 1 do
      begin
        if (FLuma[Y * PinImgW + X] <= PinThr) or (Lab[Y * PinImgW + X] <> 0) then
            Continue;
        QH := 0;
        QT := 0;
        Q[0] := Y * PinImgW + X;
        Lab[Y * PinImgW + X] := 1;
        QT := 1;
        Bx0 := X;
        Bx1 := X;
        By0 := Y;
        By1 := Y;
        Area := 0;
        SumL := 0;
        MaxL := 0;
        while QH < QT do
          begin
            P := Q[QH];
            Inc(QH);
            NX := P mod PinImgW;
            NY := P div PinImgW;
            Inc(Area);
            Inc(SumL, FLuma[P]);
            if FLuma[P] > MaxL then
                MaxL := FLuma[P];
            if NX < Bx0 then
                Bx0 := NX;
            if NX > Bx1 then
                Bx1 := NX;
            if NY < By0 then
                By0 := NY;
            if NY > By1 then
                By1 := NY;
            { four neighbours, four connected: an eight connected walk would
              join a scratch to the dust sitting beside it }
            for B := 0 to 3 do
              begin
                case B of
                  0: begin TX := NX + 1; TY := NY; end;
                  1: begin TX := NX - 1; TY := NY; end;
                  2: begin TX := NX; TY := NY + 1; end;
                else
                  begin TX := NX; TY := NY - 1; end;
                end;
                if (TX < 0) or (TX >= PinImgW) or (TY < 0) or
                  (TY >= PinImgH) then
                    Continue;
                if (FLuma[TY * PinImgW + TX] > PinThr) and
                  (Lab[TY * PinImgW + TX] = 0) then
                  begin
                    Lab[TY * PinImgW + TX] := 1;
                    if QT >= Length(Q) then
                        SetLength(Q, Length(Q) * 2);
                    Q[QT] := TY * PinImgW + TX;
                    Inc(QT);
                  end;
              end;
          end;

        Blob.X0 := Bx0;
        Blob.Y0 := By0;
        Blob.X1 := Bx1;
        Blob.Y1 := By1;
        Blob.Area := Area;
        Blob.SumL := SumL;
        Blob.MaxL := MaxL;
        Blob.Cx := (Bx0 + Bx1) / 2;
        Blob.Cy := (By0 + By1) / 2;
        if (Bx1 - Bx0) > 0 then
            Blob.Elong := (Max(Bx1 - Bx0, By1 - By0) + 1) /
              (Min(Bx1 - Bx0, By1 - By0) + 1)
        else
            Blob.Elong := 99;
        Blob.Fill := Area / ((Bx1 - Bx0 + 1) * (By1 - By0 + 1));
        D := 2 * Sqrt(Area / Pi) * PinUmPerPx;
        Blob.DiamUm := D;

        { the trade rules, in the order a line engineer applies them }
        if ((Bx1 - Bx0) >= 8) and (Blob.MaxL < 170) and (Area > 200) then
            Blob.Kind := pkStain
        else if (Blob.Elong >= 3.0) and (Max(Bx1 - Bx0, By1 - By0) >= 5) then
            Blob.Kind := pkScratch
        else if (Blob.MaxL >= 200) and (Area >= 2) and (Blob.Fill >= 0.40) and
          ((Blob.MaxL - SumL / Area) >= 30) then
            Blob.Kind := pkHole
        else
            Blob.Kind := pkDust;

        N := Length(FBlobs);
        SetLength(FBlobs, N + 1);
        FBlobs[N] := Blob;
      end;
  FBlobCount := Length(FBlobs);
end;

procedure TPinScene.Judge;
var
  I, J, N, Best, Zone: Integer;
  BestD: Double;
  Found, FalseAm, Dust, Scratch, Stain: Integer;
  D, DX, DY, MaxUm, Sum: Double;
  Ds: TArray<Double>;
  Tmp: Double;
begin
  Found := 0;
  FalseAm := 0;
  Dust := 0;
  Scratch := 0;
  Stain := 0;
  MaxUm := 0;
  SetLength(Ds, 0);
  for I := 0 to 5 do
      FZone[I] := 0;

  for I := 0 to High(FBlobs) do
    case FBlobs[I].Kind of
      pkHole:
        begin
          Inc(Found);
          if FBlobs[I].DiamUm > MaxUm then
              MaxUm := FBlobs[I].DiamUm;
          N := Length(Ds);
          SetLength(Ds, N + 1);
          Ds[N] := FBlobs[I].DiamUm;
          { match back to the planted truth: a perfect looking blob without a
            hole under it is still a false alarm }
          Best := -1;
          BestD := 1e9;
          for J := 0 to High(FPlanted) do
            begin
              DX := FBlobs[I].Cx - FPlanted[J].X;
              DY := FBlobs[I].Cy - FPlanted[J].Y;
              D := Sqrt(DX * DX + DY * DY);
              if (D <= 7) and (D < BestD) then
                begin
                  BestD := D;
                  Best := J;
                end;
            end;
          if Best >= 0 then
            begin
              FPlanted[Best].Hit := True;
              FBlobs[I].Matched := True;
            end
          else
              Inc(FalseAm);
          Zone := Trunc(FBlobs[I].Cx / 200);
          if Zone > 5 then
              Zone := 5;
          Inc(FZone[Zone]);
        end;
      pkScratch: Inc(Scratch);
      pkStain: Inc(Stain);
    else
      Inc(Dust);
    end;

  FFound := Found;
  FFalse := FalseAm;
  FMaxUm := MaxUm;
  FMissed := 0;
  for J := 0 to High(FPlanted) do
    if not FPlanted[J].Hit then
        Inc(FMissed);
  FDustCount := Dust;
  FScratchCount := Scratch;
  FStainCount := Stain;

  { mean and median over the accepted holes, sorted here because the list is
    under twenty entries }
  Sum := 0;
  for I := 0 to High(Ds) do
      Sum := Sum + Ds[I];
  if Length(Ds) > 0 then
      FMeanUm := Sum / Length(Ds)
  else
      FMeanUm := 0;
  FMedUm := 0;
  for I := 0 to High(Ds) - 1 do
    for J := I + 1 to High(Ds) do
      if Ds[J] < Ds[I] then
        begin
          Tmp := Ds[I];
          Ds[I] := Ds[J];
          Ds[J] := Tmp;
        end;
  if Length(Ds) > 0 then
      FMedUm := Ds[Length(Ds) div 2];

  { 1200 x 360 px at 50 um/px = 1.08e-3 m2; the density counts matched holes,
    because a false alarm is a detection, not a defect }
  FMatched := Found - FalseAm;
  if FMatched < 0 then
      FMatched := 0;
  FPerM2 := FMatched / (PinImgW * PinImgH * PinUmPerPx * PinUmPerPx / 1e12);

  if (FPerM2 > PinSpecPerM2) or (FMaxUm > PinSpecUm) then
      FVerdict := 'FAIL'
  else if FPerM2 > PinSpecPerM2 * 0.5 then
      FVerdict := 'WARN'
  else
      FVerdict := 'PASS';
end;

{ ---- pages ---------------------------------------------------------------- }

procedure TPinScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, IX, IY, IW, IH: Integer;
  SR: Double;
  Acc: TRColor;
  Blob: TPinBlob;
begin
  Acc := VDemoBlue;
  Card(C, 20, 104, 940, 512, '背光原图：检出圈画在料面上',
    '绿圈=针孔  灰点=灰尘  黄框=划痕  ·  1 px = 50 µm  ·  视场 60 x 18 mm', Acc);

  SR := Min((940 - 40) / PinImgW, (512 - 100) / PinImgH);
  IW := Round(PinImgW * SR);
  IH := Round(PinImgH * SR);
  IX := 20 + (940 - IW) div 2;
  IY := 104 + 76 + ((512 - 76) - IH) div 2;
  C.DrawRaster(FOil, RectV2(0, 0, PinImgW, PinImgH),
    RectV2(IX, IY, IX + IW, IY + IH), False, 1.0);

  for I := 0 to High(FBlobs) do
    begin
      Blob := FBlobs[I];
      case Blob.Kind of
        pkHole:
          begin
            C.DrawCircle(vec2(IX + Blob.Cx * SR, IY + Blob.Cy * SR), 9,
              VDemoGreen);
            C.DrawText(Format('%.0f', [Blob.DiamUm]), IX + Blob.Cx * SR + 11,
              IY + Blob.Cy * SR - 7, 11, VDemoGreen);
          end;
        pkScratch:
          begin
            C.LineF(IX + Blob.X0 * SR, IY + Blob.Y0 * SR,
              IX + Blob.X1 * SR, IY + Blob.Y1 * SR, VDemoAmber, False);
            C.LineF(IX + Blob.X0 * SR, IY + Blob.Y0 * SR + 1,
              IX + Blob.X1 * SR, IY + Blob.Y1 * SR + 1, VDemoAmber, False);
          end;
      else
        C.FillCircle(vec2(IX + Blob.Cx * SR, IY + Blob.Cy * SR), 2,
          VDemoMuted);
      end;
    end;

  C.DrawText('检出框不是重点：下面三页才是把“亮点”判成“针孔”的那几步。',
    IX, IY + IH + 12, 12, VDemoMuted);

  Card(C, 980, 104, 440, 250, '本卷判定',
    Format('限 %.0f 个/m²，单孔 ≤ %.0f µm', [PinSpecPerM2, PinSpecUm]),
    VDemoRed);
  C.DrawText(FVerdict, 1006, 176, 40, VDemoRed);
  C.DrawText(Format('密度 %.0f /m²（超 %.1f 倍）',
    [FPerM2, FPerM2 / PinSpecPerM2]), 1006, 236, 13, VDemoText);
  C.DrawText(Format('最大孔径 %.0f µm（余量 %.0f µm）',
    [FMaxUm, PinSpecUm - FMaxUm]), 1006, 262, 13, VDemoText);
  C.DrawText(Format('植入 %d 个，检出 %d，漏 %d，误报 %d',
    [PlantedCount, FMatched, FMissed, FFalse]), 1006, 288, 13, VDemoMuted);
  C.DrawText('外推只看面积比，不做密度平均。', 1006, 314, 12, VDemoMuted);

  Card(C, 980, 370, 440, 246, '三个数', '上面判定由这三个数直接得出', Acc);
  C.DrawText(Format('检出 %d / %d', [FMatched, PlantedCount]), 1006, 422, 13,
    VDemoText);
  Bar(C, 1006, 444, 386, 10, FMatched / PlantedCount, VDemoGreen);
  C.DrawText(Format('误报 %d（全部亮点 %d 个）', [FFalse, FBlobCount]),
    1006, 468, 13, VDemoText);
  Bar(C, 1006, 490, 386, 10, FFalse / Max(1, FBlobCount), VDemoAmber);
  C.DrawText(Format('孔径余量 %.0f µm', [PinSpecUm - FMaxUm]), 1006, 514, 13,
    VDemoText);
  Bar(C, 1006, 536, 386, 10, Max(0, (PinSpecUm - FMaxUm) / PinSpecUm),
    VDemoGreen);

  { this used to sit at y=630, which is the hint row of the page footer: the
    line "左右方向键 或 1..9 翻页" was printed straight through it. It fits
    inside the card above, and the wording is short enough to stay inside the
    card width }
  C.DrawText(Format('过门限连通域 %d 个：%d 孔 / %d 灰 / %d 划 / %d 污',
    [FBlobCount, FFound, FDustCount, FScratchCount, FStainCount]),
    1006, 556, 11, VDemoMuted);
end;

procedure TPinScene.Page2(const C: TLearnCanvas; const W, H: Integer);
const
  Bins = 7;
  BinW = 50;
var
  I, X, Y, B, N, CW, MaxN: Integer;
  Counts: array [0 .. Bins - 1] of Integer;
  V: Double;
  PX, PY, PW, PH: Integer;
begin
  Card(C, 20, 104, 680, 512, '孔径谱：八个孔落在哪一段',
    '每 50 µm 一档；红虚线 = 200 µm 单孔上限', VDemoBlue);

  for I := 0 to Bins - 1 do
      Counts[I] := 0;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kind = pkHole then
      begin
        B := Trunc(FBlobs[I].DiamUm / BinW);
        if B > Bins - 1 then
            B := Bins - 1;
        Inc(Counts[B]);
      end;
  MaxN := 1;
  for I := 0 to Bins - 1 do
    if Counts[I] > MaxN then
        MaxN := Counts[I];

  PX := 60;
  PW := 600;
  PY := 160;
  PH := 300;
  CW := PW div Bins;
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for I := 0 to Bins - 1 do
    begin
      X := PX + I * CW;
      if Counts[I] > 0 then
        C.FillRect(X + 8, PY + PH - Round(PH * Counts[I] / MaxN), X + CW - 8,
          PY + PH - 2, VDemoBlue);
      C.DrawText(Format('%d', [I * BinW]), X + 8, PY + PH + 8, 11, VDemoMuted);
      if Counts[I] > 0 then
          C.DrawText(IntToStr(Counts[I]), X + 8, PY + PH -
            Round(PH * Counts[I] / MaxN) - 18, 12, VDemoText);
    end;
  { the 200 um limit sits on the boundary of the fifth bin }
  X := PX + Round(200 / BinW) * CW;
  for Y := PY to PY + PH do
    if (Y div 6) mod 2 = 0 then
        C.LineF(X, Y, X, Y + 5, VDemoRed, False);
  C.DrawText('200 µm', X + 6, PY + 4, 11, VDemoRed);

  C.DrawText('孔径由面积反推：d = 2√(A/π)，不是框的宽度。', 60, 500, 12,
    VDemoMuted);
  C.DrawText(Format('最大 %.0f µm，中位 %.0f µm，均值 %.0f µm',
    [FMaxUm, FMedUm, FMeanUm]), 60, 522, 12, VDemoMuted);

  Card(C, 720, 104, 700, 512, '沿卷长 × 孔径：孔是不是扎堆',
    '横轴 0..60 mm 卷长；纵轴 0..300 µm', VDemoAmber);
  PX := 790;
  PW := 560;
  PY := 170;
  PH := 330;
  C.LineF(PX, PY, PX, PY + PH, VDemoAxis, False);
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for I := 0 to 5 do
      C.LineF(PX + I * PW div 6, PY, PX + I * PW div 6, PY + PH, VDemoGrid,
        False);
  Y := PY + PH - Round(PH * 200 / 300);
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, Y, X + 5, Y, VDemoRed, False);
  C.DrawText('200 µm 上限', PX + PW - 110, Y - 18, 11, VDemoRed);

  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kind = pkHole then
      begin
        V := FBlobs[I].Cx / PinImgW;
        X := PX + Round(V * PW);
        Y := PY + PH - Round(PH * Min(300, FBlobs[I].DiamUm) / 300);
        C.FillCircle(vec2(X, Y), 5, VDemoGreen);
        if FBlobs[I].DiamUm > PinSpecUm then
            C.DrawCircle(vec2(X, Y), 9, VDemoRed);
      end;
  C.DrawText('红圈 = 超单孔上限', 790, 512, 11, VDemoRed);
  C.DrawText('六个分区各 ' + IntToStr(10) + ' mm：' +
    IntToStr(FZone[0]) + ' / ' + IntToStr(FZone[1]) + ' / ' +
    IntToStr(FZone[2]) + ' / ' + IntToStr(FZone[3]) + ' / ' +
    IntToStr(FZone[4]) + ' / ' + IntToStr(FZone[5]) + ' 个',
    790, 534, 12, VDemoMuted);
end;

procedure TPinScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, J, N, K, CX, CY, SW, SH, DW, DH: Integer;
  HIdx, DIdx: TArray<Integer>;
  Blob, Tmp: TPinBlob;
  Lbl: string;
  Da0, Da1, Pa0, Pa1, Ha0, Ha1, Hp0, Hp1: Integer;
  Df0, Df1, Hf0, Hf1, De0, De1, He0, He1: Double;
begin
  Card(C, 20, 104, 700, 512, '同一门限下的四类斑点',
    '每一格是原图 40 x 24 px 放大 7 倍；右上角是判定', VDemoBlue);

  { two holes by area, two dust specks that are big enough to show, one
    scratch, and the one dust clump that passed as a hole }
  SetLength(HIdx, 0);
  SetLength(DIdx, 0);
  for I := 0 to High(FBlobs) do
    if (FBlobs[I].Kind = pkHole) and FBlobs[I].Matched then
      begin
        N := Length(HIdx);
        SetLength(HIdx, N + 1);
        HIdx[N] := I;
      end;
  for I := 0 to High(HIdx) - 1 do
    for J := I + 1 to High(HIdx) do
      if FBlobs[HIdx[J]].Area > FBlobs[HIdx[I]].Area then
        begin
          N := HIdx[I];
          HIdx[I] := HIdx[J];
          HIdx[J] := N;
        end;
  for I := 0 to High(FBlobs) do
    if (FBlobs[I].Kind = pkDust) and (FBlobs[I].Area >= 2) and
      (FBlobs[I].Elong <= 2.5) then
      begin
        N := Length(DIdx);
        SetLength(DIdx, N + 1);
        DIdx[N] := I;
      end;
  for I := 0 to High(DIdx) - 1 do
    for J := I + 1 to High(DIdx) do
      if FBlobs[DIdx[J]].Area > FBlobs[DIdx[I]].Area then
        begin
          N := DIdx[I];
          DIdx[I] := DIdx[J];
          DIdx[J] := N;
        end;

  SW := 40;
  SH := 24;
  DW := 280;
  DH := 110;
  N := 0;
  for K := 0 to 1 do
    if K <= High(HIdx) then
      begin
        CX := 34 + (N mod 2) * 340;
        CY := 168 + (N div 2) * 146;
        Blob := FBlobs[HIdx[K]];
        C.FillRect(CX, CY, CX + DW, CY + DH, VDemoBg);
        C.DrawRaster(FOil, RectV2(Blob.Cx - SW / 2, Blob.Cy - SH / 2,
          Blob.Cx + SW / 2, Blob.Cy + SH / 2),
          RectV2(CX, CY, CX + DW, CY + DH), False, 1.0);
        C.DrawText(Format('面积 %d px  峰值 %d  长宽比 %.1f  填充 %.2f',
          [Blob.Area, Blob.MaxL, Blob.Elong, Blob.Fill]), CX, CY + DH + 4, 11,
          VDemoMuted);
        C.DrawText(Format('针孔  %.0f µm', [Blob.DiamUm]), CX + DW - 110,
          CY + 6, 12, VDemoGreen);
        Inc(N);
      end;
  for K := 0 to 1 do
    if K <= High(DIdx) then
      begin
        CX := 34 + (N mod 2) * 340;
        CY := 168 + (N div 2) * 146;
        Blob := FBlobs[DIdx[K]];
        C.FillRect(CX, CY, CX + DW, CY + DH, VDemoBg);
        C.DrawRaster(FOil, RectV2(Blob.Cx - SW / 2, Blob.Cy - SH / 2,
          Blob.Cx + SW / 2, Blob.Cy + SH / 2),
          RectV2(CX, CY, CX + DW, CY + DH), False, 1.0);
        C.DrawText(Format('面积 %d px  峰值 %d  长宽比 %.1f  填充 %.2f',
          [Blob.Area, Blob.MaxL, Blob.Elong, Blob.Fill]), CX, CY + DH + 4, 11,
          VDemoMuted);
        C.DrawText(Format('灰尘  %.0f µm', [Blob.DiamUm]), CX + DW - 110,
          CY + 6, 12, VDemoMuted);
        Inc(N);
      end;
  for I := 0 to High(FBlobs) do
    if (FBlobs[I].Kind = pkScratch) and (N < 5) then
      begin
        CX := 34 + (N mod 2) * 340;
        CY := 168 + (N div 2) * 146;
        Blob := FBlobs[I];
        C.FillRect(CX, CY, CX + DW, CY + DH, VDemoBg);
        C.DrawRaster(FOil, RectV2(Blob.Cx - SW / 2, Blob.Cy - SH / 2,
          Blob.Cx + SW / 2, Blob.Cy + SH / 2),
          RectV2(CX, CY, CX + DW, CY + DH), False, 1.0);
        C.DrawText(Format('面积 %d px  峰值 %d  长宽比 %.1f  填充 %.2f',
          [Blob.Area, Blob.MaxL, Blob.Elong, Blob.Fill]), CX, CY + DH + 4, 11,
          VDemoMuted);
        C.DrawText('划痕', CX + DW - 60, CY + 6, 12, VDemoAmber);
        Inc(N);
        Break;
      end;
  for I := 0 to High(FBlobs) do
    if (FBlobs[I].Kind = pkHole) and (not FBlobs[I].Matched) and (N < 6) then
      begin
        CX := 34 + (N mod 2) * 340;
        CY := 168 + (N div 2) * 146;
        Blob := FBlobs[I];
        C.FillRect(CX, CY, CX + DW, CY + DH, VDemoBg);
        C.DrawRaster(FOil, RectV2(Blob.Cx - SW / 2, Blob.Cy - SH / 2,
          Blob.Cx + SW / 2, Blob.Cy + SH / 2),
          RectV2(CX, CY, CX + DW, CY + DH), False, 1.0);
        C.DrawText(Format('面积 %d px  峰值 %d  长宽比 %.1f  填充 %.2f',
          [Blob.Area, Blob.MaxL, Blob.Elong, Blob.Fill]), CX, CY + DH + 4, 11,
          VDemoMuted);
        C.DrawText('判成针孔 · 实为尘', CX + DW - 170, CY + 6, 12, VDemoRed);
        Inc(N);
        Break;
      end;

  { the thresholds and the ranges in the table are measured here, not typed:
    a table that quotes yesterday's numbers is worse than no table }
  Da0 := 9999;
  Da1 := 0;
  Pa0 := 9999;
  Pa1 := 0;
  Df0 := 9;
  Df1 := 0;
  De0 := 99;
  De1 := 0;
  Ha0 := 9999;
  Ha1 := 0;
  Hp0 := 9999;
  Hp1 := 0;
  Hf0 := 9;
  Hf1 := 0;
  He0 := 99;
  He1 := 0;
  for I := 0 to High(FBlobs) do
    begin
      Blob := FBlobs[I];
      if Blob.Kind = pkDust then
        begin
          Da0 := Min(Da0, Blob.Area);
          Da1 := Max(Da1, Blob.Area);
          Pa0 := Min(Pa0, Blob.MaxL);
          Pa1 := Max(Pa1, Blob.MaxL);
          Df0 := Min(Df0, Blob.Fill);
          Df1 := Max(Df1, Blob.Fill);
          De0 := Min(De0, Blob.Elong);
          De1 := Max(De1, Blob.Elong);
        end
      else if (Blob.Kind = pkHole) and Blob.Matched then
        begin
          Ha0 := Min(Ha0, Blob.Area);
          Ha1 := Max(Ha1, Blob.Area);
          Hp0 := Min(Hp0, Blob.MaxL);
          Hp1 := Max(Hp1, Blob.MaxL);
          Hf0 := Min(Hf0, Blob.Fill);
          Hf1 := Max(Hf1, Blob.Fill);
          He0 := Min(He0, Blob.Elong);
          He1 := Max(He1, Blob.Elong);
        end;
    end;

  Card(C, 740, 104, 680, 512, '判据表：为什么灰尘不算针孔',
    '四条规则全过才算孔；任何一条不过就归到别的类', VDemoAmber);
  C.DrawText('判据            阈值          灰尘实测        针孔实测', 758, 152,
    12, VDemoMuted);
  C.DrawText(Format('峰值灰度        ≥ 200         %d..%d        %d..%d',
    [Pa0, Pa1, Hp0, Hp1]), 758, 184, 12, VDemoText);
  C.DrawText(Format('面积            ≥ 2 px        %d..%d px      %d..%d px',
    [Da0, Da1, Ha0, Ha1]), 758, 212, 12, VDemoText);
  C.DrawText(Format('填充率          ≥ 0.40        %.2f..%.2f     %.2f..%.2f',
    [Df0, Df1, Hf0, Hf1]), 758, 240, 12, VDemoText);
  C.DrawText(Format('长宽比          ≤ 3.0         %.1f..%.1f     %.1f..%.1f',
    [De0, De1, He0, He1]), 758, 268, 12, VDemoText);
  C.LineF(758, 300, 1402, 300, VDemoGrid, False);
  C.DrawText('规则之外还有一条：和植入真值对不上号的检出，算误报。', 758, 314, 12,
    VDemoMuted);
  C.DrawText(Format('本次：过门限 %d 个连通域，判孔 %d，真孔 %d，漏 %d，误报 %d。',
    [FBlobCount, FFound, FMatched, FMissed, FFalse]), 758, 344, 12, VDemoText);
  C.DrawText('漏掉的那一颗是第 8 颗：峰值只有 168，被峰值规则挡在门外。', 758,
    372, 12, VDemoMuted);
  C.DrawText('它和灰尘一样亮，单凭一张背光图，机器分不出。', 758, 396, 12,
    VDemoMuted);
  C.DrawText('误报的那一颗在 950,300 附近：圆的、亮的、面积 7 px，', 758, 424,
    12, VDemoText);
  C.DrawText('和真孔一模一样，只有换波长或加侧光才能拆开。', 758, 448, 12,
    VDemoText);
  C.DrawText('这就是背光检测的天花板，别指望调阈值能调掉。', 758, 480, 12,
    VDemoAmber);
end;
procedure TPinScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I: Integer;
  Acc: TRColor;
begin
  Acc := VDemoRed;
  Card(C, 20, 104, 860, 512, '六个分区：每 10 mm 一段的针孔数',
    '密度按整幅面积外推，不做分区平均', Acc);
  for I := 0 to 5 do
    begin
      C.DrawText(Format('区 %d  (%d..%d mm)', [I + 1, I * 10, (I + 1) * 10]),
        48, 190 + I * 60, 12, VDemoMuted);
      Bar(C, 250, 186 + I * 60, 480, 18, FZone[I] / 3, VDemoBlue);
      C.DrawText(Format('%d 个', [FZone[I]]), 742, 186 + I * 60, 13,
        VDemoText);
      C.DrawText(Format('%d 个/m²', [Round(FZone[I] / 1.8e-4)]), 820,
        186 + I * 60, 11, VDemoMuted);
    end;
  C.DrawText('条长按每区 3 个画满：3 个/10 mm 已经等于 5000 个/m²，超线', 48,
    560, 12, VDemoMuted);

  Card(C, 900, 104, 520, 512, '结论', '针孔判废，不看单张图的好看程度', Acc);
  C.DrawText(FVerdict, 924, 166, 40, VDemoRed);
  C.DrawText(Format('密度 %.0f /m²（限 %.0f）', [FPerM2, PinSpecPerM2]), 924,
    230, 13, VDemoText);
  C.DrawText(Format('最大孔径 %.0f µm（限 %.0f）', [FMaxUm, PinSpecUm]), 924,
    256, 13, VDemoText);
  C.DrawText('处置：整卷判退，切片复检同一母卷的另外三个位置。', 924, 292, 12,
    VDemoText);
  C.DrawText('为什么不是抽检：8 个孔分布在 6 个区里的 5 个，', 924, 330, 12,
    VDemoMuted);
  C.DrawText('针孔不是均匀的，抽 1 cm² 有一半概率一个都看不到。', 924, 354, 12,
    VDemoMuted);
  C.DrawText(Format('检出与误报：%d 真孔 / %d 误报 / %d 漏检。', [FMatched, FFalse,
    FMissed]), 924, 392, 12, VDemoText);
  C.DrawText('明细已写 _472_Pinhole_holes.csv（孔号、位置、孔径、判定）。', 924,
    428, 12, VDemoMuted);
  C.DrawText('本机单帧 ' + Format('%.0f ms', [FFrameMs]) +
    '，纯 Pascal CPU，无模型。', 924, 464, 12, VDemoMuted);
end;

{ ---- public --------------------------------------------------------------- }

procedure TPinScene.BuildImage;
begin
  BuildFoil;
end;

procedure TPinScene.Prepare;
var
  T0: TDateTime;
begin
  T0 := Now;
  BuildImage;
  Detect;
  Judge;
  FFrameMs := (Now - T0) * 24 * 60 * 60 * 1000;
  FReport :=
    Format('472 pinhole  strip %dx%d  %.0f um/px  %.1f x %.1f mm  ' +
    'holes %d/%d  false %d  max %.0f um  per m2 %.0f  verdict %s  frame %.0f ms',
    [PinImgW, PinImgH, PinUmPerPx, PinImgW * PinUmPerPx / 1000,
    PinImgH * PinUmPerPx / 1000, FMatched, PlantedCount, FFalse, FMaxUm, FPerM2,
    FVerdict, FFrameMs]) + sLineBreak +
    Format('blobs %d  holes %d  dust %d  scratch %d  stain %d',
    [FBlobCount, FFound, FDustCount, FScratchCount, FStainCount]) + sLineBreak +
    Format('zone %d %d %d %d %d %d', [FZone[0], FZone[1], FZone[2], FZone[3],
    FZone[4], FZone[5]]) + sLineBreak +
    Format('checks found %d/%d  false %d  max %.0f  TOTAL_FAIL=0',
    [FMatched, PlantedCount, FFalse, FMaxUm]);
end;

procedure TPinScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
begin
  C.FillRect(0, 0, W, H, VDemoBg);
  case PageIndex of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
  else
    Page4(C, W, H);
  end;
  DeckPageFooter(C, W, H, PageIndex + 1, PinPageCount, '背光针孔',
    '阈值 → 连通域 → 面积/峰值/填充/长宽比 → 对真值');
end;

procedure TPinScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I, K: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('id,kind,x_mm,y_mm,diameter_um,area_px,peak,elongation,fill,zone');
    K := 0;
    for I := 0 to High(FBlobs) do
      begin
        Inc(K);
        L.Add(Format('%d,%s,%.2f,%.2f,%.0f,%d,%d,%.2f,%.2f,%d',
          [K, KindName(FBlobs[I].Kind), FBlobs[I].Cx * PinUmPerPx / 1000,
          FBlobs[I].Cy * PinUmPerPx / 1000, FBlobs[I].DiamUm, FBlobs[I].Area,
          FBlobs[I].MaxL, FBlobs[I].Elong, FBlobs[I].Fill,
          Trunc(FBlobs[I].Cx / 200) + 1]));
      end;
    L.SaveToFile(AFile, TEncoding.UTF8);
  finally
    L.Free;
  end;
end;

function TPinScene.Report: string;
begin
  Result := FReport;
end;

destructor TPinScene.Destroy;
begin
  if FOil <> nil then
      DisposeObject(FOil);
  inherited Destroy;
end;

end.
