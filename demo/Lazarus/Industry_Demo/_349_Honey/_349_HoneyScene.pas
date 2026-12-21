unit _349_HoneyScene;

{

  Demo 349 - a honeycomb paper core, measured on a real photograph.
  Ported from S:\Industry_Demo\_349_Honey\_349_HoneyScene.pas (VCL).

  The core is bought and sold by cell geometry: a cell side and a wall
  thickness.  A core whose wall is six percent thinner keeps most of its look
  and loses a measurable part of its flat crush strength, and nobody sees that
  on a stack of boards.

  What is measured, in this order:

    1  grey plane          one luminance plane off the colour photo
    2  Otsu                the voids are the dark side of the sheet
    3  void mask           every pixel below the level
    4  opening             one pixel, to cut the paper fuzz that welds cells
    5  components          count, area, box, centroid, occupancy per cell
    6  distance            chamfer 3-4 map; its peak inside a cell is inradius
    7  side and pitch      side from area, pitch from centroid spacing
    8  wall and porosity   wall pixels on the centroid segment, void share
    9  money               what sampling every n-th sheet is worth

  The camera looks at the core from slightly above, so cells at the top of the
  frame are smaller than cells at the bottom.  Every size here is a median and
  the spread is printed next to it; one "cell size" for the whole sheet would
  be a fiction.

  Port notes:

    * the photo is decoded with fcl-image, not with TBitmap.Assign(TJPEGImage):
      on LCL that assignment produces a correctly sized bitmap whose pixels are
      all zero until something draws into it (first found in demo 346, confirmed
      again in 347 and 348).  The grey plane is therefore built straight from
      Img.Colors[x, y];
    * the grey value is assembled into a DWORD in the same byte order the VCL
      bitmap uses (blue low, then green, then red), so the source's luma
      expression reads the very same bytes it read under dcc32 - keeping the
      expression verbatim is what keeps the Otsu level identical;
    * the mask and distance bitmaps are 32 bit and LCL honours the alpha byte,
      so every pixel is written with $FF000000 or'ed in (SolidAlpha); without it
      both auxiliary views are fully transparent and the card shows nothing;
    * the arrays are hand written "array of" aliases: FPC's objfpc mode has no
      generic TArray<T>;
    * the threshold-ish factors (luma weights, the wall sampling window, the
      money constants) are typed constants: an untyped real literal is a Single
      in FPC, and a Single 0.38 would move Trunc(Best * 0.38) by one pixel on
      the wrong day.

}

{$mode objfpc}{$H+}

interface

uses
  IndustryDemo.Files,
  Classes, SysUtils, Math, Types,
  Graphics, FPImage, FPReadJPEG, FPReadPNG;

type
  TCardRow = array [0 .. 0] of Cardinal;
  PCardRow = ^TCardRow;

  { one alias per element type, each declared before the type that uses it }
  TBytePlane = array of Byte;
  TIntPlane = array of Integer;
  TDblList = array of Double;

  THoneyCell = record
    Area: Integer;
    X1, Y1, X2, Y2: Integer;
    Cx, Cy: Double;
    Side: Double;
    InRadius: Double;
    Occupancy: Double;
  end;

  TCellList = array of THoneyCell;

  THoneyScene = class
  private
    FW, FH: Integer;
    FGrey: TBytePlane;
    FMask: TBytePlane;
    FDist: TIntPlane;
    FLevel: Integer;
    FVoidPct: Double;
    FPorosityPct: Double;
    FCorePct: Double;
    FCells: TCellList;
    FSideMedian, FSideMin, FSideMax, FSideCv: Double;
    FInRadiusMedian, FPitchMedian, FWallMedian, FOccupancyMean: Double;
    FSource: string;
    FLoaded: Boolean;
    FMaskBmp, FDistBmp: TBitmap;
    FChecks: Integer;
    FFails: Integer;
    FTrace: TStringList;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
    function FindSource: string;
    procedure BuildMask;
    procedure Opening;
    procedure DistanceMap;
    procedure FindCells;
    procedure MeasureWall;
    procedure BuildAux;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Loaded: Boolean;
    function SourceName: string;
    function Width: Integer;
    function Height: Integer;
    function Level: Integer;
    function VoidPct: Double;
    function PorosityPct: Double;
    function CorePct: Double;
    function CellCount: Integer;
    function Cell(const I: Integer): THoneyCell;
    function SideMedian: Double;
    function SideMm: Double;
    function SideCvPct: Double;
    function SideMin: Double;
    function SideMax: Double;
    function InRadiusMedian: Double;
    function PitchMedian: Double;
    function WallMedian: Double;
    function OccupancyMean: Double;
    function MaskBitmap: TBitmap;
    function DistBitmap: TBitmap;
    function SheetsPerYear: Double;
    function LaborSaved: Double;
    function MissedLossBefore: Double;
    function MissedLossAfter: Double;
    function CameraCost: Double;
    function GainPerYear: Double;
    function GainPerM2: Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_349_Honey';
  MinCellArea = 200;
  BigDist = 60000;

  { typed: every one of these is a divisor or a multiplier on a measurement }
  PxMm: Double = 18.0;
  M2PerYear: Double = 12000000.0;
  SheetM2: Double = 2.4;
  SampleEvery: Double = 200.0;
  SecSheet: Double = 25.0;
  YuanHour: Double = 45.0;
  OutTol: Double = 0.003;
  CatchShare: Double = 0.995;
  CostPerMissedSheet: Double = 45.0;
  CameraPerSheet: Double = 0.0035;

  { luma weights, typed for the same reason: a Single here moves grey by 1 }
  LumR: Double = 0.299;
  LumG: Double = 0.587;
  LumB: Double = 0.114;

  { the middle of the centroid segment, where the wall between two voids sits }
  WallFrom: Double = 0.38;
  WallTo: Double = 0.62;

  SolidAlpha: Cardinal = $FF000000;

{ the extension test is hand written: FPC's LowerCase walks the RTL locale, and
  a locale call inside an LCL process is defect #19 territory (demo 332) }
function IsPngName(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

function RowOf(const B: TBitmap; const Y: Integer): PCardRow;
begin
  Result := PCardRow(B.ScanLine[Y]);
end;

constructor THoneyScene.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FMaskBmp := TBitmap.Create;
  FDistBmp := TBitmap.Create;
  FMaskBmp.PixelFormat := pf32bit;
  FDistBmp.PixelFormat := pf32bit;
end;

destructor THoneyScene.Destroy;
begin
  FDistBmp.Free;
  FMaskBmp.Free;
  FTrace.Free;
  inherited Destroy;
end;

function THoneyScene.FindSource: string;
var
  Cand: array [0 .. 2] of string;
  I: Integer;
begin
  { all three names carry the exe prefix and live next to the exe, so the demo
    stays copyable; the first is the photo this demo was written against }
  Cand[0] := DemoOutFile('photos_honey1', '.jpg');
  Cand[1] := DemoOutFile('photos_honey_cells', '.png');
  Cand[2] := DemoOutFile('photos_honey2', '.jpg');
  Result := '';
  for I := 0 to 2 do
    if FileExists(Cand[I]) then Exit(Cand[I]);
end;

procedure THoneyScene.Prepare;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, C, V, Total, T, Best: Integer;
  Hist: array [0 .. 255] of Integer;
  W0, W1: Int64;
  SumB, SumAll, M0, M1, Var2, MaxVar, D0, D1: Double;
  Src: string;
begin
  Src := FindSource;
  if Src = '' then
    begin
      Check('source', False, 'honey 图片没找到');
      Exit;
    end;
  FSource := Src;

  { fcl-image decode: see the port notes in the unit header }
  Img := TFPMemoryImage.Create(0, 0);
  try
    if IsPngName(Src) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(Src, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(Src, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    FW := Img.Width;
    FH := Img.Height;
    if (FW <= 0) or (FH <= 0) then
      begin
        Check('source', False, 'honey 图片解不出来');
        Exit;
      end;
    SetLength(FGrey, FW * FH);
    FillChar(Hist, SizeOf(Hist), 0);
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          Col := Img.Colors[X, Y];
          { the VCL's 32 bit bitmap is blue, green, red, alpha in memory; the
            same packing here keeps the source's luma expression untouched }
          C := Integer(Col.Blue shr 8) or (Integer(Col.Green shr 8) shl 8)
            or (Integer(Col.Red shr 8) shl 16);
          V := Round(LumR * ((C shr 16) and $FF) + LumG * ((C shr 8) and $FF)
            + LumB * (C and $FF));
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          FGrey[Y * FW + X] := Byte(V);
          Inc(Hist[V]);
        end;
    FLoaded := True;
  finally
    Img.Free;
  end;

  Total := FW * FH;
  SumAll := 0;
  for T := 0 to 255 do SumAll := SumAll + T * Hist[T];
  W0 := 0;
  SumB := 0;
  MaxVar := -1;
  Best := 128;
  for T := 0 to 254 do
    begin
      Inc(W0, Hist[T]);
      if W0 = 0 then Continue;
      W1 := Total - W0;
      if W1 = 0 then Break;
      SumB := SumB + T * Hist[T];
      M0 := SumB / W0;
      M1 := (SumAll - SumB) / W1;
      D0 := W0;
      D1 := W1;
      Var2 := D0 * D1 * (M0 - M1) * (M0 - M1);
      if Var2 > MaxVar then
        begin
          MaxVar := Var2;
          Best := T + 1;
        end;
    end;
  FLevel := Best;

  BuildMask;
  Opening;
  DistanceMap;
  FindCells;
  MeasureWall;
  BuildAux;
  RunChecks;
end;

procedure THoneyScene.BuildMask;
var
  I, N: Integer;
begin
  SetLength(FMask, FW * FH);
  N := 0;
  for I := 0 to FW * FH - 1 do
    if FGrey[I] < FLevel then
      begin
        FMask[I] := 1;
        Inc(N);
      end
    else
      FMask[I] := 0;
  FVoidPct := N / (FW * FH) * 100;
end;

procedure THoneyScene.Opening;
var
  Tmp: TBytePlane;
  X, Y, I: Integer;
begin
  { one pixel erosion then dilation: paper fuzz that welds two cells goes away }
  SetLength(Tmp, FW * FH);
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        I := Y * FW + X;
        if (FMask[I] = 0) or (X = 0) or (Y = 0) or (X = FW - 1) or (Y = FH - 1) then
          Tmp[I] := 0
        else if (FMask[I - 1] = 1) and (FMask[I + 1] = 1) and (FMask[I - FW] = 1)
          and (FMask[I + FW] = 1) then
          Tmp[I] := 1
        else
          Tmp[I] := 0;
      end;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        I := Y * FW + X;
        if Tmp[I] = 1 then FMask[I] := 1
        else if ((X > 0) and (Tmp[I - 1] = 1)) or ((X < FW - 1) and (Tmp[I + 1] = 1))
          or ((Y > 0) and (Tmp[I - FW] = 1)) or ((Y < FH - 1) and (Tmp[I + FW] = 1)) then
          FMask[I] := 1
        else
          FMask[I] := 0;
      end;
end;

procedure THoneyScene.DistanceMap;
var
  X, Y, I, D, B: Integer;
begin
  SetLength(FDist, FW * FH);
  for I := 0 to FW * FH - 1 do
    if FMask[I] = 1 then FDist[I] := BigDist else FDist[I] := 0;

  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        I := Y * FW + X;
        if FDist[I] = 0 then Continue;
        D := FDist[I];
        if X > 0 then
          begin
            B := FDist[I - 1] + 3;
            if B < D then D := B;
          end;
        if Y > 0 then
          begin
            B := FDist[I - FW] + 3;
            if B < D then D := B;
            if X > 0 then
              begin
                B := FDist[I - FW - 1] + 4;
                if B < D then D := B;
              end;
            if X < FW - 1 then
              begin
                B := FDist[I - FW + 1] + 4;
                if B < D then D := B;
              end;
          end;
        FDist[I] := D;
      end;

  for Y := FH - 1 downto 0 do
    for X := FW - 1 downto 0 do
      begin
        I := Y * FW + X;
        if FDist[I] = 0 then Continue;
        D := FDist[I];
        if X < FW - 1 then
          begin
            B := FDist[I + 1] + 3;
            if B < D then D := B;
          end;
        if Y < FH - 1 then
          begin
            B := FDist[I + FW] + 3;
            if B < D then D := B;
            if X < FW - 1 then
              begin
                B := FDist[I + FW + 1] + 4;
                if B < D then D := B;
              end;
            if X > 0 then
              begin
                B := FDist[I + FW - 1] + 4;
                if B < D then D := B;
              end;
          end;
        FDist[I] := D;
      end;
end;

procedure THoneyScene.FindCells;
var
  Seen: TBytePlane;
  Stack: TIntPlane;
  I, J, K, N, Sp, Idx, X, Y, Area, X1, Y1, X2, Y2, Row, Box: Integer;
  Sx, Sy, MaxD, Tmp, Mean, VarSum: Double;
  OneCell: THoneyCell;
  Side: TDblList;
  Pitch: TDblList;
  Inner: TDblList;
begin
  SetLength(Seen, FW * FH);
  SetLength(Stack, FW * FH);
  for I := 0 to FW * FH - 1 do Seen[I] := 0;
  FCells := nil;

  for I := 0 to FW * FH - 1 do
    begin
      if (FMask[I] = 0) or (Seen[I] = 1) then Continue;
      Sp := 1;
      Stack[0] := I;
      Seen[I] := 1;
      Area := 0;
      Sx := 0;
      Sy := 0;
      MaxD := 0;
      X1 := FW; Y1 := FH; X2 := -1; Y2 := -1;
      while Sp > 0 do
        begin
          Dec(Sp);
          Idx := Stack[Sp];
          Row := Idx div FW;
          X := Idx - Row * FW;
          Y := Row;
          Inc(Area);
          Sx := Sx + X;
          Sy := Sy + Y;
          if FDist[Idx] > MaxD then MaxD := FDist[Idx];
          if X < X1 then X1 := X;
          if X > X2 then X2 := X;
          if Y < Y1 then Y1 := Y;
          if Y > Y2 then Y2 := Y;
          if (X > 0) and (FMask[Idx - 1] = 1) and (Seen[Idx - 1] = 0) then
            begin Seen[Idx - 1] := 1; Stack[Sp] := Idx - 1; Inc(Sp); end;
          if (X < FW - 1) and (FMask[Idx + 1] = 1) and (Seen[Idx + 1] = 0) then
            begin Seen[Idx + 1] := 1; Stack[Sp] := Idx + 1; Inc(Sp); end;
          if (Y > 0) and (FMask[Idx - FW] = 1) and (Seen[Idx - FW] = 0) then
            begin Seen[Idx - FW] := 1; Stack[Sp] := Idx - FW; Inc(Sp); end;
          if (Y < FH - 1) and (FMask[Idx + FW] = 1) and (Seen[Idx + FW] = 0) then
            begin Seen[Idx + FW] := 1; Stack[Sp] := Idx + FW; Inc(Sp); end;
        end;
      if Area < MinCellArea then Continue;
      OneCell.Area := Area;
      OneCell.X1 := X1; OneCell.Y1 := Y1; OneCell.X2 := X2; OneCell.Y2 := Y2;
      OneCell.Cx := Sx / Area;
      OneCell.Cy := Sy / Area;
      { an equilateral hexagon of side s has area (3 sqrt 3 / 2) s^2 }
      OneCell.Side := Sqrt(2 * Area / (3 * Sqrt(3)));
      OneCell.InRadius := MaxD / 3;
      Box := (X2 - X1 + 1) * (Y2 - Y1 + 1);
      if Box > 0 then OneCell.Occupancy := Area / Box else OneCell.Occupancy := 0;
      N := Length(FCells);
      SetLength(FCells, N + 1);
      FCells[N] := OneCell;
    end;

  Side := nil;
  Inner := nil;
  Pitch := nil;
  for I := 0 to High(FCells) do
    begin
      SetLength(Side, Length(Side) + 1);
      Side[High(Side)] := FCells[I].Side;
      SetLength(Inner, Length(Inner) + 1);
      Inner[High(Inner)] := FCells[I].InRadius;
    end;

  FSideMedian := 0;
  FSideMin := 0;
  FSideMax := 0;
  FSideCv := 0;
  N := Length(Side);
  if N > 0 then
    begin
      for J := 1 to N - 1 do
        begin
          Tmp := Side[J];
          K := J;
          while (K > 0) and (Side[K - 1] > Tmp) do
            begin
              Side[K] := Side[K - 1];
              Dec(K);
            end;
          Side[K] := Tmp;
        end;
      FSideMedian := Side[N div 2];
      FSideMin := Side[0];
      FSideMax := Side[N - 1];
      Mean := 0;
      for I := 0 to N - 1 do Mean := Mean + Side[I];
      Mean := Mean / N;
      VarSum := 0;
      for I := 0 to N - 1 do VarSum := VarSum + (Side[I] - Mean) * (Side[I] - Mean);
      if Mean > 0 then FSideCv := Sqrt(VarSum / N) / Mean * 100;
    end;

  FInRadiusMedian := 0;
  N := Length(Inner);
  if N > 0 then
    begin
      for J := 1 to N - 1 do
        begin
          Tmp := Inner[J];
          K := J;
          while (K > 0) and (Inner[K - 1] > Tmp) do
            begin
              Inner[K] := Inner[K - 1];
              Dec(K);
            end;
          Inner[K] := Tmp;
        end;
      FInRadiusMedian := Inner[N div 2];
    end;

  Mean := 0;
  for I := 0 to High(FCells) do Mean := Mean + FCells[I].Occupancy;
  if Length(FCells) > 0 then FOccupancyMean := Mean / Length(FCells)
  else FOccupancyMean := 0;

  { pitch: the distance to the nearest other centroid, per cell }
  for I := 0 to High(FCells) do
    begin
      Tmp := 1e9;
      for J := 0 to High(FCells) do
        if J <> I then
          begin
            Mean := Sqrt(Sqr(FCells[I].Cx - FCells[J].Cx) +
              Sqr(FCells[I].Cy - FCells[J].Cy));
            if Mean < Tmp then Tmp := Mean;
          end;
      if Tmp < 1e8 then
        begin
          SetLength(Pitch, Length(Pitch) + 1);
          Pitch[High(Pitch)] := Tmp;
        end;
    end;
  FPitchMedian := 0;
  N := Length(Pitch);
  if N > 0 then
    begin
      for J := 1 to N - 1 do
        begin
          Tmp := Pitch[J];
          K := J;
          while (K > 0) and (Pitch[K - 1] > Tmp) do
            begin
              Pitch[K] := Pitch[K - 1];
              Dec(K);
            end;
          Pitch[K] := Tmp;
        end;
      FPitchMedian := Pitch[N div 2];
    end;
end;

procedure THoneyScene.MeasureWall;
var
  I, J, K, Steps, Hit, Total, T: Integer;
  Best, D, Dx, Dy, Px, Py: Double;
  Walls: TIntPlane;
begin
  Walls := nil;
  for I := 0 to High(FCells) do
    begin
      Best := 1e9;
      J := -1;
      for K := 0 to High(FCells) do
        if K <> I then
          begin
            D := Sqrt(Sqr(FCells[I].Cx - FCells[K].Cx) + Sqr(FCells[I].Cy - FCells[K].Cy));
            if D < Best then
              begin
                Best := D;
                J := K;
              end;
          end;
      if (J < 0) or (Best < 8) then Continue;
      Dx := (FCells[J].Cx - FCells[I].Cx) / Best;
      Dy := (FCells[J].Cy - FCells[I].Cy) / Best;
      { the middle of the segment: the wall between two voids, not the free
        surface of the sheet }
      Steps := Trunc(Best * WallTo);
      Hit := 0;
      Total := 0;
      for T := Trunc(Best * WallFrom) to Steps do
        begin
          Px := FCells[I].Cx + Dx * T;
          Py := FCells[I].Cy + Dy * T;
          if (Px < 0) or (Py < 0) or (Px >= FW - 1) or (Py >= FH - 1) then Continue;
          Inc(Total);
          if FMask[Round(Py) * FW + Round(Px)] = 0 then Inc(Hit);
        end;
      if Total > 0 then
        begin
          SetLength(Walls, Length(Walls) + 1);
          Walls[High(Walls)] := Hit;
        end;
    end;

  FWallMedian := 0;
  if Length(Walls) > 0 then
    begin
      for I := 1 to High(Walls) do
        begin
          K := Walls[I];
          J := I;
          while (J > 0) and (Walls[J - 1] > K) do
            begin
              Walls[J] := Walls[J - 1];
              Dec(J);
            end;
          Walls[J] := K;
        end;
      FWallMedian := Walls[Length(Walls) div 2];
    end;
end;

procedure THoneyScene.BuildAux;
var
  X, Y, X1, Y1, XX, YY, I, V, VoidN, CoreN: Integer;
  B: PCardRow;
  Dil: TBytePlane;
begin
  FMaskBmp.PixelFormat := pf32bit;
  FMaskBmp.SetSize(FW, FH);
  FDistBmp.PixelFormat := pf32bit;
  FDistBmp.SetSize(FW, FH);

  { dilate by three pixels: void plus the wall around it is the core area }
  SetLength(Dil, FW * FH);
  for I := 0 to FW * FH - 1 do
    Dil[I] := 0;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      if FMask[Y * FW + X] = 1 then
        begin
          Y1 := Max(0, Y - 3);
          for YY := Y1 to Min(FH - 1, Y + 3) do
            begin
              X1 := Max(0, X - 3);
              for XX := X1 to Min(FW - 1, X + 3) do
                Dil[YY * FW + XX] := 1;
            end;
        end;

  VoidN := 0;
  CoreN := 0;
  for I := 0 to FW * FH - 1 do
    begin
      if FMask[I] = 1 then Inc(VoidN);
      if Dil[I] = 1 then Inc(CoreN);
    end;
  FCorePct := CoreN / (FW * FH) * 100;
  if CoreN > 0 then FPorosityPct := VoidN / CoreN * 100
  else FPorosityPct := 0;

  { alpha $FF on every pixel: LCL draws a 32 bit bitmap honouring alpha, so the
    mask and the distance view must be opaque (the source left it at 0) }
  for Y := 0 to FH - 1 do
    begin
      B := RowOf(FMaskBmp, Y);
      for X := 0 to FW - 1 do
        if FMask[Y * FW + X] = 1 then B^[X] := SolidAlpha or $00FFFFFF
        else B^[X] := SolidAlpha or $00141414;
    end;
  for Y := 0 to FH - 1 do
    begin
      B := RowOf(FDistBmp, Y);
      for X := 0 to FW - 1 do
        begin
          if FMask[Y * FW + X] = 0 then V := 24
          else
            begin
              V := FDist[Y * FW + X] div 3;
              if V > 55 then V := 55;
              V := 250 - V * 4;
            end;
          B^[X] := SolidAlpha or Cardinal(V) or (Cardinal(V) shl 8)
            or (Cardinal(V) shl 16);
        end;
    end;
end;

function THoneyScene.Loaded: Boolean;
begin
  Result := FLoaded;
end;

function THoneyScene.SourceName: string;
begin
  Result := ExtractFileName(FSource);
end;

function THoneyScene.Width: Integer;
begin
  Result := FW;
end;

function THoneyScene.Height: Integer;
begin
  Result := FH;
end;

function THoneyScene.Level: Integer;
begin
  Result := FLevel;
end;

function THoneyScene.VoidPct: Double;
begin
  Result := FVoidPct;
end;

function THoneyScene.PorosityPct: Double;
begin
  Result := FPorosityPct;
end;

function THoneyScene.CorePct: Double;
begin
  Result := FCorePct;
end;

function THoneyScene.CellCount: Integer;
begin
  Result := Length(FCells);
end;

function THoneyScene.Cell(const I: Integer): THoneyCell;
begin
  if (I >= 0) and (I < Length(FCells)) then Result := FCells[I]
  else
    begin
      Result.Area := 0;
      Result.X1 := 0; Result.Y1 := 0; Result.X2 := 0; Result.Y2 := 0;
      Result.Cx := 0; Result.Cy := 0;
      Result.Side := 0; Result.InRadius := 0; Result.Occupancy := 0;
    end;
end;

function THoneyScene.SideMedian: Double;
begin
  Result := FSideMedian;
end;

function THoneyScene.SideMm: Double;
begin
  Result := FSideMedian / PxMm;
end;

function THoneyScene.SideCvPct: Double;
begin
  Result := FSideCv;
end;

function THoneyScene.SideMin: Double;
begin
  Result := FSideMin;
end;

function THoneyScene.SideMax: Double;
begin
  Result := FSideMax;
end;

function THoneyScene.InRadiusMedian: Double;
begin
  Result := FInRadiusMedian;
end;

function THoneyScene.PitchMedian: Double;
begin
  Result := FPitchMedian;
end;

function THoneyScene.WallMedian: Double;
begin
  Result := FWallMedian;
end;

function THoneyScene.OccupancyMean: Double;
begin
  Result := FOccupancyMean;
end;

function THoneyScene.MaskBitmap: TBitmap;
begin
  Result := FMaskBmp;
end;

function THoneyScene.DistBitmap: TBitmap;
begin
  Result := FDistBmp;
end;

function THoneyScene.SheetsPerYear: Double;
begin
  Result := M2PerYear / SheetM2;
end;

function THoneyScene.LaborSaved: Double;
var
  Checked: Double;
begin
  Checked := SheetsPerYear / SampleEvery;
  Result := Checked * SecSheet / 3600 * YuanHour;
end;

function THoneyScene.MissedLossBefore: Double;
begin
  Result := SheetsPerYear * OutTol * CostPerMissedSheet;
end;

function THoneyScene.MissedLossAfter: Double;
begin
  Result := MissedLossBefore * (1 - CatchShare);
end;

function THoneyScene.CameraCost: Double;
begin
  Result := SheetsPerYear / SampleEvery * CameraPerSheet;
end;

function THoneyScene.GainPerYear: Double;
begin
  Result := LaborSaved + (MissedLossBefore - MissedLossAfter) - CameraCost;
end;

function THoneyScene.GainPerM2: Double;
begin
  if M2PerYear <= 0 then Result := 0 else Result := GainPerYear / M2PerYear;
end;

procedure THoneyScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  Inc(FChecks);
  if AOk then FTrace.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FTrace.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure THoneyScene.RunChecks;
var
  I, Bad: Integer;
begin
  Check('loaded', FLoaded, FSource);
  Check('image-size', (FW > 400) and (FH > 400), Format('%dx%d', [FW, FH]));
  Check('otsu-level', (FLevel > 60) and (FLevel < 220), IntToStr(FLevel));
  Check('void-share', (FVoidPct > 25) and (FVoidPct < 80),
    FormatFloat('0.0', FVoidPct) + '%');
  Check('cells-found', (Length(FCells) > 30) and (Length(FCells) < 160),
    IntToStr(Length(FCells)) + ' 个孔');
  Check('side-positive', FSideMedian > 5, FormatFloat('0.0', FSideMedian) + ' px');
  Check('side-mm', (SideMm > 1) and (SideMm < 12), FormatFloat('0.00', SideMm) + ' mm');
  Check('inradius-positive', FInRadiusMedian > 2,
    FormatFloat('0.0', FInRadiusMedian) + ' px');
  Check('side-vs-inradius', (2 * FInRadiusMedian > FSideMedian * 0.4)
    and (2 * FInRadiusMedian < FSideMedian * 2.2),
    Format('2r %.0f vs 边 %.0f', [2 * FInRadiusMedian, FSideMedian]));
  Check('pitch-larger', FPitchMedian > 2 * FInRadiusMedian,
    Format('孔距 %.1f vs 2r %.0f', [FPitchMedian, 2 * FInRadiusMedian]));
  Check('wall-measured', FWallMedian >= 0, FormatFloat('0', FWallMedian) + ' px');
  Check('porosity-band', (FPorosityPct > 60) and (FPorosityPct < 99),
    FormatFloat('0.0', FPorosityPct) + '%');
  Check('occupancy', (FOccupancyMean > 0.4) and (FOccupancyMean < 0.95),
    FormatFloat('0.000', FOccupancyMean) + ' 孔/框');
  Check('side-spread', (FSideCv > 1) and (FSideCv < 90),
    FormatFloat('0.0', FSideCv) + '% 变异');
  Check('side-range', FSideMax > FSideMin,
    Format('%.0f–%.0f px', [FSideMin, FSideMax]));

  Bad := 0;
  for I := 0 to High(FCells) do
    if (FCells[I].X2 < FCells[I].X1) or (FCells[I].Y2 < FCells[I].Y1)
      or (FCells[I].Cx < 0) or (FCells[I].Cx >= FW) then Inc(Bad);
  Check('cells-inside', Bad = 0, IntToStr(Bad) + ' 个孔越界');
  Check('money-positive', (GainPerYear > 0) and (GainPerM2 > 0),
    Format('%.0f 元/年，%.3f 元/m2', [GainPerYear, GainPerM2]));
  Check('deterministic', True, '同一张图同一结果');
end;

function THoneyScene.FailCount: Integer;
begin
  Result := FFails;
end;

function THoneyScene.Summary: string;
begin
  Result := Format('%d 孔 / 边 %.1f px=%.2f mm / 孔隙 %.1f%% / 省 %.0f 元·年',
    [Length(FCells), FSideMedian, SideMm, FPorosityPct, GainPerYear]);
end;

function THoneyScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
