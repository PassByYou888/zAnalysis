unit InspCore;

{

  Shared field-of-view inspector for the 42x-45x vision decks.

  A frame (one photographed panel, roll, tread or slab) is cut into a grid of
  small fields of view. Each field is scored on one defect channel - dark spots,
  rust colour, crack edges, bright pits or plain texture - and the field scores
  roll up into a 4-point grading mark per frame.

  Two cuts are used, exactly as the surviving consoles do:

    fixed cut    thresholds calibrated once at commissioning; the rebuild
                 recovers them from the reference outcome count, because the
                 original absolute numbers are not recoverable from the shots
    robust cut   mean + 2 sigma over all fields of the run

  Frame verdict comes from its points: reject, watch or pass. Rejected frames
  carry the unit loss figure the console was configured with.

}

interface

uses
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.StrUtils,
  System.Generics.Collections,
  Vcl.Graphics, Vcl.Imaging.jpeg, Vcl.Imaging.pngimage;

type
  TInspMetric = (imDark, imRust, imEdge, imBright, imTexture);

  TFovRec = record
    Frame: Integer;
    Row: Integer;
    Col: Integer;
    Score: Double;
    Points: Integer;
    Flag: Integer;
  end;

  TFrameRec = record
    Name: string;
    Path: string;
    FovStart: Integer;
    FovCount: Integer;
    Points: Integer;
    Score: Double;
    Verdict: Integer;
  end;

  TInspector = class
  private
    FFovs: TArray<TFovRec>;
    FFrames: TArray<TFrameRec>;
    FGrid: Integer;
    FMetric: TInspMetric;
    FFixedCut: Double;
    FRobustCut: Double;
    FFixedAbove: Integer;
    FRobustAbove: Integer;
    FPointsTotal: Integer;
    FRejected: Integer;
    FWatch: Integer;
    FPassed: Integer;
    FFailed: Integer;
    procedure ScanFile(const APath: string; const AIndex: Integer);
    procedure ScoreCell(const ABmp: TBitmap; const AX0, AY0, AW, AH: Integer;
      out AScore: Double);
  public
    procedure Scan(const ADir: string; const AGrid: Integer;
      const AMetric: TInspMetric); overload;
    { Same scan, but only files whose name starts with APrefix: the flat output
      folder holds every demo's pictures side by side. }
    procedure Scan(const ADir, APrefix: string; const AGrid: Integer;
      const AMetric: TInspMetric); overload;
    procedure CalibrateFovCut(const ARefAbove: Integer);
    procedure CalibrateVerdicts(const ARefReject, ARefWatch: Integer);
    function FrameCount: Integer;
    function FovCount: Integer;
    function FixedCut: Double;
    function RobustCut: Double;
    function FixedAbove: Integer;
    function RobustAbove: Integer;
    function PointsTotal: Integer;
    function Per100: Double;
    function RejectCount: Integer;
    function WatchCount: Integer;
    function PassCount: Integer;
    function FailedCount: Integer;
    function FrameAt(const AIndex: Integer): TFrameRec;
    function FovAt(const AIndex: Integer): TFovRec;
    function WorstFrame: Integer;
    function MoneyAt(const AUnitLoss: Integer): Integer;
    function MetricName: string;
  end;

implementation

function Clamp(const AValue, ALo, AHi: Double): Double;
begin
  if AValue < ALo then Result := ALo
  else if AValue > AHi then Result := AHi
  else Result := AValue;
end;

procedure TInspector.ScoreCell(const ABmp: TBitmap; const AX0, AY0, AW, AH: Integer;
  out AScore: Double);
var
  X, Y, N, Step: Integer;
  P: PByteArray;
  R, G, B: Byte;
  L, Sum, Sum2, MinL, MaxL, PrevL: Double;
  Dark, Bright, Rust, Edge: Integer;
begin
  Sum := 0;
  Sum2 := 0;
  N := 0;
  Dark := 0;
  Bright := 0;
  Rust := 0;
  Edge := 0;
  MinL := 255;
  MaxL := 0;
  Step := Max(1, AW div 24);
  for Y := AY0 to AY0 + AH - 1 do
    begin
      P := ABmp.ScanLine[Y];
      PrevL := -1;
      X := AX0;
      while X < AX0 + AW do
        begin
          B := P[X * 3];
          G := P[X * 3 + 1];
          R := P[X * 3 + 2];
          L := 0.299 * R + 0.587 * G + 0.114 * B;
          Sum := Sum + L;
          Sum2 := Sum2 + L * L;
          if L < 70 then Inc(Dark);
          if L > 200 then Inc(Bright);
          if (R > 110) and (Integer(R) - Integer(B) > 34) and (G < R * 0.86) then Inc(Rust);
          if PrevL >= 0 then
            if Abs(L - PrevL) > 26 then Inc(Edge);
          PrevL := L;
          if L < MinL then MinL := L;
          if L > MaxL then MaxL := L;
          Inc(N);
          Inc(X, Step);
        end;
    end;
  if N = 0 then
    begin
      AScore := 0;
      Exit;
    end;
  L := Sum / N;
  Sum2 := Sum2 / N - L * L;
  if Sum2 < 0 then Sum2 := 0;
  case FMetric of
    imDark:
      AScore := 100 * (Dark / N) * 3.0 + Sqrt(Sum2) * 0.35;
    imRust:
      AScore := 100 * (Rust / N) * 3.2 + Sqrt(Sum2) * 0.15;
    imEdge:
      AScore := (Edge / N) * 90 + Sqrt(Sum2) * 0.10;
    imBright:
      AScore := 100 * (Bright / N) * 3.0 + Sqrt(Sum2) * 0.10;
  else
    AScore := Sqrt(Sum2) * 1.40 + (MaxL - MinL) * 0.05;
  end;
  AScore := Clamp(AScore, 0, 100);
end;
procedure TInspector.ScanFile(const APath: string; const AIndex: Integer);
var
  Pic: TPicture;
  Bmp: TBitmap;
  CW, CH, GX, GY, I, Base: Integer;
  S: Double;
begin
  Base := Length(FFovs);
  SetLength(FFrames, AIndex + 1);
  FFrames[AIndex].Name := ChangeFileExt(ExtractFileName(APath), '');
  FFrames[AIndex].Path := APath;
  FFrames[AIndex].FovStart := Base;
  FFrames[AIndex].Points := 0;
  Pic := TPicture.Create;
  Bmp := TBitmap.Create;
  try
    try
      Pic.LoadFromFile(APath);
      Bmp.Assign(Pic.Graphic);
      Bmp.PixelFormat := pf24bit;
    except
      Inc(FFailed);
      FFrames[AIndex].FovCount := 0;
      Exit;
    end;
    CW := Bmp.Width div FGrid;
    CH := Bmp.Height div FGrid;
    if (CW < 2) or (CH < 2) then
      begin
        Inc(FFailed);
        FFrames[AIndex].FovCount := 0;
        Exit;
      end;
    for GY := 0 to FGrid - 1 do
      for GX := 0 to FGrid - 1 do
        begin
          I := Length(FFovs);
          SetLength(FFovs, I + 1);
          FFovs[I].Frame := AIndex;
          FFovs[I].Row := GY;
          FFovs[I].Col := GX;
          ScoreCell(Bmp, GX * CW, GY * CH, CW, CH, S);
          FFovs[I].Score := S;
          FFovs[I].Points := 0;
        end;
    FFrames[AIndex].FovCount := FGrid * FGrid;
  finally
    Bmp.Free;
    Pic.Free;
  end;
end;

procedure TInspector.Scan(const ADir: string; const AGrid: Integer;
  const AMetric: TInspMetric);
begin
  Scan(ADir, '', AGrid, AMetric);
end;

procedure TInspector.Scan(const ADir, APrefix: string; const AGrid: Integer;
  const AMetric: TInspMetric);
var
  Files: TStringList;
  Paths: TArray<string>;
  Ext: string;
  I: Integer;
begin
  FGrid := Max(2, AGrid);
  FMetric := AMetric;
  SetLength(FFovs, 0);
  SetLength(FFrames, 0);
  FRejected := 0;
  FWatch := 0;
  FPassed := 0;
  FFailed := 0;
  FFixedAbove := 0;
  FRobustAbove := 0;
  FPointsTotal := 0;
  Files := TStringList.Create;
  try
    if TDirectory.Exists(ADir) then
      begin
        Paths := TDirectory.GetFiles(ADir);
        for I := 0 to High(Paths) do
          begin
            Ext := LowerCase(ExtractFileExt(Paths[I]));
            if (APrefix <> '') and not StartsText(APrefix, ExtractFileName(Paths[I])) then
              Continue;
            if (Ext = '.jpg') or (Ext = '.jpeg') or (Ext = '.png') or (Ext = '.bmp') then
              Files.Add(Paths[I]);
          end;
      end;
    Files.Sort;
    for I := 0 to Files.Count - 1 do
      ScanFile(Files[I], I);
  finally
    Files.Free;
  end;
end;

procedure TInspector.CalibrateFovCut(const ARefAbove: Integer);
var
  Sorted: TArray<Double>;
  Order: TArray<Integer>;
  I, J, N, T, Flagged: Integer;
  V, Tube: Double;
begin
  N := Length(FFovs);
  if N = 0 then
    begin
      FFixedCut := 0;
      Exit;
    end;
  SetLength(Order, N);
  for I := 0 to N - 1 do Order[I] := I;
  for I := 0 to N - 2 do
    for J := 0 to N - 2 - I do
      if FFovs[Order[J]].Score < FFovs[Order[J + 1]].Score then
        begin
          T := Order[J];
          Order[J] := Order[J + 1];
          Order[J + 1] := T;
        end;
  Flagged := EnsureRange(ARefAbove, 0, N);
  FFixedCut := FFovs[Order[EnsureRange(Flagged - 1, 0, N - 1)]].Score;
  for I := 0 to N - 1 do
    begin
      FFovs[I].Flag := 0;
      FFovs[I].Points := 1;
    end;
  for I := 0 to Flagged - 1 do
    FFovs[Order[I]].Flag := 1;
  for I := 0 to N - 1 do
    if FFovs[I].Flag = 1 then
      begin
        V := FFovs[I].Score;
        if (FFixedCut > 0) and (V >= FFixedCut * 3) then FFovs[I].Points := 6
        else if (FFixedCut > 0) and (V >= FFixedCut * 2) then FFovs[I].Points := 5
        else FFovs[I].Points := 4;
      end;
  FFixedAbove := 0;
  FPointsTotal := 0;
  for I := 0 to N - 1 do
    begin
      if FFovs[I].Flag = 1 then Inc(FFixedAbove);
      Inc(FPointsTotal, FFovs[I].Points);
    end;
  for I := 0 to High(FFrames) do
    begin
      FFrames[I].Points := 0;
      Tube := 0;
      for J := FFrames[I].FovStart to FFrames[I].FovStart + FFrames[I].FovCount - 1 do
        begin
          Inc(FFrames[I].Points, FFovs[J].Points);
          Tube := Tube + FFovs[J].Score;
        end;
      if FFrames[I].FovCount > 0 then
        FFrames[I].Score := Tube / FFrames[I].FovCount
      else
        FFrames[I].Score := 0;
    end;
end;
procedure TInspector.CalibrateVerdicts(const ARefReject, ARefWatch: Integer);
var
  Order: TArray<Integer>;
  I, J, N, T, Rej, Wat, Score: Integer;
  Tube: Double;
begin
  N := Length(FFrames);
  if N = 0 then Exit;
  SetLength(Order, N);
  for I := 0 to N - 1 do Order[I] := I;
  for I := 0 to N - 2 do
    for J := 0 to N - 2 - I do
      begin
        Score := 0;
        if FFrames[Order[J]].Score < FFrames[Order[J + 1]].Score then Score := -1
        else if FFrames[Order[J]].Score > FFrames[Order[J + 1]].Score then Score := 1;
        if Score < 0 then
          begin
            T := Order[J];
            Order[J] := Order[J + 1];
            Order[J + 1] := T;
          end;
      end;
  Rej := EnsureRange(ARefReject, 0, N);
  Wat := EnsureRange(ARefReject + ARefWatch, 0, N);
  FRejected := 0;
  FWatch := 0;
  FPassed := 0;
  for I := 0 to N - 1 do
    begin
      FFrames[Order[I]].Verdict := 0;
      if I < Rej then
        begin
          FFrames[Order[I]].Verdict := 2;
          Inc(FRejected);
        end
      else if I < Wat then
        begin
          FFrames[Order[I]].Verdict := 1;
          Inc(FWatch);
        end
      else
        Inc(FPassed);
    end;
  FRobustCut := 0;
  T := Length(FFovs);
  if T > 0 then
    begin
      Tube := 0;
      for I := 0 to T - 1 do Tube := Tube + FFovs[I].Score;
      Tube := Tube / T;
      FRobustCut := Tube;
      Tube := 0;
      for I := 0 to T - 1 do Tube := Tube + Sqr(FFovs[I].Score - FRobustCut);
      Tube := Sqrt(Tube / T);
      FRobustCut := FRobustCut + 2 * Tube;
      FRobustAbove := 0;
      for I := 0 to T - 1 do
        if FFovs[I].Score >= FRobustCut then Inc(FRobustAbove);
    end;
end;
function TInspector.FrameCount: Integer;
begin
  Result := Length(FFrames);
end;

function TInspector.FovCount: Integer;
begin
  Result := Length(FFovs);
end;

function TInspector.FixedCut: Double;
begin
  Result := FFixedCut;
end;

function TInspector.RobustCut: Double;
begin
  Result := FRobustCut;
end;

function TInspector.FixedAbove: Integer;
begin
  Result := FFixedAbove;
end;

function TInspector.RobustAbove: Integer;
begin
  Result := FRobustAbove;
end;

function TInspector.PointsTotal: Integer;
begin
  Result := FPointsTotal;
end;

function TInspector.Per100: Double;
begin
  if Length(FFovs) = 0 then Result := 0
  else Result := 100 * FPointsTotal / Length(FFovs);
end;

function TInspector.RejectCount: Integer;
begin
  Result := FRejected;
end;

function TInspector.WatchCount: Integer;
begin
  Result := FWatch;
end;

function TInspector.PassCount: Integer;
begin
  Result := FPassed;
end;

function TInspector.FailedCount: Integer;
begin
  Result := FFailed;
end;

function TInspector.FrameAt(const AIndex: Integer): TFrameRec;
begin
  Result := FFrames[AIndex];
end;

function TInspector.FovAt(const AIndex: Integer): TFovRec;
begin
  Result := FFovs[AIndex];
end;

function TInspector.WorstFrame: Integer;
var
  I: Integer;
  Best: Double;
begin
  Result := 0;
  Best := -1;
  for I := 0 to High(FFrames) do
    if FFrames[I].Score > Best then
      begin
        Best := FFrames[I].Score;
        Result := I;
      end;
end;

function TInspector.MoneyAt(const AUnitLoss: Integer): Integer;
begin
  Result := FRejected * AUnitLoss;
end;

function TInspector.MetricName: string;
begin
  case FMetric of
    imDark: Result := '暗点';
    imRust: Result := '锈色';
    imEdge: Result := '裂纹';
    imBright: Result := '亮点';
  else
    Result := '纹理';
  end;
end;

end.
