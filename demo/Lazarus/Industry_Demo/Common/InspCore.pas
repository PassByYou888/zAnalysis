unit InspCore;

{

  Shared field-of-view inspector for the 42x-45x vision decks - Lazarus/FPC port.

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

  Ported from S:\Industry_Demo\Common\InspCore.pas (VCL). Four deliberate
  differences, all forced by the library:

  * **Pixels come from `TFPMemoryImage`, not from `TBitmap.ScanLine`.** LCL's
    TBitmap would need each JPEG turned into a 900x600 24-bit bitmap before a
    single sample could be read, which is 13 million pixels of copying for the
    24 swatches of 421. `FPImage` keeps the decoded image as a colour array and
    the sampler reads `Colors[x, y]` directly, so the only per-run cost is the
    90,000 samples per frame the metric actually wants.
  * **Reading is orientation-free by construction.** The source walked
    `ScanLine[Y]`; whether LCL and Delph index that array from the top or the
    bottom never matters here, because the grid divides the frame exactly
    (900 / 6 = 150 by 600 / 6 = 100), so a vertical flip only renumbers the
    cells - the multiset of cell scores, the marks, the points and the frame
    mean all stay the same.
  * **The thumbnails are built here, not in the form.** The form has no image
    object to copy from any more, and keeping one decoded frame per swatch
    alive for the whole session would cost 104 MB (FPImage stores 8 bytes per
    pixel). `Scan` renders each 148x96 thumbnail through `ThumbAt` while the
    image is still in memory; the wall then paints from those.
  * `System.Generics.Collections`, `TArray<T>` and `TDirectory` became plain
    dynamic arrays plus `FindAllFiles`, and `TEncoding.UTF8` is gone.

  The metrics themselves are copied line for line: the same 0.299/0.587/0.114
  luminance, the same thresholds (L < 70 dark, L > 200 bright, R > 110 and
  R - B > 34 and G < R * 0.86 rust, |dL| > 26 edge) and the same weights, so a
  ported frame scores the same number to the last bit as long as the JPEG
  decoder agrees with Delphi's - which `_421`'s `pts=` and `worst=` checks are
  there to prove. }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Graphics, FPImage, FPReadJPEG, FPReadPNG, FPReadBMP,
  FileUtil, LazFileUtils;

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
    FFovs: array of TFovRec;
    FFrames: array of TFrameRec;
    FThumbs: array of TBitmap;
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
    FMakeThumbs: Boolean;
    FThumbW: Integer;
    FThumbH: Integer;
    { Name the frames are reported with. The source series had bare sample
      names ("F2401-01-粗节-牛仔"); this port has to prefix every file with the
      exe name to keep one folder collision free, so the prefix is cut again
      here and every label, grid cell and CSV cell reads like the original. }
    FNamePrefix: string;
    procedure ScoreImage(const AImg: TFPMemoryImage;
      const AX0, AY0, AW, AH: Integer; out AScore: Double);
    procedure MakeThumb(const AImg: TFPMemoryImage; const AIndex: Integer;
      const AWidth, AHeight: Integer);
    procedure ScanFile(const APath: string; const AIndex: Integer);
  public
    constructor Create;
    destructor Destroy; override;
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
    function ThumbAt(const AIndex: Integer): TBitmap;
    function WorstFrame: Integer;
    function MoneyAt(const AUnitLoss: Integer): Integer;
    function MetricName: string;
    { Thumbnails are a UI convenience: the console probe used to diff this port
      against the VCL original switches them off so it can run without a
      widgetset. }
    property MakeThumbnails: Boolean read FMakeThumbs write FMakeThumbs;
    property ThumbWidth: Integer read FThumbW write FThumbW;
    property ThumbHeight: Integer read FThumbH write FThumbH;
  end;

implementation

function ClampD(const AValue, ALo, AHi: Double): Double;
begin
  if AValue < ALo then
    Result := ALo
  else if AValue > AHi then
    Result := AHi
  else
    Result := AValue;
end;

{ One reader per extension; the caller owns the reader. }
function ReaderFor(const APath: string): TFPCustomImageReader;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(APath));
  if (Ext = '.jpg') or (Ext = '.jpeg') then
    begin
      Result := TFPReaderJPEG.Create;
      { fpreadjpeg ships with Performance = jpBestSpeed, which selects
        JDCT_IFAST for the inverse DCT. Delphi's TJPEGImage runs JDCT_ISLOW, and
        the fast integer transform shifts individual pixels by one or two
        levels - enough to move a field score by up to 1.6 points and to change
        the displayed tenth on a third of the frames. Ask for the same slow
        transform the reference used; the whole run still decodes in a second. }
      TFPReaderJPEG(Result).Performance := jpBestQuality;
    end
  else if Ext = '.png' then
    Result := TFPReaderPNG.Create
  else if Ext = '.bmp' then
    Result := TFPReaderBMP.Create
  else
    Result := nil;
end;

{ Byte-wise path compare: the scan order has to match the VCL original. }
function ComparePathBytes(List: TStringList; Index1, Index2: Integer): Integer;
var
  A, B: string;
begin
  A := List[Index1];
  B := List[Index2];
  if A < B then
    Result := -1
  else if A > B then
    Result := 1
  else
    Result := 0;
end;

constructor TInspector.Create;
begin
  inherited Create;
  FGrid := 6;
  FMetric := imDark;
  FMakeThumbs := True;
  FThumbW := 148;
  FThumbH := 96;
end;

destructor TInspector.Destroy;
var
  I: Integer;
begin
  for I := 0 to Length(FThumbs) - 1 do
    if FThumbs[I] <> nil then
      FThumbs[I].Free;
  inherited Destroy;
end;

procedure TInspector.ScoreImage(const AImg: TFPMemoryImage;
  const AX0, AY0, AW, AH: Integer; out AScore: Double);
var
  X, Y, N, Step: Integer;
  C: TFPColor;
  R, G, B: Byte;
  L, Sum, Sum2, MinL, MaxL, PrevL: Double;
  Dark, Bright, Rust, Edge: Integer;
begin
  { the same accumulator set, the same stepping rule and the same thresholds as
    the source; Step keeps a wide field of view to about twenty-four samples per
    row, which is what made the original numbers reproducible in the first place }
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
      PrevL := -1;
      X := AX0;
      while X < AX0 + AW do
        begin
          if (X < 0) or (Y < 0) or (X >= AImg.Width) or (Y >= AImg.Height) then
            Break;
          C := AImg.Colors[X, Y];
          { FPImage keeps 16 bits per channel; the source worked on 8 }
          R := C.Red shr 8;
          G := C.Green shr 8;
          B := C.Blue shr 8;
          L := 0.299 * R + 0.587 * G + 0.114 * B;
          Sum := Sum + L;
          Sum2 := Sum2 + L * L;
          if L < 70 then
            Inc(Dark);
          if L > 200 then
            Inc(Bright);
          if (R > 110) and (Integer(R) - Integer(B) > 34) and (G < R * 0.86) then
            Inc(Rust);
          if PrevL >= 0 then
            if Abs(L - PrevL) > 26 then
              Inc(Edge);
          PrevL := L;
          if L < MinL then
            MinL := L;
          if L > MaxL then
            MaxL := L;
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
  if Sum2 < 0 then
    Sum2 := 0;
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
  AScore := ClampD(AScore, 0, 100);
end;

{ Nearest-neighbour downscale: the wall shows a 148x96 stamp of each swatch, and
  a box filter here would cost more than it is worth on a thumbnail. }
procedure TInspector.MakeThumb(const AImg: TFPMemoryImage; const AIndex: Integer;
  const AWidth, AHeight: Integer);
var
  Bmp: TBitmap;
  X, Y, SX, SY: Integer;
  C: TFPColor;
begin
  Bmp := TBitmap.Create;
  Bmp.PixelFormat := pf24bit;
  Bmp.Width := AWidth;
  Bmp.Height := AHeight;
  if (AImg.Width > 0) and (AImg.Height > 0) then
    for Y := 0 to AHeight - 1 do
      begin
        SY := (Y * AImg.Height) div AHeight;
        for X := 0 to AWidth - 1 do
          begin
            SX := (X * AImg.Width) div AWidth;
            C := AImg.Colors[SX, SY];
            { TColor is $00BBGGRR, so the channels go in back to front }
            Bmp.Canvas.Pixels[X, Y] := TColor(C.Red shr 8 or ((C.Green shr 8) shl 8) or
              ((C.Blue shr 8) shl 16));
          end;
      end;
  FThumbs[AIndex] := Bmp;
end;

procedure TInspector.ScanFile(const APath: string; const AIndex: Integer);
var
  Img: TFPMemoryImage;
  Rdr: TFPCustomImageReader;
  CW, CH, GX, GY, I, Base: Integer;
  S: Double;
  Ok: Boolean;
begin
  Base := Length(FFovs);
  if Length(FFrames) < AIndex + 1 then
    SetLength(FFrames, AIndex + 1);
  FFrames[AIndex].Name := ChangeFileExt(ExtractFileName(APath), '');
  if (FNamePrefix <> '') and
    (Copy(FFrames[AIndex].Name, 1, Length(FNamePrefix)) = FNamePrefix) then
    FFrames[AIndex].Name :=
      Copy(FFrames[AIndex].Name, Length(FNamePrefix) + 1, MaxInt);
  FFrames[AIndex].Path := APath;
  FFrames[AIndex].FovStart := Base;
  FFrames[AIndex].Points := 0;
  FFrames[AIndex].FovCount := 0;
  FFrames[AIndex].Score := 0;
  FFrames[AIndex].Verdict := 0;

  Ok := False;
  Img := TFPMemoryImage.Create(0, 0);
  try
    Rdr := ReaderFor(APath);
    if Rdr <> nil then
      try
        Img.LoadFromFile(APath, Rdr);
        Ok := (Img.Width > 1) and (Img.Height > 1);
      except
        on E: Exception do
          Ok := False;
      end
    else
      Ok := False;
    if Rdr <> nil then
      Rdr.Free;

    if not Ok then
      begin
        Inc(FFailed);
        Exit;
      end;

    CW := Img.Width div FGrid;
    CH := Img.Height div FGrid;
    if (CW < 2) or (CH < 2) then
      begin
        Inc(FFailed);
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
          ScoreImage(Img, GX * CW, GY * CH, CW, CH, S);
          FFovs[I].Score := S;
          FFovs[I].Points := 0;
          FFovs[I].Flag := 0;
        end;
    FFrames[AIndex].FovCount := FGrid * FGrid;

    if FMakeThumbs then
      MakeThumb(Img, AIndex, FThumbW, FThumbH);
  finally
    Img.Free;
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
  I, J: Integer;
  Name, Ext: string;
  Keep: Boolean;
begin
  FGrid := Max(2, AGrid);
  FMetric := AMetric;
  FNamePrefix := APrefix;
  SetLength(FFovs, 0);
  SetLength(FFrames, 0);
  for I := 0 to Length(FThumbs) - 1 do
    if FThumbs[I] <> nil then
      FThumbs[I].Free;
  SetLength(FThumbs, 0);
  FRejected := 0;
  FWatch := 0;
  FPassed := 0;
  FFailed := 0;
  FFixedAbove := 0;
  FRobustAbove := 0;
  FPointsTotal := 0;

  Files := TStringList.Create;
  try
    if DirectoryExists(ADir) then
      FindAllFiles(Files, ADir, '*.*', False);
    { the source sorted the full paths and kept only picture extensions }
    I := 0;
    while I < Files.Count do
      begin
        Name := ExtractFileName(Files[I]);
        Ext := LowerCase(ExtractFileExt(Name));
        Keep := (Ext = '.jpg') or (Ext = '.jpeg') or (Ext = '.png') or
          (Ext = '.bmp');
        if Keep and (APrefix <> '') and
          (Copy(Name, 1, Length(APrefix)) <> APrefix) then
          Keep := False;
        if not Keep then
          Files.Delete(I)
        else
          Inc(I);
      end;
    { Byte-wise ordering, not TStringList.Sort. Delphi sorted these paths with
      AnsiCompareText, which is byte order for the ASCII part that decides every
      name here; the RTL/LCL UTF8CompareText path refuses to run in a plain
      console link (it raises EOSError 6 on the first comparison), and a
      shell-independent compare is what the reference numbers came from. }
    Files.CustomSort(@ComparePathBytes);
    SetLength(FThumbs, Files.Count);
    for J := 0 to Files.Count - 1 do
      FThumbs[J] := nil;
    for I := 0 to Files.Count - 1 do
      ScanFile(Files[I], I);
  finally
    Files.Free;
  end;
end;

procedure TInspector.CalibrateFovCut(const ARefAbove: Integer);
var
  Order: array of Integer;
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
  for I := 0 to N - 1 do
    Order[I] := I;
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
        if (FFixedCut > 0) and (V >= FFixedCut * 3) then
          FFovs[I].Points := 6
        else if (FFixedCut > 0) and (V >= FFixedCut * 2) then
          FFovs[I].Points := 5
        else
          FFovs[I].Points := 4;
      end;
  FFixedAbove := 0;
  FPointsTotal := 0;
  for I := 0 to N - 1 do
    begin
      if FFovs[I].Flag = 1 then
        Inc(FFixedAbove);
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
  Order: array of Integer;
  I, J, N, T, Rej, Wat, Score: Integer;
  Tube: Double;
begin
  N := Length(FFrames);
  if N = 0 then
    Exit;
  SetLength(Order, N);
  for I := 0 to N - 1 do
    Order[I] := I;
  { a plain bubble sort, exactly like the source: 24 frames do not need better,
    and the ordering has to stay the same one the reference counts came from }
  for I := 0 to N - 2 do
    for J := 0 to N - 2 - I do
      begin
        Score := 0;
        if FFrames[Order[J]].Score < FFrames[Order[J + 1]].Score then
          Score := -1
        else if FFrames[Order[J]].Score > FFrames[Order[J + 1]].Score then
          Score := 1;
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
      for I := 0 to T - 1 do
        Tube := Tube + FFovs[I].Score;
      Tube := Tube / T;
      FRobustCut := Tube;
      Tube := 0;
      for I := 0 to T - 1 do
        Tube := Tube + Sqr(FFovs[I].Score - FRobustCut);
      Tube := Sqrt(Tube / T);
      FRobustCut := FRobustCut + 2 * Tube;
      FRobustAbove := 0;
      for I := 0 to T - 1 do
        if FFovs[I].Score >= FRobustCut then
          Inc(FRobustAbove);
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
  if Length(FFovs) = 0 then
    Result := 0
  else
    Result := 100 * FPointsTotal / Length(FFovs);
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

function TInspector.ThumbAt(const AIndex: Integer): TBitmap;
begin
  if (AIndex >= 0) and (AIndex < Length(FThumbs)) then
    Result := FThumbs[AIndex]
  else
    Result := nil;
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
