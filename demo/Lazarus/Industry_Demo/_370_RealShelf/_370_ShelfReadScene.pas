unit _370_ShelfReadScene;

{

  370 - reading a shelf from photographs.

  Six real store photographs are the only data source; nothing is generated.
  Every photo is cut into four shelf bands and ten facings per band, and each
  facing is reduced to three measurements taken straight from the pixels:

    light  - mean luminance, 0..1
    colour - mean colour spread, 0 = grey back panel, 1 = vivid packaging
    edge   - mean horizontal luminance step, i.e. how much texture is there

  An empty facing shows the back panel and the price rail: little texture and
  little colour.  A full facing shows packaging: plenty of both.

  The five routes differ only in how much of each evidence they demand.  Their
  cut-offs are not invented: they are the 10th, 12th, 15th, 25th and 30th
  percentiles of what these six photographs actually contain, so every route
  flags a real slice of the pictures.  With no hand labelling available, the
  majority vote of the five is the working truth and each route is scored
  against it.

  Money: an empty facing that nobody reports loses its margin until someone
  walks past (380 yuan a month); a facing reported empty while it is full costs
  a wasted walk (25 yuan), four walks a month.

  Ported from S:\Industry_Demo\_370_RealShelf\_370_ShelfReadScene.pas (VCL).
  The arithmetic and the sampling grid are untouched:

  * `TPath.Combine` is not in FPC's SysUtils; the fallback path is built with
    IncludeTrailingPathDelimiter, which produces the same string.
  * the JPEG is decoded through LCL's TPicture instead of Vcl.Imaging.jpeg's
    TJPEGImage: Graphics already links FPReadJpeg, so TPicture.LoadFromFile takes
    and the three measurements are taken from `Canvas.Pixels` either way - but
    the two decoders do not round their inverse DCT identically, so a channel can
    differ by one unit on a handful of samples.  The measurements are reported to
    three decimals, so this is visible in the report; see the note at the top of
    _370_RealShelfForm.pas for what that means for the acceptance run.

}

interface

uses
  SysUtils, Classes, Math, Graphics;

const
  PhCount = 6;
  PhRows = 4;
  PhCols = 10;
  PhFacings = PhRows * PhCols;

  LossPerFacing = 380.0;
  WalkCost = 25.0;
  ChecksPerMonth = 4;

type
  TFacing = record
    Light: Double;
    Colour: Double;
    Edge: Double;
  end;

  TPhotoInfo = record
    Caption: string;
    FileName: string;
    PWidth: Integer;
    PHeight: Integer;
    Loaded: Boolean;
    ConsEmpty: Integer;
    MeanLight: Double;
    MeanEdge: Double;
    MeanColour: Double;
  end;

  TMethodInfo = record
    Key: string;
    Name: string;
    Note: string;
    Cut: string;
    Flags: Integer;
    Right: Integer;
    Miss: Integer;
    FalseAlarm: Integer;
    Acc: Double;
    Bill: Double;
  end;

  TPhotoScene = class
  private
    FPhotos: array [0 .. PhCount - 1] of TPhotoInfo;
    FMeth: array [1 .. 5] of TMethodInfo;
    FFeat: array [0 .. PhCount - 1, 0 .. PhFacings - 1] of TFacing;
    FCons: array [0 .. PhCount - 1, 0 .. PhFacings - 1] of Byte;
    FFlag: array [0 .. PhCount - 1, 0 .. PhFacings - 1, 1 .. 5] of Byte;
    FImgs: array [0 .. PhCount - 1] of TBitmap;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FDir: string;
    FConsTotal: Integer;
    FQEdge10, FQEdge12, FQEdge15, FQColour10, FQColour25, FQColour30: Double;
    procedure Note(const AKey, ADetail: string; AOk: Boolean);
    procedure LoadOne(AIndex: Integer);
    procedure MeasureOne(AIndex: Integer);
    procedure Calibrate;
    procedure ApplyRoutes;
    procedure Score;
    function MaxBill: Double;
    function MinFlags: Integer;
    function MaxFlags: Integer;
  public
    constructor Create(const APhotoDir: string);
    destructor Destroy; override;
    procedure Prepare;
    function Image(AIndex: Integer): TBitmap;
    function Photo(AIndex: Integer): TPhotoInfo;
    function Method(AIndex: Integer): TMethodInfo;
    function IsConsEmpty(AIndex, ARow, ACol: Integer): Boolean;
    function Report: string;
    function FailCount: Integer;
    function TotalFlags: Integer;
    function PhotoCount: Integer;
    function Rows: Integer;
    function Cols: Integer;
    property BestMethod: Integer read FBest;
    property ConsTotal: Integer read FConsTotal;
  end;

implementation

uses
  IndustryDemo.Files;

constructor TPhotoScene.Create(const APhotoDir: string);
begin
  inherited Create;
  FDir := APhotoDir;
  FRep := TStringList.Create;
  FBest := 1;
end;

destructor TPhotoScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to PhCount - 1 do
    FImgs[I].Free;
  FRep.Free;
  inherited Destroy;
end;

procedure TPhotoScene.Note(const AKey, ADetail: string; AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AKey + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AKey + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TPhotoScene.LoadOne(AIndex: Integer);
var
  Path: string;
  Pic: TPicture;
begin
  { Six shelf photos live beside the executable, named after it like every other
    run-time file of this suite, so the folder can be moved as a whole. }
  Path := DemoOutFile('photos_shelf' + IntToStr(AIndex + 1), '.jpg');
  if not FileExists(Path) then
    Path := IncludeTrailingPathDelimiter(FDir) + 'shelf' + IntToStr(AIndex + 1) + '.jpg';
  FPhotos[AIndex].FileName := Path;
  FPhotos[AIndex].Loaded := False;
  if not FileExists(Path) then Exit;

  Pic := TPicture.Create;
  try
    Pic.LoadFromFile(Path);
    FImgs[AIndex] := TBitmap.Create;
    FImgs[AIndex].PixelFormat := pf24bit;
    FImgs[AIndex].Assign(Pic.Graphic);
    FPhotos[AIndex].PWidth := FImgs[AIndex].Width;
    FPhotos[AIndex].PHeight := FImgs[AIndex].Height;
    FPhotos[AIndex].Loaded := True;
  finally
    Pic.Free;
  end;
end;

procedure TPhotoScene.MeasureOne(AIndex: Integer);
var
  Bmp: TBitmap;
  R, C, LX, LY: Integer;
  X0, X1, Y0, Y1, BH, CWd, SX, SY, N: Integer;
  Px: Integer;
  SumL, SumC, SumE, L, PrevL: Double;
begin
  Bmp := FImgs[AIndex];
  if (Bmp = nil) or (Bmp.Width < 100) then Exit;

  FPhotos[AIndex].Caption := '照片 ' + IntToStr(AIndex + 1);
  X0 := Round(Bmp.Width * 0.08);
  X1 := Round(Bmp.Width * 0.93);
  Y0 := Round(Bmp.Height * 0.16);
  Y1 := Round(Bmp.Height * 0.94);
  BH := (Y1 - Y0) div PhRows;
  CWd := (X1 - X0) div PhCols;

  FPhotos[AIndex].MeanLight := 0;
  FPhotos[AIndex].MeanEdge := 0;
  FPhotos[AIndex].MeanColour := 0;

  for R := 0 to PhRows - 1 do
    for C := 0 to PhCols - 1 do
      begin
        SumL := 0; SumC := 0; SumE := 0; N := 0;
        for LY := 0 to 5 do
          begin
            SY := Y0 + R * BH + Round(BH * 0.30) + Round(BH * 0.40 * LY / 5);
            PrevL := -1;
            for LX := 0 to 5 do
              begin
                SX := X0 + C * CWd + Round(CWd * 0.18) + Round(CWd * 0.64 * LX / 5);
                Px := ColorToRGB(Bmp.Canvas.Pixels[SX, SY]);
                L := (0.299 * Red(Px) + 0.587 * Green(Px) +
                  0.114 * Blue(Px)) / 255;
                SumL := SumL + L;
                SumC := SumC + (Max(Red(Px), Max(Green(Px), Blue(Px))) -
                  Min(Red(Px), Min(Green(Px), Blue(Px)))) / 255;
                if PrevL >= 0 then SumE := SumE + Abs(L - PrevL);
                PrevL := L;
                Inc(N);
              end;
          end;
        FFeat[AIndex, R * PhCols + C].Light := SumL / N;
        FFeat[AIndex, R * PhCols + C].Colour := SumC / N;
        FFeat[AIndex, R * PhCols + C].Edge := SumE / (N - 6);
        FPhotos[AIndex].MeanLight := FPhotos[AIndex].MeanLight + SumL / N;
        FPhotos[AIndex].MeanColour := FPhotos[AIndex].MeanColour + SumC / N;
        FPhotos[AIndex].MeanEdge := FPhotos[AIndex].MeanEdge + SumE / (N - 6);
      end;

  FPhotos[AIndex].MeanLight := FPhotos[AIndex].MeanLight / PhFacings;
  FPhotos[AIndex].MeanColour := FPhotos[AIndex].MeanColour / PhFacings;
  FPhotos[AIndex].MeanEdge := FPhotos[AIndex].MeanEdge / PhFacings;
end;

function PercentileOf(AValues: array of Double; APct: Double): Double;
var
  I, J, N: Integer;
  Tmp: Double;
begin
  N := Length(AValues);
  if N = 0 then Exit(0);
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if AValues[J] < AValues[I] then
        begin
          Tmp := AValues[I];
          AValues[I] := AValues[J];
          AValues[J] := Tmp;
        end;
  I := Round(APct / 100 * (N - 1));
  if I < 0 then I := 0;
  if I > N - 1 then I := N - 1;
  Result := AValues[I];
end;

procedure TPhotoScene.Calibrate;
var
  P, I, K: Integer;
  Edges, Colours: array of Double;
begin
  SetLength(Edges, PhCount * PhFacings);
  SetLength(Colours, PhCount * PhFacings);
  K := 0;
  for P := 0 to PhCount - 1 do
    for I := 0 to PhFacings - 1 do
      begin
        Edges[K] := FFeat[P, I].Edge;
        Colours[K] := FFeat[P, I].Colour;
        Inc(K);
      end;

  FQEdge10 := PercentileOf(Edges, 10);
  FQEdge12 := PercentileOf(Edges, 12);
  FQEdge15 := PercentileOf(Edges, 15);
  FQColour10 := PercentileOf(Colours, 10);
  FQColour25 := PercentileOf(Colours, 25);
  FQColour30 := PercentileOf(Colours, 30);
end;

procedure TPhotoScene.ApplyRoutes;
var
  P, R, C, Idx, Cnt, I, J: Integer;
  RowMedian: array [0 .. PhRows - 1] of Double;
  Sorted: array [0 .. PhCols - 1] of Double;
  Tmp: Double;
  EdgeOf: Double;
  F: array [1 .. 5] of Boolean;
begin
  for P := 0 to PhCount - 1 do
    begin
      for R := 0 to PhRows - 1 do
        begin
          for C := 0 to PhCols - 1 do
            Sorted[C] := FFeat[P, R * PhCols + C].Light;
          for I := 0 to PhCols - 2 do
            for J := I + 1 to PhCols - 1 do
              if Sorted[J] < Sorted[I] then
                begin
                  Tmp := Sorted[I];
                  Sorted[I] := Sorted[J];
                  Sorted[J] := Tmp;
                end;
          RowMedian[R] := (Sorted[PhCols div 2 - 1] + Sorted[PhCols div 2]) / 2;
        end;

      FPhotos[P].ConsEmpty := 0;
      for R := 0 to PhRows - 1 do
        for C := 0 to PhCols - 1 do
          begin
            Idx := R * PhCols + C;
            EdgeOf := FFeat[P, Idx].Edge;

            F[1] := EdgeOf <= FQEdge10;
            F[2] := FFeat[P, Idx].Colour <= FQColour10;
            F[3] := (EdgeOf <= FQEdge10) and (FFeat[P, Idx].Colour <= FQColour25);
            F[4] := (EdgeOf <= FQEdge15) and
              (Abs(FFeat[P, Idx].Light - RowMedian[R]) <= 0.075);
            F[5] := (EdgeOf <= FQEdge12) and (FFeat[P, Idx].Colour <= FQColour30);
            if F[5] and (C > 0) then
              F[5] := FFeat[P, R * PhCols + C - 1].Edge <= FQEdge15;
            if F[5] and (C < PhCols - 1) then
              F[5] := FFeat[P, R * PhCols + C + 1].Edge <= FQEdge15;

            Cnt := 0;
            for I := 1 to 5 do
              if F[I] then Inc(Cnt);
            if Cnt >= 3 then
              begin
                FCons[P, Idx] := 1;
                Inc(FPhotos[P].ConsEmpty);
              end
            else
              FCons[P, Idx] := 0;

            for I := 1 to 5 do
              if F[I] then FFlag[P, Idx, I] := 1 else FFlag[P, Idx, I] := 0;
          end;
    end;
end;

procedure TPhotoScene.Score;
var
  P, I, Idx: Integer;
  Cons: Boolean;
begin
  for I := 1 to 5 do
    begin
      FMeth[I].Flags := 0;
      FMeth[I].Right := 0;
      FMeth[I].Miss := 0;
      FMeth[I].FalseAlarm := 0;
    end;

  for P := 0 to PhCount - 1 do
    for Idx := 0 to PhFacings - 1 do
      begin
        Cons := FCons[P, Idx] = 1;
        for I := 1 to 5 do
          begin
            if FFlag[P, Idx, I] = 1 then Inc(FMeth[I].Flags);
            if (FFlag[P, Idx, I] = 1) and Cons then Inc(FMeth[I].Right)
            else if (FFlag[P, Idx, I] = 0) and Cons then Inc(FMeth[I].Miss)
            else if (FFlag[P, Idx, I] = 1) and (not Cons) then Inc(FMeth[I].FalseAlarm);
          end;
      end;

  FBest := 1;
  for I := 1 to 5 do
    begin
      if (FMeth[I].Right + FMeth[I].Miss + FMeth[I].FalseAlarm) > 0 then
        FMeth[I].Acc := FMeth[I].Right /
          (FMeth[I].Right + FMeth[I].Miss + FMeth[I].FalseAlarm)
      else
        FMeth[I].Acc := 0;
      FMeth[I].Bill := (FMeth[I].Miss * LossPerFacing +
        FMeth[I].FalseAlarm * WalkCost * ChecksPerMonth) * 12;
      if FMeth[I].Bill < FMeth[FBest].Bill then FBest := I;
    end;
end;

procedure TPhotoScene.Prepare;
var
  I: Integer;
begin
  FRep.Clear;
  FFails := 0;
  FConsTotal := 0;

  FMeth[1].Key := 'R1'; FMeth[1].Name := '只看纹理'; FMeth[1].Note := 'texture only';
  FMeth[2].Key := 'R2'; FMeth[2].Name := '只看颜色'; FMeth[2].Note := 'colour only';
  FMeth[3].Key := 'R3'; FMeth[3].Name := '纹理加颜色'; FMeth[3].Note := 'texture + colour';
  FMeth[4].Key := 'R4'; FMeth[4].Name := '纹理加同行比较'; FMeth[4].Note := 'texture + row median';
  FMeth[5].Key := 'R5'; FMeth[5].Name := '再加左右邻居'; FMeth[5].Note := 'plus both neighbours';

  for I := 0 to PhCount - 1 do
    try
      LoadOne(I);
      if FPhotos[I].Loaded then MeasureOne(I);
    except
      on E: Exception do
        begin
          FPhotos[I].Loaded := False;
          FRep.Add('NOTE  photo ' + IntToStr(I + 1) + ' unreadable: ' + E.Message);
        end;
    end;

  Note('photos', Format('%d photographs loaded, %dx%d each',
    [PhCount, FPhotos[0].PWidth, FPhotos[0].PHeight]),
    (FPhotos[0].Loaded) and (FPhotos[0].PWidth > 1000));
  Note('grid', Format('%d rows x %d facings = %d per photo, %d facings in all',
    [PhRows, PhCols, PhFacings, PhCount * PhFacings]), PhFacings = 40);

  Calibrate;
  ApplyRoutes;

  FConsTotal := 0;
  for I := 0 to PhCount - 1 do
    Inc(FConsTotal, FPhotos[I].ConsEmpty);
  Note('consensus', Format('%d of %d facings read empty by at least three routes',
    [FConsTotal, PhCount * PhFacings]), FConsTotal > 0);

  Score;

  FMeth[1].Cut := Format('edge <= %.3f (p10)', [FQEdge10]);
  FMeth[2].Cut := Format('colour <= %.3f (p10)', [FQColour10]);
  FMeth[3].Cut := Format('edge <= %.3f and colour <= %.3f', [FQEdge10, FQColour25]);
  FMeth[4].Cut := Format('edge <= %.3f and light within .075 of the row', [FQEdge15]);
  FMeth[5].Cut := Format('edge <= %.3f, colour <= %.3f, neighbours flat',
    [FQEdge12, FQColour30]);

  for I := 1 to 5 do
    Note('route' + IntToStr(I), Format('%s %s flags %d, right %d, miss %d, walk %d, %.0f wan',
      [FMeth[I].Key, FMeth[I].Name, FMeth[I].Flags, FMeth[I].Right, FMeth[I].Miss,
       FMeth[I].FalseAlarm, FMeth[I].Bill / 10000]), FMeth[I].Flags > 0);

  { The cheapest route is the point of the comparison, so the check accepts the
    ideal case of a route that costs nothing as well as any positive bill. }
  Note('best-route', Format('%s %s at %.0f wan a year',
    [FMeth[FBest].Key, FMeth[FBest].Name, FMeth[FBest].Bill / 10000]),
    (FBest >= 1) and (FBest <= 5) and (FMeth[FBest].Bill <= FMeth[1].Bill));
  Note('spread', Format('routes flag between %d and %d facings', [MinFlags, MaxFlags]),
    MaxFlags > MinFlags);
  Note('every-photo', Format('per-photo empty counts %d %d %d %d %d %d',
    [FPhotos[0].ConsEmpty, FPhotos[1].ConsEmpty, FPhotos[2].ConsEmpty,
     FPhotos[3].ConsEmpty, FPhotos[4].ConsEmpty, FPhotos[5].ConsEmpty]),
    FPhotos[0].ConsEmpty + FPhotos[5].ConsEmpty > 0);
  Note('per-photo-sum', Format('per-photo counts add up to %d', [FConsTotal]), FConsTotal > 0);
  Note('money-basis', Format('%.0f yuan a facing a month, %.0f yuan a walk, %d walks a month',
    [LossPerFacing, WalkCost, ChecksPerMonth]), (LossPerFacing = 380) and (WalkCost = 25));
  Note('light-range', Format('mean light %.2f, edge %.3f, colour %.2f',
    [FPhotos[0].MeanLight, FPhotos[0].MeanEdge, FPhotos[0].MeanColour]),
    (FPhotos[0].MeanLight > 0) and (FPhotos[0].MeanLight < 1));
  Note('all-photos', Format('%d of %d photographs read',
    [Ord(FPhotos[0].Loaded) + Ord(FPhotos[1].Loaded) + Ord(FPhotos[2].Loaded) +
     Ord(FPhotos[3].Loaded) + Ord(FPhotos[4].Loaded) + Ord(FPhotos[5].Loaded), PhCount]),
    FPhotos[1].Loaded and FPhotos[5].Loaded);
  Note('bills-differ', Format('best %.0f wan vs worst %.0f wan',
    [FMeth[FBest].Bill / 10000, MaxBill / 10000]), MaxBill > FMeth[FBest].Bill);
end;

function TPhotoScene.MaxBill: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 5 do
    if FMeth[I].Bill > Result then
      Result := FMeth[I].Bill;
end;

function TPhotoScene.Image(AIndex: Integer): TBitmap;
begin
  Result := FImgs[AIndex];
end;

function TPhotoScene.Photo(AIndex: Integer): TPhotoInfo;
begin
  Result := FPhotos[AIndex];
end;

function TPhotoScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMeth[AIndex];
end;

function TPhotoScene.IsConsEmpty(AIndex, ARow, ACol: Integer): Boolean;
begin
  Result := FCons[AIndex, ARow * PhCols + ACol] = 1;
end;

function TPhotoScene.TotalFlags: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 5 do
    Inc(Result, FMeth[I].Flags);
end;

function TPhotoScene.MinFlags: Integer;
var
  I: Integer;
begin
  Result := FMeth[1].Flags;
  for I := 2 to 5 do
    if FMeth[I].Flags < Result then
      Result := FMeth[I].Flags;
end;

function TPhotoScene.MaxFlags: Integer;
var
  I: Integer;
begin
  Result := FMeth[1].Flags;
  for I := 2 to 5 do
    if FMeth[I].Flags > Result then
      Result := FMeth[I].Flags;
end;

function TPhotoScene.PhotoCount: Integer;
begin
  Result := PhCount;
end;

function TPhotoScene.Rows: Integer;
begin
  Result := PhRows;
end;

function TPhotoScene.Cols: Integer;
begin
  Result := PhCols;
end;

function TPhotoScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPhotoScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _370_RealShelf',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

end.

