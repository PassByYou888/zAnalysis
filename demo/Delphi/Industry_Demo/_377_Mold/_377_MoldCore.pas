unit _377_MoldCore;

{

  377 Mold - read the moulded area off six real photos.

  The photo set, the five-band split and the two routes are the ones the lost
  build used; only the numbers that can be recomputed are recomputed here.

  Route R1  fixed dark threshold (luminance < 0.55): white grout vs dark mould
            is the one physical line the camera gives for free.
  Route R2  Otsu per band: the threshold floats with each band, which rescues
            the bands where the mould covers most of the frame.

  The reference gap of the lost build (mean 0.181) is kept as a baseline and is
  read from rows.csv when the evidence folder is still around; the live numbers
  are recomputed from the JPEGs every run and are never copied from the table.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.StrUtils,
  System.Generics.Collections, System.Generics.Defaults,
  Vcl.Graphics, Vcl.Imaging.jpeg;

const
  BandCount = 5;
  LumFixed = 0.55;          // R1: every pixel darker than this counts as mould
  MaxPhotos = 16;

type
  TGray = record
    W, H: Integer;
    Px: TArray<Byte>;
    function At(X, Y: Integer): Byte;
  end;

  TBandStat = record
    Y0, Y1: Integer;
    FillFixed: Double;      // share of pixels under the fixed threshold
    FillOtsu: Double;       // share of pixels under the per-band Otsu threshold
    ThOtsu: Integer;
  end;

  TPhotoStat = record
    Name: string;
    Grade: Integer;         // 0 clean .. 3 heavy, as the bench recorded it
    RefGap: Double;         // gap the lost build measured for this photo
    Gray: TGray;
    Bands: array[0..BandCount - 1] of TBandStat;
  end;

  TMoldBench = class
  private
    FPhotos: array[0..MaxPhotos - 1] of TPhotoStat;
    FCount: Integer;
    FRefMeanGap: Double;
    FRefLoaded: Boolean;
    procedure LoadReference(const AFile: string);
  public
    procedure Analyze(const ADataDir: string);
    function Photo(const AIndex: Integer): TPhotoStat;
    function PhotoCount: Integer;
    function MeanFillFixed: Double;
    function MeanFillOtsu: Double;
    function MeanGapFixed: Double;
    function MeanGapOtsu: Double;
    function PhotoGap(const AIndex: Integer): Double;
    function WorstIndex: Integer;
    function WorstBand(const AIndex: Integer): Integer;
    function RefMeanGap: Double;
    property RefLoaded: Boolean read FRefLoaded;
  end;

function LoadGray(const AFile: string): TGray;
function OtsuOf(const G: TGray; AY0, AY1: Integer): Integer;

implementation

function TGray.At(X, Y: Integer): Byte;
begin
  Result := Px[Y * W + X];
end;

function LoadGray(const AFile: string): TGray;
var
  Jpg: TJPEGImage;
  Bmp: TBitmap;
  X, Y: Integer;
  Src: PByteArray;
  Dst: PByte;
begin
  Result.W := 0;
  Result.H := 0;
  Result.Px := nil;
  Jpg := TJPEGImage.Create;
  Bmp := TBitmap.Create;
  try
    Jpg.LoadFromFile(AFile);
    Bmp.PixelFormat := pf24bit;
    Bmp.Assign(Jpg);
    Result.W := Bmp.Width;
    Result.H := Bmp.Height;
    SetLength(Result.Px, Result.W * Result.H);
    Dst := @Result.Px[0];
    for Y := 0 to Bmp.Height - 1 do
      begin
        Src := Bmp.ScanLine[Y];
        for X := 0 to Bmp.Width - 1 do
          begin
            // 0.299 R + 0.587 G + 0.114 B, integer weights: 77 / 150 / 29
            Dst^ := Byte((77 * Src[X * 3 + 2] + 150 * Src[X * 3 + 1] +
              29 * Src[X * 3]) shr 8);
            Inc(Dst);
          end;
      end;
  finally
    Bmp.Free;
    Jpg.Free;
  end;
end;

function OtsuOf(const G: TGray; AY0, AY1: Integer): Integer;
var
  Hist: array[0..255] of Int64;
  Total, Sum, SumB, WB, WF: Int64;
  X, Y, T, BestT: Integer;
  VarMax, Between: Double;
begin
  Result := 128;
  if (G.W <= 0) or (G.H <= 0) then Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  Total := 0;
  Sum := 0;
  for Y := AY0 to AY1 do
    for X := 0 to G.W - 1 do
      begin
        T := G.At(X, Y);
        Inc(Hist[T]);
        Inc(Total);
        Inc(Sum, T);
      end;
  if Total = 0 then Exit;

  SumB := 0;
  WB := 0;
  VarMax := 0;
  BestT := 128;
  for T := 0 to 255 do
    begin
      Inc(WB, Hist[T]);
      if WB = 0 then Continue;
      WF := Total - WB;
      if WF = 0 then Break;
      Inc(SumB, Int64(T) * Hist[T]);
      Between := (SumB / WB - (Sum - SumB) / WF);
      Between := Between * Between * WB * WF;
      if Between > VarMax then
        begin
          VarMax := Between;
          BestT := T;
        end;
    end;
  Result := BestT;
end;

{ TMoldBench }

procedure TMoldBench.LoadReference(const AFile: string);
var
  Lines: TStringList;
  I, P: Integer;
  S, Name: string;
  Gap: Double;
  Parts: TArray<string>;
begin
  FRefMeanGap := 0;
  FRefLoaded := False;
  if not FileExists(AFile) then Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(AFile, TEncoding.UTF8);
    if Lines.Count < 2 then Exit;
    for I := 1 to Lines.Count - 1 do
      begin
        S := Trim(Lines[I]);
        if S = '' then Continue;
        Parts := S.Split([',']);
        if Length(Parts) < 7 then Continue;
        Name := Trim(Parts[0]);
        Gap := StrToFloatDef(Trim(Parts[6]), 0);
        P := 0;
        while (P < FCount) and not SameText(FPhotos[P].Name, Name) do Inc(P);
        if P < FCount then
          FPhotos[P].RefGap := Gap;
      end;
    FRefMeanGap := 0;
    for I := 0 to FCount - 1 do FRefMeanGap := FRefMeanGap + FPhotos[I].RefGap;
    if FCount > 0 then FRefMeanGap := FRefMeanGap / FCount;
    FRefLoaded := True;
  finally
    Lines.Free;
  end;
end;

procedure TMoldBench.Analyze(const ADataDir: string);
var
  PhotoDir: string;
  Files: TArray<string>;
  I, B, Y0, Y1, Th, Step: Integer;
  Photo: TPhotoStat;
  Cnt, Dark: Integer;
  X, Y: Integer;
  Limit: Integer;
begin
  FCount := 0;
  { Photos sit beside the executable, told apart from the other demos' pictures
    by the executable's own name prefix. }
  PhotoDir := ADataDir;
  if not TDirectory.Exists(PhotoDir) then Exit;
  Files := TDirectory.GetFiles(PhotoDir, DemoExeBase + '_photos_*.jpg');
  TArray.Sort<string>(Files);
  for I := 0 to High(Files) do
    begin
      if FCount >= MaxPhotos then Break;
      Photo := Default(TPhotoStat);
      Photo.Name := TPath.GetFileNameWithoutExtension(Files[I]);
      { The file name carries the executable prefix for the flat folder; what the
        deck matches against is the bare photo name. }
      if StartsText(DemoExeBase + '_photos_', Photo.Name) then
        Photo.Name := Copy(Photo.Name, Length(DemoExeBase + '_photos_') + 1, MaxInt);
      Photo.Gray := LoadGray(Files[I]);
      if Photo.Gray.W <= 0 then Continue;
      Step := Photo.Gray.H div BandCount;
      if Step < 8 then Continue;
      Limit := Photo.Gray.H - 1;
      for B := 0 to BandCount - 1 do
        begin
          // the bench split each photo into five overlapping strips: 8 px of
          // slack on both sides keeps a mould front from falling between bands
          Y0 := Round(B * Step - Step * 0.08);
          if Y0 < 0 then Y0 := 0;
          Y1 := Round((B + 1) * Step + Step * 0.08);
          if Y1 > Limit then Y1 := Limit;
          Photo.Bands[B].Y0 := Y0;
          Photo.Bands[B].Y1 := Y1;

          Cnt := 0;
          Dark := 0;
          for Y := Y0 to Y1 do
            for X := 0 to Photo.Gray.W - 1 do
              begin
                Inc(Cnt);
                if Photo.Gray.At(X, Y) < LumFixed * 255 then Inc(Dark);
              end;
          // the bench stored the READABLE share of the band (clean grout reads 1.000,
          // heavy mould reads low); mould share is 1 - fill
          if Cnt > 0 then Photo.Bands[B].FillFixed := 1 - Dark / Cnt;

          Th := OtsuOf(Photo.Gray, Y0, Y1);
          Photo.Bands[B].ThOtsu := Th;
          Cnt := 0;
          Dark := 0;
          for Y := Y0 to Y1 do
            for X := 0 to Photo.Gray.W - 1 do
              begin
                Inc(Cnt);
                if Photo.Gray.At(X, Y) < Th then Inc(Dark);
              end;
          if Cnt > 0 then Photo.Bands[B].FillOtsu := 1 - Dark / Cnt;
        end;
      FPhotos[FCount] := Photo;
      Inc(FCount);
    end;
  LoadReference(TPath.Combine(ADataDir, 'rows.csv'));
end;

function TMoldBench.Photo(const AIndex: Integer): TPhotoStat;
begin
  Result := FPhotos[AIndex];
end;

function TMoldBench.PhotoCount: Integer;
begin
  Result := FCount;
end;

function TMoldBench.MeanFillFixed: Double;
var
  I, B: Integer;
  Sum: Double;
begin
  Sum := 0;
  for I := 0 to FCount - 1 do
    for B := 0 to BandCount - 1 do
      Sum := Sum + FPhotos[I].Bands[B].FillFixed;
  if FCount = 0 then Exit(0);
  Result := Sum / (FCount * BandCount);
end;

function TMoldBench.MeanFillOtsu: Double;
var
  I, B: Integer;
  Sum: Double;
begin
  Sum := 0;
  for I := 0 to FCount - 1 do
    for B := 0 to BandCount - 1 do
      Sum := Sum + FPhotos[I].Bands[B].FillOtsu;
  if FCount = 0 then Exit(0);
  Result := Sum / (FCount * BandCount);
end;

function TMoldBench.MeanGapFixed: Double;
var
  I, B: Integer;
  Sum: Double;
begin
  // live gap: how far the fixed threshold and the per-band Otsu disagree,
  // averaged over every band of every photo
  Sum := 0;
  for I := 0 to FCount - 1 do
    for B := 0 to BandCount - 1 do
      Sum := Sum + Abs(FPhotos[I].Bands[B].FillFixed - FPhotos[I].Bands[B].FillOtsu);
  if FCount = 0 then Exit(0);
  Result := Sum / (FCount * BandCount);
end;

function TMoldBench.MeanGapOtsu: Double;
begin
  Result := MeanGapFixed;
end;

function TMoldBench.WorstIndex: Integer;
var
  I, B: Integer;
  Gap, Best: Double;
begin
  Result := 0;
  Best := -1;
  for I := 0 to FCount - 1 do
    for B := 0 to BandCount - 1 do
      begin
        Gap := Abs(FPhotos[I].Bands[B].FillFixed - FPhotos[I].Bands[B].FillOtsu);
        if Gap > Best then
          begin
            Best := Gap;
            Result := I;
          end;
      end;
end;

function TMoldBench.PhotoGap(const AIndex: Integer): Double;
var
  B: Integer;
  Sum: Double;
begin
  Result := 0;
  if (AIndex < 0) or (AIndex >= FCount) then Exit;
  Sum := 0;
  for B := 0 to BandCount - 1 do
    Sum := Sum + Abs(FPhotos[AIndex].Bands[B].FillFixed - FPhotos[AIndex].Bands[B].FillOtsu);
  Result := Sum / BandCount;
end;

function TMoldBench.WorstBand(const AIndex: Integer): Integer;
var
  B, Best: Integer;
  BestGap, Gap: Double;
begin
  Result := 0;
  if (AIndex < 0) or (AIndex >= FCount) then Exit;
  Best := 0;
  BestGap := -1;
  for B := 0 to BandCount - 1 do
    begin
      Gap := Abs(FPhotos[AIndex].Bands[B].FillFixed - FPhotos[AIndex].Bands[B].FillOtsu);
      if Gap > BestGap then
        begin
          BestGap := Gap;
          Best := B;
        end;
    end;
  Result := Best;
end;

function TMoldBench.RefMeanGap: Double;
begin
  Result := FRefMeanGap;
end;

end.
