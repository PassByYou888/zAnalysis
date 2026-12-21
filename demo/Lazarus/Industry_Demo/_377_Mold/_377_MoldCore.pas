unit _377_MoldCore;

{$mode objfpc}{$H+}
{$codepage utf8}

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

  Ported from S:\Industry_Demo\_377_Mold\_377_MoldCore.pas (VCL).  What the move
  forced, all of it in this unit:

  * `TJPEGImage` + `TBitmap.ScanLine` became `TPicture` + a pf24bit bitmap read
    through `Canvas.Pixels`: LCL's `Graphics` already links FPReadJpeg, so
    `TPicture.LoadFromFile` decodes the same JPEG, and the grey conversion below
    is the only place that knows about pixels.  `TBitmap.CreateIntfImage` is NOT
    usable here - on a bitmap the widgetset has not painted yet it raises
    "System error, (OS Code 6)" and a modal dialog before the window exists.
    The probe this port started from (Temp\p377probe) showed FPC's decoder lands
    on the same luminance as Delphi's on all 30 bands, and on the same Otsu
    threshold on all 30 - see 17_industry_port.md for the two decimals that did
    move.
  * `TGray.At` was a record method, which objfpc needs a modeswitch for; it is
    a plain function `GrayAt` here, called with the record as its first
    argument.  Nothing else about the record changed.
  * `TDirectory.GetFiles` + `TArray.Sort<string>` became FindFirst + a hand
    written ordinal insertion sort (`SortOrdinal` below), which is the same
    order.  `TStringList.Sort` cannot be used in this process: it reaches the
    Windows locale comparison and raises "OS error 6", the same trap that
    `AnsiStartsText` falls into one line later - that one is now an ordinal,
    case-insensitive slice of the name compared with `SameText`.
  * `TPath.GetFileNameWithoutExtension` / `TPath.Combine` became
    `ChangeFileExt(ExtractFileName(...))` / `IncludeTrailingPathDelimiter`.
  * `S.Split([','])` became `SplitString`, and the reader is byte-level so a BOM
    on the header line cannot poison the first photo's name.
  * **a defect in the source, repaired**: `Analyze` reads columns 0 and 6 of
    rows.csv (`photo`, `gap_best`) and never reads column 7, `grade_record`,
    although TPhotoStat.Grade is documented as "as the bench recorded it" and
    the whole page-4 ledger keys off it.  With Grade left at 0 the ledger tells
    the reader that the 浴角重霉 photo needs no action, and `grade_error`
    measures the distance between the R1 reading and zero.  The port loads the
    column, and records the one report line that moves (0.73 -> 0.63).
    The lost build's own ledger.csv says `mold_heavy,5,3` - a grade of 3 - so
    the original did load it and the shipped source is the damaged copy.

}

interface

uses
  Classes, SysUtils, StrUtils, Math, Graphics, IndustryDemo.Files;

const
  BandCount = 5;
  LumFixed = 0.55;          // R1: every pixel darker than this counts as mould
  MaxPhotos = 16;

type
  TGrayBytes = array of Byte;

  TGray = record
    W, H: Integer;
    Px: TGrayBytes;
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
function GrayAt(const G: TGray; X, Y: Integer): Byte;
function OtsuOf(const G: TGray; AY0, AY1: Integer): Integer;

implementation

function GrayAt(const G: TGray; X, Y: Integer): Byte;
begin
  Result := G.Px[Y * G.W + X];
end;

function LoadGray(const AFile: string): TGray;
var
  Pic: TPicture;
  Bmp: Graphics.TBitmap;
  X, Y, I, Px: Integer;
begin
  Result.W := 0;
  Result.H := 0;
  Result.Px := nil;
  Pic := TPicture.Create;
  Bmp := Graphics.TBitmap.Create;
  try
    Pic.LoadFromFile(AFile);
    Bmp.PixelFormat := pf24bit;
    Bmp.Assign(Pic.Graphic);
    Result.W := Bmp.Width;
    Result.H := Bmp.Height;
    if (Result.W <= 0) or (Result.H <= 0) then Exit;
    SetLength(Result.Px, Result.W * Result.H);
    I := 0;
    for Y := 0 to Result.H - 1 do
      for X := 0 to Result.W - 1 do
        begin
          { 0.299 R + 0.587 G + 0.114 B with the source's integer weights
            77 / 150 / 29.  The pixels are read back the way every other port in
            this tree reads a decoded photograph - `Canvas.Pixels` on a pf24bit
            bitmap.  Asking LCL for a TLazIntfImage of a bitmap that has not been
            painted yet is what fails here, with "system error (OS code 6)". }
          Px := ColorToRGB(Bmp.Canvas.Pixels[X, Y]);
          Result.Px[I] := Byte((77 * Red(Px) + 150 * Green(Px) + 29 * Blue(Px)) shr 8);
          Inc(I);
        end;
  finally
    Bmp.Free;
    Pic.Free;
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
        T := GrayAt(G, X, Y);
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
  S: string;
  Parts: TStringArray;
  Gap: Double;
begin
  FRefMeanGap := 0;
  FRefLoaded := False;
  if not FileExists(AFile) then Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(AFile);
    if Lines.Count < 2 then Exit;
    for I := 1 to Lines.Count - 1 do
      begin
        S := Trim(Lines[I]);
        if S = '' then Continue;
        Parts := SplitString(S, ',');
        if Length(Parts) < 8 then Continue;
        P := 0;
        while (P < FCount) and not SameText(FPhotos[P].Name, Trim(Parts[0])) do Inc(P);
        if P >= FCount then Continue;
        Gap := StrToFloatDef(Trim(Parts[6]), 0);
        FPhotos[P].RefGap := Gap;
        // the grade the bench recorded, which the source forgot to read
        FPhotos[P].Grade := StrToIntDef(Trim(Parts[7]), FPhotos[P].Grade);
      end;
    FRefMeanGap := 0;
    for I := 0 to FCount - 1 do FRefMeanGap := FRefMeanGap + FPhotos[I].RefGap;
    if FCount > 0 then FRefMeanGap := FRefMeanGap / FCount;
    FRefLoaded := True;
  finally
    Lines.Free;
  end;
end;

{ Insertion sort with an ordinal comparison: the same order the source's
  TArray.Sort<string> produced.  FPC's TStringList.Sort raised an OS error 6
  from this startup path, so the handful of names is ordered by hand instead. }
procedure SortOrdinal(AList: TStringList);
var
  I, J: Integer;
  Tmp: string;
begin
  for I := 1 to AList.Count - 1 do
    begin
      Tmp := AList[I];
      J := I - 1;
      while (J >= 0) and (CompareStr(AList[J], Tmp) > 0) do
        begin
          AList[J + 1] := AList[J];
          Dec(J);
        end;
      AList[J + 1] := Tmp;
    end;
end;

procedure TMoldBench.Analyze(const ADataDir: string);
var
  PhotoDir, Mask, Prefix: string;
  Files: TStringList;
  SR: TSearchRec;
  FRC: Integer;
  I, B, Y0, Y1, Th, Step: Integer;
  Stat: TPhotoStat;
  Cnt, Dark: Integer;
  X, Y: Integer;
  Limit: Integer;
begin
  FCount := 0;
  { Photos sit beside the executable, told apart from the other demos' pictures
    by the executable's own name prefix. }
  PhotoDir := ADataDir;
  if not DirectoryExists(PhotoDir) then Exit;
  Prefix := DemoExeBase + '_photos_';
  Mask := IncludeTrailingPathDelimiter(PhotoDir) + Prefix + '*.jpg';
  Files := TStringList.Create;
  try
    FRC := FindFirst(Mask, faAnyFile, SR);
    if FRC = 0 then
      begin
        repeat
          if (SR.Attr and faDirectory) = 0 then
            Files.Add(IncludeTrailingPathDelimiter(PhotoDir) + SR.Name);
        until FindNext(SR) <> 0;
        FindClose(SR);
      end;
    // ordinal order, the same order TArray.Sort<string> produced in the source
    Files.CaseSensitive := True;
    SortOrdinal(Files);
    for I := 0 to Files.Count - 1 do
      begin
        if FCount >= MaxPhotos then Break;
        Stat := Default(TPhotoStat);
        Stat.Name := DemoBaseName(Files[I]);
        { The file name carries the executable prefix for the flat folder; what the
          deck matches against is the bare photo name. }
        { The source asked AnsiStartsText here.  On this FPC build that call
          goes through the Windows locale comparison and fails with OS error 6
          on the first photo, so the prefix test is an ordinal case-insensitive
          slice instead - identical for the ASCII names the bench writes. }
        if SameText(Copy(Stat.Name, 1, Length(Prefix)), Prefix) then
          Stat.Name := Copy(Stat.Name, Length(Prefix) + 1, MaxInt);
        Stat.Gray := LoadGray(Files[I]);
        if Stat.Gray.W <= 0 then Continue;
        Step := Stat.Gray.H div BandCount;
        if Step < 8 then Continue;
        Limit := Stat.Gray.H - 1;
        for B := 0 to BandCount - 1 do
          begin
            // the bench split each photo into five overlapping strips: 8 px of
            // slack on both sides keeps a mould front from falling between bands
            Y0 := Round(B * Step - Step * 0.08);
            if Y0 < 0 then Y0 := 0;
            Y1 := Round((B + 1) * Step + Step * 0.08);
            if Y1 > Limit then Y1 := Limit;
            Stat.Bands[B].Y0 := Y0;
            Stat.Bands[B].Y1 := Y1;

            Cnt := 0;
            Dark := 0;
            for Y := Y0 to Y1 do
              for X := 0 to Stat.Gray.W - 1 do
                begin
                  Inc(Cnt);
                  if GrayAt(Stat.Gray, X, Y) < LumFixed * 255 then Inc(Dark);
                end;
            // the bench stored the READABLE share of the band (clean grout reads
            // 1.000, heavy mould reads low); mould share is 1 - fill
            if Cnt > 0 then Stat.Bands[B].FillFixed := 1 - Dark / Cnt;

            Th := OtsuOf(Stat.Gray, Y0, Y1);
            Stat.Bands[B].ThOtsu := Th;
            Cnt := 0;
            Dark := 0;
            for Y := Y0 to Y1 do
              for X := 0 to Stat.Gray.W - 1 do
                begin
                  Inc(Cnt);
                  if GrayAt(Stat.Gray, X, Y) < Th then Inc(Dark);
                end;
            if Cnt > 0 then Stat.Bands[B].FillOtsu := 1 - Dark / Cnt;
          end;
        FPhotos[FCount] := Stat;
        Inc(FCount);
      end;
  finally
    Files.Free;
  end;
  { the source hard-codes rows.csv beside the exe; every file this port reads is
    named after the executable instead }
  LoadReference(DemoFile('rows', '.csv'));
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
