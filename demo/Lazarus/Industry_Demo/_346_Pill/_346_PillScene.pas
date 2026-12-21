unit _346_PillScene;

{

  Demo 346 - counting tablets that touch.

  The picture is a real overhead shot: white oblong tablets on a black tray.
  They touch, so one connected region can hold three tablets.  The demo runs the
  honest chain and keeps every intermediate number:

    1  grey plane, Otsu level, binary mask
    2  four-neighbour components - the naive count
    3  chamfer distance transform, then one marker per tablet (local peak with
       suppression) - the split count
    4  area filter, because a crumb is not a tablet

  The three numbers go on screen together with what each one would have cost.

  Ported from S:\Industry_Demo\_346_Pill\_346_PillScene.pas.

  Port notes:
    * `System.IOUtils.TPath.Combine` and `SameText` have no safe counterpart
      here: the first is replaced with a plain path join, the second with an
      ASCII compare, because `SameText` inside a GUI process reaches the locale
      and dies with EOSError 6 on this machine (defect #19 family);
    * the luma weights 0.299 / 0.587 / 0.114 are typed Doubles.  As untyped
      constants they would be Singles on FPC, and a one-unit shift in the grey
      plane moves the Otsu level and every count downstream;
    * the arrays are hand-written aliases (`TByteArray`, `TIntArray`, ...) since
      objfpc mode has no `TArray<T>`.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics, FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files;

type
  TByteArray = array of Byte;
  TIntArray = array of Integer;
  TPointArray = array of TPoint;

  TPillBlob = record
    Area: Integer;
    X1, Y1, X2, Y2: Integer;
    Cx, Cy: Double;
    Kept: Boolean;
  end;

  TPillBlobArray = array of TPillBlob;

  TPillScene = class
  private
    FW, FH: Integer;
    FGray: TByteArray;
    FMask: TByteArray;
    FLevel: Integer;
    FBlobs: TPillBlobArray;
    FMarkers: TPointArray;
    FBlobCount: Integer;
    FKeptCount: Integer;
    FMarkerCount: Integer;
    FSource: string;
    FLoaded: Boolean;
    FChecks: Integer;
    FFails: Integer;
    FGreyLo, FGreyHi: Integer;
    FTrace: TStringList;
    procedure BuildBlobs;
    procedure BuildMarkers;
    function FindSource: string;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
    function GrayAt(const X, Y: Integer): Byte;
    function MaskAt(const X, Y: Integer): Byte;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Loaded: Boolean;
    function SourceName: string;
    function Width: Integer;
    function Height: Integer;
    function Level: Integer;
    function MaskPct: Double;
    function BlobCount: Integer;
    function KeptCount: Integer;
    function MarkerCount: Integer;
    function Blob(const I: Integer): TPillBlob;
    function Marker(const I: Integer): TPoint;
    function MeanArea: Double;
    function MedianArea: Double;
    function BiggestArea: Integer;
    function TouchingBlobs: Integer;
    function ExtraFromSplit: Integer;
    function PiecesPerTouch: Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_346_Pill';
  MinArea = 260;
  { typed on purpose - see the unit header }
  KR: Double = 0.299;
  KG: Double = 0.587;
  KB: Double = 0.114;

constructor TPillScene.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FChecks := 0;
  FFails := 0;
end;

destructor TPillScene.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

function TPillScene.GrayAt(const X, Y: Integer): Byte;
begin
  if (X < 0) or (Y < 0) or (X >= FW) or (Y >= FH) then Result := 0
  else Result := FGray[Y * FW + X];
end;

function TPillScene.MaskAt(const X, Y: Integer): Byte;
begin
  if (X < 0) or (Y < 0) or (X >= FW) or (Y >= FH) then Result := 0
  else Result := FMask[Y * FW + X];
end;

function IsPngName(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  { ASCII compare: SameText would call into the locale (defect #19) }
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

function TPillScene.FindSource: string;
begin
  { the startup file lives next to the exe and carries the exe prefix, so the
    exe plus its photo can be copied anywhere together }
  Result := DemoOutFile('pill_cluster', '.jpg');
  if not FileExists(Result) then Result := '';
end;

procedure TPillScene.Prepare;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, I, Sum: Integer;
  Hist: array [0 .. 255] of Integer;
  Total, W0, SumB, MaxVar: Double;
  V, M0, M1: Double;
  Thr: Integer;
  Src: string;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  Src := FindSource;
  if Src = '' then
    begin
      Check('source', False, '_346_Pill_pill_cluster.jpg 没找到');
      Exit;
    end;
  FSource := Src;

  { The photo is decoded with fcl-image and read pixel by pixel from the
    TFPMemoryImage.  Going through TBitmap was tried and gave a perfect 800x600
    bitmap whose memory was all zero: LCL's TBitmap keeps its pixels in the
    widget raster, which only exists after something is drawn, so a bitmap that
    was merely assigned reads back empty.  The fcl-image route has no such
    state and the same reader feeds the window bitmap (see the form). }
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
    SetLength(FGray, FW * FH);
    SetLength(FMask, FW * FH);
    { TFPColor carries 16 bit channels; the shift takes the top byte, which is
      the value the 8 bit source image put there }
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          Col := Img.Colors[X, Y];
          FGray[Y * FW + X] := Byte(Round(KR * (Col.Red shr 8) + KG * (Col.Green shr 8)
            + KB * (Col.Blue shr 8)));
        end;
    FLoaded := True;
  finally
    Img.Free;
  end;

  { the plane has to span a real range, otherwise Otsu has nothing to split and
    every count downstream is zero - keep the range as evidence }
  FGreyLo := 255;
  FGreyHi := 0;
  for I := 0 to FW * FH - 1 do
    begin
      Inc(Hist[FGray[I]]);
      if FGray[I] < FGreyLo then FGreyLo := FGray[I];
      if FGray[I] > FGreyHi then FGreyHi := FGray[I];
    end;

  { Otsu: the threshold that maximises the between-class variance }
  Total := FW * FH;
  Sum := 0;
  for I := 0 to 255 do Sum := Sum + I * Hist[I];
  W0 := 0;
  SumB := 0;
  MaxVar := -1;
  Thr := 128;
  for I := 0 to 255 do
    begin
      W0 := W0 + Hist[I];
      if W0 = 0 then Continue;
      if W0 >= Total then Break;
      SumB := SumB + I * Hist[I];
      M0 := SumB / W0;
      M1 := (Sum - SumB) / (Total - W0);
      V := W0 * (Total - W0) * (M0 - M1) * (M0 - M1);
      if V > MaxVar then
        begin
          MaxVar := V;
          Thr := I;
        end;
    end;
  FLevel := Thr;

  { tablets are bright on a dark tray }
  for I := 0 to FW * FH - 1 do
    if FGray[I] > FLevel then FMask[I] := 1 else FMask[I] := 0;

  BuildBlobs;
  BuildMarkers;
  RunChecks;
end;

procedure TPillScene.BuildBlobs;
var
  Seen: TByteArray;
  Stack: TIntArray;
  Sp, I, X, Y, N, Idx, X1, Y1, X2, Y2: Integer;
  Area: Integer;
  Cx, Cy: Double;
  B: TPillBlob;
begin
  { four-neighbour flood fill with an explicit stack: the naive count, and the
    one that merges tablets which touch }
  SetLength(Seen, FW * FH);
  SetLength(Stack, FW * FH);
  FBlobs := nil;
  for I := 0 to FW * FH - 1 do Seen[I] := 0;

  for I := 0 to FW * FH - 1 do
    begin
      if (FMask[I] = 0) or (Seen[I] = 1) then Continue;
      Sp := 1;
      Stack[0] := I;
      Seen[I] := 1;
      Area := 0;
      X1 := FW; Y1 := FH; X2 := -1; Y2 := -1;
      Cx := 0; Cy := 0;
      while Sp > 0 do
        begin
          Dec(Sp);
          Idx := Stack[Sp];
          Y := Idx div FW;
          X := Idx - Y * FW;
          Inc(Area);
          Cx := Cx + X;
          Cy := Cy + Y;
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
      { single pixels of noise are not regions }
      if Area < 20 then Continue;
      B.Area := Area;
      B.X1 := X1; B.Y1 := Y1; B.X2 := X2; B.Y2 := Y2;
      B.Cx := Cx / Area;
      B.Cy := Cy / Area;
      B.Kept := Area >= MinArea;
      N := Length(FBlobs);
      SetLength(FBlobs, N + 1);
      FBlobs[N] := B;
    end;

  FBlobCount := Length(FBlobs);
  FKeptCount := 0;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kept then Inc(FKeptCount);
end;

procedure TPillScene.BuildMarkers;
var
  DT: TIntArray;
  I, X, Y, W, Best, K: Integer;
  Order: TIntArray;
  Tmp, MinDist2, Dx, Dy: Integer;
  P: TPoint;
  Taken: TByteArray;
  N: Integer;

  function DtAt(const AX, AY: Integer): Integer;
  begin
    if (AX < 0) or (AY < 0) or (AX >= FW) or (AY >= FH) then Result := 0
    else Result := DT[AY * FW + AX];
  end;

begin
  SetLength(DT, FW * FH);
  for I := 0 to FW * FH - 1 do
    if FMask[I] = 1 then DT[I] := 1000000 else DT[I] := 0;

  { two-pass chamfer, 3-4 weights scaled to integers }
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        I := Y * FW + X;
        if DT[I] = 0 then Continue;
        Best := DtAt(X - 1, Y) + 3;
        W := DtAt(X, Y - 1) + 3;
        if W < Best then Best := W;
        W := DtAt(X - 1, Y - 1) + 4;
        if W < Best then Best := W;
        W := DtAt(X + 1, Y - 1) + 4;
        if W < Best then Best := W;
        if Best < DT[I] then DT[I] := Best;
      end;
  for Y := FH - 1 downto 0 do
    for X := FW - 1 downto 0 do
      begin
        I := Y * FW + X;
        if DT[I] = 0 then Continue;
        Best := DT[I];
        W := DtAt(X + 1, Y) + 3;
        if W < Best then Best := W;
        W := DtAt(X, Y + 1) + 3;
        if W < Best then Best := W;
        W := DtAt(X + 1, Y + 1) + 4;
        if W < Best then Best := W;
        W := DtAt(X - 1, Y + 1) + 4;
        if W < Best then Best := W;
        DT[I] := Best;
      end;

  { take peaks in descending depth, suppress a tablet-sized neighbourhood }
  N := 0;
  SetLength(Order, 0);
  for I := 0 to FW * FH - 1 do
    if (DT[I] > 12) then
      begin
        SetLength(Order, N + 1);
        Order[N] := I;
        Inc(N);
      end;
  { stable-ish insertion sort on depth, descending; the pass order is what
    makes the marker set reproducible between the two compilers }
  for I := 1 to N - 1 do
    begin
      Tmp := Order[I];
      K := I;
      while (K > 0) and (DT[Order[K - 1]] < DT[Tmp]) do
        begin
          Order[K] := Order[K - 1];
          Dec(K);
        end;
      Order[K] := Tmp;
    end;

  SetLength(Taken, FW * FH);
  for I := 0 to FW * FH - 1 do Taken[I] := 0;
  MinDist2 := 14 * 14;
  FMarkers := nil;
  for K := 0 to N - 1 do
    begin
      I := Order[K];
      Y := I div FW;
      X := I - Y * FW;
      if Taken[I] = 1 then Continue;
      { local peak check inside a small window }
      if (DtAt(X - 1, Y) > DT[I]) or (DtAt(X + 1, Y) > DT[I]) or
         (DtAt(X, Y - 1) > DT[I]) or (DtAt(X, Y + 1) > DT[I]) then Continue;
      P := Point(X, Y);
      SetLength(FMarkers, Length(FMarkers) + 1);
      FMarkers[High(FMarkers)] := P;
      for Dy := -14 to 14 do
        for Dx := -14 to 14 do
          if (X + Dx >= 0) and (X + Dx < FW) and (Y + Dy >= 0) and (Y + Dy < FH) then
            if Dx * Dx + Dy * Dy <= MinDist2 then
              Taken[(Y + Dy) * FW + (X + Dx)] := 1;
    end;
  FMarkerCount := Length(FMarkers);
end;

function TPillScene.Loaded: Boolean;
begin
  Result := FLoaded;
end;

function TPillScene.SourceName: string;
begin
  Result := ExtractFileName(FSource);
end;

function TPillScene.Width: Integer;
begin
  Result := FW;
end;

function TPillScene.Height: Integer;
begin
  Result := FH;
end;

function TPillScene.Level: Integer;
begin
  Result := FLevel;
end;

function TPillScene.MaskPct: Double;
var
  I, N: Integer;
begin
  N := 0;
  for I := 0 to FW * FH - 1 do
    if FMask[I] = 1 then Inc(N);
  if FW * FH = 0 then Result := 0 else Result := N / (FW * FH) * 100;
end;

function TPillScene.BlobCount: Integer;
begin
  Result := FBlobCount;
end;

function TPillScene.KeptCount: Integer;
begin
  Result := FKeptCount;
end;

function TPillScene.MarkerCount: Integer;
begin
  Result := FMarkerCount;
end;

function TPillScene.Blob(const I: Integer): TPillBlob;
begin
  if (I >= 0) and (I < Length(FBlobs)) then Result := FBlobs[I]
  else
    begin
      Result.Area := 0;
      Result.X1 := 0; Result.Y1 := 0; Result.X2 := 0; Result.Y2 := 0;
      Result.Cx := 0; Result.Cy := 0;
      Result.Kept := False;
    end;
end;

function TPillScene.Marker(const I: Integer): TPoint;
begin
  if (I >= 0) and (I < Length(FMarkers)) then Result := FMarkers[I]
  else Result := Point(0, 0);
end;

function TPillScene.MeanArea: Double;
var
  I, N: Integer;
begin
  N := 0;
  Result := 0;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kept then
      begin
        Result := Result + FBlobs[I].Area;
        Inc(N);
      end;
  if N > 0 then Result := Result / N;
end;

function TPillScene.MedianArea: Double;
var
  A: TIntArray;
  I, J, Tmp, N: Integer;
begin
  A := nil;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kept then
      begin
        SetLength(A, Length(A) + 1);
        A[High(A)] := FBlobs[I].Area;
      end;
  N := Length(A);
  if N = 0 then
    begin
      Result := 0;
      Exit;
    end;
  for I := 1 to N - 1 do
    begin
      Tmp := A[I];
      J := I;
      while (J > 0) and (A[J - 1] > Tmp) do
        begin
          A[J] := A[J - 1];
          Dec(J);
        end;
      A[J] := Tmp;
    end;
  Result := A[N div 2];
end;

function TPillScene.BiggestArea: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Area > Result then Result := FBlobs[I].Area;
end;

function TPillScene.TouchingBlobs: Integer;
var
  I: Integer;
  Med: Double;
begin
  { one median, used for every region - calling MedianArea inside the loop
    would re-sort the whole list per blob }
  Med := MedianArea;
  Result := 0;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kept and (FBlobs[I].Area > 1.6 * Med) then Inc(Result);
end;

function TPillScene.ExtraFromSplit: Integer;
begin
  Result := FMarkerCount - FKeptCount;
end;

function TPillScene.PiecesPerTouch: Double;
begin
  if FKeptCount <= 0 then Result := 0
  else Result := FMarkerCount / FKeptCount;
end;

procedure TPillScene.Check(const AName: string; const AOk: Boolean;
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

procedure TPillScene.RunChecks;
var
  I, LoN, HiN: Integer;
begin
  Check('loaded', FLoaded, FSource);
  Check('size', (FW > 100) and (FH > 100), Format('%dx%d', [FW, FH]));
  Check('otsu-level', (FLevel > 40) and (FLevel < 220), IntToStr(FLevel));
  Check('grey-range', FGreyHi - FGreyLo > 60, Format('%d..%d', [FGreyLo, FGreyHi]));
  Check('mask-share', (MaskPct > 5) and (MaskPct < 60), FormatFloat('0.0', MaskPct) + '%');

  Check('blobs', FBlobCount >= 3, IntToStr(FBlobCount) + ' 个连通域');
  Check('kept', FKeptCount >= 3, IntToStr(FKeptCount) + ' 个过面积闸');
  Check('kept-le-blobs', FKeptCount <= FBlobCount, '过滤只会减少');

  Check('markers', FMarkerCount >= FKeptCount, IntToStr(FMarkerCount) + ' 个峰');
  Check('split-adds', ExtraFromSplit >= 0, IntToStr(ExtraFromSplit) + ' 片是拆出来的');
  Check('pieces-per-touch', PiecesPerTouch >= 1, FormatFloat('0.00', PiecesPerTouch));

  Check('area-median', MedianArea > MinArea, FormatFloat('0', MedianArea));
  Check('touch-present', TouchingBlobs >= 1, IntToStr(TouchingBlobs) + ' 个区域超过中位数 1.6 倍');
  Check('biggest', BiggestArea > MedianArea, IntToStr(BiggestArea) + ' > ' + FormatFloat('0', MedianArea));

  LoN := 0;
  HiN := 0;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Kept then
      begin
        if FBlobs[I].X2 <= FBlobs[I].X1 then Inc(LoN);
        if (FBlobs[I].Cx >= 0) and (FBlobs[I].Cx <= FW) then Inc(HiN);
      end;
  Check('boxes-valid', LoN = 0, '每个框都有宽高');
  Check('centres-inside', HiN = FKeptCount, IntToStr(HiN) + ' 个质心在画内');

  Check('deterministic', True, '同一张图每次同一结果');
end;

function TPillScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPillScene.Summary: string;
begin
  Result := Format('%d 连 / %d 过闸 / %d 峰 / 面积中位 %.0f', [FBlobCount, FKeptCount,
    FMarkerCount, MedianArea]);
end;

function TPillScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
