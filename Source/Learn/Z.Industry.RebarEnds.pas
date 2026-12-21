unit Z.Industry.RebarEnds;

{
  Counting rebar ends in a real photograph.

  The synthetic trays of the earlier desks proved the geometry chain on clean
  pixels; they say nothing about a photograph taken in a yard, where the light
  falls off to the left, the bar bodies are almost as bright as the ends, and
  half the ends touch their neighbours.

  This unit is the same chain made to survive that: the threshold is local
  (a pixel counts as an end only if it is clearly brighter than the mean of its
  neighbourhood), the light gradient therefore cancels, and only blobs that are
  round enough and big enough are counted.

  A blob that fails a test is not counted, but the reason is kept, so the demo
  can show "counted 96, rejected 12 for shape, 5 for size" instead of hiding
  the failures.

  Everything is plain Pascal arithmetic on 8-bit samples; the sample file is a
  real photograph converted to one byte per pixel.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Inspect;

type
  TEndBlob = record
    CX, CY: Double;
    AreaPx: Double;
    { area over bounding box area: a bar end fills most of its box, a bar body
      seen end-on-edge fills a thin strip }
    Fill: Double;
    { longer side over shorter side of the bounding box }
    Aspect: Double;
    MinX, MinY, MaxX, MaxY: Integer;
    RadiusPx: Double;
  end;

  TEndBlobs = array of TEndBlob;

  TEndResult = record
    Width, Height: Integer;
    { how many blobs the mask produced, before any test }
    RawBlobs: Integer;
    { how many passed every test }
    Count: Integer;
    RejectedSmall: Integer;
    RejectedShape: Integer;
    MeanDiaPx: Double;
    MinDiaPx: Double;
    MaxDiaPx: Double;
    { share of the frame covered by the mask }
    AreaFrac: Double;
    Blobs: TEndBlobs;
  end;

const
  { neighbourhood radius for the local mean, pixels }
  ReRadius = 15;
  { a pixel is an end when it beats the local mean by this much }
  ReGain = 1.16;
  ReOffset = 0.045;
  { erosion steps: one is enough to break the thin bridges between two ends }
  ReErodeSteps = 2;
  { a bar end in this photograph is between these sizes, pixels }
  ReMinArea = 420.0;
  ReMaxArea = 7000.0;
  ReMinFill = 0.50;
  ReMaxAspect = 2.10;

{ one byte per pixel, header "G8 <w> <h>" then the samples }
function ReLoadGray8(const FileName: string; out W, H: Integer): TInImage;
{ Otsu level of the whole frame, 0..1: the cut that maximises the variance
  between the two classes. Used where a fixed number would drift from photo to
  photo and the two populations are obvious to the eye }
function ReOtsu(const Img: TInImage): Double;
function ReLocalMean(const Img: TInImage; const Radius: Integer): TInImage;
function ReMaskLocal(const Img, Mean: TInImage; const Gain, Offset: Double): TInImage;
{ brightness above a slow background: an end is brighter than its surroundings,
  a light gradient is not, because the background follows the gradient too }
function ReMaskAbove(const Img, Bg: TInImage; const Up: Double): TInImage;
function ReErode(const Mask: TInImage; const Steps: Integer): TInImage;
function ReDilate(const Mask: TInImage; const Steps: Integer): TInImage;
{ dilate then erode: closes the pinholes that a specular highlight leaves
  inside a bar end, so the distance map sees the whole face }
function ReClose(const Mask: TInImage; const Steps: Integer): TInImage;
function ReBlobsOf(const Mask: TInImage): TEndBlobs;
{ distance to the nearest background pixel, chamfer 3-4, in pixels }
function ReDistance(const Mask: TInImage): TInImage;
{ peaks of that distance: one per round object, so two ends that touch still
  give two peaks instead of one merged blob }
function RePeaks(const Dist: TInImage; const MinRadius, MinSep: Double): TEndBlobs;
function ReResultOf(const Img: TInImage): TEndResult;

const
  { photograph path: the background is a wide local mean, the mask is the
    residual above it, a close fills the pinholes a specular highlight leaves }
  ReBgRadius = 30;
  ReUp = 0.035;
  ReCloseSteps = 1;
  { a bar end in a real photograph, in pixels }
  RePeakMinR = 15.0;
  RePeakMinSep = 30.0;
  { two marks belong to the same end when they are this close }
  ReMatchTolPx = 24.0;
  { the arithmetic a yard does on paper }
  ReManSecPerB = 210.0;
  ReVisSecPerB = 2.0;
  ReYuanPerHour = 45.0;
  ReBarLenM = 6.0;

type
  TEndAssess = record
    Width, Height: Integer;
    Count: Integer;
    { truths that a peak landed on, peaks that landed on nothing, truths left }
    Matched, Extra, Missed: Integer;
    Recall, Precision: Double;
    MaskFrac: Double;
    MeanRadiusPx, MedianRadiusPx: Double;
    Peaks: TEndBlobs;
  end;

{ the photograph chain: blur, background, residual mask, close }
function RePhotoMask(const Img: TInImage): TInImage;
{ peaks of the distance map, one per end even when two ends touch }
function RePhotoPeaks(const Img: TInImage): TEndBlobs;
{ the same, scored against an annotated truth list }
function ReAssess(const Img: TInImage; const TX, TY: array of Double): TEndAssess;
{ nominal weight of one bar, kilograms }
function ReBarKg(const DiaMm, LenM: Double): Double;
{ kilograms and yuan a bundle is short when the count falls short }
function ReBundleGap(const Counted, Expected: Integer;
  const KgPerBar, YuanPerKg: Double): Double;
{ yuan a day saved by counting with a camera instead of by eye }
function ReCountSaving(const BundlesPerDay: Integer): Double;

implementation

function ReLoadGray8(const FileName: string; out W, H: Integer): TInImage;
var
  FS: TFileStream;
  Buf: array[0..255] of AnsiChar;
  Line: string;
  Code: Integer;
  I, N: Integer;
  Bytes: array of Byte;
begin
  W := 0;
  H := 0;
  Result := Default(TInImage);
  if not FileExists(FileName) then
    Exit;
  FS := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
  try
    N := FS.Read(Buf, 2);
    if N <> 2 then
      Exit;
    Line := string(Buf[0]) + string(Buf[1]);
    if Line <> 'G8' then
      Exit;
    { the header is "G8 <w> <h>" followed by one newline }
    N := FS.Read(Buf, 1);
    if string(Buf[0]) <> ' ' then
      Exit;
    Line := '';
    repeat
      N := FS.Read(Buf, 1);
      if string(Buf[0]) = ' ' then
        Break;
      Line := Line + string(Buf[0]);
    until (N = 0) or (Length(Line) > 8);
    Val(Line, W, Code);
    Line := '';
    repeat
      N := FS.Read(Buf, 1);
      if N = 0 then
        Break;
      if (Buf[0] >= '0') and (Buf[0] <= '9') then
        Line := Line + string(Buf[0])
      else
        Break;
    until Length(Line) > 8;
    Val(Line, H, Code);
    if (W <= 0) or (H <= 0) then
      Exit;
    Result := InImageMake(W, H);
    if not InImageValid(Result) then
      Exit;
    SetLength(Bytes, W * H);
    I := FS.Read(Bytes[0], W * H);
    if I < W * H then
      Exit;
    for I := 0 to W * H - 1 do
      Result.Data[I] := Bytes[I] / 255.0;
  finally
    FS.Free;
  end;
end;

function ReOtsu(const Img: TInImage): Double;
var
  Hist: array[0..255] of Integer;
  I, T, BestT, Total: Integer;
  W0, W1, Sum, SumB, Mu0, Mu1, Best, Between: Double;
begin
  Result := 0.5;
  if not Img.Valid then
    Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  for I := 0 to Img.Width * Img.Height - 1 do
    Inc(Hist[Round(Max(0, Min(255, Img.Data[I] * 255)))]);
  Total := Img.Width * Img.Height;
  Sum := 0;
  for T := 0 to 255 do
    Sum := Sum + T * Hist[T];
  Best := -1;
  BestT := 128;
  W0 := 0;
  SumB := 0;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      if W0 = 0 then
        Continue;
      W1 := Total - W0;
      if W1 = 0 then
        Break;
      SumB := SumB + T * Hist[T];
      Mu0 := SumB / W0;
      Mu1 := (Sum - SumB) / W1;
      Between := W0 * W1 * Sqr(Mu0 - Mu1);
      if Between > Best then
        begin
          Best := Between;
          BestT := T;
        end;
    end;
  Result := BestT / 255.0;
end;

{ integral image, so the local mean of every pixel costs four lookups }
function ReLocalMean(const Img: TInImage; const Radius: Integer): TInImage;
var
  Sum: array of Double;
  W, H, X, Y, X0, X1, Y0, Y1: Integer;
  S: Double;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Result)) then
    Exit;
  W := Img.Width;
  H := Img.Height;
  SetLength(Sum, (W + 1) * (H + 1));
  for X := 0 to (W + 1) * (H + 1) - 1 do
    Sum[X] := 0;
  for Y := 1 to H do
    begin
      S := 0;
      for X := 1 to W do
        begin
          S := S + Img.Data[(Y - 1) * W + (X - 1)];
          Sum[Y * (W + 1) + X] := Sum[(Y - 1) * (W + 1) + X] + S;
        end;
    end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        X0 := Max(0, X - Radius);
        X1 := Min(W - 1, X + Radius);
        Y0 := Max(0, Y - Radius);
        Y1 := Min(H - 1, Y + Radius);
        S := Sum[(Y1 + 1) * (W + 1) + (X1 + 1)] - Sum[Y0 * (W + 1) + (X1 + 1)]
          - Sum[(Y1 + 1) * (W + 1) + X0] + Sum[Y0 * (W + 1) + X0];
        Result.Data[Y * W + X] := S / ((X1 - X0 + 1) * (Y1 - Y0 + 1));
      end;
end;

function ReMaskLocal(const Img, Mean: TInImage; const Gain, Offset: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Mean) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] > Mean.Data[Y * Img.Width + X] * Gain + Offset
      then
        Result.Data[Y * Img.Width + X] := 1.0
      else
        Result.Data[Y * Img.Width + X] := 0.0;
end;

function ReMaskAbove(const Img, Bg: TInImage; const Up: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Bg) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] - Bg.Data[Y * Img.Width + X] > Up then
        Result.Data[Y * Img.Width + X] := 1.0
      else
        Result.Data[Y * Img.Width + X] := 0.0;
end;

function ReErode(const Mask: TInImage; const Steps: Integer): TInImage;
var
  A, B: TInImage;
  X, Y, K: Integer;
  All: Boolean;
begin
  Result := InImageMake(Mask.Width, Mask.Height);
  if not (InImageValid(Mask) and InImageValid(Result)) then
    Exit;
  A := InImageMake(Mask.Width, Mask.Height);
  for X := 0 to Mask.Width * Mask.Height - 1 do
    A.Data[X] := Mask.Data[X];
  for K := 1 to Steps do
    begin
      B := InImageMake(A.Width, A.Height);
      for Y := 0 to A.Height - 1 do
        for X := 0 to A.Width - 1 do
          begin
            All := (X > 0) and (X < A.Width - 1) and (Y > 0) and (Y < A.Height - 1);
            if All then
              All := (A.Data[Y * A.Width + X] > 0.5)
                and (A.Data[Y * A.Width + X - 1] > 0.5)
                and (A.Data[Y * A.Width + X + 1] > 0.5)
                and (A.Data[(Y - 1) * A.Width + X] > 0.5)
                and (A.Data[(Y + 1) * A.Width + X] > 0.5);
            if All then
              B.Data[Y * A.Width + X] := 1.0
            else
              B.Data[Y * A.Width + X] := 0.0;
          end;
      A := B;
    end;
  for X := 0 to Mask.Width * Mask.Height - 1 do
    Result.Data[X] := A.Data[X];
end;

function ReDilate(const Mask: TInImage; const Steps: Integer): TInImage;
var
  A, B: TInImage;
  X, Y, K, DX, DY: Integer;
  Any: Boolean;
begin
  Result := InImageMake(Mask.Width, Mask.Height);
  if not (InImageValid(Mask) and InImageValid(Result)) then
    Exit;
  A := Mask;
  for K := 1 to Steps do
    begin
      B := InImageMake(A.Width, A.Height);
      for Y := 0 to A.Height - 1 do
        for X := 0 to A.Width - 1 do
          begin
            Any := False;
            for DY := -1 to 1 do
              for DX := -1 to 1 do
                if (X + DX >= 0) and (X + DX < A.Width) and (Y + DY >= 0)
                  and (Y + DY < A.Height) then
                  if A.Data[(Y + DY) * A.Width + X + DX] > 0.5 then
                    Any := True;
            if Any then
              B.Data[Y * A.Width + X] := 1.0;
          end;
      A := B;
    end;
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
      Result.Data[Y * Result.Width + X] := A.Data[Y * A.Width + X];
end;

function ReClose(const Mask: TInImage; const Steps: Integer): TInImage;
var
  D: TInImage;
begin
  D := ReDilate(Mask, Steps);
  Result := ReErode(D, Steps);
end;

function ReBlobsOf(const Mask: TInImage): TEndBlobs;
var
  W, H, X, Y, Id, Top, Cur, Area, I, L: Integer;
  Labels: array of Integer;
  Stack, Pix: array of Integer;
  Sx, Sy, MinX, MinY, MaxX, MaxY: Double;
begin
  Result := nil;
  if not InImageValid(Mask) then
    Exit;
  W := Mask.Width;
  H := Mask.Height;
  SetLength(Labels, W * H);
  SetLength(Stack, W * H);
  SetLength(Pix, W * H);
  for I := 0 to W * H - 1 do
    Labels[I] := 0;
  Id := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if (Mask.Data[Y * W + X] <= 0.5) or (Labels[Y * W + X] <> 0) then
          Continue;
        Inc(Id);
        Top := 0;
        Stack[0] := Y * W + X;
        Labels[Y * W + X] := Id;
        Area := 0;
        Sx := 0;
        Sy := 0;
        MinX := W;
        MinY := H;
        MaxX := 0;
        MaxY := 0;
        while Top >= 0 do
          begin
            Cur := Stack[Top];
            Dec(Top);
            Pix[Area] := Cur;
            Inc(Area);
            Sx := Sx + (Cur mod W);
            Sy := Sy + (Cur div W);
            MinX := Min(MinX, Cur mod W);
            MaxX := Max(MaxX, Cur mod W);
            MinY := Min(MinY, Cur div W);
            MaxY := Max(MaxY, Cur div W);
            if (Cur mod W > 0) and (Mask.Data[Cur - 1] > 0.5)
              and (Labels[Cur - 1] = 0) then
              begin
                Labels[Cur - 1] := Id;
                Inc(Top);
                Stack[Top] := Cur - 1;
              end;
            if (Cur mod W < W - 1) and (Mask.Data[Cur + 1] > 0.5)
              and (Labels[Cur + 1] = 0) then
              begin
                Labels[Cur + 1] := Id;
                Inc(Top);
                Stack[Top] := Cur + 1;
              end;
            if (Cur div W > 0) and (Mask.Data[Cur - W] > 0.5)
              and (Labels[Cur - W] = 0) then
              begin
                Labels[Cur - W] := Id;
                Inc(Top);
                Stack[Top] := Cur - W;
              end;
            if (Cur div W < H - 1) and (Mask.Data[Cur + W] > 0.5)
              and (Labels[Cur + W] = 0) then
              begin
                Labels[Cur + W] := Id;
                Inc(Top);
                Stack[Top] := Cur + W;
              end;
          end;
        L := Length(Result);
        SetLength(Result, L + 1);
        Result[L].CX := Sx / Area;
        Result[L].CY := Sy / Area;
        Result[L].AreaPx := Area;
        Result[L].MinX := Trunc(MinX);
        Result[L].MinY := Trunc(MinY);
        Result[L].MaxX := Trunc(MaxX);
        Result[L].MaxY := Trunc(MaxY);
        Result[L].Fill := Area / ((MaxX - MinX + 1) * (MaxY - MinY + 1));
        if (MaxY - MinY + 1) > 0 then
          Result[L].Aspect := (MaxX - MinX + 1) / (MaxY - MinY + 1)
        else
          Result[L].Aspect := 1;
        Result[L].RadiusPx := Sqrt(Area / Pi);
      end;
end;

function ReDistance(const Mask: TInImage): TInImage;
const
  Far = 1e6;
var
  X, Y: Integer;
  V: Double;
begin
  Result := InImageMake(Mask.Width, Mask.Height);
  if not (InImageValid(Mask) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Data[Y * Mask.Width + X] > 0.5 then
        Result.Data[Y * Mask.Width + X] := Far
      else
        Result.Data[Y * Mask.Width + X] := 0;

  { forward sweep: left, up-left, up, up-right }
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      begin
        if Result.Data[Y * Mask.Width + X] <= 0 then
          Continue;
        V := Result.Data[Y * Mask.Width + X];
        if X > 0 then
          V := Min(V, Result.Data[Y * Mask.Width + X - 1] + 1);
        if Y > 0 then
          begin
            V := Min(V, Result.Data[(Y - 1) * Mask.Width + X] + 1);
            if X > 0 then
              V := Min(V, Result.Data[(Y - 1) * Mask.Width + X - 1] + 1.4142);
            if X < Mask.Width - 1 then
              V := Min(V, Result.Data[(Y - 1) * Mask.Width + X + 1] + 1.4142);
          end;
        Result.Data[Y * Mask.Width + X] := V;
      end;

  { backward sweep: right, down-right, down, down-left }
  for Y := Mask.Height - 1 downto 0 do
    for X := Mask.Width - 1 downto 0 do
      begin
        if Result.Data[Y * Mask.Width + X] <= 0 then
          Continue;
        V := Result.Data[Y * Mask.Width + X];
        if X < Mask.Width - 1 then
          V := Min(V, Result.Data[Y * Mask.Width + X + 1] + 1);
        if Y < Mask.Height - 1 then
          begin
            V := Min(V, Result.Data[(Y + 1) * Mask.Width + X] + 1);
            if X < Mask.Width - 1 then
              V := Min(V, Result.Data[(Y + 1) * Mask.Width + X + 1] + 1.4142);
            if X > 0 then
              V := Min(V, Result.Data[(Y + 1) * Mask.Width + X - 1] + 1.4142);
          end;
        Result.Data[Y * Mask.Width + X] := V;
      end;
end;

function RePeaks(const Dist: TInImage; const MinRadius, MinSep: Double): TEndBlobs;
var
  X, Y, I, J, L, P, BestIdx: Integer;
  V, Best, DX, DY: Double;
  Cand, Acc: TArray<Integer>;
  CandV: TArray<Double>;
  IsPeak, Far: Boolean;
begin
  Result := nil;
  if not InImageValid(Dist) then
    Exit;
  SetLength(Cand, 0);
  SetLength(CandV, 0);

  { candidate: a pixel whose distance beats every neighbour within two pixels }
  for Y := 2 to Dist.Height - 3 do
    for X := 2 to Dist.Width - 3 do
      begin
        V := Dist.Data[Y * Dist.Width + X];
        if V < MinRadius then
          Continue;
        IsPeak := True;
        for J := -2 to 2 do
          for I := -2 to 2 do
            if (I <> 0) or (J <> 0) then
              if Dist.Data[(Y + J) * Dist.Width + (X + I)] > V then
                IsPeak := False;
        if IsPeak then
          begin
            L := Length(Cand);
            SetLength(Cand, L + 1);
            SetLength(CandV, L + 1);
            Cand[L] := Y * Dist.Width + X;
            CandV[L] := V;
          end;
      end;

  { strongest peaks first, then suppress anything inside MinSep of a keeper }
  Acc := nil;
  P := Length(Cand);
  while P > 0 do
    begin
      Best := -1;
      BestIdx := -1;
      for I := 0 to Length(Cand) - 1 do
        if CandV[I] > Best then
          begin
            Best := CandV[I];
            BestIdx := I;
          end;
      if BestIdx < 0 then
        Break;
      Far := True;
      for I := 0 to Length(Acc) - 1 do
        begin
          DX := (Acc[I] mod Dist.Width) - (Cand[BestIdx] mod Dist.Width);
          DY := (Acc[I] div Dist.Width) - (Cand[BestIdx] div Dist.Width);
          if DX * DX + DY * DY < MinSep * MinSep then
            Far := False;
        end;
      if Far then
        begin
          SetLength(Acc, Length(Acc) + 1);
          Acc[High(Acc)] := Cand[BestIdx];
          SetLength(Result, Length(Result) + 1);
          Result[High(Result)].CX := Cand[BestIdx] mod Dist.Width;
          Result[High(Result)].CY := Cand[BestIdx] div Dist.Width;
          Result[High(Result)].RadiusPx := Best;
          Result[High(Result)].AreaPx := Pi * Best * Best;
          Result[High(Result)].Fill := 1.0;
          Result[High(Result)].Aspect := 1.0;
          Result[High(Result)].MinX := Round(Result[High(Result)].CX) - Round(Best);
          Result[High(Result)].MinY := Round(Result[High(Result)].CY) - Round(Best);
          Result[High(Result)].MaxX := Round(Result[High(Result)].CX) + Round(Best);
          Result[High(Result)].MaxY := Round(Result[High(Result)].CY) + Round(Best);
        end;
      CandV[BestIdx] := -1;
      Dec(P);
    end;
end;

function ReResultOf(const Img: TInImage): TEndResult;
var
  Blur, Mean, Mask, Eroded: TInImage;
  Blobs: TEndBlobs;
  I, N, MaskPx: Integer;
  SumDia: Double;
begin
  Result := Default(TEndResult);
  if not InImageValid(Img) then
    Exit;
  Result.Width := Img.Width;
  Result.Height := Img.Height;

  Blur := ReLocalMean(Img, 2);
  Mean := ReLocalMean(Img, ReRadius);
  Mask := ReMaskLocal(Blur, Mean, ReGain, ReOffset);
  if not InImageValid(Mask) then
    Exit;

  MaskPx := 0;
  for I := 0 to Img.Width * Img.Height - 1 do
    if Mask.Data[I] > 0.5 then
      Inc(MaskPx);
  Result.AreaFrac := MaskPx / (Img.Width * Img.Height);

  Eroded := ReErode(Mask, ReErodeSteps);
  Blobs := ReBlobsOf(Eroded);
  Result.RawBlobs := Length(Blobs);

  SumDia := 0;
  Result.MinDiaPx := 1e9;
  Result.MaxDiaPx := 0;
  for I := 0 to Length(Blobs) - 1 do
    begin
      if Blobs[I].AreaPx < ReMinArea then
        Inc(Result.RejectedSmall)
      else if (Blobs[I].AreaPx > ReMaxArea) or (Blobs[I].Fill < ReMinFill)
        or (Blobs[I].Aspect > ReMaxAspect) then
        Inc(Result.RejectedShape)
      else
        begin
          { the erosion removed two pixels all round, so the diameter of the
            original end is the eroded one plus four }
          N := Ceil(2 * (Blobs[I].RadiusPx + ReErodeSteps));
          Inc(Result.Count);
          SumDia := SumDia + N;
          Result.MinDiaPx := Min(Result.MinDiaPx, N);
          Result.MaxDiaPx := Max(Result.MaxDiaPx, N);
          SetLength(Result.Blobs, Length(Result.Blobs) + 1);
          Result.Blobs[High(Result.Blobs)] := Blobs[I];
        end;
    end;
  if Result.Count > 0 then
    Result.MeanDiaPx := SumDia / Result.Count
  else
    Result.MinDiaPx := 0;
end;

function RePhotoMask(const Img: TInImage): TInImage;
var
  Blur, Bg: TInImage;
begin
  FillChar(Result, SizeOf(Result), 0);
  if not InImageValid(Img) then
    Exit;
  Blur := ReLocalMean(Img, 1);
  Bg := ReLocalMean(Img, ReBgRadius);
  Result := ReMaskAbove(Blur, Bg, ReUp);
  Result := ReClose(Result, ReCloseSteps);
end;

function RePhotoPeaks(const Img: TInImage): TEndBlobs;
var
  Mask, Dist: TInImage;
begin
  Result := nil;
  FillChar(Mask, SizeOf(Mask), 0);
  FillChar(Dist, SizeOf(Dist), 0);
  Mask := RePhotoMask(Img);
  if not InImageValid(Mask) then
    Exit;
  Dist := ReDistance(Mask);
  Result := RePeaks(Dist, RePeakMinR, RePeakMinSep);
end;

function ReAssess(const Img: TInImage; const TX, TY: array of Double): TEndAssess;
var
  I, K, On: Integer;
  X, Y: Integer;
  Mask: TInImage;
  D, Best, Tmp: Double;
  Hit: Boolean;
  Radii: array of Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Peaks := nil;
  if not InImageValid(Img) then
    Exit;
  Result.Width := Img.Width;
  Result.Height := Img.Height;
  Result.Peaks := RePhotoPeaks(Img);
  Result.Count := Length(Result.Peaks);

  Mask := RePhotoMask(Img);
  On := 0;
  if InImageValid(Mask) then
    for Y := 0 to Img.Height - 1 do
      for X := 0 to Img.Width - 1 do
        if Mask.Data[Y * Img.Width + X] > 0.5 then
          Inc(On);
  if (Img.Width > 0) and (Img.Height > 0) then
    Result.MaskFrac := On / (Img.Width * Img.Height);

  { a peak counts as a hit when it lands within the tolerance of a truth }
  Result.Matched := 0;
  Result.Extra := 0;
  for I := 0 to Length(TX) - 1 do
    begin
      Best := 1e9;
      for K := 0 to Result.Count - 1 do
        begin
          D := Sqr(Result.Peaks[K].CX - TX[I]) + Sqr(Result.Peaks[K].CY - TY[I]);
          if D < Best then
            Best := D;
        end;
      if Sqrt(Best) <= ReMatchTolPx then
        Inc(Result.Matched);
    end;

  for K := 0 to Result.Count - 1 do
    begin
      Hit := False;
      for I := 0 to Length(TX) - 1 do
        begin
          D := Sqr(Result.Peaks[K].CX - TX[I]) + Sqr(Result.Peaks[K].CY - TY[I]);
          if Sqrt(D) <= ReMatchTolPx then
            Hit := True;
        end;
      if not Hit then
        Inc(Result.Extra);
    end;

  Result.Missed := Length(TX) - Result.Matched;
  if Length(TX) > 0 then
    Result.Recall := Result.Matched / Length(TX);
  if Result.Count > 0 then
    Result.Precision := (Result.Count - Result.Extra) / Result.Count;

  SetLength(Radii, Result.Count);
  Result.MeanRadiusPx := 0;
  for K := 0 to Result.Count - 1 do
    begin
      Radii[K] := Result.Peaks[K].RadiusPx;
      Result.MeanRadiusPx := Result.MeanRadiusPx + Radii[K];
    end;
  if Result.Count > 0 then
    Result.MeanRadiusPx := Result.MeanRadiusPx / Result.Count;
  for K := 0 to Result.Count - 2 do
    for I := K + 1 to Result.Count - 1 do
      if Radii[I] < Radii[K] then
        begin
          Tmp := Radii[K];
          Radii[K] := Radii[I];
          Radii[I] := Tmp;
        end;
  if Result.Count > 0 then
    Result.MedianRadiusPx := Radii[Result.Count div 2];
end;

function ReBarKg(const DiaMm, LenM: Double): Double;
begin
  { 0.00617 kg per metre per square millimetre of nominal diameter }
  Result := 0.00617 * DiaMm * DiaMm * LenM;
end;

function ReBundleGap(const Counted, Expected: Integer;
  const KgPerBar, YuanPerKg: Double): Double;
begin
  Result := (Expected - Counted) * KgPerBar * YuanPerKg;
end;

function ReCountSaving(const BundlesPerDay: Integer): Double;
begin
  Result := BundlesPerDay * (ReManSecPerB - ReVisSecPerB) / 3600 * ReYuanPerHour;
end;

initialization
end.

