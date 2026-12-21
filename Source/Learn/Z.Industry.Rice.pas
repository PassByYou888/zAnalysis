{ ******************************************************************************** }
{ * Z.Industry.Rice : head rice rate from a photograph of a grain bed.           * }
{ *                                                                              * }
{ * The number the mill is paid on is not the weight of the rice but the share    * }
{ * of it that is still a whole kernel: 整精米率. A truck of rice that has been   * }
{ * dried too fast or milled too hard reads as fine grain on the paperwork and   * }
{ * arrives as brokens. Broken kernels are paid for by weight and sold at a     * }
{ * discount, so the share is money.                                            * }
{ *                                                                              * }
{ * The photograph here is a bed of grain on light paper: the paper is the        * }
{ * bright background, the grain is the darker body, the shadow is darker still.  * }
{ * So a single threshold separates grain from paper, the blobs are the kernels,  * }
{ * and each blob is measured by its covariance ellipse: length 4*sqrt(l1),      * }
{ * width 4*sqrt(l2). A kernel shorter than a share of the reference length is   * }
{ * a broken kernel.                                                            * }
{ *                                                                              * }
{ * Deliberate limits:                                                            * }
{ *   - The rate is an AREA ratio, which is the mass ratio only because grain     * }
{ *     thickness is roughly constant; it is not a weighed 整精米率.              * }
{ *   - Kernels that touch become one blob; three erosions cut most end to end    * }
{ *     contacts, and whatever still touches is reported, not hidden.            * }
{ ******************************************************************************** }

unit Z.Industry.Rice;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings,
  Z.Industry.Inspect, Z.Industry.RebarEnds;

const
  RiThrDefault = 0.70;     { gray below this is grain, above is paper }
  RiMinAreaPx = 150;       { specks below this are not kernels }
  RiOpenSteps = 2;         { erosions used to cut touching kernels }
  RiWholeRatio = 0.72;     { shorter than this share of the reference = broken }
  RiRefPercentile = 0.75;
  RiClumpLength = 1.9;     { longer than this many median kernels = clump }
  RiClumpWidth = 1.7;      { wider than this many median kernels = clump }  { reference length taken at this percentile }

type
  TRiVec = array of Double;

  TRiBlob = record
    Area: Integer;
    Cx, Cy: Double;        { centroid }
    Angle: Double;         { major axis, radians, -pi/2..pi/2 }
    Length: Double;        { covariance ellipse major axis, 4*sqrt(l1); reads a
                             little short on a kernel fatter at one end, harmless
                             because every decision compares ratios of the same
                             measure }
    Width: Double;         { covariance ellipse minor axis }
    Aspect: Double;        { length / width }
    Fill: Double;          { area over ellipse area }
    Whole: Boolean;
    OnBorder: Boolean;
  end;

  TRiRice = record
    Width, Height: Integer;
    Threshold: Double;
    GrainShare: Double;      { grain pixels over all pixels }
    Blobs: array of TRiBlob;
    WholeCount, BrokenCount: Integer;
    WholeArea, BrokenArea, TotalArea: Double;
    WholeRatePct: Double;    { whole area over grain area, per cent }
    MedianLength: Double;
    RefLength: Double;
    MeanAspect: Double;
    BorderBlobs: Integer;
    SingleCount: Integer;     { blobs that are one kernel, not a clump }
    MergedCount: Integer;
    MergedArea: Double;
    MedianWidth: Double;
    Found: Boolean;
  end;

{ gray8 reader, 0..1 image }
function RiLoad(const FileName: string; out W, H: Integer): TInImage;

{ Otsu threshold of the image histogram, returned in 0..1 }
function RiOtsu(const Img: TInImage): Double;

{ Measured grain bed. Thr <= 0 selects the Otsu threshold. }
function RiAnalyze(const Img: TInImage; const Thr: Double): TRiRice;

{ Percentile of a list, P in 0..1 }
function RiPercentile(const V: array of Double; const P: Double): Double;

implementation

function RiLoad(const FileName: string; out W, H: Integer): TInImage;
begin
  Result := ReLoadGray8(FileName, W, H);
end;

function RiOtsu(const Img: TInImage): Double;
var
  Hist: array [0 .. 255] of Integer;
  X, Y, V, I, T, BestT: Integer;
  Total, Sum: Double;
  WBack, WFore, MBack, MFore, Between, Best: Double;
begin
  Result := RiThrDefault;
  if not Img.Valid then
    Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        V := Round(Img.Data[Y * Img.Width + X] * 255);
        if V < 0 then V := 0;
        if V > 255 then V := 255;
        Inc(Hist[V]);
      end;
  Total := Img.Width * Img.Height;
  Sum := 0;
  for I := 0 to 255 do
    Sum := Sum + I * Hist[I];
  WBack := 0;
  MBack := 0;
  Best := -1;
  BestT := 128;
  for T := 0 to 255 do
    begin
      WBack := WBack + Hist[T];
      if WBack = 0 then
        Continue;
      WFore := Total - WBack;
      if WFore = 0 then
        Break;
      MBack := MBack + T * Hist[T];
      Between := Sqr(MBack / WBack - (Sum - MBack) / WFore) * WBack * WFore;
      if Between > Best then
        begin
          Best := Between;
          BestT := T;
        end;
    end;
  Result := BestT / 255;
end;

function RiPercentile(const V: array of Double; const P: Double): Double;
var
  Buf: TRiVec;
  I, J: Integer;
  S: Double;
  Idx: Double;
begin
  Result := 0;
  if Length(V) = 0 then
    Exit;
  SetLength(Buf, Length(V));
  for I := 0 to High(V) do
    Buf[I] := V[I];
  for I := 0 to High(Buf) do
    for J := I + 1 to High(Buf) do
      if Buf[J] < Buf[I] then
        begin
          S := Buf[I];
          Buf[I] := Buf[J];
          Buf[J] := S;
        end;
  Idx := (Length(Buf) - 1) * P;
  if Idx < 0 then
    Idx := 0;
  if Idx > High(Buf) then
    Idx := High(Buf);
  Result := Buf[Trunc(Idx)];
end;

{ One erosion with the 4 neighbour cross, then one dilation: the open cuts thin
  bridges between kernels without eating the kernel bodies. }
procedure RiOpenMask(var M: array of Byte; const W, H: Integer);
var
  Tmp: array of Byte;
  X, Y, I: Integer;
begin
  SetLength(Tmp, Length(M));
  { erode: a pixel survives only if all four neighbours are set }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        if M[I] = 0 then
          Tmp[I] := 0
        else if ((X > 0) and (M[I - 1] = 0)) or ((X < W - 1) and (M[I + 1] = 0))
          or ((Y > 0) and (M[I - W] = 0)) or ((Y < H - 1) and (M[I + W] = 0)) then
          Tmp[I] := 0
        else
          Tmp[I] := 1;
      end;
  for I := 0 to High(M) do
    M[I] := Tmp[I];
  { dilate: a pixel turns on if any four neighbour is on }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        if M[I] > 0 then
          Tmp[I] := 1
        else if ((X > 0) and (M[I - 1] > 0)) or ((X < W - 1) and (M[I + 1] > 0))
          or ((Y > 0) and (M[I - W] > 0)) or ((Y < H - 1) and (M[I + W] > 0)) then
          Tmp[I] := 1
        else
          Tmp[I] := 0;
      end;
  for I := 0 to High(M) do
    M[I] := Tmp[I];
  { the same pair once more: two erosions cut an end to end contact }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        if M[I] = 0 then
          Tmp[I] := 0
        else if ((X > 0) and (M[I - 1] = 0)) or ((X < W - 1) and (M[I + 1] = 0))
          or ((Y > 0) and (M[I - W] = 0)) or ((Y < H - 1) and (M[I + W] = 0)) then
          Tmp[I] := 0
        else
          Tmp[I] := 1;
      end;
  for I := 0 to High(M) do
    M[I] := Tmp[I];
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        if M[I] > 0 then
          Tmp[I] := 1
        else if ((X > 0) and (M[I - 1] > 0)) or ((X < W - 1) and (M[I + 1] > 0))
          or ((Y > 0) and (M[I - W] > 0)) or ((Y < H - 1) and (M[I + W] > 0)) then
          Tmp[I] := 1
        else
          Tmp[I] := 0;
      end;
  for I := 0 to High(M) do
    M[I] := Tmp[I];
end;


function RiAnalyze(const Img: TInImage; const Thr: Double): TRiRice;
var
  M: array of Byte;
  X, Y, I, K, W, H, N, LArea, MinX, MaxX, MinY, MaxY: Integer;
  Stack: array of Integer;
  Sp, Idx: Integer;
  T: Double;
  Sx, Sy, SxxR, SyyR, SxyR: Double;
  Cx, Cy, Cov1, Cov2, Cov12, L1, L2, Disc, EllArea, Ang: Double;
  FirstRef, ClumpL, ClumpW: Double;
  Sum: Double;
  Lengths: TRiVec;
  Touch: Boolean;
begin
  FillChar(Result, SizeOf(Result), 0);
  W := Img.Width;
  H := Img.Height;
  Result.Width := W;
  Result.Height := H;
  if not Img.Valid then
    Exit;

  T := Thr;
  if T <= 0 then
    T := RiOtsu(Img);
  Result.Threshold := T;

  SetLength(M, W * H);
  N := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if Img.Data[Y * W + X] < T then
        begin
          M[Y * W + X] := 1;
          Inc(N);
        end
      else
        M[Y * W + X] := 0;
  Result.GrainShare := N / (W * H);

  { two cross erosions cut the end to end contacts that would merge two kernels
    into one long blob; the dilations restore the body }
  RiOpenMask(M, W, H);

  SetLength(Stack, W * H);
  SetLength(Result.Blobs, 0);

  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        if M[I] <> 1 then
          Continue;
        Sp := 1;
        Stack[0] := I;
        M[I] := 2;
        LArea := 0;
        Sx := 0;
        Sy := 0;
        SxxR := 0;
        SyyR := 0;
        SxyR := 0;
        MinX := X;
        MaxX := X;
        MinY := Y;
        MaxY := Y;
        Touch := False;
        while Sp > 0 do
          begin
            Dec(Sp);
            K := Stack[Sp];
            Inc(LArea);
            Sx := Sx + (K mod W);
            Sy := Sy + (K div W);
            SxxR := SxxR + Sqr(K mod W);
            SyyR := SyyR + Sqr(K div W);
            SxyR := SxyR + (K mod W) * (K div W);
            if K mod W < MinX then MinX := K mod W;
            if K mod W > MaxX then MaxX := K mod W;
            if K div W < MinY then MinY := K div W;
            if K div W > MaxY then MaxY := K div W;
            if ((K mod W) = 0) or ((K mod W) = W - 1) or ((K div W) = 0)
              or ((K div W) = H - 1) then
              Touch := True;
            if (K mod W) > 0 then
              if M[K - 1] = 1 then
                begin
                  M[K - 1] := 2;
                  Stack[Sp] := K - 1;
                  Inc(Sp);
                end;
            if (K mod W) < W - 1 then
              if M[K + 1] = 1 then
                begin
                  M[K + 1] := 2;
                  Stack[Sp] := K + 1;
                  Inc(Sp);
                end;
            if (K div W) > 0 then
              if M[K - W] = 1 then
                begin
                  M[K - W] := 2;
                  Stack[Sp] := K - W;
                  Inc(Sp);
                end;
            if (K div W) < H - 1 then
              if M[K + W] = 1 then
                begin
                  M[K + W] := 2;
                  Stack[Sp] := K + W;
                  Inc(Sp);
                end;
          end;
        if LArea < RiMinAreaPx then
          Continue;

        Cx := Sx / LArea;
        Cy := Sy / LArea;
        Cov1 := SxxR / LArea - Cx * Cx;
        Cov2 := SyyR / LArea - Cy * Cy;
        Cov12 := SxyR / LArea - Cx * Cy;
        Disc := Sqrt(Sqr(Cov1 - Cov2) + 4 * Cov12 * Cov12);
        L1 := (Cov1 + Cov2 + Disc) / 2;
        L2 := (Cov1 + Cov2 - Disc) / 2;
        if L1 < 0 then
          L1 := 0;
        if L2 < 0 then
          L2 := 0;

        Idx := Length(Result.Blobs);
        SetLength(Result.Blobs, Idx + 1);
        Result.Blobs[Idx].Area := LArea;
        Result.Blobs[Idx].Cx := Cx;
        Result.Blobs[Idx].Cy := Cy;
        Result.Blobs[Idx].Length := 4 * Sqrt(L1);
        Result.Blobs[Idx].Width := 4 * Sqrt(L2);
        if L2 > 1e-4 then
          Result.Blobs[Idx].Aspect := Sqrt(L1 / L2)
        else
          Result.Blobs[Idx].Aspect := 9;
        EllArea := Pi * (4 * Sqrt(L1)) * (4 * Sqrt(L2)) / 4;
        if EllArea > 1 then
          Result.Blobs[Idx].Fill := LArea / EllArea
        else
          Result.Blobs[Idx].Fill := 0;
        if Abs(Cov12) > 1e-12 then
          Ang := 0.5 * ArcTan2(2 * Cov12, Cov1 - Cov2)
        else if Cov1 >= Cov2 then
          Ang := 0
        else
          Ang := Pi / 2;
        Result.Blobs[Idx].Angle := Ang;
        Result.Blobs[Idx].Length := 4 * Sqrt(L1);
        Result.Blobs[Idx].OnBorder := Touch;
        Result.Blobs[Idx].Whole := False;
      end;

  if Length(Result.Blobs) = 0 then
    Exit;

  SetLength(Lengths, Length(Result.Blobs));
  for I := 0 to High(Result.Blobs) do
    Lengths[I] := Result.Blobs[I].Length;
  Result.MedianLength := RiPercentile(Lengths, 0.5);
  for I := 0 to High(Result.Blobs) do
    Lengths[I] := Result.Blobs[I].Width;
  Result.MedianWidth := RiPercentile(Lengths, 0.5);

  { first pass: everything much longer or wider than one kernel is a clump }
  FirstRef := Result.MedianLength;
  ClumpL := FirstRef * RiClumpLength;
  ClumpW := Result.MedianWidth * RiClumpWidth;
  SetLength(Lengths, 0);
  for I := 0 to High(Result.Blobs) do
    if (Result.Blobs[I].Length <= ClumpL) and
      (Result.Blobs[I].Width <= ClumpW) then
      begin
        SetLength(Lengths, Length(Lengths) + 1);
        Lengths[High(Lengths)] := Result.Blobs[I].Length;
      end;
  if Length(Lengths) >= 8 then
    begin
      { second pass: the reference length is read from single kernels only, so a
        clump can neither stretch the reference nor pass as whole }
      Result.MedianLength := RiPercentile(Lengths, 0.5);
      Result.RefLength := RiPercentile(Lengths, RiRefPercentile);
    end
  else
    Result.RefLength := Result.MedianLength;

  { A clump of two kernels is not a whole kernel. Its area is reported
    separately and the rate is read from the kernels that stand alone - the same
    way a mill reads a subsample it can actually separate by hand. }
  Sum := 0;
  for I := 0 to High(Result.Blobs) do
    begin
      if (Result.Blobs[I].Length > RiClumpLength * Result.MedianLength) or
        (Result.Blobs[I].Width > RiClumpWidth * Result.MedianWidth) then
        begin
          Inc(Result.MergedCount);
          Result.MergedArea := Result.MergedArea + Result.Blobs[I].Area;
          Continue;
        end;
      Inc(Result.SingleCount);
      Result.Blobs[I].Whole := Result.Blobs[I].Length
        >= RiWholeRatio * Result.RefLength;
      if Result.Blobs[I].Whole then
        begin
          Inc(Result.WholeCount);
          Result.WholeArea := Result.WholeArea + Result.Blobs[I].Area;
        end
      else
        begin
          Inc(Result.BrokenCount);
          Result.BrokenArea := Result.BrokenArea + Result.Blobs[I].Area;
        end;
      Result.TotalArea := Result.TotalArea + Result.Blobs[I].Area;
      Sum := Sum + Result.Blobs[I].Aspect;
      if Result.Blobs[I].OnBorder then
        Inc(Result.BorderBlobs);
    end;
  if Result.SingleCount > 0 then
    Result.MeanAspect := Sum / Result.SingleCount
  else
    Result.MeanAspect := 0;
  if Result.TotalArea > 0 then
    Result.WholeRatePct := Result.WholeArea / Result.TotalArea * 100
  else
    Result.WholeRatePct := 0;
  Result.Found := True;
end;

end.






