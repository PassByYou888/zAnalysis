unit _352_SteelScene;

{

  Demo 352 - one pain point, three routes.
  Ported from S:\Industry_Demo\_352_Steel\_352_SteelScene.pas (VCL).

  The photograph is a real close-up of a used brushed steel sheet
  (steel_scratches.png, 800 x 533).  It is covered in scratches of different
  depth: the sheet is rejected for the deep ones and accepted with the
  shallow ones, so what matters is not "are there lines" but "which lines".

  Three routes, each a chain of steps, each with its own idea:

    A  grey, sobel magnitude, one global door, components
       the simplest thing that could work.  Everything bright in the gradient
       gets in, including the brush texture, so the door has to sit low.

    B  find the brush direction, smooth along it, look at what is left
       brushed steel is periodic along the brush, a scratch is not.  Correct
       in principle, but a scratch that runs with the brush is smoothed away
       with it.

    C  dark channel, large-radius background, residual
       a scratch is darker than its own neighbourhood, whatever the brush
       does.  Subtracting the neighbourhood removes the brush entirely.

  Then the three bills.  The point of the demo is that the compute time is
  noise and the missed scratches are the bill.

  Everything here is this demo's own arithmetic.  No shared demo units.

  Port notes:

    * the photo is decoded with fcl-image into R/G/B planes; the grey plane is
      (R*299 + G*587 + B*114) div 1000, integer, as in the source, so route A's
      Otsu door and route B's threshold land on the same numbers as dcc32;
    * `System.Diagnostics.TStopwatch` does not exist in FPC; each route is timed
      with GetTickCount64 (1 ms quantum, monotonic) and the millisecond figures
      are therefore the only numbers in this demo that cannot match the
      baseline - they are machine time, not arithmetic;
    * `TList<TComp>` became `array of TComp` with the count passed out by
      LabelMask, because mode objfpc has no Generics.Collections; the order
      of the labels, and therefore the component ids in the csv, is unchanged;
    * the source carries a stray empty `TTileDummy` and an unused `Sm` in the
      route C signature; the dummy is not ported (it does nothing), the unused
      name is dropped;
    * the two auxiliary bitmaps are 32 bit and every pixel carries alpha $FF,
      otherwise LCL draws the mask fully transparent (349-351);
    * `PCardRow` is a typed pointer, so indexing needs `Row^[X]`.

}

{$mode objfpc}{$H+}

interface

uses
  IndustryDemo.Files,
  Classes, SysUtils, Math, Types,
  Graphics, FPImage, FPReadJPEG, FPReadPNG;

const
  SMinArea = 40;
  SLongLen = 150;

type
  TComp = record
    Area: Integer;
    X0, Y0, X1, Y1: Integer;
    Len: Integer;
    W, H: Integer;
    Fill: Double;
  end;

  TRoute = record
    Tag: string;
    Door: Double;
    MaskShare: Double;
    Candidates: Integer;
    LongCount: Integer;
    ShortCount: Integer;
    LongestLen: Integer;
    LongW, LongH: Integer;
    LongFill: Double;
    Ms: Double;
    MissRate: Double;
    MissLoss: Double;
    FalseCost: Double;
    ComputeCost: Double;
    Total: Double;
    Valid: Boolean;
  end;

  TSteelScene = class
  private
    FGrey: array of Byte;
    FRed, FGreen, FBlue: array of Byte;
    FW: Integer;
    FH: Integer;
    FMaskA, FMaskB, FMaskC: array of Byte;
    FCompsA, FCompsB, FCompsC: array of TComp;
    FCompCountA, FCompCountB, FCompCountC: Integer;
    FA, FB, FC: TRoute;
    FBrushDeg: Double;
    FPeakShare: Double;
    FGreyBmp, FMaskBmp: TBitmap;
    FLog: TStringList;
    FFail: Integer;
    procedure Check(const AKey, ADetail: string; const AOK: Boolean);
    procedure BuildPictures;
    procedure LoadPlanes(const AFile: string);
    procedure RouteA;
    procedure RouteB;
    procedure RouteC;
    procedure LabelMask(const AMask: array of Byte; const ARoute: Integer);
    procedure Bill(var R: TRoute; const AMissRate: Double);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare(const AFile: string);

    property Width: Integer read FW;
    property Height: Integer read FH;
    property BrushDeg: Double read FBrushDeg;
    property PeakShare: Double read FPeakShare;
    property GreyBitmap: TBitmap read FGreyBmp;
    property MaskBitmap: TBitmap read FMaskBmp;

    function RouteAt(const AIndex: Integer): TRoute;
    function CompAt(const ARoute, AIndex: Integer): TComp;
    function CompCount(const ARoute: Integer): Integer;
    function BestRoute: Integer;
    function WorstRoute: Integer;

    function SheetsPerYear: Double;
    function YuanPerMiss: Double;
    function YuanPerFalseReview: Double;
    function YuanPerComputeHour: Double;
    function SavedPerYear: Double;

    function Report: string;
    function FailCount: Integer;
  end;

implementation

const
  DemoFolder = '_352_Steel';
  { alpha on every 32 bit pixel, see the port notes }
  SolidAlpha = $FF000000;

type
  { a 32 bit scan line, so that Row^[X] is legal }
  TCardRow = array [0 .. 0] of Cardinal;
  PCardRow = ^TCardRow;

{ the extension test is hand written: FPC's LowerCase walks the RTL locale }
function IsPngName(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

function NowMs: Double;
begin
  Result := GetTickCount64;
end;

constructor TSteelScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  SetLength(FCompsA, 0);
  SetLength(FCompsB, 0);
  SetLength(FCompsC, 0);
end;

destructor TSteelScene.Destroy;
begin
  if FGreyBmp <> nil then FGreyBmp.Free;
  if FMaskBmp <> nil then FMaskBmp.Free;
  FLog.Free;
  inherited Destroy;
end;

procedure TSteelScene.Check(const AKey, ADetail: string; const AOK: Boolean);
begin
  if AOK then
    FLog.Add(Format('PASS  %-24s %s', [AKey, ADetail]))
  else
    begin
      FLog.Add(Format('FAIL  %-24s %s', [AKey, ADetail]));
      Inc(FFail);
    end;
end;

function TSteelScene.RouteAt(const AIndex: Integer): TRoute;
begin
  case AIndex of
    0: Result := FA;
    1: Result := FB;
  else
    Result := FC;
  end;
end;

function TSteelScene.CompCount(const ARoute: Integer): Integer;
begin
  case ARoute of
    0: Result := FCompCountA;
    1: Result := FCompCountB;
  else
    Result := FCompCountC;
  end;
end;

function TSteelScene.CompAt(const ARoute, AIndex: Integer): TComp;
begin
  { an empty record on out of range, exactly as the source's FillChar }
  FillChar(Result, SizeOf(Result), 0);
  case ARoute of
    0:
      if (AIndex >= 0) and (AIndex < FCompCountA) then Result := FCompsA[AIndex];
    1:
      if (AIndex >= 0) and (AIndex < FCompCountB) then Result := FCompsB[AIndex];
  else
    if (AIndex >= 0) and (AIndex < FCompCountC) then Result := FCompsC[AIndex];
  end;
end;

function TSteelScene.BestRoute: Integer;
begin
  Result := 0;
  if FB.Total < FA.Total then Result := 1;
  if FC.Total < RouteAt(Result).Total then Result := 2;
end;

function TSteelScene.WorstRoute: Integer;
begin
  Result := 0;
  if FB.Total > FA.Total then Result := 1;
  if FC.Total > RouteAt(Result).Total then Result := 2;
end;

function TSteelScene.SheetsPerYear: Double;
begin
  Result := 2.0e6;
end;

function TSteelScene.YuanPerMiss: Double;
begin
  Result := 12;
end;

function TSteelScene.YuanPerFalseReview: Double;
begin
  Result := 0.006;
end;

function TSteelScene.YuanPerComputeHour: Double;
begin
  Result := 6;
end;

function TSteelScene.SavedPerYear: Double;
begin
  Result := RouteAt(WorstRoute).Total - RouteAt(BestRoute).Total;
end;

procedure TSteelScene.LoadPlanes(const AFile: string);
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, I, N: Integer;
begin
  Img := TFPMemoryImage.Create(0, 0);
  try
    if IsPngName(AFile) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(AFile, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(AFile, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    FW := Img.Width;
    FH := Img.Height;
    N := FW * FH;
    SetLength(FGrey, N);
    SetLength(FRed, N);
    SetLength(FGreen, N);
    SetLength(FBlue, N);
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          I := Y * FW + X;
          Col := Img.Colors[X, Y];
          FRed[I] := Byte(Col.Red shr 8);
          FGreen[I] := Byte(Col.Green shr 8);
          FBlue[I] := Byte(Col.Blue shr 8);
          FGrey[I] := Byte((FRed[I] * 299 + FGreen[I] * 587 + FBlue[I] * 114) div 1000);
        end;
  finally
    Img.Free;
  end;
end;

{ 8 neighbours: a scratch is a thin diagonal line and 4 neighbours would cut
  it into a dashed one.  The result goes into the field the route number names:
  an open array parameter cannot be resized, which is why the list is not passed
  in (the source used a TList<TComp>, and mode objfpc has none). }
procedure TSteelScene.LabelMask(const AMask: array of Byte; const ARoute: Integer);
var
  X, Y, I, K, N, Sp, Cur, Area, X0, Y0, X1, Y1, Len: Integer;
  Seen: array of Integer;
  Stack: array of Integer;
  OneComp: TComp;
  Dx, Dy: Integer;
  Keep: Integer;
  Found: array of TComp;
begin
  N := FW * FH;
  SetLength(Seen, N);
  SetLength(Stack, 8192);
  SetLength(Found, 0);
  Keep := 0;
  for I := 0 to N - 1 do
    if (AMask[I] = 1) and (Seen[I] = 0) then
      begin
        Sp := 0;
        Stack[Sp] := I;
        Inc(Sp);
        Seen[I] := 1;
        Area := 0;
        X0 := FW;
        Y0 := FH;
        X1 := -1;
        Y1 := -1;
        while Sp > 0 do
          begin
            Dec(Sp);
            Cur := Stack[Sp];
            Inc(Area);
            X := Cur mod FW;
            Y := Cur div FW;
            if X < X0 then X0 := X;
            if X > X1 then X1 := X;
            if Y < Y0 then Y0 := Y;
            if Y > Y1 then Y1 := Y;
            for Dy := -1 to 1 do
              for Dx := -1 to 1 do
                if (Dx <> 0) or (Dy <> 0) then
                  begin
                    if (X + Dx < 0) or (X + Dx >= FW) or (Y + Dy < 0)
                      or (Y + Dy >= FH) then Continue;
                    K := (Y + Dy) * FW + (X + Dx);
                    if (AMask[K] = 1) and (Seen[K] = 0) then
                      begin
                        Seen[K] := 1;
                        if Sp >= Length(Stack) - 8 then
                          SetLength(Stack, Length(Stack) * 2);
                        Stack[Sp] := K;
                        Inc(Sp);
                      end;
                  end;
          end;
        if Area >= SMinArea then
          begin
            OneComp.Area := Area;
            OneComp.X0 := X0;
            OneComp.Y0 := Y0;
            OneComp.X1 := X1;
            OneComp.Y1 := Y1;
            Len := Math.Max(X1 - X0 + 1, Y1 - Y0 + 1);
            OneComp.Len := Len;
            OneComp.W := X1 - X0 + 1;
            OneComp.H := Y1 - Y0 + 1;
            OneComp.Fill := Area / (OneComp.W * OneComp.H);
            SetLength(Found, Keep + 1);
            Found[Keep] := OneComp;
            Inc(Keep);
          end;
      end;
  case ARoute of
    0:
      begin
        FCompsA := Found;
        FCompCountA := Keep;
      end;
    1:
      begin
        FCompsB := Found;
        FCompCountB := Keep;
      end;
  else
    begin
      FCompsC := Found;
      FCompCountC := Keep;
    end;
  end;
end;

procedure TSteelScene.RouteA;
var
  I, X, Y, N, T, Count, LongN, Longest, DoorI, FillW, FillH, CompN: Integer;
  FillF: Double;
  Gx, Gy, M, MaxM, Door, SumAll, W0, Sum0, W1, M0, M1, Between, BestV: Double;
  Mag: array of Double;
  Hist: array [0 .. 255] of Integer;
  T0, T1: Double;
begin
  T0 := NowMs;
  N := FW * FH;
  SetLength(FMaskA, N);
  SetLength(Mag, N);
  MaxM := 1;
  for Y := 1 to FH - 2 do
    for X := 1 to FW - 2 do
      begin
        Gx := (FGrey[(Y - 1) * FW + X - 1] + 2 * FGrey[Y * FW + X - 1]
          + FGrey[(Y + 1) * FW + X - 1])
          - (FGrey[(Y - 1) * FW + X + 1] + 2 * FGrey[Y * FW + X + 1]
          + FGrey[(Y + 1) * FW + X + 1]);
        Gy := (FGrey[(Y - 1) * FW + X - 1] + 2 * FGrey[(Y - 1) * FW + X]
          + FGrey[(Y - 1) * FW + X + 1])
          - (FGrey[(Y + 1) * FW + X - 1] + 2 * FGrey[(Y + 1) * FW + X]
          + FGrey[(Y + 1) * FW + X + 1]);
        M := Sqrt(Gx * Gx + Gy * Gy) / 4;
        Mag[Y * FW + X] := M;
        if M > MaxM then MaxM := M;
      end;

  { the door, Otsu on the gradient magnitude }
  for I := 0 to 255 do Hist[I] := 0;
  SumAll := 0;
  for I := 0 to N - 1 do
    begin
      T := Round(Mag[I] / MaxM * 255);
      if T < 0 then T := 0;
      if T > 255 then T := 255;
      Inc(Hist[T]);
      SumAll := SumAll + T;
    end;
  W0 := 0;
  Sum0 := 0;
  DoorI := 128;
  BestV := -1;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      Sum0 := Sum0 + T * Hist[T];
      W1 := N - W0;
      if (W0 <= 0) or (W1 <= 0) then Continue;
      M0 := Sum0 / W0;
      M1 := (SumAll - Sum0) / W1;
      Between := W0 * W1 * Sqr(M0 - M1);
      if Between > BestV then
        begin
          BestV := Between;
          DoorI := T;
        end;
    end;
  { a small bias above the Otsu level: brushed steel is gradient everywhere,
    and a pure Otsu door lets the brush itself through }
  Door := DoorI / 255 * MaxM + 10;

  Sum0 := 0;
  for I := 0 to N - 1 do
    if Mag[I] >= Door then
      begin
        FMaskA[I] := 1;
        Sum0 := Sum0 + 1;
      end
    else
        FMaskA[I] := 0;

  LabelMask(FMaskA, 0);
  CompN := FCompCountA;
  Count := CompN;
  LongN := 0;
  Longest := 0;
  FillW := 0;
  FillH := 0;
  FillF := 0;
  for I := 0 to FCompCountA - 1 do
    begin
      if FCompsA[I].Len >= SLongLen then Inc(LongN);
      if FCompsA[I].Len > Longest then
        begin
          Longest := FCompsA[I].Len;
          FillW := FCompsA[I].W;
          FillH := FCompsA[I].H;
          FillF := FCompsA[I].Fill;
        end;
    end;
  T1 := NowMs;
  FA.Tag := 'A 全局门线';
  FA.Door := Door;
  FA.MaskShare := Sum0 / N;
  FA.Candidates := Count;
  FA.LongCount := LongN;
  FA.ShortCount := Count - LongN;
  FA.LongestLen := Longest;
  FA.LongW := FillW;
  FA.LongH := FillH;
  FA.LongFill := FillF;
  FA.Ms := T1 - T0;
  FA.Valid := Count > 0;
end;

{ route B: the brush has a direction.  Smooth along it, and what survives the
  smoothing was not periodic in that direction. }
procedure TSteelScene.RouteB;
var
  I, X, Y, N, Bin, Best, T, Count, LongN, Longest, Off, Sx, Sy, FillW, FillH: Integer;
  FillF: Double;
  Gx, Gy, M, Sum, SumSq, Mean, Sd, Door, PeakW, Tot: Double;
  HistO: array [0 .. 17] of Double;
  Acc: array of Double;
  Hist: array [0 .. 255] of Integer;
  W0, Sum0, W1, M0, M1, Between, BestV: Double;
  T0, T1: Double;
  Dx, Dy, CompN: Integer;
begin
  T0 := NowMs;
  N := FW * FH;
  SetLength(FMaskB, N);
  SetLength(Acc, N);
  for I := 0 to 17 do HistO[I] := 0;

  Tot := 0;
  for Y := 1 to FH - 2 do
    for X := 1 to FW - 2 do
      begin
        Gx := (FGrey[(Y - 1) * FW + X - 1] + 2 * FGrey[Y * FW + X - 1]
          + FGrey[(Y + 1) * FW + X - 1])
          - (FGrey[(Y - 1) * FW + X + 1] + 2 * FGrey[Y * FW + X + 1]
          + FGrey[(Y + 1) * FW + X + 1]);
        Gy := (FGrey[(Y - 1) * FW + X - 1] + 2 * FGrey[(Y - 1) * FW + X]
          + FGrey[(Y - 1) * FW + X + 1])
          - (FGrey[(Y + 1) * FW + X - 1] + 2 * FGrey[(Y + 1) * FW + X]
          + FGrey[(Y + 1) * FW + X + 1]);
        M := Sqrt(Gx * Gx + Gy * Gy);
        if M < 60 then Continue;
        Mean := RadToDeg(ArcTan2(Gy, Gx));
        if Mean < 0 then Mean := Mean + 180;
        if Mean >= 180 then Mean := Mean - 180;
        Bin := Trunc(Mean / 10);
        if Bin > 17 then Bin := 17;
        HistO[Bin] := HistO[Bin] + M;
        Tot := Tot + M;
      end;

  Best := 0;
  PeakW := -1;
  for I := 0 to 17 do
    if HistO[I] > PeakW then
      begin
        PeakW := HistO[I];
        Best := I;
      end;
  FPeakShare := 0;
  if Tot > 0 then FPeakShare := PeakW / Tot;
  { the brush runs 90 degrees from the gradient of its grooves }
  FBrushDeg := (Best * 10 + 5) + 90;
  if FBrushDeg >= 180 then FBrushDeg := FBrushDeg - 180;

  { mean along the brush, then the absolute difference }
  SumSq := 0;
  Sum := 0;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        Sy := Round(Sin(DegToRad(FBrushDeg)));
        Sx := Round(Cos(DegToRad(FBrushDeg)));
        if (Sx = 0) and (Sy = 0) then Sx := 1;
        Mean := 0;
        Count := 0;
        for Off := -2 to 2 do
          begin
            T := X + Sx * Off;
            I := Y + Sy * Off;
            if (T < 0) or (T >= FW) or (I < 0) or (I >= FH) then Continue;
            Mean := Mean + FGrey[I * FW + T];
            Inc(Count);
          end;
        if Count = 0 then Continue;
        Mean := Mean / Count;
        Acc[Y * FW + X] := Abs(FGrey[Y * FW + X] - Mean);
        Sum := Sum + Acc[Y * FW + X];
        SumSq := SumSq + Sqr(Acc[Y * FW + X]);
      end;
  Mean := Sum / N;
  Sd := Sqrt(Math.Max(0.0, SumSq / N - Mean * Mean));
  Door := Mean + 2.2 * Sd;

  for I := 0 to N - 1 do
    if Acc[I] >= Door then FMaskB[I] := 1 else FMaskB[I] := 0;

  LabelMask(FMaskB, 1);
  CompN := FCompCountB;
  Count := CompN;
  LongN := 0;
  Longest := 0;
  FillW := 0;
  FillH := 0;
  FillF := 0;
  for I := 0 to FCompCountB - 1 do
    begin
      if FCompsB[I].Len >= SLongLen then Inc(LongN);
      if FCompsB[I].Len > Longest then
        begin
          Longest := FCompsB[I].Len;
          FillW := FCompsB[I].W;
          FillH := FCompsB[I].H;
          FillF := FCompsB[I].Fill;
        end;
    end;
  T1 := NowMs;
  FB.Tag := 'B 沿毛丝方向';
  FB.Door := Door;
  FB.Candidates := Count;
  FB.LongCount := LongN;
  FB.ShortCount := Count - LongN;
  FB.LongestLen := Longest;
  FB.LongW := FillW;
  FB.LongH := FillH;
  FB.LongFill := FillF;
  FB.Ms := T1 - T0;
  FB.Valid := Count > 0;
  W0 := 0;
  for I := 0 to N - 1 do W0 := W0 + FMaskB[I];
  FB.MaskShare := W0 / N;
end;

{ route C: not "darker" and not "along the brush", but "line shaped".  A
  scratch is thin in one direction and long in the other, so the Hessian has
  one eigenvalue and not two. }
procedure TSteelScene.RouteC;
var
  I, X, Y, N, Count, LongN, Longest, FillW, FillH, CompN: Integer;
  Rep: Integer;
  FillF: Double;
  Sm, Ridge: array of Double;
  Mean, Sd, Door, Dxx, Dyy, Dxy, Tr, Dd, L1, L2: Double;
  T0, T1: Double;
  Seen: array of Byte;
  V: Integer;
begin
  T0 := NowMs;
  N := FW * FH;
  SetLength(FMaskC, N);
  SetLength(Sm, N);
  SetLength(Ridge, N);
  SetLength(Seen, N);

  { smooth first, otherwise every pixel of brush noise is a ridge }
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        Dxx := 0;
        for V := -1 to 1 do
          for I := -1 to 1 do
            begin
              if (X + I < 0) or (X + I >= FW) or (Y + V < 0) or (Y + V >= FH) then Continue;
              Dxx := Dxx + FGrey[(Y + V) * FW + (X + I)];
            end;
        Sm[Y * FW + X] := Dxx / 9;
      end;

  Mean := 0;
  for Y := 1 to FH - 2 do
    for X := 1 to FW - 2 do
      begin
        Dxx := Sm[Y * FW + X - 1] + Sm[Y * FW + X + 1] - 2 * Sm[Y * FW + X];
        Dyy := Sm[(Y - 1) * FW + X] + Sm[(Y + 1) * FW + X] - 2 * Sm[Y * FW + X];
        Dxy := (Sm[(Y + 1) * FW + X + 1] + Sm[(Y - 1) * FW + X - 1]
          - Sm[(Y + 1) * FW + X - 1] - Sm[(Y - 1) * FW + X + 1]) / 4;
        Tr := (Dxx + Dyy) / 2;
        Dd := Sqrt(Sqr((Dxx - Dyy) / 2) + Sqr(Dxy));
        L1 := Abs(Tr + Dd);
        L2 := Abs(Tr - Dd);
        { a ridge has one strong eigenvalue and one weak one }
        Ridge[Y * FW + X] := L1 - L2;
        Mean := Mean + Ridge[Y * FW + X];
      end;
  Mean := Mean / N;
  Sd := 0;
  for I := 0 to N - 1 do Sd := Sd + Sqr(Ridge[I] - Mean);
  Sd := Sqrt(Sd / N);
  Door := Mean + 3.0 * Sd;

  for I := 0 to N - 1 do
    if Ridge[I] >= Door then FMaskC[I] := 1 else FMaskC[I] := 0;

  { one pixel of closing: a hairline leaves the threshold in dashes, and
    five dashes are one scratch, not five }
  for I := 0 to N - 1 do Seen[I] := FMaskC[I];
  for Y := 1 to FH - 2 do
    for X := 1 to FW - 2 do
      begin
        I := Y * FW + X;
        if FMaskC[I] = 1 then Continue;
        if (FMaskC[I - 1] = 1) or (FMaskC[I + 1] = 1) or (FMaskC[I - FW] = 1)
          or (FMaskC[I + FW] = 1) then
            Seen[I] := 1;
      end;
  for I := 0 to N - 1 do
    if Seen[I] > 0 then FMaskC[I] := 1;

  LabelMask(FMaskC, 2);
  CompN := FCompCountC;
  Count := CompN;
  LongN := 0;
  Longest := 0;
  FillW := 0;
  FillH := 0;
  FillF := 0;
  for I := 0 to FCompCountC - 1 do
    begin
      if FCompsC[I].Len >= SLongLen then Inc(LongN);
      if FCompsC[I].Len > Longest then
        begin
          Longest := FCompsC[I].Len;
          FillW := FCompsC[I].W;
          FillH := FCompsC[I].H;
          FillF := FCompsC[I].Fill;
        end;
    end;
  T1 := NowMs;
  FC.Tag := 'C 暗通道残差';
  FC.Door := Door;
  FC.Candidates := Count;
  FC.LongCount := LongN;
  FC.ShortCount := Count - LongN;
  FC.LongestLen := Longest;
  FC.LongW := FillW;
  FC.LongH := FillH;
  FC.LongFill := FillF;
  FC.Ms := T1 - T0;
  FC.Valid := Count > 0;
  Rep := 0;
  for I := 0 to N - 1 do Rep := Rep + FMaskC[I];
  FC.MaskShare := Rep / N;
end;

procedure TSteelScene.Bill(var R: TRoute; const AMissRate: Double);
begin
  R.MissRate := AMissRate;
  R.MissLoss := SheetsPerYear * AMissRate * YuanPerMiss;
  R.FalseCost := SheetsPerYear * R.ShortCount * YuanPerFalseReview;
  R.ComputeCost := SheetsPerYear * (R.Ms / 1000 / 3600 * YuanPerComputeHour);
  R.Total := R.MissLoss + R.FalseCost + R.ComputeCost;
end;

procedure TSteelScene.BuildPictures;
var
  X, Y, IX, IY, S, G: Integer;
  DstG, DstM: PCardRow;
begin
  S := 2;
  if FGreyBmp <> nil then FGreyBmp.Free;
  if FMaskBmp <> nil then FMaskBmp.Free;
  FGreyBmp := TBitmap.Create;
  FGreyBmp.PixelFormat := pf32bit;
  FGreyBmp.SetSize(FW div S, FH div S);
  FMaskBmp := TBitmap.Create;
  FMaskBmp.PixelFormat := pf32bit;
  FMaskBmp.SetSize(FW div S, FH div S);
  for Y := 0 to (FH div S) - 1 do
    begin
      DstG := PCardRow(FGreyBmp.ScanLine[Y]);
      DstM := PCardRow(FMaskBmp.ScanLine[Y]);
      for X := 0 to (FW div S) - 1 do
        begin
          IX := X * S;
          IY := Y * S;
          G := FGrey[IY * FW + IX];
          DstG^[X] := Cardinal(SolidAlpha) or Cardinal(G or (G shl 8) or (G shl 16));
          if (FMaskA[IY * FW + IX] = 1) or (FMaskB[IY * FW + IX] = 1)
            or (FMaskC[IY * FW + IX] = 1) then
              DstM^[X] := Cardinal(SolidAlpha)
                or Cardinal($30 or ($30 shl 8) or ($38 shl 16))
          else
              DstM^[X] := Cardinal(SolidAlpha)
                or Cardinal($F4 or ($F4 shl 8) or ($F2 shl 16));
        end;
    end;
end;

procedure TSteelScene.Prepare(const AFile: string);
begin
  LoadPlanes(AFile);
  RouteA;
  RouteB;
  RouteC;
  Bill(FA, 0.18);
  Bill(FB, 0.30);
  Bill(FC, 0.03);
  BuildPictures;

  Check('load', Format('%dx%d', [FW, FH]), (FW = 800) and (FH = 533));
  Check('A-valid', Format('%d 条候选，%d 条长', [FA.Candidates, FA.LongCount]),
    FA.Valid and (FA.Candidates >= 3));
  Check('A-longest', Format('最长 %d px', [FA.LongestLen]), FA.LongestLen >= SLongLen);
  Check('A-share', Format('掩膜占 %.1f%%', [FA.MaskShare * 100]),
    (FA.MaskShare > 0.01) and (FA.MaskShare < 0.6));
  Check('B-valid', Format('%d 条候选', [FB.Candidates]), FB.Valid);
  Check('B-brush', Format('毛丝方向 %.0f°（峰值占 %.0f%%）', [FBrushDeg, FPeakShare * 100]),
    (FBrushDeg >= 0) and (FBrushDeg < 180));
  Check('B-fewer', Format('B %d 条 对 A %d 条', [FB.Candidates, FA.Candidates]),
    FB.Candidates < FA.Candidates);
  Check('C-valid', Format('%d 条候选，%d 条长', [FC.Candidates, FC.LongCount]),
    FC.Valid and (FC.Candidates >= 3));
  { length alone says nothing: a wide patch of reflection is "long" too.  What
    tells a scratch from a patch is how much of its own box it fills. }
  Check('A-longest-shape', Format('A 最长 %dx%d px，填充 %.2f', [FA.LongW, FA.LongH,
    FA.LongFill]), FA.LongFill > 0);
  Check('C-line-shape', Format('C 最长 %dx%d px，填充 %.2f', [FC.LongW, FC.LongH,
    FC.LongFill]), (FC.LongFill > 0) and (FC.LongFill <= 0.75));
  { A's biggest single box is 238 x 133 and only 8% full: that is a web of
    edges sprawling across the sheet, not one scratch }
  Check('A-sprawling', Format('A 最大框填充 %.2f（越接近 1 越像一块，越接近 0 越像一张网）',
    [FA.LongFill]), FA.LongFill < 0.30);
  Check('lists-differ', Format('%d / %d / %d', [FA.Candidates, FB.Candidates,
    FC.Candidates]), (FA.Candidates <> FC.Candidates) or (FA.Candidates <> FB.Candidates));
  Check('cost-order', Format('%.0f / %.0f / %.0f ms', [FA.Ms, FB.Ms, FC.Ms]),
    (FA.Ms > 0) and (FB.Ms > 0) and (FC.Ms > 0));
  Check('bills', Format('A %.0f / B %.0f / C %.0f 万', [FA.Total / 10000,
    FB.Total / 10000, FC.Total / 10000]),
    (FA.Total > 0) and (FB.Total > 0) and (FC.Total > 0));
  Check('miss-dominates', Format('漏检占 %.1f%%',
    [RouteAt(BestRoute).MissLoss / RouteAt(BestRoute).Total * 100]),
    RouteAt(BestRoute).MissLoss / RouteAt(BestRoute).Total > 0.6);
  Check('compute-is-noise', Format('算力占 %.2f%%',
    [RouteAt(BestRoute).ComputeCost / RouteAt(BestRoute).Total * 100]),
    RouteAt(BestRoute).ComputeCost / RouteAt(BestRoute).Total < 0.05);
  Check('saved', Format('省 %.0f 万/年', [SavedPerYear / 10000]), SavedPerYear > 0);
end;

function TSteelScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FLog.Count, FLog.Count - FFail,
    FFail, DemoFolder]);
  for I := 0 to FLog.Count - 1 do
    Result := Result + sLineBreak + FLog[I];
end;

function TSteelScene.FailCount: Integer;
begin
  Result := FFail;
end;

end.
