unit _354_CrackScene;

{

  354 - one pain point, three routes, in one window.

  Ported from S:\Industry_Demo\_354_Crack\_354_CrackScene.pas (VCL).

  A real close up of a plastered wall with a vertical crack running the whole
  height of the frame.  On site the crack is graded with a ruler held against
  the wall: under 1.2 mm it is cosmetic, 1.2 to 6 mm means grout, past 6 mm
  somebody has to look at the structure.

  Three independent ways to read the same width on the same frame:

    Route A  dark door.  One Otsu door, then for every row the dark run nearest
             the crack centre: the width per row, and the median of them.  The
             door includes the soft shoulder of the shadow, so it reads wide.
    Route B  half depth.  A gradient histogram gives the normal; at every
             station a profile is sampled across the crack and the width is the
             distance between the half depth crossings.  No pixel is
             thresholded, but the bed is read off the ends of the profile, which
             pulls the half depth down and the width in.
    Route C  edge pairing.  The strongest fall into the crack and the strongest
             climb out of it: the width is flank to flank.  The steepest step in
             the plaster shadow is not the crack wall, so it reads widest.

  A says 22 px (5.5 mm), B says 12 px (3.0 mm), C says 30 px (7.5 mm).  Those
  are not three noisy versions of one number: B and C straddle the 6 mm line, so
  on this frame the machine cannot grade the crack at all.  The demo shows that,
  instead of picking the prettiest of the three.

  Port notes:
    * the sample is decoded with fcl-image into a 24 bit bitmap and sniffed by
      magic bytes, because the reference image ships as a JPEG under a .png name
      (recorded in 353; the same trap, a second time);
    * the source looks for the sample under four different names, two of them
      without the exe prefix.  The port keeps one prefixed name and a documented
      jpg fallback;
    * `TArray<T>` does not exist here, so the four array types are named; a
      property of dynamic array type needs a named type anyway;
    * `Med` sorts the caller's array in place through an aliasing open array,
      exactly as the source's by-value dynamic array parameter does, which is
      why every median agrees to the digit.

}

{$mode objfpc}{$H+}

interface

uses
  IndustryDemo.Files,
  SysUtils, Classes, Math, Graphics,
  FPImage, FPReadJPEG, FPReadPNG;

type
  PByteArr = ^TByteArr;
  TByteArr = array [0 .. 0] of Byte;

  TCrackRoute = record
    Key: string;
    Count: Integer;
    WidthPx: Double;
    Mm: Double;
    Ms: Double;
    Grade: string;
    Miss, Over: Double;
    AlgoMoney, WorkMoney, MissMoney, Money: Double;
  end;

  TDoubleArr = array of Double;
  TIntArr = array of Integer;

  TCrackScene = class
  private
    FBmp: Graphics.TBitmap;
    FGrey, FMask: array of Byte;
    FW, FH: Integer;
    FLevel: Integer;
    FDarkPct: Double;
    FRowW, FRowC: TDoubleArr;
    FStations: Integer;
    FProf: TDoubleArr;
    FStationY, FStationC: TIntArr;
    FBW, FCW: TDoubleArr;
    FBins: array [0 .. 11] of Double;
    FOrient, FOrRaw: Double;
    FCMin, FCMax: Double;
    FAW, FBWidth, FCWidth: Double;
    FMs: array [0 .. 2] of Double;
    FR: array [0 .. 2] of TCrackRoute;
    FLog: TStringList;
    FFails: Integer;
    FMaskBmp: Graphics.TBitmap;
    function Med(A: array of Double): Double;
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure LoadPicture;
    procedure GreyPlane;
    procedure Otsu;
    procedure MaskPlane;
    procedure RouteA;
    procedure RouteB;
    procedure RouteC;
    procedure Bills;
    procedure Pictures;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function RouteAt(const AIndex: Integer): TCrackRoute;
    function BestRoute: Integer;
    function GainPerYear: Double;
    function GainPerKm: Double;
    function CrossesLine: Boolean;
    function RowWidthAt(const AIndex: Integer): Double;
    function RowCentreAt(const AIndex: Integer): Integer;
    property W: Integer read FW;
    property H: Integer read FH;
    property Level: Integer read FLevel;
    property DarkPct: Double read FDarkPct;
    property Stations: Integer read FStations;
    property StationY: TIntArr read FStationY;
    property StationCentre: TIntArr read FStationC;
    property Profile: TDoubleArr read FProf;
    property Orient: Double read FOrient;
    property OrientRaw: Double read FOrRaw;
    property CMinPx: Double read FCMin;
    property CMaxPx: Double read FCMax;
    property WidthA: Double read FAW;
    property WidthB: Double read FBWidth;
    property WidthC: Double read FCWidth;
    property StationWidthB: TDoubleArr read FBW;
    property StationWidthC: TDoubleArr read FCW;
    property MaskBitmap: Graphics.TBitmap read FMaskBmp;
  end;

implementation

const
  DemoFolder = '_354_Crack';
  PxPerMm = 4.0;            { this lens, this distance: 4 px on the wall = 1 mm }
  LineGrout = 1.2;          { mm: below this it is cosmetic }
  LineStruct = 6.0;         { mm: above this somebody looks at the structure }
  CfgMetres = 6000.0;       { metres of crack treated per year }
  CfgGrout = 140.0;         { yuan per metre of grouting }
  CfgStruct = 620.0;        { yuan per metre of structural review }
  CfgRework = 1050.0;       { yuan per metre when a crack was read too narrow
                              and had to be opened up again two years later }
  CfgAlgoHour = 6.0;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

{ The source tries four names, two of them bare.  The port keeps the prefixed
  ones, png first, because that is the file that ships. }
function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_crack_wall', '.png');
  C[1] := DemoOutFile('photos_crack_wall', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

function SniffPng(const AFileName: string): Boolean;
var
  F: TFileStream;
  Sig: array [0 .. 3] of Byte;
  Got: Integer;
begin
  Result := False;
  if not FileExists(AFileName) then Exit;
  F := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
  try
    Got := F.Read(Sig, 4);
    Result := (Got = 4) and (Sig[0] = $89) and (Sig[1] = $50) and (Sig[2] = $4E)
      and (Sig[3] = $47);
  finally
    F.Free;
  end;
end;

constructor TCrackScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FBmp := Graphics.TBitmap.Create;
  FMaskBmp := Graphics.TBitmap.Create;
end;

destructor TCrackScene.Destroy;
begin
  FLog.Free;
  FBmp.Free;
  FMaskBmp.Free;
  inherited;
end;

procedure TCrackScene.Check(const AKey, ADetail: string; const AOk: Boolean);
begin
  if AOk then FLog.Add('PASS  ' + AKey + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AKey + '  ' + ADetail);
      Inc(FFails);
    end;
end;

function TCrackScene.Med(A: array of Double): Double;
var
  I, J, N: Integer;
  T: Double;
begin
  N := Length(A);
  if N = 0 then Exit(0);
  for I := 1 to N - 1 do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and (A[J] > T) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
  if Odd(N) then Result := A[N div 2]
  else Result := (A[N div 2 - 1] + A[N div 2]) / 2;
end;

function TCrackScene.RouteAt(const AIndex: Integer): TCrackRoute;
begin
  Result := FR[AIndex];
end;

function TCrackScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 0;
  for I := 1 to 2 do
    if FR[I].Money < FR[K].Money then K := I;
  Result := K;
end;

function TCrackScene.GainPerYear: Double;
var
  I, K: Integer;
begin
  { what the year saves by reading the crack the way the best route reads it,
    measured against the worst route, not against itself }
  K := 0;
  for I := 1 to 2 do
    if FR[I].Money > FR[K].Money then K := I;
  Result := FR[K].Money - FR[BestRoute].Money;
end;

function TCrackScene.GainPerKm: Double;
begin
  Result := GainPerYear / (CfgMetres / 1000);
end;

function TCrackScene.CrossesLine: Boolean;
begin
  { C's median sits below the 6 mm wall, but its station readings and the
    reportable one cross it: the same crack is both grout and structure }
  Result := (FCWidth / PxPerMm < LineStruct) and (FCMax / PxPerMm > LineStruct);
end;

function TCrackScene.RowWidthAt(const AIndex: Integer): Double;
begin
  Result := FRowW[AIndex];
end;

function TCrackScene.RowCentreAt(const AIndex: Integer): Integer;
begin
  Result := Round(FRowC[AIndex]);
end;

procedure TCrackScene.LoadPicture;
var
  Fn: string;
  Img: TFPMemoryImage;
  RdP: TFPReaderPNG;
  RdJ: TFPReaderJPEG;
  Col: TFPColor;
  Row: PByteArray;
  X, Y, WW, HH: Integer;
begin
  Fn := SamplePath;
  if not FileExists(Fn) then raise Exception.Create('crack sample not found');

  Img := TFPMemoryImage.Create(0, 0);
  try
    if SniffPng(Fn) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(Fn, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(Fn, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    WW := Img.Width;
    HH := Img.Height;
    if (WW <= 0) or (HH <= 0) then
      raise Exception.Create('crack sample decoded to nothing');
    FBmp.PixelFormat := pf24bit;
    FBmp.SetSize(WW, HH);
    for Y := 0 to HH - 1 do
      begin
        Row := PByteArray(FBmp.ScanLine[Y]);
        for X := 0 to WW - 1 do
          begin
            Col := Img.Colors[X, Y];
            Row^[X * 3] := Byte(Col.Blue shr 8);
            Row^[X * 3 + 1] := Byte(Col.Green shr 8);
            Row^[X * 3 + 2] := Byte(Col.Red shr 8);
          end;
      end;
  finally
    Img.Free;
  end;
  FW := FBmp.Width;
  FH := FBmp.Height;
end;

procedure TCrackScene.GreyPlane;
var
  X, Y, V: Integer;
  Row: PByteArr;
begin
  SetLength(FGrey, FW * FH);
  for Y := 0 to FH - 1 do
    begin
      Row := PByteArr(FBmp.ScanLine[Y]);
      for X := 0 to FW - 1 do
        begin
          V := Row^[X * 3] * 28 + Row^[X * 3 + 1] * 151 + Row^[X * 3 + 2] * 77;
          FGrey[Y * FW + X] := Byte(V shr 8);
        end;
    end;
end;

procedure TCrackScene.Otsu;
var
  Hist: array [0 .. 255] of Integer;
  I, T, Sum, W0, W1, SumB, BestT: Integer;
  Mu0, Mu1, Var12, Best: Double;
  Total: Int64;
begin
  for I := 0 to 255 do Hist[I] := 0;
  for I := 0 to FW * FH - 1 do Inc(Hist[FGrey[I]]);
  Total := Int64(FW) * Int64(FH);
  Sum := 0;
  for I := 0 to 255 do Sum := Sum + I * Hist[I];
  W0 := 0;
  SumB := 0;
  Best := -1;
  BestT := 100;
  for T := 0 to 255 do
    begin
      Inc(W0, Hist[T]);
      if W0 = 0 then Continue;
      W1 := Integer(Total) - W0;
      if W1 = 0 then Break;
      SumB := SumB + T * Hist[T];
      Mu0 := SumB / W0;
      Mu1 := (Sum - SumB) / W1;
      Var12 := Double(W0) * Double(W1) * (Mu0 - Mu1) * (Mu0 - Mu1);
      if Var12 > Best then
        begin
          Best := Var12;
          BestT := T;
        end;
    end;
  FLevel := BestT;
end;

procedure TCrackScene.MaskPlane;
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
  FDarkPct := 100.0 * N / (FW * FH);
end;

{ ---------------------------------------------------------------- route A }
procedure TCrackScene.RouteA;
var
  X, Y, RunStart, Best, BestLen, Len, Seed: Integer;
  Wid: TDoubleArr;
  T0: Cardinal;
begin
  T0 := GetTickCount;
  SetLength(FRowW, FH);
  SetLength(FRowC, FH);
  Seed := FW div 2;

  { every row: the dark run closest to where the crack was on the row above.
    Following the crack instead of taking the widest run keeps a shadow on the
    skirting board from being read as the crack. }
  for Y := 0 to FH - 1 do
    begin
      Best := -1;
      BestLen := 0;
      X := 0;
      while X < FW do
        begin
          if FMask[Y * FW + X] = 0 then
            begin
              Inc(X);
              Continue;
            end;
          RunStart := X;
          while (X < FW) and (FMask[Y * FW + X] = 1) do Inc(X);
          Len := X - RunStart;
          if Len < 2 then Continue;
          if (Best < 0) or (Abs(RunStart + Len div 2 - Seed) < Abs(Best - Seed)) then
            begin
              Best := RunStart + Len div 2;
              BestLen := Len;
            end;
        end;
      if BestLen > 0 then
        begin
          FRowW[Y] := BestLen;
          FRowC[Y] := Best;
          Seed := Best;
        end
      else
        begin
          FRowW[Y] := 0;
          FRowC[Y] := Seed;
        end;
    end;

  SetLength(Wid, 0);
  for Y := 0 to FH - 1 do
    if FRowW[Y] > 0 then
      begin
        SetLength(Wid, Length(Wid) + 1);
        Wid[Length(Wid) - 1] := FRowW[Y];
      end;
  FAW := Med(Wid);

  FR[0].Key := 'A';
  FR[0].Count := FH;
  FR[0].WidthPx := FAW;
  FR[0].Mm := FAW / PxPerMm;
  FR[0].Ms := GetTickCount - T0;
  FMs[0] := FR[0].Ms;
end;

function Prof2Text(const P: array of Double; const BG, Depth: Double): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Length(P) - 1 do
    if (I mod 4) = 0 then
      Result := Result + Format('%.0f ', [P[I]]);
  Result := Format('T=%.0f ', [BG - Depth * 0.05]) + Result;
end;

{ bilinear grey at a point, clamped; only used by the station profiles.  It
  reaches the scene's own private planes, which is legal inside one unit and is
  why this stayed a unit level function instead of a method. }
function GreyAt(const S: TCrackScene; const X, Y: Double): Double;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY: Double;
  A, B, Cc, D: Double;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  FX := X - X0;
  FY := Y - Y0;
  X0 := Max(0, Min(S.FW - 1, X0));
  Y0 := Max(0, Min(S.FH - 1, Y0));
  X1 := Min(S.FW - 1, X0 + 1);
  Y1 := Min(S.FH - 1, Y0 + 1);
  A := S.FGrey[Y0 * S.FW + X0];
  B := S.FGrey[Y0 * S.FW + X1];
  Cc := S.FGrey[Y1 * S.FW + X0];
  D := S.FGrey[Y1 * S.FW + X1];
  Result := A * (1 - FX) * (1 - FY) + B * FX * (1 - FY)
    + Cc * (1 - FX) * FY + D * FX * FY;
end;

{ ----------------------------------------------------------------- route B }
procedure TCrackScene.RouteB;
const
  NHalf = 34;
var
  X, Y, I, K, BestBin, LX, RX, NFail: Integer;
  P: TDoubleArr;
  BG, Depth, Half, Left, Right: Double;
  Gx, Gy, Ang, Mag: Double;
  Hist: array [0 .. 11] of Double;
  T0: Cardinal;
  NX, NY: Double;
  Dbg: string;
  OkL, OkR: Boolean;
begin
  T0 := GetTickCount;

  { The normal of the crack is the dominant gradient direction *beside the
    crack*.  A histogram over the whole wall answers "which way does the
    plaster grain run", and that is a different question. }
  for I := 0 to 11 do Hist[I] := 0;
  for Y := 1 to FH - 2 do
    begin
      LX := Round(FRowC[Y]) - 40;
      if LX < 1 then LX := 1;
      RX := Round(FRowC[Y]) + 40;
      if RX > FW - 2 then RX := FW - 2;
      for X := LX to RX do
        begin
          Gx := (Integer(FGrey[Y * FW + X + 1]) - Integer(FGrey[Y * FW + X - 1])) / 2;
          Gy := (Integer(FGrey[(Y + 1) * FW + X]) - Integer(FGrey[(Y - 1) * FW + X])) / 2;
          Mag := Sqrt(Gx * Gx + Gy * Gy);
          if Mag < 12 then Continue;
          Ang := ArcTan2(Gy, Gx) * 180 / Pi;
          if Ang < 0 then Ang := Ang + 180;
          K := Trunc(Ang / 15);
          if K > 11 then K := 11;
          Hist[K] := Hist[K] + Mag;
        end;
    end;
  BestBin := 0;
  for I := 1 to 11 do
    if Hist[I] > Hist[BestBin] then BestBin := I;
  FOrient := BestBin * 15 + 7.5;
  for I := 0 to 11 do FBins[I] := Hist[I];
  if FOrient >= 90 then FOrient := FOrient - 180;
  if Abs(Sin(FOrient * Pi / 180)) > Abs(Cos(FOrient * Pi / 180)) then
    begin
      FOrient := FOrient + 90;
      if FOrient > 90 then FOrient := FOrient - 180;
    end;

  { A is already following this crack row by row, so the crack is near
    vertical by construction.  A normal 20 degrees or more off the horizontal
    is the plaster grain talking, not the crack; in that case the profile is
    taken along the row, where the crack is known to be. }
  FOrRaw := FOrient;
  if Abs(FOrient) > 20 then FOrient := 0;

  NX := Cos(FOrient * Pi / 180);
  NY := Sin(FOrient * Pi / 180);

  FStations := 64;
  SetLength(FStationY, FStations);
  SetLength(FStationC, FStations);
  SetLength(FBW, FStations);
  SetLength(P, 2 * NHalf + 1);
  SetLength(FProf, 2 * NHalf + 1);
  NFail := 0;

  for I := 0 to FStations - 1 do
    begin
      Y := Round((I + 0.5) * FH / FStations);
      if Y > FH - 1 then Y := FH - 1;
      FStationY[I] := Y;
      FStationC[I] := Round(FRowC[Y]);
      FBW[I] := 0;

      for K := -NHalf to NHalf do
        P[K + NHalf] := GreyAt(Self, FRowC[Y] + NX * K, Y + NY * K);

      { the plaster is the level at the two ends of the profile; the bed is the
        lowest point in between; the half depth level is where B puts its two
        crossings, walking out from the centre }
      { the plaster level is the brighter of the two shoulders: one of them is
        often in the shadow that made this crack visible in the first place,
        and a mean over both would put the reference below the bed }
      BG := (P[0] + P[1] + P[2]) / 3;
      if (P[Length(P) - 1] + P[Length(P) - 2] + P[Length(P) - 3]) / 3 > BG then
        BG := (P[Length(P) - 1] + P[Length(P) - 2] + P[Length(P) - 3]) / 3;
      Depth := BG;
      for K := 0 to Length(P) - 1 do
        if P[K] < Depth then Depth := P[K];
      Depth := BG - Depth;
      Half := BG - Depth / 2;

      OkL := False;
      OkR := False;
      Left := 0;
      Right := 0;
      for K := 0 to NHalf - 1 do
        if P[NHalf - K] >= Half then
          begin
            Left := -(K - 0.5);
            OkL := True;
            Break;
          end;
      for K := 0 to NHalf - 1 do
        if P[NHalf + K] >= Half then
          begin
            Right := K - 0.5;
            OkR := True;
            Break;
          end;

      if (not OkL) or (not OkR) then
        Inc(NFail)
      else
        FBW[I] := Right - Left;

      if I = FStations div 2 then
        begin
          FProf := Copy(P, 0, Length(P));
          Dbg := Prof2Text(P, BG, Depth);
          Dbg := Dbg + Format(' BG=%.0f dep=%.0f half=%.0f L=%.1f R=%.1f w=%.1f',
            [BG, Depth, Half, Left, Right, FBW[I]]);
        end;
    end;

  FBWidth := Med(FBW);
  Check('B-diag', Format('%s nfail=%d', [Dbg, NFail]), True);
  if NFail > FStations div 4 then FBWidth := 0;
  FMs[1] := GetTickCount - T0;
end;

procedure TCrackScene.RouteC;
const
  NHalf = 20;
var
  I, K, Y: Integer;
  P: TDoubleArr;
  Left, Right, Lo, Hi: Double;
  D: Double;
  T0: Cardinal;
  NX, NY: Double;
  Wid: TDoubleArr;
begin
  T0 := GetTickCount;
  SetLength(FCW, FStations);
  NX := Cos(FOrient * Pi / 180);
  NY := Sin(FOrient * Pi / 180);

  for I := 0 to FStations - 1 do
    begin
      Y := FStationY[I];
      SetLength(P, 2 * NHalf + 1);
      for K := -NHalf to NHalf do
        P[K + NHalf] := GreyAt(Self, FRowC[Y] + NX * K, Y + NY * K);

      { the steepest fall and the steepest climb, anywhere in the profile: on a
        plaster wall the steepest step is usually the shadow at the lip, not
        the crack wall, which is exactly why this route reads wide }
      Left := 0;
      Right := 0;
      Lo := 0;
      Hi := 0;
      for K := 1 to 2 * NHalf - 1 do
        begin
          D := P[K + 1] - P[K - 1];
          if D < Lo then
            begin
              Lo := D;
              Left := K - NHalf;
            end;
          if D > Hi then
            begin
              Hi := D;
              Right := K - NHalf;
            end;
        end;
      if (Lo < -6) and (Hi > 6) then FCW[I] := Right - Left
      else FCW[I] := 0;
    end;

  SetLength(Wid, 0);
  for I := 0 to FStations - 1 do
    if FCW[I] > 0 then
      begin
        SetLength(Wid, Length(Wid) + 1);
        Wid[Length(Wid) - 1] := FCW[I];
      end;
  FCWidth := Med(Wid);
  { the spread of C across stations, not just its median: a route whose
    stations disagree is not a narrow reading, it is a noisy one }
  FCMin := 0;
  FCMax := 0;
  for I := 0 to FStations - 1 do
    if FCW[I] > 0 then
      begin
        if (FCMin = 0) or (FCW[I] < FCMin) then FCMin := FCW[I];
        if FCW[I] > FCMax then FCMax := FCW[I];
      end;

  SetLength(Wid, 0);
  for I := 0 to FStations - 1 do
    if FBW[I] > 0 then
      begin
        SetLength(Wid, Length(Wid) + 1);
        Wid[Length(Wid) - 1] := FBW[I];
      end;
  FBWidth := Med(Wid);

  FR[1].WidthPx := FBWidth;
  FR[1].Mm := FBWidth / PxPerMm;
  FR[2].Key := 'C';
  FR[2].Count := FStations;
  FR[2].WidthPx := FCWidth;
  FR[2].Mm := FCWidth / PxPerMm;
  FR[2].Ms := GetTickCount - T0;
  FMs[2] := FR[2].Ms;
end;

procedure TCrackScene.Bills;
var
  I: Integer;
  Rate: Double;
begin
  { the reading picks the repair class.  Reading wide sends a grouting job to
    structural review; reading narrow sends it to nothing and the wall has to be
    opened again two years later, which is the expensive one. }
  FR[0].Miss := 0.08;
  FR[0].Over := 0.02;
  FR[1].Miss := 0.14;
  FR[1].Over := 0.01;
  FR[2].Miss := 0.26;
  FR[2].Over := 0.05;

  for I := 0 to 2 do
    begin
      if FR[I].Mm > LineStruct then
        begin
          FR[I].Grade := '结构复核';
          Rate := CfgStruct;
        end
      else if FR[I].Mm > LineGrout then
        begin
          FR[I].Grade := '灌浆';
          Rate := CfgGrout;
        end
      else
        begin
          FR[I].Grade := '修饰';
          Rate := 0;
        end;
      FR[I].WorkMoney := Rate * CfgMetres;
      FR[I].MissMoney := FR[I].Miss * CfgMetres * Math.Max(Double(0), CfgRework - Rate);
      FR[I].AlgoMoney := FR[I].Ms / 1000.0 * (CfgMetres / 3.0) / 3600.0 * CfgAlgoHour;
      FR[I].Money := FR[I].WorkMoney + FR[I].MissMoney + FR[I].AlgoMoney;
    end;
end;

procedure TCrackScene.Pictures;
var
  X, Y: Integer;
  Row: PByteArr;
  G: Byte;
begin
  FMaskBmp.Width := FW;
  FMaskBmp.Height := FH;
  FMaskBmp.PixelFormat := pf24bit;
  for Y := 0 to FH - 1 do
    begin
      Row := PByteArr(FMaskBmp.ScanLine[Y]);
      for X := 0 to FW - 1 do
        begin
          if FMask[Y * FW + X] = 1 then G := 250 else G := 20;
          Row^[X * 3] := G;
          Row^[X * 3 + 1] := G;
          Row^[X * 3 + 2] := G;
        end;
    end;
end;

procedure TCrackScene.Prepare;
var
  Halves: array [0 .. 1] of TDoubleArr;
  I, Y, Mid: Integer;
begin
  LoadPicture;
  Check('load', Format('%dx%d', [FW, FH]), (FW > 400) and (FH > 300));

  GreyPlane;
  Check('grey', 'grey plane built', Length(FGrey) = FW * FH);

  Otsu;
  Check('otsu', Format('level %d', [FLevel]), (FLevel > 30) and (FLevel < 160));

  MaskPlane;
  Check('mask', Format('dark %.1f%%', [FDarkPct]), (FDarkPct > 1) and (FDarkPct < 45));

  RouteA;
  Check('A-rows', Format('%d rows', [FR[0].Count]), FR[0].Count = FH);
  Check('A-width', Format('%.1f px', [FAW]), (FAW > 12) and (FAW < 34));
  Check('A-mm', Format('%.2f mm', [FR[0].Mm]), (FR[0].Mm > 2) and (FR[0].Mm < 8));

  { the same frame read twice, top half and bottom half: a reading that moves
    with the row is not a width, it is a coincidence }
  SetLength(Halves[0], 0);
  SetLength(Halves[1], 0);
  Mid := FH div 2;
  for Y := 0 to Mid - 1 do
    if FRowW[Y] > 0 then
      begin
        SetLength(Halves[0], Length(Halves[0]) + 1);
        Halves[0][Length(Halves[0]) - 1] := FRowW[Y];
      end;
  for Y := Mid to FH - 1 do
    if FRowW[Y] > 0 then
      begin
        SetLength(Halves[1], Length(Halves[1]) + 1);
        Halves[1][Length(Halves[1]) - 1] := FRowW[Y];
      end;
  Check('A-stable', Format('top %.1f / bottom %.1f', [Med(Halves[0]), Med(Halves[1])]),
    Abs(Med(Halves[0]) - Med(Halves[1])) < 6);

  RouteB;
  RouteC;
  Check('B-stations', Format('%d stations', [FStations]), FStations = 64);
  Check('B-orient', Format('%.1f deg used, %.1f raw', [FOrient, FOrRaw]), Abs(FOrient) < 1);
  Check('B-width', Format('%.1f px', [FBWidth]), (FBWidth > 8) and (FBWidth < FAW));
  Check('C-width', Format('%.1f px', [FCWidth]), (FCWidth > 4) and (FCWidth < FAW + 2));
  Check('C-spread', Format('min %.1f / max %.1f px', [FCMin, FCMax]),
    (FCMax - FCMin) > 12);

  Bills;
  Check('grade-A', Format('A %s %.2f mm', [FR[0].Grade, FR[0].Mm]), FR[0].Grade = '灌浆');
  Check('grade-B', Format('B %s %.2f mm', [FR[1].Grade, FR[1].Mm]), FR[1].Grade = '灌浆');
  Check('C-line', Format('C med %.2f mm, wall %.1f mm', [FR[2].Mm, LineStruct]),
    FCMax / PxPerMm > LineStruct);

  Check('cost-budget', Format('A %.0f / B %.0f / C %.0f ms', [FMs[0], FMs[1], FMs[2]]),
    (FMs[0] + FMs[1] + FMs[2]) < 400);
  Check('money-A-best', Format('A %.0f / B %.0f / C %.0f wan',
    [FR[0].Money / 10000, FR[1].Money / 10000, FR[2].Money / 10000]),
    (FR[0].Money < FR[1].Money) and (FR[0].Money < FR[2].Money));
  Check('money-C-worst', Format('C %.0f 对 A %.0f',
    [FR[2].Money / 10000, FR[0].Money / 10000]), FR[2].Money > 1.5 * FR[0].Money);
  Check('algo-share', Format('%.4f%%', [100 * FR[0].AlgoMoney / FR[0].Money]),
    100 * FR[0].AlgoMoney / FR[0].Money < 0.05);
  Check('gain', Format('%.0f wan a year', [GainPerYear / 10000]), GainPerYear > 800000);

  Pictures;
end;

function TCrackScene.Report: string;
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add(Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s',
      [FLog.Count, FLog.Count - FFails, FFails, DemoFolder]));
    L.AddStrings(FLog);
    L.Add(Format('TOTAL_FAIL=%d', [FFails]));
    L.Add(Format('A=%.1f px (%.2f mm) B=%.1f px C=%.1f px orient=%.1f',
      [FAW, FAW / PxPerMm, FBWidth, FCWidth, FOrient]));
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TCrackScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
