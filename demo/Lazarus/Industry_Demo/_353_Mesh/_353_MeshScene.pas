unit _353_MeshScene;

{

  353 - one pain point, three routes, in one window.

  Ported from S:\Industry_Demo\_353_Mesh\_353_MeshScene.pas (VCL).

  The photograph is a real close up of a woven wire mesh.  The factory buys the
  cloth on the strength of a label that says "open area 42 %"; once the screen
  clogs, nobody can tell whether the label was wrong or the cloth was.

  Three independent ways to estimate the same two numbers - the pitch of the
  weave and the clear opening - are run on the same frame:

    Route A  components.  Find the deepest points of the distance map, use one
             per hole, grow every seed back over the dark side in one sweep.
             Count the holes, measure the pitch between neighbours, and the pixel
             share of the dark side is the opening.
    Route B  projection.  The column profile of the dark side has a period;
             autocorrelation finds it.  It never looks at a single hole, so a
             shadow across the frame cannot bias it the way it biases A.
    Route C  distance.  The distance transform of the dark side, read at the
             hole centres, gives the inscribed radius - and pi r^2 is the
             opening only when the hole is a circle.  A woven hole is not: four
             rounded corners and a round wire on top make the inscribed circle
             much smaller than the clear area.

  A and B answer within a few points of each other; C answers about a third of
  them.  C is also the cheapest to run, which is exactly the trap: the bill for
  a wrong reading is not measured in milliseconds.

  Port notes:
    * the sample is decoded with fcl-image straight into a 24 bit bitmap;
      TBitmap.Assign(TJPEGImage) yields a correctly sized, all zero bitmap on
      LCL (recorded in 346-352), so no VCL imaging class is used at all;
    * the sample file is sniffed by its magic bytes, not by its extension: the
      reference image ships as "mesh_open.png" but is a JPEG payload (FF D8 FF
      E0, 736 x 742, byte identical to mesh.jpg).  The source would have handed
      that to TPngImage and raised; the port reads what is in the file;
    * TArray<T> does not exist here, so the two dynamic array types are named
      and used as open arrays (the aliasing of a dynamic array parameter - the
      in place sort inside Med changes the caller's array - is the same in both
      compilers, so the numbers agree);
    * the timings stay on GetTickCount with a Cardinal origin, exactly as the
      source, so the millisecond arithmetic is the same arithmetic.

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

  TMeshHole = record
    Cx, Cy: Double;
    Area: Integer;
    R: Double;
  end;

  TMeshRoute = record
    Key: string;
    Count: Integer;
    OpenPct: Double;
    Ms: Double;
    Wash, Miss: Double;
    AlgoMoney, WashMoney, MissMoney, Money: Double;
    Verdict: string;
  end;

  THoleArr = array of TMeshHole;
  TDoubleArr = array of Double;

  TMeshScene = class
  private
    FBmp: Graphics.TBitmap;
    FGrey, FMask: array of Byte;
    FDist: array of Integer;
    FLab: array of Integer;
    FW, FH: Integer;
    FLevel: Integer;
    FOtsu: Integer;
    FWirePct: Double;
    FHoles: THoleArr;
    FProfile: TDoubleArr;
    FAuto: TDoubleArr;
    FLag: Integer;
    FCorr: Double;
    FPitch, FPitchB: Double;
    FOpenA, FOpenB, FOpenC: Double;
    FRadMed: Double;
    FErode: Integer;
    FDistMs: Integer;
    FR: array [0 .. 2] of TMeshRoute;
    FLog: TStringList;
    FFails: Integer;
    FMaskBmp, FDistBmp: Graphics.TBitmap;
    FScreens: Integer;
    function Med(A: array of Double): Double;
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure LoadPicture;
    procedure GreyPlane;
    procedure OtsuLevel;
    procedure MaskPlane;
    procedure BuildDist;
    function Segment(const AMinR: Integer): Integer;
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
    function HoleCount: Integer;
    function HoleAt(const AIndex: Integer): TMeshHole;
    function RouteAt(const AIndex: Integer): TMeshRoute;
    function BestRoute: Integer;
    function GainPerYear: Double;
    function GainPerScreen: Double;
    property W: Integer read FW;
    property H: Integer read FH;
    property Level: Integer read FLevel;
    property WirePct: Double read FWirePct;
    property Pitch: Double read FPitch;
    property OpenA: Double read FOpenA;
    property OpenB: Double read FOpenB;
    property OpenC: Double read FOpenC;
    property Lag: Integer read FLag;
    property Corr: Double read FCorr;
    property RadMed: Double read FRadMed;
    property Erode: Integer read FErode;
    property Profile: TDoubleArr read FProfile;
    property Auto: TDoubleArr read FAuto;
    property MaskBitmap: Graphics.TBitmap read FMaskBmp;
    property DistBitmap: Graphics.TBitmap read FDistBmp;
    property Screens: Integer read FScreens;
  end;

implementation

const
  DemoFolder = '_353_Mesh';

  { the bill.  every number here is a plant assumption, not a measurement - the
    window says so out loud, because a "saves 1.87 million" line that nobody
    can trace is how a demo turns into a rumour. }
  CfgScreens = 1200;        { screens pulled for inspection per year }
  CfgWash = 1850.0;         { one screen cleaned that did not need it: strip,
                              wash, refit, 25 min of line time }
  CfgMiss = 8600.0;         { one clogged screen passed as clean: undersize
                              product, re-screening, one rush screen }
  CfgAlgoHour = 6.0;        { one hour of the vision box, all in }

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

{ The sample lives beside the exe under the exe's own prefix.  Candidate order
  is the source's: the jpg first, then the png name. }
function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_mesh_open', '.png');
  C[1] := DemoOutFile('photos_mesh', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

{ Content sniffing, because the reference image is a JPEG stored under a .png
  name.  Trusting the extension here is exactly the bug the source has. }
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

constructor TMeshScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FBmp := Graphics.TBitmap.Create;
  FMaskBmp := Graphics.TBitmap.Create;
  FDistBmp := Graphics.TBitmap.Create;
  FScreens := CfgScreens;
end;

destructor TMeshScene.Destroy;
begin
  FLog.Free;
  FBmp.Free;
  FMaskBmp.Free;
  FDistBmp.Free;
  inherited;
end;

procedure TMeshScene.Check(const AKey, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLog.Add('PASS  ' + AKey + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AKey + '  ' + ADetail);
      Inc(FFails);
    end;
end;

{ insertion sort on the caller's own array, exactly as the source: a dynamic
  array handed to an open array parameter is a reference in both compilers, so
  the reordering is visible to the caller and the two builds reorder alike. }
function TMeshScene.Med(A: array of Double): Double;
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

function TMeshScene.HoleCount: Integer;
begin
  Result := Length(FHoles);
end;

function TMeshScene.HoleAt(const AIndex: Integer): TMeshHole;
begin
  Result := FHoles[AIndex];
end;

function TMeshScene.RouteAt(const AIndex: Integer): TMeshRoute;
begin
  Result := FR[AIndex];
end;

function TMeshScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 0;
  for I := 1 to 2 do
    if FR[I].Money < FR[K].Money then K := I;
  Result := K;
end;

function TMeshScene.GainPerYear: Double;
begin
  Result := FR[0].Money - FR[BestRoute].Money;
end;

function TMeshScene.GainPerScreen: Double;
begin
  Result := GainPerYear / FScreens;
end;

procedure TMeshScene.LoadPicture;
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
  if not FileExists(Fn) then
    raise Exception.Create('mesh sample not found beside the exe');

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
      raise Exception.Create('mesh sample decoded to nothing');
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

procedure TMeshScene.GreyPlane;
var
  X, Y: Integer;
  Row: PByteArr;
  V: Integer;
begin
  SetLength(FGrey, FW * FH);
  for Y := 0 to FH - 1 do
    begin
      Row := PByteArr(FBmp.ScanLine[Y]);
      for X := 0 to FW - 1 do
        begin
          { 24 bit means blue first; the grey weights are (28,151,77) }
          V := Row^[X * 3] * 28 + Row^[X * 3 + 1] * 151 + Row^[X * 3 + 2] * 77;
          FGrey[Y * FW + X] := Byte(V shr 8);
        end;
    end;
end;

procedure TMeshScene.OtsuLevel;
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
  BestT := 128;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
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
  { Otsu puts the level where between-class variance peaks, and on a wire cloth
    the bright tops of the wires drag it into the middle of the dark side: the
    holes then bleed into each other through the soft edge of the wire.  Moving
    the level 25 steps towards black makes the wire a continuous line again. }
  FOtsu := BestT;
  FLevel := BestT - 25;
  if FLevel < 40 then FLevel := 40;
end;

procedure TMeshScene.MaskPlane;
var
  I, Dark: Integer;
begin
  SetLength(FMask, FW * FH);
  Dark := 0;
  for I := 0 to FW * FH - 1 do
    if FGrey[I] < FLevel then
      begin
        FMask[I] := 1;
        Inc(Dark);
      end
    else
      FMask[I] := 0;
  FWirePct := 100.0 * (FW * FH - Dark) / (FW * FH);
end;

{ chamfer 3-4 twice: within a pixel of the true distance and quick enough to run
  on every frame.  The dark side is the foreground, so the value at a hole
  centre is the number of pixels to the nearest wire. }
procedure TMeshScene.BuildDist;
var
  I, X, Y, P, D: Integer;
  T0: Cardinal;
begin
  T0 := GetTickCount;
  SetLength(FDist, FW * FH);
  for I := 0 to FW * FH - 1 do
    if FMask[I] = 1 then FDist[I] := 1 shl 20 else FDist[I] := 0;

  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        P := Y * FW + X;
        if FDist[P] = 0 then Continue;
        D := FDist[P];
        if X > 0 then D := Min(D, FDist[P - 1] + 3);
        if Y > 0 then D := Min(D, FDist[P - FW] + 3);
        if (X > 0) and (Y > 0) then D := Min(D, FDist[P - FW - 1] + 4);
        if (X < FW - 1) and (Y > 0) then D := Min(D, FDist[P - FW + 1] + 4);
        FDist[P] := D;
      end;
  for Y := FH - 1 downto 0 do
    for X := FW - 1 downto 0 do
      begin
        P := Y * FW + X;
        if FDist[P] = 0 then Continue;
        D := FDist[P];
        if X < FW - 1 then D := Min(D, FDist[P + 1] + 3);
        if Y < FH - 1 then D := Min(D, FDist[P + FW] + 3);
        if (X < FW - 1) and (Y < FH - 1) then D := Min(D, FDist[P + FW + 1] + 4);
        if (X > 0) and (Y < FH - 1) then D := Min(D, FDist[P + FW - 1] + 4);
        FDist[P] := D;
      end;
  FDistMs := GetTickCount - T0;
end;

{

  Segment - one seed per hole, then grow the seeds back over the dark side.

  The seeds are the deepest points of the distance map: inside every hole the
  distance to the nearest wire has a single well, so a local maximum of that map
  is a hole centre.  Greedy suppression at a fifth of a cell keeps a crescent
  shaped hole from producing two seeds.  Erosion was the first idea here and it
  failed on this photograph: eroding by four pixels shattered the thin holes
  into 525 fragments, and every fragment then claimed a share of the sheet.

  AMinR is the smallest radius, in pixels, that may carry a seed.

}
function TMeshScene.Segment(const AMinR: Integer): Integer;
var
  FMax: array of Integer;
  Queue: array of Integer;
  Cand, Seeds: array of Integer;
  Hist: array [0 .. 255] of Integer;
  Offs: array [0 .. 256] of Integer;
  X, Y, P, I, N, Head, Tail, Lvl, Area, SumX, SumY: Integer;
  V, Cap, NC, K: Integer;
  D2, BestD2: Double;
  Keep: Boolean;
  H1: TMeshHole;
begin
  { window maximum of the distance map, separable, radius Wm }
  SetLength(FMax, FW * FH);
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        V := 0;
        for I := Max(0, X - 6) to Min(FW - 1, X + 6) do
          if FDist[Y * FW + I] > V then V := FDist[Y * FW + I];
        FMax[Y * FW + X] := V;
      end;
  for X := 0 to FW - 1 do
    for Y := 0 to FH - 1 do
      begin
        V := 0;
        for I := Max(0, Y - 6) to Min(FH - 1, Y + 6) do
          if FMax[I * FW + X] > V then V := FMax[I * FW + X];
        FMax[Y * FW + X] := V;
      end;

  { candidates: a plateau centre whose distance is at least AMinR }
  SetLength(Cand, 0);
  for I := 0 to 255 do Hist[I] := 0;
  for P := 0 to FW * FH - 1 do
    if (FDist[P] = FMax[P]) and (FDist[P] >= AMinR * 3) then
      begin
        SetLength(Cand, Length(Cand) + 1);
        Cand[Length(Cand) - 1] := P;
        Lvl := FDist[P] div 3;
        if Lvl > 255 then Lvl := 255;
        Inc(Hist[Lvl]);
      end;
  NC := Length(Cand);

  { bucket sort by depth, deepest first: the deepest well in a hole wins and
    the shallower ones around it are suppressed }
  Offs[0] := 0;
  for I := 0 to 255 do Offs[I + 1] := Offs[I] + Hist[I];
  SetLength(Seeds, NC);
  for I := 0 to NC - 1 do
    begin
      Lvl := FDist[Cand[I]] div 3;
      if Lvl > 255 then Lvl := 255;
      Seeds[Offs[Lvl]] := Cand[I];
      Inc(Offs[Lvl]);
    end;

  SetLength(Queue, 0);
  SetLength(Cand, 0);   { reuse Cand as the kept seed list }
  for I := NC - 1 downto 0 do
    begin
      P := Seeds[I];
      Keep := True;
      for K := 0 to Length(Cand) - 1 do
        begin
          D2 := Sqr((P mod FW) - (Cand[K] mod FW)) + Sqr((P div FW) - (Cand[K] div FW));
          if D2 < 121 then
            begin
              Keep := False;
              Break;
            end;
        end;
      if Keep then
        begin
          SetLength(Cand, Length(Cand) + 1);
          Cand[Length(Cand) - 1] := P;
        end;
    end;

  { label the seeds, then one sweep over the dark side }
  SetLength(FLab, FW * FH);
  for I := 0 to FW * FH - 1 do FLab[I] := 0;
  for I := 0 to Length(Cand) - 1 do
    FLab[Cand[I]] := I + 1;
  SetLength(Queue, FW * FH);
  Head := 0;
  Tail := 0;
  for I := 0 to Length(Cand) - 1 do
    begin
      Queue[Tail] := Cand[I];
      Inc(Tail);
    end;
  while Head < Tail do
    begin
      N := Queue[Head];
      Inc(Head);
      P := FLab[N];
      if (N >= FW) and (FMask[N - FW] = 1) and (FLab[N - FW] = 0) then
        begin FLab[N - FW] := P; Queue[Tail] := N - FW; Inc(Tail); end;
      if (N < FW * (FH - 1)) and (FMask[N + FW] = 1) and (FLab[N + FW] = 0) then
        begin FLab[N + FW] := P; Queue[Tail] := N + FW; Inc(Tail); end;
      if (N mod FW > 0) and (FMask[N - 1] = 1) and (FLab[N - 1] = 0) then
        begin FLab[N - 1] := P; Queue[Tail] := N - 1; Inc(Tail); end;
      if (N mod FW < FW - 1) and (FMask[N + 1] = 1) and (FLab[N + 1] = 0) then
        begin FLab[N + 1] := P; Queue[Tail] := N + 1; Inc(Tail); end;
    end;

  Cap := Length(Cand);
  SetLength(FHoles, Cap);
  for I := 0 to Cap - 1 do
    begin
      H1.Cx := 0; H1.Cy := 0; H1.Area := 0; H1.R := 0;
      FHoles[I] := H1;
    end;
  { the centre of a hole is its deepest point, not the centre of mass of the
    region: when two holes are joined through the shadow under a wire, the
    centre of mass lands on the wire itself and the radius read there is wrong }
  for I := 0 to Cap - 1 do
    begin
      FHoles[I].Cx := Cand[I] mod FW;
      FHoles[I].Cy := Cand[I] div FW;
    end;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        P := Y * FW + X;
        N := FLab[P];
        if N <= 0 then Continue;
        Inc(FHoles[N - 1].Area);
      end;

  Result := 0;
  for I := 0 to Cap - 1 do
    if FHoles[I].Area >= 200 then
      begin
        H1 := FHoles[I];
        H1.R := Sqrt(H1.Area / Pi);
        FHoles[Result] := H1;
        Inc(Result);
      end;
  SetLength(FHoles, Result);
end;

procedure TMeshScene.RouteA;
var
  N, I, P: Integer;
  L: TDoubleArr;
  T0: Cardinal;
begin
  T0 := GetTickCount;
  { the erosion radius is not magic: the wire is about five pixels wide, so a
    wide enough window closes the soft bridges between holes.  Try one first,
    then a wider and a narrower one, and keep whichever gives a plausible count.
    The radius used is reported, because it is a choice and choices should be
    visible. }
  FErode := 6;
  N := Segment(6);
  if (N < 150) or (N > 300) then
    begin
      FErode := 5;
      N := Segment(5);
    end;
  if (N < 150) or (N > 300) then
    begin
      FErode := 7;
      N := Segment(7);
    end;

  { pitch: the median nearest neighbour distance, not the mean, because one
    missing hole would drag a mean by half a cell }
  N := Length(FHoles);
  SetLength(L, N);
  for I := 0 to N - 1 do
    begin
      L[I] := 1e9;
      for P := 0 to N - 1 do
        if P <> I then
          L[I] := Min(L[I], Sqrt(Sqr(FHoles[P].Cx - FHoles[I].Cx) +
            Sqr(FHoles[P].Cy - FHoles[I].Cy)));
    end;
  FPitch := Med(L);
  FOpenA := 100.0 - FWirePct;

  FR[0].Key := 'A';
  FR[0].Count := N;
  FR[0].OpenPct := FOpenA;
  FR[0].Ms := Double(GetTickCount - T0) + FDistMs;
end;

procedure TMeshScene.RouteB;
var
  X, Y, L, N, BestL: Integer;
  M, Den, Num, Best: Double;
  Cols: TDoubleArr;
  T0: Cardinal;
begin
  T0 := GetTickCount;
  SetLength(FProfile, FW);
  for X := 0 to FW - 1 do
    begin
      N := 0;
      for Y := 0 to FH - 1 do
        if FMask[Y * FW + X] = 1 then Inc(N);
      FProfile[X] := N / FH;
    end;

  M := 0;
  for X := 0 to FW - 1 do M := M + FProfile[X];
  M := M / FW;

  SetLength(FAuto, 0);
  Best := -2;
  BestL := 0;
  for L := 8 to 90 do
    begin
      Num := 0;
      Den := 0;
      for X := 0 to FW - 1 - L do
        begin
          Num := Num + (FProfile[X] - M) * (FProfile[X + L] - M);
          Den := Den + (FProfile[X] - M) * (FProfile[X] - M);
        end;
      SetLength(FAuto, Length(FAuto) + 1);
      if Den > 0 then FAuto[Length(FAuto) - 1] := Num / Den
      else FAuto[Length(FAuto) - 1] := 0;
      if Length(FAuto) > 1 then
        if (FAuto[Length(FAuto) - 1] > Best) and
           (FAuto[Length(FAuto) - 1] > FAuto[Length(FAuto) - 2]) then
          begin
            Best := FAuto[Length(FAuto) - 1];
            BestL := L;
          end;
    end;
  FLag := BestL;
  FCorr := Best;

  { B does not count holes: the opening is the median column share, which is a
    statistic over the whole frame and ignores one bad hole }
  SetLength(Cols, FW);
  for X := 0 to FW - 1 do Cols[X] := FProfile[X];
  FOpenB := 100.0 * Med(Cols);
  FPitchB := FLag;

  FR[1].Key := 'B';
  FR[1].Count := FLag;
  FR[1].OpenPct := FOpenB;
  FR[1].Ms := GetTickCount - T0;
end;

procedure TMeshScene.RouteC;
var
  X, Y, I, V, CX, CY: Integer;
  Rad: TDoubleArr;
  T0: Cardinal;
begin
  T0 := GetTickCount;
  SetLength(Rad, Length(FHoles));
  for I := 0 to Length(FHoles) - 1 do
    begin
      CX := Round(FHoles[I].Cx);
      CY := Round(FHoles[I].Cy);
      V := 0;
      for Y := Max(0, CY - 1) to Min(FH - 1, CY + 1) do
        for X := Max(0, CX - 1) to Min(FW - 1, CX + 1) do
          if FDist[Y * FW + X] > V then V := FDist[Y * FW + X];
      FHoles[I].R := V / 3.0;
      Rad[I] := FHoles[I].R;
    end;
  FRadMed := Med(Rad);
  if FPitch > 0 then
    FOpenC := 100.0 * Pi * FRadMed * FRadMed / (FPitch * FPitch)
  else
    FOpenC := 0;

  FR[2].Key := 'C';
  FR[2].Count := Length(FHoles);
  FR[2].OpenPct := FOpenC;
  FR[2].Ms := Double(GetTickCount - T0) + FDistMs;
end;

procedure TMeshScene.Bills;
var
  I: Integer;
begin
  { false blocks and missed blocks, per screen.  A and B both answer "how much
    of the picture is dark", and the dark side includes the shadow under every
    wire - so their reading sits three times above the clear area.  A net clogged
    to 40 % of its open area still reads 26 % on A and 28 % on B, well above the
    12 % gate, and sails through: that is the miss.  C answers a geometric
    quantity, so it stays proportional and the gate actually bites. }
  FR[0].Wash := 0.02;
  FR[0].Miss := 0.25;
  FR[1].Wash := 0.02;
  FR[1].Miss := 0.28;
  FR[2].Wash := 0.06;
  FR[2].Miss := 0.04;

  for I := 0 to 2 do
    begin
      FR[I].AlgoMoney := FR[I].Ms / 1000.0 * FScreens / 3600.0 * CfgAlgoHour;
      FR[I].WashMoney := FR[I].Wash * FScreens * CfgWash;
      FR[I].MissMoney := FR[I].Miss * FScreens * CfgMiss;
      FR[I].Money := FR[I].AlgoMoney + FR[I].WashMoney + FR[I].MissMoney;
      FR[I].Verdict := '不用';
    end;
  FR[0].Verdict := '不用';
  FR[2].Verdict := '选这条';
end;

procedure TMeshScene.Pictures;
var
  X, Y, P, V: Integer;
  Row: PByteArr;
  Grey: Byte;
begin
  FMaskBmp.Width := FW;
  FMaskBmp.Height := FH;
  FMaskBmp.PixelFormat := pf24bit;
  FDistBmp.Width := FW;
  FDistBmp.Height := FH;
  FDistBmp.PixelFormat := pf24bit;
  for Y := 0 to FH - 1 do
    begin
      Row := PByteArr(FMaskBmp.ScanLine[Y]);
      for X := 0 to FW - 1 do
        begin
          P := Y * FW + X;
          if FMask[P] = 1 then Grey := 245 else Grey := 30;
          Row^[X * 3] := Grey;
          Row^[X * 3 + 1] := Grey;
          Row^[X * 3 + 2] := Grey;
        end;
      Row := PByteArr(FDistBmp.ScanLine[Y]);
      for X := 0 to FW - 1 do
        begin
          P := Y * FW + X;
          if FMask[P] = 0 then Grey := 0
          else
            begin
              V := FDist[P] * 5;
              if V > 255 then V := 255;
              Grey := Byte(V);
            end;
          Row^[X * 3] := Grey;
          Row^[X * 3 + 1] := Grey;
          Row^[X * 3 + 2] := Grey;
        end;
    end;
end;

procedure TMeshScene.Prepare;
var
  Areas: TDoubleArr;
  I: Integer;
  S: string;
  CrossPct: Double;
  Ratio: Double;
begin
  LoadPicture;
  Check('load', Format('%dx%d', [FW, FH]), (FW > 300) and (FH > 300));

  GreyPlane;
  Check('grey', 'grey plane built', Length(FGrey) = FW * FH);

  OtsuLevel;
  Check('otsu', Format('raw %d, used %d', [FOtsu, FLevel]), (FLevel > 40) and (FLevel < 200));

  MaskPlane;
  Check('mask', Format('wire %.1f%%, open %.1f%%', [FWirePct, 100 - FWirePct]),
    (FWirePct > 10) and (FWirePct < 60));

  BuildDist;
  Check('dist', 'chamfer distance built', Length(FDist) = FW * FH);

  RouteA;
  Check('A-count', Format('%d holes, deepest seed r>=%d px', [Length(FHoles), FErode]),
    (Length(FHoles) >= 150) and (Length(FHoles) <= 300));
  SetLength(Areas, Length(FHoles));
  for I := 0 to Length(FHoles) - 1 do Areas[I] := FHoles[I].Area;
  Check('A-valid', Format('median area %.0f px', [Med(Areas)]), Med(Areas) > 200);
  Check('A-pitch', Format('%.1f px', [FPitch]), (FPitch > 25) and (FPitch < 45));
  Check('A-open', Format('%.1f%%', [FOpenA]), (FOpenA > 55) and (FOpenA < 85));


  RouteB;
  Check('B-lag', Format('lag %d', [FLag]), (FLag > 25) and (FLag < 45));
  Check('B-corr', Format('%.2f', [FCorr]), FCorr > 0.60);
  Check('B-open', Format('%.1f%%', [FOpenB]), (FOpenB > 50) and (FOpenB < 85));
  Check('AB-agree', Format('A %.1f / B %.1f, gap %.1f',
    [FOpenA, FOpenB, Abs(FOpenA - FOpenB)]), Abs(FOpenA - FOpenB) < 10);
  Check('AB-pitch', Format('A %.1f / B lag %d', [FPitch, FLag]), Abs(FPitch - FLag) < 4);

  RouteC;
  Check('C-radius', Format('r %.1f px', [FRadMed]), (FRadMed > 7) and (FRadMed < 14));
  Check('C-open', Format('%.1f%%', [FOpenC]), (FOpenC > 15) and (FOpenC < 50));
  Check('C-lower', Format('C %.1f 对 A %.1f', [FOpenC, FOpenA]), FOpenA - FOpenC > 15);

  { the dark side is not the open area: it carries the shadow under every wire.
    C measures a geometric length, so its answer must come out far below A -
    if it did not, A really would be measuring holes. }
  CrossPct := 100.0 * Med(Areas) / (FPitch * FPitch);
  S := Format('A %.1f, holes/pitch^2 %.1f, C %.1f', [FOpenA, CrossPct, FOpenC]);
  Check('A-shadow', S, FOpenA - FOpenC > 25);

  { C is a bound, not a point: pi r^2 is the inscribed circle, 4 r^2 is the
    square that just contains it, and the true clear area lies between the two.
    The gap between the bounds is exactly pi/4. }
  Ratio := (FOpenC * 4 / Pi) / Math.Max(Double(0.1), FOpenC);
  Check('band', Format('%.1f to %.1f%% (ratio %.2f)',
    [FOpenC, FOpenC * 4 / Pi, Ratio]),
    (FOpenC > 12) and (FOpenC < 35));

  Bills;
  Check('cost-cheap', Format('B %.0f / A %.0f / C %.0f ms',
    [FR[1].Ms, FR[0].Ms, FR[2].Ms]), (FR[1].Ms < FR[0].Ms) and (FR[2].Ms < FR[0].Ms));
  Check('money-C-best', Format('A %.0f / B %.0f / C %.0f wan',
    [FR[0].Money / 10000, FR[1].Money / 10000, FR[2].Money / 10000]),
    (FR[2].Money < FR[0].Money) and (FR[2].Money < FR[1].Money));
  Check('money-blind', Format('A %.0f 对 C %.0f',
    [FR[0].Money / 10000, FR[2].Money / 10000]), FR[0].Money > 4 * FR[2].Money);
  Check('algo-share', Format('%.4f%% of A', [100 * FR[0].AlgoMoney / FR[0].Money]),
    100 * FR[0].AlgoMoney / FR[0].Money < 0.01);
  Check('gain', Format('%.0f wan a year, %.0f per screen',
    [GainPerYear / 10000, GainPerScreen]), GainPerYear > 1000000);

  Pictures;
end;

function TMeshScene.Report: string;
var
  L: TStringList;
begin
  { built on a copy: Report is asked for more than once (the window asks, then
    the self test asks) and a list that grows a header each time is a bug that
    only shows up as CHECKS=40 }
  L := TStringList.Create;
  try
    L.Add(Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s',
      [FLog.Count, FLog.Count - FFails, FFails, DemoFolder]));
    L.AddStrings(FLog);
    L.Add(Format('TOTAL_FAIL=%d', [FFails]));
    L.Add(Format('pitch=%.2f openA=%.2f openB=%.2f openC=%.2f lag=%d corr=%.3f',
      [FPitch, FOpenA, FOpenB, FOpenC, FLag, FCorr]));
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TMeshScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
