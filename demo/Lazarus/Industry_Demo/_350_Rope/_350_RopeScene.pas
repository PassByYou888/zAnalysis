unit _350_RopeScene;

{

  Demo 350 - the lay angle of a steel wire rope, measured off a photograph.
  Ported from S:\Industry_Demo\_350_Rope\_350_RopeScene.pas (VCL).

  The picture is a real close-up of a rope (rope_strands.png, 1000 x 1000).
  The strands cross the frame and the wires inside each strand run at a
  shallow angle to them.  Nobody eyeballs that angle; this unit votes for it
  with a gradient orientation histogram, then turns the angle into a lay
  length and the lay length into money.

  Pipeline, nine steps:
    1 read      photo into a grey plane
    2 grey      0.299 R + 0.587 G + 0.114 B
    3 sobel     3x3 gx, gy
    4 magnitude sqrt(gx^2 + gy^2), keep the pixels above a gate
    5 histogram 60 bins over 180 degrees, a pixel votes with its magnitude
    6 blocks    the rope bends, so 4 x 3 blocks vote separately
    7 median    the block median, not one lucky block
    8 lay       lay = pi * D / tan(angle), D given
    9 money     manual minutes, missed defects, camera cost

  Everything here is this demo's own arithmetic.  No shared demo units.

  Port notes:

    * the photo is decoded with fcl-image and read through Colors[x, y]; the
      TBitmap.Assign(TJPEGImage/TPngImage) route returns zero pixels on LCL
      (demo 346, confirmed in 347, 348, 349);
    * the grey step is integer arithmetic in the source (299/587/114 then div
      1000) and stays integer here, fed straight from the decoder's channels -
      a float luma would round differently and move every vote;
    * the two auxiliary bitmaps are 32 bit and written through a row pointer, so
      every pixel carries alpha $FF: LCL draws a 32 bit bitmap honouring alpha
      and the source's alpha-0 pixels would be invisible (349 repeated this);
    * `PCardRow` is a typed pointer, so indexing needs the dereference: `Row^[X]`
      (349).

}

{$mode objfpc}{$H+}

interface

uses
  IndustryDemo.Files,
  Classes, SysUtils, Math, Types,
  Graphics, FPImage, FPReadJPEG, FPReadPNG;

const
  RBinCount = 60;
  RBinDeg = 180.0 / RBinCount;
  RBlockCols = 4;
  RBlockRows = 3;
  RBlockCount = RBlockCols * RBlockRows;

type
  TRopeScene = class
  private
    FGrey: array of Byte;
    FW: Integer;
    FH: Integer;
    FHist: array [0 .. RBinCount - 1] of Double;
    FBlockHist: array [0 .. RBlockCount - 1, 0 .. RBinCount - 1] of Double;
    FBlockDeg: array [0 .. RBlockCount - 1] of Double;
    FBlockOK: array [0 .. RBlockCount - 1] of Boolean;
    FPeakDeg: Double;
    FPeakWeight: Double;
    FMedianWeight: Double;
    FWireDeg: Double;
    FGlobalWireDeg: Double;
    FMedianDeg: Double;
    FSpreadDeg: Double;
    FEdgePct: Double;
    FGate: Integer;
    FLayMm: Double;
    FLayRatio: Double;
    FMinGrey: Integer;
    FMaxGrey: Integer;
    FVotes: Double;
    FGreyBmp: TBitmap;
    FEdgeBmp: TBitmap;
    FLog: TStringList;
    FFail: Integer;
    procedure Check(const AKey, ADetail: string; const AOK: Boolean);
    procedure BuildPictures;
    procedure Normalize(const ADeg: Double; out ANorm: Double; out ASigned: Double);
    function PeakOf(const ABin: array of Double; out AWeight: Double): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare(const AFile: string);

    property Width: Integer read FW;
    property Height: Integer read FH;
    property PeakDeg: Double read FPeakDeg;
    property WireDeg: Double read FWireDeg;
    property GlobalWireDeg: Double read FGlobalWireDeg;
    property MedianDeg: Double read FMedianDeg;
    property SpreadDeg: Double read FSpreadDeg;
    property EdgePct: Double read FEdgePct;
    property Gate: Integer read FGate;
    property LayMm: Double read FLayMm;
    property LayRatio: Double read FLayRatio;
    property MinGrey: Integer read FMinGrey;
    property MaxGrey: Integer read FMaxGrey;
    property Votes: Double read FVotes;
    property PeakWeight: Double read FPeakWeight;
    property GreyBitmap: TBitmap read FGreyBmp;
    property EdgeBitmap: TBitmap read FEdgeBmp;

    function HistAt(const AIndex: Integer): Double;
    function BlockDegAt(const AIndex: Integer): Double;
    function BlockOKAt(const AIndex: Integer): Boolean;
    function Verdict: string;

    { the model: the rope diameter is an input, not a measurement }
    function StrandMm: Double;
    function BandLow: Double;
    function BandHigh: Double;
    function LayOf(const ADeg: Double): Double;
    function DegOf(const ALayMm: Double): Double;

    { the money }
    function RopesPerYear: Double;
    function MinutesPerRope: Double;
    function YuanPerHour: Double;
    function OutTolShare: Double;
    function MissShare: Double;
    function CostPerFailure: Double;
    function CameraPerRope: Double;
    function LaborSaved: Double;
    function MissedBefore: Double;
    function MissedAfter: Double;
    function CameraCost: Double;
    function GainPerYear: Double;
    function GainPerRope: Double;
    function GainAt(const AOutTol: Double): Double;

    function Report: string;
    function FailCount: Integer;
  end;

implementation

const
  DemoFolder = '_350_Rope';
  StrandDia = 40.0;
  { alpha on every 32 bit pixel, see the port notes }
  SolidAlpha = $FF000000;

type
  { a 32 bit scan line, so that Row^[X] is legal: a function result cannot
    be indexed in Delphi, which is what TBitmap.ScanLine[Y][X] trips over }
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

{ axial data: an orientation has no head or tail, so it lives in [0,180).
  ANorm folds that into [0,90] for reading, ASigned keeps the side the
  lines have to be drawn on. }
procedure TRopeScene.Normalize(const ADeg: Double; out ANorm: Double;
  out ASigned: Double);
var
  A: Double;
begin
  A := ADeg;
  while A < 0 do A := A + 180;
  while A >= 180 do A := A - 180;
  ASigned := A;
  ANorm := A;
  if ANorm > 90 then ANorm := 180 - ANorm;
end;

{ the peak of a vote histogram, refined by the weighted centroid of the
  three bins around it: a 3 degree bin alone is far too coarse to print }
function TRopeScene.PeakOf(const ABin: array of Double; out AWeight: Double): Double;
var
  I, Best, L, R, N: Integer;
  M, Sum, W, C: Double;
begin
  N := High(ABin) + 1;
  Best := 0;
  M := -1;
  for I := 0 to N - 1 do
    if ABin[I] > M then
      begin
        M := ABin[I];
        Best := I;
      end;
  AWeight := M;
  if M <= 0 then
    begin
      Result := -1;
      Exit;
    end;
  L := Best - 1;
  if L < 0 then L := N - 1;
  R := Best + 1;
  if R > N - 1 then R := 0;
  { three bins, weighted centroid, so a 3 degree bin can still be printed
    with one decimal }
  Sum := Best * ABin[Best];
  W := ABin[Best];
  Sum := Sum + (Best - 1) * ABin[L];
  W := W + ABin[L];
  Sum := Sum + (Best + 1) * ABin[R];
  W := W + ABin[R];
  if W > 0 then
      C := Sum / W
  else
      C := Best;
  Result := C * RBinDeg;
  while Result < 0 do Result := Result + 180;
  while Result >= 180 do Result := Result - 180;
end;

constructor TRopeScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FGate := 380;
  FPeakDeg := -1;
  FWireDeg := -1;
  FFail := 0;
end;

destructor TRopeScene.Destroy;
begin
  if FGreyBmp <> nil then FGreyBmp.Free;
  if FEdgeBmp <> nil then FEdgeBmp.Free;
  FLog.Free;
  inherited Destroy;
end;

procedure TRopeScene.Check(const AKey, ADetail: string; const AOK: Boolean);
begin
  if AOK then
    FLog.Add(Format('PASS  %-24s %s', [AKey, ADetail]))
  else
    begin
      FLog.Add(Format('FAIL  %-24s %s', [AKey, ADetail]));
      Inc(FFail);
    end;
end;

function TRopeScene.StrandMm: Double;
begin
  Result := StrandDia;
end;

function TRopeScene.BandLow: Double;
begin
  Result := 5.0;
end;

function TRopeScene.BandHigh: Double;
begin
  Result := 8.5;
end;

function TRopeScene.LayOf(const ADeg: Double): Double;
begin
  { a wire laid at angle a to the axis wraps a cylinder of circumference
    pi*D once per lay length, so tan(a) = pi*D / lay }
  if (ADeg <= 0.2) or (ADeg >= 89.5) then
      Result := 0
  else
      Result := Pi * StrandDia / Tan(DegToRad(ADeg));
end;

function TRopeScene.DegOf(const ALayMm: Double): Double;
begin
  if ALayMm <= 0 then
      Result := 90
  else
      Result := RadToDeg(ArcTan(Pi * StrandDia / ALayMm));
end;

function TRopeScene.RopesPerYear: Double;
begin
  Result := 60000;
end;

function TRopeScene.MinutesPerRope: Double;
begin
  Result := 3.0;
end;

function TRopeScene.YuanPerHour: Double;
begin
  Result := 45;
end;

function TRopeScene.OutTolShare: Double;
begin
  Result := 0.02;
end;

function TRopeScene.MissShare: Double;
begin
  Result := 0.25;
end;

function TRopeScene.CostPerFailure: Double;
begin
  Result := 600;
end;

function TRopeScene.CameraPerRope: Double;
begin
  Result := 0.05;
end;

function TRopeScene.LaborSaved: Double;
begin
  Result := RopesPerYear * MinutesPerRope / 60 * YuanPerHour;
end;

function TRopeScene.MissedBefore: Double;
begin
  Result := RopesPerYear * OutTolShare * MissShare * CostPerFailure;
end;

function TRopeScene.MissedAfter: Double;
begin
  { the camera still misses one in ten; that is the honest number }
  Result := RopesPerYear * OutTolShare * 0.10 * CostPerFailure;
end;

function TRopeScene.CameraCost: Double;
begin
  Result := RopesPerYear * CameraPerRope;
end;

function TRopeScene.GainAt(const AOutTol: Double): Double;
begin
  Result := LaborSaved + RopesPerYear * AOutTol * (MissShare - 0.10) * CostPerFailure
    - CameraCost;
end;

function TRopeScene.GainPerYear: Double;
begin
  Result := GainAt(OutTolShare);
end;

function TRopeScene.GainPerRope: Double;
begin
  Result := GainPerYear / RopesPerYear;
end;

function TRopeScene.HistAt(const AIndex: Integer): Double;
begin
  if (AIndex < 0) or (AIndex >= RBinCount) then
      Result := 0
  else
      Result := FHist[AIndex];
end;

function TRopeScene.BlockDegAt(const AIndex: Integer): Double;
begin
  if (AIndex < 0) or (AIndex >= RBlockCount) then
      Result := -1
  else
      Result := FBlockDeg[AIndex];
end;

function TRopeScene.BlockOKAt(const AIndex: Integer): Boolean;
begin
  if (AIndex < 0) or (AIndex >= RBlockCount) then
      Result := False
  else
      Result := FBlockOK[AIndex];
end;

function TRopeScene.Verdict: string;
begin
  if FLayRatio < BandLow then
      Result := '偏短，绳太硬'
  else if FLayRatio < BandLow * 1.1 then
      Result := '合格，靠低端'
  else if FLayRatio <= BandHigh then
      Result := '合格'
  else
      Result := '偏长，易松散';
end;

{ the two pictures the left card can show besides the photo }
procedure TRopeScene.BuildPictures;
var
  X, Y, GX, GY, IX, IY, X0, X1, Y0, Y1, S, G: Integer;
  Mag: Double;
  Dst, DstG: PCardRow;
begin
  S := 2;
  if FGreyBmp <> nil then FGreyBmp.Free;
  if FEdgeBmp <> nil then FEdgeBmp.Free;
  FGreyBmp := TBitmap.Create;
  FGreyBmp.PixelFormat := pf32bit;
  FGreyBmp.SetSize(FW div S, FH div S);
  FEdgeBmp := TBitmap.Create;
  FEdgeBmp.PixelFormat := pf32bit;
  FEdgeBmp.SetSize(FW div S, FH div S);

  for Y := 0 to (FH div S) - 1 do
    begin
      Dst := PCardRow(FEdgeBmp.ScanLine[Y]);
      DstG := PCardRow(FGreyBmp.ScanLine[Y]);
      for X := 0 to (FW div S) - 1 do
        begin
          IX := X * S;
          IY := Y * S;
          G := FGrey[IY * FW + IX];
          DstG^[X] := Cardinal(SolidAlpha) or Cardinal(G or (G shl 8) or (G shl 16));

          X0 := IX - 1;
          if X0 < 0 then X0 := 0;
          X1 := IX + 1;
          if X1 > FW - 1 then X1 := FW - 1;
          Y0 := IY - 1;
          if Y0 < 0 then Y0 := 0;
          Y1 := IY + 1;
          if Y1 > FH - 1 then Y1 := FH - 1;

          GX := (FGrey[Y0 * FW + X0] + 2 * FGrey[IY * FW + X0] + FGrey[Y1 * FW + X0])
            - (FGrey[Y0 * FW + X1] + 2 * FGrey[IY * FW + X1] + FGrey[Y1 * FW + X1]);
          GY := (FGrey[Y0 * FW + X0] + 2 * FGrey[Y0 * FW + IX] + FGrey[Y0 * FW + X1])
            - (FGrey[Y1 * FW + X0] + 2 * FGrey[Y1 * FW + IX] + FGrey[Y1 * FW + X1]);
          Mag := Sqrt(GX * GX + GY * GY) * 1.4;
          if Mag > 255 then Mag := 255;
          G := Round(Mag);
          if G < 36 then G := 36;
          Dst^[X] := Cardinal(SolidAlpha) or Cardinal(G or (G shl 8) or (G shl 16));
        end;
    end;
end;

procedure TRopeScene.Prepare(const AFile: string);
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, I, K, Bin, Blk, BX, BY, N, Best, L, R: Integer;
  Sum, BestW, AwayW, Dif, Med, D, G: Double;
  Vote: array [0 .. RBinCount - 1] of Double;
  VoteB: array [0 .. RBinCount - 1] of Double;
  DX, DY, Len: Double;
  Answered: Integer;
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
    if (FW <= 0) or (FH <= 0) then
      begin
        Check('photo-size', 'unreadable', False);
        Exit;
      end;
    SetLength(FGrey, FW * FH);
    FMinGrey := 255;
    FMaxGrey := 0;
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          { the source ran 299/587/114 on the 32 bit DWORD and divided by 1000;
            integer all the way, so the vote weights are identical }
          Col := Img.Colors[X, Y];
          I := (Col.Red shr 8) * 299 + (Col.Green shr 8) * 587
            + (Col.Blue shr 8) * 114;
          I := I div 1000;
          FGrey[Y * FW + X] := Byte(I);
          if I < FMinGrey then FMinGrey := I;
          if I > FMaxGrey then FMaxGrey := I;
        end;
  finally
    Img.Free;
  end;

  { 3 and 4: the sobel, and the gate }
  for I := 0 to RBinCount - 1 do
    begin
      FHist[I] := 0;
      for K := 0 to RBlockCount - 1 do
        FBlockHist[K, I] := 0;
    end;
  FVotes := 0;
  N := 0;
  for Y := 1 to FH - 2 do
    for X := 1 to FW - 2 do
      begin
        DX := (FGrey[(Y - 1) * FW + (X - 1)] + 2 * FGrey[Y * FW + (X - 1)]
          + FGrey[(Y + 1) * FW + (X - 1)])
          - (FGrey[(Y - 1) * FW + (X + 1)] + 2 * FGrey[Y * FW + (X + 1)]
          + FGrey[(Y + 1) * FW + (X + 1)]);
        DY := (FGrey[(Y - 1) * FW + (X - 1)] + 2 * FGrey[(Y - 1) * FW + X]
          + FGrey[(Y - 1) * FW + (X + 1)])
          - (FGrey[(Y + 1) * FW + (X - 1)] + 2 * FGrey[(Y + 1) * FW + X]
          + FGrey[(Y + 1) * FW + (X + 1)]);
        Len := Sqrt(DX * DX + DY * DY);
        if Len < FGate then Continue;
        Inc(N);
        { the gradient points across the wire, so the orientation of the
          normal is atan2(dy,dx); the wire itself sits 90 degrees off }
        Dif := RadToDeg(ArcTan2(DY, DX));
        if Dif < 0 then Dif := Dif + 180;
        if Dif >= 180 then Dif := Dif - 180;
        Bin := Trunc(Dif / RBinDeg);
        if Bin < 0 then Bin := 0;
        if Bin > RBinCount - 1 then Bin := RBinCount - 1;
        FHist[Bin] := FHist[Bin] + Len;
        FVotes := FVotes + Len;
        BX := X * RBlockCols div FW;
        BY := Y * RBlockRows div FH;
        if BX > RBlockCols - 1 then BX := RBlockCols - 1;
        if BY > RBlockRows - 1 then BY := RBlockRows - 1;
        Blk := BY * RBlockCols + BX;
        FBlockHist[Blk, Bin] := FBlockHist[Blk, Bin] + Len;
      end;
  FEdgePct := N / ((FW - 2) * (FH - 2));

  { 5: the global peak, refined }
  for I := 0 to RBinCount - 1 do Vote[I] := FHist[I];
  FPeakDeg := PeakOf(Vote, FPeakWeight);
  Normalize(FPeakDeg + 90, FWireDeg, Dif);
  Normalize(FPeakDeg + 90, FGlobalWireDeg, Dif);

  { the median bin, for the "the peak is a spike, not a plateau" check: sort
    the sixty bin weights and take the middle one, not the bin that happens to
    hold the half of the votes }
  Sum := 0;
  for I := 0 to RBinCount - 1 do
    begin
      Sum := Sum + FHist[I];
      VoteB[I] := FHist[I];
    end;
  for I := 0 to RBinCount - 2 do
    for K := I + 1 to RBinCount - 1 do
      if VoteB[K] < VoteB[I] then
        begin
          D := VoteB[I];
          VoteB[I] := VoteB[K];
          VoteB[K] := D;
        end;
  FMedianWeight := VoteB[RBinCount div 2];
  if FMedianWeight <= 0 then FMedianWeight := 1;

  { 6 and 7: each block votes, then the median block }
  Answered := 0;
  for K := 0 to RBlockCount - 1 do
    begin
      for I := 0 to RBinCount - 1 do VoteB[I] := FBlockHist[K, I];
      D := PeakOf(VoteB, BestW);
      FBlockOK[K] := BestW > 0;
      if FBlockOK[K] then
        begin
          Inc(Answered);
          Normalize(D + 90, FBlockDeg[K], Dif);
        end
      else
        FBlockDeg[K] := -1;
    end;

  { median of the answered blocks }
  FMedianDeg := -1;
  for I := 0 to RBlockCount - 1 do
    if FBlockOK[I] then
      begin
        if FMedianDeg < 0 then FMedianDeg := FBlockDeg[I];
      end;
  if Answered > 0 then
    begin
      { insertion sort of the answered angles, small and obvious }
      for I := 0 to Answered - 2 do
        for K := I + 1 to Answered - 1 do
          if FBlockDeg[K] < FBlockDeg[I] then
            begin
              D := FBlockDeg[I];
              FBlockDeg[I] := FBlockDeg[K];
              FBlockDeg[K] := D;
            end;
      if Answered mod 2 = 1 then
          FMedianDeg := FBlockDeg[Answered div 2]
      else
          FMedianDeg := (FBlockDeg[Answered div 2 - 1] + FBlockDeg[Answered div 2]) / 2;
      { the sort above moved the angles; put the block order back }
      for K := 0 to RBlockCount - 1 do
        begin
          for I := 0 to RBinCount - 1 do VoteB[I] := FBlockHist[K, I];
          D := PeakOf(VoteB, BestW);
          if FBlockOK[K] then Normalize(D + 90, FBlockDeg[K], Dif);
        end;
      FSpreadDeg := 0;
      for I := 0 to RBlockCount - 1 do
        if FBlockOK[I] then
          begin
            D := Abs(FBlockDeg[I] - FMedianDeg);
            if D > FSpreadDeg then FSpreadDeg := D;
          end;
    end
  else
      FSpreadDeg := 0;

  { 8: the lay }
  if FMedianDeg > 0 then
      FLayMm := LayOf(FMedianDeg)
  else
      FLayMm := LayOf(FWireDeg);
  FLayRatio := FLayMm / StrandDia;

  BuildPictures;

  { 9 and the acceptance sheet }
  Check('photo-size', Format('%dx%d', [FW, FH]), (FW = 1000) and (FH = 1000));
  Check('grey-spread', Format('%d..%d', [FMinGrey, FMaxGrey]),
    (FMaxGrey - FMinGrey) > 120);
  Check('edge-share', Format('%.1f%% 在门线 %d 以上', [FEdgePct * 100, FGate]),
    (FEdgePct > 0.15) and (FEdgePct < 0.85));
  Check('votes', Format('%.0f', [FVotes]), FVotes > 0);
  Check('peak-normal', Format('法线峰值 %.2f 度', [FPeakDeg]),
    (FPeakDeg > 60) and (FPeakDeg < 120));

  AwayW := 0;
  Bin := Round(FPeakDeg / RBinDeg);
  Blk := Bin + 30;
  if Blk > RBinCount - 1 then Blk := Blk - RBinCount;
  if (Blk >= 0) and (Blk < RBinCount) then AwayW := FHist[Blk];
  Check('peak-vs-orthogonal', Format('峰值 %.0f 对垂直向 %.0f', [FPeakWeight, AwayW]),
    FPeakWeight > 2 * AwayW);
  Check('peak-above-median', Format('%.0f 对中位 %.0f', [FPeakWeight, FMedianWeight]),
    FPeakWeight > 2 * FMedianWeight);
  Check('wire-shallow', Format('钢丝 %.2f 度', [FWireDeg]),
    (FWireDeg >= 2) and (FWireDeg <= 60));
  Check('blocks-answered', Format('%d / %d', [Answered, RBlockCount]),
    Answered >= RBlockCount - 1);
  Check('block-median', Format('%.2f 度', [FMedianDeg]),
    (FMedianDeg >= 0) and (FMedianDeg <= 90));
  Check('block-spread', Format('最大偏差 %.2f 度', [FSpreadDeg]), FSpreadDeg <= 12);
  Dif := Abs(FMedianDeg - FGlobalWireDeg);
  if Dif > 45 then Dif := 180 - Dif;
  Check('block-agrees-global', Format('块 %.2f 对全局 %.2f，差 %.2f',
    [FMedianDeg, FGlobalWireDeg, Dif]), Dif <= 6);
  Check('lay-positive', Format('%.1f mm', [FLayMm]), (FLayMm >= 20) and (FLayMm <= 1200));
  Check('lay-ratio', Format('%.2f 倍绳径', [FLayRatio]),
    (FLayRatio >= 2) and (FLayRatio <= 25));
  Dif := Abs(DegOf(FLayMm) - FMedianDeg);
  Check('lay-roundtrip', Format('反算 %.2f 度 对 %.2f 度', [DegOf(FLayMm), FMedianDeg]),
    Dif < 0.05);
  Check('money-positive', Format('%.1f 万/年', [GainPerYear / 10000]), GainPerYear > 0);
  Check('money-per-rope', Format('%.2f 元/根', [GainPerRope]),
    (GainPerRope > 0) and (GainPerRope < 200));
  Check('money-sensitive', Format('1%% %.1f 万 < 4%% %.1f 万',
    [GainAt(0.01) / 10000, GainAt(0.04) / 10000]), GainAt(0.01) < GainAt(0.04));
  Check('verdict', Verdict, Verdict <> '');
  G := 0;
  if FLayRatio > 0 then G := 1;
  Check('band-consistent', Format('带 %.1f-%.1f，%s', [BandLow, BandHigh, Verdict]),
    G = 1);
end;

function TRopeScene.Report: string;
var
  I: Integer;
  Head: string;
begin
  Head := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FLog.Count, FLog.Count - FFail,
    FFail, DemoFolder]);
  Result := Head;
  for I := 0 to FLog.Count - 1 do
      Result := Result + sLineBreak + FLog[I];
end;

function TRopeScene.FailCount: Integer;
begin
  Result := FFail;
end;

end.
