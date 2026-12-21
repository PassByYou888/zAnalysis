unit _283_ImageSamplingLabScene;
{ IMAGE SAMPLING LAB.

  Ported from S:\Render_Demo\_283_ImageSamplingLab (Delphi 13 / FMX).

  One 1024 x 640 photograph reduced to 120 .. 480 px wide three ways, all shown
  at their true size:

    DIRECT      one sample per output pixel (nearest neighbour)
    HALF CHAIN  repeated exact 2 x 2 halving, then one box pass
    AREA BOX    a single exact area average, fractional edges included
    DIFF        |direct - area| amplified, which is where the two disagree

  The shared photograph carries the bait on purpose: hairline texture, an 8 px
  checkerboard and a 2 px checkerboard.  The 2 px patch has to go quiet under a
  real area average (its period sits inside the box kernel at every width this
  page offers), while the 8 px one can only moire - and how deep is reported,
  not graded, because that is a property of the kernel.

  Readings are taken on those two patches, so the page grades itself: the area
  path must keep the frame mean within one level, and the fine patch contrast
  must fall to at most 40 percent of the direct sample's.

  Differences from the Delphi source, all forced by this port:
    * DrawPicture takes a TMRaster directly, so the TRasterSlot bridge is gone;
    * the page rectangle comes from Ctx instead of the fixed 1600 ContentRect;
    * captions are 10 pt (the port's floor) and shortened where a 264 px cell
      could not hold the Delphi wording at 9 pt. }

{$MODE DELPHI}{$H+}
{ The resamplers walk rows through typed colour pointers.  FPC only allows
  P[index] on a typed pointer with pointer arithmetic switched on; Delphi mode
  alone does not carry that switch over from the original source. }
{$POINTERMATH ON}

interface

uses
  SysUtils,
  Classes,
  Math,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  RenderDemo.Scene,
  RenderDemo.Kit;

const
  SRC_W = 1024;
  SRC_H = 640;

  { Target width limits.  The lower bound is where a photograph stops being
    recognisable; the upper one keeps the three resamplers inside a paint. }
  TW_MIN = 120;
  TW_MAX = 480;

  { Page grid, shared with demo 282 so the two pages read as one series. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  { The checkerboard region of the shared photograph, as fractions of the
    source, kept here so this page can measure it without knowing the art. }
  CHK_X0 = 0.0469;
  CHK_X1 = 0.2031;
  CHK_Y0 = 0.7125;
  CHK_Y1 = 0.9625;

  { The 2 px checker beside it.  Its period sits well inside the box kernel at
    every width this page offers, so it is the patch a real area average must
    erase - the coarse one above is only there to show a surviving moire. }
  FIN_X0 = 0.2188;
  FIN_X1 = 0.3281;

type
  TSamplePath = (spPoint, spChain, spArea, spDiff);

  TImageSamplingScene = class(TDemoScene)
  private
    FSource: TMRaster;
    FPoint: TMRaster;
    FChain: TMRaster;
    FArea: TMRaster;
    FDiff: TMRaster;
    FScratchA: TMRaster;
    FScratchB: TMRaster;
    FScratchC: TMRaster;
    { The loupe draws a 1 : 1 crop, so the crop is cut once per parameter change
      into this raster and the paint blits 45 000 pixels instead of the whole
      megapixel source. }
    FCrop: TMRaster;
    FSourceFromFile: Boolean;
    FSourceSaved: Boolean;
    FSourceReady: Boolean;
    FBuildMs: Single;
    FCellMs: Single;
    FBuiltW: Integer;
    FBuiltGain: Single;
    FSrcMean: Single;
    FPointMean: Single;
    FAreaMean: Single;
    FPointStd: Single;
    FAreaStd: Single;
    FCoarsePointStd: Single;
    FCoarseAreaStd: Single;
    FLastTW: Single;
    FLastDetail: Single;
    FLastGain: Single;
    FCropX: Integer;
    FCropW: Integer;
    FCropH: Integer;
    procedure LoadOrBuildSource;
    function SourceFileName: string;
    procedure BuildTargets(const ATargetW: Integer);
    procedure RefreshDiff(const AGain: Single);
    procedure RebuildCrop(const AWidth, AHeight: Integer);
    procedure DrawCell(D: TDrawEngine; const R: TDERect; APath: TSamplePath;
      const ATitle, ANote: string; AAccent: TDEColor);
    procedure DrawTable(D: TDrawEngine; const R: TDERect);
    procedure DrawLoupe(D: TDrawEngine; const R: TDERect);
    procedure DrawMeter(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewImageSamplingScene: TDemoScene;

implementation

{ ------------------------------ small helpers ----------------------------- }

{ "ok" or "bad", for the readings: Format cannot take a boolean and a log line
  should not print True either. }
function OkStr(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

{ A triangle wave in -1 .. 1: the loupe sweeps across the source and comes
  back, instead of jumping to the left edge every cycle. }
function Triangle(const T: Double): Single;
var
  F: Double;
begin
  F := T - Floor(T);
  if F < 0.5 then
      Result := F * 4 - 1
  else
      Result := 3 - F * 4;
end;

function ClampF(const V, ALo, AHi: Single): Single;
begin
  if V < ALo then
      Result := ALo
  else if V > AHi then
      Result := AHi
  else
      Result := V;
end;

{ Saturating byte clamp: every channel ramp in the picture arithmetic can over-
  or under-shoot, and the raster stores bytes. }
function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

{ The port's replacement for the Delphi TRasterSlot.Draw: aspect preserving fit
  inside R, centred, with the same thin border. }
function DrawRasterFit(D: TDrawEngine; const R: TDERect; ARaster: TMRaster): TDERect;
var
  SW, SH, AW, AH, Scale, DW, DH, X0, Y0: Single;
begin
  if (ARaster = nil) or (ARaster.Width <= 0) or (ARaster.Height <= 0) then
    begin
      Panel(D, R, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
      TextCenter(D, R, 'NO DATA', 14, MutedColor);
      Exit(R);
    end;

  SW := ARaster.Width;
  SH := ARaster.Height;
  AW := R[1, 0] - R[0, 0];
  AH := R[1, 1] - R[0, 1];
  Scale := Min(AW / SW, AH / SH);
  DW := SW * Scale;
  DH := SH * Scale;
  X0 := R[0, 0] + (AW - DW) * 0.5;
  Y0 := R[0, 1] + (AH - DH) * 0.5;

  Result := RectV2(X0, Y0, X0 + DW, Y0 + DH);
  D.DrawPicture(ARaster, RectV2(0, 0, SW, SH), Result, 1.0);
  D.DrawBox(Result, C(0.28, 0.40, 0.54, 0.9), 1);
end;

{ --------------------------- photographic source --------------------------- }

{ The synthetic photograph the imaging suite shares - sky ramp, two ridges, a
  sun with glow, hairline texture, an 8 px and a 2 px checker, a ring and a
  glitter path.  Identical to MotionDemo.Chrome.BuildPhotoRaster, because this
  page's whole argument is what a resampler does to exactly this content. }
procedure BuildPhotoRaster(A: TMRaster; const AW, AH: Integer);
var
  RidgeA, RidgeB: array of Integer;
  X, Y, HY, SunPX, SunPY: Integer;
  P: PRColor;
  SR, SG, SB, R, G, B: Integer;
  FT, Glow, Band, Sky: Single;
  DX, DY, RR, CoreR, GlowR, HairEvery, CheckX0, CheckX1, CheckY0, CheckY1: Integer;
  CheckCell, FineX0, FineX1, FineCell: Integer;
  RingX, RingY, RingR, RingStep, Glitter: Integer;
  PhaseX: Single;

  function Dist(const AX, AY: Integer): Single;
  begin
    Result := Sqrt(Sqr(AX - SunPX) + Sqr(AY - SunPY));
  end;

begin
  if (A.Width <> AW) or (A.Height <> AH) then
      A.SetSize(AW, AH);
  A.ReadyBits;

  HY := Round(AH * 0.56);
  SunPX := Round(AW * 0.72);
  SunPY := Round(AH * 0.30);
  CoreR := Max(4, Round(AW * 0.045));
  GlowR := Max(8, Round(AW * 0.166));
  HairEvery := Max(2, Round(AW / 16));
  CheckX0 := Round(AW * 0.0469);
  CheckX1 := Round(AW * 0.2031);
  CheckY0 := Round(AH * 0.7125);
  CheckY1 := Round(AH * 0.9625);
  CheckCell := Max(2, Round(AW / 128));
  FineX0 := Round(AW * 0.2188);
  FineX1 := Round(AW * 0.3281);
  FineCell := Max(1, Round(AW / 512));
  RingX := Round(AW * 0.1465);
  RingY := Round(AH * 0.21875);
  RingR := Max(8, Round(AW * 0.0742));
  RingStep := Max(2, Round(AW / 146));
  Glitter := Round(AW * 0.09375);
  PhaseX := 13 / AW;

  SetLength(RidgeA, AW);
  SetLength(RidgeB, AW);
  for X := 0 to AW - 1 do
    begin
      RidgeA[X] := Round(HY - AH * (0.150 +
        0.050 * Sin(X * PhaseX * 0.546) +
        0.028 * Sin(X * PhaseX * 1.462 + 1.7) +
        0.014 * Sin(X * PhaseX * 3.615 + 0.6)));
      RidgeB[X] := Round(HY - AH * (0.062 +
        0.030 * Sin(X * PhaseX * 0.931 + 2.3) +
        0.018 * Sin(X * PhaseX * 2.385 + 0.9)));
    end;

  for Y := 0 to AH - 1 do
    begin
      Sky := Y / Max(1, HY);
      SR := Round(10 + 92 * Power(Min(1, Sky), 0.75));
      SG := Round(24 + 110 * Power(Min(1, Sky), 0.75));
      SB := Round(48 + 122 * Power(Min(1, Sky), 0.75));
      P := A.PixelPtr[0, Y];
      for X := 0 to AW - 1 do
        begin
          if Y < RidgeA[X] then
            begin
              R := SR;
              G := SG;
              B := SB;
              if (Abs(X - SunPX) < GlowR * 3) and (Abs(Y - SunPY) < GlowR * 3) then
                begin
                  FT := Dist(X, Y);
                  if FT <= CoreR then
                    begin
                      R := 252;
                      G := 240;
                      B := 196;
                    end
                  else
                    begin
                      Glow := Exp(-(FT - CoreR) / GlowR) * 150;
                      R := ClampByte(Round(R + Glow));
                      G := ClampByte(Round(G + Glow * 0.84));
                      B := ClampByte(Round(B + Glow * 0.52));
                    end;
                end;
            end
          else if Y < RidgeB[X] then
            begin
              FT := (Y - RidgeA[X]) / Max(1, RidgeB[X] - RidgeA[X]);
              R := Round(34 + 16 * FT);
              G := Round(46 + 18 * FT);
              B := Round(66 + 20 * FT);
            end
          else if Y < HY then
            begin
              R := 20;
              G := 27;
              B := 40;
            end
          else
            begin
              Band := Sin((Y - HY) * 0.55 + Sin(X * PhaseX * 1.0) * 2.0);
              R := Round(14 + 5 * Band);
              G := Round(30 + 7 * Band);
              B := Round(52 + 9 * Band);
              DX := Abs(X - SunPX);
              if (DX < Glitter) and
                (((Y + Round(Sin(X * PhaseX * 3.846) * 4)) mod 7) = 0) then
                begin
                  RR := Round((Glitter - DX) / Glitter * 70);
                  R := ClampByte(R + RR);
                  G := ClampByte(G + Round(RR * 0.85));
                  B := ClampByte(B + Round(RR * 0.55));
                end;
            end;

          if (Y < HY) and ((X mod HairEvery) = 0) then
            begin
              R := ClampByte(R + 20);
              G := ClampByte(G + 20);
              B := ClampByte(B + 18);
            end;

          if (X >= CheckX0) and (X < CheckX1) and (Y >= CheckY0) and (Y < CheckY1) then
            begin
              if (((X div CheckCell) + (Y div CheckCell)) and 1) = 0 then
                begin
                  R := 22;
                  G := 22;
                  B := 24;
                end
              else
                begin
                  R := 232;
                  G := 232;
                  B := 226;
                end;
            end;

          if (X >= FineX0) and (X < FineX1) and (Y >= CheckY0) and (Y < CheckY1) then
            begin
              if (((X div FineCell) + (Y div FineCell)) and 1) = 0 then
                begin
                  R := 24;
                  G := 26;
                  B := 28;
                end
              else
                begin
                  R := 230;
                  G := 230;
                  B := 224;
                end;
            end;

          if (X >= RingX - RingR) and (X < RingX + RingR) and
             (Y >= RingY - RingR) and (Y < RingY + RingR) then
            begin
              DX := X - RingX;
              DY := Y - RingY;
              RR := Round(Sqrt(DX * DX + DY * DY));
              if (RR <= RingR) and ((RR mod RingStep) = 0) then
                begin
                  R := ClampByte(R + 40);
                  G := ClampByte(G + 38);
                  B := ClampByte(B + 34);
                end;
            end;

          P^ := RColor(ClampByte(R), ClampByte(G), ClampByte(B), 255);
          Inc(P);
        end;
    end;

  for X := 0 to AW - 1 do
    begin
      A.Pixel[X, 0] := RColor(8, 10, 14, 255);
      A.Pixel[X, AH - 1] := RColor(8, 10, 14, 255);
    end;
  for Y := 0 to AH - 1 do
    begin
      A.Pixel[0, Y] := RColor(8, 10, 14, 255);
      A.Pixel[AW - 1, Y] := RColor(8, 10, 14, 255);
    end;
end;

{ ------------------------------ resamplers -------------------------------- }

{ Nearest neighbour.  One source pixel per output pixel, chosen by the centre of
  the output pixel: the shortest possible description of a naive resize. }
procedure ResamplePoint(Src, Dst: TMRaster);
var
  X, Y, SX, SY: Integer;
  DstP, SrcP: PRColor;
  SXStep, SYStep, SXAcc, SYAcc: Double;
begin
  SXStep := Src.Width / Dst.Width;
  SYStep := Src.Height / Dst.Height;
  SYAcc := SYStep * 0.5;
  for Y := 0 to Dst.Height - 1 do
    begin
      SY := Min(Src.Height - 1, Trunc(SYAcc));
      SrcP := Src.PixelPtr[0, SY];
      DstP := Dst.PixelPtr[0, Y];
      SXAcc := SXStep * 0.5;
      for X := 0 to Dst.Width - 1 do
        begin
          SX := Min(Src.Width - 1, Trunc(SXAcc));
          DstP^ := SrcP[SX];
          Inc(DstP);
          SXAcc := SXAcc + SXStep;
        end;
      SYAcc := SYAcc + SYStep;
    end;
end;

{ Exact area average, horizontal pass.  Every source column contributes in
  proportion to how much of it falls inside the output column, so a fractional
  ratio - 1024 to 240, say - is handled the same way as a clean one. }
procedure BoxPassH(Src, Dst: TMRaster);
var
  X, Y, I, I0, I1: Integer;
  SrcP, DstP: PRColor;
  Scale, P0, P1, Overlap, Total, R, G, B: Double;
  C: TRColor;
begin
  Scale := Src.Width / Dst.Width;
  for Y := 0 to Dst.Height - 1 do
    begin
      SrcP := Src.PixelPtr[0, Y];
      DstP := Dst.PixelPtr[0, Y];
      for X := 0 to Dst.Width - 1 do
        begin
          P0 := X * Scale;
          P1 := (X + 1) * Scale;
          I0 := Floor(P0);
          I1 := Min(Src.Width - 1, Ceil(P1) - 1);
          R := 0;
          G := 0;
          B := 0;
          Total := 0;
          for I := I0 to I1 do
            begin
              Overlap := Min(P1, I + 1) - Max(P0, I);
              if Overlap <= 0 then
                  Continue;
              C := SrcP[I];
              R := R + ((C shr 16) and $FF) * Overlap;
              G := G + ((C shr 8) and $FF) * Overlap;
              B := B + (C and $FF) * Overlap;
              Total := Total + Overlap;
            end;
          if Total <= 0 then
              Total := 1;
          DstP^ := RColor(ClampByte(Round(R / Total)), ClampByte(Round(G / Total)),
            ClampByte(Round(B / Total)), 255);
          Inc(DstP);
        end;
    end;
end;

{ Vertical half of the box filter.  Same arithmetic on the other axis; the
  colour order is preserved because RColor and the shifts above agree. }
procedure BoxPassV(Src, Dst: TMRaster);
var
  X, Y, I, I0, I1: Integer;
  SrcP, DstP: PRColor;
  Scale, P0, P1, Overlap, Total, R, G, B: Double;
  C: TRColor;
begin
  Scale := Src.Height / Dst.Height;
  for Y := 0 to Dst.Height - 1 do
    begin
      P0 := Y * Scale;
      P1 := (Y + 1) * Scale;
      I0 := Floor(P0);
      I1 := Min(Src.Height - 1, Ceil(P1) - 1);
      DstP := Dst.PixelPtr[0, Y];
      for X := 0 to Dst.Width - 1 do
        begin
          R := 0;
          G := 0;
          B := 0;
          Total := 0;
          for I := I0 to I1 do
            begin
              Overlap := Min(P1, I + 1) - Max(P0, I);
              if Overlap <= 0 then
                  Continue;
              SrcP := Src.PixelPtr[X, I];
              C := SrcP^;
              R := R + ((C shr 16) and $FF) * Overlap;
              G := G + ((C shr 8) and $FF) * Overlap;
              B := B + (C and $FF) * Overlap;
              Total := Total + Overlap;
            end;
          if Total <= 0 then
              Total := 1;
          DstP^ := RColor(ClampByte(Round(R / Total)), ClampByte(Round(G / Total)),
            ClampByte(Round(B / Total)), 255);
          Inc(DstP);
        end;
    end;
end;

{ Separable box filter: horizontal into a scratch raster, then vertical.  The
  scratch is the caller's, because a paint must not allocate. }
procedure BoxResample(Src, Tmp, Dst: TMRaster);
begin
  if (Tmp.Width <> Dst.Width) or (Tmp.Height <> Src.Height) then
      Tmp.SetSize(Dst.Width, Src.Height);
  Tmp.ReadyBits;
  BoxPassH(Src, Tmp);
  Dst.ReadyBits;
  BoxPassV(Tmp, Dst);
end;

{ Two pass mean/std of the green channel over an integer rectangle.  Grey is
  enough for the readings, and one channel keeps the arithmetic readable. }
procedure RegionStats(R: TMRaster; const X0, Y0, X1, Y1: Integer;
  out AMean, AStd: Single);
var
  X, Y, N: Integer;
  Sum, Sum2, V: Double;
begin
  Sum := 0;
  Sum2 := 0;
  N := 0;
  for Y := Max(0, Y0) to Min(R.Height - 1, Y1) do
    for X := Max(0, X0) to Min(R.Width - 1, X1) do
      begin
        V := (R.Pixel[X, Y] shr 8) and $FF;
        Sum := Sum + V;
        Sum2 := Sum2 + V * V;
        Inc(N);
      end;
  if N = 0 then
    begin
      AMean := 0;
      AStd := 0;
      Exit;
    end;
  AMean := Sum / N;
  AStd := Sqrt(Max(0, Sum2 / N - AMean * AMean));
end;

{ -------------------------------- scene ----------------------------------- }

constructor TImageSamplingScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_283_ImageSamplingLab';
  M.Title := 'IMAGE SAMPLING LAB';
  M.Subtitle :=
    'one photograph shrunk three ways: what a naive sample, an octave chain and an exact area average do to it';
  M.Description :=
    'The shared test photograph reduced to 120..480 px wide by nearest neighbour, ' +
    'by repeated halving and by an exact box filter, with an amplified difference map.';

  inherited Create(M);

  SetLiveParamSpec(0, 'TARGET WIDTH', TW_MIN, TW_MAX, 240, ' px');
  SetLiveParamSpec(1, 'DETAIL X', 0, 100, 30, ' %');
  SetLiveParamSpec(2, 'DIFF GAIN', 1, 6, 3, ' x');

  FSource := TMRaster.Create;
  FPoint := TMRaster.Create;
  FChain := TMRaster.Create;
  FArea := TMRaster.Create;
  FDiff := TMRaster.Create;
  FScratchA := TMRaster.Create;
  FScratchB := TMRaster.Create;
  FScratchC := TMRaster.Create;
  FCrop := TMRaster.Create;
  FBuiltW := 0;
  FBuiltGain := 0;
  FLastTW := 240;
  FLastDetail := 0.3;
  FLastGain := 3;
  FCropX := -1;
  FCropW := 0;
  FCropH := 0;
end;

destructor TImageSamplingScene.Destroy;
begin
  DisposeObject(FCrop);
  DisposeObject(FScratchC);
  DisposeObject(FScratchB);
  DisposeObject(FScratchA);
  DisposeObject(FDiff);
  DisposeObject(FArea);
  DisposeObject(FChain);
  DisposeObject(FPoint);
  DisposeObject(FSource);
  inherited Destroy;
end;

function TImageSamplingScene.SourceFileName: string;
begin
  Result := ArtifactPath('_source.png');
end;

procedure TImageSamplingScene.LoadOrBuildSource;
var
  FN: string;
  Clock: Double;
begin
  if FSourceReady then
      Exit;
  FN := SourceFileName;
  FSourceFromFile := False;
  FSourceSaved := False;
  if FileExists(FN) then
    try
      FSource.LoadFromFile(FN);
      FSourceFromFile := (FSource.Width > 0) and (FSource.Height > 0);
    except
      FSourceFromFile := False;
    end;
  if not FSourceFromFile then
    begin
      Clock := PerfMs;
      BuildPhotoRaster(FSource, SRC_W, SRC_H);
      FBuildMs := PerfMs - Clock;
      try
        FSource.SaveToFile(FN);
        FSourceSaved := True;
      except
        FSourceSaved := False;
      end;
    end;
  FSourceReady := True;
end;

{ Build the three results and the difference map.  Called only when the target
  width changes, because the box pass over a megapixel source is not something a
  33 ms paint wants to repeat. }
procedure TImageSamplingScene.BuildTargets(const ATargetW: Integer);
var
  TW, TH, CurW, CurH, NextW, NextH: Integer;
  Clock: Double;
  Src, Dst: TMRaster;
  RSX, RSY: Single;
  RXX0, RXX1, RYY0, RYY1: Integer;
  CPm, CAm: Single;
begin
  Clock := PerfMs;

  TW := Round(ClampF(ATargetW, TW_MIN, TW_MAX));
  TH := Max(1, Round(TW * FSource.Height / FSource.Width));
  FPoint.SetSize(TW, TH);
  FChain.SetSize(TW, TH);
  FArea.SetSize(TW, TH);
  FDiff.SetSize(TW, TH);
  FPoint.ReadyBits;
  FChain.ReadyBits;
  FArea.ReadyBits;
  FDiff.ReadyBits;

  ResamplePoint(FSource, FPoint);
  BoxResample(FSource, FScratchA, FArea);

  { The octave chain: keep halving while the next step would still be at least
    twice the target, then finish with one exact box pass.  Halving is the same
    box filter with a scale of exactly two, so there is one implementation of
    the arithmetic, not two. }
  CurW := FSource.Width;
  CurH := FSource.Height;
  Src := nil;
  while (CurW div 2 >= TW) and (CurH div 2 >= TH) do
    begin
      NextW := CurW div 2;
      NextH := CurH div 2;
      { Three buffers: one ping, one pong, one always-empty temp for the
        horizontal pass.  Two buffers would let a step read a raster that the
        same step is overwriting. }
      if Src = nil then
          Dst := FScratchB
      else if Src = FScratchB then
          Dst := FScratchA
      else
          Dst := FScratchB;
      Dst.SetSize(NextW, NextH);
      Dst.ReadyBits;
      if Src = nil then
          BoxResample(FSource, FScratchC, Dst)
      else
          BoxResample(Src, FScratchC, Dst);
      Src := Dst;
      CurW := NextW;
      CurH := NextH;
    end;
  if Src = nil then
      BoxResample(FSource, FScratchC, FChain)
  else
      BoxResample(Src, FScratchC, FChain);

  RefreshDiff(FLastGain);

  FBuiltW := TW;
  FBuildMs := PerfMs - Clock;

  { Readings on the fine patch: its mean must survive and its contrast must not.
    A two pixel margin keeps the patch edges out of the numbers, because there
    the box kernel rightly mixes in the water around the squares. }
  RSX := FSource.Width / TW;
  RSY := FSource.Height / TH;
  RXX0 := Round(TW * FIN_X0) + 2;
  RXX1 := Round(TW * FIN_X1) - 2;
  RYY0 := Round(TH * CHK_Y0) + 2;
  RYY1 := Round(TH * CHK_Y1) - 2;
  RegionStats(FSource, Round(RXX0 * RSX), Round(RYY0 * RSY),
    Round(RXX1 * RSX), Round(RYY1 * RSY), FSrcMean, FPointStd);
  RegionStats(FPoint, RXX0, RYY0, RXX1, RYY1, FPointMean, FPointStd);
  RegionStats(FArea, RXX0, RYY0, RXX1, RYY1, FAreaMean, FAreaStd);

  { And on the coarse patch, where the shrink ratio alone decides the outcome. }
  RegionStats(FPoint, Round(TW * CHK_X0), Round(TH * CHK_Y0),
    Round(TW * CHK_X1), Round(TH * CHK_Y1), CPm, FCoarsePointStd);
  RegionStats(FArea, Round(TW * CHK_X0), Round(TH * CHK_Y0),
    Round(TW * CHK_X1), Round(TH * CHK_Y1), CAm, FCoarseAreaStd);
end;

{ The difference map is rebuilt on every gain change; it is a small raster, so
  that costs nothing compared with resampling the source again. }
procedure TImageSamplingScene.RefreshDiff(const AGain: Single);
var
  X, Y, DR, DG, DB: Integer;
  CA, CB: TRColor;
  PA, PB: PRColor;
  PD: PRColor;
begin
  if (FPoint.Width <> FDiff.Width) or (FPoint.Height <> FDiff.Height) then
      FDiff.SetSize(FPoint.Width, FPoint.Height);
  FDiff.ReadyBits;
  for Y := 0 to FDiff.Height - 1 do
    begin
      PA := FPoint.PixelPtr[0, Y];
      PB := FArea.PixelPtr[0, Y];
      PD := FDiff.PixelPtr[0, Y];
      for X := 0 to FDiff.Width - 1 do
        begin
          CA := PA^;
          CB := PB^;
          DR := Abs(((CA shr 16) and $FF) - ((CB shr 16) and $FF));
          DG := Abs(((CA shr 8) and $FF) - ((CB shr 8) and $FF));
          DB := Abs((CA and $FF) - (CB and $FF));
          { Amplified and clamped.  A zero difference reads as near black
            instead of as a coloured field, so white really means disagreement. }
          PD^ := RColor(ClampByte(Round(DR * AGain)), ClampByte(Round(DG * AGain)),
            ClampByte(Round(DB * AGain)), 255);
          Inc(PA);
          Inc(PB);
          Inc(PD);
        end;
    end;
  FBuiltGain := AGain;
end;

{ Cut the 1 : 1 loupe window once per parameter or size change.  Copying 45 000
  pixels is cheap; blitting the megapixel source through the picture path is
  not (it costs about 70 ms on this machine's GL, measured with --one-pic in
  demo 282). }
procedure TImageSamplingScene.RebuildCrop(const AWidth, AHeight: Integer);
var
  SX, SY, X, Y: Integer;
  SP, DP: PRColor;
begin
  if (AWidth < 4) or (AHeight < 4) then
      Exit;
  SX := Round((FSource.Width - AWidth) * FLastDetail);
  SY := Round((FSource.Height - AHeight) * 0.5);
  if SX < 0 then
      SX := 0;
  if SY < 0 then
      SY := 0;
  FCropX := SX;

  if (FCrop.Width <> AWidth) or (FCrop.Height <> AHeight) then
    begin
      FCrop.SetSize(AWidth, AHeight);
      FCrop.ReadyBits;
    end;
  FCropW := AWidth;
  FCropH := AHeight;

  for Y := 0 to AHeight - 1 do
    begin
      if SY + Y >= FSource.Height then
          Break;
      SP := FSource.PixelPtr[SX, SY + Y];
      DP := FCrop.PixelPtr[0, Y];
      for X := 0 to AWidth - 1 do
        begin
          if SX + X >= FSource.Width then
              Break;
          DP^ := SP^;
          Inc(SP);
          Inc(DP);
        end;
    end;
end;

{ -------------------------------- paint ----------------------------------- }

procedure TImageSamplingScene.DrawCell(D: TDrawEngine; const R: TDERect;
  APath: TSamplePath; const ATitle, ANote: string; AAccent: TDEColor);
var
  FX0, FY0, FW, FH, TY: Single;
  Raster: TMRaster;
  L1, L2: string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AAccent);
  D.DrawText(ATitle, 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText(ANote, 12, RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12,
    R[0, 1] + 46), MutedColor, False);

  { The frame follows the target's own aspect, so the result is shown at its true
    shape with no letterbox bars to confuse the comparison. }
  FW := Max(60, (R[1, 0] - R[0, 0]) - CELL_INSET);
  FH := FW * FSource.Height / FSource.Width;
  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - FW) * 0.5;
  FY0 := R[0, 1] + TITLE_H;
  D.FillBox(RectV2(FX0, FY0, FX0 + FW, FY0 + FH), C(0.012, 0.016, 0.024, 1));

  case APath of
    spPoint: Raster := FPoint;
    spChain: Raster := FChain;
    spArea: Raster := FArea;
  else
    Raster := FDiff;
  end;
  DrawRasterFit(D, RectV2(FX0, FY0, FX0 + FW, FY0 + FH), Raster);

  case APath of
    spPoint:
      begin
        L1 := 'one sample per output pixel';
        L2 := 'the naive resize';
      end;
    spChain:
      begin
        L1 := 'halve by two, then box';
        L2 := 'each octave: exact 2x2 mean';
      end;
    spArea:
      begin
        L1 := 'exact area average';
        L2 := 'fractional edges included';
      end;
  else
    begin
      L1 := Format('|direct - area| x %.0f', [FLastGain]);
      L2 := 'white means the two disagree';
    end;
  end;

  TY := FY0 + FH + 10;
  D.DrawText(Format('%d x %d', [Raster.Width, Raster.Height]), 13,
    RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18), InkColor, False);
  D.DrawText(L1, 12, RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34),
    AAccent, False);
  D.DrawText(L2, 12, RectV2(R[0, 0] + 18, TY + 34, R[1, 0] - 12, TY + 48),
    MutedColor, False);
end;

procedure TImageSamplingScene.DrawTable(D: TDrawEngine; const R: TDERect);
var
  Y, Pitch, XLabel, XValue, XNote: Single;
  TW, TH: Integer;

  procedure Line(const ALabel, AValue, ANote: string);
  begin
    D.DrawText(ALabel, 12, RectV2(XLabel, Y, XValue - 6, Y + 16), MutedColor, False);
    D.DrawText(AValue, 12, RectV2(XValue, Y, XNote - 6, Y + 16), InkColor, False);
    D.DrawText(ANote, 12, RectV2(XNote, Y, R[1, 0] - 14, Y + 16), AccentColor, False);
    Y := Y + Pitch;
  end;

begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('RESAMPLER TABLE', 13, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  XLabel := R[0, 0] + 16;
  XValue := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.34;
  XNote := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.68;
  Pitch := ClampF((R[1, 1] - R[0, 1] - 36) / 8, 16, 20);
  Y := R[0, 1] + 32;

  TW := FPoint.Width;
  TH := FPoint.Height;

  Line('SOURCE', Format('%d x %d px', [FSource.Width, FSource.Height]),
    Format('%.2f : 1', [FSource.Width / FSource.Height]));
  Line('TARGET', Format('%d x %d px', [TW, TH]),
    Format('%.2f : 1', [TW / Max(1, TH)]));
  Line('REDUCTION', Format('%.2f x per axis', [FSource.Width / TW]),
    Format('%.1f px per output', [Sqr(FSource.Width / TW)]));
  Line('MEAN, CHECKER', Format('src %.1f', [FSrcMean]),
    Format('point %.1f  area %.1f', [FPointMean, FAreaMean]));
  Line('CONTRAST', Format('point %.1f', [FPointStd]),
    Format('area %.1f', [FAreaStd]));
  Line('BUILD', Format('%.1f ms', [FBuildMs]), 'three paths, once');
  Line('DRAW', Format('%.1f ms', [FCellMs]), 'four cells');
end;

{ A 1 : 1 window into the source, with the footprint of one output pixel drawn
  on it.  At 4.27 : 1 that footprint is a 4.27 x 4.27 block of source pixels, and
  everything inside it has to become one colour.  That single rectangle is the
  whole aliasing story. }
procedure TImageSamplingScene.DrawLoupe(D: TDrawEngine; const R: TDERect);
var
  Inner: TDERect;
  W1, H1, Ratio, FootW, FootH, CX, CY: Single;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('1 : 1 LOUPE', 13, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  Inner := RectV2(R[0, 0] + 16, R[0, 1] + 30, R[1, 0] - 16, R[1, 1] - 36);
  W1 := Inner[1, 0] - Inner[0, 0];
  H1 := Inner[1, 1] - Inner[0, 1];
  if (W1 < 20) or (H1 < 20) then
      Exit;

  { Pick the window from the detail parameter, then draw it 1 : 1. }
  if (Round(W1) <> FCropW) or (Round(H1) <> FCropH) then
      RebuildCrop(Round(W1), Round(H1));
  D.FillBox(Inner, C(0.012, 0.016, 0.024, 1));
  if (FCrop.Width > 0) and (FCrop.Height > 0) then
      D.DrawPicture(FCrop, RectV2(0, 0, FCrop.Width, FCrop.Height), Inner, 1.0);
  D.DrawBox(Inner, C(0.30, 0.42, 0.54, 0.8), 1);

  Ratio := FSource.Width / Max(1, FPoint.Width);
  FootW := Max(2, Ratio);
  FootH := Max(2, Ratio);
  CX := (Inner[0, 0] + Inner[1, 0]) * 0.5;
  CY := (Inner[0, 1] + Inner[1, 1]) * 0.5;
  D.DrawBox(RectV2(CX - FootW * 0.5, CY - FootH * 0.5, CX + FootW * 0.5,
    CY + FootH * 0.5), AmberColor, 1);
  D.DrawText(Format('one output px = %.2f src px', [FootW]), 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 34, R[1, 0] - 14, R[1, 1] - 18), AmberColor, False);
  D.DrawText(Format('window %d..%d px', [FCropX, FCropX + Round(W1)]), 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 18, R[1, 0] - 14, R[1, 1] - 4), MutedColor, False);
end;

{ Contrast meter: two bars, the point result and the area result, on the same
  scale.  A bar chart is the honest shape for "this one kept the checker and
  that one did not". }
procedure TImageSamplingScene.DrawMeter(D: TDrawEngine; const R: TDERect);
var
  BarL: TDERect;
  Y, Scale, W: Single;
  V: array [0 .. 1] of Single;
  I: Integer;
  Labels: array [0 .. 1] of string;
  Cols: array [0 .. 1] of TDEColor;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('CHECKER CONTRAST', 13, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);
  D.DrawText('std dev of the 2 px checker', 12,
    RectV2(R[0, 0] + 16, R[0, 1] + 28, R[1, 0] - 14, R[0, 1] + 44), MutedColor,
    False);

  V[0] := FPointStd;
  V[1] := FAreaStd;
  Labels[0] := Format('DIRECT  %.1f', [V[0]]);
  Labels[1] := Format('AREA    %.1f', [V[1]]);
  Cols[0] := AmberColor;
  Cols[1] := GreenColor;

  Scale := Max(1, Max(V[0], V[1]));
  W := (R[1, 0] - R[0, 0]) - 116;
  Y := R[0, 1] + 56;
  for I := 0 to 1 do
    begin
      D.DrawText(Labels[I], 12, RectV2(R[0, 0] + 16, Y, R[0, 0] + 106, Y + 16),
        InkColor, False);
      BarL := RectV2(R[0, 0] + 110, Y + 2, R[0, 0] + 110 + W * V[I] / Scale, Y + 14);
      D.FillBox(RectV2(R[0, 0] + 110, Y + 2, R[0, 0] + 110 + W, Y + 14),
        C(0.09, 0.12, 0.16, 1));
      D.FillBox(BarL, Cols[I]);
      Y := Y + 26;
    end;

  if FPointStd > 0.01 then
      D.DrawText(Format('area is %.0f %% of direct contrast',
        [FAreaStd / FPointStd * 100]), 10,
        RectV2(R[0, 0] + 16, R[1, 1] - 34, R[1, 0] - 14, R[1, 1] - 18), AccentColor,
        False);
  D.DrawText(Format('mean %.1f -> %.1f, moire %.0f %%',
    [FSrcMean, FAreaMean, FCoarseAreaStd / Max(0.01, FCoarsePointStd) * 100]), 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 18, R[1, 0] - 14, R[1, 1] - 2), MutedColor, False);
end;

procedure TImageSamplingScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTable, RLoupe, RMeter: TDERect;
  TW, CellW, BoxW, BoxH: Single;
  Clock: Double;
begin
  LoadOrBuildSource;

  TW := ClampF(Ctx.LiveParam[0], TW_MIN, TW_MAX);
  FLastDetail := ClampF(Ctx.LiveParam[1] / 100, 0, 1);
  FLastGain := ClampF(Ctx.LiveParam[2], 1, 6);
  FLastTW := TW;

  { The loupe is the only thing on the page whose picture depends on a free
    parameter, so the animation sweeps it and leaves the results alone. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
      FLastDetail := ClampF(FLastDetail + 0.35 * Triangle(Ctx.Time * 0.18), 0, 1);

  { Rebuild only on a real change: the box pass reads a megapixel, and a paint
    must stay cheap.  The difference map alone follows the gain. }
  if Round(TW) <> FBuiltW then
      BuildTargets(Round(TW))
  else if Abs(FLastGain - FBuiltGain) > 0.01 then
      RefreshDiff(FLastGain);

  FCellMs := 0;

  DrawHeader(D, Ctx, '_283  SAMPLING', 'IMAGE SAMPLING LAB',
    'one photograph shrunk three ways: nearest sample, octave chain, exact area average');

  { The shared ContentRect is a 1600 page design; derive the strip from Ctx so
    the 1240 window draws inside its own canvas. }
  R := RectV2(62, 232, Ctx.Width - 62, Ctx.Height - 92);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;
  BoxW := Max(60, CellW - CELL_INSET);
  BoxH := BoxW * FSource.Height / FSource.Width;

  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.72),
    Round(TITLE_H + BoxH + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { Picture commands are queued and rasterised on flush, so the honest cost of
    the four cells is the flush that follows them. }
  D.Flush;
  Clock := PerfMs;

  Cell := RectV2(RowA[0, 0], RowA[0, 1], RowA[0, 0] + CellW, RowA[1, 1]);
  DrawCell(D, Cell, spPoint, 'DIRECT', 'the naive resize', AmberColor);
  Cell := RectV2(RowA[0, 0] + CellW + GUTTER, RowA[0, 1],
    RowA[0, 0] + CellW * 2 + GUTTER, RowA[1, 1]);
  DrawCell(D, Cell, spChain, 'HALF CHAIN', 'halve by two, then one box pass',
    AccentColor);
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 2, RowA[0, 1],
    RowA[0, 0] + CellW * 3 + GUTTER * 2, RowA[1, 1]);
  DrawCell(D, Cell, spArea, 'AREA BOX', 'the reference: exact area average',
    GreenColor);
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 3, RowA[0, 1],
    RowA[0, 0] + CellW * 4 + GUTTER * 3, RowA[1, 1]);
  DrawCell(D, Cell, spDiff, 'DIFF', 'where the first and third disagree',
    PinkColor);

  D.Flush;
  FCellMs := PerfMs - Clock;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RTable := RectV2(RowB[0, 0], RowB[0, 1],
        RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RLoupe := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1],
        RTable[1, 0] + GUTTER + CellW, RowB[1, 1]);
      RMeter := RectV2(RLoupe[1, 0] + GUTTER, RowB[0, 1],
        RLoupe[1, 0] + GUTTER + CellW, RowB[1, 1]);
      DrawTable(D, RTable);
      DrawLoupe(D, RLoupe);
      DrawMeter(D, RMeter);
    end;

  DrawFooter(D, Ctx,
    'Three resamplers, four pictures drawn 1:1 through TDrawEngine.DrawPicture; the shared photograph carries hairlines, a checkerboard and rings as bait.');
end;

function TImageSamplingScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Ratio: Single;
  SrcF, PtF, AreaF, Dummy: Single;
begin
  Ok := True;
  Ratio := FSource.Width / Max(1, FPoint.Width);

  ALog.Add(Format('adt:target=%s size=%dx%d ratio=%.3f', [
    OkStr((FPoint.Width >= TW_MIN) and (FPoint.Width <= TW_MAX)),
    FPoint.Width, FPoint.Height, Ratio]));
  Ok := Ok and (FPoint.Width >= TW_MIN) and (FPoint.Width <= TW_MAX);
  Ok := Ok and (Abs(FPoint.Height - Round(FPoint.Width * FSource.Height /
    FSource.Width)) <= 1);

  { An exact area average keeps the mean of the whole frame at any ratio; a point
    sample has no such obligation, so only the area path is graded here. }
  RegionStats(FSource, 0, 0, FSource.Width - 1, FSource.Height - 1, SrcF, Dummy);
  RegionStats(FPoint, 0, 0, FPoint.Width - 1, FPoint.Height - 1, PtF, Dummy);
  RegionStats(FArea, 0, 0, FArea.Width - 1, FArea.Height - 1, AreaF, Dummy);
  ALog.Add(Format('adt:mean=%s src=%.2f point=%.2f area=%.2f tol=1.0', [
    OkStr(Abs(AreaF - SrcF) <= 1.0), SrcF, PtF, AreaF]));
  Ok := Ok and (Abs(AreaF - SrcF) <= 1.0);

  { The fine checker has to go quiet: at every width this page offers its period
    falls well inside the box kernel, so an area average turns it grey while a
    point sample keeps whole squares.  Theory sets the bound: at the widest
    setting the box kernel is 2.13 source pixels over a 4 pixel period, an MTF of
    0.59 per axis, so 0.35 combined is expected - 0.40 leaves slack while still
    failing a one-axis filter (0.59) or no filter at all (1.0). }
  ALog.Add(Format('adt:checker=%s point_std=%.2f area_std=%.2f share=%.2f', [
    OkStr(FAreaStd <= FPointStd * 0.40),
    FPointStd, FAreaStd, FAreaStd / Max(0.01, FPointStd)]));
  Ok := Ok and (FAreaStd <= FPointStd * 0.40);

  { The coarse checker is the opposite case and is reported, not graded: four
    source pixels per output pixel is a moire, and how deep it runs is decided by
    the kernel, not by correctness. }
  ALog.Add(Format('adt:moire=info coarse_point_std=%.2f coarse_area_std=%.2f share=%.2f', [
    FCoarsePointStd, FCoarseAreaStd,
    FCoarseAreaStd / Max(0.01, FCoarsePointStd)]));

  if FBuildMs > 0 then
      ALog.Add(Format('adt:draw=ok build_ms=%.1f cell_ms=%.1f', [FBuildMs, FCellMs]))
  else
      ALog.Add('adt:draw=not-measured');

  if FSourceFromFile then
      ALog.Add('adt:source=file')
  else if FSourceSaved then
      ALog.Add('adt:source=synth+saved')
  else
      ALog.Add('adt:source=synth');

  if Ok then
      ALog.Add('adt:state=ok')
  else
      ALog.Add('adt:state=failed');
  Result := Ok;
end;

procedure TImageSamplingScene.Report(const ALog: TStrings);
const
  { The two ends of the width slider and its default: one capture then proves
    the claim at every ratio this page can produce, not just the one on screen. }
  SWEEP: array [0 .. 2] of Integer = (120, 240, 480);
var
  I, Keep: Integer;
begin
  Keep := Round(FLastTW);
  for I := Low(SWEEP) to High(SWEEP) do
    begin
      BuildTargets(SWEEP[I]);
      ALog.Add(Format('adt:sweep width=%d', [SWEEP[I]]));
      CheckReadings(ALog);
    end;
  BuildTargets(Keep);
end;

function NewImageSamplingScene: TDemoScene;
begin
  Result := TImageSamplingScene.Create;
end;

end.
