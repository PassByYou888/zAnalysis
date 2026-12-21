unit _283_ImageSamplingLabFrm;

{ The resamplers walk clamped pixel pointers inside a row; pointer arithmetic
  keeps that loop as tight as the arithmetic allows. }
{$POINTERMATH ON}

{
  IMAGE SAMPLING LAB - form and scene (demo 283)

  WHAT THIS DEMO DOES
  -------------------
  Shrinks the same 1024 x 640 photograph three ways and puts the three results
  side by side at their true size, plus an amplified difference map.

    DIRECT     one sample per output pixel, nearest neighbour.  This is what a
               naive resize does, and it is what turns a checkerboard into
               noise and a hairline into a dashed line
    HALF CHAIN the same picture halved repeatedly (each step an exact 2 x 2
               average) until it is within one octave of the target, then a
               final box pass.  Cheap, and the usual fix in a renderer
    AREA BOX   one exact area weighted average from the source to the target,
               fractional edges included.  The reference answer
    DIFF       |direct - area| per channel, multiplied by the gain parameter

  WHY IT IS A SEPARATE PAGE
  -------------------------
  Demo 282 answered "where does the picture go".  This one answers "what
  happens to the pixels on the way in".  At 4 : 1 and beyond, the difference
  between the three paths is not a matter of taste: lines vanish, checkerboards
  flip, and a small icon becomes a grey smear.

  THE PICTURE IS THE TEST
  -----------------------
  The shared photograph carries three deliberate targets: one pixel hairlines
  every 16th column of the sky, a hard 8 px checkerboard in the water, and a
  set of concentric one pixel rings.  Each one is at a different frequency, so
  the three resamplers fail differently on each, and the checker region also
  gives the page a number to check itself against: an exact area average must
  average a black and white checker to grey, a point sample cannot.

  THE CHAIN
    1  source     built once, written beside the exe as <exe>_source.png, read
                  back from there on later runs, exactly like demo 282
    2  resample   three ways into the target size; rebuilt only when the target
                  width changes
    3  draw       all four rasters go through TDrawEngine.DrawPicture at 1 : 1,
                  so what the page shows is the resampler, not the engine's own
                  filter.  The engine is the presenter here, not the subject
    4  verify     mean preservation and the checker contrast ratio are checked,
                  so "the box filter is better" is a measurement, not a claim

  PARAMETERS
    TARGET WIDTH   120 .. 480 px   the width everything is shrinking to
    DETAIL X       0 .. 100 %      which slice of the source the 1 : 1 loupe
                                   looks at
    DIFF GAIN      1 .. 6 x        how hard the difference map is amplified

  READINGS (written to <exe>_run.log)
    adt:target   target size and the reduction ratio
    adt:mean     grey mean of the source, of the point result, of the area one
    adt:checker  contrast of the checker region after each resampler; the area
                 result must be far flatter than the point one
    adt:draw     build and cell milliseconds
    adt:state    ok only when every check passes

  PANELS
    DIRECT / HALF CHAIN / AREA BOX / DIFF   the four results at true size
    RESAMPLER TABLE                         sizes, ratios and the numbers
    1 : 1 LOUPE                             the source at 1 : 1 with one target
                                            pixel's footprint drawn on it
    CONTRAST METER                          the checker region after each path

  TRY THIS
    * TARGET WIDTH at 480: the direct result already shows the checker breaking
      into beats, while the area result is grey and quiet.
    * TARGET WIDTH at 120: the sun keeps its glow in the area result and turns
      into a hard disc with a ragged edge in the direct one.
    * DIFF GAIN at 6: the diff map stops looking like a photo and turns into a
      map of where the two resamplers disagree - which is exactly the edges,
      the checker and the rings.
}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  System.StrUtils,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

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
    FSlots: array [TSamplePath] of TRasterSlot;
    FSourceSlot: TRasterSlot;
    FSourceFromFile: Boolean;
    FSourceSaved: Boolean;
    FSourceReady: Boolean;
    FBuildMs: Double;
    FCellMs: Double;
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
    procedure LoadOrBuildSource;
    function SourceFileName: string;
    procedure BuildTargets(const ATargetW: Integer);
    procedure RefreshDiff(const AGain: Single);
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

  T_283_ImageSamplingLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TImageSamplingScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _283_ImageSamplingLabForm: T_283_ImageSamplingLabForm;

implementation

{$R *.fmx}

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

{ ------------------------------ resamplers -------------------------------- }

{ Nearest neighbour.  One source pixel per output pixel, chosen by the centre
  of the output pixel: the shortest possible description of a naive resize. }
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
  Meta: TDemoMeta;
  P: TSamplePath;
begin
  Meta.FileBase := '_283_ImageSamplingLab';
  Meta.Title := 'IMAGE SAMPLING LAB';
  Meta.Subtitle :=
    'one photograph shrunk three ways: what a naive sample, an octave chain and an exact area average do to it';
  Meta.Description :=
    'The shared test photograph reduced to 120..480 px wide by nearest neighbour, ' +
    'by repeated halving and by an exact box filter, with an amplified difference map.';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'TARGET WIDTH', TW_MIN, TW_MAX, 240, ' px');
  SetLiveParamSpec(1, 'DETAIL X', 0, 100, 30, ' %');
  SetLiveParamSpec(2, 'DIFF GAIN', 1, 6, 3, ' x');
  PhaseCount := 1;

  FSource := TMRaster.Create;
  FPoint := TMRaster.Create;
  FChain := TMRaster.Create;
  FArea := TMRaster.Create;
  FDiff := TMRaster.Create;
  FScratchA := TMRaster.Create;
  FScratchB := TMRaster.Create;
  FScratchC := TMRaster.Create;
  FSourceSlot := TRasterSlot.Create;
  for P := Low(TSamplePath) to High(TSamplePath) do
      FSlots[P] := TRasterSlot.Create;
  FBuiltW := 0;
  FBuiltGain := 0;
  FLastTW := 240;
  FLastDetail := 0.3;
  FLastGain := 3;
end;

destructor TImageSamplingScene.Destroy;
var
  P: TSamplePath;
begin
  for P := Low(TSamplePath) to High(TSamplePath) do
      FSlots[P].Free;
  FSourceSlot.Free;
  FScratchC.Free;
  FScratchB.Free;
  FScratchA.Free;
  FDiff.Free;
  FArea.Free;
  FChain.Free;
  FPoint.Free;
  FSource.Free;
  inherited Destroy;
end;

function TImageSamplingScene.SourceFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_source.png';
end;

procedure TImageSamplingScene.LoadOrBuildSource;
var
  FN: string;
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
      BuildPhotoRaster(FSource, SRC_W, SRC_H);
      try
        FSource.SaveToFile(FN);
        FSourceSaved := True;
      except
        FSourceSaved := False;
      end;
    end;
  FSourceSlot.Invalidate;
  FSourceReady := True;
end;

{ Build the three results and the difference map.  Called only when the target
  width changes, because the box pass over a megapixel source is not something
  a 33 ms paint wants to repeat. }
procedure TImageSamplingScene.BuildTargets(const ATargetW: Integer);
var
  TW, TH, CurW, CurH, NextW, NextH: Integer;
  Clock: TStopwatch;
  Src, Dst: TMRaster;
begin
  Clock := TStopwatch.StartNew;

  TW := EnsureRange(ATargetW, TW_MIN, TW_MAX);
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
  FBuildMs := Clock.Elapsed.TotalMilliseconds;

  { Readings on the fine patch: its mean must survive and its contrast must not.
    A two pixel margin keeps the patch edges out of the numbers, because there
    the box kernel rightly mixes in the water around the squares. }
  var RSX := FSource.Width / TW;
  var RSY := FSource.Height / TH;
  var RXX0 := Round(TW * FIN_X0) + 2;
  var RXX1 := Round(TW * FIN_X1) - 2;
  var RYY0 := Round(TH * CHK_Y0) + 2;
  var RYY1 := Round(TH * CHK_Y1) - 2;
  RegionStats(FSource, Round(RXX0 * RSX), Round(RYY0 * RSY),
    Round(RXX1 * RSX), Round(RYY1 * RSY), FSrcMean, FPointStd);
  RegionStats(FPoint, RXX0, RYY0, RXX1, RYY1, FPointMean, FPointStd);
  RegionStats(FArea, RXX0, RYY0, RXX1, RYY1, FAreaMean, FAreaStd);

  { And on the coarse patch, where the shrink ratio alone decides the outcome. }
  var CPm, CAm: Single;
  RegionStats(FPoint, Round(TW * CHK_X0), Round(TH * CHK_Y0),
    Round(TW * CHK_X1), Round(TH * CHK_Y1), CPm, FCoarsePointStd);
  RegionStats(FArea, Round(TW * CHK_X0), Round(TH * CHK_Y0),
    Round(TW * CHK_X1), Round(TH * CHK_Y1), CAm, FCoarseAreaStd);

  FSlots[spPoint].Invalidate;
  FSlots[spChain].Invalidate;
  FSlots[spArea].Invalidate;
  FSlots[spDiff].Invalidate;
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
          { Amplified and clamped, then faded into a dark base so a zero
            difference reads as near black instead of as a coloured field. }
          PD^ := RColor(ClampByte(Round(DR * AGain)), ClampByte(Round(DG * AGain)),
            ClampByte(Round(DB * AGain)), 255);
          Inc(PA);
          Inc(PB);
          Inc(PD);
        end;
    end;
  FSlots[spDiff].Invalidate;
  FBuiltGain := AGain;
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
  D.DrawText(ANote, 10, RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12,
    R[0, 1] + 46), MutedColor, False);

  { The frame follows the target's own aspect, so the result is shown at its
    true shape with no letterbox bars to confuse the comparison. }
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
  FSlots[APath].Draw(D, RectV2(FX0, FY0, FX0 + FW, FY0 + FH), Raster);

  case APath of
    spPoint:
      begin
        L1 := 'nearest neighbour';
        L2 := 'one sample per output pixel';
      end;
    spChain:
      begin
        L1 := 'repeated halving, then box';
        L2 := 'each octave is an exact 2 x 2 mean';
      end;
    spArea:
      begin
        L1 := 'exact area average';
        L2 := 'fractional edges included';
      end;
  else
    L1 := Format('|direct - area| x %.0f', [FLastGain]);
    L2 := 'white means the two disagree';
  end;

  TY := FY0 + FH + 10;
  D.DrawText(Format('%d x %d', [Raster.Width, Raster.Height]), 11,
    RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18), InkColor, False);
  D.DrawText(L1, 9, RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34),
    AccentColor, False);
  D.DrawText(L2, 9, RectV2(R[0, 0] + 18, TY + 32, R[1, 0] - 12, TY + 46),
    MutedColor, False);
end;

procedure TImageSamplingScene.DrawTable(D: TDrawEngine; const R: TDERect);
var
  Y, XLabel, XValue, XNote: Single;
  TW, TH: Integer;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('RESAMPLER TABLE', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  XLabel := R[0, 0] + 16;
  XValue := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.34;
  XNote := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.68;
  Y := R[0, 1] + 32;

  TW := FPoint.Width;
  TH := FPoint.Height;

  D.DrawText('SOURCE', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%d x %d px', [FSource.Width, FSource.Height]), 10,
    RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
  D.DrawText(Format('%.2f : 1', [FSource.Width / FSource.Height]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('TARGET', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%d x %d px', [TW, TH]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText(Format('%.2f : 1', [TW / Max(1, TH)]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('REDUCTION', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.2f x per axis', [FSource.Width / TW]), 10,
    RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
  D.DrawText(Format('%.1f px per output', [Sqr(FSource.Width / TW)]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('MEAN, CHECKER', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('src %.1f', [FSrcMean]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText(Format('point %.1f  /  area %.1f', [FPointMean, FAreaMean]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('CONTRAST', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('point %.1f', [FPointStd]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText(Format('area %.1f', [FAreaStd]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('BUILD', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.1f ms', [FBuildMs]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText('three paths, once', 10, RectV2(XNote, Y, R[1, 0] - 14, Y + 18),
    AccentColor, False);
  Y := Y + 18;

  D.DrawText('DRAW', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.1f ms', [FCellMs]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText('four cells', 10, RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
end;

{ A 1 : 1 window into the source, with the footprint of one output pixel drawn
  on it.  At 4.27 : 1 that footprint is a 4.27 x 4.27 block of source pixels,
  and everything inside it has to become one colour.  That single rectangle is
  the whole aliasing story. }
procedure TImageSamplingScene.DrawLoupe(D: TDrawEngine; const R: TDERect);
var
  Inner: TDERect;
  W1, H1, SX, SY, Ratio, FootW, FootH, CX, CY: Single;
  Bmp: TBitmap;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('1 : 1 LOUPE', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  Inner := RectV2(R[0, 0] + 16, R[0, 1] + 30, R[1, 0] - 16, R[1, 1] - 34);
  W1 := Inner[1, 0] - Inner[0, 0];
  H1 := Inner[1, 1] - Inner[0, 1];
  if (W1 < 20) or (H1 < 20) then
      Exit;

  { Pick the window from the detail parameter, then draw it 1 : 1. }
  SX := (FSource.Width - W1) * FLastDetail;
  SY := (FSource.Height - H1) * 0.5;
  Bmp := FSourceSlot.BitmapOf(FSource);
  D.FillBox(Inner, C(0.012, 0.016, 0.024, 1));
  if Bmp <> nil then
      D.DrawPicture(Bmp, RectV2(SX, SY, SX + W1, SY + H1), Inner, 1.0);
  D.DrawBox(Inner, C(0.30, 0.42, 0.54, 0.8), 1);

  Ratio := FSource.Width / Max(1, FPoint.Width);
  FootW := Max(2, Ratio);
  FootH := Max(2, Ratio);
  CX := (Inner[0, 0] + Inner[1, 0]) * 0.5;
  CY := (Inner[0, 1] + Inner[1, 1]) * 0.5;
  D.DrawBox(RectV2(CX - FootW * 0.5, CY - FootH * 0.5, CX + FootW * 0.5,
    CY + FootH * 0.5), AmberColor, 1);
  D.DrawText(Format('one output pixel = %.2f x %.2f source px', [FootW, FootH]), 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 32, R[1, 0] - 14, R[1, 1] - 18), AmberColor, False);
  D.DrawText(Format('source window %d..%d px', [Round(SX), Round(SX + W1)]), 9,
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
  D.DrawText('CHECKER CONTRAST', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);
  D.DrawText('std deviation inside the 2 px checkerboard, in grey levels', 9,
    RectV2(R[0, 0] + 16, R[0, 1] + 26, R[1, 0] - 14, R[0, 1] + 42), MutedColor,
    False);

  V[0] := FPointStd;
  V[1] := FAreaStd;
  Labels[0] := Format('DIRECT  %.1f', [V[0]]);
  Labels[1] := Format('AREA    %.1f', [V[1]]);
  Cols[0] := AmberColor;
  Cols[1] := GreenColor;

  Scale := Max(1, Max(V[0], V[1]));
  W := (R[1, 0] - R[0, 0]) - 116;
  Y := R[0, 1] + 62;
  for I := 0 to 1 do
    begin
      D.DrawText(Labels[I], 9, RectV2(R[0, 0] + 16, Y, R[0, 0] + 106, Y + 16),
        InkColor, False);
      BarL := RectV2(R[0, 0] + 110, Y + 2, R[0, 0] + 110 + W * V[I] / Scale, Y + 14);
      D.FillBox(RectV2(R[0, 0] + 110, Y + 2, R[0, 0] + 110 + W, Y + 14),
        C(0.09, 0.12, 0.16, 1));
      D.FillBox(BarL, Cols[I]);
      Y := Y + 26;
    end;

  if FPointStd > 0.01 then
      D.DrawText(Format('fine patch: area is %.0f %% of the direct contrast',
        [FAreaStd / FPointStd * 100]), 9,
        RectV2(R[0, 0] + 16, R[1, 1] - 34, R[1, 0] - 14, R[1, 1] - 18), AccentColor,
        False);
  D.DrawText(Format('mean %.1f -> %.1f   |   8 px patch moire %.0f %%',
    [FSrcMean, FAreaMean, FCoarseAreaStd / Max(0.01, FCoarsePointStd) * 100]), 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 18, R[1, 0] - 14, R[1, 1] - 2), MutedColor, False);
end;

procedure TImageSamplingScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTable, RLoupe, RMeter: TDERect;
  TW, CellW, BoxW, BoxH: Single;
  Clock: TStopwatch;
begin
  LoadOrBuildSource;

  TW := EnsureRange(Ctx.LiveParam[0], TW_MIN, TW_MAX);
  FLastDetail := EnsureRange(Ctx.LiveParam[1] / 100, 0, 1);
  FLastGain := EnsureRange(Ctx.LiveParam[2], 1, 6);
  FLastTW := TW;

  { The loupe is the only thing on the page whose picture depends on a free
    parameter, so the animation sweeps it and leaves the results alone. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
      FLastDetail := EnsureRange(FLastDetail + 0.35 * Triangle(Ctx.Time * 0.18),
        0, 1);

  { Rebuild only on a real change: the box pass reads a megapixel, and a paint
    must stay cheap.  The difference map alone follows the gain. }
  if Round(TW) <> FBuiltW then
      BuildTargets(Round(TW))
  else if Abs(FLastGain - FBuiltGain) > 0.01 then
      RefreshDiff(FLastGain);

  FCellMs := 0;

  DrawHeader(D, Ctx, '_283  SAMPLING', 'IMAGE SAMPLING LAB',
    'one photograph shrunk three ways: nearest sample, octave chain, exact area average',
    'Z.DRAWENGINE  /  PICTURES AT TRUE SIZE', 'THREE PATHS + DIFF');

  R := ContentRect(Ctx);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;
  BoxW := Max(60, CellW - CELL_INSET);
  BoxH := BoxW * FSource.Height / FSource.Width;

  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.72),
    Round(TITLE_H + BoxH + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { The engine books picture commands and rasterises them on flush, so the
    honest cost of the four cells is the flush that follows them. }
  D.Flush;
  Clock := TStopwatch.StartNew;

  Cell := ColumnRect(RowA, 0, CELLS, GUTTER);
  DrawCell(D, Cell, spPoint, 'DIRECT', 'the naive resize: one sample per pixel',
    AmberColor);
  Cell := ColumnRect(RowA, 1, CELLS, GUTTER);
  DrawCell(D, Cell, spChain, 'HALF CHAIN', 'halve by two, then one box pass',
    AccentColor);
  Cell := ColumnRect(RowA, 2, CELLS, GUTTER);
  DrawCell(D, Cell, spArea, 'AREA BOX', 'the reference: exact area average',
    GreenColor);
  Cell := ColumnRect(RowA, 3, CELLS, GUTTER);
  DrawCell(D, Cell, spDiff, 'DIFF', 'where the first and the third disagree',
    PinkColor);

  D.Flush;
  FCellMs := Clock.Elapsed.TotalMilliseconds;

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
    'Three resamplers, four pictures drawn 1:1 through TDrawEngine.DrawPicture; the shared photograph carries hairlines, a checkerboard and rings as bait.',
    Format('BUILD %.1f ms  /  CELLS %.1f ms', [FBuildMs, FCellMs]));
end;

function TImageSamplingScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Ratio: Single;
begin
  Ok := True;
  Ratio := FSource.Width / Max(1, FPoint.Width);

  ALog.Add(Format('adt:target=%s size=%dx%d ratio=%.3f', [
    OkStr((FPoint.Width >= TW_MIN) and (FPoint.Width <= TW_MAX)),
    FPoint.Width, FPoint.Height, Ratio]));
  Ok := Ok and (FPoint.Width >= TW_MIN) and (FPoint.Width <= TW_MAX);
  Ok := Ok and (Abs(FPoint.Height - Round(FPoint.Width * FSource.Height /
    FSource.Width)) <= 1);

  { An exact area average keeps the mean of the whole frame at any ratio; a
    point sample has no such obligation, so only the area path is graded here. }
  var SrcF, PtF, AreaF, Dummy: Single;
  RegionStats(FSource, 0, 0, FSource.Width - 1, FSource.Height - 1, SrcF, Dummy);
  RegionStats(FPoint, 0, 0, FPoint.Width - 1, FPoint.Height - 1, PtF, Dummy);
  RegionStats(FArea, 0, 0, FArea.Width - 1, FArea.Height - 1, AreaF, Dummy);
  ALog.Add(Format('adt:mean=%s src=%.2f point=%.2f area=%.2f tol=1.0', [
    OkStr(Abs(AreaF - SrcF) <= 1.0), SrcF, PtF, AreaF]));
  Ok := Ok and (Abs(AreaF - SrcF) <= 1.0);

  { The fine checker has to go quiet: at every width this page offers its period
    falls well inside the box kernel, so an area average turns it grey while a
    point sample keeps whole squares.  Theory sets the bound: at the widest
    setting the box kernel is 2.13 source pixels over a 4 pixel period, an MTF
    of 0.59 per axis, so 0.35 combined is expected - 0.40 leaves slack while
    still failing a one-axis filter (0.59) or no filter at all (1.0). }
  ALog.Add(Format('adt:checker=%s point_std=%.2f area_std=%.2f share=%.2f', [
    OkStr(FAreaStd <= FPointStd * 0.40),
    FPointStd, FAreaStd, FAreaStd / Max(0.01, FPointStd)]));
  Ok := Ok and (FAreaStd <= FPointStd * 0.40);

  { The coarse checker is the opposite case and is reported, not graded: four
    source pixels per output pixel is a moire, and how deep it runs is decided
    by the kernel, not by correctness. }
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

{ -------------------------------- the form -------------------------------- }

procedure T_283_ImageSamplingLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TImageSamplingScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  FHost.ParseCommandLine;
end;

procedure T_283_ImageSamplingLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_283_ImageSamplingLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_283_ImageSamplingLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_283_ImageSamplingLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_283_ImageSamplingLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_283_ImageSamplingLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_283_ImageSamplingLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_283_ImageSamplingLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_283_ImageSamplingLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_283_ImageSamplingLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_283_ImageSamplingLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_283_ImageSamplingLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_283_ImageSamplingLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
