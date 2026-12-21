unit _320_JuliaLabFrm;

{
  JULIA RASTER  (demo 320)
  -------------------------

  The picture is the arithmetic and the cost is pixels times iterations.
  The left cell is the field, the right cell is the escape band histogram,
  the cards carry the numbers.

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
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Reference,
  MotionDemo.Chrome,
  MotionDemo.Kit,
  MotionDemo.Host;

type
  TJuliaScene = class(TDemoScene)
  private
    FRaster: TMRaster;
    FSlot: TRasterSlot;
    Hist: array [0 .. 31] of Integer;
    RowN: array [0 .. 319] of Integer;
    RW, RH, Iter, FFrame, SetCount, LastIter, Bands: Integer;
    FSpeed, FZoom, Theta: Single;
    AvgMu, MaxAbs, PanX, PanY: Single;
    BuildMs, DrawMs: Double;
    procedure BuildRaster;
    function PaletteOf(const AMu: Single): TDEColor;
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_320_JuliaLabForm = class(TForm)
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
    FScene: TJuliaScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _320_JuliaLabForm: T_320_JuliaLabForm;

implementation

{$R *.fmx}

const
  JW = 288;
  JH = 112;

constructor TJuliaScene.Create;
begin
  Meta.FileBase := '_320_JuliaLab';
  Meta.Title := 'JULIA RASTER';
  Meta.Subtitle :=
    'one complex multiply per pixel, and a full texture is rebuilt every frame';
  Meta.Description :=
    'every pixel starts at zero -> z becomes z squared plus c -> the pixel escapes or it does not -> the escape count picks a colour -> the strength of the field is the fraction of pixels that never escape';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'ITER', 24, 120, 64, '');
  SetLiveParamSpec(1, 'ZOOM', 0.7, 2.6, 1.0, 'x');
  SetLiveParamSpec(2, 'SPEED', 0.2, 1.4, 0.60, 'x');

  PhaseCount := 1;
  RW := JW;
  RH := JH;
  Iter := 48;
  LastIter := -1;
  FZoom := 1.0;
  FSpeed := 0.60;
  FFrame := 0;
  Theta := 0.35;
  PanX := 0;
  PanY := 0;

  FRaster := TMRaster.Create;
  FSlot := TRasterSlot.Create;

  BuildRaster;
end;

destructor TJuliaScene.Destroy;
begin
  FSlot.Free;
  FRaster.Free;
  inherited;
end;

function TJuliaScene.PaletteOf(const AMu: Single): TDEColor;
var
  T, V: Single;
begin
  T := Frac(0.72 - AMu * 0.045);
  V := 0.42 + 0.52 * Frac(AMu * 0.11);
  Result := Hsv(T, 0.66, V);
end;

{ The whole picture, rebuilt from scratch.  Two complex multiplies and two
  adds per iteration, and nothing is cached between frames: the parameter c
  moves, so every pixel really is new. }
procedure TJuliaScene.BuildRaster;
var
  X, Y, N, K, Bucket: Integer;
  P: PRColor;
  CR, CI, ZR, ZI, ZR2, ZI2, R2, Sx, Sy, VX, VY, Mu: Single;
  Sum: Single;
  BandsSeen: array [0 .. 31] of Boolean;
  CRed, CGrn, CBlu: Byte;
  Col: TDEColor;
  Clock: TStopwatch;
begin
  Clock := TStopwatch.StartNew;

  if (FRaster.Width <> RW) or (FRaster.Height <> RH) then
      FRaster.SetSize(RW, RH);
  FRaster.ReadyBits;

  { c has to sit inside the connected region or the picture is dust: the point
    is on the rabbit bulb and c circles it slightly, so the set keeps its body
    and the whole shape breathes. }
  CR := -0.12 + 0.055 * Cos(Theta);
  CI := 0.74 + 0.055 * Sin(Theta);

  for K := 0 to 31 do
    begin
      Hist[K] := 0;
      BandsSeen[K] := False;
    end;

  Sum := 0;
  SetCount := 0;
  MaxAbs := 0;

  Sx := 3.2 / FZoom;
  Sy := Sx * RH / RW;

  for Y := 0 to RH - 1 do
    begin
      P := FRaster.PixelPtr[0, Y];
      VY := (Y / (RH - 1) - 0.5) * Sy + PanY;
      for X := 0 to RW - 1 do
        begin
          VX := (X / (RW - 1) - 0.5) * Sx + PanX;

          ZR := VX;
          ZI := VY;
          N := 0;
          R2 := ZR * ZR + ZI * ZI;
          while (N < Iter) and (R2 <= 4.0) do
            begin
              ZR2 := ZR * ZR;
              ZI2 := ZI * ZI;
              ZI := 2 * ZR * ZI + CI;
              ZR := ZR2 - ZI2 + CR;
              R2 := ZR * ZR + ZI * ZI;
              Inc(N);
            end;

          if Y = 0 then
              RowN[X] := N;

          if (N >= Iter) and (R2 <= 4.0) then
            begin
              Inc(SetCount);
              P^ := RColor(6, 8, 16, 255);
            end
          else
            begin
              if R2 > 1.0e-12 then
                  Mu := N + 1 - Log2(Log2(R2) * 0.5)
              else
                  Mu := N;
              if Mu < 0 then
                  Mu := 0;
              Sum := Sum + Mu;
              if Mu - N > MaxAbs then
                  MaxAbs := Mu - N;

              Bucket := Trunc(Mu / Iter * 31);
              if Bucket < 0 then
                  Bucket := 0;
              if Bucket > 31 then
                  Bucket := 31;
              Inc(Hist[Bucket]);
              BandsSeen[Bucket] := True;

              Col := PaletteOf(Mu);
              CRed := Round(ClampF(Col[0] * 255, 0, 255));
              CGrn := Round(ClampF(Col[1] * 255, 0, 255));
              CBlu := Round(ClampF(Col[2] * 255, 0, 255));
              P^ := RColor(CRed, CGrn, CBlu, 255);
            end;

          Inc(P);
        end;
    end;

  if RW * RH - SetCount > 0 then
      AvgMu := Sum / (RW * RH - SetCount)
  else
      AvgMu := 0;

  Bands := 0;
  for K := 0 to 31 do
    if BandsSeen[K] then
        Inc(Bands);

  FSlot.Invalidate;
  BuildMs := Clock.Elapsed.TotalMilliseconds;
end;

procedure TJuliaScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  K, Hits, Top: Integer;
  W, H, BarW, X0, HMax, Mu, Yg, Xa, Ya, Xb, Yb: Single;
  Col: TDEColor;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 44, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];

  HMax := 1;
  for K := 0 to 31 do
    if Hist[K] > HMax then
        HMax := Hist[K];

  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(Vec2(Plot[0, 0], Yg), Vec2(Plot[1, 0], Yg),
        C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 4, Yg - 7, 40,
        Format('%.0f', [K * 0.5 * HMax]), 9, MutedColor);
    end;

  { One bar per escape band, and each bar carries the colour the pixels in that
    band carry, so the chart and the picture share one palette. }
  BarW := W / 32;
  for K := 0 to 31 do
    begin
      Hits := Hist[K];
      Mu := (K + 0.5) / 32 * Iter;
      Col := PaletteOf(Mu);
      Top := Round(Plot[1, 1] - Hits / HMax * H);
      X0 := Plot[0, 0] + K * BarW;
      D.FillBox(RectV2(X0, Top, X0 + BarW - 1, Plot[1, 1]), Col);
    end;

  D.DrawLine(Vec2(Plot[0, 0], Plot[1, 1]), Vec2(Plot[1, 0], Plot[1, 1]),
    C(0.30, 0.36, 0.44, 0.9), 1);

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('escape bands  /  %d of 32 occupied  /  mean %.1f iterations',
    [Bands, AvgMu]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the tall bands are the smooth gradient; the empty ones are orbit lengths the field never produces',
    10, MutedColor);
end;

procedure TJuliaScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
begin
  Iter := Round(Ctx.LiveParam[0]);
  if Iter < 24 then
      Iter := 24;
  if Iter > 120 then
      Iter := 120;
  FZoom := ClampF(Ctx.LiveParam[1], 0.7, 2.6);
  FSpeed := ClampF(Ctx.LiveParam[2], 0.2, 1.4);

  Inc(FFrame);
  Theta := Theta + 0.0045 * FSpeed;
  if Theta > 2 * Pi then
      Theta := Theta - 2 * Pi;
  PanX := 0.045 * Sin(Theta * 0.7);
  PanY := 0.030 * Cos(Theta * 0.5);

  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '320 JULIA', 'JULIA RASTER',
    'one complex multiply per pixel, and a full texture is rebuilt every frame',
    'Z.DRAWENGINE  /  COMPLEX FIELD ADAPTED TO A TEXTURE', 'PER PIXEL LOOP');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'every pixel is one orbit: z squared plus c, started at zero, coloured by how long it takes to escape');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ESCAPE BANDS',
    'how many pixels land in each band; the bars use the palette of the picture');

  D.Flush;

  Clock := TStopwatch.StartNew;
  BuildRaster;
  BuildMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  FSlot.Draw(D, CellBoxOf(Lay.StageCell), FRaster);
  DrawHist(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  TextAt(D, Lay.StageCell[0, 0] + 18,
    Lay.StageCell[1, 1] - KIT_CAPTION_H + 6,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36,
    Format('c = %.4f  %s  %.4f i   /   %d iterations   /   zoom %.2f',
    [-0.12 + 0.055 * Cos(Theta), '+', 0.74 + 0.055 * Sin(Theta), Iter, FZoom]), 10, InkColor);
  TextAt(D, Lay.StageCell[0, 0] + 18,
    Lay.StageCell[1, 1] - KIT_CAPTION_H + 26,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36,
    'the constant c moves around a circle, so the whole set breathes; nothing is cached between frames',
    10, MutedColor);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'TEXTURE',
    Format('%dx%d', [RW, RH]),
    Format('%d pixels, rebuilt each frame', [RW * RH]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'IN SET',
    Format('%.1f%%', [SetCount / (RW * RH) * 100]),
    Format('%d pixels never escape in %d steps', [SetCount, Iter]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'MEAN ESCAPE',
    Format('%.1f', [AvgMu]),
    'average iterations before escape, smoothed', AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + DrawMs]),
    Format('%.2f field  /  %.2f upload+draw', [BuildMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'no shading tricks: the picture is the arithmetic, and the cost is pixels times iterations',
    Format('%d pixels  /  %d iterations  /  %.2f ms a frame',
    [RW * RH, Iter, BuildMs + DrawMs]));
end;

function TJuliaScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  K, X, N, Hits: Integer;
  CR, CI, ZR, ZI, ZR2, ZI2, R2, VX, VY, Sx, Sy: Single;
  Worst: Single;
begin
  Ok := True;
  ALog.Add(Format('report: julia:texture=%dx%d pixels=%d iterations=%d zoom=%.2f',
    [RW, RH, RW * RH, Iter, FZoom]));
  ALog.Add(Format('report: julia:in set=%d (%.2f%%) mean escape=%.2f bands=%d of 32',
    [SetCount, SetCount / (RW * RH) * 100, AvgMu, Bands]));

  if SetCount <= 0 then
    begin
      ALog.Add('report: julia:fail nothing stays bounded, so there is no set');
      Ok := False;
    end;

  if Bands < 10 then
    begin
      ALog.Add('report: julia:fail the palette collapsed to a few bands');
      Ok := False;
    end;

  { The smooth colouring corrects a whole escape step by the landing radius, so
    the correction is a fraction between zero and about one and a half.  If it
    were zero the picture would be banded, and past two the formula is wrong. }
  ALog.Add(Format('report: julia:smooth correction max=%.3f steps', [MaxAbs]));
  if (MaxAbs < 0.05) or (MaxAbs > 2.0) then
    begin
      ALog.Add('report: julia:fail the smooth colouring is not bounded');
      Ok := False;
    end;

  { Re-run a spread of pixels from the first row through a second copy of the
    loop and compare the escape count exactly.  The field is deterministic, so
    any difference at all is a bug in one of the two loops. }
  Worst := 0;
  Hits := 0;
  { c has to sit inside the connected region or the picture is dust: the point
    is on the rabbit bulb and c circles it slightly, so the set keeps its body
    and the whole shape breathes. }
  CR := -0.12 + 0.055 * Cos(Theta);
  CI := 0.74 + 0.055 * Sin(Theta);
  Sx := 3.2 / FZoom;
  Sy := Sx * RH / RW;
  for K := 0 to 47 do
    begin
      X := (K * 37 + 11) mod RW;
      VX := (X / (RW - 1) - 0.5) * Sx + PanX;

      ZR := VX;
      ZI := (0 / (RH - 1) - 0.5) * Sy + PanY;
      N := 0;
      R2 := ZR * ZR + ZI * ZI;
      while (N < Iter) and (R2 <= 4.0) do
        begin
          ZR2 := ZR * ZR;
          ZI2 := ZI * ZI;
          ZI := 2 * ZR * ZI + CI;
          ZR := ZR2 - ZI2 + CR;
          R2 := ZR * ZR + ZI * ZI;
          Inc(N);
        end;
      if N >= Iter then
          Inc(Hits);
      if Abs(N - RowN[X]) > Worst then
          Worst := Abs(N - RowN[X]);
    end;
  ALog.Add(Format('report: julia:row 0 rechecked on 48 columns, %d in set, worst count difference=%.0f',
    [Hits, Worst]));
  if Worst > 0 then
    begin
      ALog.Add('report: julia:fail the second loop disagrees with the raster');
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: julia:state=ok')
  else
      ALog.Add('report: julia:state=fail');
  Result := Ok;
end;

procedure TJuliaScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_320_JuliaLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TJuliaScene.Create;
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

procedure T_320_JuliaLabForm.FormShow(Sender: TObject);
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

procedure T_320_JuliaLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_320_JuliaLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_320_JuliaLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_320_JuliaLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_320_JuliaLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_320_JuliaLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_320_JuliaLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_320_JuliaLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_320_JuliaLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_320_JuliaLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_320_JuliaLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_320_JuliaLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
