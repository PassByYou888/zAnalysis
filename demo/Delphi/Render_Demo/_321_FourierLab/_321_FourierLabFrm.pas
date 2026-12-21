unit _321_FourierLabFrm;

{
  FOURIER EPICYCLES  (demo 321)
  -------------------------------

  A sum of rotating vectors is a sum of sines, and the transform
  hands back one vector per frequency.  The left cell is the chain,
  the right cell is the error, the cards carry the numbers.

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
  TFourierScene = class(TDemoScene)
  private
    PXa, PYa: array [0 .. 127] of Single;
    CRe, CIm, CAmp: array [0 .. 127] of Single;
    SelIdx: array [0 .. 31] of Integer;
    ErrK: array [0 .. 31] of Single;
    TrailX, TrailY: array [0 .. 599] of Single;
    TrailCount, FFrame: Integer;
    T, FK, FSpeed, FTrail: Single;
    BuildMs, ReconMs, DrawMs: Double;
    CentroidErr, LapErr: Single;
    procedure BuildSpectrum;
    function HeartAt(const AT: Single): TVec2;
    function Reconstruct(const AT: Single; const AK: Integer): TVec2;
    procedure DrawStage(D: TDrawEngine; const Box: TDERect);
    procedure DrawError(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_321_FourierLabForm = class(TForm)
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
    FScene: TFourierScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _321_FourierLabForm: T_321_FourierLabForm;

implementation

{$R *.fmx}

const
  FN = 128;
  FKMAX = 32;

constructor TFourierScene.Create;
begin
  Meta.FileBase := '_321_FourierLab';
  Meta.Title := 'FOURIER EPICYCLES';
  Meta.Subtitle :=
    'a closed path taken apart into spinning circles, and put back together';
  Meta.Description :=
    'sample the path -> transform it into complex coefficients -> keep the largest few -> chain them as circles -> the tip of the chain draws the path again';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'HARMONICS', 1, 32, 12, '');
  SetLiveParamSpec(1, 'SPEED', 0.2, 1.4, 0.70, 'x');
  SetLiveParamSpec(2, 'TRAIL', 0.2, 1.0, 1.0, '');

  PhaseCount := 1;
  FK := 12;
  FSpeed := 0.70;
  FTrail := 1.0;
  FFrame := 0;
  T := 0;
  TrailCount := 0;

  BuildSpectrum;
end;

destructor TFourierScene.Destroy;
begin
  inherited;
end;

{ The target path, in the unit disc, as a closed curve in the plane.  A heart is
  a good test: it has a sharp corner at the bottom and a notch at the top, so a
  short sum of circles either reproduces those or it visibly does not. }
function TFourierScene.HeartAt(const AT: Single): TVec2;
var
  C1, C2, C3, C4, S: Single;
begin
  S := Sin(AT);
  C1 := Cos(AT);
  C2 := Cos(2 * AT);
  C3 := Cos(3 * AT);
  C4 := Cos(4 * AT);
  Result[0] := 16 * S * S * S / 17;
  Result[1] := -(13 * C1 - 5 * C2 - 2 * C3 - C4) / 17;
end;

procedure TFourierScene.BuildSpectrum;
var
  I, K, J, Best: Integer;
  Th, SumRe, SumIm, Vx, Vy, A, BesA: Single;
  BestUsed: array [0 .. 127] of Boolean;
  SumX, SumY: Single;
  P, Hp: TVec2;
  Err, Wx, Dx, Dy: Single;
  Clock: TStopwatch;
begin
  Clock := TStopwatch.StartNew;

  SumX := 0;
  SumY := 0;
  for I := 0 to FN - 1 do
    begin
      P := HeartAt(I / FN * 2 * Pi);
      PXa[I] := P[0];
      PYa[I] := P[1];
      SumX := SumX + P[0];
      SumY := SumY + P[1];
    end;

  { The transform, written out: one pass per frequency, one multiply per sample.
    No library, no complex type, just two sums. }
  for K := 0 to FN - 1 do
    begin
      SumRe := 0;
      SumIm := 0;
      for I := 0 to FN - 1 do
        begin
          Th := 2 * Pi * K * I / FN;
          SumRe := SumRe + PXa[I] * Cos(Th) + PYa[I] * Sin(Th);
          SumIm := SumIm + PYa[I] * Cos(Th) - PXa[I] * Sin(Th);
        end;
      CRe[K] := SumRe / FN;
      CIm[K] := SumIm / FN;
      CAmp[K] := Sqrt(CRe[K] * CRe[K] + CIm[K] * CIm[K]);
      BestUsed[K] := False;
    end;

  { The chain has to run from the largest circle inwards, so pick the strongest
    frequencies in order.  The zero frequency is the middle of the path and it
    is always first. }
  for J := 0 to FKMAX - 1 do
    begin
      Best := 0;
      BesA := -1;
      for K := 0 to FN - 1 do
        if (not BestUsed[K]) and (CAmp[K] > BesA) then
          begin
            BesA := CAmp[K];
            Best := K;
          end;
      BestUsed[Best] := True;
      SelIdx[J] := Best;
    end;

  CentroidErr := Abs(CRe[0] - SumX / FN) + Abs(CIm[0] - SumY / FN);

  { Reconstruction error against the analytic curve, for one harmonic up to the
    whole chain, so the chart is a measurement and not an illustration. }
  for K := 0 to 31 do
    begin
      Err := 0;
      for J := 0 to 63 do
        begin
          Wx := J / 64;
          P := Reconstruct(Wx, K + 1);
          Hp := HeartAt(Wx * 2 * Pi);
          Dx := P[0] - Hp[0];
          Dy := P[1] - Hp[1];
          A := Sqrt(Dx * Dx + Dy * Dy);
          if A > Err then
              Err := A;
        end;
      ErrK[K] := Err;
    end;

  BuildMs := Clock.Elapsed.TotalMilliseconds;
end;

function TFourierScene.Reconstruct(const AT: Single; const AK: Integer): TVec2;
var
  J, Idx: Integer;
  Fq, Ang, W: Single;
begin
  Result[0] := 0;
  Result[1] := 0;
  for J := 0 to AK - 1 do
    if J <= FKMAX - 1 then
      begin
        Idx := SelIdx[J];
        if Idx <= FN div 2 then
            Fq := Idx
        else
            Fq := Idx - FN;
        Ang := 2 * Pi * Fq * AT;
        W := Cos(Ang);
        Result[0] := Result[0] + CRe[Idx] * W - CIm[Idx] * Sin(Ang);
        Result[1] := Result[1] + CRe[Idx] * Sin(Ang) + CIm[Idx] * W;
      end;
end;

procedure TFourierScene.DrawStage(D: TDrawEngine; const Box: TDERect);
var
  W, H, Cx, Cy, S, Ang, Fq, Rad, X0, Y0, X1, Y1: Single;
  J, Idx, K, Rings: Integer;
  P: TVec2;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 80) or (H < 80) then
      Exit;

  Cx := Box[0, 0] + W * 0.5;
  Cy := Box[0, 1] + H * 0.52;
  S := H * 0.42;

  { The target, faint, so the picture can be compared with what it should be. }
  for K := 1 to FN - 1 do
    D.DrawLine(Vec2(Cx + PXa[K - 1] * S, Cy + PYa[K - 1] * S),
      Vec2(Cx + PXa[K] * S, Cy + PYa[K] * S), C(0.30, 0.40, 0.52, 0.35), 1);

  { The chain.  Each circle sits at the tip of the previous one, and its radius
    is the amplitude of its frequency. }
  X0 := Cx;
  Y0 := Cy;
  Rings := Round(FK);
  if Rings > FKMAX then
      Rings := FKMAX;
  for J := 0 to Rings - 1 do
    begin
      Idx := SelIdx[J];
      if Idx <= FN div 2 then
          Fq := Idx
      else
          Fq := Idx - FN;
      Ang := 2 * Pi * Fq * T;
      Rad := CAmp[Idx] * S;
      X1 := X0 + (CRe[Idx] * Cos(Ang) - CIm[Idx] * Sin(Ang)) * S;
      Y1 := Y0 + (CRe[Idx] * Sin(Ang) + CIm[Idx] * Cos(Ang)) * S;

      if Rad > 1.5 then
        begin
          Col := C(0.42, 0.86, 0.92, 0.28);
          if J = 0 then
              Col := C(1.0, 0.72, 0.30, 0.14);
          for K := 1 to 24 do
            begin
              P := Vec2(X0 + Rad * Cos(K / 24 * 2 * Pi), Y0 + Rad * Sin(K / 24 * 2 * Pi));
              D.DrawLine(P, Vec2(X0 + Rad * Cos((K + 1) / 24 * 2 * Pi),
                Y0 + Rad * Sin((K + 1) / 24 * 2 * Pi)), Col, 1);
            end;
        end;

      if J < Rings - 1 then
          D.DrawLine(Vec2(X0, Y0), Vec2(X1, Y1), C(0.55, 0.62, 0.72, 0.20), 1);
      X0 := X1;
      Y0 := Y1;
    end;

  { The pen: the tip itself, then the trail it has been leaving behind. }
  for K := 1 to TrailCount - 1 do
    D.DrawLine(Vec2(Cx + TrailX[K - 1] * S, Cy + TrailY[K - 1] * S),
      Vec2(Cx + TrailX[K] * S, Cy + TrailY[K] * S), C(1.0, 0.86, 0.55, 0.95), 1.9);

  D.FillBox(RectV2(X0 - 3, Y0 - 3, X0 + 3, Y0 + 3), C(1.0, 1.0, 1.0, 1));
end;

procedure TFourierScene.DrawError(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  K, Marks: Integer;
  W, H, Xa, Ya, Xb, Yb, YMax, Xm, Yg: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 50, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];

  YMax := ErrK[0];
  if YMax < 1.0e-6 then
      YMax := 1;
  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(Vec2(Plot[0, 0], Yg), Vec2(Plot[1, 0], Yg),
        C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 4, Yg - 7, 46,
        Format('%.3f', [K * 0.5 * YMax]), 9, MutedColor);
    end;

  Xa := Plot[0, 0];
  Ya := Plot[1, 1] - ErrK[0] / YMax * H;
  for K := 1 to 31 do
    begin
      Xb := Plot[0, 0] + K / 31 * W;
      Yb := Plot[1, 1] - ErrK[K] / YMax * H;
      D.DrawLine(Vec2(Xa, Ya), Vec2(Xb, Yb), C(0.42, 0.86, 0.92, 0.95), 1.8);
      Xa := Xb;
      Ya := Yb;
    end;

  Marks := Round(FK);
  if Marks < 1 then
      Marks := 1;
  if Marks > 32 then
      Marks := 32;
  Xm := Plot[0, 0] + (Marks - 1) / 31 * W;
  D.DrawLine(Vec2(Xm, Plot[0, 1]), Vec2(Xm, Plot[1, 1]), C(1.0, 0.72, 0.30, 0.9), 1.4);

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('worst error against the path, 1 to 32 circles  /  now %.4f at %d',
    [ErrK[Marks - 1], Marks]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'this path is a short sum of sines to begin with, so the error is at rounding level by the eighth circle',
    10, MutedColor);
end;

procedure TFourierScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
  P, P2: TVec2;
  Limit, I, K, K1: Integer;
  Dt, Tt: Single;
begin
  FK := ClampF(Ctx.LiveParam[0], 1, FKMAX);
  FSpeed := ClampF(Ctx.LiveParam[1], 0.2, 1.4);
  FTrail := ClampF(Ctx.LiveParam[2], 0.2, 1.0);

  Inc(FFrame);
  Dt := 0.0052 * FSpeed;
  T := T + Dt;
  if T >= 1 then
      T := T - 1;

  Clock := TStopwatch.StartNew;
  P := Reconstruct(T, Round(FK));

  Limit := Round((1 / Dt) * (0.5 + 0.5 * FTrail));
  if Limit > 600 then
      Limit := 600;
  if Limit < 24 then
      Limit := 24;

  { The first paint has no history, so the trail is seeded with one whole lap
    behind the pen; after that it simply slides, and the closed curve is always
    visible instead of growing in from a single point. }
  K1 := Round(FK);
  if (TrailCount = 0) and (K1 >= 1) then
    begin
      for I := 0 to Limit - 1 do
        begin
          Tt := T - (Limit - 1 - I) * Dt;
          while Tt < 0 do
              Tt := Tt + 1;
          P2 := Reconstruct(Tt, K1);
          TrailX[I] := P2[0];
          TrailY[I] := P2[1];
        end;
      TrailCount := Limit;
    end;

  if TrailCount >= Limit then
    begin
      for I := 1 to TrailCount - 1 do
        begin
          TrailX[I - 1] := TrailX[I];
          TrailY[I - 1] := TrailY[I];
        end;
      Dec(TrailCount);
    end;
  if TrailCount < 600 then
    begin
      TrailX[TrailCount] := P[0];
      TrailY[TrailCount] := P[1];
      Inc(TrailCount);
    end;
  ReconMs := Clock.Elapsed.TotalMilliseconds;

  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '321 FOURIER', 'FOURIER EPICYCLES',
    'a closed path taken apart into spinning circles, and put back together',
    'Z.DRAWENGINE  /  DISCRETE FOURIER TRANSFORM', 'EPICYCLE CHAIN');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CHAIN',
    'each circle carries one frequency; the tip of the chain is the pen, and the pen redraws the target');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ERROR AGAINST THE PATH',
    'how far the sum of the first n circles is from the real path, worst point over the lap');

  D.Flush;

  Clock := TStopwatch.StartNew;
  DrawStage(D, CellBoxOf(Lay.StageCell));
  DrawError(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  K := Round(FK);
  if K < 1 then
      K := 1;

  TextAt(D, Lay.StageCell[0, 0] + 18,
    Lay.StageCell[1, 1] - KIT_CAPTION_H + 6,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36,
    Format('%d of %d coefficients kept  /  lap %.2f  /  the faint line is the target',
    [K, FN, T]), 10, InkColor);
  TextAt(D, Lay.StageCell[0, 0] + 18,
    Lay.StageCell[1, 1] - KIT_CAPTION_H + 26,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36,
    'the two halves of the spectrum are mirror images, so half the circles would draw the same curve',
    10, MutedColor);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'HARMONICS',
    Format('%d', [K]),
    Format('of %d coefficients, strongest first', [FN]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'WORST ERROR',
    Format('%.4f', [ErrK[K - 1]]),
    'worst distance from the target, in path radii', GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'CENTROID',
    Format('%.5f', [CentroidErr]),
    'zero frequency equals the mean of the samples', AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [ReconMs + DrawMs]),
    Format('%.2f chain  /  %.2f draw+flush', [ReconMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the transform is two sums per frequency; the drawing is one circle and one line per coefficient',
    Format('%d samples  /  %d circles  /  %.2f ms a frame',
    [FN, K, ReconMs + DrawMs]));
end;

function TFourierScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  K, J, N0, Broken: Integer;
  Dx, Dy, E, Tt, Fq, Ang, Sx2, Sy2: Single;
begin
  Ok := True;
  ALog.Add(Format('report: fourier:samples=%d coefficients=%d', [FN, FN]));
  ALog.Add(Format('report: fourier:worst error 1=%0.4f 4=%0.4f 8=%0.4f 16=%0.4f 32=%0.4f',
    [ErrK[0], ErrK[3], ErrK[7], ErrK[15], ErrK[31]]));

  Broken := 0;
  for K := 1 to 31 do
    if ErrK[K] > ErrK[K - 1] + 1.0e-5 then
        Inc(Broken);
  ALog.Add(Format('report: fourier:error rises at %d of 31 steps', [Broken]));
  if Broken > 0 then
    begin
      ALog.Add('report: fourier:fail more circles made the curve worse');
      Ok := False;
    end;

  if ErrK[31] > 0.02 then
    begin
      ALog.Add(Format('report: fourier:fail 32 circles still leave %.4f', [ErrK[31]]));
      Ok := False;
    end;

  { With every coefficient the sum has to land on the samples exactly, and that
    is the sharpest check on the sign convention inside the transform. }
  E := 0;
  for K := 0 to 63 do
    begin
      N0 := K * 2;
      Tt := N0 / FN;
      Sx2 := 0;
      Sy2 := 0;
      for J := 0 to FN - 1 do
        begin
          Fq := J;
          if J > FN div 2 then
              Fq := J - FN;
          Ang := 2 * Pi * Fq * Tt;
          Sx2 := Sx2 + CRe[J] * Cos(Ang) - CIm[J] * Sin(Ang);
          Sy2 := Sy2 + CRe[J] * Sin(Ang) + CIm[J] * Cos(Ang);
        end;
      Dx := Sx2 - PXa[N0];
      Dy := Sy2 - PYa[N0];
      if Sqrt(Dx * Dx + Dy * Dy) > E then
          E := Sqrt(Dx * Dx + Dy * Dy);
    end;
  ALog.Add(Format('report: fourier:all %d coefficients rebuild the samples to %.7f', [FN, E]));
  if E > 1.0e-4 then
    begin
      ALog.Add('report: fourier:fail the full chain does not return the samples');
      Ok := False;
    end;

  ALog.Add(Format('report: fourier:zero frequency centroid error=%.6f', [CentroidErr]));
  if CentroidErr > 1.0e-4 then
    begin
      ALog.Add('report: fourier:fail the zero frequency is not the mean');
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: fourier:state=ok')
  else
      ALog.Add('report: fourier:state=fail');
  Result := Ok;
end;

procedure TFourierScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_321_FourierLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TFourierScene.Create;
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

procedure T_321_FourierLabForm.FormShow(Sender: TObject);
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

procedure T_321_FourierLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_321_FourierLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_321_FourierLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_321_FourierLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_321_FourierLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_321_FourierLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_321_FourierLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_321_FourierLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_321_FourierLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_321_FourierLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_321_FourierLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_321_FourierLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
