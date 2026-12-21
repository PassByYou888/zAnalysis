unit _318_ContourLabFrm;

{
  MARCHING SQUARES  (demo 318)
  -----------------------------

  Fifteen cases of arithmetic and one ambiguous pair.
  The left cell is the level set, the right cell is its length against
  the level, the cards carry the numbers.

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
  TContourScene = class(TDemoScene)
  private
    FVal: array [0 .. 127, 0 .. 63] of Single;
    SegA: array [0 .. 8191, 0 .. 3] of Single;
    SegS: array [0 .. 8191] of Single;
    SegCount: Integer;
    KeyA: array [0 .. 16383] of Integer;
    KeyCount: Integer;
    Hist: array [0 .. 63] of Single;
    Level: Single;
    FSpeed, FZoom: Single;
    FOct: Integer;
    FFrame: Integer;
    BuildMs, TraceMs, DrawMs: Double;
    LastZoom: Single;
    LastOct: Integer;
    BadEnds: Integer;
    Checked: Integer;
    procedure BuildField;
    procedure TraceAt(ALevel: Single);
    procedure Emit(X1, Y1, X2, Y2, ASlope: Single; AKeyA, AKeyB: Integer);
    procedure DrawContours(D: TDrawEngine; const Box: TDERect);
    procedure DrawProfile(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_318_ContourLabForm = class(TForm)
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
    FScene: TContourScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _318_ContourLabForm: T_318_ContourLabForm;

implementation

{$R *.fmx}

const
  CGX = 110;
  CGY = 44;

constructor TContourScene.Create;
begin
  Meta.FileBase := '_318_ContourLab';
  Meta.Title := 'MARCHING SQUARES';
  Meta.Subtitle :=
    'fifteen cases per cell, and the level set comes out as one polyline';
  Meta.Description :=
    'fbm field on a lattice -> one case per cell from four corners -> a segment on the crossing edges -> saddle cases split by the cell centre -> the iso level sweeps and the contours migrate';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'OCTAVES', 2, 6, 4, '');
  SetLiveParamSpec(1, 'ZOOM', 1, 4, 2.2, '');
  SetLiveParamSpec(2, 'SPEED', 0.2, 1.4, 0.60, 'x');

  PhaseCount := 1;
  FOct := 4;
  FZoom := 2.2;
  FSpeed := 0.60;
  FFrame := 0;
  LastZoom := -1;
  LastOct := -1;
  Level := 0.5;

  BuildField;
end;

destructor TContourScene.Destroy;
begin
  inherited;
end;

procedure TContourScene.BuildField;
var
  IX, IY, K: Integer;
  V, Lo, Hi: Single;
  Clock: TStopwatch;
begin
  Clock := TStopwatch.StartNew;
  Lo := 1.0e9;
  Hi := -1.0e9;
  for IY := 0 to CGY do
    for IX := 0 to CGX do
      begin
        V := Fbm(IX / CGX * FZoom * 4.0, IY / CGY * FZoom * 1.6, FOct);
        FVal[IX, IY] := V;
        if V < Lo then
            Lo := V;
        if V > Hi then
            Hi := V;
      end;

  { Normalise, so the level sliders mean something on any octave count. }
  if Hi - Lo > 1.0e-6 then
    for IY := 0 to CGY do
      for IX := 0 to CGX do
          FVal[IX, IY] := (FVal[IX, IY] - Lo) / (Hi - Lo);

  { Segment counts over the whole level range, for the profile chart. }
  for K := 0 to 63 do
    begin
      TraceAt(0.06 + K * 0.014);
      Hist[K] := SegCount;
    end;

  LastZoom := FZoom;
  LastOct := FOct;
  BuildMs := Clock.Elapsed.TotalMilliseconds;
end;

procedure TContourScene.Emit(X1, Y1, X2, Y2, ASlope: Single;
  AKeyA, AKeyB: Integer);
begin
  if SegCount >= 8192 then
      Exit;
  SegA[SegCount, 0] := X1;
  SegA[SegCount, 1] := Y1;
  SegA[SegCount, 2] := X2;
  SegA[SegCount, 3] := Y2;
  SegS[SegCount] := ASlope;
  Inc(SegCount);
  if (KeyCount + 1) < 16384 then
    begin
      KeyA[KeyCount] := AKeyA;
      KeyA[KeyCount + 1] := AKeyB;
      Inc(KeyCount, 2);
    end;
end;

{ One cell, four corners, sixteen cases.  The crossing point on an edge is the
  linear interpolation of the two corner values, so every endpoint sits exactly
  on the level and two neighbouring cells put their endpoints on the same spot.
  Cases 5 and 10 are the saddles: the cell centre decides which way the two
  branches join, and it is the average of the corners, nothing more. }
procedure TContourScene.TraceAt(ALevel: Single);
var
  IX, IY, Bits: Integer;
  C0, C1, C2, C3, Centre: Single;
  E0X, E0Y, E1X, E1Y, E2X, E2Y, E3X, E3Y, T, Slope: Single;
  K0, K1, K2, K3: Integer;
  B0, B1, B2, B3: Boolean;

  procedure EdgePoints;
  var
    Base: Integer;
  begin
    Base := IY * (CGX + 1) + IX;
    T := 0.5;
    if Abs(C1 - C0) > 1.0e-9 then
        T := (ALevel - C0) / (C1 - C0);
    if T < 0 then
        T := 0;
    if T > 1 then
        T := 1;
    E0X := IX + T;
    E0Y := IY;
    K0 := Base * 2;

    T := 0.5;
    if Abs(C2 - C1) > 1.0e-9 then
        T := (ALevel - C1) / (C2 - C1);
    if T < 0 then
        T := 0;
    if T > 1 then
        T := 1;
    E1X := IX + 1;
    E1Y := IY + T;
    K1 := (Base + 1) * 2 + 1;

    T := 0.5;
    if Abs(C2 - C3) > 1.0e-9 then
        T := (ALevel - C3) / (C2 - C3);
    if T < 0 then
        T := 0;
    if T > 1 then
        T := 1;
    E2X := IX + T;
    E2Y := IY + 1;
    K2 := (Base + CGX + 1) * 2;

    T := 0.5;
    if Abs(C3 - C0) > 1.0e-9 then
        T := (ALevel - C0) / (C3 - C0);
    if T < 0 then
        T := 0;
    if T > 1 then
        T := 1;
    E3X := IX;
    E3Y := IY + T;
    K3 := Base * 2 + 1;
  end;

begin
  SegCount := 0;
  KeyCount := 0;

  for IY := 0 to CGY - 1 do
    for IX := 0 to CGX - 1 do
      begin
        C0 := FVal[IX, IY];
        C1 := FVal[IX + 1, IY];
        C2 := FVal[IX + 1, IY + 1];
        C3 := FVal[IX, IY + 1];

        B0 := C0 > ALevel;
        B1 := C1 > ALevel;
        B2 := C2 > ALevel;
        B3 := C3 > ALevel;
        Bits := Ord(B0) or (Ord(B1) shl 1) or (Ord(B2) shl 2) or (Ord(B3) shl 3);
        if (Bits = 0) or (Bits = 15) then
            Continue;

        EdgePoints;
        Slope := (Abs(C1 - C0) + Abs(C3 - C0)) * 0.5;

        case Bits of
          1: Emit(E3X, E3Y, E0X, E0Y, Slope, K3, K0);
          2: Emit(E0X, E0Y, E1X, E1Y, Slope, K0, K1);
          3: Emit(E3X, E3Y, E1X, E1Y, Slope, K3, K1);
          4: Emit(E1X, E1Y, E2X, E2Y, Slope, K1, K2);
          5:
            begin
              Centre := (C0 + C1 + C2 + C3) * 0.25;
              if Centre > ALevel then
                begin
                  Emit(E0X, E0Y, E1X, E1Y, Slope, K0, K1);
                  Emit(E2X, E2Y, E3X, E3Y, Slope, K2, K3);
                end
              else
                begin
                  Emit(E3X, E3Y, E0X, E0Y, Slope, K3, K0);
                  Emit(E1X, E1Y, E2X, E2Y, Slope, K1, K2);
                end;
            end;
          6: Emit(E0X, E0Y, E2X, E2Y, Slope, K0, K2);
          7: Emit(E3X, E3Y, E2X, E2Y, Slope, K3, K2);
          8: Emit(E2X, E2Y, E3X, E3Y, Slope, K2, K3);
          9: Emit(E0X, E0Y, E2X, E2Y, Slope, K0, K2);
          10:
            begin
              Centre := (C0 + C1 + C2 + C3) * 0.25;
              if Centre > ALevel then
                begin
                  Emit(E3X, E3Y, E0X, E0Y, Slope, K3, K0);
                  Emit(E1X, E1Y, E2X, E2Y, Slope, K1, K2);
                end
              else
                begin
                  Emit(E0X, E0Y, E1X, E1Y, Slope, K0, K1);
                  Emit(E2X, E2Y, E3X, E3Y, Slope, K2, K3);
                end;
            end;
          11: Emit(E1X, E1Y, E2X, E2Y, Slope, K1, K2);
          12: Emit(E1X, E1Y, E3X, E3Y, Slope, K1, K3);
          13: Emit(E0X, E0Y, E1X, E1Y, Slope, K0, K1);
          14: Emit(E3X, E3Y, E0X, E0Y, Slope, K3, K0);
        end;
      end;
end;

procedure TContourScene.DrawContours(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, Sx, Sy, Ox, Oy, X1, Y1, X2, Y2, S: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 60) or (H < 60) then
      Exit;

  Sx := W * 0.965 / CGX;
  Sy := H * 0.94 / CGY;
  Ox := Box[0, 0] + W * 0.017;
  Oy := Box[0, 1] + H * 0.03;

  for I := 0 to SegCount - 1 do
    begin
      S := SegS[I] * 4.0;
      if S > 1 then
          S := 1;
      Col := Hsv(0.53 - 0.10 * S, 0.42 + 0.25 * S, 0.55 + 0.45 * S);
      X1 := Ox + SegA[I, 0] * Sx;
      Y1 := Oy + SegA[I, 1] * Sy;
      X2 := Ox + SegA[I, 2] * Sx;
      Y2 := Oy + SegA[I, 3] * Sy;
      D.DrawLine(Vec2(X1, Y1), Vec2(X2, Y2), Col, 1.7);
    end;
end;

procedure TContourScene.DrawProfile(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, K, Mark: Integer;
  W, H, Xa, Xb, Ya, Yb, Va, YMax, Yg, Xm: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 44, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];

  YMax := 1;
  for I := 0 to 63 do
    if Hist[I] > YMax then
        YMax := Hist[I];

  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(Vec2(Plot[0, 0], Yg), Vec2(Plot[1, 0], Yg),
        C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 6, Yg - 7, 34,
        Format('%.0f', [K * 0.5 * YMax]), 9, MutedColor);
    end;

  Xa := Plot[0, 0];
  Ya := Plot[1, 1] - Hist[0] / YMax * H;
  for I := 1 to 63 do
    begin
      Xb := Plot[0, 0] + I / 63 * W;
      Yb := Plot[1, 1] - Hist[I] / YMax * H;
      D.DrawLine(Vec2(Xa, Ya), Vec2(Xb, Yb), C(0.42, 0.86, 0.92, 0.95), 1.8);
      Xa := Xb;
      Ya := Yb;
    end;

  { The level cursor: where the sweep is right now. }
  Xm := Plot[0, 0] + (Level - 0.06) / 0.882 * W;
  if Xm < Plot[0, 0] then
      Xm := Plot[0, 0];
  if Xm > Plot[1, 0] then
      Xm := Plot[1, 0];
  D.DrawLine(Vec2(Xm, Plot[0, 1]), Vec2(Xm, Plot[1, 1]), C(1.0, 0.72, 0.30, 0.9), 1.4);

  Mark := Round((Level - 0.06) / 0.014);
  if Mark < 0 then
      Mark := 0;
  if Mark > 63 then
      Mark := 63;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('level %.3f  /  %d segments now  /  peak %d over the sweep',
    [Level, SegCount, Round(YMax)]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'a level cut through the dense part of the field has the longest coastline, and a level near an extreme has little',
    10, MutedColor);
end;

procedure TContourScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
begin
  FOct := Round(Ctx.LiveParam[0]);
  if FOct < 2 then
      FOct := 2;
  if FOct > 6 then
      FOct := 6;
  FZoom := ClampF(Ctx.LiveParam[1], 1, 4);
  FSpeed := ClampF(Ctx.LiveParam[2], 0.2, 1.4);

  if (Abs(FZoom - LastZoom) > 0.001) or (FOct <> LastOct) then
      BuildField;

  Inc(FFrame);
  Level := 0.5 + 0.30 * Sin(FFrame * 0.020 * FSpeed);

  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '318 CONTOUR', 'MARCHING SQUARES',
    'fifteen cases per cell, and the level set comes out as one polyline',
    'Z.DRAWENGINE  /  ISO LINE TRACING', 'LEVEL SWEEP');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE LEVEL SET',
    'one segment per crossing cell, joined edge to edge, shaded by how steep the field is');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'COASTLINE',
    'segment count against the level; the amber cursor is the sweep');

  D.Flush;

  Clock := TStopwatch.StartNew;
  TraceAt(Level);
  TraceMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawContours(D, CellBoxOf(Lay.StageCell));
  DrawProfile(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID',
    Format('%dx%d', [CGX, CGY]),
    Format('%d cells  /  %d octaves of fbm', [CGX * CGY, FOct]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'SEG COUNT',
    Format('%d', [SegCount]),
    'every one is a crossing, and the saddles add two', GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'ISO LEVEL',
    Format('%.3f', [Level]),
    'the level sweeps, so the coastline grows and shrinks', AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [TraceMs + DrawMs]),
    Format('%.2f trace  /  %.2f draw+flush', [TraceMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the case table is fifteen lines of arithmetic; the topology is the hard part, and the report checks it',
    Format('%d cells  /  %d segments  /  %.2f ms a frame',
    [CGX * CGY, SegCount, TraceMs + DrawMs]));
end;

function TContourScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J, Hits, N, Par, IX, IY, Open, Border: Integer;
  X1, Y1, FX, FY, F, C0, C1, C2, C3, Err: Single;
begin
  Ok := True;
  ALog.Add(Format('report: contour:grid=%dx%d octaves=%d zoom=%.2f level=%.3f',
    [CGX, CGY, FOct, FZoom, Level]));
  ALog.Add(Format('report: contour:segments=%d endpoints=%d',
    [SegCount, KeyCount]));
  ALog.Add(Format('report: contour:time=%.3f draw=%.3f',
    [BuildMs, DrawMs]));

  if SegCount < 10 then
    begin
      ALog.Add('report: contour:fail the level set is empty');
      Ok := False;
    end;

  { Every endpoint must sit exactly on the level, measured by the bilinear
    interpolation of the cell it belongs to.  This is the arithmetic claim. }
  Err := 0;
  for I := 0 to SegCount - 1 do
    begin
      X1 := SegA[I, 0];
      Y1 := SegA[I, 1];
      IX := Trunc(X1);
      IY := Trunc(Y1);
      if IX > CGX - 1 then
          IX := CGX - 1;
      if IY > CGY - 1 then
          IY := CGY - 1;
      if IX < 0 then
          IX := 0;
      if IY < 0 then
          IY := 0;
      FX := X1 - IX;
      FY := Y1 - IY;
      C0 := FVal[IX, IY];
      C1 := FVal[IX + 1, IY];
      C2 := FVal[IX + 1, IY + 1];
      C3 := FVal[IX, IY + 1];
      F := (C0 * (1 - FX) + C1 * FX) * (1 - FY) + (C3 * (1 - FX) + C2 * FX) * FY;
      if Abs(F - Level) > Err then
          Err := Abs(F - Level);
    end;
  ALog.Add(Format('report: contour:level error max=%.6f', [Err]));
  if Err > 0.002 then
    begin
      ALog.Add('report: contour:fail an endpoint is not on the level');
      Ok := False;
    end;

  { Topology: an endpoint is either shared with the neighbouring cell, or it is
    on the border of the field.  Anything else is a dangling end and the polyline
    would be broken there. }
  Open := 0;
  for I := 0 to KeyCount - 1 do
    begin
      Hits := 0;
      for J := 0 to KeyCount - 1 do
        if KeyA[J] = KeyA[I] then
            Inc(Hits);
      if Hits = 1 then
        begin
          N := KeyA[I] shr 1;
          Par := KeyA[I] and 1;
          IX := N mod (CGX + 1);
          IY := N div (CGX + 1);
          if Par = 0 then
              Border := Ord((IY = 0) or (IY = CGY))
          else
              Border := Ord((IX = 0) or (IX = CGX));
          if Border = 0 then
              Inc(Open);
        end;
    end;
  ALog.Add(Format('report: contour:open ends=%d', [Open]));
  if Open > 0 then
    begin
      ALog.Add(Format('report: contour:fail %d contour ends dangle inside the field', [Open]));
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: contour:state=ok')
  else
      ALog.Add('report: contour:state=fail');
  Result := Ok;
end;

procedure TContourScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_318_ContourLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TContourScene.Create;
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

procedure T_318_ContourLabForm.FormShow(Sender: TObject);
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

procedure T_318_ContourLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_318_ContourLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_318_ContourLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_318_ContourLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_318_ContourLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_318_ContourLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_318_ContourLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_318_ContourLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_318_ContourLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_318_ContourLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_318_ContourLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_318_ContourLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
