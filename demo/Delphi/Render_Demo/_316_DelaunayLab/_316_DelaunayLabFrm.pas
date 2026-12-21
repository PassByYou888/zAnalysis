unit _316_DelaunayLabFrm;

{
  DELAUNAY MESH  (demo 316)
  --------------------------

  Insert, knock out, fan back.  The left cell is the mesh, the right
  cell is the triangle count, the cards carry the costs.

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
  TDelaunayScene = class(TDemoScene)
  private
    PX, PY: array [0 .. 219] of Single;
    PointCount: Integer;
    FSpread, FSeed: Single;
    TriA, TriB, TriC: array [0 .. 2559] of Integer;
    Bad: array [0 .. 2559] of Boolean;
    Hot: array [0 .. 2559] of Boolean;
    TriCount: Integer;
    EA, EB: array [0 .. 2559] of Integer;
    EdgeCount: Integer;
    Inserted: Integer;
    VisTris: Integer;
    Hist: array [0 .. 63] of Single;
    HSlots: Integer;
    Stride: Integer;
    Hold: Integer;
    LastN: Integer;
    LastSeed: Single;
    InsertMs, DrawMs: Double;
    LastInsertMs: Double;
    LastTests: Integer;
    procedure Scatter;
    procedure Setup;
    procedure AddTri(A, B, Cc: Integer);
    function CircOf(A, B, Cc: Integer; out CX, CY, CR: Single): Boolean;
    procedure AddEdge(A, B: Integer);
    procedure InsertPoint(P: Integer);
    procedure DrawMesh(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_316_DelaunayLabForm = class(TForm)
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
    FScene: TDelaunayScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _316_DelaunayLabForm: T_316_DelaunayLabForm;

implementation

{$R *.fmx}

constructor TDelaunayScene.Create;
begin
  Meta.FileBase := '_316_DelaunayLab';
  Meta.Title := 'DELAUNAY MESH';
  Meta.Subtitle :=
    'every triangle refuses to hold another point inside its own circle';
  Meta.Description :=
    'hashed scatter -> super triangle -> insert one point at a time -> knock out every triangle whose circle contains it -> fan the hole back to the point -> count triangles over the run';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', 40, 200, 140, '');
  SetLiveParamSpec(1, 'SEED', 0, 1, 0.35, '');
  SetLiveParamSpec(2, 'RATE', 1, 12, 4, '/frame');

  PhaseCount := 1;
  PointCount := 140;
  FSpread := 0.90;
  FSeed := 0.35;
  LastN := 0;
  LastSeed := -1;

  Setup;
end;

destructor TDelaunayScene.Destroy;
begin
  inherited;
end;

procedure TDelaunayScene.Scatter;
var
  I: Integer;
  A, R: Single;
begin
  for I := 0 to PointCount - 1 do
    begin
      { A little clustering, because a uniform sprinkle makes a mesh that looks
        like graph paper.  Two hashes: one for the angle, one for the radius. }
      A := HashF(I * 13 + 5) * 6.28318;
      R := Sqrt(HashF(I * 29 + 11)) * 0.46 * FSpread;
      PX[I] := 0.5 + Cos(A) * R + (HashF(I * 7 + 3) - 0.5) * 0.16;
      PY[I] := 0.5 + Sin(A) * R * 0.92 + (HashF(I * 31 + 9) - 0.5) * 0.16;
      if PX[I] < 0.02 then
          PX[I] := 0.02;
      if PX[I] > 0.98 then
          PX[I] := 0.98;
      if PY[I] < 0.02 then
          PY[I] := 0.02;
      if PY[I] > 0.98 then
          PY[I] := 0.98;
    end;

  { The super triangle: three vertices far outside the unit square, so every
    point starts inside one triangle and the mesh never has a hole at the border.
    They are never drawn and never counted. }
  PX[PointCount] := -6.0;
  PY[PointCount] := -3.0;
  PX[PointCount + 1] := 7.0;
  PY[PointCount + 1] := -3.0;
  PX[PointCount + 2] := 0.5;
  PY[PointCount + 2] := 9.0;
end;

procedure TDelaunayScene.Setup;
begin
  Scatter;
  TriCount := 0;
  EdgeCount := 0;
  Inserted := 0;
  VisTris := 0;
  HSlots := 0;
  Hold := 0;
  Stride := PointCount div 64;
  if Stride < 1 then
      Stride := 1;
  AddTri(PointCount, PointCount + 1, PointCount + 2);
  Hist[0] := 0;
  HSlots := 1;
  LastN := PointCount;
  LastSeed := FSeed;
end;

procedure TDelaunayScene.AddTri(A, B, Cc: Integer);
begin
  if TriCount >= 2560 then
      Exit;
  TriA[TriCount] := A;
  TriB[TriCount] := B;
  TriC[TriCount] := Cc;
  Bad[TriCount] := False;
  Hot[TriCount] := False;
  Inc(TriCount);
end;

{ Circumcentre from the perpendicular bisectors.  The determinant is twice the
  signed area of the triangle, so it is zero exactly when the three points are
  collinear and the circle is undefined. }
function TDelaunayScene.CircOf(A, B, Cc: Integer; out CX, CY, CR: Single): Boolean;
var
  AX, AY, BX, BY, DX, DY, D, E, F, G: Single;
begin
  AX := PX[A];
  AY := PY[A];
  BX := PX[B] - AX;
  BY := PY[B] - AY;
  DX := PX[Cc] - AX;
  DY := PY[Cc] - AY;
  D := 2 * (BX * DY - BY * DX);
  if Abs(D) < 1.0e-9 then
    begin
      CX := AX;
      CY := AY;
      CR := 0;
      Result := False;
      Exit;
    end;
  E := Sqr(BX) + Sqr(BY);
  F := Sqr(DX) + Sqr(DY);
  G := BX * F - DX * E;
  CX := AX + (DY * E - BY * F) / D;
  CY := AY + (BX * F - DX * E) / D;
  CR := Sqrt(Sqr(CX - AX) + Sqr(CY - AY));
  Result := (CX = CX) and (CY = CY) and (CR = CR) and (CR < 1.0e6);
end;

{ Boundary of the cavity: an edge that two bad triangles share cancels, an edge
  that only one bad triangle has stays.  Toggling is the whole trick. }
procedure TDelaunayScene.AddEdge(A, B: Integer);
var
  I: Integer;
begin
  for I := 0 to EdgeCount - 1 do
    if ((EA[I] = A) and (EB[I] = B)) or ((EA[I] = B) and (EB[I] = A)) then
      begin
        EA[I] := EA[EdgeCount - 1];
        EB[I] := EB[EdgeCount - 1];
        Dec(EdgeCount);
        Exit;
      end;
  if EdgeCount < 2560 then
    begin
      EA[EdgeCount] := A;
      EB[EdgeCount] := B;
      Inc(EdgeCount);
    end;
end;

procedure TDelaunayScene.InsertPoint(P: Integer);
var
  I, K: Integer;
  CX, CY, CR: Single;
begin
  EdgeCount := 0;
  LastTests := TriCount;
  for I := 0 to TriCount - 1 do
    begin
      Bad[I] := False;
      if CircOf(TriA[I], TriB[I], TriC[I], CX, CY, CR) then
        if Sqr(PX[P] - CX) + Sqr(PY[P] - CY) < Sqr(CR) - 1.0e-7 then
            Bad[I] := True;
    end;

  for I := 0 to TriCount - 1 do
    if Bad[I] then
      begin
        AddEdge(TriA[I], TriB[I]);
        AddEdge(TriB[I], TriC[I]);
        AddEdge(TriC[I], TriA[I]);
      end;

  K := 0;
  for I := 0 to TriCount - 1 do
    if not Bad[I] then
      begin
        TriA[K] := TriA[I];
        TriB[K] := TriB[I];
        TriC[K] := TriC[I];
        Inc(K);
      end;
  TriCount := K;
  for I := 0 to TriCount - 1 do
      Hot[I] := False;

  for I := 0 to EdgeCount - 1 do
    begin
      AddTri(EA[I], EB[I], P);
      Hot[TriCount - 1] := True;
    end;

  VisTris := 0;
  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
        Inc(VisTris);

  if Inserted < PointCount then
    if (Inserted mod Stride = 0) and (HSlots < 64) then
      begin
        Hist[HSlots] := VisTris;
        Inc(HSlots);
      end;
end;

procedure TDelaunayScene.DrawMesh(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, S, Ox, Oy: Single;
  Col, HotCol, DotCol: TDEColor;
  X1, Y1, X2, Y2, X3, Y3: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 60) or (H < 60) then
      Exit;
  if W < H then
      S := W * 0.94
  else
      S := H * 0.94;
  Ox := Box[0, 0] + (W - S) * 0.5;
  Oy := Box[0, 1] + (H - S) * 0.5;

  Col := C(0.30, 0.62, 0.70, 0.85);
  HotCol := C(1.0, 0.72, 0.30, 1.0);
  DotCol := C(0.55, 0.72, 0.85, 0.9);

  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
      begin
        X1 := Ox + PX[TriA[I]] * S;
        Y1 := Oy + PY[TriA[I]] * S;
        X2 := Ox + PX[TriB[I]] * S;
        Y2 := Oy + PY[TriB[I]] * S;
        X3 := Ox + PX[TriC[I]] * S;
        Y3 := Oy + PY[TriC[I]] * S;
        if Hot[I] then
          begin
            D.DrawLine(Vec2(X1, Y1), Vec2(X2, Y2), HotCol, 1.6);
            D.DrawLine(Vec2(X2, Y2), Vec2(X3, Y3), HotCol, 1.6);
            D.DrawLine(Vec2(X3, Y3), Vec2(X1, Y1), HotCol, 1.6);
          end
        else
          begin
            D.DrawLine(Vec2(X1, Y1), Vec2(X2, Y2), Col, 1.2);
            D.DrawLine(Vec2(X2, Y2), Vec2(X3, Y3), Col, 1.2);
            D.DrawLine(Vec2(X3, Y3), Vec2(X1, Y1), Col, 1.2);
          end;
      end;

  for I := 0 to Inserted - 1 do
    begin
      X1 := Ox + PX[I] * S;
      Y1 := Oy + PY[I] * S;
      D.FillEllipse(RectV2(X1 - 2.0, Y1 - 2.0, X1 + 2.0, Y1 + 2.0), DotCol);
    end;

  if Inserted > 0 then
    begin
      X1 := Ox + PX[Inserted - 1] * S;
      Y1 := Oy + PY[Inserted - 1] * S;
      D.FillEllipse(RectV2(X1 - 4.2, Y1 - 4.2, X1 + 4.2, Y1 + 4.2), HotCol);
      D.FillEllipse(RectV2(X1 - 9.0, Y1 - 9.0, X1 + 9.0, Y1 + 9.0), C(1.0, 0.72, 0.30, 0.18));
    end;
end;

procedure TDelaunayScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, K: Integer;
  W, H, Xa, Xb, Ya, Yb, Vb, Yg: Single;
  LineCol: TDEColor;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 46, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];

  { The axis is a share of 2n, so the same chart reads at any point count, and
    the top grid line is the target itself rather than a number to remember. }
  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 / 1.2 * H;
      D.DrawLine(Vec2(Plot[0, 0], Yg), Vec2(Plot[1, 0], Yg),
        C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 8, Yg - 7, 32, Format('%.1f', [K * 0.5]), 9, MutedColor);
    end;
  TextAt(D, Plot[1, 0] - 32, Plot[0, 1] - 16, 30, '2n', 9, MutedColor);

  LineCol := C(0.42, 0.86, 0.62, 1.0);
  Xa := Plot[0, 0];
  for I := 0 to 63 do
    begin
      if I < HSlots then
          Vb := Hist[I]
      else
          Vb := Hist[HSlots - 1];
      Vb := Vb / Max(1, 2 * PointCount);
      if Vb > 1.18 then
          Vb := 1.18;
      Xb := Plot[0, 0] + I / 63 * W;
      Yb := Plot[1, 1] - Vb / 1.2 * H;
      if I = 0 then
        begin
          Xa := Xb;
          Ya := Yb;
        end
      else
        begin
          D.DrawLine(Vec2(Xa, Ya), Vec2(Xb, Ya), LineCol, 1.8);
          if Abs(Yb - Ya) > 0.4 then
              D.DrawLine(Vec2(Xb, Ya), Vec2(Xb, Yb), LineCol, 1.8);
          Xa := Xb;
          Ya := Yb;
        end;
    end;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('%d points  /  %d triangles  /  %.0f percent of the 2n target',
    [Inserted, VisTris, VisTris * 100 / Max(1, 2 * PointCount)]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'each step is one recorded insertion, and a point adds about two triangles',
    10, MutedColor);
end;

procedure TDelaunayScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
  Rate, K: Integer;
begin
  PointCount := Round(Ctx.LiveParam[0]);
  if PointCount < 40 then
      PointCount := 40;
  if PointCount > 200 then
      PointCount := 200;
  FSeed := ClampF(Ctx.LiveParam[1], 0, 1);
  Rate := Round(Ctx.LiveParam[2]);
  if Rate < 1 then
      Rate := 1;
  if Rate > 12 then
      Rate := 12;

  if (PointCount <> LastN) or (Abs(FSeed - LastSeed) > 0.0001) then
      Setup;

  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '316 DELAUNAY', 'DELAUNAY MESH',
    'every triangle refuses to hold another point inside its own circle',
    'Z.DRAWENGINE  /  BOWYER WATSON', 'INSERTION');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE MESH',
    'amber triangles are the ones the last point just rebuilt, after the cavity was knocked out');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'TRIANGLES',
    'visible triangles after every recorded insertion');

  D.Flush;

  Clock := TStopwatch.StartNew;
  InsertMs := 0;
  for K := 1 to Rate do
    if Inserted < PointCount then
      begin
        InsertPoint(Inserted);
        Inc(Inserted);
      end;
  InsertMs := Clock.Elapsed.TotalMilliseconds;
  if InsertMs > 0 then
      LastInsertMs := InsertMs;

  if Inserted >= PointCount then
    begin
      Inc(Hold);
      if Hold > 120 then
          Setup;
    end
  else
      Hold := 0;

  Clock := TStopwatch.StartNew;
  DrawMesh(D, CellBoxOf(Lay.StageCell));
  DrawHist(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'POINT COUNT',
    Format('%d of %d', [Inserted, PointCount]),
    'inserted one at a time, never moved afterwards', AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'TRI COUNT',
    Format('%d', [VisTris]),
    Format('%d with the frame triangle  /  2n is the target', [TriCount]),
    GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'CIRCLE TESTS',
    Format('%d', [LastTests]),
    Format('%d points a frame  /  %.2f ms of tests', [Rate, LastInsertMs]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [InsertMs + DrawMs]),
    Format('%.2f insert  /  %.2f draw+flush', [InsertMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'insert, knock out every circle that swallows the point, fan the hole back to it',
    Format('%d points  /  %d triangles  /  %.2f ms a frame',
    [Inserted, VisTris, InsertMs + DrawMs]));
end;

function TDelaunayScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J: Integer;
  CX, CY, CR: Single;
  Violations: Integer;
begin
  Ok := True;
  ALog.Add(Format('report: delaunay:points=%d inserted=%d seed=%.2f',
    [PointCount, Inserted, FSeed]));
  ALog.Add(Format('report: delaunay:triangles=%d visible=%d',
    [TriCount, VisTris]));
  ALog.Add(Format('report: delaunay:hist first=%.0f mid=%.0f last=%.0f slots=%d',
    [Hist[0], Hist[32], Hist[63], HSlots]));
  ALog.Add(Format('report: delaunay:time=%.3f draw=%.3f snapshots=%d tests=%d',
    [InsertMs, DrawMs, HSlots, LastTests]));

  if Inserted < 3 then
    begin
      ALog.Add('report: delaunay:fail fewer than three points were inserted');
      Ok := False;
    end;

  { The Delaunay condition itself: no real point may sit strictly inside the
    circle of any triangle of the mesh.  This is the property the whole demo
    claims, so it is the property that is checked. }
  Violations := 0;
  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
      if CircOf(TriA[I], TriB[I], TriC[I], CX, CY, CR) then
        for J := 0 to Inserted - 1 do
          if (J <> TriA[I]) and (J <> TriB[I]) and (J <> TriC[I]) then
            if Sqr(PX[J] - CX) + Sqr(PY[J] - CY) < Sqr(CR) - 1.0e-6 then
              begin
                Inc(Violations);
                Break;
              end;
  if Violations > 0 then
    begin
      ALog.Add(Format('report: delaunay:fail %d circles contain another point', [Violations]));
      Ok := False;
    end;

  if VisTris < 1 then
    begin
      ALog.Add('report: delaunay:fail the mesh is empty');
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: delaunay:state=ok')
  else
      ALog.Add('report: delaunay:state=fail');
  Result := Ok;
end;

procedure TDelaunayScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_316_DelaunayLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TDelaunayScene.Create;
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

procedure T_316_DelaunayLabForm.FormShow(Sender: TObject);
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

procedure T_316_DelaunayLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_316_DelaunayLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_316_DelaunayLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_316_DelaunayLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_316_DelaunayLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_316_DelaunayLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_316_DelaunayLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_316_DelaunayLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_316_DelaunayLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_316_DelaunayLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_316_DelaunayLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_316_DelaunayLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
