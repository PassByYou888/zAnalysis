unit _315_SortLabFrm;

{
  SORT RACE  (demo 315)
  ----------------------

  Two sorts on one permutation, replayed snapshot by snapshot.
  The page is the race: left cell is the two strips, right cell is the
  cumulative comparison count, the cards carry the totals.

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
  TSortScene = class(TDemoScene)
  private
    N: Integer;
    Src: array [0 .. 319] of Single;
    Buf: array [0 .. 319] of Single;
    Tmp: array [0 .. 319] of Single;
    MSnap: array [0 .. 63, 0 .. 319] of Single;
    QSnap: array [0 .. 63, 0 .. 319] of Single;
    MCum: array [0 .. 63] of Integer;
    QCum: array [0 .. 63] of Integer;
    DesM: array [0 .. 63] of Single;
    DesQ: array [0 .. 63] of Single;
    MSlots, QSlots: Integer;
    MComp, QComp: Integer;
    QWin: Integer;
    TotalWinM, TotalWinQ: Integer;
    TotalCmpM, TotalCmpQ: Integer;
    FSeed, FSpeed: Single;
    FFrame: Integer;
    LastN: Integer;
    LastSeed: Single;
    BuildMs, DrawMs: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Rebuild;
    procedure Shuffle;
    procedure SortMerge(ARecord: Boolean; ATotal: Integer);
    procedure SnapMerge(ASlot, ALo, AK: Integer);
    procedure SortQuick(ARecord: Boolean; ATotal: Integer);
    procedure QSortRec(Lo, Hi: Integer; ARecord: Boolean; ATotal: Integer);
    function DescentsOf(ASlot: Integer; AQuick: Boolean): Single;
    procedure SwapAt(A, B: Integer);
    procedure DrawBand(D: TDrawEngine; const R: TDERect; ASlot: Integer;
      AQuick: Boolean; const ATitle, AInfo: string; Accent: TDEColor);
    procedure DrawRace(D: TDrawEngine; const Rc: TDERect; ASlot: Integer);
    procedure DrawCmp(D: TDrawEngine; const Rc: TDERect);
    function SortedCopy: Boolean;
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_315_SortLabForm = class(TForm)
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
    FScene: TSortScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _315_SortLabForm: T_315_SortLabForm;

implementation

{$R *.fmx}

constructor TSortScene.Create;
begin
  Meta.FileBase := '_315_SortLab';
  Meta.Title := 'SORT RACE';
  Meta.Subtitle :=
    'the same shuffle, two algorithms, and the comparisons they spend';
  Meta.Description :=
    'seeded permutation -> merge windows and median of three partitions -> one snapshot per equal share of the run -> both strips replayed at the same share -> breaks in the ramp per snapshot';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SIZE', 64, 320, 256, '');
  SetLiveParamSpec(1, 'SEED', 0, 1, 0.40, '');
  SetLiveParamSpec(2, 'SPEED', 0.2, 1.4, 0.55, 'x');

  PhaseCount := 1;
  N := 256;
  FSeed := 0.40;
  FSpeed := 0.55;
  FFrame := 0;
  LastN := 0;
  LastSeed := -1;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'BREAKS IN THE RAMP';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('m');
  FChart.Data.AddColumn('q');
  FChart.AddSeries('line', 'k', 'm',
    'smooth=true;linewidth=2.2;marker=none').Name := 'merge';
  FChart.AddSeries('line', 'k', 'q',
    'smooth=true;linewidth=2.2;marker=none').Name := 'quick';

  Rebuild;
end;

destructor TSortScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ Two passes over each sort.

  The first pass only counts how many merge windows, or partitions, the run
  contains, because a snapshot every window would be three hundred of them and
  the page has sixty four slots.  The second pass records slot s at the window
  where s / 63 of the run is behind it, so the two strips are compared at the
  same share of their own work rather than at the same wall clock. }

procedure TSortScene.Rebuild;
var
  Clock: TStopwatch;
begin
  Clock := TStopwatch.StartNew;
  Shuffle;

  TotalCmpM := 1;
  TotalCmpQ := 1;
  SortMerge(False, 1);
  SortQuick(False, 1);

  SortMerge(True, TotalCmpM);
  SortQuick(True, TotalCmpQ);

  BuildMs := Clock.Elapsed.TotalMilliseconds;
  LastN := N;
  LastSeed := FSeed;
end;

{ The input is a permutation of 0 .. N-1, so a bar strip can be read directly:
  heights are the values, and a sorted array is a smooth ramp while a shuffled
  one is confetti.  A descent is a step down in that ramp, which is why the
  right hand chart counts descents: it is the picture, quantified. }

procedure TSortScene.Shuffle;
var
  I, J: Integer;
  T: Single;
begin
  for I := 0 to N - 1 do
      Src[I] := I;
  for I := N - 1 downto 1 do
    begin
      J := Trunc(HashF(I * 7 + Round(FSeed * 97)) * (I + 1));
      if J < 0 then
          J := 0;
      if J > I then
          J := I;
      T := Src[I];
      Src[I] := Src[J];
      Src[J] := T;
    end;
end;

{ Bottom up merge, merged into Tmp and copied back window by window.

  A snapshot may not be taken by copying Buf alone, because in the middle of a
  window Buf still holds the pre-merge run in the part the merge has not written
  back yet.  The honest picture is a composite: everything left of the window is
  settled, the window up to the output cursor lives in Tmp, and everything after
  the cursor is still the previous pass.  SnapMerge assembles exactly that, so a
  snapshot can be taken at any comparison, not only between windows. }

procedure TSortScene.SnapMerge(ASlot, ALo, AK: Integer);
var
  I: Integer;
begin
  for I := 0 to ALo - 1 do
      MSnap[ASlot, I] := Buf[I];
  for I := ALo to AK - 1 do
      MSnap[ASlot, I] := Tmp[I];
  for I := AK to N - 1 do
      MSnap[ASlot, I] := Buf[I];
  MCum[ASlot] := MComp;
  DesM[ASlot] := DescentsOf(ASlot, False);
end;

procedure TSortScene.SortMerge(ARecord: Boolean; ATotal: Integer);
var
  W, Lo, Mid, Hi, I, J, K, K2, Windows: Integer;
begin
  for I := 0 to N - 1 do
      Buf[I] := Src[I];
  MComp := 0;
  Windows := 0;
  if ARecord then
    begin
      for K2 := 0 to N - 1 do
          MSnap[0, K2] := Buf[K2];
      MCum[0] := 0;
      DesM[0] := DescentsOf(0, False);
      MSlots := 1;
    end
  else
      MSlots := 0;
  W := 1;
  while W < N do
    begin
      Lo := 0;
      while Lo < N do
        begin
          Mid := Lo + W;
          if Mid > N then
              Mid := N;
          Hi := Lo + 2 * W;
          if Hi > N then
              Hi := N;
          I := Lo;
          J := Mid;
          K := Lo;
          while (I < Mid) and (J < Hi) do
            begin
              Inc(MComp);
              if ARecord then
                while (MSlots < 64) and (MComp * 63 >= MSlots * ATotal) do
                  begin
                    SnapMerge(MSlots, Lo, K);
                    Inc(MSlots);
                  end;
              if Buf[I] <= Buf[J] then
                begin
                  Tmp[K] := Buf[I];
                  Inc(I);
                end
              else
                begin
                  Tmp[K] := Buf[J];
                  Inc(J);
                end;
              Inc(K);
            end;
          while I < Mid do
            begin
              Tmp[K] := Buf[I];
              Inc(I);
              Inc(K);
            end;
          while J < Hi do
            begin
              Tmp[K] := Buf[J];
              Inc(J);
              Inc(K);
            end;
          for K := Lo to Hi - 1 do
              Buf[K] := Tmp[K];

          Inc(Windows);
          Lo := Hi;
        end;
      W := W * 2;
    end;

  if ARecord then
    begin
      while MSlots < 64 do
        begin
          for K := 0 to N - 1 do
              MSnap[MSlots, K] := Buf[K];
          MCum[MSlots] := MComp;
          DesM[MSlots] := 0;
          Inc(MSlots);
        end;
    end
  else
    begin
      TotalWinM := Windows;
      TotalCmpM := MComp;
    end;
end;

{ How many places does the strip step down.  A sorted ramp has none, a shuffle
  has about half of them. }
function TSortScene.DescentsOf(ASlot: Integer; AQuick: Boolean): Single;
var
  I, Hits: Integer;
  A, B: Single;
begin
  Hits := 0;
  for I := 0 to N - 2 do
    begin
      if AQuick then
        begin
          A := QSnap[ASlot, I];
          B := QSnap[ASlot, I + 1];
        end
      else
        begin
          A := MSnap[ASlot, I];
          B := MSnap[ASlot, I + 1];
        end;
      if A > B then
          Inc(Hits);
    end;
  Result := Hits;
end;

procedure TSortScene.SwapAt(A, B: Integer);
var
  T: Single;
begin
  T := Buf[A];
  Buf[A] := Buf[B];
  Buf[B] := T;
end;

{ Quick sort, median of three, in place.  A snapshot per finished partition:
  everything left of a pivot is smaller, everything right of it is larger, and
  the frontier is the set of pending partitions. }

procedure TSortScene.QSortRec(Lo, Hi: Integer; ARecord: Boolean; ATotal: Integer);
var
  I, J, K, P: Integer;
  Pivot: Single;
begin
  if Lo >= Hi then
      Exit;
  if Hi - Lo = 1 then
    begin
      Inc(QComp);
      if Buf[Lo] > Buf[Hi] then
          SwapAt(Lo, Hi);
      Exit;
    end;

  P := (Lo + Hi) div 2;
  Inc(QComp, 3);
  if Buf[Lo] > Buf[P] then
      SwapAt(Lo, P);
  if Buf[P] > Buf[Hi] then
      SwapAt(P, Hi);
  if Buf[Lo] > Buf[P] then
      SwapAt(Lo, P);
  SwapAt(P, Hi);
  Pivot := Buf[Hi];

  I := Lo - 1;
  for J := Lo to Hi - 1 do
    begin
      Inc(QComp);
      if Buf[J] <= Pivot then
        begin
          Inc(I);
          if I <> J then
              SwapAt(I, J);
        end;
    end;
  SwapAt(I + 1, Hi);
  P := I + 1;

  Inc(QWin);
  if ARecord then
    while (QSlots < 64) and (QComp * 63 >= QSlots * ATotal) do
      begin
        for K := 0 to N - 1 do
            QSnap[QSlots, K] := Buf[K];
        QCum[QSlots] := QComp;
        DesQ[QSlots] := DescentsOf(QSlots, True);
        Inc(QSlots);
      end;

  QSortRec(Lo, P - 1, ARecord, ATotal);
  QSortRec(P + 1, Hi, ARecord, ATotal);
end;

procedure TSortScene.SortQuick(ARecord: Boolean; ATotal: Integer);
var
  I, K: Integer;
begin
  for I := 0 to N - 1 do
      Buf[I] := Src[I];
  QComp := 0;
  QWin := 0;
  if ARecord then
    begin
      for K := 0 to N - 1 do
          QSnap[0, K] := Buf[K];
      QCum[0] := 0;
      DesQ[0] := DescentsOf(0, True);
      QSlots := 1;
    end
  else
      QSlots := 0;
  QSortRec(0, N - 1, ARecord, ATotal);

  if ARecord then
    begin
      while QSlots < 64 do
        begin
          for K := 0 to N - 1 do
              QSnap[QSlots, K] := Buf[K];
          QCum[QSlots] := QComp;
          DesQ[QSlots] := 0;
          Inc(QSlots);
        end;
    end
  else
    begin
      TotalWinQ := QWin;
      TotalCmpQ := QComp;
    end;
end;

procedure TSortScene.DrawBand(D: TDrawEngine; const R: TDERect; ASlot: Integer;
  AQuick: Boolean; const ATitle, AInfo: string; Accent: TDEColor);
var
  X, Y, W, H, Bw, Hh, V: Single;
  I: Integer;
begin
  X := R[0, 0];
  Y := R[0, 1];
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 60) or (H < 60) then
      Exit;

  TextAt(D, X + 2, Y, W * 0.40, ATitle, 11, Accent);
  TextAt(D, X + W * 0.42, Y, W * 0.58 - 2, AInfo, 10, MutedColor);

  Y := Y + 24;
  H := H - 28;
  Bw := W / N;
  if Bw < 1 then
      Bw := 1;

  for I := 0 to N - 1 do
    begin
      if AQuick then
          V := QSnap[ASlot, I]
      else
          V := MSnap[ASlot, I];
      Hh := (V + 1) / N * H;
      if Hh < 1 then
          Hh := 1;
      D.FillBox(RectV2(X + I * Bw, Y + H - Hh,
        X + I * Bw + Bw * 0.86, Y + H),
        Hsv(0.58 - 0.52 * (V / Max(1, N - 1)), 0.60, 0.96));
    end;
end;

procedure TSortScene.DrawRace(D: TDrawEngine; const Rc: TDERect; ASlot: Integer);
var
  Box, Top, Bot: TDERect;
  H: Single;
begin
  Box := CellBoxOf(Rc);
  H := (Box[1, 1] - Box[0, 1] - 26) * 0.5;

  Top := RectV2(Box[0, 0], Box[0, 1], Box[1, 0], Box[0, 1] + H);
  Bot := RectV2(Box[0, 0], Box[0, 1] + H + 26, Box[1, 0], Box[1, 1]);

  DrawBand(D, Top, ASlot, False, 'MERGE SORT',
    Format('%d of 63 done  /  %d comparisons  /  %d breaks',
    [ASlot, MCum[ASlot], Round(DesM[ASlot])]),
    C(0.42, 0.68, 1.0, 1.0));
  DrawBand(D, Bot, ASlot, True, 'QUICK SORT',
    Format('%d of 63 done  /  %d comparisons  /  %d breaks',
    [ASlot, QCum[ASlot], Round(DesQ[ASlot])]),
    C(1.0, 0.72, 0.32, 1.0));
end;

procedure TSortScene.DrawCmp(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 63 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('m', I, DesM[I]);
      FChart.Data.SetNumber('q', I, DesQ[I]);
    end;
  FChart.Data.RowCount := 64;
  FChartRows := 64;
  FChart.ClearReferences;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('merge %d  /  quick %d  /  %+.1f percent',
    [MComp, QComp, (QComp - MComp) * 100 / Max(1, MComp)]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'a descent is a visible step down in the strip, and sorting is the job of removing them',
    10, MutedColor);
end;

function TSortScene.SortedCopy: Boolean;
var
  I: Integer;
begin
  Result := True;
  for I := 1 to N - 1 do
    if Buf[I] < Buf[I - 1] then
      begin
        Result := False;
        Exit;
      end;
end;

procedure TSortScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
  P: Single;
  Slot: Integer;
begin
  N := Round(Ctx.LiveParam[0]);
  if N < 32 then
      N := 32;
  if N > 320 then
      N := 320;
  FSeed := ClampF(Ctx.LiveParam[1], 0, 1);
  FSpeed := ClampF(Ctx.LiveParam[2], 0.2, 1.4);
  Inc(FFrame);

  if (N <> LastN) or (Abs(FSeed - LastSeed) > 0.0001) then
      Rebuild;

  { Playback is keyed to the frame counter, not to wall clock, so a capture run
    and the live window step through the same snapshots. }
  P := FFrame * FSpeed / 90;
  P := P - Int(P);
  Slot := Trunc(P * 63.999);
  if Slot < 0 then
      Slot := 0;
  if Slot > 63 then
      Slot := 63;

  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '315 SORT', 'SORT RACE',
    'the same shuffle, two algorithms, and the comparisons they spend',
    'Z.DRAWENGINE  /  MERGE VERSUS QUICK', 'SHARE OF RUN');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE RACE',
    'both strips at the same share of their own comparison budget, so neither gets a head start');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ORDER GAINED',
    'breaks in the ramp after every recorded snapshot');

  D.Flush;

  Clock := TStopwatch.StartNew;
  DrawRace(D, Lay.StageCell, Slot);
  DrawCmp(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'SIZE',
    Format('%d', [N]),
    'one permutation, both algorithms get the same one',
    AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'MERGE CMP',
    Format('%d', [MComp]),
    Format('%d windows  /  no pivot to guess wrong', [TotalWinM]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'QUICK CMP',
    Format('%d', [QComp]),
    Format('%d partitions  /  median of three', [TotalWinQ]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + DrawMs]),
    Format('%.2f cached  /  %.2f draw+flush', [BuildMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'a bar strip is a permutation you can read: sorted is a ramp, shuffled is confetti',
    Format('%d values  /  %d vs %d comparisons  /  %.2f ms a frame',
    [N, MComp, QComp, BuildMs + DrawMs]));
end;

function TSortScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, Hits: Integer;
  Seen: array [0 .. 319] of Integer;
begin
  Ok := True;
  ALog.Add(Format('report: sort:size=%d seed=%.2f speed=%.2f',
    [N, FSeed, FSpeed]));
  ALog.Add(Format('report: sort:comparisons merge=%d quick=%d',
    [MComp, QComp]));
  ALog.Add(Format('report: sort:runs merge_windows=%d quick_partitions=%d',
    [TotalWinM, TotalWinQ]));
  ALog.Add(Format('report: sort:snapshots merge=%d quick=%d time=%.3f draw=%.3f',
    [MSlots, QSlots, BuildMs, DrawMs]));
  ALog.Add(Format('report: sort:breaks first=%d,%d mid=%d,%d last=%d,%d',
    [Round(DesM[0]), Round(DesQ[0]), Round(DesM[32]), Round(DesQ[32]),
     Round(DesM[63]), Round(DesQ[63])]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  { The quick pass is the one left in Buf, so it is what gets checked. }
  if not SortedCopy then
    begin
      ALog.Add('report: sort:fail the quick pass did not finish sorted');
      Ok := False;
    end;

  for I := 0 to N - 1 do
      Seen[I] := 0;
  for I := 0 to N - 1 do
    begin
      if (Buf[I] < 0) or (Buf[I] > N - 1) then
        begin
          ALog.Add(Format('report: sort:fail value %d out of range at %d',
            [Round(Buf[I]), I]));
          Ok := False;
          Break;
        end;
      Inc(Seen[Round(Buf[I])]);
    end;
  Hits := 0;
  for I := 0 to N - 1 do
    if Seen[I] = 1 then
        Inc(Hits);
  if Hits <> N then
    begin
      ALog.Add(Format('report: sort:fail permutation broken, %d of %d values present once',
        [Hits, N]));
      Ok := False;
    end;

  if DesM[63] <> 0 then
    begin
      ALog.Add('report: sort:fail the merge strip still breaks at the end');
      Ok := False;
    end;
  if DesQ[63] <> 0 then
    begin
      ALog.Add('report: sort:fail the quick strip still breaks at the end');
      Ok := False;
    end;
  if DesM[0] < N div 4 then
    begin
      ALog.Add(Format('report: sort:fail the shuffle only broke %d times',
        [Round(DesM[0])]));
      Ok := False;
    end;

  if MComp <= 0 then
    begin
      ALog.Add('report: sort:fail merge sort never compared anything');
      Ok := False;
    end;
  if MSlots <> 64 then
    begin
      ALog.Add(Format('report: sort:fail merge snapshots %d of 64', [MSlots]));
      Ok := False;
    end;
  if QSlots <> 64 then
    begin
      ALog.Add(Format('report: sort:fail quick snapshots %d of 64', [QSlots]));
      Ok := False;
    end;
  if MCum[63] <> MComp then
    begin
      ALog.Add('report: sort:fail merge total does not match the last snapshot');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: sort:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: sort:state=ok')
  else
      ALog.Add('report: sort:state=fail');
  Result := Ok;
end;

procedure TSortScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_315_SortLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TSortScene.Create;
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

procedure T_315_SortLabForm.FormShow(Sender: TObject);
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

procedure T_315_SortLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_315_SortLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_315_SortLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_315_SortLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_315_SortLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_315_SortLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_315_SortLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_315_SortLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_315_SortLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_315_SortLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_315_SortLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_315_SortLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
