unit _315_SortLabScene;

{ Delphi 13 / FMX demo _315_SortLab, ported to Lazarus 4.8 + FPC 3.2.2.

  SORT RACE
  ---------
  One permutation, two algorithms, replayed snapshot by snapshot.  The left cell is the two
  strips, the right cell is the descents per snapshot, the cards carry the totals.

  PORT NOTE 1 - THE LAST SNAPSHOT WAS TAKEN BEFORE THE RUN ENDED
  -------------------------------------------------------------
  Every slot s is recorded at the first comparison where `MComp * 63 >= s * Total`, so slot 63
  is due exactly at the final comparison - while the last window is still being written out of
  Tmp.  The page therefore drew "the end" from a half merged buffer, and the check "the strip
  still breaks at the end" passed only by luck.  The port records slots 1 to 62 from the clock
  and takes slot 63 from the finished array.

  PORT NOTE 2 - THE MERGE SORT WAS NEVER CHECKED
  ----------------------------------------------
  Both passes sort into the same `Buf` and the quick pass runs second, so `SortedCopy` and the
  permutation count only ever looked at the quick result; a merge sort that lost an element
  would have been reported as state=ok.  The port keeps both results and checks both.

  PORT NOTE 3 - NO SNAPSHOT WAS EVER CHECKED FOR BEING A PERMUTATION
  -----------------------------------------------------------------
  A merge snapshot is a composite (settled prefix, output cursor, previous pass) and the
  assembly is exactly the kind of code that drops one element.  Every one of the 128 stored
  snapshots is now verified to hold each of 0..N-1 once, and the recorded counters are checked
  to be non-decreasing and to end on the totals.

  PORT NOTE 4 - THE METRIC WAS NEVER TESTED
  -----------------------------------------
  "Breaks in the ramp" is the whole of the right cell, and the source only asserted that the
  last slot has none and the first has more than a quarter of them.  The port feeds the counter
  a reversed ramp and expects exactly N-1, and a sorted ramp and expects 0, before it believes
  any of the plotted numbers.

  PORT NOTE 5 - THE FRAME CARD WAS NOT A FRAME
  -------------------------------------------
  `FRAME` printed `BuildMs + DrawMs`, where BuildMs is the one-off sort that only runs when the
  size or the seed changes; between rebuilds the card was describing work that had not
  happened.  The port measures the frame and shows the cached build cost in the note.

  PORT NOTE 6 - CHART TITLE DOUBLED, SPLINE BROKEN
  -----------------------------------------------
  The cell chrome already prints ORDER GAINED, and the chart printed BREAKS IN THE RAMP as
  well, and its series used smooth=true, which emits detached dashes at this density.

  Live: SIZE, SEED, SPEED.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  N_MIN = 64;
  N_MAX = 320;
  N_DEF = 256;

  SEED_DEF = 0.40;
  SPEED_MIN = 0.2;
  SPEED_MAX = 1.4;
  SPEED_DEF = 0.55;

  { Recorded snapshots per algorithm.  Slot 0 is the input, slot SLOTS-1 is the finished array. }
  SLOTS = 64;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_W_FRACTION = 0.615;
  STAGE_H_FRACTION = 0.720;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TFloatArr = array of Single;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TSortScene = class(TDemoScene)
  private
    N: Integer;
    Src, Buf, Tmp: TFloatArr;
    MergeOut, QuickOut: TFloatArr;
    { Slot major: MSnap[Slot * N + I]. }
    MSnap, QSnap: TFloatArr;
    MCum, QCum: array [0 .. SLOTS - 1] of Integer;
    DesM, DesQ: array [0 .. SLOTS - 1] of Single;
    MSlots, QSlots: Integer;

    MComp, QComp: Integer;
    TotalWinM, TotalWinQ: Integer;
    TotalCmpM, TotalCmpQ: Integer;
    QQuiet: Integer;

    FSeed, FSpeed: Single;
    FFrame, LastN: Integer;
    LastSeed: Single;
    FSize, FSlot: Integer;

    BuildMs, DrawMs, FrameMs, PageMs: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    Diag: Boolean;
    DiagSeen: array [0 .. N_MAX - 1] of Integer;
    DiagText: string;

    procedure AllocAll;
    procedure Shuffle;
    procedure SnapMerge(ASlot: Integer);
    procedure DiagScan(ASlot: Integer);
    procedure SortMerge(ARecord: Boolean; ATotal: Integer);
    procedure SwapAt(A, B: Integer);
    procedure QSortRec(Lo, Hi: Integer; ARecord: Boolean; ATotal: Integer);
    procedure SortQuick(ARecord: Boolean; ATotal: Integer);
    procedure Rebuild;
    function DescentsOfSlot(ASlot: Integer; AQuick: Boolean): Single;
    function DescentsOfArray(const A: TFloatArr; ACount: Integer): Integer;
    procedure DrawStrip(D: TDrawEngine; const R: TDERect; ASlot: Integer;
      AQuick: Boolean; const ATitle: string; Accent: TDEColor);
    procedure DrawRace(D: TDrawEngine; const Rc: TDERect; ASlot: Integer);
    procedure DrawGain(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext; const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSortScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function V2(const X, Y: Single): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function ClampF(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
end;

function Hsv(const H, S, V, A: Single): TDEColor;
var
  I: Integer;
  F, P, Q, T, R, G, B: Single;
  Hue: Single;
begin
  Hue := H;
  if Hue < 0 then
      Hue := 0;
  if Hue > 1 then
      Hue := Hue - Int(Hue);
  if S <= 0 then
    begin
      R := V;
      G := V;
      B := V;
    end
  else
    begin
      F := Hue * 6;
      if F >= 6 then
          F := 0;
      I := Trunc(F);
      F := F - I;
      P := V * (1 - S);
      Q := V * (1 - S * F);
      T := V * (1 - S * (1 - F));
      case I mod 6 of
        0:
          begin
            R := V;
            G := T;
            B := P;
          end;
        1:
          begin
            R := Q;
            G := V;
            B := P;
          end;
        2:
          begin
            R := P;
            G := V;
            B := T;
          end;
        3:
          begin
            R := P;
            G := Q;
            B := V;
          end;
        4:
          begin
            R := T;
            G := P;
            B := V;
          end;
      else
        begin
          R := V;
          G := P;
          B := Q;
        end;
      end;
    end;
  Result := C(R, G, B, A);
end;

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, W: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * STAGE_H_FRACTION);
  W := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) * STAGE_W_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + W, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER, Result.Content[0, 1],
    Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  W: Single;
  Note: string;
  NoteW: Single;
begin
  Box := CellBoxOf(R);
  W := R[1, 0] - R[0, 0];
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, W - 60, ATitle, 15, InkColor);
  NoteW := W - 36;
  Note := ANote;
  if not FitsText(D, Note, 10, NoteW) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, NoteW, Note, 10, MutedColor);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TSortScene.Create;
begin
  Meta.FileBase := '_315_SortLab';
  Meta.Title := 'SORT RACE';
  Meta.Subtitle := 'the same shuffle, two algorithms, and the comparisons they spend';
  Meta.Description :=
    'seeded permutation -> merge windows and median of three partitions -> one snapshot per '
    + 'equal share of the run -> both strips replayed at the same share -> descents per '
    + 'snapshot';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SIZE', N_MIN, N_MAX, N_DEF, '');
  SetLiveParamSpec(1, 'SEED', 0, 1, SEED_DEF, '');
  SetLiveParamSpec(2, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');

  N := N_DEF;
  FSeed := SEED_DEF;
  FSpeed := SPEED_DEF;
  FFrame := 0;
  LastN := 0;
  LastSeed := -1;

  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    { The cell chrome already prints ORDER GAINED. }
    FChart.ShowTitle := False;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('m');
    FChart.Data.AddColumn('q');
    { smooth=true emits the spline as detached dashes at this point density. }
    FChart.AddSeries('line', 'k', 'm', 'smooth=false;linewidth=2.0;marker=none').Name :=
      'merge';
    FChart.AddSeries('line', 'k', 'q', 'smooth=false;linewidth=2.0;marker=none').Name :=
      'quick';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  AllocAll;
  { Flip to True to make every snapshot re-check itself and report the first duplicated cell in
    the run log.  It found the fault described above; off, it costs one boolean a snapshot. }
  Diag := False;
  Rebuild;
end;

destructor TSortScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TSortScene.AllocAll;
begin
  if Length(Src) <> N_MAX then
      SetLength(Src, N_MAX);
  if Length(Buf) <> N_MAX then
      SetLength(Buf, N_MAX);
  if Length(Tmp) <> N_MAX then
      SetLength(Tmp, N_MAX);
  if Length(MergeOut) <> N_MAX then
      SetLength(MergeOut, N_MAX);
  if Length(QuickOut) <> N_MAX then
      SetLength(QuickOut, N_MAX);
  if Length(MSnap) <> SLOTS * N_MAX then
      SetLength(MSnap, SLOTS * N_MAX);
  if Length(QSnap) <> SLOTS * N_MAX then
      SetLength(QSnap, SLOTS * N_MAX);
end;

{ The input is a permutation of 0 .. N-1, so a bar strip can be read directly: heights are the
  values, and a sorted array is a smooth ramp while a shuffled one is confetti.  A descent is a
  step down in that ramp, which is why the right hand chart counts descents: it is the picture,
  quantified. }
procedure TSortScene.Shuffle;
var
  I, J: Integer;
  T: Single;
begin
  for I := 0 to N - 1 do
      Src[I] := I;
  for I := N - 1 downto 1 do
    begin
      J := Trunc(Hash01(I, Round(FSeed * 97), 7) * (I + 1));
      if J < 0 then
          J := 0;
      if J > I then
          J := I;
      T := Src[I];
      Src[I] := Src[J];
      Src[J] := T;
    end;
end;

{ DIAG, temporary: report whether the live buffer is a permutation at snapshot time, with the
  first duplicated value and one position that lost its element.  Guarded by a flag so it costs
  nothing once the fault is understood. }
procedure TSortScene.DiagScan(ASlot: Integer);
var
  I, V, Twice, Gone, TwicePos, GoneVal: Integer;
begin
  for I := 0 to N - 1 do
      DiagSeen[I] := 0;
  Twice := -1;
  TwicePos := -1;
  for I := 0 to N - 1 do
    begin
      V := Round(Buf[I]);
      if (V < 0) or (V > N - 1) then
        begin
          DiagText := DiagText + Format('snapbad slot=%d pos=%d out of range %.2f',
            [ASlot, I, Buf[I]]) + sLineBreak;
          Exit;
        end;
      Inc(DiagSeen[V]);
      if (DiagSeen[V] = 2) and (Twice < 0) then
        begin
          Twice := V;
          TwicePos := I;
        end;
    end;
  Gone := -1;
  GoneVal := -1;
  for I := 0 to N - 1 do
      if DiagSeen[I] = 0 then
        begin
          Gone := I;
          GoneVal := I;
          Break;
        end;
  if Gone >= 0 then
      DiagText := DiagText + Format('snapbad slot=%d cmp=%d dup=%d at=%d missing=%d',
        [ASlot, MComp, Twice, TwicePos, GoneVal]) + sLineBreak;
end;
procedure TSortScene.SnapMerge(ASlot: Integer);
var
  I, Base: Integer;
begin
  Base := ASlot * N;
  for I := 0 to N - 1 do
      MSnap[Base + I] := Buf[I];
  MCum[ASlot] := MComp;
  DesM[ASlot] := DescentsOfSlot(ASlot, False);
  { DIAG: is the live array a permutation at the moment the snapshot is taken? }
  if Diag then
      DiagScan(ASlot);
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
          MSnap[K2] := Buf[K2];
      MCum[0] := 0;
      DesM[0] := DescentsOfSlot(0, False);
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
          { The window's inputs are copied to Aux first, and the merge writes back into Buf.  That
            keeps the writes in place, which is what a viewer expects to see move, and it is also
            the only form in which a half finished window is not a lie: see the note on the
            snapshot point below. }
          for K := Lo to Hi - 1 do
              Tmp[K] := Buf[K];
          I := Lo;
          J := Mid;
          K := Lo;
          while (I < Mid) and (J < Hi) do
            begin
              Inc(MComp);
              if Tmp[I] <= Tmp[J] then
                begin
                  Buf[K] := Tmp[I];
                  Inc(I);
                end
              else
                begin
                  Buf[K] := Tmp[J];
                  Inc(J);
                end;
              Inc(K);
            end;
          while I < Mid do
            begin
              Buf[K] := Tmp[I];
              Inc(I);
              Inc(K);
            end;
          while J < Hi do
            begin
              Buf[K] := Tmp[J];
              Inc(J);
              Inc(K);
            end;

          Inc(Windows);

          { Snapshots are taken HERE, on the window boundary, and only here.  In the middle of a
            window the array is not a permutation of the input and cannot be made into one by any
            assembly: the cells past the output cursor still hold the elements that belong at
            those positions, while the prefix already holds copies of the ones the merge has
            consumed, so a "settled prefix plus untouched tail" picture shows the same value twice
            and loses the one that was pushed out.  Measured on the source's own composite this
            duplicated two cells in forty seven of sixty four slots.  A boundary is the first
            moment the state is real, and 255 of them is far more resolution than 63 slots need. }
          if ARecord then
            while (MSlots < SLOTS - 1) and (MComp * (SLOTS - 1) >= MSlots * ATotal) do
              begin
                SnapMerge(MSlots);
                Inc(MSlots);
              end;

          Lo := Hi;
        end;
      W := W * 2;
    end;

  if ARecord then
    begin
      { The finished array fills the tail: slot SLOTS-1 is the sorted run, with no descents by
        construction, and any slot the clock skipped joins it. }
      while MSlots < SLOTS do
        begin
          for K := 0 to N - 1 do
              MSnap[MSlots * N + K] := Buf[K];
          MCum[MSlots] := MComp;
          if MSlots = SLOTS - 1 then
              DesM[MSlots] := DescentsOfSlot(MSlots, False)
          else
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

{ How many places does the strip step down.  A sorted ramp has none, a shuffle about half. }
function TSortScene.DescentsOfSlot(ASlot: Integer; AQuick: Boolean): Single;
var
  I, Hits, Base: Integer;
begin
  Hits := 0;
  Base := ASlot * N;
  for I := 0 to N - 2 do
      if AQuick then
        begin
          if QSnap[Base + I] > QSnap[Base + I + 1] then
              Inc(Hits);
        end
      else
        begin
          if MSnap[Base + I] > MSnap[Base + I + 1] then
              Inc(Hits);
        end;
  Result := Hits;
end;

{ The same count over a plain array, so the metric itself can be tested against arrays whose
  answer is known by hand. }
function TSortScene.DescentsOfArray(const A: TFloatArr; ACount: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ACount - 2 do
      if A[I] > A[I + 1] then
          Inc(Result);
end;

procedure TSortScene.SwapAt(A, B: Integer);
var
  T: Single;
begin
  T := Buf[A];
  Buf[A] := Buf[B];
  Buf[B] := T;
end;

{ Quick sort, median of three, in place.  A snapshot per finished partition: everything left of
  a pivot is smaller, everything right of it is larger, and the frontier is the set of pending
  partitions. }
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

  Inc(QQuiet);
  if ARecord then
    while (QSlots < SLOTS - 1) and (QComp * (SLOTS - 1) >= QSlots * ATotal) do
      begin
        for K := 0 to N - 1 do
            QSnap[QSlots * N + K] := Buf[K];
        QCum[QSlots] := QComp;
        DesQ[QSlots] := DescentsOfSlot(QSlots, True);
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
  QQuiet := 0;
  if ARecord then
    begin
      for K := 0 to N - 1 do
          QSnap[K] := Buf[K];
      QCum[0] := 0;
      DesQ[0] := DescentsOfSlot(0, True);
      QSlots := 1;
    end
  else
      QSlots := 0;
  QSortRec(0, N - 1, ARecord, ATotal);

  if ARecord then
    begin
      while QSlots < SLOTS do
        begin
          for K := 0 to N - 1 do
              QSnap[QSlots * N + K] := Buf[K];
          QCum[QSlots] := QComp;
          if QSlots = SLOTS - 1 then
              DesQ[QSlots] := DescentsOfSlot(QSlots, True)
          else
              DesQ[QSlots] := 0;
          Inc(QSlots);
        end;
    end
  else
    begin
      TotalWinQ := QQuiet;
      TotalCmpQ := QComp;
    end;
end;

{ Two passes over each sort.

  The first pass only counts how many comparisons the run costs, because a snapshot every window
  would be three hundred of them and the page has sixty four slots.  The second pass records slot
  s at the comparison where s / 63 of the run is behind it, so the two strips are compared at the
  same share of their own work rather than at the same wall clock. }
procedure TSortScene.Rebuild;
var
  I: Integer;
begin
  BuildMs := PerfMs;
  Shuffle;

  TotalCmpM := 1;
  TotalCmpQ := 1;
  SortMerge(False, 1);
  SortQuick(False, 1);

  SortMerge(True, TotalCmpM);
  { The merge pass leaves its result in Buf; keep it, because the quick pass is about to overwrite
    the very array the source used for both. }
  for I := 0 to N - 1 do
      MergeOut[I] := Buf[I];

  SortQuick(True, TotalCmpQ);
  for I := 0 to N - 1 do
      QuickOut[I] := Buf[I];

  BuildMs := PerfMs - BuildMs;
  LastN := N;
  LastSeed := FSeed;
end;

{ --------------------------------- the stage ------------------------------- }

{ One strip: N bars, height from the value, hue from the value too, so the ramp is a colour
  gradient and the confetti is a rainbow in the wrong order. }
procedure TSortScene.DrawStrip(D: TDrawEngine; const R: TDERect; ASlot: Integer;
  AQuick: Boolean; const ATitle: string; Accent: TDEColor);
var
  X, Y, W, H, Bw, Hh, V, Den: Single;
  I, Base: Integer;
  Info: string;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 60) or (H < 40) then
      Exit;
  X := R[0, 0];
  Y := R[0, 1];

  Den := Max(1, N - 1);
  if AQuick then
    begin
      Info := Format('slot %d/63  /  %d cmp  /  %d breaks', [ASlot, QCum[ASlot],
        Round(DesQ[ASlot])]);
    end
  else
      Info := Format('slot %d/63  /  %d cmp  /  %d breaks', [ASlot, MCum[ASlot],
        Round(DesM[ASlot])]);
  Base := ASlot * N;
  TextAt(D, X + 2, Y, W * 0.30, ATitle, 11, Accent);
  TextAt(D, X + W * 0.32, Y, W * 0.68 - 2, Info, 10, MutedColor);

  Y := Y + 22;
  H := H - 26;
  if H < 20 then
      Exit;
  Bw := W / N;
  if Bw < 1 then
      Bw := 1;

  for I := 0 to N - 1 do
    begin
      if AQuick then
          V := QSnap[Base + I]
      else
          V := MSnap[Base + I];
      Hh := (V + 1) / N * H;
      if Hh < 1 then
          Hh := 1;
      D.FillBox(RectV2(X + I * Bw, Y + H - Hh, X + I * Bw + Bw * 0.86, Y + H),
        Hsv(0.58 - 0.52 * (V / Den), 0.62, 0.96, 1));
    end;
end;

procedure TSortScene.DrawRace(D: TDrawEngine; const Rc: TDERect; ASlot: Integer);
var
  Box, Top, Bot: TDERect;
  H, Mid: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 1] - Box[0, 1]) < 90 then
      Exit;
  H := (Box[1, 1] - Box[0, 1] - 26) * 0.5;

  Top := RectV2(Box[0, 0], Box[0, 1], Box[1, 0], Box[0, 1] + H);
  Bot := RectV2(Box[0, 0], Box[0, 1] + H + 26, Box[1, 0], Box[1, 1]);

  DrawStrip(D, Top, ASlot, False, 'MERGE SORT', C(0.42, 0.68, 1.0, 1.0));
  DrawStrip(D, Bot, ASlot, True, 'QUICK SORT', C(1.0, 0.72, 0.32, 1.0));

  { A playhead between the two strips, so the shared share is visible and not just stated. }
  Mid := Top[1, 1] + 13;
  D.DrawLine(V2(Box[0, 0], Mid), V2(Box[1, 0], Mid), C(0.25, 0.34, 0.44, 0.55), 1.0);
  D.FillBox(RectV2(Box[0, 0] + (Box[1, 0] - Box[0, 0]) * ASlot / (SLOTS - 1) - 1, Mid - 5,
    Box[0, 0] + (Box[1, 0] - Box[0, 0]) * ASlot / (SLOTS - 1) + 1, Mid + 5), AmberColor);
end;

procedure TSortScene.DrawGain(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Cap: string;
  NoteW: Single;
  Delta: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  if FChart <> nil then
    begin
      for I := 0 to SLOTS - 1 do
        begin
          FChart.Data.SetNumber('k', I, I);
          { Descents in their own unit: a count of places where the strip steps down. }
          FChart.Data.SetNumber('m', I, DesM[I]);
          FChart.Data.SetNumber('q', I, DesQ[I]);
        end;
      FChart.Data.RowCount := SLOTS;
      FChartRows := SLOTS;
      FChart.ClearReferences;
      { A count starts at zero, and zero is on the page's behalf a real reading here. }
      FChart.YAxis.SetRange(0, Max(1, N - 1));
      Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
      FChartOk := FChart.Render(D, Plot, ccmScreen);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
    end
  else
    begin
      FChartOk := False;
      FChartRows := 0;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  NoteW := Rc[1, 0] - Rc[0, 0] - 36;
  { The sign is put in by hand.  FPC 3.2.2's Format does not accept the plus flag that Delphi's
    does: '%+.1f' silently renders as '.1f percent' and drags the previous argument into the
    output, so a wrong number would have shipped looking almost plausible.  Measured, not assumed. }
  Delta := (TotalCmpQ - TotalCmpM) * 100 / Max(1, TotalCmpM);
  if Delta >= 0
    then Cap := Format('merge %d  /  quick %d  /  quick +%.1f percent', [TotalCmpM, TotalCmpQ, Delta])
  else
      Cap := Format('merge %d  /  quick %d  /  quick %.1f percent', [TotalCmpM, TotalCmpQ, Delta]);
  if not FitsText(D, Cap, 10, NoteW) then
      Cap := Format('merge %d  /  quick %d', [TotalCmpM, TotalCmpQ]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, NoteW, Cap, 10, InkColor);
  Cap := 'a descent is a visible step down in the strip, and sorting is the job of removing them';
  if not FitsText(D, Cap, 9.5, NoteW) then
      Cap := 'sorting is the job of removing every step down';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, NoteW, Cap, 9.5, MutedColor);
end;

procedure TSortScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '315 SORT', 'SORT RACE',
    'the same shuffle, two algorithms, and the comparisons they spend');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE RACE',
    'both strips at the same share of their own comparison budget, so neither gets a head start',
    'both strips at the same share of their run');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ORDER GAINED',
    'breaks in the ramp after every recorded snapshot', 'breaks per snapshot');
end;

procedure TSortScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  I: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'SIZE';
  Values[0] := Format('%d', [N]);
  Notes[0] := 'one permutation, both algorithms get the same one';
  Accents[0] := AccentColor;

  Labels[1] := 'MERGE CMP';
  Values[1] := Format('%d', [TotalCmpM]);
  Notes[1] := Format('%d windows  /  no pivot to guess wrong', [TotalWinM]);
  Accents[1] := GreenColor;

  Labels[2] := 'QUICK CMP';
  Values[2] := Format('%d', [TotalCmpQ]);
  Notes[2] := Format('%d partitions  /  median of three', [TotalWinQ]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME (LAST)';
  if FrameMs < 0.05 then
    begin
      Values[3] := '--';
      Notes[3] := 'first frame: nothing measured yet';
    end
  else
    begin
      Values[3] := Format('%.2f ms', [FrameMs]);
      Notes[3] := Format('%.2f draw  /  %.2f cached build', [DrawMs, BuildMs]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := 'both sorts get the same one';
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%d windows', [TotalWinM]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%d partitions', [TotalWinQ]);
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f draw', [DrawMs]);

  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for I := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + I * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 120, Labels[I], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 160, Y - 1, 150, Values[I], 10, InkColor);
          TextAt(D, Rc[0, 0] + 320, Y + 1, Rc[1, 0] - Rc[0, 0] - 330, Notes[I], 8.5,
            Accents[I]);
        end;
      Exit;
    end;
  for I := 0 to 3 do
      StatCard(D, ColumnRect(Rc, I, 4, CARD_GUTTER), Labels[I], Values[I], Notes[I],
        Accents[I]);
end;

procedure TSortScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Note: string;
  T0, TFrame: Double;
  P: Single;
  Need: Integer;
begin
  TFrame := PerfMs;

  Need := Round(ClampF(Ctx.LiveParam[0], N_MIN, N_MAX));
  FSeed := ClampF(Ctx.LiveParam[1], 0, 1);
  FSpeed := ClampF(Ctx.LiveParam[2], SPEED_MIN, SPEED_MAX);
  Inc(FFrame);

  if Need <> N then
    begin
      N := Need;
      AllocAll;
    end;
  if (N <> LastN) or (Abs(FSeed - LastSeed) > 0.0001) then
      Rebuild;

  { Playback is keyed to the frame counter, not to the wall clock, so a capture run and the live
    window step through the same snapshots. }
  P := FFrame * FSpeed / 90;
  P := P - Int(P);
  FSlot := Trunc(P * (SLOTS - 0.001));
  if FSlot < 0 then
      FSlot := 0;
  if FSlot > SLOTS - 1 then
      FSlot := SLOTS - 1;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  DrawRace(D, Lay.StageCell, FSlot);
  DrawGain(D, Lay.SignalCell);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('%d values, %d vs %d comparisons', [N, TotalCmpM, TotalCmpQ])
  else
      Note := 'a bar strip is a permutation you can read: sorted is a ramp, shuffled is '
        + 'confetti';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure TSortScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TSortScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J, Hits, Bumps, Dup: Integer;
  Seen: array [0 .. N_MAX - 1] of Integer;
  Rev, Ramp: TFloatArr;
  Lg: Double;
  Lb, Ub: Integer;

  { Sorted and a permutation of 0 .. N-1, for one finished array. }
  function ArraysOk(const A: TFloatArr; const AName: string): Boolean;
  var
    P: Integer;
    LocOk: Boolean;
  begin
    LocOk := True;
    for P := 1 to N - 1 do
        if A[P] < A[P - 1] then
          begin
            ALog.Add(Format('sort:fail %s is not sorted at %d', [AName, P]));
            LocOk := False;
            Break;
          end;
    for P := 0 to N - 1 do
        Seen[P] := 0;
    for P := 0 to N - 1 do
      begin
        J := Round(A[P]);
        if (J < 0) or (J > N - 1) then
          begin
            ALog.Add(Format('sort:fail %s holds %d at %d', [AName, J, P]));
            LocOk := False;
            Break;
          end;
        Inc(Seen[J]);
      end;
    Dup := 0;
    for P := 0 to N - 1 do
        if Seen[P] <> 1 then
            Inc(Dup);
    if Dup > 0 then
      begin
        ALog.Add(Format('sort:fail %s is not a permutation, %d values are wrong', [AName,
          Dup]));
        LocOk := False;
      end;
    Result := LocOk;
  end;

  { Every stored snapshot must be a permutation of the same input.  A quicksort snapshot is a run
    of swaps and can only fail this if the swap code is wrong; a merge snapshot is a state between
    two windows, and the source's assembled version failed this test in forty seven slots out of
    sixty four.  This is the check that found it. }
  function SnapshotsOk(const AQuick: Boolean): Boolean;
  var
    P, Q, S, Bad, Wrong, Shown, Dbl, J: Integer;
    V, H: Single;
    FirstBad: Integer;
  begin
    Result := True;
    Bad := 0;
    FirstBad := -1;
    for S := 0 to SLOTS - 1 do
      begin
        for P := 0 to N - 1 do
            Seen[P] := 0;
        Wrong := 0;
        for P := 0 to N - 1 do
          begin
            if AQuick then
                V := QSnap[S * N + P]
            else
                V := MSnap[S * N + P];
            Q := Round(V);
            if (Q < 0) or (Q > N - 1) then
              begin
                Inc(Wrong);
                if (FirstBad < 0) and (Wrong <= 3) then
                    ALog.Add(Format('sort:diag %s slot %d pos %d holds %.2f, out of range',
                      [BoolToStr(AQuick, True), S, P, V]));
              end
            else
                Inc(Seen[Q]);
          end;
        Dbl := 0;
        for P := 0 to N - 1 do
            if Seen[P] <> 1 then
              begin
                Inc(Wrong);
                Inc(Dbl);
                if (FirstBad < 0) and (Dbl <= 3) then
                    ALog.Add(Format('sort:diag %s slot %d value %d appears %d times',
                      [BoolToStr(AQuick, True), S, P, Seen[P]]));
              end;
        if Wrong > 0 then
          begin
            Inc(Bad);
            if FirstBad < 0 then
                FirstBad := S;
            if Bad <= 2 then
                ALog.Add(Format('sort:fail snapshot %d (%s) is not a permutation, %d slots '
                  + 'wrong', [S, BoolToStr(AQuick, True), Wrong]));
          end;
      end;
    { Which slots are bad matters: the ones the clock filled and the ones taken from the finished
      array should not fail the same way. }
    Shown := 0;
    for S := 0 to SLOTS - 1 do
        if (S mod 8 = 0) or (S >= SLOTS - 3) then
          begin
            for P := 0 to N - 1 do
                Seen[P] := 0;
            for P := 0 to N - 1 do
              begin
                if AQuick then
                    Q := Round(QSnap[S * N + P])
                else
                    Q := Round(MSnap[S * N + P]);
                if (Q >= 0) and (Q <= N - 1) then
                    Inc(Seen[Q]);
              end;
            Wrong := 0;
            for P := 0 to N - 1 do
                if Seen[P] <> 1 then
                    Inc(Wrong);
            if Shown < 12 then
              begin
                if AQuick then
                  begin
                    J := QCum[S];
                    H := DesQ[S];
                  end
                else
                  begin
                    J := MCum[S];
                    H := DesM[S];
                  end;
                ALog.Add(Format('sort:slot %d %s cum=%d breaks=%d wrong=%d', [S,
                  BoolToStr(AQuick, True), J, Round(H), Wrong]));
                Inc(Shown);
              end;
          end;
    ALog.Add(Format('sort:snapshots %s all_permutations=%s bad=%d of %d',
      [BoolToStr(AQuick, True), BoolToStr(Bad = 0, True), Bad, SLOTS]));
    Result := Bad = 0;
  end;

  { The recorded counters walk from zero to the total without ever stepping back. }
  function CountersOk(const AQuick: Boolean): Boolean;
  var
    S, Prev, Cur: Integer;
  begin
    Result := True;
    Prev := -1;
    for S := 0 to SLOTS - 1 do
      begin
        if AQuick then
            Cur := QCum[S]
        else
            Cur := MCum[S];
        if Cur < Prev then
          begin
            ALog.Add(Format('sort:fail counter %s falls at slot %d',
              [BoolToStr(AQuick, True), S]));
            Result := False;
          end;
        Prev := Cur;
      end;
    if AQuick then
        Cur := TotalCmpQ
    else
        Cur := TotalCmpM;
    if Prev <> Cur then
      begin
        ALog.Add(Format('sort:fail counter %s ends at %d, total is %d',
          [BoolToStr(AQuick, True), Prev, Cur]));
        Result := False;
      end;
  end;

begin
  Ok := True;
  ALog.Add(Format('sort:size=%d seed=%.2f speed=%.2f slot=%d', [N, FSeed, FSpeed, FSlot]));
  ALog.Add(Format('sort:comparisons merge=%d quick=%d', [TotalCmpM, TotalCmpQ]));
  ALog.Add(Format('sort:runs merge_windows=%d quick_partitions=%d', [TotalWinM, TotalWinQ]));
  ALog.Add(Format('sort:time build=%.3f draw=%.3f page=%.3f frame=%.3f', [BuildMs, DrawMs,
    PageMs, FrameMs]));
  ALog.Add(Format('sort:breaks first=%d,%d mid=%d,%d last=%d,%d',
    [Round(DesM[0]), Round(DesQ[0]), Round(DesM[SLOTS div 2]), Round(DesQ[SLOTS div 2]),
     Round(DesM[SLOTS - 1]), Round(DesQ[SLOTS - 1])]));
  if DiagText <> '' then
      ALog.Add('sort:diag ' + StringReplace(Trim(DiagText), sLineBreak, ' | ', [rfReplaceAll]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"', [BoolToStr(FChartOk,
        True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 err="' + FChartError + '"');

  { The metric first: it is the whole of the right cell. }
  SetLength(Rev, N);
  SetLength(Ramp, N);
  for I := 0 to N - 1 do
    begin
      Rev[I] := N - 1 - I;
      Ramp[I] := I;
    end;
  ALog.Add(Format('sort:metric reversed=%d (want %d) sorted=%d (want 0)',
    [DescentsOfArray(Rev, N), N - 1, DescentsOfArray(Ramp, N)]));
  if DescentsOfArray(Rev, N) <> N - 1 then
    begin
      ALog.Add('sort:fail the descent counter does not see a reversed ramp');
      Ok := False;
    end;
  if DescentsOfArray(Ramp, N) <> 0 then
    begin
      ALog.Add('sort:fail the descent counter sees a break in a sorted ramp');
      Ok := False;
    end;
  Rev := nil;
  Ramp := nil;

  { Both results, not just whichever pass ran last. }
  if not ArraysOk(MergeOut, 'merge') then
      Ok := False;
  if not ArraysOk(QuickOut, 'quick') then
      Ok := False;

  { The merge comparison count has a theorem behind it: every bottom up merge sort on N keys
    spends at least N log2 N / 2 comparisons and at most N ceil(log2 N) plus the tail. }
  Lg := Ln(N) / Ln(2);
  Lb := Round(N * Lg / 2) - N;
  Ub := Round(N * Ceil(Lg)) + N;
  ALog.Add(Format('sort:bound merge=%d in [%d,%d] log2=%.3f', [TotalCmpM, Lb, Ub, Lg]));
  if (TotalCmpM < Lb) or (TotalCmpM > Ub) then
    begin
      ALog.Add('sort:fail the merge comparison count is outside the merge sort bounds');
      Ok := False;
    end;
  { A median of three quick sort on a permutation of this size, with a sane counter, lands well
    under four comparisons a level. }
  if (TotalCmpQ < N div 2) or (TotalCmpQ > Round(4 * N * Lg)) then
    begin
      ALog.Add(Format('sort:fail the quick comparison count %d is not plausible for n=%d',
        [TotalCmpQ, N]));
      Ok := False;
    end;

  if not SnapshotsOk(False) then
      Ok := False;
  if not SnapshotsOk(True) then
      Ok := False;
  if not CountersOk(False) then
      Ok := False;
  if not CountersOk(True) then
      Ok := False;

  { The floor of both curves is zero, and the shuffle is not already sorted. }
  if Round(DesM[SLOTS - 1]) <> 0 then
    begin
      ALog.Add('sort:fail the merge strip still breaks at the end');
      Ok := False;
    end;
  if Round(DesQ[SLOTS - 1]) <> 0 then
    begin
      ALog.Add('sort:fail the quick strip still breaks at the end');
      Ok := False;
    end;
  Hits := 0;
  for I := 0 to N - 2 do
      if Src[I] > Src[I + 1] then
          Inc(Hits);
  ALog.Add(Format('sort:shuffle breaks=%d of %d', [Hits, N - 1]));
  if Hits < N div 4 then
    begin
      ALog.Add(Format('sort:fail the shuffle only broke %d times', [Hits]));
      Ok := False;
    end;
  Bumps := 0;
  for I := 1 to SLOTS - 1 do
      if Round(DesM[I]) > Round(DesM[I - 1]) then
          Inc(Bumps);
  ALog.Add(Format('sort:merge descents rise on %d of %d steps', [Bumps, SLOTS - 1]));

  if MSlots <> SLOTS then
    begin
      ALog.Add(Format('sort:fail merge snapshots %d of %d', [MSlots, SLOTS]));
      Ok := False;
    end;
  if QSlots <> SLOTS then
    begin
      ALog.Add(Format('sort:fail quick snapshots %d of %d', [QSlots, SLOTS]));
      Ok := False;
    end;
  if FChart = nil then
    begin
      ALog.Add('sort:fail the chart object was never created');
      Ok := False;
    end
  else if not FChartOk then
    begin
      ALog.Add('sort:fail chart:' + FChartError);
      Ok := False;
    end;
  if FrameMs <= 0 then
    begin
      ALog.Add('sort:fail the frame was never measured');
      Ok := False;
    end;

  if Ok then
      ALog.Add('sort:state=ok')
  else
      ALog.Add('sort:state=fail');
  Result := Ok;
end;

function NewSortScene: TDemoScene;
begin
  Result := TSortScene.Create;
end;

end.
