{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Layout                                         * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Layout: label wrapping, node measurement, ranking, ordering, routing and   * }
{ * the DoLayout pipeline.                                                   * }
{ ************************************************************************** }
{ Layout                                                                       }
{ ---------------------------------------------------------------------------- }

function TScriptChart.WrapLabel(const Canvas: TChartCanvas; const AText: SystemString;
  const AFontSize, AMaxWidth: Double): TScriptChartStringArray;
var
  Raw: TScriptChartStringArray;
  i, j, P, N: Integer;
  Cur, Cand, Left, Right: SystemString;
  Line: SystemString;
  W: Double;

  procedure Emit(const S: SystemString);
  var
    K: Integer;
  begin
    K := Length(Result);
    SetLength(Result, K + 1);
    Result[K] := S;
  end;

  function Measure(const S: SystemString): Double;
  begin
    if S = '' then
      Exit(0);
    Result := Canvas.TextSize(S, AFontSize)[0];
  end;

begin
  SetLength(Result, 0);
  if Trim(AText) = '' then
  begin
    Emit('');
    Exit;
  end;

  { Split hard line breaks first; they are always honoured. The split is done
    by hand so a trailing newline never produces a phantom blank line. }
  SetLength(Raw, 0);
  P := 1;
  i := 1;
  while i <= Length(AText) + 1 do
  begin
    if (i > Length(AText)) or (AText[i] = #10) then
    begin
      Line := Copy(AText, P, i - P);
      if (Line <> '') and (Line[Length(Line)] = #13) then
        Delete(Line, Length(Line), 1);
      N := Length(Raw);
      SetLength(Raw, N + 1);
      Raw[N] := Line;
      P := i + 1;
    end;
    Inc(i);
  end;

  for i := 0 to High(Raw) do
  begin
    Line := Raw[i];
    if Trim(Line) = '' then
    begin
      Emit('');
      Continue;
    end;

    Cur := '';
    P := 1;
    while P <= Length(Line) do
    begin
      { The candidate is rebuilt from the current line every step. It used to
        accumulate for the whole paragraph, so after the first break the
        measurement still counted the text of earlier lines: every overflow
        looked worse, and the rest of the paragraph was chopped one word (and
        then one character) at a time. }
      Cand := Cur;
      SCAddChar(Cand, Line[P]);
      W := Measure(Cand);
      if (Cur = '') or (W <= AMaxWidth) then
      begin
        Cur := Cand;
        Inc(P);
        Continue;
      end;

      { Overflow: break at the last space when it keeps a usable prefix,
        otherwise break inside the word (this is what CJK labels need). }
      N := 0;
      for j := Length(Cur) downto 1 do
        if Cur[j] = ' ' then
        begin
          N := j;
          Break;
        end;
      if (N > 1) and (N >= Length(Cur) div 2) then
      begin
        Left := TrimRight(Copy(Cur, 1, N - 1));
        Right := TrimLeft(Copy(Cur, N + 1, MaxInt));
        Emit(Left);
        Cur := Right;
        SCAddChar(Cur, Cand[Length(Cand)]);
      end
      else
      begin
        Emit(Cur);
        Cur := '';
        SCAddChar(Cur, Cand[Length(Cand)]);
      end;
      Inc(P);
    end;
    if Cur <> '' then
      Emit(Cur);
  end;
end;

procedure TScriptChart.MeasureNode(const Canvas: TChartCanvas; const N: TScriptChartNode);
var
  S: TVec2;
  BaseW, BaseH: Double;
  i, Pass: Integer;
  BlockH, Need, Wide: Double;
begin
  N.TextLines := WrapLabel(Canvas, N.DisplayLabel, FTheme.FontSize, FMaxLabelWidth);
  N.TextBlock := '';
  for i := 0 to High(N.TextLines) do
  begin
    if i > 0 then
      SCAddChar(N.TextBlock, #10);
    SCAppendText(N.TextBlock, N.TextLines[i]);
  end;
  if Trim(N.TextBlock) = '' then
    N.TextBlock := N.ID;

  S := Canvas.TextSize(N.TextBlock, FTheme.FontSize);
  N.TextW := S[0];
  N.TextH := Math.Max(S[1], FTheme.FontSize * 1.2);

  { The note block is wrapped at the same width as the label (a wider note
    would make the node look like a text panel) and measured at the note
    font size. }
  if Trim(N.NoteText) <> '' then
  begin
    N.NoteLines := WrapLabel(Canvas, N.NoteText, FTheme.FontSize * SCNoteFontScale,
      FMaxLabelWidth);
    { Measure per line: a joint block measurement folds in extra leading and
      would make the note band far taller than the text it holds. }
    S := Canvas.TextSize('Ag', FTheme.FontSize * SCNoteFontScale);
    N.NoteH := Math.Max(S[1], FTheme.FontSize * SCNoteFontScale * 1.2) *
      Math.Max(1, Length(N.NoteLines));
    N.NoteW := 0;
    for i := 0 to High(N.NoteLines) do
    begin
      S := Canvas.TextSize(N.NoteLines[i], FTheme.FontSize * SCNoteFontScale);
      N.NoteW := Math.Max(N.NoteW, S[0]);
    end;
  end
  else
  begin
    SetLength(N.NoteLines, 0);
    N.NoteW := 0;
    N.NoteH := 0;
  end;

  BaseW := Math.Max(FMinNodeWidth, N.TextW + 2 * FPaddingX);
  BaseH := Math.Max(FMinNodeHeight, N.TextH + 2 * FPaddingY);
  if N.NoteH > 0 then
  begin
    BaseW := Math.Max(BaseW, N.NoteW + 2 * FPaddingX);
    BaseH := BaseH + N.NoteH + FTheme.FontSize * SCNoteGapScale;
  end;

  case N.Shape of
    snsDiamond:
      begin
        { A diamond loses usable width quickly towards its tips, so the text
          box is padded more aggressively than for a rectangle. }
        N.SizeW := BaseW + 46;
        N.SizeH := BaseH + 30;
      end;
    snsCircle:
      begin
        N.SizeW := Math.Max(Math.Max(BaseW, N.TextW * 1.45), BaseH);
        N.SizeH := N.SizeW;
      end;
    snsHexagon:
      begin
        { The clipped tips eat horizontal room: widen by half the text width
          so the flat middle still holds the label. }
        N.SizeW := BaseW + N.TextW * 0.5;
        N.SizeH := BaseH;
      end;
    snsParallelogram:
      begin
        N.SizeW := BaseW + 22;
        N.SizeH := BaseH;
      end;
    snsSubroutine:
      begin
        { Two inner rails plus text padding must not touch. }
        N.SizeW := BaseW + 30;
        N.SizeH := BaseH;
      end;
    snsCylinder:
      begin
        { The elliptical caps cost vertical room at both ends and a little
          horizontal room for the outline stroke. }
        N.SizeW := BaseW + 6;
        N.SizeH := BaseH + 14;
      end;
  else
    begin
      N.SizeW := BaseW;
      N.SizeH := BaseH;
    end;
  end;

  { Both text bands must live inside the silhouette, not merely inside the
    bounding box. The label band sits BlockH/2 above the centre and the note
    band BlockH/2 below it, which for a diamond or a circle is exactly where
    the outline is narrowest. Widen until both bands fit; widening enlarges
    every shape monotonically, so a handful of passes settle. A circle keeps
    W = H, so its height follows the new width. }
  if N.NoteH > 0 then
  begin
    BlockH := N.TextH + FTheme.FontSize * SCNoteGapScale + N.NoteH;
    Need := Math.Max(N.TextW, N.NoteW) + 2 * SCBandPad;
    for Pass := 1 to 8 do
    begin
      Wide := Math.Min(
        ScriptChartBandWidth(N.Shape, N.SizeW, N.SizeH, -BlockH * 0.5,
        FTheme.CornerRadius),
        ScriptChartBandWidth(N.Shape, N.SizeW, N.SizeH, BlockH * 0.5,
        FTheme.CornerRadius));
      if Wide >= Need then
        Break;
      N.SizeW := N.SizeW + (Need - Wide) + 4;
      if N.Shape = snsCircle then
        N.SizeH := N.SizeW;
    end;
  end;
end;

procedure TScriptChart.BuildRanks;
var
  N, i, k, Top, U, V, Head, Tail: Integer;
  State: TScriptChartIntArray;
  Adj: array of TScriptChartIntArray;
  Indeg, Rank: TScriptChartIntArray;
  Queue: TScriptChartIntArray;
  StackNode, StackEdge: TScriptChartIntArray;
  E: TScriptChartEdge;
  MinRank, MaxRank: Integer;
  LayoutU, LayoutV: Integer;
begin
  N := Length(FNodes);
  SetLength(State, N);
  for i := 0 to N - 1 do
    State[i] := 0;
  SetLength(Adj, N);
  for i := 0 to N - 1 do
    SetLength(Adj[i], 0);
  for i := 0 to High(FEdges) do
  begin
    E := FEdges[i];
    E.LayoutReversed := False;
    if E.Source = E.Target then
      Continue;
    k := Length(Adj[E.Source.Index]);
    SetLength(Adj[E.Source.Index], k + 1);
    Adj[E.Source.Index][k] := i;
  end;

  { Iterative DFS: every edge that points back to a node on the current stack
    is a back edge. Marking (not deleting) it keeps the drawing intact while
    making the ranking graph acyclic. The explicit stack avoids a recursion
    limit on large scripts. }
  SetLength(StackNode, Math.Max(1, N));
  SetLength(StackEdge, Math.Max(1, N));
  for i := 0 to N - 1 do
    if State[i] = 0 then
    begin
      Top := 0;
      StackNode[0] := i;
      StackEdge[0] := 0;
      State[i] := 1;
      while Top >= 0 do
      begin
        U := StackNode[Top];
        if StackEdge[Top] < Length(Adj[U]) then
        begin
          E := FEdges[Adj[U][StackEdge[Top]]];
          Inc(StackEdge[Top]);
          V := E.Target.Index;
          if State[V] = 1 then
            E.LayoutReversed := True
          else if State[V] = 0 then
          begin
            Inc(Top);
            StackNode[Top] := V;
            StackEdge[Top] := 0;
            State[V] := 1;
          end;
        end
        else
        begin
          State[U] := 2;
          Dec(Top);
        end;
      end;
    end;

  { Rank graph over the acyclic orientation. }
  SetLength(Indeg, N);
  SetLength(Rank, N);
  SetLength(FPreds, N);
  SetLength(FSuccs, N);
  for i := 0 to N - 1 do
  begin
    Indeg[i] := 0;
    Rank[i] := 0;
    SetLength(FPreds[i], 0);
    SetLength(FSuccs[i], 0);
  end;
  for i := 0 to High(FEdges) do
  begin
    E := FEdges[i];
    if E.Source = E.Target then
      Continue;
    if E.LayoutReversed then
    begin
      LayoutU := E.Target.Index;
      LayoutV := E.Source.Index;
    end
    else
    begin
      LayoutU := E.Source.Index;
      LayoutV := E.Target.Index;
    end;
    k := Length(FSuccs[LayoutU]);
    SetLength(FSuccs[LayoutU], k + 1);
    FSuccs[LayoutU][k] := LayoutV;
    k := Length(FPreds[LayoutV]);
    SetLength(FPreds[LayoutV], k + 1);
    FPreds[LayoutV][k] := LayoutU;
    Inc(Indeg[LayoutV]);
  end;

  { Longest path ranking in topological order: rank[v] = max(rank[u] + 1). }
  SetLength(Queue, Math.Max(1, N));
  Head := 0;
  Tail := 0;
  for i := 0 to N - 1 do
    if Indeg[i] = 0 then
    begin
      Queue[Tail] := i;
      Inc(Tail);
    end;
  while Head < Tail do
  begin
    U := Queue[Head];
    Inc(Head);
    for k := 0 to High(FSuccs[U]) do
    begin
      V := FSuccs[U][k];
      if Rank[U] + 1 > Rank[V] then
        Rank[V] := Rank[U] + 1;
      Dec(Indeg[V]);
      if Indeg[V] = 0 then
      begin
        Queue[Tail] := V;
        Inc(Tail);
      end;
    end;
  end;

  if Tail < N then
  begin
    { Should be unreachable after the DFS reversal pass; keep the layout
      usable instead of leaving nodes unranked. }
    AddWarning(0, 'cycle breaking left unranked nodes; falling back to declaration order');
    for i := 0 to N - 1 do
      if Indeg[i] > 0 then
        Rank[i] := i;
  end;

  MinRank := High(Integer);
  MaxRank := 0;
  for i := 0 to N - 1 do
  begin
    if Rank[i] < MinRank then
      MinRank := Rank[i];
    if Rank[i] > MaxRank then
      MaxRank := Rank[i];
  end;
  if MinRank = High(Integer) then
    MinRank := 0;
  for i := 0 to N - 1 do
    Rank[i] := Rank[i] - MinRank;
  FRankCount := MaxRank - MinRank + 1;

  for i := 0 to N - 1 do
  begin
    FNodes[i].Rank := Rank[i];
  end;
end;

procedure TScriptChart.BuildLayers;
var
  i, r: Integer;
  Cnt: Integer;
begin
  SetLength(FLayers, Math.Max(1, FRankCount));
  for r := 0 to High(FLayers) do
    SetLength(FLayers[r], 0);
  for i := 0 to High(FNodes) do
  begin
    r := EnsureRange(FNodes[i].Rank, 0, High(FLayers));
    Cnt := Length(FLayers[r]);
    SetLength(FLayers[r], Cnt + 1);
    FLayers[r][Cnt] := FNodes[i];
    FNodes[i].Order := Cnt;
  end;
end;

procedure TScriptChart.SweepLayer(const LayerIdx: Integer; const UseSuccs: Boolean);
var
  Layer: TScriptChartNodeArray;
  Keys, Old: array of Double;
  Neigh: TScriptChartIntArray;
  i, j, Count, Cnt: Integer;
  Sum: Double;
  N: TScriptChartNode;
  TmpN: TScriptChartNode;
  TmpD: Double;
begin
  if (LayerIdx < 0) or (LayerIdx > High(FLayers)) then
    Exit;
  Layer := FLayers[LayerIdx];
  Count := Length(Layer);
  if Count < 2 then
  begin
    for i := 0 to Count - 1 do
      Layer[i].Order := i;
    FLayers[LayerIdx] := Layer;
    Exit;
  end;

  SetLength(Keys, Count);
  SetLength(Old, Count);
  for i := 0 to Count - 1 do
  begin
    N := Layer[i];
    if UseSuccs then
      Neigh := FSuccs[N.Index]
    else
      Neigh := FPreds[N.Index];
    Sum := 0;
    Cnt := 0;
    for j := 0 to High(Neigh) do
    begin
      Sum := Sum + FNodes[Neigh[j]].Order;
      Inc(Cnt);
    end;
    if Cnt > 0 then
      Keys[i] := Sum / Cnt
    else
      Keys[i] := N.Order;
    Old[i] := N.Order;
  end;

  { Insertion sort: stable, cheap for layer sizes seen in real diagrams, and
    the old order doubles as the tie breaker. }
  for i := 1 to Count - 1 do
  begin
    j := i;
    while j > 0 do
    begin
      if (Keys[j - 1] > Keys[j]) or
        ((Keys[j - 1] = Keys[j]) and (Old[j - 1] > Old[j])) then
      begin
        TmpN := Layer[j - 1];
        Layer[j - 1] := Layer[j];
        Layer[j] := TmpN;
        TmpD := Keys[j - 1];
        Keys[j - 1] := Keys[j];
        Keys[j] := TmpD;
        TmpD := Old[j - 1];
        Old[j - 1] := Old[j];
        Old[j] := TmpD;
        Dec(j);
      end
      else
        Break;
    end;
  end;

  for i := 0 to Count - 1 do
    Layer[i].Order := i;
  FLayers[LayerIdx] := Layer;
end;

procedure TScriptChart.OrderLayers;
var
  Iter, r, i, Best, Cur: Integer;
  SavedLayers: TScriptChartLayers;
begin
  if FOrdering <> scoAuto then
  begin
    ApplyOrderKeys;
    FLastCrossings := CrossingCount;
    Exit;
  end;

  { Barycenter sweeps are a heuristic: each round can make the picture worse.
    Keep the tidiest state seen (measured by edge crossings) instead of
    blindly accepting the last round. }
  Best := CrossingCount;
  SetLength(SavedLayers, Math.Max(1, Length(FLayers)));
  for r := 0 to High(FLayers) do
    SavedLayers[r] := Copy(FLayers[r], 0, Length(FLayers[r]));

  for Iter := 1 to FOrderSweeps do
  begin
    for r := 1 to High(FLayers) do
      SweepLayer(r, False);
    for r := High(FLayers) - 1 downto 0 do
      SweepLayer(r, True);
    Cur := CrossingCount;
    if Cur < Best then
    begin
      Best := Cur;
      for r := 0 to High(FLayers) do
        SavedLayers[r] := Copy(FLayers[r], 0, Length(FLayers[r]));
    end;
  end;

  for r := 0 to High(FLayers) do
  begin
    if (r <= High(SavedLayers)) and (Length(SavedLayers[r]) = Length(FLayers[r])) then
      FLayers[r] := Copy(SavedLayers[r], 0, Length(SavedLayers[r]));
    for i := 0 to High(FLayers[r]) do
      FLayers[r][i].Order := i;
  end;
  FLastCrossings := Best;
end;

{ Sort inside each rank band. scoData honours the node order key (nodes
  without a key fall back to declaration order), scoDeclaration always uses
  declaration order. Both are stable. }
procedure TScriptChart.ApplyOrderKeys;
var
  r, i, j: Integer;
  Layer: TScriptChartNodeArray;
  Key, PrevKey: Double;
  N: TScriptChartNode;
begin
  for r := 0 to High(FLayers) do
  begin
    Layer := FLayers[r];
    for i := 1 to High(Layer) do
    begin
      N := Layer[i];
      Key := SCOrderKeyOf(N, FOrdering = scoData);
      j := i - 1;
      while j >= 0 do
      begin
        PrevKey := SCOrderKeyOf(Layer[j], FOrdering = scoData);
        if PrevKey > Key then
        begin
          Layer[j + 1] := Layer[j];
          Dec(j);
        end
        else
          Break;
      end;
      Layer[j + 1] := N;
    end;
    for i := 0 to High(Layer) do
      Layer[i].Order := i;
    FLayers[r] := Layer;
  end;
end;

function TScriptChart.CrossingCount: Integer;
var
  r, i, j: Integer;
  A, B: TScriptChartEdge;
begin
  Result := 0;
  if Length(FLayers) < 2 then
    Exit;
  for r := 0 to High(FLayers) - 1 do
    for i := 0 to High(FEdges) do
    begin
      A := FEdges[i];
      if (A.Source = A.Target) or A.LayoutReversed then
        Continue;
      if (A.Source.Rank <> r) or (A.Target.Rank <> r + 1) then
        Continue;
      for j := i + 1 to High(FEdges) do
      begin
        B := FEdges[j];
        if (B.Source = B.Target) or B.LayoutReversed then
          Continue;
        if (B.Source.Rank <> r) or (B.Target.Rank <> r + 1) then
          Continue;
        { Both edges run between the same pair of layers: their segments cross
          exactly when the endpoint orders disagree. }
        if (A.Source.Order - B.Source.Order) * (A.Target.Order - B.Target.Order) < 0 then
          Inc(Result);
      end;
    end;
end;

procedure TScriptChart.AssignPositions;
var
  r, i: Integer;
  Layer: TScriptChartNodeArray;
  CrossSize, MainSize: Double;
  Total, Cur, MainCur, LayerMain: Double;
  Cx, Cy, HalfW, HalfH: Double;
  N: TScriptChartNode;
  E: TScriptChartEdge;
  Extra: array of Double;
begin
  { A label sits on the middle of its edge, so a boundary that carries a
    labelled edge needs room for the label's height on top of the plain rank
    gap. Without this the label of a short edge is painted across the node
    below it. Only boundaries that really carry a label grow. }
  SetLength(Extra, Length(FLayers));
  for i := 0 to High(FEdges) do
  begin
    E := FEdges[i];
    if (not E.Visible) or (Trim(E.LabelText) = '') then
      Continue;
    if (E.Source = nil) or (E.Target = nil) then
      Continue;
    r := Math.Min(E.Source.Rank, E.Target.Rank);
    if (r >= 0) and (r < High(FLayers)) then
      Extra[r] := Math.Max(Extra[r], FTheme.FontSize * 1.05 + 6);
  end;
  for r := 0 to High(FLayers) do
  begin
    Layer := FLayers[r];
    Total := 0;
    for i := 0 to High(Layer) do
    begin
      case FDirection of
        scdTopDown, scdBottomUp: CrossSize := Layer[i].SizeW;
      else
        CrossSize := Layer[i].SizeH;
      end;
      Total := Total + CrossSize;
      if i > 0 then
        Total := Total + FNodeGap;
    end;
    Cur := -Total * 0.5;
    for i := 0 to High(Layer) do
    begin
      case FDirection of
        scdTopDown, scdBottomUp: CrossSize := Layer[i].SizeW;
      else
        CrossSize := Layer[i].SizeH;
      end;
      Layer[i].CrossPos := Cur + CrossSize * 0.5;
      Cur := Cur + CrossSize + FNodeGap;
    end;
  end;

  MainCur := 0;
  for r := 0 to High(FLayers) do
  begin
    Layer := FLayers[r];
    LayerMain := 0;
    for i := 0 to High(Layer) do
    begin
      case FDirection of
        scdTopDown, scdBottomUp: MainSize := Layer[i].SizeH;
      else
        MainSize := Layer[i].SizeW;
      end;
      LayerMain := Math.Max(LayerMain, MainSize);
    end;
    for i := 0 to High(Layer) do
      Layer[i].MainPos := MainCur + LayerMain * 0.5;
    MainCur := MainCur + LayerMain + FRankGap;
    if (r <= High(Extra)) then
      MainCur := MainCur + Extra[r];
  end;

  for i := 0 to High(FNodes) do
  begin
    N := FNodes[i];
    case FDirection of
      scdTopDown: begin Cx := N.CrossPos; Cy := N.MainPos; end;
      scdBottomUp: begin Cx := N.CrossPos; Cy := -N.MainPos; end;
      scdLeftRight: begin Cx := N.MainPos; Cy := N.CrossPos; end;
    else
      begin Cx := -N.MainPos; Cy := N.CrossPos; end;
    end;
    HalfW := N.SizeW * 0.5;
    HalfH := N.SizeH * 0.5;
    N.Rect := ChartRect(Cx - HalfW, Cy - HalfH, Cx + HalfW, Cy + HalfH);
  end;
end;

procedure TScriptChart.BuildGroupRects;
var
  MaxDepth, D, i: Integer;
  G: TScriptChartGroup;
  R: TRectV2;
  Has: Boolean;
  N: TScriptChartNode;
  Child: TScriptChartGroup;
  j: Integer;

  procedure UnionRect(var Target: TRectV2; var HasTarget: Boolean; const Src: TRectV2);
  begin
    if ChartRectIsEmpty(Src) then
      Exit;
    if not HasTarget then
    begin
      Target := Src;
      HasTarget := True;
    end
    else
      Target := ChartRect(Math.Min(Target[0, 0], Src[0, 0]),
        Math.Min(Target[0, 1], Src[0, 1]),
        Math.Max(Target[1, 0], Src[1, 0]),
        Math.Max(Target[1, 1], Src[1, 1]));
  end;

begin
  MaxDepth := 0;
  for i := 0 to High(FGroups) do
  begin
    FGroups[i].HasRect := False;
    if FGroups[i].Depth > MaxDepth then
      MaxDepth := FGroups[i].Depth;
  end;

  { Inner groups first: an outer box must be able to include its children. }
  for D := MaxDepth downto 0 do
    for i := 0 to High(FGroups) do
    begin
      G := FGroups[i];
      if G.Depth <> D then
        Continue;
      Has := False;
      R := ChartRect(0, 0, 0, 0);
      for j := 0 to High(FNodes) do
        if (FNodes[j].Group = G) and FNodes[j].Visible then
          UnionRect(R, Has, FNodes[j].Rect);
      for j := 0 to High(FGroups) do
      begin
        Child := FGroups[j];
        if (Child.Parent = G) and Child.HasRect then
          UnionRect(R, Has, ChartRectInflate(Child.Rect, 10));
      end;
      if Has then
      begin
        R := ChartRectInflate(R, 14);
        { Extra room above the box for its title strip. }
        R[0, 1] := R[0, 1] - 20;
        G.Rect := R;
        G.HasRect := True;
      end;
    end;
end;

procedure TScriptChart.ComputeContentBounds;
var
  i, j: Integer;
  R: TRectV2;
  Has: Boolean;
  { TArrayVec2 is the named z type used by TScriptChartEdge.Points. Spelling it
    as "Array of TVec2" here would declare a second, incompatible array type
    under Delphi's name equivalence rules. }
  Pts: TArrayVec2;

  procedure Union(const X1, Y1, X2, Y2: Double);
  begin
    if not Has then
    begin
      R := ChartRect(X1, Y1, X2, Y2);
      Has := True;
    end
    else
      R := ChartRect(Math.Min(R[0, 0], X1), Math.Min(R[0, 1], Y1),
        Math.Max(R[1, 0], X2), Math.Max(R[1, 1], Y2));
  end;

begin
  Has := False;
  R := ChartRect(0, 0, 0, 0);
  for i := 0 to High(FNodes) do
    if FNodes[i].Visible then
      Union(FNodes[i].Rect[0, 0], FNodes[i].Rect[0, 1],
        FNodes[i].Rect[1, 0], FNodes[i].Rect[1, 1]);
  { Group boxes and routed edges (outside back-edge lanes) can reach past the
    nodes and must be part of the fitted content, otherwise the fit scale
    would crop them. }
  for i := 0 to High(FGroups) do
    if FGroups[i].HasRect then
      Union(FGroups[i].Rect[0, 0], FGroups[i].Rect[0, 1],
        FGroups[i].Rect[1, 0], FGroups[i].Rect[1, 1]);
  for i := 0 to High(FEdges) do
  begin
    Pts := FEdges[i].Points;
    for j := 0 to High(Pts) do
      Union(Pts[j, 0], Pts[j, 1], Pts[j, 0], Pts[j, 1]);
  end;
  if not Has then
  begin
    FContentBounds := ChartRect(0, 0, 0, 0);
    Exit;
  end;
  FContentBounds := ChartRectInflate(R, FContentMargin);
end;

{ Face selection: follow the flow axis unless the cross delta is clearly
  larger. For top-down flows that means entering from above/below; for
  left-to-right flows it means entering from the left/right side. }
function SCPreferVerticalFace(const Dir: TScriptChartDirection;
  const DX, DY: Double): Boolean;
begin
  case Dir of
    scdTopDown, scdBottomUp: Result := Abs(DY) >= Abs(DX) * 0.6;
  else
    Result := Abs(DX) < Abs(DY) * 0.6;
  end;
end;

procedure TScriptChart.RouteOneEdge(const E: TScriptChartEdge; const EdgeIndex: Integer);
var
  SC, TC, P1, P2, C1, C2: TVec2;
  DX, DY, Dist, L, Total: Double;
  Mid, Lane, GapSrc, GapDst: Double;
  SrcShift, DstShift, SrcRight, DstRight: Double;
  Steps: Integer;
  PreferVertical, IsBack: Boolean;
  Pts: TArrayVec2;
  i, n, BackCount: Integer;
  NodeR: TRectV2;
begin
  SetLength(E.Points, 0);
  E.BackRouted := False;
  if (E.Source = nil) or (E.Target = nil) then
    Exit;

  if E.Source = E.Target then
  begin
    { Self loop: a small arc above the node, arrow returning into the top. }
    SC := ChartRectCentrePoint(E.Source.Rect);
    P1 := ChartVec(SC[0] - E.Source.SizeW * 0.18, E.Source.Rect[0, 1]);
    P2 := ChartVec(SC[0] + E.Source.SizeW * 0.18, E.Source.Rect[0, 1]);
    C1 := ChartVec(P1[0], P1[1] - 34);
    C2 := ChartVec(P2[0], P2[1] - 34);
    E.Points := SCSampleCubic(P1, C1, C2, P2, 14);
    E.LabelPoint := SCPointAtLength(E.Points, SCPolylineLength(E.Points) * 0.5);
    if Length(E.Points) >= 2 then
    begin
      n := High(E.Points);
      E.EndDir := ChartVec(E.Points[n, 0] - E.Points[n - 1, 0],
        E.Points[n, 1] - E.Points[n - 1, 1]);
      E.EndDir := Vec2Normalize(E.EndDir);
      E.StartDir := ChartVec(-E.EndDir[0], -E.EndDir[1]);
    end;
    Exit;
  end;

  SC := ChartRectCentrePoint(E.Source.Rect);
  TC := ChartRectCentrePoint(E.Target.Rect);
  DX := TC[0] - SC[0];
  DY := TC[1] - SC[1];
  Dist := Sqrt(DX * DX + DY * DY);
  PreferVertical := SCPreferVerticalFace(FDirection, DX, DY);

  { A back edge would otherwise cut straight through the layers it jumps over.
    Send it along an outside lane instead: to the right for vertical flows,
    below for horizontal ones. Each back edge gets its own lane so two loops
    never share one line. }
  IsBack := (E.LayoutReversed or (E.Source.Rank > E.Target.Rank));
  if (FRoute <> serStraight) and IsBack then
  begin
    BackCount := 0;
    for i := 0 to EdgeIndex - 1 do
      if (FEdges[i].Source <> FEdges[i].Target) and
        (FEdges[i].Source.Rank > FEdges[i].Target.Rank) then
        Inc(BackCount);
    E.BackRouted := True;
    if FDirection in [scdTopDown, scdBottomUp] then
    begin
      { Vertical flow: the outside lane sits to the right of the whole graph.
        Leaving (or entering) through a right face at the node centre would
        run the horizontal leg across every sibling standing between the node
        and the lane - that leg then disappears behind their fills. Instead
        the edge drops into the empty gap below the source band, crosses to
        the lane there, climbs the lane, and enters the target from the gap
        below the target band. Every leg of that route is in node free space. }
      Lane := 0;
      for i := 0 to High(FNodes) do
        Lane := Math.Max(Lane, FNodes[i].Rect[1, 0]);
      Lane := Lane + 34 + BackCount * 18;
      GapSrc := E.Source.Rect[1, 1] + FRankGap * 0.5;
      GapDst := E.Target.Rect[1, 1] + FRankGap * 0.5;
      E.SrcFace := sefBottom;
      E.DstFace := sefBottom;
      { Offset the departure and entry sideways: a straight chain also uses
        the bottom face at its centre, and two connectors sharing one point
        would be painted as a single line with arrow heads at both ends.
        Clamp so a minimal width node keeps the point on its flat segment. }
      SrcShift := Min(18, E.Source.SizeW * 0.25);
      DstShift := Min(18, E.Target.SizeW * 0.25);
      SetLength(Pts, 6);
      Pts[0] := ChartVec(SC[0] + SrcShift, E.Source.Rect[1, 1]);
      Pts[1] := ChartVec(Pts[0, 0], GapSrc);
      Pts[2] := ChartVec(Lane, GapSrc);
      Pts[3] := ChartVec(Lane, GapDst);
      Pts[4] := ChartVec(TC[0] + DstShift, GapDst);
      Pts[5] := ChartVec(Pts[4, 0], E.Target.Rect[1, 1]);
    end
    else
    begin
      { Horizontal flow, mirrored rule: the outside lane runs under the whole
        graph, and the vertical legs live in the empty strips between rank
        columns. Exiting through the bottom face at the node centre would
        drop straight through any sibling stacked below the source, which is
        exactly what a wide user flow tends to have. }
      Lane := 0;
      for i := 0 to High(FNodes) do
        Lane := Math.Max(Lane, FNodes[i].Rect[1, 1]);
      Lane := Lane + 34 + BackCount * 18;
      SrcRight := E.Source.Rect[1, 0];
      DstRight := E.Target.Rect[1, 0];
      for i := 0 to High(FNodes) do
      begin
        if FNodes[i].Rank = E.Source.Rank then
          SrcRight := Math.Max(SrcRight, FNodes[i].Rect[1, 0]);
        if FNodes[i].Rank = E.Target.Rank then
          DstRight := Math.Max(DstRight, FNodes[i].Rect[1, 0]);
      end;
      GapSrc := SrcRight + FRankGap * 0.5;
      GapDst := DstRight + FRankGap * 0.5;
      E.SrcFace := sefRight;
      E.DstFace := sefRight;
      SetLength(Pts, 6);
      Pts[0] := ChartVec(E.Source.Rect[1, 0], SC[1]);
      Pts[1] := ChartVec(GapSrc, SC[1]);
      Pts[2] := ChartVec(GapSrc, Lane);
      Pts[3] := ChartVec(GapDst, Lane);
      Pts[4] := ChartVec(GapDst, TC[1]);
      Pts[5] := ChartVec(E.Target.Rect[1, 0], TC[1]);
    end;
    SetLength(E.Points, Length(Pts));
    for i := 0 to High(Pts) do
      E.Points[i] := Pts[i];
    { Half the arc length lands inside the graph for these detours, where the
      chip would cover a node or a group frame. Put the label on the outside
      lane leg instead: points 2 and 3 are always the two lane corners. }
    E.LabelPoint := ChartVec((Pts[2, 0] + Pts[3, 0]) * 0.5, (Pts[2, 1] + Pts[3, 1]) * 0.5);
    n := High(E.Points);
    E.StartDir := Vec2Normalize(ChartVec(E.Points[1, 0] - E.Points[0, 0],
      E.Points[1, 1] - E.Points[0, 1]));
    E.EndDir := Vec2Normalize(ChartVec(E.Points[n, 0] - E.Points[n - 1, 0],
      E.Points[n, 1] - E.Points[n - 1, 1]));
    Exit;
  end;

  if FRoute = serStraight then
  begin
    P1 := SCPointOnRect(E.Source.Rect, TC);
    P2 := SCPointOnRect(E.Target.Rect, SC);
    SetLength(E.Points, 2);
    E.Points[0] := P1;
    E.Points[1] := P2;
  end
  else
  begin
    if PreferVertical then
    begin
      if DY >= 0 then
      begin
        E.SrcFace := sefBottom;
        E.DstFace := sefTop;
      end
      else
      begin
        E.SrcFace := sefTop;
        E.DstFace := sefBottom;
      end;
    end
    else
    begin
      if DX >= 0 then
      begin
        E.SrcFace := sefRight;
        E.DstFace := sefLeft;
      end
      else
      begin
        E.SrcFace := sefLeft;
        E.DstFace := sefRight;
      end;
    end;

    P1 := SCFacePoint(E.Source.Rect, E.SrcFace, E.SrcSlot);
    P2 := SCFacePoint(E.Target.Rect, E.DstFace, E.DstSlot);

    if FRoute = serElbow then
    begin
      { Three-segment orthogonal route along the main axis, or a single
        corner when the faces are perpendicular. }
      if ((E.SrcFace = sefTop) or (E.SrcFace = sefBottom)) and
        ((E.DstFace = sefTop) or (E.DstFace = sefBottom)) then
      begin
        Mid := (P1[1] + P2[1]) * 0.5;
        SetLength(Pts, 4);
        Pts[0] := P1;
        Pts[1] := ChartVec(P1[0], Mid);
        Pts[2] := ChartVec(P2[0], Mid);
        Pts[3] := P2;
      end
      else if ((E.SrcFace = sefLeft) or (E.SrcFace = sefRight)) and
        ((E.DstFace = sefLeft) or (E.DstFace = sefRight)) then
      begin
        Mid := (P1[0] + P2[0]) * 0.5;
        SetLength(Pts, 4);
        Pts[0] := P1;
        Pts[1] := ChartVec(Mid, P1[1]);
        Pts[2] := ChartVec(Mid, P2[1]);
        Pts[3] := P2;
      end
      else if (E.SrcFace = sefTop) or (E.SrcFace = sefBottom) then
      begin
        SetLength(Pts, 3);
        Pts[0] := P1;
        Pts[1] := ChartVec(P1[0], P2[1]);
        Pts[2] := P2;
      end
      else
      begin
        SetLength(Pts, 3);
        Pts[0] := P1;
        Pts[1] := ChartVec(P2[0], P1[1]);
        Pts[2] := P2;
      end;
      { Drop duplicate points produced by aligned nodes. }
      SetLength(E.Points, 0);
      for i := 0 to High(Pts) do
      begin
        n := Length(E.Points);
        if (n > 0) and (Abs(E.Points[n - 1, 0] - Pts[i, 0]) < 0.01) and
          (Abs(E.Points[n - 1, 1] - Pts[i, 1]) < 0.01) then
          Continue;
        SetLength(E.Points, n + 1);
        E.Points[n] := Pts[i];
      end;
      if Length(E.Points) = 1 then
      begin
        SetLength(E.Points, 2);
        E.Points[1] := P2;
      end;
    end
    else
    begin
      { Cubic bezier leaving along the source face normal and entering along
        the reverse of the target normal. }
      L := Math.Max(14, Math.Min(80, Dist * 0.4));
      C1 := Vec2Add(P1, Vec2Mul(SCFaceNormal(E.SrcFace), L));
      C2 := Vec2Add(P2, Vec2Mul(SCFaceNormal(E.DstFace), L));
      Steps := EnsureRange(Round(Dist / 9), 8, 40);
      E.Points := SCSampleCubic(P1, C1, C2, P2, Steps);
    end;
  end;

  if Length(E.Points) < 2 then
    Exit;
  Total := SCPolylineLength(E.Points);
  E.LabelPoint := SCPointAtLength(E.Points, Total * 0.5);
  RefineLabelPoint(E);
  n := High(E.Points);
  E.EndDir := ChartVec(E.Points[n, 0] - E.Points[n - 1, 0], E.Points[n, 1] - E.Points[n - 1, 1]);
  E.EndDir := Vec2Normalize(E.EndDir);
  E.StartDir := ChartVec(E.Points[1, 0] - E.Points[0, 0], E.Points[1, 1] - E.Points[0, 1]);
  E.StartDir := Vec2Normalize(E.StartDir);
end;

{ Distance from a point to a rect, zero inside. Used to tell how much room a
  label has at a candidate spot on its edge. }
function SCRectClearance(const P: TVec2; const R: TRectV2): Double;
var
  DX, DY: Double;
begin
  if P[0] < R[0, 0] then
    DX := R[0, 0] - P[0]
  else if P[0] > R[1, 0] then
    DX := P[0] - R[1, 0]
  else
    DX := 0;
  if P[1] < R[0, 1] then
    DY := R[0, 1] - P[1]
  else if P[1] > R[1, 1] then
    DY := P[1] - R[1, 1]
  else
    DY := 0;
  Result := Hypot(DX, DY);
end;

procedure TScriptChart.RefineLabelPoint(const E: TScriptChartEdge);
const
  Steps = 24;
var
  k, i: Integer;
  T, Need, Clear, Score, Best, TBest, ClearBest, ClearSide: Double;
  P, BestP, P0, P1, Dir, Nrm, Side1, Side2: TVec2;
  N: TScriptChartNode;

  function MinClearance(const At: TVec2): Double;
  var
    j: Integer;
    Node: TScriptChartNode;
    Other: TScriptChartEdge;
    D: Double;
  begin
    Result := 1.0E30;
    for j := 0 to High(FNodes) do
    begin
      Node := FNodes[j];
      if (Node = E.Source) or (Node = E.Target) then
        Continue;
      Result := Math.Min(Result, SCRectClearance(At, Node.Rect));
    end;
    { Labels already placed by earlier edges matter too: two edges between the
      same pair of ranks put their midpoints on the same spot, and two labels
      printed on top of each other are unreadable even when no node is involved. }
    for j := 0 to High(FEdges) do
    begin
      Other := FEdges[j];
      if (Other = E) or (Trim(Other.LabelText) = '') then
        Continue;
      D := Hypot(At[0] - Other.LabelPoint[0], At[1] - Other.LabelPoint[1]);
      Result := Math.Min(Result, D - Need);
    end;
  end;

begin
  if Trim(E.LabelText) = '' then
    Exit;
  { A rank-skipping edge runs across the layer between its endpoints, so its
    midpoint can sit inside a node the edge only passes over. Sample the path,
    keep every point that clears the label's half height, and among those prefer
    the one closest to the middle. When none clears, take the roomiest point. }
  Need := FTheme.FontSize * 0.55 + 4;
  Best := -1.0E30;
  BestP := E.LabelPoint;
  TBest := 0;
  ClearBest := MinClearance(BestP);
  for k := 0 to Steps do
  begin
    T := (k / Steps) * SCPolylineLength(E.Points);
    P := SCPointAtLength(E.Points, T);
    Clear := MinClearance(P);
    Score := Math.Min(Clear, Need) * 10 - Abs(k / Steps - 0.5);
    if Score > Best then
    begin
      Best := Score;
      BestP := P;
      TBest := T;
      ClearBest := Clear;
    end;
  end;

  { Still overlapping: an edge that passes straight through the middle of a
    column has no free point *on* the path, so step off it sideways. The
    candidate that clears more is taken; a label that ends up beside the edge
    reads better than one printed on top of a node. }
  if ClearBest < Need then
  begin
    P0 := SCPointAtLength(E.Points, Math.Max(0, TBest - 2));
    P1 := SCPointAtLength(E.Points,
      Math.Min(SCPolylineLength(E.Points), TBest + 2));
    Dir := ChartVec(P1[0] - P0[0], P1[1] - P0[1]);
    if Abs(Dir[0]) + Abs(Dir[1]) < 1.0E-9 then
      Dir := ChartVec(1, 0);
    Nrm := ChartVec(-Dir[1], Dir[0]);
    ClearSide := Hypot(Nrm[0], Nrm[1]);
    if ClearSide < 1.0E-9 then
      Nrm := ChartVec(1, 0)
    else
      Nrm := ChartVec(Nrm[0] / ClearSide, Nrm[1] / ClearSide);
    ClearSide := Need - ClearBest + FTheme.FontSize * 1.1;
    Side1 := ChartVec(BestP[0] + Nrm[0] * ClearSide, BestP[1] + Nrm[1] * ClearSide);
    Side2 := ChartVec(BestP[0] - Nrm[0] * ClearSide, BestP[1] - Nrm[1] * ClearSide);
    if MinClearance(Side1) >= MinClearance(Side2) then
      BestP := Side1
    else
      BestP := Side2;
  end;

  E.LabelPoint := BestP;
end;

procedure TScriptChart.RouteEdges;
var
  i, j, Face: Integer;
  E: TScriptChartEdge;
  N: TScriptChartNode;
  Total: Integer;
  Idx: Integer;
  Offset: Double;
begin
  for i := 0 to High(FEdges) do
  begin
    FEdges[i].SrcSlot := 0;
    FEdges[i].DstSlot := 0;
  end;
  for i := 0 to High(FEdges) do
    RouteOneEdge(FEdges[i], i);

  if FRoute = serStraight then
    Exit;

  { Distribute edges that share a face. Both roles (source and target) are
    counted together so a node with three connectors on its bottom face fans
    them out symmetrically. Self loops have their own geometry and must not
    consume a slot. }
  for i := 0 to High(FNodes) do
  begin
    N := FNodes[i];
    for Face := Ord(Low(TSCEdgeFace)) to Ord(High(TSCEdgeFace)) do
    begin
      { Sources and targets are fanned independently: an incoming and an
        outgoing edge that share a face should not shift each other sideways
        when the node sits on a straight chain. }
      Total := 0;
      for j := 0 to High(FEdges) do
      begin
        E := FEdges[j];
        if (E.Source = E.Target) or E.BackRouted then
          Continue;
        if (E.Source = N) and (Ord(E.SrcFace) = Face) then
          Inc(Total);
      end;
      if Total > 0 then
      begin
        Idx := 0;
        for j := 0 to High(FEdges) do
        begin
          E := FEdges[j];
          if (E.Source = E.Target) or E.BackRouted then
            Continue;
          if (E.Source = N) and (Ord(E.SrcFace) = Face) then
          begin
            Offset := (Idx - (Total - 1) * 0.5) * 13;
            E.SrcSlot := Offset;
            Inc(Idx);
          end;
        end;
      end;

      Total := 0;
      for j := 0 to High(FEdges) do
      begin
        E := FEdges[j];
        if (E.Source = E.Target) or E.BackRouted then
          Continue;
        if (E.Target = N) and (Ord(E.DstFace) = Face) then
          Inc(Total);
      end;
      if Total > 0 then
      begin
        Idx := 0;
        for j := 0 to High(FEdges) do
        begin
          E := FEdges[j];
          if (E.Source = E.Target) or E.BackRouted then
            Continue;
          if (E.Target = N) and (Ord(E.DstFace) = Face) then
          begin
            Offset := (Idx - (Total - 1) * 0.5) * 13;
            E.DstSlot := Offset;
            Inc(Idx);
          end;
        end;
      end;
    end;
  end;

  { Re-route with the final slots. }
  for i := 0 to High(FEdges) do
    RouteOneEdge(FEdges[i], i);
end;

procedure TScriptChart.DoLayout(const Canvas: TChartCanvas);
var
  i: Integer;
begin
  if Length(FNodes) = 0 then
  begin
    SetError(0, 'nothing to lay out: the script and the data table produced no nodes');
    Exit;
  end;
  for i := 0 to High(FNodes) do
    MeasureNode(Canvas, FNodes[i]);
  BuildRanks;
  BuildLayers;
  OrderLayers;
  AssignPositions;
  BuildGroupRects;
  RouteEdges;
  ComputeContentBounds;
  if ChartRectIsEmpty(FContentBounds) then
    SetError(0, 'layout produced an empty content rectangle');
end;

{ ---------------------------------------------------------------------------- }
