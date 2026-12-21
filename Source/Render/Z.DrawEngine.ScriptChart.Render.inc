{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Render                                         * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Painting: effective colours, transforms, shapes, arrows, labels, notes and * }
{ * the Render entry point.                                                 * }
{ ************************************************************************** }
{ Rendering helpers                                                            }
{ ---------------------------------------------------------------------------- }

function TScriptChart.GroupColorOf(const G: TScriptChartGroup): TDEColor;
begin
  if G = nil then
    Result := FTheme.NodeStroke
  else
    Result := FTheme.Color(G.ColorIndex);
end;

function TScriptChart.EffectiveFill(const N: TScriptChartNode): TDEColor;
begin
  if N.FillExplicit then
    Exit(N.FillColor);
  if N.Group <> nil then
    Exit(ChartColorMix(FTheme.NodeFill, GroupColorOf(N.Group), 0.14));
  Result := FTheme.NodeFill;
end;

function TScriptChart.EffectiveStroke(const N: TScriptChartNode): TDEColor;
begin
  if N.StrokeExplicit then
    Exit(N.StrokeColor);
  if N.Group <> nil then
    Exit(ChartColorMix(FTheme.NodeStroke, GroupColorOf(N.Group), 0.45));
  Result := FTheme.NodeStroke;
end;

function TScriptChart.EffectiveText(const N: TScriptChartNode): TDEColor;
begin
  if N.TextExplicit then
    Exit(N.TextColor);
  Result := FTheme.NodeText;
end;

function TScriptChart.EffectiveEdgeColor(const E: TScriptChartEdge): TDEColor;
begin
  if E.ColorExplicit then
    Exit(E.Color);
  Result := FTheme.EdgeColor;
end;

function TScriptChart.MapPoint(const P: TVec2): TVec2;
begin
  Result[0] := FDesignToModeOrigin[0] + P[0] * FDesignToModeScale;
  Result[1] := FDesignToModeOrigin[1] + P[1] * FDesignToModeScale;
end;

function TScriptChart.MapRect(const R: TRectV2): TRectV2;
var
  A, B: TVec2;
begin
  A := MapPoint(ChartVec(R[0, 0], R[0, 1]));
  B := MapPoint(ChartVec(R[1, 0], R[1, 1]));
  Result := ChartRect(Math.Min(A[0], B[0]), Math.Min(A[1], B[1]),
    Math.Max(A[0], B[0]), Math.Max(A[1], B[1]));
end;

function TScriptChart.DesignToMode(const P: TVec2): TVec2;
begin
  Result := MapPoint(P);
end;

procedure TScriptChart.DrawArrowHead(const Canvas: TChartCanvas; const Tip: TVec2;
  const Dir: TVec2; const K: Double; const AColor: TDEColor);
var
  Len, HW: Double;
  Base: TVec2;
  Perp: TVec2;
  Pts: TArrayVec2;
begin
  Len := 10 * K;
  HW := 5.2 * K;
  Perp := ChartVec(-Dir[1], Dir[0]);
  Base[0] := Tip[0] - Dir[0] * Len;
  Base[1] := Tip[1] - Dir[1] * Len;
  SetLength(Pts, 3);
  Pts[0] := Tip;
  Pts[1][0] := Base[0] + Perp[0] * HW;
  Pts[1][1] := Base[1] + Perp[1] * HW;
  Pts[2][0] := Base[0] - Perp[0] * HW;
  Pts[2][1] := Base[1] - Perp[1] * HW;
  Canvas.FillPolygon(Pts, AColor);
  SetLength(Pts, 0);
end;

procedure TScriptChart.StrokeDashed(const Canvas: TChartCanvas; const Pts: TArrayVec2;
  const Color: TDEColor; const Width, Dash, Gap: Double);
var
  i: Integer;
  T, Seg, Step: Double;
  A, B: TVec2;
  UnitDir: TVec2;
  Phase: Double;
  OnDash: Boolean;
begin
  if (Dash <= 0) or (Gap < 0) then
    Exit;

  { Walk the whole polyline with one continuous phase so a dash that starts on
    one segment continues correctly on the next; restarting per segment would
    create a visible seam on curved routes. }
  Phase := 0;
  OnDash := True;
  for i := 0 to Length(Pts) - 2 do
  begin
    Seg := Sqrt(Sqr(Pts[i + 1, 0] - Pts[i, 0]) + Sqr(Pts[i + 1, 1] - Pts[i, 1]));
    if Seg <= ChartEpsilon then
      Continue;
    UnitDir[0] := (Pts[i + 1, 0] - Pts[i, 0]) / Seg;
    UnitDir[1] := (Pts[i + 1, 1] - Pts[i, 1]) / Seg;
    T := 0;
    while T < Seg - ChartEpsilon do
    begin
      if OnDash then
        Step := Dash - Phase
      else
        Step := Gap - Phase;
      if Step <= ChartEpsilon then
      begin
        { Phase finished exactly at a boundary: switch mode. }
        OnDash := not OnDash;
        Phase := 0;
        Continue;
      end;
      if Step > Seg - T then
        Step := Seg - T;
      if OnDash then
      begin
        A[0] := Pts[i, 0] + UnitDir[0] * T;
        A[1] := Pts[i, 1] + UnitDir[1] * T;
        B[0] := Pts[i, 0] + UnitDir[0] * (T + Step);
        B[1] := Pts[i, 1] + UnitDir[1] * (T + Step);
        Canvas.Line(A, B, Color, Width);
      end;
      T := T + Step;
      Phase := Phase + Step;
      if Phase >= (Dash - ChartEpsilon) then
        if OnDash then
        begin
          OnDash := False;
          Phase := 0;
        end
        else
        begin
          OnDash := True;
          Phase := 0;
        end;
    end;
  end;
end;

procedure TScriptChart.PaintGroupBoxes(const Canvas: TChartCanvas; const K: Double);
var
  i: Integer;
  G: TScriptChartGroup;
  C: TDEColor;
  R: TRectV2;
  Pts: TArrayVec2;
  Radius: Double;
begin
  if not FDrawGroupBoxes then
    Exit;
  for i := 0 to High(FGroups) do
  begin
    G := FGroups[i];
    if not G.HasRect then
      Continue;
    C := GroupColorOf(G);
    R := MapRect(G.Rect);
    Radius := Math.Min(10 * K, Math.Min(ChartRectWidth(R), ChartRectHeight(R)) * 0.25);
    Pts := SCRoundRectPoints(R, Radius, 6);
    Canvas.FillPolygon(Pts, ChartColorAlpha(C, FTheme.GroupFillAlpha));
    Canvas.Polyline(Pts, ChartColorAlpha(C, 0.85), FTheme.GroupStrokeWidth * K, True);
    SetLength(Pts, 0);
  end;
end;

procedure TScriptChart.PaintGroupTitles(const Canvas: TChartCanvas; const K: Double);
var
  i: Integer;
  G: TScriptChartGroup;
  R: TRectV2;
  Size: Double;
begin
  if not FDrawGroupBoxes then
    Exit;
  Size := Math.Max(6.5, FTheme.FontSize * 0.88 * K);
  for i := 0 to High(FGroups) do
  begin
    G := FGroups[i];
    if not G.HasRect then
      Continue;
    R := MapRect(G.Rect);
    R[0, 0] := R[0, 0] + 9 * K;
    R[0, 1] := R[0, 1] + 4 * K;
    R[1, 1] := R[0, 1] + 18 * K;
    Canvas.Text(R, G.DisplayTitle, Size, GroupColorOf(G), False);
  end;
end;

procedure TScriptChart.DrawEdges(const Canvas: TChartCanvas; const K: Double);
var
  i, j: Integer;
  E: TScriptChartEdge;
  C, EC: TDEColor;
  W, Dash, Gap: Double;
  Pts: TArrayVec2;
  AEnd, AStart: TVec2;
begin
  for i := 0 to High(FEdges) do
  begin
    E := FEdges[i];
    if not E.Visible then
      Continue;
    if Length(E.Points) < 2 then
      Continue;
    EC := EffectiveEdgeColor(E);
    W := FTheme.EdgeWidth * K;
    if E.Style = sesThick then
      W := W * 2.2;

    SetLength(Pts, Length(E.Points));
    for j := 0 to High(E.Points) do
      Pts[j] := MapPoint(E.Points[j]);

    if E.Style = sesDotted then
    begin
      Dash := 7 * K;
      Gap := 4 * K;
      StrokeDashed(Canvas, Pts, EC, W, Dash, Gap);
    end
    else
      Canvas.Polyline(Pts, EC, W, False);

    if E.HasArrow then
    begin
      AEnd := MapPoint(ChartVec(E.Points[High(E.Points), 0], E.Points[High(E.Points), 1]));
      if E.Bidirectional then
      begin
        AStart := MapPoint(E.Points[0]);
        DrawArrowHead(Canvas, AStart, ChartVec(-E.StartDir[0], -E.StartDir[1]), K, EC);
      end;
      DrawArrowHead(Canvas, AEnd, E.EndDir, K, EC);
    end;
    SetLength(Pts, 0);
  end;
end;

procedure TScriptChart.DrawNodeShape(const Canvas: TChartCanvas; const N: TScriptChartNode;
  const K: Double);
var
  R: TRectV2;
  Pts: TArrayVec2;
  Fill, Stroke: TDEColor;
  W, Radius, Skew, Inset: Double;
  Cx, Cy, Rx, Ry: Double;
  TopY, BotY, A: Double;
  i, Seg: Integer;
begin
  R := MapRect(N.Rect);
  if ChartRectIsEmpty(R) then
    Exit;
  Fill := EffectiveFill(N);
  Stroke := EffectiveStroke(N);
  W := FTheme.NodeStrokeWidth * K;

  case N.Shape of
    snsRect:
      begin
        Canvas.FillRectangle(R, Fill);
        Canvas.Rectangle(R, Stroke, W);
      end;
    snsRound, snsStadium:
      begin
        if N.Shape = snsStadium then
          Radius := Math.Min(ChartRectWidth(R), ChartRectHeight(R)) * 0.5
        else
          Radius := Math.Min(FTheme.CornerRadius * K,
            Math.Min(ChartRectWidth(R), ChartRectHeight(R)) * 0.5);
        Pts := SCRoundRectPoints(R, Radius, 7);
        Canvas.FillPolygon(Pts, Fill);
        Canvas.Polyline(Pts, Stroke, W, True);
        SetLength(Pts, 0);
      end;
    snsCircle:
      begin
        Cx := (R[0, 0] + R[1, 0]) * 0.5;
        Cy := (R[0, 1] + R[1, 1]) * 0.5;
        Rx := ChartRectWidth(R) * 0.5;
        Ry := ChartRectHeight(R) * 0.5;
        Canvas.Circle(ChartVec(Cx, Cy), Rx, Ry, Fill, 0, True, 40);
        Canvas.Circle(ChartVec(Cx, Cy), Rx, Ry, Stroke, W, False, 40);
      end;
    snsDiamond:
      begin
        SetLength(Pts, 4);
        Pts[0] := ChartVec((R[0, 0] + R[1, 0]) * 0.5, R[0, 1]);
        Pts[1] := ChartVec(R[1, 0], (R[0, 1] + R[1, 1]) * 0.5);
        Pts[2] := ChartVec((R[0, 0] + R[1, 0]) * 0.5, R[1, 1]);
        Pts[3] := ChartVec(R[0, 0], (R[0, 1] + R[1, 1]) * 0.5);
        Canvas.FillPolygon(Pts, Fill);
        Canvas.Polyline(Pts, Stroke, W, True);
        SetLength(Pts, 0);
      end;
    snsHexagon:
      begin
        Inset := Math.Min(ChartRectWidth(R) * 0.12, ChartRectHeight(R) * 0.6);
        SetLength(Pts, 6);
        Pts[0] := ChartVec(R[0, 0] + Inset, R[0, 1]);
        Pts[1] := ChartVec(R[1, 0] - Inset, R[0, 1]);
        Pts[2] := ChartVec(R[1, 0], (R[0, 1] + R[1, 1]) * 0.5);
        Pts[3] := ChartVec(R[1, 0] - Inset, R[1, 1]);
        Pts[4] := ChartVec(R[0, 0] + Inset, R[1, 1]);
        Pts[5] := ChartVec(R[0, 0], (R[0, 1] + R[1, 1]) * 0.5);
        Canvas.FillPolygon(Pts, Fill);
        Canvas.Polyline(Pts, Stroke, W, True);
        SetLength(Pts, 0);
      end;
    snsParallelogram:
      begin
        Skew := Math.Min(ChartRectWidth(R) * 0.18, 14 * K);
        SetLength(Pts, 4);
        Pts[0] := ChartVec(R[0, 0] + Skew, R[0, 1]);
        Pts[1] := ChartVec(R[1, 0], R[0, 1]);
        Pts[2] := ChartVec(R[1, 0] - Skew, R[1, 1]);
        Pts[3] := ChartVec(R[0, 0], R[1, 1]);
        Canvas.FillPolygon(Pts, Fill);
        Canvas.Polyline(Pts, Stroke, W, True);
        SetLength(Pts, 0);
      end;
    snsSubroutine:
      begin
        Canvas.FillRectangle(R, Fill);
        Canvas.Rectangle(R, Stroke, W);
        { Rails sit inside the text padding so a wide label never crosses
          them; the clamp keeps them off the vertical edges on tiny nodes. }
        Inset := Math.Min(ChartRectWidth(R) * 0.12, 12 * K);
        Canvas.Line(ChartVec(R[0, 0] + Inset, R[0, 1]),
          ChartVec(R[0, 0] + Inset, R[1, 1]), Stroke, W);
        Canvas.Line(ChartVec(R[1, 0] - Inset, R[0, 1]),
          ChartVec(R[1, 0] - Inset, R[1, 1]), Stroke, W);
      end;
    snsCylinder:
      begin
        { Body plus two elliptical caps. The outline is built as one closed
          polygon (upper cap arc, right wall, lower cap arc, left wall) so the
          fill matches the stroke exactly; the top cap gets its own ellipse to
          read as a lid. }
        Cx := (R[0, 0] + R[1, 0]) * 0.5;
        Rx := ChartRectWidth(R) * 0.5;
        { The cap rule is proportional to the box (min of a height and a width
          fraction), so it is evaluated on the already mapped rectangle: no
          second K factor, or the lid would grow with the fit scale. }
        Ry := ScriptChartCylinderCap(ChartRectHeight(R), ChartRectWidth(R));
        TopY := R[0, 1] + Ry;
        BotY := R[1, 1] - Ry;
        Seg := 20;
        SetLength(Pts, 2 * Seg + 2);
        { Upper half of the top cap, left to right. }
        for i := 0 to Seg do
        begin
          A := Pi + Pi * i / Seg;
          Pts[i] := ChartVec(Cx + Cos(A) * Rx, TopY + Sin(A) * Ry);
        end;
        { Lower half of the bottom cap, right to left. }
        for i := 0 to Seg do
        begin
          A := Pi * i / Seg;
          Pts[Seg + 1 + i] := ChartVec(Cx + Cos(A) * Rx, BotY + Sin(A) * Ry);
        end;
        Canvas.FillPolygon(Pts, Fill);
        Canvas.Polyline(Pts, Stroke, W, True);
        SetLength(Pts, 0);
        { The lid: a full ellipse at the top cap centre. }
        Canvas.Circle(ChartVec(Cx, TopY), Rx, Ry, Stroke, W, False, 40);
      end;
  end;
end;

procedure TScriptChart.DrawNodes(const Canvas: TChartCanvas; const K: Double);
var
  i: Integer;
  N: TScriptChartNode;
  R, LR, NR: TRectV2;
  Size, NoteSize, TextH, NoteH, Gap, Top: Double;
begin
  Size := Math.Max(6.5, FTheme.FontSize * K);
  NoteSize := Math.Max(5.0, FTheme.FontSize * SCNoteFontScale * K);
  for i := 0 to High(FNodes) do
  begin
    N := FNodes[i];
    if not N.Visible then
      Continue;
    DrawNodeShape(Canvas, N, K);
    R := MapRect(N.Rect);
    if N.NoteH <= 0 then
    begin
      Canvas.Text(R, N.TextBlock, Size, EffectiveText(N), True);
      Continue;
    end;

    { With a note the box is split in two bands: label on top, note below,
      both centered. NoteRect stays in design units so a UI can attach a
      tooltip or a side panel entry to it. }
    TextH := N.TextH;
    NoteH := N.NoteH;
    Gap := FTheme.FontSize * SCNoteGapScale;
    Top := (N.Rect[0, 1] + N.Rect[1, 1] - (TextH + Gap + NoteH)) * 0.5;
    LR := ChartRect(N.Rect[0, 0], Top, N.Rect[1, 0], Top + TextH);
    N.NoteRect := ChartRect(N.Rect[0, 0], Top + TextH + Gap, N.Rect[1, 0],
      Top + TextH + Gap + NoteH);
    NR := MapRect(N.NoteRect);
    Canvas.Text(MapRect(LR), N.TextBlock, Size, EffectiveText(N), True);
    Canvas.Text(NR, SCJoinLines(N.NoteLines), NoteSize, FTheme.NoteText, True);
  end;
end;

procedure TScriptChart.DrawEdgeLabels(const Canvas: TChartCanvas; const K: Double);
var
  i: Integer;
  E: TScriptChartEdge;
  P: TVec2;
  Size, Pad: Double;
  S: TVec2;
  R: TRectV2;
begin
  Size := Math.Max(6.5, FTheme.FontSize * 0.82 * K);
  Pad := 3 * K;
  for i := 0 to High(FEdges) do
  begin
    E := FEdges[i];
    if (not E.Visible) or (Trim(E.LabelText) = '') then
      Continue;
    P := MapPoint(E.LabelPoint);
    S := Canvas.TextSize(E.LabelText, Size);
    { Canvas.TextSize answers in screen pixels; in scene mode the mode units
      are smaller by the camera scale. }
    if (Canvas.Mode = ccmScene) and (Canvas.Engine.Scale > ChartEpsilon) then
    begin
      S[0] := S[0] / Canvas.Engine.Scale;
      S[1] := S[1] / Canvas.Engine.Scale;
    end;
    R := ChartRect(P[0] - S[0] * 0.5 - Pad, P[1] - S[1] * 0.5 - Pad,
      P[0] + S[0] * 0.5 + Pad, P[1] + S[1] * 0.5 + Pad);
    if FTheme.EdgeLabelBackground[3] > 0 then
      Canvas.FillRectangle(R, FTheme.EdgeLabelBackground);
    Canvas.Text(R, E.LabelText, Size, FTheme.EdgeLabelColor, True);
  end;
end;

function TScriptChart.ModeTextSize(const Canvas: TChartCanvas;
  const Text: SystemString; const Size: Double): TVec2;
begin
  { In scene mode the glyphs are painted at Size * Engine.Scale pixels, so
    measuring at Size alone would under-report the block and clip the text.
    Measure at the painted pixel size, then convert back to mode units. }
  if (Canvas.Mode = ccmScene) and (Canvas.Engine.Scale > ChartEpsilon) then
  begin
    Result := Canvas.TextSize(Text, Size * Canvas.Engine.Scale);
    Result[0] := Result[0] / Canvas.Engine.Scale;
    Result[1] := Result[1] / Canvas.Engine.Scale;
  end
  else
    Result := Canvas.TextSize(Text, Size);
end;

function TScriptChart.ModeWrap(const Canvas: TChartCanvas; const Text: SystemString;
  const Size, MaxW: Double): TScriptChartStringArray;
var
  i, j, P, N, K: Integer;
  Raw: TScriptChartStringArray;
  Line, Cur, Cand, Left, Right: SystemString;
  S: TVec2;

  procedure Emit(const Value: SystemString);
  begin
    K := Length(Result);
    SetLength(Result, K + 1);
    Result[K] := Value;
  end;

begin
  SetLength(Result, 0);
  if Trim(Text) = '' then
  begin
    Emit('');
    Exit;
  end;

  { Hard line breaks are honoured first; the trailing newline of a block must
    not become a phantom blank line. }
  SetLength(Raw, 0);
  P := 1;
  i := 1;
  while i <= Length(Text) + 1 do
  begin
    if (i > Length(Text)) or (Text[i] = #10) then
    begin
      { P <= i - 1 keeps interior blank lines (paragraph gaps) but drops the
        empty tail produced by a trailing newline. }
      if P <= i - 1 then
      begin
        Line := Copy(Text, P, i - P);
        if (Line <> '') and (Line[Length(Line)] = #13) then
          Delete(Line, Length(Line), 1);
        K := Length(Raw);
        SetLength(Raw, K + 1);
        Raw[K] := Line;
      end;
      P := i + 1;
    end;
    Inc(i);
  end;

  { Greedy word wrap. The candidate is rebuilt from the current line at every
    step: the previous version reused one growing buffer, so after the first
    break the measurement still included earlier text and the remainder of the
    paragraph was split one character per line. Breaking at the last space
    keeps words intact; a word wider than the strip is split by character,
    which is what CJK text needs. }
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
      Cand := Cur;
      SCAddChar(Cand, Line[P]);
      S := ModeTextSize(Canvas, Cand, Size);
      if (Cur = '') or (S[0] <= MaxW) then
      begin
        Cur := Cand;
        Inc(P);
        Continue;
      end;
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
        SCAddChar(Cur, Line[P]);
      end
      else
      begin
        Emit(Trim(Cur));
        Cur := '';
        SCAddChar(Cur, Line[P]);
      end;
      Inc(P);
    end;
    if Trim(Cur) <> '' then
      Emit(Trim(Cur));
  end;
end;

{ Chart level caption: a quiet badge in the bottom-left corner of the frame.
  The strip it occupies is reserved by PrepareChartNote, so it never covers a
  node. }
function TScriptChart.PrepareChartNote(const Canvas: TChartCanvas; const Frame: TRectV2;
  const AMode: TChartCoordMode): Double;
var
  Lines: TScriptChartStringArray;
  Block: SystemString;
  Size, MaxW, PxUnit, Margin: Double;
  S: TVec2;
  i: Integer;
begin
  FNoteCaptionBlock := '';
  FNoteCaptionW := 0;
  FNoteCaptionH := 0;
  FNoteCaptionPad := 0;
  FNoteCaptionRect := ChartRect(0, 0, 0, 0);
  Result := 0;
  if (not FShowChartNote) or (Trim(FChartNote) = '') then
    Exit;
  if (ChartRectWidth(Frame) < 8) or (ChartRectHeight(Frame) < 8) then
    Exit;

  { The caption is UI text: keep it at a readable pixel size instead of
    scaling with the diagram fit, and convert to mode units for scene mode. }
  PxUnit := 1;
  if AMode = ccmScene then
  begin
    if Canvas.Engine.Scale <= ChartEpsilon then
      Exit;
    PxUnit := 1 / Canvas.Engine.Scale;
  end;
  Size := 12 * PxUnit;
  MaxW := ChartRectWidth(Frame) * 0.55;
  Lines := ModeWrap(Canvas, FChartNote, Size, MaxW);
  Block := '';
  for i := 0 to High(Lines) do
  begin
    if i > 0 then
      SCAddChar(Block, #10);
    SCAppendText(Block, Lines[i]);
  end;
  if Trim(Block) = '' then
    Exit;
  S := ModeTextSize(Canvas, Block, Size);
  FNoteCaptionBlock := Block;
  FNoteCaptionSize := Size;
  FNoteCaptionPad := 5 * PxUnit;
  FNoteCaptionW := S[0];
  FNoteCaptionH := S[1];
  Margin := 6 * PxUnit;
  FNoteCaptionRect := ChartRect(Frame[0, 0] + Margin,
    Frame[1, 1] - Margin - FNoteCaptionH - 2 * FNoteCaptionPad,
    Frame[0, 0] + Margin + FNoteCaptionW + 2 * FNoteCaptionPad,
    Frame[1, 1] - Margin);
  { The strip covers the chip plus the bottom margin, so the fit does not try
    to use it. }
  Result := FNoteCaptionH + 2 * FNoteCaptionPad + 2 * Margin;
end;

procedure TScriptChart.DrawChartNote(const Canvas: TChartCanvas; const Frame: TRectV2;
  const K: Double);
begin
  if Trim(FNoteCaptionBlock) = '' then
    Exit;
  if FTheme.NoteBackground[3] > 0 then
    Canvas.FillRectangle(FNoteCaptionRect, FTheme.NoteBackground);
  Canvas.Text(FNoteCaptionRect, FNoteCaptionBlock, FNoteCaptionSize, FTheme.NoteText, True);
end;


{ Render                                                                       }
{ ---------------------------------------------------------------------------- }

function TScriptChart.Render(const AEngine: TDrawEngine; const ARect: TRectV2;
  const AMode: TChartCoordMode): Boolean;
var
  Canvas: TChartCanvas;
  Frame, Inner: TRectV2;
  NoteStrip, ContentW, ContentH, AvailW, AvailH, K: Double;
  i: Integer;
begin
  Result := False;
  FLastError := '';
  FLastDiagnostics := '';
  FLastMode := AMode;
  FClipped := False;
  Inc(FRenderCount);
  FillChar(FLastLayout, SizeOf(FLastLayout), 0);
  FDesignToModeScale := 1;
  FDesignToModeOrigin := ChartVec(0, 0);

  if AEngine = nil then
  begin
    SetError(0, 'Render called with a nil draw engine');
    FLastDiagnostics := BuildDiagnostics;
    Exit;
  end;

  Frame := SCNormalizeRect(ARect);
  if ChartRectIsEmpty(Frame) then
  begin
    SetError(0, 'Render rectangle is empty');
    FLastDiagnostics := BuildDiagnostics;
    Exit;
  end;
  FLastLayout.RenderRect := Frame;

  if not ParseScript then
  begin
    FLastDiagnostics := BuildDiagnostics;
    Exit;
  end;

  Canvas := TChartCanvas.Create(AEngine, AMode);
  try
    Canvas.SetClip(Frame);
    DoLayout(Canvas);
    if FLastError <> '' then
    begin
      FLastDiagnostics := BuildDiagnostics;
      Exit;
    end;

    { The chart caption reserves a strip at the bottom; the diagram is fitted
      into what is left so the two never overlap. }
    NoteStrip := PrepareChartNote(Canvas, Frame, AMode);
    Inner := Frame;
    if NoteStrip > 0 then
      Inner[1, 1] := Inner[1, 1] - NoteStrip;

    ContentW := ChartRectWidth(FContentBounds);
    ContentH := ChartRectHeight(FContentBounds);
    AvailW := ChartRectWidth(Inner) - 2 * FFitMargin;
    AvailH := ChartRectHeight(Inner) - 2 * FFitMargin;
    if (ContentW <= ChartEpsilon) or (ContentH <= ChartEpsilon) or
      (AvailW <= 0) or (AvailH <= 0) then
    begin
      SetError(0, 'content or render rectangle collapsed');
      FLastDiagnostics := BuildDiagnostics;
      Exit;
    end;

    K := 1.0;
    if FAutoFit then
      K := Math.Min(AvailW / ContentW, AvailH / ContentH);
    K := Math.Min(K, Math.Max(0.05, FMaxFitScale));
    if K <= 0 then
    begin
      SetError(0, 'computed fit scale is not positive');
      FLastDiagnostics := BuildDiagnostics;
      Exit;
    end;

    { Text below ~5 units is dropped by the engine, so the fit is raised and
      the surplus is clipped instead of painting invisible labels. }
    if FTheme.FontSize * K < FMinFontSize then
    begin
      K := FMinFontSize / FTheme.FontSize;
      FClipped := True;
    end;
    if (ContentW * K > ChartRectWidth(Inner) + 0.5) or
      (ContentH * K > ChartRectHeight(Inner) + 0.5) then
      FClipped := True;

    FDesignToModeScale := K;
    if FClipped then
    begin
      { A clipped diagram cannot fit; anchoring the start of the flow at the
        top-left keeps the entry nodes visible instead of cropping both ends. }
      FDesignToModeOrigin[0] := Inner[0, 0] + FFitMargin - FContentBounds[0, 0] * K;
      FDesignToModeOrigin[1] := Inner[0, 1] + FFitMargin - FContentBounds[0, 1] * K;
    end
    else
    begin
      FDesignToModeOrigin[0] := Inner[0, 0] + (ChartRectWidth(Inner) - ContentW * K) * 0.5
        - FContentBounds[0, 0] * K;
      FDesignToModeOrigin[1] := Inner[0, 1] + (ChartRectHeight(Inner) - ContentH * K) * 0.5
        - FContentBounds[0, 1] * K;
    end;

    FLastLayout.ContentRect := FContentBounds;
    FLastLayout.FitScale := K;
    FLastLayout.Clipped := FClipped;

    if FDrawBackground then
      Canvas.FillRectangle(Frame, FTheme.Background);

    PaintGroupBoxes(Canvas, K);
    DrawEdges(Canvas, K);
    DrawNodes(Canvas, K);
    PaintGroupTitles(Canvas, K);
    DrawEdgeLabels(Canvas, K);
    DrawChartNote(Canvas, Frame, K);

    Result := True;
  finally
    Canvas.Free;
  end;

  FLastDiagnostics := BuildDiagnostics;
end;

{ ---------------------------------------------------------------------------- }
