{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Pick                                           * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Picking and coordinate conversion: what a pointer at a coordinate hits.    * }
{ ************************************************************************** }
{ Picking                                                                      }
{ ---------------------------------------------------------------------------- }

function TScriptChartPick.Hit: Boolean;
begin
  Result := Kind <> spkNone;
end;

function TScriptChart.ModeToDesign(const P: TVec2): TVec2;
begin
  if FDesignToModeScale > ChartEpsilon then
    Result := ChartVec((P[0] - FDesignToModeOrigin[0]) / FDesignToModeScale,
      (P[1] - FDesignToModeOrigin[1]) / FDesignToModeScale)
  else
    Result := P;
end;

function TScriptChart.RectToMode(const R: TRectV2): TRectV2;
begin
  Result := MapRect(R);
end;

function TScriptChart.PickAtDesign(const P: TVec2;
  const EdgeTolerance: Double): TScriptChartPick;
var
  i: Integer;
  Tol, D, BestDist: Double;
  E, BestEdge: TScriptChartEdge;
  G, BestGroup: TScriptChartGroup;
  BestDepth: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Kind := spkNone;
  Result.DesignPoint := P;
  Result.Distance := -1;

  { Nodes first, painted order last -> first, so the top most node wins. }
  for i := High(FNodes) downto 0 do
    if FNodes[i].Visible and SCPointInRect(P, FNodes[i].Rect) then
    begin
      Result.Kind := spkNode;
      Result.Node := FNodes[i];
      Result.Distance := 0;
      FLastPick := Result;
      Exit;
    end;

  { Edges: nearest polyline inside the tolerance. }
  Tol := EdgeTolerance;
  if Tol < 0 then
    Tol := FEdgePickTolerance;
  BestDist := Tol;
  BestEdge := nil;
  for i := 0 to High(FEdges) do
  begin
    E := FEdges[i];
    if (not E.Visible) or (Length(E.Points) < 2) then
      Continue;
    D := SCPolylineDistance(P, E.Points);
    if D <= BestDist then
    begin
      BestDist := D;
      BestEdge := E;
    end;
  end;
  if BestEdge <> nil then
  begin
    Result.Kind := spkEdge;
    Result.Edge := BestEdge;
    Result.Distance := BestDist;
    FLastPick := Result;
    Exit;
  end;

  { Groups: the deepest (smallest) box containing the point. }
  BestGroup := nil;
  BestDepth := -1;
  for i := 0 to High(FGroups) do
  begin
    G := FGroups[i];
    if not G.HasRect then
      Continue;
    if not SCPointInRect(P, G.Rect) then
      Continue;
    if G.Depth >= BestDepth then
    begin
      BestDepth := G.Depth;
      BestGroup := G;
    end;
  end;
  if BestGroup <> nil then
  begin
    Result.Kind := spkGroup;
    Result.Group := BestGroup;
    Result.Distance := 0;
  end;

  FLastPick := Result;
end;

function TScriptChart.PickAtMode(const P: TVec2; const AMode: TChartCoordMode;
  const EdgeTolerance: Double): TScriptChartPick;
var
  DP: TVec2;
begin
  if AMode <> FLastMode then
  begin
    { The fit transform of the last Render was expressed in a different mode,
      so converting this point would silently lie. Report a miss instead. }
    FillChar(Result, SizeOf(Result), 0);
    Result.Kind := spkNone;
    Result.DesignPoint := P;
    Result.Distance := -1;
    FLastPick := Result;
    Exit;
  end;
  DP := ModeToDesign(P);
  Result := PickAtDesign(DP, EdgeTolerance);
  Result.DesignPoint := DP;
  FLastPick := Result;
end;

function TScriptChart.PickAtScreen(const AEngine: TDrawEngine; const P: TVec2;
  const EdgeTolerance: Double): TScriptChartPick;
var
  V: TVec2;
  DV: TDEVec;
begin
  V := P;
  if FLastMode = ccmScene then
  begin
    DV := AEngine.ScreenToScene(SCToDEVec(P));
    V[0] := DV[0];
    V[1] := DV[1];
  end;
  Result := PickAtMode(V, FLastMode, EdgeTolerance);
end;

function TScriptChart.NodeAtModePoint(const P: TVec2;
  const AMode: TChartCoordMode): TScriptChartNode;
begin
  Result := PickAtMode(P, AMode).Node;
end;

{ ---------------------------------------------------------------------------- }
{ Auxiliary text                                                               }
{ ---------------------------------------------------------------------------- }

function TScriptChart.GetChartNoteRect: TRectV2;
begin
  if (not FShowChartNote) or (Trim(FNoteCaptionBlock) = '') then
    Result := ChartRect(0, 0, 0, 0)
  else
    Result := FNoteCaptionRect;
end;

function TScriptChart.GetAnnotationCount: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FNodes) do
    if Trim(FNodes[i].NoteText) <> '' then
      Inc(Result);
end;

function TScriptChart.GetAnnotation(const Index: Integer): TScriptChartAnnotation;
var
  i, Cnt: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  Cnt := 0;
  for i := 0 to High(FNodes) do
    if Trim(FNodes[i].NoteText) <> '' then
    begin
      if Cnt = Index then
      begin
        Result.Node := FNodes[i];
        Result.Text := FNodes[i].NoteText;
        Result.Rect := FNodes[i].NoteRect;
        Exit;
      end;
      Inc(Cnt);
    end;
end;

