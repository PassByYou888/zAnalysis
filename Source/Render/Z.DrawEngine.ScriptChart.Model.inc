{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Model                                          * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Value objects and the graph primitives: constructors, destruction,         * }
{ * node/edge/group lookup plus the ensure/add helpers used by the parser.   * }
{ ************************************************************************** }
{ TScriptChartNode / Edge / Group                                              }
{ ---------------------------------------------------------------------------- }

constructor TScriptChartNode.Create;
begin
  inherited Create;
  ID := '';
  Index := -1;
  LabelText := '';
  LabelExplicit := False;
  TextBlock := '';
  NoteText := '';
  NoteExplicit := False;
  SetLength(NoteLines, 0);
  NoteW := 0;
  NoteH := 0;
  NoteRect := ChartRect(0, 0, 0, 0);
  OrderKey := 0;
  HasOrderKey := False;
  DataRow := -1;
  Shape := snsRect;
  ShapeExplicit := False;
  GroupID := '';
  Group := nil;
  FillColor := ChartColor(1, 1, 1, 1);
  StrokeColor := ChartColor(0, 0, 0, 1);
  TextColor := ChartColor(0, 0, 0, 1);
  FillExplicit := False;
  StrokeExplicit := False;
  TextExplicit := False;
  TextW := 0;
  TextH := 0;
  SizeW := 0;
  SizeH := 0;
  Rank := 0;
  Order := 0;
  CrossPos := 0;
  MainPos := 0;
  Rect := ChartRect(0, 0, 0, 0);
  Visible := True;
end;

function TScriptChartNode.DisplayLabel: SystemString;
begin
  if Trim(LabelText) <> '' then
    Result := LabelText
  else
    Result := ID;
end;

constructor TScriptChartEdge.Create;
begin
  inherited Create;
  Source := nil;
  Target := nil;
  LabelText := '';
  Style := sesSolid;
  HasArrow := True;
  Bidirectional := False;
  Color := ChartColor(0, 0, 0, 1);
  ColorExplicit := False;
  LayoutReversed := False;
  BackRouted := False;
  SrcFace := sefBottom;
  DstFace := sefTop;
  SrcSlot := 0;
  DstSlot := 0;
  SetLength(Points, 0);
  StartDir := ChartVec(0, 1);
  EndDir := ChartVec(0, 1);
  LabelPoint := ChartVec(0, 0);
  Visible := True;
end;

constructor TScriptChartGroup.Create;
begin
  inherited Create;
  ID := '';
  Title := '';
  Depth := 0;
  ColorIndex := 0;
  Parent := nil;
  Rect := ChartRect(0, 0, 0, 0);
  HasRect := False;
end;

function TScriptChartGroup.DisplayTitle: SystemString;
begin
  if Trim(Title) <> '' then
    Result := Title
  else
    Result := ID;
end;

{ ---------------------------------------------------------------------------- }
{ TScriptChart construction                                                    }
{ ---------------------------------------------------------------------------- }

constructor TScriptChart.Create;
begin
  inherited Create;
  FScript := '';
  FData := TChartDataTable.Create;
  FTheme := TScriptChartTheme.Light;
  SetLength(FNodes, 0);
  SetLength(FEdges, 0);
  SetLength(FGroups, 0);
  SetLength(FGroupStack, 0);
  FCurrentGroup := nil;

  FKind := sckFlowchart;
  FKindUserSet := False;
  FDirection := scdTopDown;
  FDirectionUserSet := False;
  FRoute := serCurve;
  FRouteUserSet := False;
  FDefaultShape := snsRect;

  FNodeGap := 34;
  FRankGap := 54;
  FPaddingX := 14;
  FPaddingY := 9;
  FMinNodeWidth := 64;
  FMinNodeHeight := 36;
  FMaxLabelWidth := 170;
  FContentMargin := 10;

  FAutoFit := True;
  FMaxFitScale := 2.0;
  FMinFontSize := 7.5;
  FFitMargin := 8;
  FDrawBackground := True;
  FDrawGroupBoxes := True;

  FImportDataEdges := True;
  FDataOverridesScript := False;

  FOrdering := scoAuto;
  FOrderSweeps := 4;
  FEdgePickTolerance := 6;
  FChartNote := '';
  FChartNoteFromScript := False;
  FShowChartNote := True;
  FLastCrossings := 0;
  FillChar(FLastPick, SizeOf(FLastPick), 0);
  FLastPick.Kind := spkNone;

  FWarningList := TCore_StringList.Create;
  FPendingNotes := TCore_StringList.Create;
  FLastError := '';
  FLastDiagnostics := '';
  FRenderCount := 0;
  FClipped := False;
  FillChar(FLastLayout, SizeOf(FLastLayout), 0);
  FDesignToModeScale := 1;
  FDesignToModeOrigin := ChartVec(0, 0);
  FContentBounds := ChartRect(0, 0, 0, 0);
end;

destructor TScriptChart.Destroy;
begin
  ClearGraph;
  FWarningList.Free;
  FPendingNotes.Free;
  FData.Free;
  FTheme.Free;
  inherited Destroy;
end;

procedure TScriptChart.SetScript(const Value: SystemString);
begin
  if FScript = Value then
    Exit;
  FScript := Value;
  { Topology comes from the script, so a new script invalidates the graph. }
  ClearGraph;
end;

procedure TScriptChart.SetDirection(const Value: TScriptChartDirection);
begin
  FDirection := Value;
  FDirectionUserSet := True;
end;

procedure TScriptChart.SetRoute(const Value: TScriptChartEdgeRoute);
begin
  FRoute := Value;
  FRouteUserSet := True;
end;

procedure TScriptChart.ClearGraph;
var
  i: Integer;
begin
  for i := 0 to High(FNodes) do
    FNodes[i].Free;
  SetLength(FNodes, 0);
  for i := 0 to High(FEdges) do
    FEdges[i].Free;
  SetLength(FEdges, 0);
  for i := 0 to High(FGroups) do
    FGroups[i].Free;
  SetLength(FGroups, 0);
  SetLength(FGroupStack, 0);
  FCurrentGroup := nil;
  FLayers := nil;
  FContentBounds := ChartRect(0, 0, 0, 0);
  if FPendingNotes <> nil then
    FPendingNotes.Clear;
end;

procedure TScriptChart.AddWarning(const LineNo: Integer; const Msg: SystemString);
begin
  if LineNo > 0 then
    FWarningList.Add(Format('line %d: %s', [LineNo, Msg]))
  else
    FWarningList.Add(Msg);
end;

procedure TScriptChart.SetError(const LineNo: Integer; const Msg: SystemString);
var
  S: SystemString;
begin
  if LineNo > 0 then
    S := Format('line %d: %s', [LineNo, Msg])
  else
    S := Msg;
  if FLastError = '' then
    FLastError := S;
end;

function TScriptChart.FindNode(const ID: SystemString): TScriptChartNode;
var
  i: Integer;
begin
  for i := 0 to High(FNodes) do
    if SameText(FNodes[i].ID, ID) then
      Exit(FNodes[i]);
  Result := nil;
end;

function TScriptChart.FindGroup(const ID: SystemString): TScriptChartGroup;
var
  i: Integer;
begin
  for i := 0 to High(FGroups) do
    if SameText(FGroups[i].ID, ID) then
      Exit(FGroups[i]);
  Result := nil;
end;

function TScriptChart.FindEdge(const S, T: TScriptChartNode): TScriptChartEdge;
var
  i: Integer;
begin
  for i := 0 to High(FEdges) do
    if (FEdges[i].Source = S) and (FEdges[i].Target = T) then
      Exit(FEdges[i]);
  Result := nil;
end;

function TScriptChart.EnsureNode(const ID: SystemString): TScriptChartNode;
var
  N: Integer;
begin
  Result := FindNode(ID);
  if Result <> nil then
  begin
    { A node that was first mentioned outside a subgraph and is later declared
      inside one adopts the group, matching mermaid's first-declaration rule
      closely enough for practical scripts. }
    if (Result.Group = nil) and (FCurrentGroup <> nil) then
    begin
      Result.Group := FCurrentGroup;
      Result.GroupID := FCurrentGroup.ID;
    end;
    Exit;
  end;

  Result := TScriptChartNode.Create;
  Result.ID := ID;
  Result.Shape := FDefaultShape;
  Result.Index := Length(FNodes);
  Result.Group := FCurrentGroup;
  if FCurrentGroup <> nil then
    Result.GroupID := FCurrentGroup.ID;
  N := Length(FNodes);
  SetLength(FNodes, N + 1);
  FNodes[N] := Result;
end;

function TScriptChart.EnsureGroup(const ID, Title: SystemString): TScriptChartGroup;
var
  N: Integer;
begin
  Result := FindGroup(ID);
  if Result <> nil then
  begin
    if (Trim(Result.Title) = '') and (Trim(Title) <> '') then
      Result.Title := Title;
    Exit;
  end;
  Result := TScriptChartGroup.Create;
  Result.ID := ID;
  Result.Title := Title;
  Result.ColorIndex := Length(FGroups);
  if FCurrentGroup <> nil then
  begin
    Result.Parent := FCurrentGroup;
    Result.Depth := FCurrentGroup.Depth + 1;
  end;
  N := Length(FGroups);
  SetLength(FGroups, N + 1);
  FGroups[N] := Result;
end;

function TScriptChart.AddEdge(const S, T: TScriptChartNode;
  const AStyle: TScriptChartEdgeStyle; const AHasArrow, ABidirectional: Boolean;
  const ALabel: SystemString): TScriptChartEdge;
var
  N: Integer;
begin
  Result := TScriptChartEdge.Create;
  Result.Source := S;
  Result.Target := T;
  Result.Style := AStyle;
  Result.HasArrow := AHasArrow;
  Result.Bidirectional := ABidirectional;
  Result.LabelText := ALabel;
  if S = T then
    Result.Style := AStyle;
  N := Length(FEdges);
  SetLength(FEdges, N + 1);
  FEdges[N] := Result;
end;

{ ---------------------------------------------------------------------------- }
