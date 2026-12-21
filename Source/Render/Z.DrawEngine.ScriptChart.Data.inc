{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Data                                           * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * CSV binding: column lookup, per-node data, edge import and overrides.      * }
{ ************************************************************************** }
{ Data binding                                                                 }
{ ---------------------------------------------------------------------------- }

function TScriptChart.FindDataColumn(const Names: array of SystemString): TChartColumn;
var
  i: Integer;
  C: TChartColumn;
begin
  Result := nil;
  for i := 0 to High(Names) do
  begin
    C := FData.FindColumn(Names[i]);
    if C <> nil then
      Exit(C);
  end;
end;

function TScriptChart.NodeDataRow(const N: TScriptChartNode; const IDCol: TChartColumn): Integer;
var
  r: Integer;
begin
  Result := -1;
  if IDCol = nil then
    Exit;
  for r := 0 to FData.RowCount - 1 do
    if SameText(Trim(FData.GetText(IDCol.Name, r)), N.ID) then
      Exit(r);
end;

procedure TScriptChart.ApplyNodeData(const N: TScriptChartNode);
var
  IDCol, LabelCol, ShapeCol, GroupCol, FillCol, StrokeCol, TextCol: TChartColumn;
  NoteCol, OrderCol: TChartColumn;
  r: Integer;
  S: SystemString;
  V: Double;
  C: TDEColor;
begin
  IDCol := FindDataColumn(['id', 'node', 'nodeid', 'node_id']);
  LabelCol := FindDataColumn(['label', 'name', 'text', 'title']);
  ShapeCol := FindDataColumn(['shape', 'form']);
  GroupCol := FindDataColumn(['group', 'subgraph', 'lane']);
  FillCol := FindDataColumn(['fill', 'fillcolor', 'fill_color']);
  StrokeCol := FindDataColumn(['stroke', 'bordercolor', 'border_color']);
  TextCol := FindDataColumn(['color', 'textcolor', 'text_color', 'fontcolor']);
  NoteCol := FindDataColumn(['note', 'notes', 'desc', 'description', 'memo', 'hint',
    'tooltip', 'tip', 'comment']);
  OrderCol := FindDataColumn(['order', 'sort', 'sortorder', 'sort_order', 'sequence',
    'seq', 'priority']);

  r := NodeDataRow(N, IDCol);
  if r < 0 then
    Exit;
  { Kept even when no other column applies: the row is the record behind the
    box, which is what a click-through needs. }
  N.DataRow := r;

  if LabelCol <> nil then
  begin
    S := Trim(FData.GetText(LabelCol.Name, r));
    if (S <> '') and ((not N.LabelExplicit) or FDataOverridesScript) then
    begin
      N.LabelText := S;
      N.LabelExplicit := True;
    end;
  end;

  if ShapeCol <> nil then
  begin
    S := Trim(FData.GetText(ShapeCol.Name, r));
    if (S <> '') and ((not N.ShapeExplicit) or FDataOverridesScript) then
    begin
      N.Shape := ScriptChartShapeFromName(S, N.Shape);
      N.ShapeExplicit := True;
    end;
  end;

  if GroupCol <> nil then
  begin
    S := Trim(FData.GetText(GroupCol.Name, r));
    if (S <> '') and ((Trim(N.GroupID) = '') or FDataOverridesScript) then
    begin
      N.Group := EnsureGroup(S, '');
      N.GroupID := N.Group.ID;
    end;
  end;

  if (FillCol <> nil) and SCTryColor(FData.GetText(FillCol.Name, r), C) then
    if (not N.FillExplicit) or FDataOverridesScript then
    begin
      N.FillColor := C;
      N.FillExplicit := True;
    end;
  if (StrokeCol <> nil) and SCTryColor(FData.GetText(StrokeCol.Name, r), C) then
    if (not N.StrokeExplicit) or FDataOverridesScript then
    begin
      N.StrokeColor := C;
      N.StrokeExplicit := True;
    end;
  if (TextCol <> nil) and SCTryColor(FData.GetText(TextCol.Name, r), C) then
    if (not N.TextExplicit) or FDataOverridesScript then
    begin
      N.TextColor := C;
      N.TextExplicit := True;
    end;

  if NoteCol <> nil then
  begin
    S := Trim(FData.GetText(NoteCol.Name, r));
    { A note never replaces the label, so the explicit flag only decides who
      wins between a script note and a data note. }
    if (S <> '') and ((Trim(N.NoteText) = '') or FDataOverridesScript) then
    begin
      N.NoteText := S;
      N.NoteExplicit := True;
    end;
  end;

  if OrderCol <> nil then
  begin
    S := Trim(FData.GetText(OrderCol.Name, r));
    if (S <> '') and ChartTryStrToFloat(S, V) then
    begin
      N.OrderKey := V;
      N.HasOrderKey := True;
    end;
  end;
end;

procedure TScriptChart.ImportEdgesFromData;

var
  FromCol, ToCol, LabelCol, StyleCol, ArrowCol, ColorCol: TChartColumn;
  r: Integer;
  A, B, S: SystemString;
  NA, NB: TScriptChartNode;
  E: TScriptChartEdge;
  Arrow: Boolean;
  C: TDEColor;

  function StyleFromText(const S: SystemString): TScriptChartEdgeStyle;
  var
    T: SystemString;
  begin
    T := LowerCase(Trim(S));
    if (T = 'thick') or (T = 'bold') then
      Result := sesThick
    else if (T = 'dotted') or (T = 'dashed') then
      Result := sesDotted
    else
      Result := sesSolid;
  end;

begin
  if (not FImportDataEdges) or (FData.RowCount = 0) then
    Exit;
  FromCol := FindDataColumn(['from', 'source', 'src']);
  ToCol := FindDataColumn(['to', 'target', 'dst']);
  if (FromCol = nil) or (ToCol = nil) then
    Exit;
  LabelCol := FindDataColumn(['edgelabel', 'edge_label', 'edge', 'transition', 'action']);
  StyleCol := FindDataColumn(['style', 'line', 'linestyle', 'line_style']);
  ArrowCol := FindDataColumn(['arrow', 'directed']);
  ColorCol := FindDataColumn(['edgecolor', 'edge_color', 'linecolor']);

  for r := 0 to FData.RowCount - 1 do
  begin
    A := Trim(FData.GetText(FromCol.Name, r));
    B := Trim(FData.GetText(ToCol.Name, r));
    if (A = '') or (B = '') then
      Continue;
    NA := EnsureNode(A);
    NB := EnsureNode(B);
    E := FindEdge(NA, NB);
    if E = nil then
    begin
      Arrow := True;
      if ArrowCol <> nil then
        Arrow := ChartStrToBoolDef(FData.GetText(ArrowCol.Name, r), True);
      S := '';
      if StyleCol <> nil then
        S := FData.GetText(StyleCol.Name, r);
      E := AddEdge(NA, NB, StyleFromText(S), Arrow, False, '');
    end;
    if LabelCol <> nil then
    begin
      S := Trim(FData.GetText(LabelCol.Name, r));
      if (S <> '') and ((Trim(E.LabelText) = '') or FDataOverridesScript) then
        E.LabelText := S;
    end;
    if (ColorCol <> nil) and SCTryColor(FData.GetText(ColorCol.Name, r), C) then
      if (not E.ColorExplicit) or FDataOverridesScript then
      begin
        E.Color := C;
        E.ColorExplicit := True;
      end;
  end;
end;

procedure TScriptChart.ApplyDataBinding;
var
  i: Integer;
begin
  if (FData = nil) or (FData.ColumnCount = 0) then
    Exit;
  ImportEdgesFromData;
  for i := 0 to High(FNodes) do
    ApplyNodeData(FNodes[i]);
end;

function TScriptChart.Parse: Boolean;
begin
  Result := ParseScript;
end;

{ ---------------------------------------------------------------------------- }
