{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Access                                         * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Inspection getters, file loading and the parse entry point.               * }
{ ************************************************************************** }
{ Input helpers and inspection                                                 }
{ ---------------------------------------------------------------------------- }

function TScriptChart.GetNodeCount: Integer;
begin
  Result := Length(FNodes);
end;

function TScriptChart.GetEdgeCount: Integer;
begin
  Result := Length(FEdges);
end;

function TScriptChart.GetGroupCount: Integer;
begin
  Result := Length(FGroups);
end;

function TScriptChart.GetNode(const Index: Integer): TScriptChartNode;
begin
  if (Index >= 0) and (Index <= High(FNodes)) then
    Result := FNodes[Index]
  else
    Result := nil;
end;

function TScriptChart.GetEdge(const Index: Integer): TScriptChartEdge;
begin
  if (Index >= 0) and (Index <= High(FEdges)) then
    Result := FEdges[Index]
  else
    Result := nil;
end;

function TScriptChart.GetGroup(const Index: Integer): TScriptChartGroup;
begin
  if (Index >= 0) and (Index <= High(FGroups)) then
    Result := FGroups[Index]
  else
    Result := nil;
end;

function TScriptChart.NodeRect(const ID: SystemString): TRectV2;
var
  N: TScriptChartNode;
begin
  N := FindNode(ID);
  if N = nil then
    Result := ChartRect(0, 0, 0, 0)
  else
    Result := N.Rect;
end;

function TScriptChart.NodeAtDesignPoint(const P: TVec2): TScriptChartNode;
var
  i: Integer;
  R: TRectV2;
begin
  for i := High(FNodes) downto 0 do
  begin
    R := FNodes[i].Rect;
    if (P[0] >= R[0, 0]) and (P[0] <= R[1, 0]) and
      (P[1] >= R[0, 1]) and (P[1] <= R[1, 1]) then
      Exit(FNodes[i]);
  end;
  Result := nil;
end;

{ ---------------------------------------------------------------------------- }

function TScriptChart.LoadScriptFile(const FileName: SystemString): Boolean;
var
  S: SystemString;
begin
  Result := False;
  if not FileExists(FileName) then
  begin
    SetError(0, 'script file not found: ' + FileName);
    Exit;
  end;
  { Encoding is handled once, in ScriptChartLoadTextFile; see the comment there
    for why a raw byte copy into SystemString is not portable. }
  if not ScriptChartLoadTextFile(FileName, S) then
  begin
    SetError(0, 'cannot read script file: ' + FileName);
    Exit;
  end;
  Script := S;
  Result := True;
end;

function TScriptChart.LoadDataCSVFile(const FileName: SystemString): Boolean;
begin
  Result := FData.LoadCSVFile(FileName);
  if not Result then
    SetError(0, 'failed to load CSV file: ' + FileName);
end;

function TScriptChart.LoadDataCSVText(const CSVText: SystemString): Boolean;
begin
  FData.LoadCSVText(CSVText);
  Result := True;
end;

procedure TScriptChart.ApplyTheme(const AName: SystemString);
var
  T: TScriptChartTheme;
begin
  T := TScriptChartTheme.Preset(AName);
  if FTheme <> nil then
    FTheme.Free;
  FTheme := T;
end;

procedure TScriptChart.ApplyThemeObject(const ATheme: TScriptChartTheme);
begin
  if (ATheme = nil) or (FTheme = nil) then
    Exit;
  FTheme.Assign(ATheme);
end;

