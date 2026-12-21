{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Diagnostics                                    * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Human readable diagnostics returned through LastDiagnostics.              * }
{ ************************************************************************** }
function TScriptChart.BuildDiagnostics: SystemString;
var
  L: TCore_StringList;
  i: Integer;

  function RectText(const R: TRectV2): SystemString;
  begin
    Result := Format('(%.1f,%.1f,%.1f,%.1f)', [R[0, 0], R[0, 1], R[1, 0], R[1, 1]]);
  end;

begin
  L := TCore_StringList.Create;
  try
    if FLastMode = ccmScene then
      L.Add('scriptchart mode=scene')
    else
      L.Add('scriptchart mode=screen');
    L.Add(Format('  kind=%s direction=%s route=%s',
      [ScriptChartKindName(FKind), ScriptChartDirectionName(FDirection),
       ScriptChartRouteName(FRoute)]));
    L.Add('  rect=' + RectText(FLastLayout.RenderRect));
    L.Add('  content=' + RectText(FContentBounds));
    L.Add(Format('  fit=%.3f font=%.1f clipped=%s',
      [FLastLayout.FitScale, FTheme.FontSize * FDesignToModeScale,
       ChartBoolText(FLastLayout.Clipped)]));
    L.Add(Format('  nodes=%d edges=%d groups=%d ranks=%d',
      [Length(FNodes), Length(FEdges), Length(FGroups), FRankCount]));
    L.Add(Format('  order=%s sweeps=%d crossings=%d notes=%d chartnote=%d',
      [ScriptChartOrderingName(FOrdering), FOrderSweeps, FLastCrossings,
       GetAnnotationCount, Length(FChartNote)]));
    for i := 0 to High(FNodes) do
    begin
      if i >= 40 then
      begin
        L.Add(Format('  ... %d more node(s)', [Length(FNodes) - 40]));
        Break;
      end;
      L.Add(Format('    #%d %s shape=%s rank=%d order=%d rect=%s',
        [i, FNodes[i].ID, ScriptChartShapeName(FNodes[i].Shape), FNodes[i].Rank,
         FNodes[i].Order, RectText(FNodes[i].Rect)]));
    end;
    if FWarningList.Count > 0 then
      for i := 0 to FWarningList.Count - 1 do
        L.Add('  warning: ' + FWarningList[i]);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
