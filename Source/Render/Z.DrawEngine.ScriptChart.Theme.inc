{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Theme                                          * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * Theme object: construction, copy and the preset factories.                * }
{ ************************************************************************** }
{ Theme                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TScriptChartTheme.Create;
begin
  inherited Create;
  Name := 'light';
  Background := ChartColor(1, 1, 1, 1);
  NodeFill := ChartColorHex('#E4EAF2');
  NodeStroke := ChartColorHex('#5C6675');
  NodeText := ChartColorHex('#14171C');
  NodeStrokeWidth := 1.2;
  EdgeColor := ChartColorHex('#5C6675');
  EdgeWidth := 1.35;
  EdgeLabelColor := ChartColorHex('#1F2937');
  EdgeLabelBackground := ChartColor(1, 1, 1, 0.90);
  NoteText := ChartColorHex('#5A6472');
  NoteBackground := ChartColor(0.97, 0.98, 1.0, 0.92);
  GroupText := ChartColorHex('#334155');
  GroupStrokeWidth := 1.1;
  GroupFillAlpha := 0.10;
  FontSize := 14.0;
  CornerRadius := 6.0;
  SetLength(Palette, 12);
  Palette[0] := ChartColorHex('#4E79A7');
  Palette[1] := ChartColorHex('#F28E2B');
  Palette[2] := ChartColorHex('#E15759');
  Palette[3] := ChartColorHex('#76B7B2');
  Palette[4] := ChartColorHex('#59A14F');
  Palette[5] := ChartColorHex('#EDC948');
  Palette[6] := ChartColorHex('#B07AA1');
  Palette[7] := ChartColorHex('#FF9DA7');
  Palette[8] := ChartColorHex('#9C755F');
  Palette[9] := ChartColorHex('#BAB0AC');
  Palette[10] := ChartColorHex('#2F5D8A');
  Palette[11] := ChartColorHex('#7F3C8D');
end;

procedure TScriptChartTheme.Assign(Source: TScriptChartTheme);
begin
  if Source = nil then
    Exit;
  Name := Source.Name;
  Background := Source.Background;
  NodeFill := Source.NodeFill;
  NodeStroke := Source.NodeStroke;
  NodeText := Source.NodeText;
  NodeStrokeWidth := Source.NodeStrokeWidth;
  EdgeColor := Source.EdgeColor;
  EdgeWidth := Source.EdgeWidth;
  EdgeLabelColor := Source.EdgeLabelColor;
  EdgeLabelBackground := Source.EdgeLabelBackground;
  NoteText := Source.NoteText;
  NoteBackground := Source.NoteBackground;
  GroupText := Source.GroupText;
  GroupStrokeWidth := Source.GroupStrokeWidth;
  GroupFillAlpha := Source.GroupFillAlpha;
  FontSize := Source.FontSize;
  CornerRadius := Source.CornerRadius;
  Palette := Copy(Source.Palette, 0, Length(Source.Palette));
end;

function TScriptChartTheme.Color(const Index: Integer): TDEColor;
begin
  if Length(Palette) = 0 then
    Exit(NodeStroke);
  Result := Palette[Index mod Length(Palette)];
end;

{ Presets are derived from TChartTheme so a diagram and a chart rendered on
  the same surface share one design language instead of drifting apart. }
class function TScriptChartTheme.FromChartTheme(const ATheme: TChartTheme): TScriptChartTheme;
var
  Lum: Double;
begin
  Result := TScriptChartTheme.Create;
  if ATheme = nil then
    Exit;
  Result.Name := ATheme.Name;
  Result.Background := ATheme.ChartBackground;
  { GridColor is the quiet surface tone of the chart, exactly what a node
    fill needs: light on light themes, a raised panel on dark themes. }
  Result.NodeFill := ATheme.GridColor;
  Result.NodeStroke := ATheme.AxisColor;
  Result.NodeText := ATheme.TextColor;
  Result.EdgeColor := ATheme.AxisColor;
  Result.EdgeLabelColor := ATheme.TextColor;
  Result.EdgeLabelBackground := ChartColorAlpha(ATheme.ChartBackground, 0.90);
  Result.NoteText := ChartColorMix(ATheme.TextColor, ATheme.ChartBackground, 0.45);
  Result.NoteBackground := ChartColorAlpha(ATheme.GridColor, 0.85);
  Result.GroupText := ATheme.AxisTitleColor;
  Result.Palette := Copy(ATheme.Palette, 0, Length(ATheme.Palette));
  { Group shading must be stronger on a dark page, otherwise the tint
    disappears. Reading it from the background keeps custom host themes
    correct as well: the earlier version keyed off four preset names and
    silently treated everything else as light. }
  Lum := 0.2126 * ATheme.ChartBackground[0] + 0.7152 * ATheme.ChartBackground[1] +
    0.0722 * ATheme.ChartBackground[2];
  if Lum < 0.5 then
    Result.GroupFillAlpha := 0.16
  else
    Result.GroupFillAlpha := 0.10;
  Result.FontSize := 14.0;
  Result.CornerRadius := 6.0;
end;

class function TScriptChartTheme.Preset(const AName: SystemString): TScriptChartTheme;
var
  T: TChartTheme;
begin
  T := TChartTheme.Preset(AName);
  try
    { The preset name itself is kept so the script digest and the page footer
      still report what the script asked for. }
    Result := FromChartTheme(T);
    if Result.Name = '' then
      Result.Name := Trim(AName);
  finally
    T.Free;
  end;
end;

class function TScriptChartTheme.Light: TScriptChartTheme;
begin
  Result := TScriptChartTheme.Preset('light');
end;

class function TScriptChartTheme.Dark: TScriptChartTheme;
begin
  Result := TScriptChartTheme.Preset('dark');
end;

class function TScriptChartTheme.Blueprint: TScriptChartTheme;
begin
  Result := TScriptChartTheme.Preset('blueprint');
end;

class function TScriptChartTheme.Paper: TScriptChartTheme;
begin
  Result := TScriptChartTheme.Preset('paper');
end;

class function TScriptChartTheme.Learn: TScriptChartTheme;
begin
  Result := TScriptChartTheme.Preset('learn');
end;

{ ---------------------------------------------------------------------------- }
