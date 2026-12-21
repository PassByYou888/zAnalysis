{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Area                                                 * }
{ * Filled area series built on the line series.                              * }
{ *                                                                           * }
{ * Registered as 'area'.                                                     * }
{ * Parameters:                                                               * }
{ *   smooth=true|false   smooth the top edge                                 * }
{ *   fillalpha=<0..1>    opacity of the fill                                  * }
{ *   base=<value>        baseline for non-stacked areas (default 0)           * }
{ *   outline=true|false  draw the top edge stroke (default true)              * }
{ *   linewidth=<value>   outline width                                       * }
{ *                                                                           * }
{ * A stacked area fills the band between the previous stack level and the     * }
{ * current one, which is the standard stacked-area presentation.              * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Area;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line;

type
  TChartAreaSeries = class(TChartLineSeries)
  private
    FFillAlpha: Double;
    FBaseValue: Double;
    FOutline: Boolean;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

constructor TChartAreaSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.45;
  FBaseValue := 0;
  FOutline := True;
  Marker := cmsNone;
  LineWidth := 1.6;
end;

function TChartAreaSeries.SeriesTypeName: SystemString;
begin
  Result := 'area';
end;

function TChartAreaSeries.RequiresZeroBase: Boolean;
begin
  { A band around an explicit base must not force zero into the range: with
    base=94 and data near 100, including zero would flatten the whole band.
    Only a zero-base area (the default, and the plain "fill down to zero"
    case) still needs the axis anchored at zero. }
  Result := FBaseValue = 0;
end;

procedure TChartAreaSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  { The baseline is a visible edge of a non-stacked band, so it has to take
    part in the range computation exactly like the top edge does. }
  if (not Stacked) and (FBaseValue <> 0) then
    YRange.Include(FBaseValue);
end;

procedure TChartAreaSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'base') then
    FBaseValue := ChartStrToFloatDef(Value, FBaseValue)
  else if SameText(ParamName, 'outline') then
    FOutline := ChartStrToBoolDef(Value, FOutline);
end;

function TChartAreaSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'base') then
    Result := ChartFormatNumber(FBaseValue, 4)
  else if SameText(ParamName, 'outline') then
    Result := ChartBoolText(FOutline)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartAreaSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Value, Base, Y: Double;
  Top, Bottom: TArrayVec2;
  Poly: TArrayVec2;
  FillColor: TDEColor;

  procedure FlushRun;
  var
    k, n, m: Integer;
  begin
    if Length(Top) > 1 then
    begin
      { The polygon walks the top edge forward and the baseline backward, so it
        is a simple closed polygon that the clipper can handle. }
      n := Length(Top);
      m := Length(Bottom);
      SetLength(Poly, n + m);
      for k := 0 to n - 1 do
        Poly[k] := Top[k];
      for k := 0 to m - 1 do
        Poly[n + k] := Bottom[m - 1 - k];

      if (n + m) >= 3 then
        Ctx.Canvas.FillPolygon(Poly, FillColor);

      if FOutline and (n > 1) then
      begin
        if Smooth then
          Ctx.Canvas.SmoothPolyline(Top, Color, LineWidth, False)
        else
          Ctx.Canvas.Polyline(Top, Color, LineWidth, False);
      end;
    end;
    SetLength(Top, 0);
    SetLength(Bottom, 0);
  end;

  procedure Emit(const PTop, PBottom: TVec2);
  begin
    SetLength(Top, Length(Top) + 1);
    Top[High(Top)] := PTop;
    SetLength(Bottom, Length(Bottom) + 1);
    Bottom[High(Bottom)] := PBottom;
  end;

begin
  FillColor := ChartColor(Color[0], Color[1], Color[2], FFillAlpha * Color[3]);
  Count := Ctx.Data.RowCount;
  SetLength(Top, 0);
  SetLength(Bottom, 0);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
    begin
      FlushRun;
      if Stacked then
        Ctx.Stack.Add(EffectiveStackGroup, i, 0);
      Continue;
    end;

    Value := YValue(i);
    if Stacked then
    begin
      { Stacked bands are relative: the row value is an increment that rides on
        top of the accumulated level of its stack group. }
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Value);
      Y := Base + Value;
      Ctx.Stack.Add(EffectiveStackGroup, i, Value);
    end
    else
    begin
      { A non-stacked band spans from the data value down to the base. The old
        code added the base to the value here, which shifted the whole curve up
        by one base unit and pushed it out of range. }
      Base := FBaseValue;
      Y := Value;
    end;

    Emit(SamplePoint(Ctx, i, Y), SamplePoint(Ctx, i, Base));
  end;

  FlushRun;
end;

initialization
  RegisterChartSeries('area', TChartAreaSeries);

end.
