{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Line                                                 * }
{ * Line series: polyline, optional smoothing, step mode and markers.         * }
{ *                                                                           * }
{ * Registered as 'line'.                                                     * }
{ * Parameters:                                                               * }
{ *   smooth=true|false   draw with a smoothed polyline                       * }
{ *   step=true|false     draw a staircase instead of a direct polyline       * }
{ *   marker=<style>      none, circle, square, diamond, triangle, cross       * }
{ *   markersize=<value>  marker radius in chart units                        * }
{ *   linewidth=<value>   stroke width in chart units                         * }
{ *                                                                           * }
{ * Missing samples break the line into separate runs instead of interpolating * }
{ * across them; a stacked line is drawn at base+value so it can sit above    * }
{ * other stacked series of the same group.                                    * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Line;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartLineSeries = class(TChartSeries)
  private
    FSmooth: Boolean;
    FStep: Boolean;
    function GetSmooth: Boolean;
    procedure SetSmooth(const Value: Boolean);
  protected
    { Places one sample in chart coordinates. Descendants share this helper. }
    function SamplePoint(const Ctx: TChartDrawContext; const Row: Integer;
      const Y: Double): TVec2;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;

    property Smooth: Boolean read GetSmooth write SetSmooth;
  end;

implementation

constructor TChartLineSeries.Create;
begin
  inherited Create;
  FSmooth := False;
  FStep := False;
  Marker := cmsNone;
  LineWidth := 1.8;
end;

function TChartLineSeries.SeriesTypeName: SystemString;
begin
  Result := 'line';
end;

function TChartLineSeries.GetSmooth: Boolean;
begin
  Result := FSmooth;
end;

procedure TChartLineSeries.SetSmooth(const Value: Boolean);
begin
  FSmooth := Value;
end;

procedure TChartLineSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'smooth') then
    FSmooth := ChartStrToBoolDef(Value, FSmooth)
  else if SameText(ParamName, 'step') then
    FStep := ChartStrToBoolDef(Value, FStep);
end;

function TChartLineSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'smooth') then
    Result := ChartBoolText(FSmooth)
  else if SameText(ParamName, 'step') then
    Result := ChartBoolText(FStep)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartLineSeries.SamplePoint(const Ctx: TChartDrawContext;
  const Row: Integer; const Y: Double): TVec2;
begin
  Result[0] := Ctx.XAxis.ValueToPixel(XValue(Row));
  Result[1] := Ctx.YAxis.ValueToPixel(Y);
end;

procedure TChartLineSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Base, Y: Double;
  Pts: TArrayVec2;
  Prev, P: TVec2;
  HasPrev: Boolean;

  procedure FlushRun;
  begin
    if Length(Pts) > 1 then
    begin
      if FSmooth and (not FStep) then
        Ctx.Canvas.SmoothPolyline(Pts, Color, LineWidth, False)
      else
        Ctx.Canvas.Polyline(Pts, Color, LineWidth, False);
    end;
    SetLength(Pts, 0);
  end;

  procedure Emit(const P: TVec2);
  begin
    SetLength(Pts, Length(Pts) + 1);
    Pts[High(Pts)] := P;
  end;

begin
  Count := Ctx.Data.RowCount;
  SetLength(Pts, 0);
  HasPrev := False;

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
    begin
      { A gap ends the current run. The stack still has to advance so later
        stacked series see the correct base. }
      FlushRun;
      HasPrev := False;
      if Stacked then
        Ctx.Stack.Add(EffectiveStackGroup, i, 0);
      Continue;
    end;

    Base := 0;
    if Stacked then
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, YValue(i));
    Y := YValue(i);
    if Stacked then
      Y := Base + Y;
    if Stacked then
      Ctx.Stack.Add(EffectiveStackGroup, i, YValue(i));

    P := SamplePoint(Ctx, i, Y);

    if FStep and HasPrev then
    begin
      { Staircase: horizontal to the new X at the previous Y, then vertical. }
      Emit(ChartVec(P[0], Prev[1]));
    end;

    Emit(P);
    Ctx.Canvas.Marker(P, Marker, MarkerSize, Color, Color, 0);

    Prev := P;
    HasPrev := True;
  end;

  FlushRun;
end;

initialization
  RegisterChartSeries('line', TChartLineSeries);

end.
