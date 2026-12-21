{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.All                                                   * }
{ * Convenience aggregator for the built-in chart types.                      * }
{ *                                                                           * }
{ * Series types register themselves in their unit initialisation sections.    * }
{ * A program that only lists Z.DrawEngine.Chart will get a registry without   * }
{ * any built-in type and AddSeries('bar', ...) will fail at run time. Adding  * }
{ * this unit to the uses clause pulls in every built-in type, so a small      * }
{ * program can simply write:                                                  * }
{ *                                                                           * }
{ *   uses Z.DrawEngine.Chart, Z.DrawEngine.Chart.All;                         * }
{ *                                                                           * }
{ * Lean builds may instead list only the type units they actually use, e.g.   * }
{ * Z.DrawEngine.Chart.Line and Z.DrawEngine.Chart.Bar; the linker then drops  * }
{ * the unused renderers.                                                      * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.All;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

{ No declarations: the value of this unit is its dependency list. The compiler
  emits the initialisation sections of all listed units because they are used
  here, and those sections call RegisterChartSeries. }
uses
  Z.DrawEngine.Chart.Reference,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Area,
  Z.DrawEngine.Chart.Bar,
  Z.DrawEngine.Chart.Scatter,
  Z.DrawEngine.Chart.Pie,
  Z.DrawEngine.Chart.Histogram,
  Z.DrawEngine.Chart.Candle,
  Z.DrawEngine.Chart.ErrorBar,
  Z.DrawEngine.Chart.Roc,
  Z.DrawEngine.Chart.Box,
  Z.DrawEngine.Chart.Heatmap,
  Z.DrawEngine.Chart.Depth3D,
  Z.DrawEngine.Chart.Solid3D,
  Z.DrawEngine.Chart.Project3D,
  Z.DrawEngine.Chart.Disc3D,
  Z.DrawEngine.Chart.ProjectDisc,
  Z.DrawEngine.Chart.Surface3D,
  Z.DrawEngine.Chart.Composite,
  Z.DrawEngine.Chart.Hierarchy;

implementation

end.
