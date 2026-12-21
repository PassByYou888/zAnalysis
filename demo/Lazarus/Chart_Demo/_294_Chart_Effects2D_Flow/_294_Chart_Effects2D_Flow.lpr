program _294_Chart_Effects2D_Flow;

{ Chart_Demo 294 - 2D Effect Gallery III (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _294_Chart_Effects2D_Flow_data.json in the executable folder (created on
  first run), and closing the window writes
  _294_Chart_Effects2D_Flow_run.log plus
  _294_Chart_Effects2D_Flow_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit.
  Command line:
    --auto=<frames>  --mode=raster|hardware  --theme=<name>  --no-shot }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms,
  ChartDemo.Host,
  _294_Chart_Effects2D_FlowForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 294 Effects2DFlow';
  Application.CreateForm(TEffects2DFlowForm, Effects2DFlowForm);
  Application.Run;
end.
