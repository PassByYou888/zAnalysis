program _287_Chart_StressLab;

{ Chart_Demo 287 - Dense Data Stress Lab (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _287_Chart_StressLab_data.json in the executable folder (created on first
  run), and closing the window writes _287_Chart_StressLab_run.log plus
  _287_Chart_StressLab_screen.png into that same folder.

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
  _287_Chart_StressLabForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 287 StressLab';
  Application.CreateForm(TStressLabForm, StressLabForm);
  Application.Run;
end.
