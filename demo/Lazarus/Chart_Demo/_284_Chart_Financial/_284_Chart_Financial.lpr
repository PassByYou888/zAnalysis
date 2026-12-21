program _284_Chart_Financial;

{ Chart_Demo 284 - Market and Portfolio Views (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _284_Chart_Financial_data.json in the executable folder (created on first
  run), and closing the window writes _284_Chart_Financial_run.log plus
  _284_Chart_Financial_screen.png into that same folder.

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
  _284_Chart_FinancialForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 284 Financial';
  Application.CreateForm(TFinancialForm, FinancialForm);
  Application.Run;
end.
