program _296_ScriptChart_Overview;

{ Chart_Demo 296 - ScriptChart Overview (Lazarus / FPC port).

  Self contained by design: the suite reads its two side-car files from the
  executable folder (created there on first run) and writes every artefact into
  that same folder:
    _296_ScriptChart_Overview_sales.csv    - data table of the CSV page
    _296_ScriptChart_Overview_sales.chart  - chart document that names it
    _296_ScriptChart_Overview_run.log      - exit log
    _296_ScriptChart_Overview_screen.png   - exit screenshot
    _296_ScriptChart_Overview_<nn>_<id>_<theme>.png/.log/.script.txt
                                           - one set per page on export

  Keys: N or > next page, P or < previous page, T theme, Shift+T theme back,
  R raster, H hardware, S snapshot, A export all, ESC quit.
  Command line:
    --page <n|id>  --theme <name>  --mode raster|hardware
    --auto=<frames>  --export-all[=<dir>]  --no-shot }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms,
  _296_ScriptChart_OverviewForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 296 ScriptChart';
  Application.CreateForm(TScriptOverviewForm, ScriptOverviewForm);
  Application.Run;
end.
