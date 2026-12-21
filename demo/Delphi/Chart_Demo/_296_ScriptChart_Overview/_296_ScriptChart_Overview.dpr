program _296_ScriptChart_Overview;

{ Chart_Demo 296 - ScriptChart overview.

  Self contained by design: the page scripts and their side-car data live next
  to the executable, and every artefact is prefixed with the executable name in
  that same folder:
    _296_ScriptChart_Overview_sales.csv / .chart   data read by page 12
    _296_ScriptChart_Overview_run.log              written on exit
    _296_ScriptChart_Overview_screen.png           written on exit
    _296_ScriptChart_Overview_<nn>_<id>_<theme>.*  written by --snapshot-all

  Keys: N or > next page, P or < previous page, T next theme, Shift+T previous
  theme, R raster path, H hardware path, S snapshot now, A every page, ESC exit.
  Command line (used by the automated suite check):
    --page=<n|id>               open on a page number or page id
    --mode=raster|hardware      choose the render path
    --theme=<name>              start with a specific palette
    --snapshot=<png>            capture the current page once, then exit
    --snapshot-all=<dir>        capture every page once, then exit }

uses
  System.StartUpCopy,
  FMX.Forms,
  ScriptOverviewForm in 'ScriptOverviewForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TScriptOverviewForm, DemoForm);
  Application.Run;
end.
