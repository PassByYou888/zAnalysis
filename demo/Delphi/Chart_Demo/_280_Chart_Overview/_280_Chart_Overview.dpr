program _280_Chart_Overview;

{ Chart_Demo 280 - Chart Capability Overview.

  Self contained by design: the only file read at startup is
  _280_Chart_Overview_data.json in the executable folder (created on first
  run), and closing the window writes _280_Chart_Overview_run.log plus
  _280_Chart_Overview_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit.
  Command line (used by the automated suite check):
    --auto=<frames>             close after N painted frames
    --mode=raster|hardware      choose the render path
    --theme=<name>              start with a specific palette
    --no-shot                   skip the exit screenshot }

uses
  System.StartUpCopy,
  FMX.Forms,
  OverviewForm in 'OverviewForm.pas' {OverviewForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TOverviewForm, DemoForm);
  Application.Run;
end.
