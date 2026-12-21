program _288_Chart_AnalyticsLab;

{ Entry point of the analytics workbench: revenue versus plan, a cohort
  retention heatmap, a channel donut and a latency percentile fan. The page UI
  lives in AnalyticsLabForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _288_Chart_AnalyticsLab.exe --auto=20 --mode=hardware --theme=paper
    _288_Chart_AnalyticsLab.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  AnalyticsLabForm in 'AnalyticsLabForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TAnalyticsLabForm, DemoForm);
  Application.Run;
end.
