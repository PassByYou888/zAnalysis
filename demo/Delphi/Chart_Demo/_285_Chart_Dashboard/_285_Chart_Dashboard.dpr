program _285_Chart_Dashboard;

{ Entry point of the small-multiple gallery: eleven flat chart types on one
  page plus a short plate that explains the two render paths. The page UI lives
  in DashboardForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _285_Chart_Dashboard.exe --auto=20 --mode=hardware --theme=paper
    _285_Chart_Dashboard.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  DashboardForm in 'DashboardForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TDashboardForm, DemoForm);
  Application.Run;
end.
