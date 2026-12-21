program _287_Chart_StressLab;

{ Entry point of the stress lab: a 2000 sample line, a 1200 point two cluster
  scatter, 240 OHLC bars and a 20 x 12 heatmap on one page. The page UI lives in
  StressLabForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _287_Chart_StressLab.exe --auto=20 --mode=hardware --theme=paper
    _287_Chart_StressLab.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  StressLabForm in 'StressLabForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TStressLabForm, DemoForm);
  Application.Run;
end.
