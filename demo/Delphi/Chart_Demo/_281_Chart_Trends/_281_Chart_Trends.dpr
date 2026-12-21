program _281_Chart_Trends;

{ Entry point of the trend demo: line gaps, smooth/step shapes, stacked area,
  stacked bar and a dense donut. The page UI lives in TrendsForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _281_Chart_Trends.exe --auto=20 --mode=hardware --theme=paper
    _281_Chart_Trends.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  TrendsForm in 'TrendsForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TTrendsForm, DemoForm);
  Application.Run;
end.
