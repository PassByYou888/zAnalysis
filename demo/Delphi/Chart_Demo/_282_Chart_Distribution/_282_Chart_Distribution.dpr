program _282_Chart_Distribution;

{ Entry point of the distribution demo: histogram, box plot, error bars and
  numeric scatter on one card grid. The page UI lives in DistributionForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _282_Chart_Distribution.exe --auto=20 --mode=hardware --theme=paper
    _282_Chart_Distribution.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  DistributionForm in 'DistributionForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TDistributionForm, DemoForm);
  Application.Run;
end.
