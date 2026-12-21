program _291_Chart_Effects2D;

{ Entry point of the 2D effect gallery: a waterfall bridge, dumbbell ranges, a
  bullet with qualitative bands, a radar scorecard, a symmetric streamgraph and
  a treemap. The page UI lives in Effects2DForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _291_Chart_Effects2D.exe --auto=20 --mode=hardware --theme=paper
    _291_Chart_Effects2D.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Effects2DForm in 'Effects2DForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TEffects2DForm, DemoForm);
  Application.Run;
end.
