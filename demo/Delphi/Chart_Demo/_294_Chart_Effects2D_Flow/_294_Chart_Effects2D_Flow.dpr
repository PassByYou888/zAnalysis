program _294_Chart_Effects2D_Flow;

{ Entry point of the third 2D effect gallery: a rank bump board, a beeswarm, a
  hexbin density field and a parallel axis profile set. The page UI lives in
  Effects2DFlowForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _294_Chart_Effects2D_Flow.exe --auto=20 --mode=hardware --theme=paper
    _294_Chart_Effects2D_Flow.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Effects2DFlowForm in 'Effects2DFlowForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TEffects2DFlowForm, DemoForm);
  Application.Run;
end.
