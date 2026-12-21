program _293_Chart_Effects2D_More;

{ Entry point of the second 2D effect gallery: violin distributions, a sankey of
  acquisition flows, a two level sunburst and a conversion funnel. The page UI
  lives in Effects2DMoreForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _293_Chart_Effects2D_More.exe --auto=20 --mode=hardware --theme=paper
    _293_Chart_Effects2D_More.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Effects2DMoreForm in 'Effects2DMoreForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TEffects2DMoreForm, DemoForm);
  Application.Run;
end.
