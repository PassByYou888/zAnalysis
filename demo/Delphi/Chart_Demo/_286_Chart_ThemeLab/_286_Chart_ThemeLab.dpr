program _286_Chart_ThemeLab;

{ Entry point of the theme laboratory: six semantic series, role bars, palette
  slices and a surface/contrast audit, all driven by the active theme. The page
  UI lives in ThemeLabForm.fmx.

  Interactive:
    T           cycle the 30 demo themes (all cards repaint together)
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _286_Chart_ThemeLab.exe --auto=20 --mode=hardware --theme=paper
    _286_Chart_ThemeLab.exe --mode=raster --theme=mono --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  ThemeLabForm in 'ThemeLabForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TThemeLabForm, DemoForm);
  Application.Run;
end.
