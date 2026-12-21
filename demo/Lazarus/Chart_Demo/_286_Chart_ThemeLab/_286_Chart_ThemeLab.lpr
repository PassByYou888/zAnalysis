program _286_Chart_ThemeLab;

{ Chart_Demo 286 - Theme Laboratory (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _286_Chart_ThemeLab_data.json in the executable folder (created on first
  run), and closing the window writes _286_Chart_ThemeLab_run.log plus
  _286_Chart_ThemeLab_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit.
  Command line:
    --auto=<frames>  --mode=raster|hardware  --theme=<name>  --no-shot }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms,
  ChartDemo.Host,
  _286_Chart_ThemeLabForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 286 ThemeLab';
  Application.CreateForm(TThemeLabForm, ThemeLabForm);
  Application.Run;
end.
