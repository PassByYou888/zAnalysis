program _295_Chart_Effects3D_More;

{ Chart_Demo 295 - 3D Effect Gallery II (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _295_Chart_Effects3D_More_data.json in the executable folder (created on
  first run), and closing the window writes
  _295_Chart_Effects3D_More_run.log plus
  _295_Chart_Effects3D_More_screen.png into that same folder.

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
  _295_Chart_Effects3D_MoreForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 295 Effects3DMore';
  Application.CreateForm(TEffects3DMoreForm, Effects3DMoreForm);
  Application.Run;
end.
