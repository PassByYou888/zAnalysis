program _295_Chart_Effects3D_More;

{ Chart_Demo 295 - 3D effect gallery II.

  Self contained by design: the only file read at startup is
  _295_Chart_Effects3D_More_data.json in the executable folder (created on
  first run), and closing the window writes _295_Chart_Effects3D_More_run.log
  plus _295_Chart_Effects3D_More_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit. The raster and hardware backends share the same
  projection geometry.
  Command line (used by the automated suite check):
    --auto=<frames>             close after N painted frames
    --mode=raster|hardware      choose the render path
    --theme=<name>              start with a specific palette
    --no-shot                   skip the exit screenshot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Effects3DMoreForm in 'Effects3DMoreForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TEffects3DMoreForm, DemoForm);
  Application.Run;
end.
