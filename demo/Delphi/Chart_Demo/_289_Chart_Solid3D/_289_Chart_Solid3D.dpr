program _289_Chart_Solid3D;

{ Entry point of the solid 3D gallery: grouped bar3d solids, a pie3d donut,
  two area3d ribbons on an explicit base and a scatter3d cloud with contact
  shadows. The page UI lives in Solid3DForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _289_Chart_Solid3D.exe --auto=20 --mode=hardware --theme=nord
    _289_Chart_Solid3D.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Solid3DForm in 'Solid3DForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TSolid3DForm, DemoForm);
  Application.Run;
end.
