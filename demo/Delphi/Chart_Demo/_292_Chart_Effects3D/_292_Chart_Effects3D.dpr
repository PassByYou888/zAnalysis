program _292_Chart_Effects3D;

{ Entry point of the 3D effect gallery: a mesh3d wireframe terrain, contour3d
  terraces, ridge3d density slices and a gauge3d dial bank. The page UI lives in
  Effects3DForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _292_Chart_Effects3D.exe --auto=20 --mode=hardware --theme=paper
    _292_Chart_Effects3D.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Effects3DForm in 'Effects3DForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TEffects3DForm, DemoForm);
  Application.Run;
end.
