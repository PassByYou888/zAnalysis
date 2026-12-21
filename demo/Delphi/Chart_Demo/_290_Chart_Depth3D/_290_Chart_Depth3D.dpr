program _290_Chart_Depth3D;

{ Entry point of the depth 3D gallery: a surface height field, a bars3d matrix
  of quarterly columns, four ribbon3d plans on a shared depth axis and a cloud3d
  point cloud with floor stems. The page UI lives in Depth3DForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _290_Chart_Depth3D.exe --auto=20 --mode=hardware --theme=paper
    _290_Chart_Depth3D.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  Depth3DForm in 'Depth3DForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TDepth3DForm, DemoForm);
  Application.Run;
end.
