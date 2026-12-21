program _674_CvTool_HomographyFit;

{ CVTOOL demo - Homography fit: points, outliers, degeneracy

  Run it normally to inspect the page, or headless for acceptance:
    _674_CvTool_HomographyFit.exe --snapshot=<dir>\_674_CvTool_HomographyFit.png
    _674_CvTool_HomographyFit.exe --shot=<dir>\_674_CvTool_HomographyFit_ui.png --size=1440x900
  The snapshot writes a matching .log with the page status block and exits with
  0 on success / 1 on a page error.

  The form is built with CreateNew instead of Application.CreateForm: on this
  toolchain streaming the .fmx and then showing it raises an EAccessViolation
  inside FMX on the first Show.  The .fmx resource is still shipped so the
  project opens normally in the IDE; only the automated entry point constructs
  the instance itself.  Same workaround as the Learn demos of this suite. }

uses
  System.SysUtils,
  System.StartUpCopy,
  FMX.Forms,
  CvToolDemo.Kit,
  CV674Form in 'CV674Form.pas' {DemoForm};

{$R *.res}

var
  DemoForm: TCV674Form;

begin
  Application.Initialize;
  try
    DemoForm := TCV674Form.CreateNew(nil, 0);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.