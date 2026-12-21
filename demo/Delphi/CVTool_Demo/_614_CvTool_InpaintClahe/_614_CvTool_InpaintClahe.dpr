program _614_CvTool_InpaintClahe;

{ CVTOOL demo - Inpaint and CLAHE

  Run it normally to inspect the page, or headless for acceptance:
    _614_CvTool_InpaintClahe.exe --snapshot=<dir>\_614_CvTool_InpaintClahe.png
    _614_CvTool_InpaintClahe.exe --shot=<dir>\_614_CvTool_InpaintClahe_ui.png --size=1440x900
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
  CV614Form in 'CV614Form.pas' {DemoForm};

{$R *.res}

var
  DemoForm: TCV614Form;

begin
  Application.Initialize;
  try
    DemoForm := TCV614Form.CreateNew(nil, 0);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.