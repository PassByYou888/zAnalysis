program _645_CvTool_QrRobust;

{ CVTOOL demo - QR: blur, scale, quiet zone, noise

  Run it normally to inspect the page, or headless for acceptance:
    _645_CvTool_QrRobust.exe --snapshot=<dir>\_645_CvTool_QrRobust.png
    _645_CvTool_QrRobust.exe --shot=<dir>\_645_CvTool_QrRobust_ui.png --size=1440x900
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
  CV645Form in 'CV645Form.pas' {DemoForm};

{$R *.res}

var
  DemoForm: TCV645Form;

begin
  Application.Initialize;
  try
    DemoForm := TCV645Form.CreateNew(nil, 0);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.