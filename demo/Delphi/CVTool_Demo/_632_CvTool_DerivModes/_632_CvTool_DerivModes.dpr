program _632_CvTool_DerivModes;

{ CVTOOL demo - Derivative kernels, threshold modes, undistortion

  Run it normally to inspect the page, or headless for acceptance:
    _632_CvTool_DerivModes.exe --snapshot=<dir>\_632_CvTool_DerivModes.png
    _632_CvTool_DerivModes.exe --shot=<dir>\_632_CvTool_DerivModes_ui.png --size=1440x900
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
  CV632Form in 'CV632Form.pas' {DemoForm};

{$R *.res}

var
  DemoForm: TCV632Form;

begin
  Application.Initialize;
  try
    DemoForm := TCV632Form.CreateNew(nil, 0);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.