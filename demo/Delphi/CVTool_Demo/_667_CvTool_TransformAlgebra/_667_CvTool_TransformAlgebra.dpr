program _667_CvTool_TransformAlgebra;

{ CVTOOL demo - Affine algebra: order, pivot, inverse

  Run it normally to inspect the page, or headless for acceptance:
    _667_CvTool_TransformAlgebra.exe --snapshot=<dir>\_667_CvTool_TransformAlgebra.png
    _667_CvTool_TransformAlgebra.exe --shot=<dir>\_667_CvTool_TransformAlgebra_ui.png --size=1440x900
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
  CV667Form in 'CV667Form.pas' {DemoForm};

{$R *.res}

var
  DemoForm: TCV667Form;

begin
  Application.Initialize;
  try
    DemoForm := TCV667Form.CreateNew(nil, 0);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.