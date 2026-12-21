unit _649_CvTool_ThresholdModesForm;

{
  _649_CvTool_ThresholdModes - thin LCL form, the exact counterpart of the Delphi CV649Form.

  Ported from the FMX form of the same demo.  All behaviour lives in
  CvToolDemo.Surface, so every demo in the suite opens the identical window,
  uses the identical snapshot writer and reports through the identical status
  block.  This unit is pure wiring: it places the designed surface frame and
  hands it this demo's page factory.

  What changed: FMX's TForm.CreateNew workaround is gone.  It existed because
  streaming a TForm and showing it raised an access violation inside FMX on this
  toolchain; LCL streams forms normally, so the .lfm is a plain form and the
  surface frame is parented onto it.
}

{$MODE DELPHI}{$H+}

interface

uses
  Classes, SysUtils, Forms,
  CvToolDemo.Page, CvToolDemo.Surface,
  _649_CvTool_ThresholdModesPage;

type
  TCV649Form = class(TForm)
  private
    FSurface: TCVSurface;
  public
    { Creates the surface (which prepares the page) and runs it: automated
      modes exit, interactive mode enters the message loop. }
    procedure SetupDemo;
    destructor Destroy; override;
  end;

var
  DemoForm: TCV649Form;

implementation

{$R *.lfm}

procedure TCV649Form.SetupDemo;
begin
  FSurface := TCVSurface.Create(Self, @CreatePage);
  FSurface.Execute;
end;

destructor TCV649Form.Destroy;
begin
  FSurface.Free;
  FSurface := nil;
  inherited Destroy;
end;

end.