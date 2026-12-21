unit CV639Form;

{ Thin FMX form.  All behaviour lives in CvToolDemo.Surface, so every demo in
  the suite opens the identical window, uses the identical snapshot writer and
  reports through the identical status block.  This unit is pure wiring. }

interface

uses
  System.SysUtils, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms,
  CvToolDemo.Page, CvToolDemo.Surface,
  CV639Page;

type
  TCV639Form = class(TForm)
  private
    FSurface: TCVSurface;
  public
    { Creates the surface (which prepares the page) and runs it: automated
      modes exit, interactive mode enters the message loop. }
    procedure SetupDemo;
    destructor Destroy; override;
  end;

var
  DemoForm: TCV639Form;

implementation

{$R *.fmx}

procedure TCV639Form.SetupDemo;
begin
  FSurface := TCVSurface.Create(Self, CreatePage);
  FSurface.Execute;
end;

destructor TCV639Form.Destroy;
begin
  FSurface.Free;
  FSurface := nil;
  inherited Destroy;
end;

end.