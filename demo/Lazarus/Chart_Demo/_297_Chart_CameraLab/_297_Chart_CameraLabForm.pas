unit _297_Chart_CameraLabForm;

{ Thin window of demo 297. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _297_Chart_CameraLabPage;

type
  TCameraLabForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  CameraLabForm: TCameraLabForm;

implementation

{$R *.lfm}

function TCameraLabForm.CreatePage: TDemoPage;
begin
  Result := CreateCameraLabPage;
end;

end.