unit _290_Chart_Depth3DForm;

{ Thin window of demo 290. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _290_Chart_Depth3DPage;

type
  TDepth3DForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Depth3DForm: TDepth3DForm;

implementation

{$R *.lfm}

function TDepth3DForm.CreatePage: TDemoPage;
begin
  Result := CreateDepth3DPage;
end;

end.
