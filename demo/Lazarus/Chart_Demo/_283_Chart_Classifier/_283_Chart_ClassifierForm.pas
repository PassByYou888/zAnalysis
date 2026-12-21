unit _283_Chart_ClassifierForm;

{ Thin window of demo 283. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _283_Chart_ClassifierPage;

type
  TClassifierForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  ClassifierForm: TClassifierForm;

implementation

{$R *.lfm}

function TClassifierForm.CreatePage: TDemoPage;
begin
  Result := CreateClassifierPage;
end;

end.
