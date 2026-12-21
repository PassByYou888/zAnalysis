unit _285_Chart_DashboardForm;

{ Thin window of demo 285. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _285_Chart_DashboardPage;

type
  TDashboardForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  DashboardForm: TDashboardForm;

implementation

{$R *.lfm}

function TDashboardForm.CreatePage: TDemoPage;
begin
  Result := CreateDashboardPage;
end;

end.
