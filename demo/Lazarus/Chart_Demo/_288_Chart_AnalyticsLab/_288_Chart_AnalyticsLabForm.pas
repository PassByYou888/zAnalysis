unit _288_Chart_AnalyticsLabForm;

{ Thin window of demo 288. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _288_Chart_AnalyticsLabPage;

type
  TAnalyticsLabForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  AnalyticsLabForm: TAnalyticsLabForm;

implementation

{$R *.lfm}

function TAnalyticsLabForm.CreatePage: TDemoPage;
begin
  Result := CreateAnalyticsLabPage;
end;

end.
