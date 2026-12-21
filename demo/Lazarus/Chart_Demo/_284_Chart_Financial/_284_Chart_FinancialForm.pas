unit _284_Chart_FinancialForm;

{ Thin window of demo 284. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _284_Chart_FinancialPage;

type
  TFinancialForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  FinancialForm: TFinancialForm;

implementation

{$R *.lfm}

function TFinancialForm.CreatePage: TDemoPage;
begin
  Result := CreateFinancialPage;
end;

end.
