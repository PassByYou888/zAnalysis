unit _281_Chart_TrendsForm;

{ Thin window of demo 281. All visual work lives in TDemoPage descendants and
  TChartDemoHost; the .lfm declares the GL surface and nothing else. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _281_Chart_TrendsPage;

type
  TTrendsForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  TrendsForm: TTrendsForm;

implementation

{$R *.lfm}

function TTrendsForm.CreatePage: TDemoPage;
begin
  Result := CreateTrendsPage;
end;

end.
