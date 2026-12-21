unit _282_Chart_DistributionForm;

{ Thin window of demo 282. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _282_Chart_DistributionPage;

type
  TDistributionForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  DistributionForm: TDistributionForm;

implementation

{$R *.lfm}

function TDistributionForm.CreatePage: TDemoPage;
begin
  Result := CreateDistributionPage;
end;

end.
