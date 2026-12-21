unit _280_Chart_OverviewForm;

{ Thin window of demo 280. All visual work lives in TDemoPage descendants and
  TChartDemoHost; keeping the form this small makes it obvious that every demo
  uses the identical host, and therefore the identical raster/hardware switch.

  The GL surface itself is declared in the .lfm, not created in code: the window
  stays designed, and the host only binds behaviour to the components the form
  already owns. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _280_Chart_OverviewPage;

type
  TOverviewForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  OverviewForm: TOverviewForm;

implementation

{$R *.lfm}

function TOverviewForm.CreatePage: TDemoPage;
begin
  Result := CreateOverviewPage;
end;

end.
