unit _291_Chart_Effects2DForm;

{ Thin window of demo 291. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _291_Chart_Effects2DPage;

type
  TEffects2DForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Effects2DForm: TEffects2DForm;

implementation

{$R *.lfm}

function TEffects2DForm.CreatePage: TDemoPage;
begin
  Result := CreateEffects2DPage;
end;

end.
