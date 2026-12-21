unit _292_Chart_Effects3DForm;

{ Thin window of demo 292. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _292_Chart_Effects3DPage;

type
  TEffects3DForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Effects3DForm: TEffects3DForm;

implementation

{$R *.lfm}

function TEffects3DForm.CreatePage: TDemoPage;
begin
  Result := CreateEffects3DPage;
end;

end.
