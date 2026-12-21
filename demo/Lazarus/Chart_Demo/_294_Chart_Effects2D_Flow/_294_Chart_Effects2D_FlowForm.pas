unit _294_Chart_Effects2D_FlowForm;

{ Thin window of demo 294. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _294_Chart_Effects2D_FlowPage;

type
  TEffects2DFlowForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Effects2DFlowForm: TEffects2DFlowForm;

implementation

{$R *.lfm}

function TEffects2DFlowForm.CreatePage: TDemoPage;
begin
  Result := CreateEffects2DFlowPage;
end;

end.
