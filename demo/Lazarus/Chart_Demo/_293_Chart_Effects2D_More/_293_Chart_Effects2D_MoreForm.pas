unit _293_Chart_Effects2D_MoreForm;

{ Thin window of demo 293. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _293_Chart_Effects2D_MorePage;

type
  TEffects2DMoreForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Effects2DMoreForm: TEffects2DMoreForm;

implementation

{$R *.lfm}

function TEffects2DMoreForm.CreatePage: TDemoPage;
begin
  Result := CreateEffects2DMorePage;
end;

end.
