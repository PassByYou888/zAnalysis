unit _295_Chart_Effects3D_MoreForm;

{ Thin window of demo 295. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _295_Chart_Effects3D_MorePage;

type
  TEffects3DMoreForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Effects3DMoreForm: TEffects3DMoreForm;

implementation

{$R *.lfm}

function TEffects3DMoreForm.CreatePage: TDemoPage;
begin
  Result := CreateEffects3DMorePage;
end;

end.
