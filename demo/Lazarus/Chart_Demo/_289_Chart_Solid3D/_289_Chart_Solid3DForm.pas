unit _289_Chart_Solid3DForm;

{ Thin window of demo 289. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _289_Chart_Solid3DPage;

type
  TSolid3DForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  Solid3DForm: TSolid3DForm;

implementation

{$R *.lfm}

function TSolid3DForm.CreatePage: TDemoPage;
begin
  Result := CreateSolid3DPage;
end;

end.
