unit _287_Chart_StressLabForm;

{ Thin window of demo 287. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _287_Chart_StressLabPage;

type
  TStressLabForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  StressLabForm: TStressLabForm;

implementation

{$R *.lfm}

function TStressLabForm.CreatePage: TDemoPage;
begin
  Result := CreateStressLabPage;
end;

end.
