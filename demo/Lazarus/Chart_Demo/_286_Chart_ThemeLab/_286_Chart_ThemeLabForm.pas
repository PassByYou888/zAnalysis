unit _286_Chart_ThemeLabForm;

{ Thin window of demo 286. The .lfm declares the GL surface; the host binds
  behaviour; this unit only names the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  ChartDemo.Base, ChartDemo.Host, _286_Chart_ThemeLabPage;

type
  TThemeLabForm = class(TChartDemoForm)
  public
    function CreatePage: TDemoPage; override;
  end;

var
  ThemeLabForm: TThemeLabForm;

implementation

{$R *.lfm}

function TThemeLabForm.CreatePage: TDemoPage;
begin
  Result := CreateThemeLabPage;
end;

end.
