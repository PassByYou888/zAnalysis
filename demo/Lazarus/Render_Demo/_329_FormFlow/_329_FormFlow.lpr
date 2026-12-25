program _329_FormFlow;

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms,
  _329_FormFlowForm;

var
  Demo: TForm;

begin
  Application.Initialize;
  Application.Title := '329_formflow';
  Demo := CreateDemoForm(Application);
  Demo.Caption := 'Z UI 329  -  form flow';
  Demo.Show;
  Application.Run;
end.
