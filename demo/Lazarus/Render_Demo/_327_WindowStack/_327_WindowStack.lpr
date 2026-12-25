program _327_WindowStack;

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms,
  _327_WindowStackForm;

var
  Demo: TForm;

begin
  Application.Initialize;
  Application.Title := '327_windowstack';
  Demo := CreateDemoForm(Application);
  Demo.Caption := 'Z UI 327  -  windows';
  Demo.Show;
  Application.Run;
end.
