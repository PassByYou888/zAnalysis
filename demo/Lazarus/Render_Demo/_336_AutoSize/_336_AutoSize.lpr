program _336_AutoSize;

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms,
  _336_AutoSizeForm;

var
  Demo: TForm;

begin
  Application.Initialize;
  Application.Title := '336_autosize';
  Demo := CreateDemoForm(Application);
  Demo.Caption := 'Z UI 336  -  auto size and ellipsis';
  Demo.Show;
  Application.Run;
end.
