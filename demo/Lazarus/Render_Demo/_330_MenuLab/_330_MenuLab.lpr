program _330_MenuLab;

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms,
  _330_MenuLabForm;

var
  Demo: TForm;

begin
  Application.Initialize;
  Application.Title := '330_menulab';
  Demo := CreateDemoForm(Application);
  Demo.Caption := 'Z UI 330  -  menus';
  Demo.Show;
  Application.Run;
end.
