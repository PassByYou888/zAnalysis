program _332_ItemList;

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms,
  _332_ItemListForm;

var
  Demo: TForm;

begin
  Application.Initialize;
  Application.Title := '332_itemlist';
  Demo := CreateDemoForm(Application);
  Demo.Caption := 'Z UI 332  -  item list and picture';
  Demo.Show;
  Application.Run;
end.
