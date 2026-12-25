program _326_UIKitchen;

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms, SysUtils,
  _326_UIKitchenForm;

var
  Demo: TForm;

var f: TextFile;
begin
  AssignFile(f, 'C:\Temp\zui_debug.txt'); Rewrite(f); WriteLn(f, 'start'); Flush(f);
  Application.Initialize;
  Application.Title := '326_uikitchen';
  try
    Demo := CreateDemoForm(Application);
    WriteLn(f, 'created ok=' + BoolToStr(Demo <> nil, True)); Flush(f);
  except on E: Exception do begin WriteLn(f, 'ERR ' + E.ClassName + ': ' + E.Message); Flush(f); Exit; end;
  end;
  Demo.Caption := 'Z UI 326  -  control set';
  WriteLn(f, 'before show'); Flush(f);
  Demo.Show;
  WriteLn(f, 'after show'); Flush(f);
  Application.Run;
end.

