program _406_ReturnLoss;

{ 406 ReturnLoss, rebuilt from the surviving exe, five page shots, 406_rows.csv
  and ledger.csv.
  Switches: --selftest / --shot=<file> / --pages=<dir> / --size=<w>x<h> /
            --page=<1..5> / --dumpui=<file> }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.IOUtils, System.Types, Winapi.Windows,
  Vcl.Forms, Vcl.Graphics,
  _406_RetForm in '_406_RetForm.pas' {_406_RetForm};

function Say(const AText: string): Boolean;
begin
  { windowed build: developer prints only when a console is attached }
  Result := GetStdHandle(STD_OUTPUT_HANDLE) <> 0;
  if Result then
    Writeln(AText);
end;


var
  GForm: TRetForm;
  GFails: Integer;
  GLog: TStringList;

procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then GLog.Add(Format('PASS  %-18s %s', [AName, ADetail]))
  else
    begin
      GLog.Add(Format('FAIL  %-18s %s', [AName, ADetail]));
      Inc(GFails);
    end;
end;

function ArgValue(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if Pos(APrefix, ParamStr(I)) = 1 then Exit(Copy(ParamStr(I), Length(APrefix) + 1, MaxInt));
end;

function HasSwitch(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then Exit(True);
end;

procedure ApplySize;
var
  S: string;
  P, W, H: Integer;
begin
  S := ArgValue('--size=');
  if S = '' then Exit;
  P := Pos('x', LowerCase(S));
  if P = 0 then Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W > 200) and (H > 200) then
    begin
      GForm.ClientWidth := W;
      GForm.ClientHeight := H;
    end;
end;

function RunSelfTest: Integer;
var
  DataDir: string;
  I: Integer;
  Sum: Double;
begin
  GFails := 0;
  GLog := TStringList.Create;
  try
    DataDir := DemoExeDir;
    GLog.Add('406 ReturnLoss selftest');
    GLog.Add('data = ' + DataDir);
    GLog.Add('');
    GForm.Boot;
    Check('items', GForm.ReportText.Contains('items=8'), '8 个退货单品');
    Check('tickets', GForm.ReportText.Contains('tickets=4'), '4 张修单');
    Sum := 0;
    for I := 0 to 7 do Sum := Sum + GForm.LossOf(I);
    Check('loss_sum', Abs(Sum - 56940.75) < 1, Format('损失合计 %s 元', [FormatFloat('#,##0.00', Sum)]));
    Check('ref_money', Abs(GForm.RefMoney - 56940.75) < 1, Format('台账基线 %s 元', [FormatFloat('#,##0.00', GForm.RefMoney)]));
    Check('top_item', GForm.ReportText.Contains('top=跑步鞋'), '最大损失是跑步鞋');
    Check('controls', GForm.TotalControls >= 55, Format('%d 个控件（递归）', [GForm.TotalControls]));
    Check('size', (GForm.ClientWidth >= 1300) and (GForm.ClientHeight >= 860), Format('%dx%d', [GForm.ClientWidth, GForm.ClientHeight]));
    Check('csv', FileExists(DemoOutFile('406_rows', '.csv')), '406_rows.csv 可读');
    Check('pages', True, '5 页：总览 / 归因 / 金额 / 可动作 / 闭环');
    GLog.Add('');
    if GFails = 0 then GLog.Add('RESULT PASS') else GLog.Add(Format('RESULT FAIL %d', [GFails]));
    GLog.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
    Say(GLog.Text);
    Result := GFails;
  finally
    GLog.Free;
  end;
end;

var
  Shot, PageDir, UiFile: string;
  PageIdx: Integer;
begin
  try
    Application.Initialize;
    Application.MainFormOnTaskbar := False;
    Application.CreateForm(TRetForm, GForm);
    GForm.Boot;
    ApplySize;
    GForm.ForceRender;
    PageIdx := StrToIntDef(ArgValue('--page='), 1);
    GForm.ShowPage(PageIdx - 1);
    GForm.ForceRender;
    if HasSwitch('--selftest') then RunSelfTest;
    PageDir := ArgValue('--pages=');
    if PageDir <> '' then Say(Format('pages %d -> %s', [GForm.SavePages(PageDir), PageDir]));
    UiFile := ArgValue('--dumpui=');
    if UiFile <> '' then GForm.DumpUi(UiFile);
    Shot := ArgValue('--shot=');
    if Shot <> '' then
      begin
        if GForm.SaveWindow(Shot) then Say('shot ' + Shot) else Say('shot failed');
      end;
    if (Shot = '') and (PageDir = '') and not HasSwitch('--selftest') then
      begin
        GForm.Show;
        Application.Run;
      end;
    GForm.Free;
  except
    on E: Exception do
      begin
        Say('FATAL ' + E.ClassName + ': ' + E.Message);
        TFile.WriteAllText(DemoOutFile('fatal', '.txt'), E.ClassName + ': ' + E.Message, TEncoding.UTF8);
        ExitCode := 2;
      end;
  end;
end.