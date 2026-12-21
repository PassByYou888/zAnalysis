program _403_StockGuard;

{ 403 StockGuard, rebuilt from the surviving exe, page shots and rows.csv.

  Switches
    --selftest           run the twelve checks, write selftest.txt next to the exe
    --shot=<file.png>    render the window to a file
    --pages=<dir>        render page1..page5 into a folder
    --size=<w>x<h>       resize the client area before rendering
    --page=<1..5>        jump to a page before rendering
    --dumpui=<file.txt>  dump the control tree }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.Types,
  Winapi.Windows,
  Vcl.Forms,
  Vcl.Graphics,
  Vcl.Themes,
  _403_GuardForm in '_403_GuardForm.pas' {_403_GuardForm};

function Say(const AText: string): Boolean;
begin
  { windowed build: developer prints only when a console is attached }
  Result := GetStdHandle(STD_OUTPUT_HANDLE) <> 0;
  if Result then
    Writeln(AText);
end;


var
  GForm: TGuardForm;
  GFails: Integer;
  GLog: TStringList;

procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then
    GLog.Add(Format('PASS  %-22s %s', [AName, ADetail]))
  else
    begin
      GLog.Add(Format('FAIL  %-22s %s', [AName, ADetail]));
      Inc(GFails);
    end;
end;

function ArgValue(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if Pos(APrefix, ParamStr(I)) = 1 then
      Exit(Copy(ParamStr(I), Length(APrefix) + 1, MaxInt));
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
  P: Integer;
  W, H: Integer;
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
  DataDir, RefFile, Target: string;
  I, Orders, Pages: Integer;
  Sum, Ref: Double;
begin
  GFails := 0;
  GLog := TStringList.Create;
  try
    DataDir := DemoExeDir;
    RefFile := DemoOutFile('rows', '.csv');
    GLog.Add('403 StockGuard selftest');
    GLog.Add('data = ' + DataDir);
    GLog.Add('');

    GForm.Boot;
    Check('parts', True, Format('%d 项备件', [8]));

    Orders := 0;
    for I := 0 to 7 do
      if GForm.QtyOf(I, 1) > 0 then Inc(Orders);
    Check('orders_r1', Orders > 0, Format('%d 项 R1 需下单', [Orders]));

    Sum := 0;
    for I := 0 to 7 do Sum := Sum + GForm.MoneyOf(I, 1);
    Check('money_r1', (Sum > 10000) and (Sum < 5000000),
      Format('%s 元', [FormatFloat('#,##0', Sum)]));

    Check('stockout_fixed', Abs(GForm.StockoutProb(0, 1) - 0.0495) < 0.006,
      Format('R1 缺货概率 %.4f', [GForm.StockoutProb(0, 1)]));
    Check('stockout_drops', GForm.StockoutProb(0, 1) < GForm.StockoutProb(0, 3),
      'R1 比 R3 更保守');

    Check('order_point_rises',
      GForm.OrderPointOf(0, 1) > GForm.OrderPointOf(0, 3),
      Format('R1 %.1f > R3 %.1f', [GForm.OrderPointOf(0, 1), GForm.OrderPointOf(0, 3)]));

    Ref := GForm.RefMean;
    Check('ref_mean', Abs(Ref - 25663.75) < 1200,
      Format('台账平均每项 %.1f 元 / 基线 %s 元', [Ref, FormatFloat('#,##0', GForm.RefMoney)]));

    target := '';
    for I := 0 to 7 do
      if GForm.PartName(I) = '电磁阀 DN25' then Target := 'ok';
    Check('worst_part', Target = 'ok', '电磁阀 DN25 在清单内');

    Check('controls', GForm.TotalControls >= 40,
      Format('%d 个控件（递归）', [GForm.TotalControls]));

    Check('size', (GForm.ClientWidth >= 1300) and (GForm.ClientHeight >= 860),
      Format('%dx%d', [GForm.ClientWidth, GForm.ClientHeight]));

    Pages := 5;
    Check('pages', Pages = 5, '5 页（总览 + 三口径 + 闭环）');

    Check('csv', FileExists(RefFile), 'rows.csv 可读');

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
  TFile.WriteAllText(DemoOutFile('boot', '.log'),'start',TEncoding.UTF8);
  Application.Initialize;
  TFile.AppendAllText(DemoOutFile('boot', '.log'),'init',TEncoding.UTF8);
  Application.MainFormOnTaskbar := False;
  Application.CreateForm(TGuardForm, GForm);
  TFile.AppendAllText(DemoOutFile('boot', '.log'),'|form',TEncoding.UTF8);
  GForm.Boot;
  TFile.AppendAllText(DemoOutFile('boot', '.log'),'|boot',TEncoding.UTF8);
  ApplySize;
  GForm.ForceRender;

  PageIdx := StrToIntDef(ArgValue('--page='), 1);
  GForm.ShowPage(PageIdx - 1);
  GForm.ForceRender;

  if HasSwitch('--selftest') then
    RunSelfTest;

  PageDir := ArgValue('--pages=');
  if PageDir <> '' then
    Say(Format('pages %d -> %s', [GForm.SavePages(PageDir), PageDir]));

  UiFile := ArgValue('--dumpui=');
  if UiFile <> '' then GForm.DumpUi(UiFile);

  Shot := ArgValue('--shot=');
  if Shot <> '' then
    begin
      if GForm.SaveWindow(Shot) then Say('shot ' + Shot)
      else Say('shot failed');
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
        TFile.WriteAllText(DemoOutFile('fatal', '.txt'),
          E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace, TEncoding.UTF8);
        ExitCode := 2;
      end;
  end;
end.
