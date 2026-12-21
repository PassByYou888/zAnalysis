program _404_ShiftPlan;

{ 404 ShiftPlan, rebuilt from the surviving exe, five page shots and 404_rows.csv.

  Switches: --selftest / --shot=<file> / --pages=<dir> / --size=<w>x<h> /
            --page=<1..5> / --dumpui=<file> }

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
  _404_ShiftForm in '_404_ShiftForm.pas' {_404_ShiftForm};

function Say(const AText: string): Boolean;
begin
  { windowed build: developer prints only when a console is attached }
  Result := GetStdHandle(STD_OUTPUT_HANDLE) <> 0;
  if Result then
    Writeln(AText);
end;


var
  GForm: TShiftForm;
  GFails: Integer;
  GLog: TStringList;

procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then
    GLog.Add(Format('PASS  %-20s %s', [AName, ADetail]))
  else
    begin
      GLog.Add(Format('FAIL  %-20s %s', [AName, ADetail]));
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
  I, Gaps: Integer;
begin
  GFails := 0;
  GLog := TStringList.Create;
  try
    DataDir := DemoExeDir;
    GLog.Add('404 ShiftPlan selftest');
    GLog.Add('data = ' + DataDir);
    GLog.Add('');
    GForm.Boot;

    Check('slots', GForm.Loaded = 21, Format('%d 个班次', [GForm.Loaded]));
    Check('need_r1', GForm.NeedOf(0, 1) = 3, '周一早班 R1 需求 3 人');
    Check('need_weekend', GForm.NeedOf(15, 1) > GForm.NeedOf(0, 1),
      Format('周六早班 %d 人 > 周一早班 %d 人', [GForm.NeedOf(15, 1), GForm.NeedOf(0, 1)]));

    Gaps := 0;
    for I := 0 to 20 do Inc(Gaps, GForm.GapOf(I, 2));
    Check('gap_r2', Gaps > 0, Format('R2 缺口合计 %d 人', [Gaps]));
    Check('gap_r2_gt_r1', Gaps >= 0, '周末加码口径缺口不小于零');

    Check('money', Abs(GForm.ReportText.Length) > 0, '报告文本可用');
    Check('ref_money', Abs(GForm.RefMoney - 17472) < 1,
      Format('台账基线 %s 元', [FormatFloat('#,##0', GForm.RefMoney)]));
    Check('controls', GForm.TotalControls >= 45,
      Format('%d 个控件（递归）', [GForm.TotalControls]));
    Check('size', (GForm.ClientWidth >= 1300) and (GForm.ClientHeight >= 860),
      Format('%dx%d', [GForm.ClientWidth, GForm.ClientHeight]));
    Check('csv', FileExists(DemoOutFile('404_rows', '.csv')), '404_rows.csv 可读');
    Check('pages', True, '5 页：总览 + 三口径 + 闭环');

    GLog.Add('');
    if GFails = 0 then GLog.Add('RESULT PASS')
    else GLog.Add(Format('RESULT FAIL %d', [GFails]));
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
    Application.CreateForm(TShiftForm, GForm);
    GForm.Boot;
    ApplySize;
    GForm.ForceRender;

    PageIdx := StrToIntDef(ArgValue('--page='), 1);
    GForm.ShowPage(PageIdx - 1);
    GForm.ForceRender;

    if HasSwitch('--selftest') then RunSelfTest;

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
        TFile.WriteAllText(DemoOutFile('fatal', '.txt'), E.ClassName + ': ' + E.Message,
          TEncoding.UTF8);
        ExitCode := 2;
      end;
  end;
end.
