program _393_LlmPlan;

{ 393 model-shift console: real VCL shell over the surviving plan run.
  --selftest writes the run report, --pages captures the four pages. }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  Vcl.Forms, Vcl.Controls, Vcl.Dialogs,
  _393_LlmForm in '_393_LlmForm.pas' {_393_LlmForm};

var
  F: TLlmForm;
  Ok, Fail: Integer;
  OutDir: string;
  Lines: TStringList;
  Rep: string;

function ArgOf(const AName: string): Boolean;
var
  K: Integer;
begin
  Result := False;
  for K := 1 to ParamCount do
    if SameText(ParamStr(K), AName) then Exit(True);
end;

procedure Note(const APass: Boolean; const AText, ADetail: string);
begin
  if APass then
    begin
      Inc(Ok);
      Lines.Add('PASS|' + AText + '|' + ADetail);
    end
  else
    begin
      Inc(Fail);
      Lines.Add('FAIL|' + AText + '|' + ADetail);
    end;
end;

begin
  Application.Initialize;
  Application.Title := '393 llmplan';
  Application.CreateForm(TLlmForm, F);
  { Every file a run produces sits beside the executable. }
  OutDir := DemoExeDir;
  try
    if ArgOf('--selftest') then
      begin
        Ok := 0;
        Fail := 0;
        Lines := TStringList.Create;
        try
          Application.ProcessMessages;
          Rep := F.ReportText;
          Note(Rep.Contains('tiers=4'), 'four price tiers are loaded', 'tiers=4');
          Note(Rep.Contains('pages=4'), 'the deck carries four pages', 'pages=4');
          Note(Rep.Contains('budget=500'), 'the monthly budget is exact', '500');
          Note(Rep.Contains('plan_price=0.99'), 'the blended price is kept', '0.99');
          Note(Rep.Contains('achieved_q=6.970'), 'the quality target is met', '6.970');
          Note(Rep.Contains('cache_saving=0.122'), 'the cache saving is reported', '0.122');
          Note(Rep.Contains('rank=2'), 'the plan rank is kept', 'rank=2');
          Note(Rep.Contains('tier=Doubao'), 'every tier carries its numbers', 'tier rows');
          Note(Rep.Contains('memo_chars=') and (Length(F.memoConc.Text) > 60),
            'the conclusion memo is written', 'memo');
          Note(F.TotalControls > 25, 'the form carries its controls',
            IntToStr(F.TotalControls) + ' controls');
          Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
            [Ok + Fail, Fail, F.ClientWidth, F.ClientHeight, F.TotalControls]));
          Lines.Add('');
          Lines.Add(Rep);
          Lines.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
          TFile.WriteAllText(DemoOutFile('report', '.txt'), Rep, TEncoding.UTF8);
          F.DumpUi(DemoOutFile('ui_tree', '.txt'));
        finally
          Lines.Free;
        end;
        Halt(0);
      end;
    if ArgOf('--pages') then
      begin
        F.Show;
        F.WindowState := wsNormal;
        F.Left := 0;
        F.Top := 0;
        Application.ProcessMessages;
        Sleep(500);
        F.SavePages(DemoOutFile('', ''));
        Halt(0);
      end;
    Application.Run;
  finally
    F.Free;
  end;
end.
