program _442_BrushedSteel;

{ 435 quarter-point console: rebuild of the surviving exe.
  --selftest writes the run report, --pages captures every page of the deck. }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  Vcl.Forms, Vcl.Controls, Vcl.Dialogs,
  InspCore,
  _442_GradeForm in '_442_GradeForm.pas' {_442_GradeForm};

var
  F: TGradeForm;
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
  Application.Title := '442 brushed';
  Application.CreateForm(TGradeForm, F);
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
          Note(Rep.Contains('photos=6'), 'every sheet is read', 'photos=6');
          Note(Rep.Contains('fovs=216'), 'every sheet gives a full grid', '216 fields');
          Note(Rep.Contains('routes=8'), 'the readings of the lot are kept', 'routes=8');
          Note(Rep.Contains('pages=10'), 'the deck carries its pages', 'pages=10');
          Note(Rep.Contains('per100='), 'the quarter-point roll-up exists', 'per100');
          Note(Rep.Contains('worst=') and not Rep.Contains('worst=-'), 'a worst sheet is named', 'worst');
          Note(Rep.Contains('fail='), 'the fixed cut finds something', 'fail');
          Note(Rep.Contains('memo_chars=') and (Length(F.memoConc.Text) > 50),
            'the conclusion memo is written', 'memo');
          Note(F.TotalControls > 35, 'the form carries its controls',
            IntToStr(F.TotalControls) + ' controls');
          { The deck keeps its design width; a desktop shorter than the design
            box trims the page canvas, and the painters reflow inside it. }
          F.FitShell;
          Note((F.ClientWidth = 1600) and (F.PageCanvasH >= 520),
            'the shell keeps the deck width and a usable page canvas',
            Format('%dx%d canvas %d', [F.ClientWidth, F.ClientHeight,
              F.PageCanvasH]));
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
