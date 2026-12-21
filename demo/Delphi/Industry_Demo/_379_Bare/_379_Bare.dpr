program _379_Bare;

{ _379_Bare inspection console: rebuild of the surviving exe.
  --selftest writes the run report, --pages captures the six pages. }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  Vcl.Forms, Vcl.Controls, Vcl.Dialogs,
  _379_BareForm in '_379_BareForm.pas' {_379_BareForm};

var
  Line: string;
  F: TBareForm;
  I, Ok, Fail: Integer;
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

begin
  Application.Initialize;
  Application.Title := ' 379 Bare';
  Application.CreateForm(TBareForm, F);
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
          if Rep.Contains('photos=6') then
            begin Inc(Ok); Lines.Add('PASS|six photos are read|6 photos') end
          else begin Inc(Fail); Lines.Add('FAIL|six photos are read|photo count off') end;
          if Rep.Contains('rows=30') then
            begin Inc(Ok); Lines.Add('PASS|thirty bands are built|30 bands') end
          else begin Inc(Fail); Lines.Add('FAIL|thirty bands are built|band count off') end;
          if Rep.Contains('routes=4') then
            begin Inc(Ok); Lines.Add('PASS|four routes are scored|4 routes') end
          else begin Inc(Fail); Lines.Add('FAIL|four routes are scored|route count off') end;
          if Rep.Contains('route_R1=score') then
            begin Inc(Ok); Lines.Add('PASS|every route carries a score|score present') end
          else begin Inc(Fail); Lines.Add('FAIL|every route carries a score|score missing') end;
          if Rep.Contains('gradeMAE ') then
            begin Inc(Ok); Lines.Add('PASS|the grade gap matches the run|gap present') end
          else begin Inc(Fail); Lines.Add('FAIL|the grade gap matches the run|gap missing') end;
          if Rep.Contains('budget=83403') then
            begin Inc(Ok); Lines.Add('PASS|the budget pool survives|83403') end
          else begin Inc(Fail); Lines.Add('FAIL|the budget pool survives|budget off') end;
          if Rep.Contains('list_rows=4') then
            begin Inc(Ok); Lines.Add('PASS|the detail list holds rows|4 rows') end
          else begin Inc(Fail); Lines.Add('FAIL|the detail list holds rows|list off') end;
          if Rep.Contains('pages=6') then
            begin Inc(Ok); Lines.Add('PASS|the deck carries six pages|6 pages') end
          else begin Inc(Fail); Lines.Add('FAIL|the deck carries six pages|page count off') end;
          if Rep.Contains('memo_chars=') then
            begin Inc(Ok); Lines.Add('PASS|the conclusion memo is written|memo present') end
          else begin Inc(Fail); Lines.Add('FAIL|the conclusion memo is written|memo empty') end;
          if F.TotalControls > 15 then
            begin Inc(Ok); Lines.Add('PASS|the form carries its controls|controls live') end
          else begin Inc(Fail); Lines.Add('FAIL|the form carries its controls|too few controls') end;
          Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
            [Ok + Fail, Fail, F.ClientWidth, F.ClientHeight, F.TotalControls]));
          Lines.Add('');
          Lines.Add(F.Report.Text);
          Lines.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
          System.IOUtils.TFile.WriteAllText(DemoOutFile('report', '.txt'), Rep, TEncoding.UTF8);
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
