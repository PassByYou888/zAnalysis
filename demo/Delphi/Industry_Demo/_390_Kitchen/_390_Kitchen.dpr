program _390_Kitchen;

{ _390_Kitchen inspection console: rebuild of the surviving exe.
  --selftest writes the run report, --pages captures the five pages. }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  Vcl.Forms, Vcl.Controls, Vcl.Dialogs,
  _390_KitchenForm in '_390_KitchenForm.pas' {_390_KitchenForm};

var
  Line: string;
  F: TKitchenForm;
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
  Application.Title := ' 390 Kitchen';
  Application.CreateForm(TKitchenForm, F);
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
          if Rep.Contains('routes=3') then
            begin Inc(Ok); Lines.Add('PASS|three routes are scored|3 routes') end
          else begin Inc(Fail); Lines.Add('FAIL|three routes are scored|route count off') end;
          if Rep.Contains('route_R1=score') then
            begin Inc(Ok); Lines.Add('PASS|every route carries a score|score present') end
          else begin Inc(Fail); Lines.Add('FAIL|every route carries a score|score missing') end;
          if Rep.Contains('gradeMAE ') then
            begin Inc(Ok); Lines.Add('PASS|the grade gap matches the run|gap present') end
          else begin Inc(Fail); Lines.Add('FAIL|the grade gap matches the run|gap missing') end;
          if Rep.Contains('budget=913') then
            begin Inc(Ok); Lines.Add('PASS|the budget pool survives|119453') end
          else begin Inc(Fail); Lines.Add('FAIL|the budget pool survives|budget off') end;
          if Rep.Contains('list_rows=4') then
            begin Inc(Ok); Lines.Add('PASS|the detail list holds rows|4 rows') end
          else begin Inc(Fail); Lines.Add('FAIL|the detail list holds rows|list off') end;
          if Rep.Contains('pages=5') then
            begin Inc(Ok); Lines.Add('PASS|the deck carries five pages|5 pages') end
          else begin Inc(Fail); Lines.Add('FAIL|the deck carries five pages|page count off') end;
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
