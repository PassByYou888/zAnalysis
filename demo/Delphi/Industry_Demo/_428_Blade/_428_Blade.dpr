program _428_Blade;

{ 432 shelf-life console: rebuild of the surviving exe.
  --selftest writes the run report, --pages captures the five pages. }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  Vcl.Forms, Vcl.Controls, Vcl.Dialogs,
  _428_StockForm in '_428_StockForm.pas' {_428_StockForm};

var
  F: TStockForm;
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

procedure Step(const S: string);
begin
  TFile.AppendAllText(DemoOutFile('steps', '.txt'), S + sLineBreak, TEncoding.UTF8);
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
  TFile.WriteAllText(DemoOutFile('args_debug', '.txt'),
    Format('count=%d a1=%s', [ParamCount, ParamStr(1)]), TEncoding.UTF8);
  Step('start');
  Application.Initialize;
  Application.Title := '428 blade';
  Step('init');
  try
    Application.CreateForm(TStockForm, F);
  except
    on E: Exception do
      begin
        TFile.WriteAllText(DemoOutFile('boot_err', '.txt'), E.ClassName + ': ' + E.Message, TEncoding.UTF8);
        Halt(2);
      end;
  end;
  Step('form');
  { Every file a run produces sits beside the executable. }
  OutDir := DemoExeDir;
  try
    if ArgOf('--selftest') then
      begin
        Step('branch');
        Ok := 0;
        Fail := 0;
        Lines := TStringList.Create;
        try
          try
          Application.ProcessMessages;
          Step('report');
          Rep := F.ReportText;
          Step('reported');
          Note(Rep.Contains('items=8'), 'every item is loaded', 'items=8');
          Note(Rep.Contains('tickets=3'), 'the ticket count is kept', 'tickets=3');
          Note(Rep.Contains('money=268000'), 'the money pool is exact', '268000');
          Note(Rep.Contains('routes=3') and Rep.Contains('pages=5'),
            'three rules over five pages', 'routes/pages');
          Note(Rep.Contains('list_rows=8'), 'the detail list holds every item', '8 rows');
          Note(Rep.Contains('off_R1=qty ') and not Rep.Contains('off_R1=qty 0 '),
            'the fifo rule does write stock off', 'off_R1 > 0');
          Note(Rep.Contains('off_R2=qty '), 'the big bucket rule is scored', 'off_R2');
          Note(Rep.Contains('worst=P') , 'a worst batch is identified', 'worst');
          Note(Rep.Contains('memo_chars=') and (Length(F.memoConc.Text) > 50),
            'the conclusion memo is written', 'memo');
          Note(F.TotalControls > 25, 'the form carries its controls',
            IntToStr(F.TotalControls) + ' controls');
          Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
            [Ok + Fail, Fail, F.ClientWidth, F.ClientHeight, F.TotalControls]));
          Lines.Add('');
          Lines.Add(Rep);
          Step('saving');
          Lines.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
          Step('saved');
          TFile.WriteAllText(DemoOutFile('report', '.txt'), Rep, TEncoding.UTF8);
          F.DumpUi(DemoOutFile('ui_tree', '.txt'));
          except
            on E: Exception do
              TFile.WriteAllText(DemoOutFile('selftest_err', '.txt'),
                E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace, TEncoding.UTF8);
          end;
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
