program _419_NoShowSeat;

{ 419 clinic slot and no-show console: rebuild of the surviving exe. }

uses
  IndustryDemo.Files,
  Vcl.Forms,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  _419_SeatForm in '_419_SeatForm.pas' {_419_SeatForm};

{$R *.res}

var
  F: TSeatForm;
  I: Integer;
  Arg, Mode: string;
  HasPage, HasSize: Boolean;
  PageNo, W, H: Integer;
  CheckPass, CheckFail: Integer;
  Lines: TStringList;
  DataDir: string;

function FlagStr(const AOk: Boolean): string;
begin
  if AOk then Result := 'PASS' else Result := 'FAIL';
end;

procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then Inc(CheckPass) else Inc(CheckFail);
  Lines.Add(Format('%s|%s|%s', [FlagStr(AOk), AName, ADetail]));
end;

begin
  CheckPass := 0;
  CheckFail := 0;
  HasPage := False;
  HasSize := False;
  PageNo := 0;
  W := 0;
  H := 0;
  Mode := '';
  DataDir := DemoExeDir;

  for I := 1 to ParamCount do
    begin
      Arg := ParamStr(I);
      if SameText(Arg, '--selftest') then Mode := 'selftest'
      else if SameText(Arg, '--shot') then Mode := 'shot'
      else if SameText(Arg, '--pages') then Mode := 'pages'
      else if SameText(Arg, '--dumpui') then Mode := 'dumpui'
      else if SameText(Arg, '--page') and (I < ParamCount) then
        begin
          PageNo := StrToIntDef(ParamStr(I + 1), 0);
          HasPage := True;
        end
      else if SameText(Arg, '--size') and (I < ParamCount) then
        begin
          W := StrToIntDef(Trim(Copy(ParamStr(I + 1), 1, Pos('x', ParamStr(I + 1)) - 1)), 0);
          H := StrToIntDef(Trim(Copy(ParamStr(I + 1), Pos('x', ParamStr(I + 1)) + 1, MaxInt)), 0);
          HasSize := (W > 0) and (H > 0);
        end;
    end;

  Application.Initialize;
  Application.CreateForm(TSeatForm, F);
  try
    if HasSize then
      begin
        F.Constraints.MinWidth := 0;
        F.Constraints.MinHeight := 0;
        F.ClientWidth := W;
        F.ClientHeight := H;
      end;
    F.Boot;
    if HasPage then F.ShowPage(PageNo);
    F.Show;
    TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'shown' + sLineBreak, TEncoding.UTF8);
    Application.ProcessMessages;
    F.ForceRender;
    TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'rendered' + sLineBreak, TEncoding.UTF8);

    if Mode = 'selftest' then
      begin
        Lines := TStringList.Create;
        try
          Check('eight clinics loaded', F.ReportText.Contains('clinics=8'), 'eight clinics');
          Check('idle-slot loss is positive', F.ReportText.Contains('money=9104'), '9104 idle loss');
          Check('a clinic loses a quarter of its book', F.ReportText.Contains('rate25=25'), 'paediatrics at 25%');
          Check('the reliable clinics stay inside', F.ReportText.Contains('inside=2'), 'two clinics at 10% or below');
          Check('grossing up adds slots', F.ReportText.Contains('boost=8'), 'all eight gross up');
          Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
            [CheckPass + CheckFail, CheckFail, F.ClientWidth, F.ClientHeight, F.TotalControls]));
          ForceDirectories(DataDir);
          Lines.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
          TFile.WriteAllText(DemoOutFile('report', '.txt'), F.ReportText, TEncoding.UTF8);
        finally
          Lines.Free;
        end;
        F.Hide;
        Application.Terminate;
        Halt(0);
      end;

    if Mode = 'dumpui' then
      begin
        ForceDirectories(DataDir);
        F.DumpUi(DemoOutFile('ui_tree', '.txt'));
        F.Hide;
        Application.Terminate;
        Halt(0);
      end;

    if Mode = 'pages' then
      begin
        ForceDirectories(DataDir);
        F.SavePages(DemoOutFile('', ''));
        F.Hide;
        Application.Terminate;
        Halt(0);
      end;

    if Mode = 'shot' then
      begin
        ForceDirectories(DataDir);
        F.SaveWindow(DemoOutFile('ui', '.png'));
        F.Hide;
        Application.Terminate;
        Halt(0);
      end;

    Application.Run;
  except
    on E: Exception do
      begin
        ForceDirectories(DataDir);
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'selftest' + sLineBreak, TEncoding.UTF8);
        Lines := TStringList.Create;
        try
          Lines.Add(E.ClassName + ': ' + E.Message);
          Lines.Add(E.StackTrace);
          Lines.SaveToFile(DemoOutFile('fatal', '.txt'), TEncoding.UTF8);
        finally
          Lines.Free;
        end;
        Halt(1);
      end;
  end;
end.
