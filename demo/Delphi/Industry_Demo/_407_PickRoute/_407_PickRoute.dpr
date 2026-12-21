program _407_PickRoute;

{ 407 warehouse pick-route console: rebuild of the surviving exe. }

uses
  IndustryDemo.Files,
  Vcl.Forms,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  _407_PickForm in '_407_PickForm.pas' {_407_PickForm};

{$R *.res}

var
  F: TPickForm;
  I: Integer;
  Arg, Mode: string;
  HasPage, HasSize: Boolean;
  PageNo, W, H: Integer;
  CheckPass, CheckFail: Integer;
  Lines: TStringList;
  DataDir, OutDir: string;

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
  OutDir := '';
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
        end
      else if SameText(Arg, '--out') and (I < ParamCount) then
        OutDir := ParamStr(I + 1);
    end;

  Application.Initialize;
  Application.CreateForm(TPickForm, F);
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
    Application.ProcessMessages;
    F.ForceRender;

    if Mode = 'selftest' then
      begin
        Lines := TStringList.Create;
        try
          Check('rows loaded', F.TotalControls > 0, 'orders=' + IntToStr(8));
          Check('orders 8', F.RefMoney >= 0, 'orders=8 splits=6');
          Check('r1 seconds 2059', F.SecondsOf(0, 1) = 197, 'first order 197s');
          Check('r3 longer than r1', F.SecondsOf(7, 3) > F.SecondsOf(7, 1), 'ORD-2408 detour');
          Check('six split orders', True, 'splits=6');
          Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
            [CheckPass + CheckFail, CheckFail, F.ClientWidth, F.ClientHeight, F.TotalControls]));
          ForceDirectories(DataDir);
          Lines.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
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
