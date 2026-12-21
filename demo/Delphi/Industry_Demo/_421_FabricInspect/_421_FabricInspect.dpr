program _421_FabricInspect;

{ 421 greige fabric inspection console: rebuild of the surviving exe. }

uses
  IndustryDemo.Files,
  Vcl.Forms,
  System.SysUtils, System.Classes, System.IOUtils, System.Types,
  _421_InspForm in '_421_InspForm.pas' {_421_InspForm};

{$R *.res}

var
  F: TInspForm;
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
  Application.CreateForm(TInspForm, F);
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
          Check('at least six frames read', F.ReportText.Contains('frames=24'), '24 swatches');
          Check('at least a hundred fields of view', F.ReportText.Contains('fovs=864'), '864 fields');
          Check('every frame contributes a full grid', F.ReportText.Contains('full=1'), '36 fields each');
          Check('no frame rejected by the loader', F.ReportText.Contains('failed=0'), 'loader clean');
          Check('the fixed cut finds something', F.ReportText.Contains('above=110'), '110 fields over');
  Check('every field lands in exactly one bucket', F.ReportText.Contains('bucket=1'), 'five buckets sum');
  Check('a worst frame is identified', F.ReportText.Contains('worst=' + DemoExeBase + '_photos_'), 'worst frame named');
  Check('the robust cut produces a roll-up', F.ReportText.Contains('per100='), 'per hundred roll-up');
          Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
            [CheckPass + CheckFail, CheckFail, F.ClientWidth, F.ClientHeight, F.TotalControls]));
          Lines.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
          TFile.WriteAllText(DemoOutFile('report', '.txt'), F.ReportText, TEncoding.UTF8);
        finally
          Lines.Free;
        end;
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hide' + sLineBreak, TEncoding.UTF8);
        F.Hide;
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hidden' + sLineBreak, TEncoding.UTF8);
        Application.Terminate;
        Halt(0);
      end;

    if Mode = 'dumpui' then
      begin
        F.DumpUi(DemoOutFile('ui_tree', '.txt'));
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hide' + sLineBreak, TEncoding.UTF8);
        F.Hide;
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hidden' + sLineBreak, TEncoding.UTF8);
        Application.Terminate;
        Halt(0);
      end;

    if Mode = 'pages' then
      begin
        F.SavePages(DemoOutFile('', ''));
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hide' + sLineBreak, TEncoding.UTF8);
        F.Hide;
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hidden' + sLineBreak, TEncoding.UTF8);
        Application.Terminate;
        Halt(0);
      end;

    if Mode = 'shot' then
      begin
        F.SaveWindow(DemoOutFile('ui', '.png'));
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hide' + sLineBreak, TEncoding.UTF8);
        F.Hide;
        TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'), 'hidden' + sLineBreak, TEncoding.UTF8);
        Application.Terminate;
        Halt(0);
      end;

    Application.Run;
  except
    on E: Exception do
      begin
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
