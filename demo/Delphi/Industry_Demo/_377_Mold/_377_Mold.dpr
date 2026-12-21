program _377_Mold;

{

  Demo 377 - damp-zone mould, read off six real photos.

  The lost build only left its exe, its four page PNGs and rows.csv behind, so the
  window was rebuilt from the pages and the band analysis from the CSV + photos.
  Layout lives in _377_MoldForm.dfm, the reading in _377_MoldCore.

    --selftest          read the photos, write page1..4.png, ui.jpg, selftest.txt
    --shot=<file>       show the window, save the client area, exit
    --size=<w>x<h>      set the client size before rendering
    --page=<1..4>       show one page before the shot

}

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils, System.Math,
  Vcl.Forms, Vcl.Graphics,
  _377_MoldCore in '_377_MoldCore.pas',
  _377_MoldForm in '_377_MoldForm.pas';

{$R *.res}

const
  DemoFolder = '_377_Mold';

function OutDir: string;
begin
  { Every file a run produces sits beside the executable. }
  Result := DemoExeDir;
end;

function SwitchOf(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if Pos(APrefix, ParamStr(I)) = 1 then
      begin
        Result := Copy(ParamStr(I), Length(APrefix) + 1, MaxInt);
        Exit;
      end;
end;

function HasSwitch(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then Exit(True);
end;

procedure ApplySize(const AForm: TForm);
var
  S: string;
  P, W, H: Integer;
begin
  S := SwitchOf('--size=');
  if S = '' then Exit;
  P := Pos('x', S);
  if P < 2 then Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W > 320) and (H > 240) then
    begin
      AForm.ClientWidth := W;
      AForm.ClientHeight := H;
    end;
end;

function Check(var ALines: TStringList; const AName: string; const AOk: Boolean;
  const ADetail: string): Integer;
begin
  if AOk then Result := 0 else Result := 1;
  ALines.Add(Format('%s=%s  %s', [AName, BoolToStr(AOk, True), ADetail]));
end;

function RunSelfTest(const AForm: TMoldForm): Integer;
var
  Dir, Report, Ui, CsvFile: string;
  Lines, Csv: TStringList;
  Fails, I, B, Pages: Integer;
  Bands: Integer;
  MinF, MaxF, MinTh, MaxTh: Double;
  F: Double;
  Ok: Boolean;
begin
  Dir := OutDir;
  Report := DemoOutFile('selftest', '.txt');
  Ui := DemoOutFile('ui', '.jpg');
  CsvFile := DemoOutFile('rows_live', '.csv');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(150);
  Application.ProcessMessages;
  AForm.ForceRender;

  Lines := TStringList.Create;
  Csv := TStringList.Create;
  try
    Fails := 0;
    Bands := AForm.Bench.PhotoCount * BandCount;
    Inc(Fails, Check(Lines, 'photos', AForm.Bench.PhotoCount = 6,
      Format('%d 张', [AForm.Bench.PhotoCount])));
    Inc(Fails, Check(Lines, 'bands', Bands = 30, Format('%d 带', [Bands])));

    MinF := 1; MaxF := 0; MinTh := 999; MaxTh := 0;
    for I := 0 to AForm.Bench.PhotoCount - 1 do
      for B := 0 to BandCount - 1 do
        begin
          F := AForm.Bench.Photo(I).Bands[B].FillFixed;
          MinF := Min(MinF, F);
          MaxF := Max(MaxF, F);
          MinTh := Min(MinTh, AForm.Bench.Photo(I).Bands[B].ThOtsu);
          MaxTh := Max(MaxTh, AForm.Bench.Photo(I).Bands[B].ThOtsu);
        end;
    Inc(Fails, Check(Lines, 'fill_range', (MinF >= 0) and (MaxF <= 1),
      Format('%.3f..%.3f', [MinF, MaxF])));
    Inc(Fails, Check(Lines, 'otsu_range', (MinTh >= 30) and (MaxTh <= 245),
      Format('%.0f..%.0f', [MinTh, MaxTh])));

    Ok := False;
    I := AForm.PhotoIndex('mold_clean');
    if I >= 0 then Ok := AForm.Bench.Photo(I).Bands[0].FillFixed >= 0.90;
    Inc(Fails, Check(Lines, 'clean_band1_dark_share', Ok, '洁净砖第 1 带应几乎全白'));

    Ok := False;
    I := AForm.PhotoIndex('mold_heavy');
    if I >= 0 then Ok := AForm.Bench.Photo(I).Bands[4].FillFixed <= 0.40;
    Inc(Fails, Check(Lines, 'heavy_band5_dark_share', Ok, '重霉第 5 带应吃掉大半画面'));

    Inc(Fails, Check(Lines, 'live_gap', (AForm.LastGap > 0.001) and (AForm.LastGap < 0.9),
      Format('%.3f', [AForm.LastGap])));
    Inc(Fails, Check(Lines, 'ref_baseline', (not AForm.Bench.RefLoaded) or
      (Abs(AForm.Bench.RefMeanGap - 0.181) < 0.02),
      Format('loaded=%s mean=%.3f', [BoolToStr(AForm.Bench.RefLoaded, True),
        AForm.Bench.RefMeanGap])));
    Inc(Fails, Check(Lines, 'grade_error', AForm.GradeErr <= 1.0,
      Format('%.2f 档', [AForm.GradeErr])));
    Inc(Fails, Check(Lines, 'worst_photo', AForm.Bench.PhotoCount > 0,
      AForm.Bench.Photo(AForm.Bench.WorstIndex).Name));
    Inc(Fails, Check(Lines, 'controls', AForm.TotalControls >= 50,
      Format('%d 个真控件', [AForm.TotalControls])));

    AForm.DoCsvClick(nil);
    Csv.LoadFromFile(CsvFile, TEncoding.UTF8);
    Inc(Fails, Check(Lines, 'csv_rows', Csv.Count = Bands + 1,
      Format('%d 行（含表头）', [Csv.Count])));

    Pages := AForm.SavePages(Dir);
    Inc(Fails, Check(Lines, 'pages', Pages = 4, Format('%d 页', [Pages])));
    Inc(Fails, Check(Lines, 'ui_shot', AForm.SaveWindow(Ui), Ui));

    Lines.Add('data_dir=' + Dir);
    Lines.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
    Lines.Add(Format('faults=%d', [AForm.FaultCount]));
    if (Fails + AForm.FaultCount) = 0 then Lines.Add('result=PASS')
    else Lines.Add('result=FAIL');
    Lines.SaveToFile(Report, TEncoding.UTF8);
    Result := Fails + AForm.FaultCount;
  finally
    Csv.Free;
    Lines.Free;
  end;
end;

var
  Shot, PageArg: string;
  Form: TMoldForm;

begin
  SetProcessDPIAware;
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := '377 湿区霉斑';
  Application.CreateForm(TMoldForm, Form);
  Form.Boot;
  ApplySize(Form);

  if SwitchOf('--dumpui=') <> '' then
    begin
      Application.ProcessMessages;
      Form.DumpUi(SwitchOf('--dumpui='));
      Halt(0);
    end;

  PageArg := SwitchOf('--page=');
  if PageArg <> '' then Form.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
   begin
      Application.Terminate;
      Halt(RunSelfTest(Form));
    end;

  Shot := SwitchOf('--shot=');
  if Shot <> '' then
    begin
      Form.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      Form.ForceRender;
      if not Form.SaveWindow(Shot) then Halt(3);
      Form.Hide;
      Halt(0);
    end;

  Application.Run;
end.
