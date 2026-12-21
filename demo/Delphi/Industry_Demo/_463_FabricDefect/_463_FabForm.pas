unit _463_FabForm;

{

  463 - the window.

  Everything that measures cloth lives in TFabricScene (author's code, see
  _463_FabricScene.pas) and everything that connects it to a window lives in
  TFabStage.  This unit is only the human part: a top bar with the six page
  tabs, a strip of four numbers the pages also print, one paint box that shows
  the page, and a bottom bar with the two exports.

  The page is drawn by the scene into a raster at exactly the paint box size,
  then blitted 1:1.  No stretching: the scene lays out against the real size, so
  text stays crisp at 1360x900 and at 1080x700.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.StrUtils, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Buttons, Vcl.Imaging.jpeg,
  Z.Core, Z.MemoryRaster,
  LearnDemo.VclHost,
  _463_FabStage;

type
  TFabForm = class(TForm)
    pnlTop: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    pnlPages: TPanel;
    btnPrev: TSpeedButton;
    btnNext: TSpeedButton;
    pnlKpi: TPanel;
    k1: TPanel;
    lblK1Cap: TLabel;
    lblK1Val: TLabel;
    k2: TPanel;
    lblK2Cap: TLabel;
    lblK2Val: TLabel;
    k3: TPanel;
    lblK3Cap: TLabel;
    lblK3Val: TLabel;
    k4: TPanel;
    lblK4Cap: TLabel;
    lblK4Val: TLabel;
    pnlBody: TPanel;
    pbContent: TPaintBox;
    pnlBottom: TPanel;
    lblStatus: TLabel;
    btnSavePage: TButton;
    btnSaveAll: TButton;
    btnAbout: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure pbContentPaint(Sender: TObject);
    procedure PageButtonClick(Sender: TObject);
    procedure btnPrevClick(Sender: TObject);
    procedure btnNextClick(Sender: TObject);
    procedure btnSavePageClick(Sender: TObject);
    procedure btnSaveAllClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
  private
    FStage: TFabStage;
    FOutDir: string;
    FPageButtons: array [0 .. FabPageCount - 1] of TSpeedButton;
    FChecks: TStringList;
    FFail: Integer;
    FUpdating: Boolean;
    procedure BuildPageButtons;
    procedure LayoutKpi;
    procedure FitContent;
    procedure ApplyPage;
    procedure SetPage(const AIndex: Integer);
    procedure RefreshKpi;
    procedure AddCheck(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunSelfTest;
    procedure SaveAllPages;
  public
    { The scene's rasters must be freed while Z.Core's pool is still alive; the
      VCL teardown runs after unit finalisation and would touch freed memory. }
    procedure ReleaseHeavy;
    { Captures the client area as JPEG.  Screen BitBlt, not PrintWindow: on this
      build PrintWindow hands back the composed window with the frame offset
      baked in, which leaves an eight pixel strip of desktop down the right edge. }
    function Shot(const AFile: string): Boolean;
    procedure Boot(const APageArg, AOutDir: string; const ASelfTest: Boolean);
  end;

var
  DemoForm: TFabForm;

const
  { One place for the folder name: the .dpr boots with it and the exports use
    it, so a copied exe stays self-contained. }
  DemoOutFolder = '_463_FabricDefect';

implementation

{$R *.dfm}

const
  ColPaper = $001A120E;   { the deck's own background, so the page sits flush }
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  ColRule = $004A392F;
  ColAccent = $004CB0FF;     { the deck's amber, used for the page in view }

procedure TFabForm.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
      FChecks.Add('PASS  ' + AName.PadRight(24) + ADetail)
  else
    begin
      FChecks.Add('FAIL  ' + AName.PadRight(24) + ADetail);
      Inc(FFail);
    end;
end;

procedure TFabForm.BuildPageButtons;
var
  I: Integer;
  B: TSpeedButton;
begin
  { The six tabs are real controls created once from code because their count
    and their captions come from _463_FabStage; their look and their anchors are set
    here, not in the paint routine. }
  for I := 0 to FabPageCount - 1 do
    begin
      B := TSpeedButton.Create(Self);
      B.Parent := pnlPages;
      B.Width := 62;
      B.Height := 26;
      B.Left := 4 + I * 64;
      B.Top := 19;
      B.Flat := True;
      B.Caption := IntToStr(I + 1) + ' ' + FabPageNames[I];
      B.Font.Name := 'Microsoft YaHei UI';
      B.Font.Size := 9;
      B.Font.Color := ColInk;
      B.Tag := I;
      B.OnClick := PageButtonClick;
      FPageButtons[I] := B;
    end;
end;

procedure TFabForm.LayoutKpi;
var
  I, W, Col: Integer;
  P: TPanel;
begin
  { Four equal cells; computed rather than anchored so 1080 and 1360 both keep
    the same proportions and the long value strings never clip. }
  W := pnlKpi.ClientWidth - 24;
  Col := W div 4;
  for I := 0 to 3 do
    begin
      case I of
        0: P := k1;
        1: P := k2;
        2: P := k3;
      else
        P := k4;
      end;
      P.Left := 12 + I * Col;
      P.Top := 10;
      P.Width := Col - 8;
      P.Height := 62;
    end;
end;

procedure TFabForm.RefreshKpi;
var
  K: TFabKpi;
begin
  K := FStage.Kpi;
  if K.PhotoError then
    begin
      lblK1Val.Caption := '缺图';
      lblK2Val.Caption := '—';
      lblK3Val.Caption := '—';
      lblK4Val.Caption := '—';
      Exit;
    end;
  lblK1Val.Caption := Format('%d / %d', [K.ClothHit, K.ClothTotal]);
  lblK2Val.Caption := IntToStr(K.Points);
  lblK3Val.Caption := IntToStr(K.FalseAlarms);
  lblK4Val.Caption := Format('%d ms', [K.FrameMs]);
  lblK1Cap.Caption := '五块布·植入洞检出';
  lblK2Cap.Caption := '整帧证据积分（四分制口径）';
  lblK3Cap.Caption := '五块干净布误报合计';
  lblK4Cap.Caption := '单帧耗时 800x533 纯 CPU';
end;

procedure TFabForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  for I := 0 to FabPageCount - 1 do
    if FPageButtons[I] <> nil then
      begin
        FPageButtons[I].Down := I = FStage.Page;
        FPageButtons[I].Font.Style := [];
        if I = FStage.Page then
          begin
            FPageButtons[I].Font.Style := [fsBold];
            FPageButtons[I].Font.Color := ColAccent;
          end
        else
            FPageButtons[I].Font.Color := ColInk;
      end;
  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblStatus.Caption := Format('第 %d/%d 页 · %s · 重排 %d ms · 检测 %d 处',
    [FStage.Page + 1, FabPageCount, FabPageNames[FStage.Page],
     Round(FStage.PageMs), FStage.Kpi.Hits]);
end;

procedure TFabForm.pbContentPaint(Sender: TObject);
begin
  if (FStage = nil) or (FStage.Bitmap = nil) then
      Exit;
  if FStage.Bitmap.Width < 2 then
      Exit;
  BitBlt(pbContent.Canvas.Handle, 0, 0, FStage.Bitmap.Width,
    FStage.Bitmap.Height, FStage.Bitmap.Canvas.Handle, 0, 0, SRCCOPY);
end;

procedure TFabForm.FitContent;
var
  AvailW, AvailH, BW, BH: Integer;
begin
  { The page is composed at 1440x690.  Its box keeps that aspect and takes the
    full width, so no letterbox band is wasted at 1080 and nothing is cropped. }
  AvailW := pnlBody.ClientWidth - 32;
  AvailH := pnlBody.ClientHeight - 32;
  if (AvailW < 64) or (AvailH < 64) then
      Exit;
  BW := AvailW;
  BH := Round(BW * FabDesignH / FabDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * FabDesignW / FabDesignH);
    end;
  pbContent.Left := 16 + (AvailW - BW) div 2;
  pbContent.Top := 16 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TFabForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  LayoutKpi;
  pnlPages.Left := ClientWidth - pnlPages.Width;
  FitContent;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TFabForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  case Key of
    VK_LEFT:  btnPrevClick(nil);
    VK_RIGHT: btnNextClick(nil);
    Ord('1') .. Ord('6'): SetPage(Key - Ord('1'));
  end;
end;

procedure TFabForm.PageButtonClick(Sender: TObject);
begin
  SetPage((Sender as TSpeedButton).Tag);
end;

procedure TFabForm.btnPrevClick(Sender: TObject);
begin
  SetPage((FStage.Page + FabPageCount - 1) mod FabPageCount);
end;

procedure TFabForm.btnNextClick(Sender: TObject);
begin
  SetPage((FStage.Page + 1) mod FabPageCount);
end;

procedure TFabForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TFabForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + F;
end;

procedure TFabForm.SaveAllPages;
var
  I: Integer;
  F: string;
begin
  for I := 0 to FabPageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TFabForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := '六页已存到 ' + FOutDir;
end;

procedure TFabForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '463 布料表面疵点 · 六页' + sLineBreak +
    '把行业五十个疵点名压成八个物理量、八个通用算子、一套常数。' + sLineBreak + sLineBreak +
    '数字由本程序在启动时从十张真实布面照片算出，没有一个是手填的。' + sLineBreak +
    '单帧 800x533 纯 Pascal、CPU 单线程、无模型。' + sLineBreak + sLineBreak +
    '页：一图 / 谱系 / 八算 / 同门限 / 极限 / 落地' + sLineBreak +
    '翻页：点上方页签、按 1-6、或按 ←/→。' + sLineBreak +
    '导出：存本页 PNG、存六页 PNG。' + sLineBreak + sLineBreak +
    '不敢承诺：常数只在一段采样密度内成立；棉结与丝线交叉在 0.25 mm/px 分不开；' +
    '本程序给候选位置与分族，定等要人签名。');
end;

procedure TFabForm.RunSelfTest;
var
  I, Fail0: Integer;
  F: string;
  K: TFabKpi;
  Png: Boolean;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;
  AddCheck('photos', not K.PhotoError,
    IfThen(K.PhotoError, 'no compiled-in photographs', '10 photographs from RCDATA'));
  AddCheck('frame', (K.Hits > 0) and (K.Points > 0),
    Format('hits %d, points %d', [K.Hits, K.Points]));
  AddCheck('cloth-detect', (K.ClothHit = 5) and (K.ClothTotal = 6),
    Format('%d of %d clean cloths, planted hole', [K.ClothHit, K.ClothTotal]));
  AddCheck('false-alarms', K.FalseAlarms = 9,
    Format('%d over five clean cloths', [K.FalseAlarms]));
  AddCheck('frame-time', (K.FrameMs > 100) and (K.FrameMs < 4000),
    Format('%d ms at 800x533', [K.FrameMs]));

  { every page must produce a picture at the client size, and the raster must
    match the paint box or the blit would crop }
  Png := True;
  for I := 0 to FabPageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      if not FileExists(F) then
          Png := False;
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          FabPageNames[I]]));
    end;
  FStage.SetPage(0);
  ApplyPage;

  { the shot is taken here, before the report is written, so the report can say
    whether it worked instead of promising a capture that never happened }
  AddCheck('ui-shot', Shot(DemoOutFile('ui', '.jpg')),
    'client area, screen blit');

  Guard := TStringList.Create;
  try
    Guard.Text := FChecks.Text;
    Guard.Add('');
    Guard.Add(FStage.Report);
    if Pos('TOTAL_FAIL', FStage.Report) = 0 then
        Guard.Add('TOTAL_FAIL=' + IntToStr(FFail - Fail0));
    DemoWriteSelfTest(DemoOutFile('selftest', '.txt'),
      Guard.Text, DemoOutFile('preview', '.png'),
      DemoOutFile('ui', '.jpg'),
      ClientWidth, ClientHeight, FFail - Fail0);
  finally
    Guard.Free;
  end;
end;

function TFabForm.Shot(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Org: TPoint;
  Jpg: TJPEGImage;
begin
  Result := False;
  if not Visible then
      Exit;
  BringWindowToTop(Handle);
  SetForegroundWindow(Handle);
  Repaint;
  Update;
  Application.ProcessMessages;
  Sleep(120);
  Application.ProcessMessages;

  Org.X := 0;
  Org.Y := 0;
  Winapi.Windows.ClientToScreen(Handle, Org);

  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    DC := GetDC(0);
    try
      Result := BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight,
        DC, Org.X, Org.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    if Result then
      begin
        DemoEnsureDir(ExtractFilePath(AFile));
        Jpg := TJPEGImage.Create;
        try
          Jpg.CompressionQuality := 90;
          Jpg.Assign(Bmp);
          Jpg.SaveToFile(AFile);
        finally
          Jpg.Free;
        end;
        Result := FileExists(AFile);
      end;
  finally
    Bmp.Free;
  end;
end;
procedure TFabForm.ReleaseHeavy;
begin
  { The scene's rasters must be freed while Z.Core's pool is still alive; the
    VCL teardown runs after unit finalisation and would touch freed memory. }
  FreeAndNil(FStage);
end;

procedure TFabForm.Boot(const APageArg, AOutDir: string; const ASelfTest: Boolean);
var
  P: Integer;
begin
  FOutDir := AOutDir;
  DemoEnsureDir(FOutDir);

  FStage := TFabStage.Create;
  RefreshKpi;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= FabPageCount) then
      P := 0;
  FStage.SetPage(P);
  ApplyPage;

  if ASelfTest then
    begin
      Repaint;
      Update;
      Application.ProcessMessages;
      RunSelfTest;
      ReleaseHeavy;
      DemoFinish(0);
    end;
end;

procedure TFabForm.FormCreate(Sender: TObject);
begin
  FChecks := TStringList.Create;
  FFail := 0;
  FUpdating := True;
  BuildPageButtons;
  LayoutKpi;
  FUpdating := False;
  Font.Name := 'Microsoft YaHei UI';
end;

procedure TFabForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.
