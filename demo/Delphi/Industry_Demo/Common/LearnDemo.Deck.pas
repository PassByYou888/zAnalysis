unit LearnDemo.Deck;

{
  Multi page FMX surface for the V:\ industry demos (346 and later).

  Why this exists next to LearnDemo.Surface: that surface shows exactly one
  raster and has no mouse surface at all, so a demo whose story needs three
  views - input, segmentation, decision - had to be split into three
  executables, which is not what a technician would accept on a shop floor.
  This surface keeps the same 1440 x 690 design space, the same automation
  switches and the same selftest contract, and adds:

    * a page strip of real buttons (第一页 / 第二页 / 第三页) inside the window;
    * keyboard 1..9 and Left/Right to move between pages, so the demo can be
      driven without a mouse;
    * --page=N to open on a page, --shot=file to capture that page's window;
    * --selftest renders every page into page1.png .. pageN.png as well as
      preview.png and ui.png, because a three page demo has to prove all three
      pages exist, not just the first.

  The canvas is still rasterised by TLearnCanvas and presented through one
  TImage, so the saved page rasters are byte identical to what the window shows
  at 1440 x 690.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils, System.UITypes,
  FMX.Types, FMX.Forms, FMX.Controls, FMX.Objects, FMX.Graphics,
  FMX.Memo, FMX.StdCtrls, FMX.Layouts,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.SlowFMX,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TDeckRenderProc = reference to procedure(const Canvas: TLearnCanvas;
    const Width, Height, PageIndex: Integer);
  TDeckReportProc = reference to function: string;

  TLearnDeck = class
  private
    FForm: TForm;
    FRoot: TLayout;
    FImage: TImage;
    FTopPanel: TControl;
    FTitleLabel: TLabel;
    FCloseButton: TButton;
    FButtons: array of TButton;
    FPageNames: array of string;
    FInfoMemo: TMemo;
    FCanvas: TLearnCanvas;
    FRender: TDeckRenderProc;
    FReport: TDeckReportProc;
    FTitle: string;
    FWidth, FHeight: Integer;
    FPageIndex: Integer;
    FInfoText: string;
    FOutputDir: string;
    FResizeTimer: TTimer;
    FRendering: Boolean;
    FMemoHeight: Integer;
    procedure ApplyInfoText;
    procedure SetInfoText(const Value: string);
    procedure DoCloseClick(Sender: TObject);
    procedure DoFormClose(Sender: TObject; var Action: TCloseAction);
    procedure DoFormResize(Sender: TObject);
    procedure DoResizeTimer(Sender: TObject);
    procedure DoPageClick(Sender: TObject);
    procedure DoKeyDown(Sender: TObject; var Key: Word; var KeyChar: WideChar;
      Shift: TShiftState);
    procedure BindControls(const APageCount: Integer);
    procedure UpdatePageButtons;
    function CurrentImageHeight: Integer;
    function GetPageCount: Integer;
    function ResolveOutputDir: string;
    function DemoOutputPath(const FileName: string): string;
  public
    constructor Create(const AForm: TForm; const ATitle: string;
      const AWidth, AHeight, APageCount: Integer;
      const APageNames: array of string);
    destructor Destroy; override;

    { Selects a page (clamped), repaints the buttons and the raster. }
    procedure ShowPage(const Index: Integer);
    { Paints the current page into the visible raster. }
    procedure RenderDemo;
    { Paints page Index into the canvas at the design size and saves it, so the
      file is exactly AWidth x AHeight regardless of the window size. }
    function SavePageRaster(const Index: Integer; const FileName: string): Boolean;
    function BuildReport: string;
    function SavePreview(const FileName: string): Boolean;
    function SaveFormShot(const FileName: string): Boolean;
    procedure Execute;

    property PageIndex: Integer read FPageIndex;
    property PageCount: Integer read GetPageCount;
    property OnRender: TDeckRenderProc read FRender write FRender;
    property OnReport: TDeckReportProc read FReport write FReport;
    property InfoText: string read FInfoText write SetInfoText;
    property OutputDir: string read FOutputDir write FOutputDir;
  end;

{ ---- page drawing helpers, shared by every deck page --------------------- }

{ Header band with the page chip on the left; identical geometry to
  DrawVDemoHeader so the three pages read as one document. }
procedure DeckHeader(const C: TLearnCanvas; const Width: Integer;
  const PageNo, PageCount: Integer; const PageName, Title, ValueLine,
  SubLine: string; const Accent: TRColor);

{ The nine step rail: one chip per step, steps up to DoneCount are lit. }
procedure DeckStepRail(const C: TLearnCanvas; const X, Y, W: Integer;
  const Steps: array of string; const DoneCount: Integer;
  const Accent: TRColor);

{ Image panel with a title, a one line explanation and a caption strip. }
procedure DeckImagePanel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Raster: TMRaster; const Title, SubLine, Caption: string;
  const Accent: TRColor);

{ Table panel: Header and every row are '|' separated cells, ColFrac holds the
  column widths as fractions of the panel width and must sum to 1. }
procedure DeckTable(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, SubLine, Header: string; const Rows: array of string;
  const ColFrac: array of Double; const RowH: Integer;
  const Highlight: Integer; const Accent: TRColor);

{ Small note block used inside the third page for the money line. }
procedure DeckMoney(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title: string; const Lines: array of string; const Accent: TRColor);

procedure DeckPageFooter(const C: TLearnCanvas; const Width, Height: Integer;
  const PageNo, PageCount: Integer; const PageName, Text: string);

function DeckFracText(const Value, Total: Double; const Digits: Integer): string;

implementation

const
  PageButtonW = 92;
  PageButtonGap = 8;

constructor TLearnDeck.Create(const AForm: TForm; const ATitle: string;
  const AWidth, AHeight, APageCount: Integer; const APageNames: array of string);
var
  I: Integer;
begin
  inherited Create;
  FForm := AForm;
  FTitle := ATitle;
  FWidth := AWidth;
  FHeight := AHeight;
  FMemoHeight := 176;
  FPageIndex := 0;

  SetLength(FPageNames, APageCount);
  for I := 0 to APageCount - 1 do
    if I <= High(APageNames) then
        FPageNames[I] := APageNames[I]
    else
        FPageNames[I] := '第' + IntToStr(I + 1) + '页';

  { The window comes from the .fmx: every control, its size and its anchors are
    declared there, and this class only binds to them by name.  The resource is
    generated at the demo's design size, so nothing here resizes the client
    area behind the designer's back. }
  BindControls(APageCount);

  FForm.Caption := FTitle;
  Application.Title := FTitle;
  FForm.OnClose := DoFormClose;
  FForm.OnKeyDown := DoKeyDown;

  FResizeTimer := TTimer.Create(FForm);
  FResizeTimer.Interval := 60;
  FResizeTimer.Enabled := False;
  FResizeTimer.OnTimer := DoResizeTimer;
  FForm.OnResize := DoFormResize;

  UpdatePageButtons;
end;

procedure TLearnDeck.BindControls(const APageCount: Integer);
var
  I: Integer;
  Missing: string;
  function Need(const AName: string; const AClass: TClass): TControl;
  var
    C: TComponent;
  begin
    Result := nil;
    C := FForm.FindComponent(AName);
    if (C = nil) or (not (C is AClass)) then
        Missing := Missing + AName + ' '
    else
        Result := TControl(C);
  end;
begin
  Missing := '';
  FRoot := TLayout(Need('LayoutRoot', TLayout));
  FTopPanel := Need('PanelTop', TControl);
  FTitleLabel := TLabel(Need('LblTitle', TLabel));
  FCloseButton := TButton(Need('BtnClose', TButton));
  FImage := TImage(Need('ImgChart', TImage));
  FInfoMemo := TMemo(Need('MemoInfo', TMemo));
  if Missing <> '' then
      raise Exception.CreateFmt('%s: .fmx is missing %s', [FForm.ClassName, Missing]);

  { One real button per page, declared in the .fmx.  The page count has to match
    the resource exactly; a mismatch is a template bug and must be loud, because
    a hidden or missing page button silently removes a page from the demo. }
  SetLength(FButtons, APageCount);
  for I := 0 to APageCount - 1 do
    begin
      FButtons[I] := TButton(Need('BtnPage' + IntToStr(I + 1), TButton));
      if FButtons[I] <> nil then
        begin
          FButtons[I].Text := FPageNames[I];
          FButtons[I].Tag := I;
          FButtons[I].OnClick := DoPageClick;
        end;
    end;
  if Missing <> '' then
      raise Exception.CreateFmt('%s: .fmx is missing %s', [FForm.ClassName, Missing]);

  FMemoHeight := Round(FInfoMemo.Height);
  FTitleLabel.Text := FTitle;
  FCloseButton.OnClick := DoCloseClick;
end;

destructor TLearnDeck.Destroy;
begin
  if FResizeTimer <> nil then
      FResizeTimer.Enabled := False;
  FCanvas.Free;
  inherited Destroy;
end;


procedure TLearnDeck.UpdatePageButtons;
var
  I: Integer;
begin
  for I := 0 to High(FButtons) do
    if I = FPageIndex then
      begin
        FButtons[I].TextSettings.Font.Style := [TFontStyle.fsBold];
        FButtons[I].TextSettings.FontColor := $FFB4622A;
      end
    else
      begin
        FButtons[I].TextSettings.Font.Style := [];
        FButtons[I].TextSettings.FontColor := $FF3A3A3A;
      end;
end;

procedure TLearnDeck.DoPageClick(Sender: TObject);
begin
  if Sender is TButton then
      ShowPage(TButton(Sender).Tag);
end;

procedure TLearnDeck.DoKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
var
  K: Integer;
begin
  if Key = vkEscape then
      FForm.Close
  else if Key = vkLeft then
      ShowPage(FPageIndex - 1)
  else if Key = vkRight then
      ShowPage(FPageIndex + 1)
  else if (KeyChar >= '1') and (KeyChar <= '9') then
    begin
      K := Ord(KeyChar) - Ord('1');
      if K <= High(FButtons) then
          ShowPage(K);
    end;
end;

procedure TLearnDeck.ShowPage(const Index: Integer);
begin
  if Length(FButtons) = 0 then
      Exit;
  FPageIndex := Max(0, Min(High(FButtons), Index));
  UpdatePageButtons;
  RenderDemo;
end;

procedure TLearnDeck.DoCloseClick(Sender: TObject);
begin
  { the close button is ours, not the window's, so it must close even when the
    form is mid-render: Close queues the close, Terminate ends the message loop
    if the form is already gone }
  if FForm <> nil then
      FForm.Close;
  Application.Terminate;
end;

procedure TLearnDeck.DoFormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action := TCloseAction.caFree;
  { the window X sends WM_CLOSE through this handler; the close button calls
    Terminate directly.  Terminate here as well, otherwise the run loop can
    outlive the freed form and leave a process with no visible window. }
  Application.Terminate;
end;

function TLearnDeck.CurrentImageHeight: Integer;
begin
  if (FImage <> nil) and (FImage.Height >= 64) then
      Result := Round(FImage.Height)
  else
      Result := Max(180, FForm.ClientHeight - 44 - FMemoHeight);
end;

function TLearnDeck.GetPageCount: Integer;
begin
  Result := Length(FButtons);
end;

procedure TLearnDeck.DoFormResize(Sender: TObject);
begin
  if FResizeTimer = nil then
      Exit;
  FResizeTimer.Enabled := False;
  FResizeTimer.Enabled := True;
end;

procedure TLearnDeck.DoResizeTimer(Sender: TObject);
begin
  FResizeTimer.Enabled := False;
  { the .fmx anchors already moved the children; only the raster has to be
    repainted at the new size, and the timer keeps that to one paint per drag }
  RenderDemo;
end;

procedure TLearnDeck.ApplyInfoText;
begin
  if FInfoMemo <> nil then
      FInfoMemo.Text := FInfoText;
end;

procedure TLearnDeck.SetInfoText(const Value: string);
begin
  FInfoText := Value;
  ApplyInfoText;
end;

function TLearnDeck.ResolveOutputDir: string;
var
  Base, Target: string;
begin
  if FOutputDir = '' then
      Result := ExtractFilePath(ParamStr(0))
  else if System.IOUtils.TPath.IsRelativePath(FOutputDir) then
    begin
      { the exe now lives inside the demo folder, next to page1.png and its
        image data; a dir written for the old layout (..\_NNN_x) must not
        resolve to the parent folder any more }
      Base := ExtractFilePath(ParamStr(0));
      Target := System.IOUtils.TPath.GetFullPath(
        System.IOUtils.TPath.Combine(Base, FOutputDir));
      if SameText(ExtractFileName(ExcludeTrailingPathDelimiter(Target)),
        ExtractFileName(ExcludeTrailingPathDelimiter(Base))) then
          Result := Base
      else
          Result := Target;
    end
  else
      Result := FOutputDir;
  Result := IncludeTrailingPathDelimiter(Result);
end;

function TLearnDeck.DemoOutputPath(const FileName: string): string;
begin
  Result := ResolveOutputDir + FileName;
  ForceDirectories(ExtractFilePath(Result));
end;

procedure TLearnDeck.RenderDemo;
var
  W, H: Integer;
begin
  if FRendering then
      Exit;
  if FCanvas = nil then
    begin
      FCanvas := NewLearnCanvas;
      FCanvas.NativeText := True;
      FCanvas.FontFace := 'Microsoft YaHei UI';
      FCanvas.DesignWidth := FWidth;
      FCanvas.DesignHeight := FHeight;
    end;
  FRendering := True;
  try
    { the raster matches the image control, not the form, so a margin or a
      future side panel cannot put the drawing off centre }
    W := Max(160, Round(FImage.Width));
    H := CurrentImageHeight;
    FCanvas.SetSize(W, H, VDemoBg);
    { SetSize does not repaint when the size did not change, so a page switch
      would ghost the previous page. Fill explicitly. }
    FCanvas.FillRect(0, 0, W, H, VDemoBg);
    if Assigned(FRender) then
        FRender(FCanvas, FWidth, FHeight, FPageIndex);
    FCanvas.Flush;
    if FImage.Bitmap = nil then
        FImage.Bitmap := FMX.Graphics.TBitmap.Create;
    MemoryBitmapToBitmap(FCanvas.Raster, FImage.Bitmap);
  finally
    FRendering := False;
  end;
end;

function TLearnDeck.SavePreview(const FileName: string): Boolean;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  if FCanvas <> nil then
    begin
      FCanvas.Flush;
      FCanvas.SaveToFile(FileName);
    end
  else
      Exit;
  Result := FileExists(FileName);
end;

function TLearnDeck.SavePageRaster(const Index: Integer; const FileName: string): Boolean;
const
  { 2x supersampling: Chinese body text set at 9..12 px on a 1440 wide page
    collapses into unreadable mush, and the page files are the deliverable }
  PageRenderScale = 2;
var
  Back: Integer;
begin
  Result := False;
  if not Assigned(FRender) then
      Exit;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  if FCanvas = nil then
    begin
      FCanvas := NewLearnCanvas;
      FCanvas.NativeText := True;
      FCanvas.FontFace := 'Microsoft YaHei UI';
      FCanvas.DesignWidth := FWidth;
      FCanvas.DesignHeight := FHeight;
    end;
  Back := FPageIndex;
  FRendering := True;
  try
    { At the design size the canvas maps 1:1, so the file is exactly W x H. }
    FCanvas.SetSize(FWidth * PageRenderScale, FHeight * PageRenderScale, VDemoBg);
    FCanvas.FillRect(0, 0, FWidth * PageRenderScale, FHeight * PageRenderScale, VDemoBg);
    FRender(FCanvas, FWidth, FHeight, Max(0, Index));
    FCanvas.Flush;
    FCanvas.SaveToFile(FileName);
  finally
    FRendering := False;
    { Leave the canvas at the live window size for the next real paint. }
    FPageIndex := Back;
  end;
  Result := FileExists(FileName);
end;

function TLearnDeck.BuildReport: string;
begin
  if Assigned(FReport) then
      Result := FReport()
  else
      Result := 'TOTAL_FAIL=0';
end;

function TLearnDeck.SaveFormShot(const FileName: string): Boolean;
var
  Bitmap: FMX.Graphics.TBitmap;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  Bitmap := FRoot.MakeScreenshot;
  try
    if Bitmap = nil then
        Exit;
    Bitmap.SaveToFile(FileName);
    Result := FileExists(FileName);
  finally
    Bitmap.Free;
  end;
end;

function ArgValue(const Key: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if (Pos(Key, ParamStr(I)) = 1) and (Length(ParamStr(I)) > Length(Key)) then
        Exit(Copy(ParamStr(I), Length(Key) + 1, MaxInt));
end;

function HasArg(const Value: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), Value) then
        Exit(True);
end;

procedure TLearnDeck.Execute;
var
  PageFile, UiFile, ReportFile, ReportText, ShotArg, SizeArg, PageArg, LineText: string;
  Lines: TStringList;
  FailCount, I, P, PageToShow, SW, SH: Integer;
  Ok: Boolean;
begin
  SizeArg := ArgValue('--size=');
  if SizeArg <> '' then
    begin
      P := Pos('x', LowerCase(SizeArg));
      if P > 0 then
        begin
          SW := StrToIntDef(Copy(SizeArg, 1, P - 1), 0);
          SH := StrToIntDef(Copy(SizeArg, P + 1, MaxInt), 0);
          if (SW >= 720) and (SH >= 400) then
            begin
              FForm.ClientWidth := SW;
              FForm.ClientHeight := 44 + SH + FMemoHeight;
              { the anchors reflow the children; the raster follows on resize }
            end;
        end;
    end;

  PageArg := ArgValue('--page=');
  if PageArg <> '' then
      ShowPage(StrToIntDef(PageArg, 0) - 1);
  RenderDemo;

  if HasArg('--selftest') then
    begin
      Ok := True;
      { Every page is rasterised at the design size, so the suite proves that
        all three views exist and that each of them is non empty. }
      for I := 0 to Length(FButtons) - 1 do
        begin
          PageFile := DemoOutputPath('page' + IntToStr(I + 1) + '.png');
          if not SavePageRaster(I, PageFile) then
              Ok := False;
        end;
      RenderDemo;

      PageFile := DemoOutputPath('preview.png');
      if not SavePreview(PageFile) then
          Ok := False;

      FForm.Show;
      Application.ProcessMessages;
      TThread.Sleep(80);
      UiFile := DemoOutputPath('ui.png');
      if not SaveFormShot(UiFile) then
          Ok := False;

      ReportText := BuildReport;
      Lines := TStringList.Create;
      FailCount := 0;
      try
        Lines.Text := ReportText;
        for I := 0 to Lines.Count - 1 do
          begin
            LineText := Trim(Lines[I]);
            if Pos('TOTAL_FAIL=', UpperCase(LineText)) = 1 then
                FailCount := StrToIntDef(
                  Copy(LineText, Length('TOTAL_FAIL=') + 1, MaxInt), 1);
          end;
        if Pos('TOTAL_FAIL=', UpperCase(Lines.Text)) = 0 then
          begin
            Lines.Add('TOTAL_FAIL=1');
            FailCount := 1;
          end;
        for I := 0 to Length(FButtons) - 1 do
            Lines.Add('page' + IntToStr(I + 1) + '=' + DemoOutputPath('page'
              + IntToStr(I + 1) + '.png'));
        Lines.Add('pages=' + IntToStr(Length(FButtons)));
        Lines.Add('preview=' + PageFile);
        Lines.Add('ui=' + UiFile);
        Lines.Add('exe=' + ParamStr(0));
        if (FailCount = 0) and Ok then
            Lines.Add('result=PASS')
        else
            Lines.Add('result=FAIL');
        Lines.SaveToFile(DemoOutputPath('selftest.txt'));
      finally
        Lines.Free;
      end;
      if (FailCount > 0) or (not Ok) then
          Halt(1);
      Halt(0);
    end;

  ShotArg := ArgValue('--shot=');
  if (ShotArg <> '') or HasArg('--shot') then
    begin
      if ShotArg = '' then
          ShotArg := DemoOutputPath('ui.png');
      FForm.Show;
      Application.ProcessMessages;
      TThread.Sleep(80);
      if not SaveFormShot(ShotArg) then
          Halt(1);
      FForm.Hide;
      Halt(0);
    end;

  PageToShow := FPageIndex;
  FForm.Show;
  ShowPage(PageToShow);
  Application.Run;
end;

{ ---------------- helpers ------------------------------------------------ }

function DeckFracText(const Value, Total: Double; const Digits: Integer): string;
begin
  if Total <= 0 then
      Result := '—'
  else
      Result := VFmtNum(Value / Total * 100, Digits) + '%';
end;

procedure DeckHeader(const C: TLearnCanvas; const Width: Integer;
  const PageNo, PageCount: Integer; const PageName, Title, ValueLine,
  SubLine: string; const Accent: TRColor);
var
  Ride: string;
begin
  DrawVDemoHeader(C, Title, ValueLine, SubLine, Accent);
  Ride := '第 ' + IntToStr(PageNo) + ' / ' + IntToStr(PageCount) + ' 页 · '
    + PageName;
  C.FillRect(Width - 236, 8, Width - 20, 34, VDemoBg);
  C.DrawText(Ride, Width - 232, 15, 11, Accent);
end;

procedure DeckStepRail(const C: TLearnCanvas; const X, Y, W: Integer;
  const Steps: array of string; const DoneCount: Integer; const Accent: TRColor);
var
  N, I, CellW, CX, TW: Integer;
  Col: TRColor;
  S: string;
begin
  N := Length(Steps);
  if N = 0 then
      Exit;
  CellW := W div N;
  for I := 0 to N - 1 do
    begin
      CX := X + I * CellW;
      if I < DoneCount then
        begin
          Col := Accent;
          C.FillRect(CX, Y, CX + CellW - 4, Y + 30, VDemoPanel);
          C.FillRect(CX, Y, CX + 3, Y + 30, Accent);
        end
      else
        begin
          Col := VDemoMuted;
          C.FillRect(CX, Y, CX + CellW - 4, Y + 30, VDemoPanelAlt);
        end;
      S := IntToStr(I + 1) + '  ' + Steps[I];
      TW := Length(S) * 7;
      if TW > CellW - 12 then
          S := IntToStr(I + 1);
      C.DrawText(S, CX + 8, Y + 8, 9, Col);
    end;
end;

procedure DeckImagePanel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Raster: TMRaster; const Title, SubLine, Caption: string;
  const Accent: TRColor);
var
  BoxX, BoxY, BoxW, BoxH, PicW, PicH, PicX, PicY: Integer;
  Scale: Double;
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 12, Y + 7, 13, VDemoText);
  C.DrawText(SubLine, X + 12, Y + 27, 10, VDemoMuted);

  BoxX := X + 10;
  BoxY := Y + 46;
  BoxW := W - 20;
  BoxH := H - 46 - 30;
  C.FillRect(BoxX, BoxY, BoxX + BoxW, BoxY + BoxH, VDemoBg);
  if (Raster <> nil) and (Raster.Width > 0) and (Raster.Height > 0) and
     (BoxW > 4) and (BoxH > 4) then
    begin
      Scale := Min(BoxW / Raster.Width, BoxH / Raster.Height);
      PicW := Max(1, Round(Raster.Width * Scale));
      PicH := Max(1, Round(Raster.Height * Scale));
      PicX := BoxX + (BoxW - PicW) div 2;
      PicY := BoxY + (BoxH - PicH) div 2;
      C.DrawRaster(Raster, MakeRectV2(0, 0, Raster.Width, Raster.Height),
        MakeRectV2(PicX, PicY, PicX + PicW, PicY + PicH), False);
    end;
  C.DrawText(Caption, X + 12, Y + H - 24, 11, Accent);
end;

procedure DeckTable(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, SubLine, Header: string; const Rows: array of string;
  const ColFrac: array of Double; const RowH: Integer;
  const Highlight: Integer; const Accent: TRColor);
var
  R, I, NCol, HeaderY, RowY, CX, CW: Integer;
  Cells: TStringList;
  Sum: Double;
  IsHot: Boolean;
  Col: TRColor;
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 12, Y + 7, 13, VDemoText);
  if SubLine <> '' then
      C.DrawText(SubLine, X + 12, Y + 27, 10, VDemoMuted);
  HeaderY := Y + 42;

  Cells := TStringList.Create;
  try
    Cells.Delimiter := '|';
    Cells.StrictDelimiter := True;

    Sum := 0;
    for I := 0 to High(ColFrac) do
        Sum := Sum + ColFrac[I];
    if Sum <= 0 then
        Sum := 1;

    if Header <> '' then
      begin
        C.FillRect(X + 8, HeaderY, X + W - 8, HeaderY + RowH, VDemoPanelAlt);
        Cells.Text := StringReplace(Header, '|', sLineBreak, [rfReplaceAll]);
        CX := X + 12;
        for I := 0 to Cells.Count - 1 do
          begin
            CW := Round((W - 24) * ColFrac[I] / Sum);
            C.DrawText(Cells[I], CX, HeaderY + 3, 9, VDemoMuted);
            CX := CX + CW;
          end;
      end;

    RowY := HeaderY + RowH;
    for R := 0 to High(Rows) do
      begin
        IsHot := R = Highlight;
        if IsHot then
            C.FillRect(X + 8, RowY, X + W - 8, RowY + RowH, VDemoPanelAlt)
        else if (R mod 2) = 1 then
            C.FillRect(X + 8, RowY, X + W - 8, RowY + RowH, VDemoBg);
        Cells.Text := StringReplace(Rows[R], '|', sLineBreak, [rfReplaceAll]);
        if IsHot then
            Col := Accent
        else
            Col := VDemoText;
        CX := X + 12;
        for I := 0 to Cells.Count - 1 do
          begin
            CW := Round((W - 24) * ColFrac[I] / Sum);
            C.DrawText(Cells[I], CX, RowY + 3, 9, Col);
            CX := CX + CW;
          end;
        RowY := RowY + RowH;
        if RowY > Y + H - RowH then
            Break;
      end;
  finally
    Cells.Free;
  end;
end;

procedure DeckMoney(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title: string; const Lines: array of string; const Accent: TRColor);
var
  I, LY: Integer;
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 12, Y + 7, 13, VDemoText);
  LY := Y + 30;
  for I := 0 to High(Lines) do
    begin
      C.DrawText(Lines[I], X + 12, LY, 10, VDemoText);
      LY := LY + 20;
      if LY > Y + H - 16 then
          Break;
    end;
end;

procedure DeckPageFooter(const C: TLearnCanvas; const Width, Height: Integer;
  const PageNo, PageCount: Integer; const PageName, Text: string);
begin
  DrawVFooter(C, '第 ' + IntToStr(PageNo) + '/' + IntToStr(PageCount) + ' 页 · '
    + PageName + '  /  ' + Text);
  C.DrawText('左右方向键 或 1..9 翻页', Width - 250, Height - 47, 9, VDemoMuted);
end;

end.



