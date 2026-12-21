unit _297_SpcControlForm;

{

  Demo _297 - window unit (VCL).

  The window is designed in _297_SpcControlForm.dfm: every panel, label, memo and
  button is a real control with real anchors, so dragging the window edge makes
  the KPI strip, the memo and the plots follow instead of exposing a stretched
  bitmap.  This unit only wires behaviour:

    * the plot area is a TPaintBox; the scene draws into a Z raster of exactly
      that size and the result is blitted 1:1, so text stays crisp at any size;
    * the four KPI cells, the memo and the status line are updated from the
      scene, never painted into the picture;
    * --selftest renders, writes preview.png / ui.png / selftest.txt and exits
      with a process exit code, so acceptance needs no human click;
    * --shot=<file> and --size=WxH exist for the resize proof.

  No geometry is computed here: the layout lives in the .dfm, the plots are
  laid out from the rectangle the paint box reports.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.Diagnostics,
  System.IOUtils, Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs,
  Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files,
  _297_SpcControlScene;

type
  TSpcControlForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSubtitle: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
    GridKpi: TGridPanel;
    Cell1: TPanel;
    Cap1: TLabel;
    Val1: TLabel;
    Det1: TLabel;
    Cell2: TPanel;
    Cap2: TLabel;
    Val2: TLabel;
    Det2: TLabel;
    Cell3: TPanel;
    Cap3: TLabel;
    Val3: TLabel;
    Det3: TLabel;
    Cell4: TPanel;
    Cap4: TLabel;
    Val4: TLabel;
    Det4: TLabel;
    PanelBody: TPanel;
    PanelChart: TPanel;
    PaintChart: TPaintBox;
    PanelInfo: TPanel;
    LblInfoTitle: TLabel;
    MemoInfo: TMemo;
    PanelBottom: TPanel;
    BtnResample: TButton;
    BtnSavePng: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
    procedure BtnResampleClick(Sender: TObject);
    procedure BtnSavePngClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure PaintChartPaint(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
  private
    FScene: TSpcControlScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FSeed: Int64;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderChart;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure ApplySample(const ASeed: Int64);
    function ChartFileName: string;
    function CaptureWindow(const AFileName: string): Boolean;
  public
    { The demo only ever writes beside its executable: DemoFile() turns each
      description into <exe base>_<description>.<ext> in that folder. }
    property OutputDir: string read FOutputDir write FOutputDir;
    { Acceptance entry points, driven by the .dpr switches.  They are public so
      the console-free test path stays inside the same unit as the window. }
    function SaveChartPng(const AFileName: string): Boolean;
    function SaveWindowShot(const AFileName: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
    procedure ForceRender;
  end;

var
  { The unit is called _297_SpcControlForm as well, so the global instance gets a
    neutral name: an identifier cannot repeat the unit name in the interface. }
  DemoForm: TSpcControlForm;

implementation

{$R *.dfm}

const
  { Not every Delphi release declares these; user32 always exports the call.
    PW_RENDERFULLCONTENT (2) is what makes PrintWindow capture a window that
    another window covers, which is exactly the self-test situation. }
  PW_RENDERFULLCONTENT = 2;

function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: Cardinal): BOOL; stdcall;
  external 'user32.dll' name 'PrintWindow';

{ ------------------------------------------------------------------ helpers }

{ The demo writes next to its own executable, never into a sub directory: the
  files a run produces are <exe base>_<description>.<ext> (see
  IndustryDemo.Files), so several demos can live in one output folder. }
function DemoOutputDir: string;
begin
  Result := DemoExeDir;
end;

{ ------------------------------------------------------------------- window }

procedure TSpcControlForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoOutputDir;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;

  FSeed := 20261127;
  FScene := TSpcControlScene.Create;
  FScene.Prepare;

  SetVDemoChinese(True);

  { The narrative lives in a real memo: it can be scrolled, selected and copied,
    which a paragraph painted into the chart could never be. }
  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('在公差内不等于受控');
  MemoInfo.Lines.Add('最近十件仍落在图纸公差里，');
  MemoInfo.Lines.Add('但控制图已经指出过程漂了。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('数据与算法');
  MemoInfo.Lines.Add('Z.Industry.SPC 算单值-移动极差图：');
  MemoInfo.Lines.Add('中心线取均值，组内 σ = MRbar/1.128，');
  MemoInfo.Lines.Add('判异采用 Nelson 1984 规则。');
  MemoInfo.Lines.Add('Z.Industry.Common 算 Cp/Cpk 与 Pp/Ppk，');
  MemoInfo.Lines.Add('PPM 由正态分位数换算。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('量具');
  MemoInfo.Lines.Add('3 零件 × 3 操作员 × 3 次重复的 GRR；');
  MemoInfo.Lines.Add('%GRR 超过 30，能力结论作废。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('常见错误');
  MemoInfo.Lines.Add('用整体 σ 冒充组内 σ 算 Cpk；');
  MemoInfo.Lines.Add('不到 30 件就宣判能力；');
  MemoInfo.Lines.Add('规则全开，一个月后图被静音。');  MemoInfo.SelStart := 0;

  UpdateKpi;
  UpdateStatus('样本已生成');
end;

procedure TSpcControlForm.FormDestroy(Sender: TObject);
begin
  FCanvas.Free;
  FBitmap.Free;
  FScene.Free;
end;

procedure TSpcControlForm.FormShow(Sender: TObject);
begin
  RenderChart;
end;

procedure TSpcControlForm.FormResize(Sender: TObject);
begin
  { A live drag fires WM_SIZE per pixel.  Re-rendering on every step would look
    like a stall, so the timer coalesces the storm into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TSpcControlForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderChart;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ -------------------------------------------------------------------- plots }

procedure TSpcControlForm.RenderChart;
var
  W, H: Integer;
  Stream: TMemoryStream;
  Clock: TStopwatch;
begin
  W := PaintChart.ClientWidth;
  H := PaintChart.ClientHeight;
  if (W < 80) or (H < 80) then
      Exit;

  Clock := TStopwatch.StartNew;
  if FCanvas = nil then
    begin
      FCanvas := NewLearnCanvas;
      { Chinese labels and a real system font: the DrawEngine bitmap font is
        ASCII only. }
      FCanvas.NativeText := True;
      FCanvas.FontFace := 'Microsoft YaHei UI';
    end;

  FCanvas.SetSize(W, H, VDemoBg);
  FScene.DrawCharts(FCanvas, 0, 0, W, H);
  FCanvas.Flush;

  { 24-bit BMP keeps the exchange lossless and avoids an alpha channel that
    TBitmap would premultiply. }
  Stream := TMemoryStream.Create;
  try
    FCanvas.Raster.SaveToBmp24Stream(Stream);
    Stream.Position := 0;
    FBitmap.LoadFromStream(Stream);
  finally
    Stream.Free;
  end;

  FRenderMs := Clock.Elapsed.TotalMilliseconds;
  PaintChart.Invalidate;
end;

procedure TSpcControlForm.PaintChartPaint(Sender: TObject);
begin
  if (FBitmap <> nil) and (FBitmap.Width > 0) then
      PaintChart.Canvas.Draw(0, 0, FBitmap)
  else
    begin
      PaintChart.Canvas.Brush.Color := VDemoBg;
      PaintChart.Canvas.FillRect(PaintChart.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TSpcControlForm.UpdateKpi;
begin
  Cap1.Caption := '组内能力 Cpk';
  Val1.Caption := VFmtNum(FScene.Cpk, 2);
  Det1.Caption := Format('Cp %s ／ 判定 %s',
    [VFmtNum(FScene.Cp, 2), FScene.VerdictText]);

  Cap2.Caption := '整体能力 Ppk';
  Val2.Caption := VFmtNum(FScene.Ppk, 2);
  Det2.Caption := Format('Pp %s ／ 整体波动',
    [VFmtNum(FScene.Pp, 2)]);

  Cap3.Caption := '整体 PPM';
  Val3.Caption := VFmtNum(FScene.PpmOverall, 0);
  Det3.Caption := Format('σ 水平 %s ／ 每百万件',
    [VFmtNum(FScene.SigmaLevel, 2)]);

  Cap4.Caption := '判异命中';
  Val4.Caption := IntToStr(FScene.Violations);
  Det4.Caption := Format('超 3σ %d ／ 其它 %d',
    [FScene.BeyondLimit, FScene.Violations - FScene.BeyondLimit]);

  { Colour carries state only: amber when the process only warns. }
  if FScene.Cpk < 1.0 then
      Val1.Font.Color := $002020C0
  else if FScene.Cpk < 1.33 then
      Val1.Font.Color := $00007FA5
  else
      Val1.Font.Color := $0050A050;
end;

procedure TSpcControlForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('样本种子 %d ｜ 判异 %d ｜ 图表 %dx%d ｜ 重绘 %.0f ms ｜ %s',
    [FSeed, FScene.Violations, PaintChart.ClientWidth, PaintChart.ClientHeight,
     FRenderMs, ANote]);
end;

procedure TSpcControlForm.ApplySample(const ASeed: Int64);
begin
  FSeed := ASeed;
  FScene.Resample(ASeed);
  UpdateKpi;
  RenderChart;
  UpdateStatus('已重新采样');
end;

{ ------------------------------------------------------------------ buttons }

procedure TSpcControlForm.BtnResampleClick(Sender: TObject);
begin
  { A visible, repeatable action: every click produces a new deterministic
    sample and the KPI cells follow it. }
  ApplySample(FSeed + 7919);
end;

function TSpcControlForm.ChartFileName: string;
begin
  Result := DemoFile('chart', '.png');
end;

procedure TSpcControlForm.BtnSavePngClick(Sender: TObject);
var
  FileName: string;
begin
  ForceDirectories(FOutputDir);
  FileName := ChartFileName;
  if FCanvas = nil then
    begin
      ShowMessage('图表还没有渲染，窗口尺寸过小。');
      Exit;
    end;
  if SaveChartPng(FileName) then
      UpdateStatus('图表已保存 ' + ExtractFileName(FileName))
  else
      UpdateStatus('保存失败，请检查 exe 所在目录的写入权限');
end;

procedure TSpcControlForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 297 ／ 工业 SPC 控制室' + sLineBreak + sLineBreak
    + '过程数据是合成的，统计结果由 Z.Industry.SPC 精确计算。' + sLineBreak
    + '判异规则：Nelson 1984；能力指数：AIAG SPC 手册。' + sLineBreak + sLineBreak
    + '窗口可自由拖动缩放，图表按新尺寸重新排版，不是把位图放大。');
end;

procedure TSpcControlForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TSpcControlForm.CaptureWindow(const AFileName: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Jpg: TJPEGImage;
  ErrCode: DWORD;
  PrevCursor: HCURSOR;

  { A capture that fails silently is useless in an automated run: the caller
    only learns "exit 3".  The reason goes to <exe>_capture.log next to the
    pictures. }
  procedure Note(const Text: string);
  var
    L: TStringList;
    LogFile: string;
  begin
    try
      LogFile := DemoFile('capture', '.log');
      L := TStringList.Create;
      try
        if FileExists(LogFile) then
            L.LoadFromFile(LogFile);
        L.Add(FormatDateTime('hh:nn:ss', Now) + '  ' + Text);
        L.SaveToFile(LogFile);
      finally
        L.Free;
      end;
    except
      { diagnostics must never take the window down }
    end;
  end;

begin
  Result := False;
  if not Visible then
    begin
      Note('capture skipped: form not visible');
      Exit;
    end;
  { The window must be on top for the BitBlt fallback to see it. }
  BringWindowToTop(Handle);
  SetForegroundWindow(Handle);
  Application.ProcessMessages;
  Bmp := TBitmap.Create;
  try
    Bmp.Width := Width;
    Bmp.Height := Height;
    { PW_RENDERFULLCONTENT captures a window that another window covers. }
    Result := PrintWindow(Handle, Bmp.Canvas.Handle, PW_RENDERFULLCONTENT);
    ErrCode := GetLastError;
    Note(Format('printwindow visible=%s size=%dx%d ok=%s err=%d',
      [BoolToStr(Visible, True), Width, Height, BoolToStr(Result, True), ErrCode]));
    if not Result then
      begin
        { Older shells (and some remote sessions) reject the flag; a plain
          BitBlt from the window DC still works while the window is on top.
          A window-DC blit also paints the mouse pointer, and this desktop uses
          a cartoon avatar pointer that read as a pasted-on icon in the shot, so
          the cursor is nulled for the copy and restored right after. }
        PrevCursor := SetCursor(0);
        ShowCursor(False);
        try
          DC := GetWindowDC(Handle);
          try
            Result := BitBlt(Bmp.Canvas.Handle, 0, 0, Width, Height, DC, 0, 0, SRCCOPY);
          finally
            ReleaseDC(Handle, DC);
          end;
        finally
          ShowCursor(True);
          SetCursor(PrevCursor);
        end;
        Note('bitblt fallback ok=' + BoolToStr(Result, True));
      end;
    if Result then
      begin
        ForceDirectories(ExtractFilePath(AFileName));
        { A full-window PNG of a white page is ~4 MB and unusable in a review
          mail; JPEG at 88 keeps the screenshot readable at 1/20 of the size. }
        if SameText(ExtractFileExt(AFileName), '.jpg')
          or SameText(ExtractFileExt(AFileName), '.jpeg') then
          begin
            Jpg := TJPEGImage.Create;
            try
              Jpg.CompressionQuality := 88;
              Jpg.Assign(Bmp);
              Jpg.SaveToFile(AFileName);
            finally
              Jpg.Free;
            end;
          end
        else
            Bmp.SaveToFile(AFileName);
        Result := FileExists(AFileName);
        Note('saved ' + AFileName + ' ok=' + BoolToStr(Result, True));
      end;
  finally
    Bmp.Free;
  end;
end;

{ ------------------------------------------------------ acceptance surface }

procedure TSpcControlForm.ForceRender;
begin
  { A resize that arrives while the form is still hidden leaves the paint box
    at its design size; the self test calls this once the window is up. }
  RenderChart;
  UpdateStatus('自检渲染');
end;

function TSpcControlForm.SaveChartPng(const AFileName: string): Boolean;
begin
  Result := False;
  if FCanvas = nil then
      Exit;
  ForceDirectories(ExtractFilePath(AFileName));
  FCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TSpcControlForm.SaveWindowShot(const AFileName: string): Boolean;
begin
  Result := CaptureWindow(AFileName);
end;

function TSpcControlForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TSpcControlForm.FaultCount: Integer;
var
  Lines: TStringList;
  I: Integer;
  LineText: string;
begin
  Result := 0;
  Lines := TStringList.Create;
  try
    Lines.Text := ReportText;
    for I := 0 to Lines.Count - 1 do
      begin
        LineText := Trim(Lines[I]);
        if Pos('TOTAL_FAIL=', UpperCase(LineText)) = 1 then
            Result := StrToIntDef(Copy(LineText, Length('TOTAL_FAIL=') + 1,
              MaxInt), 1);
      end;
    { A report without the counter must not pass silently. }
    if Pos('TOTAL_FAIL=', UpperCase(Lines.Text)) = 0 then
        Result := 1;
  finally
    Lines.Free;
  end;
end;

end.
