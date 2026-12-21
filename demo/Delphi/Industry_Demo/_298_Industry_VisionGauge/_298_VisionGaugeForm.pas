unit _298_VisionGaugeForm;

{

  Window for demo 298 - machine-vision gauge (VCL).

  Layout lives in _298_VisionGaugeForm.dfm.  This demo differs from the control-chart
  one on purpose: an inspection station is read left-to-right as
  "picture -> numbers -> table", so the window is

      header / KPI strip
      +--------------------------------------+-------------------+
      | inspection frame (paint box)          |  why-it-matters   |
      +------------------+-------------------+  memo             |
      | edge profile     |  pad table        |                   |
      | (paint box)      |  (TStringGrid!)   |                   |
      +------------------+-------------------+-------------------+

  The pad table is a real TStringGrid, not letters painted on a bitmap: it can
  be selected, copied and exported, which is what an inspector actually does.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Grids,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, LearnDemo.VclHost,
  _298_VisionGaugeScene;

type
  TVisionGaugeForm = class(TForm)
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
    PanelCenter: TPanel;
    PanelFrame: TPanel;
    PaintFrame: TPaintBox;
    PanelStrip: TPanel;
    PanelProfile: TPanel;
    PaintProfile: TPaintBox;
    PanelTable: TPanel;
    LblTableTitle: TLabel;
    GridBlobs: TStringGrid;
    PanelInfo: TPanel;
    LblInfoTitle: TLabel;
    MemoInfo: TMemo;
    PanelBottom: TPanel;
    BtnRemeasure: TButton;
    BtnExportCsv: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintFramePaint(Sender: TObject);
    procedure PaintProfilePaint(Sender: TObject);
    procedure BtnRemeasureClick(Sender: TObject);
    procedure BtnExportCsvClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TVisionGaugeScene;
    FFrame, FProfile: TLearnCanvas;
    FFrameBitmap, FProfileBitmap: TBitmap;
    FSeed: Int64;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure FillGrid;
    procedure UpdateStatus(const ANote: string);
    function ExportCsv(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  DemoForm298: TVisionGaugeForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_298_Industry_VisionGauge';

procedure TVisionGaugeForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  { The output folder is the executable folder, so no directory has to exist
    beforehand; the trace and every export land beside the .exe. }
  FFrameBitmap := TBitmap.Create;
  FFrameBitmap.PixelFormat := pf24bit;
  FProfileBitmap := TBitmap.Create;
  FProfileBitmap.PixelFormat := pf24bit;
  FSeed := 20261127;

  { A stage trace next to the pictures is the only way to locate a fault in a
    GUI process that has no console. }
  FScene := TVisionGaugeScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('公差不可能比量具更严');
  MemoInfo.Lines.Add('0.05 mm/像素时，0.1 像素的边缘误差');
  MemoInfo.Lines.Add('已经是 5 微米：先做 GRR，再谈能力。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('数据与算法');
  MemoInfo.Lines.Add('灰度均值平面 → 亚像素梯度质心');
  MemoInfo.Lines.Add('→ 阈值分割 + 8 连通域。');
  MemoInfo.Lines.Add('宽度取第 200 行，避开所有焊盘。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('焊盘表');
  MemoInfo.Lines.Add('面积 ≥ 100 像素才入表；');
  MemoInfo.Lines.Add('8×8 的灰尘点因此被滤掉。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('常见错误');
  MemoInfo.Lines.Add('“非零即前景”当阈值；');
  MemoInfo.Lines.Add('在跨过焊盘的那一行量宽度；');
  MemoInfo.Lines.Add('每帧的平面对象不释放。');
  MemoInfo.SelStart := 0;

  UpdateKpi;
  FillGrid;
  UpdateStatus('样本已生成');
end;

procedure TVisionGaugeForm.FormDestroy(Sender: TObject);
begin
  FFrame.Free;
  FProfile.Free;
  FFrameBitmap.Free;
  FProfileBitmap.Free;
  FScene.Free;
end;

procedure TVisionGaugeForm.FormShow(Sender: TObject);
begin
  RenderAll;
end;

procedure TVisionGaugeForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TVisionGaugeForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TVisionGaugeForm.RenderAll;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FFrame, FScene.DrawFrame, FFrameBitmap,
    PaintFrame.ClientWidth, PaintFrame.ClientHeight, VDemoBg, Ms);
  FRenderMs := Ms;
  DemoRenderToBitmap(FProfile, FScene.DrawProfileStrip, FProfileBitmap,
    PaintProfile.ClientWidth, PaintProfile.ClientHeight, VDemoBg, Ms);
  PaintFrame.Invalidate;
  PaintProfile.Invalidate;
end;

procedure TVisionGaugeForm.PaintFramePaint(Sender: TObject);
begin
  if (FFrameBitmap <> nil) and (FFrameBitmap.Width > 0) then
      PaintFrame.Canvas.Draw(0, 0, FFrameBitmap)
  else
    begin
      PaintFrame.Canvas.Brush.Color := VDemoBg;
      PaintFrame.Canvas.FillRect(PaintFrame.ClientRect);
    end;
end;

procedure TVisionGaugeForm.PaintProfilePaint(Sender: TObject);
begin
  if (FProfileBitmap <> nil) and (FProfileBitmap.Width > 0) then
      PaintProfile.Canvas.Draw(0, 0, FProfileBitmap)
  else
    begin
      PaintProfile.Canvas.Brush.Color := VDemoBg;
      PaintProfile.Canvas.FillRect(PaintProfile.ClientRect);
    end;
end;

procedure TVisionGaugeForm.UpdateKpi;
begin
  Cap1.Caption := '本体宽度';
  Val1.Caption := VFmtNum(FScene.GaugeMM, 3);
  Det1.Caption := '毫米 ／ 0.05 mm/像素';

  Cap2.Caption := '边缘强度';
  Val2.Caption := VFmtNum(FScene.LeftStrength, 0) + ' / ' + VFmtNum(FScene.RightStrength, 0);
  Det2.Caption := '灰度级 ／ 越大越锐';

  Cap3.Caption := '焊盘数量';
  Val3.Caption := IntToStr(FScene.BlobCount);
  Det3.Caption := '面积 ≥ 100 像素';

  Cap4.Caption := '最小填充率';
  Val4.Caption := VFmtNum(FScene.MinFill, 3);
  Det4.Caption := '圆盘约 0.78 ／ 缺口 0.92';

  { Colour is a verdict, not decoration: three pads or the window says so. }
  if FScene.BlobCount <> 3 then
      Val3.Font.Color := $002020C0
  else
      Val3.Font.Color := $0050A050;
end;

procedure TVisionGaugeForm.FillGrid;
var
  I: Integer;
begin
  GridBlobs.RowCount := FScene.BlobCount + 1;
  GridBlobs.Cells[0, 0] := '序号';
  GridBlobs.Cells[1, 0] := '面积';
  GridBlobs.Cells[2, 0] := '质心 X';
  GridBlobs.Cells[3, 0] := '质心 Y';
  GridBlobs.Cells[4, 0] := '填充率';
  GridBlobs.Cells[5, 0] := '长宽比';
  for I := 0 to FScene.BlobCount - 1 do
    begin
      GridBlobs.Cells[0, I + 1] := IntToStr(I + 1);
      GridBlobs.Cells[1, I + 1] := IntToStr(FScene.BlobArea[I]);
      GridBlobs.Cells[2, I + 1] := VFmtNum(FScene.BlobCentroidX[I], 1);
      GridBlobs.Cells[3, I + 1] := VFmtNum(FScene.BlobCentroidY[I], 1);
      GridBlobs.Cells[4, I + 1] := VFmtNum(FScene.BlobFill[I], 3);
      GridBlobs.Cells[5, I + 1] := VFmtNum(FScene.BlobElongation[I], 3);
    end;
end;

procedure TVisionGaugeForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('样本种子 %d ｜ 焊盘 %d ｜ 绘图区 %dx%d ｜ 重绘 %.0f ms ｜ %s',
    [FSeed, FScene.BlobCount, PaintFrame.ClientWidth, PaintFrame.ClientHeight,
     FRenderMs, ANote]);
end;

procedure TVisionGaugeForm.BtnRemeasureClick(Sender: TObject);
begin
  FSeed := FSeed + 7919;
  FScene.Resample(FSeed);
  UpdateKpi;
  FillGrid;
  RenderAll;
  UpdateStatus('已重新测量');
end;

function TVisionGaugeForm.ExportCsv(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Lines := TStringList.Create;
  try
    Lines.Add('index,area,centroid_x,centroid_y,fill_ratio,elongation');
    for I := 0 to FScene.BlobCount - 1 do
        Lines.Add(Format('%d,%d,%.3f,%.3f,%.4f,%.4f',
          [I + 1, FScene.BlobArea[I], FScene.BlobCentroidX[I],
           FScene.BlobCentroidY[I], FScene.BlobFill[I], FScene.BlobElongation[I]]));
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TVisionGaugeForm.BtnExportCsvClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('blobs', '.csv');
  if ExportCsv(FileName) then
      UpdateStatus('焊盘表已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TVisionGaugeForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 298 ／ 机器视觉测量台' + sLineBreak + sLineBreak
    + '一帧合成图像上做两件事：亚像素边缘测宽、亮焊盘分割。' + sLineBreak
    + '算法：Z.Industry.VisionMeasure + CVTOOL 连通域。' + sLineBreak + sLineBreak
    + '焊盘表是真表格，可以选中复制，也能导出 CSV。');
end;

procedure TVisionGaugeForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TVisionGaugeForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FFrame = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FFrame.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TVisionGaugeForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
end;

function TVisionGaugeForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TVisionGaugeForm.FaultCount: Integer;
var
  Lines: TStringList;
  I: Integer;
  T: string;
begin
  Result := 1;
  Lines := TStringList.Create;
  try
    Lines.Text := ReportText;
    for I := 0 to Lines.Count - 1 do
      begin
        T := Trim(Lines[I]);
        if Pos('TOTAL_FAIL=', UpperCase(T)) = 1 then
            Result := StrToIntDef(Copy(T, Length('TOTAL_FAIL=') + 1, MaxInt), 1);
      end;
  finally
    Lines.Free;
  end;
end;

procedure TVisionGaugeForm.ForceRender;
begin
  RenderAll;
  UpdateStatus('自检渲染');
end;

end.
