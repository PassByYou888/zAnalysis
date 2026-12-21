unit _298_VisionGaugeForm;

{

  Window for demo 298 - machine-vision gauge.  FPC/LCL port of
  S:\Industry_Demo\_298_Industry_VisionGauge\_298_VisionGaugeForm.pas.

  An inspection station is read left-to-right as "picture -> numbers -> table",
  so the window is

      header / KPI strip
      +--------------------------------------+-------------------+
      | inspection frame (paint box)         |  why-it-matters   |
      +------------------+-------------------+  memo             |
      | edge profile     |  pad table        |                   |
      | (paint box)      |  (TStringGrid)    |                   |
      +------------------+-------------------+-------------------+

  The pad table is a real TStringGrid, not letters painted on a bitmap: it can
  be selected, copied and exported, which is what an inspector actually does.

  Port notes against the Delphi build:
    * Vcl.* units became LCL units; TGridPanel does not exist in LCL, so the
      four designed KPI cells are equalised by LayoutKpiCells from FormResize -
      the cells themselves are still declared in the .lfm, never built in code;
    * DemoRenderToBitmap from LearnDemo.VclHost does not exist here; the same
      three lines (canvas.SetSize, scene.Draw*, RasterToBitmap) live in
      RenderAll, because this demo has two paint boxes, not one;
    * the window capture and the evidence log moved to IndustryDemo.Host, so
      the port does not carry a private copy of PrintWindow.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, LCLType,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _298_VisionGaugeScene;

type
  TVisionGaugeForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSubtitle: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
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
    { The parameter is not called Action: TForm already publishes an Action
      property, and a parameter of that name collides with it in fpc. }
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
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
    { Graphics.TBitmap, not TBitmap: the Windows unit declares its own TBitmap
      record and shadows the one from Graphics. }
    FFrameBitmap, FProfileBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure FillGrid;
    procedure UpdateStatus(const ANote: string);
    procedure LayoutKpiCells;
    function ExportCsv(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _298_VisionGaugeForm too, so the global instance needs a
    name that does not repeat the unit identifier. }
  DemoForm: TVisionGaugeForm;

implementation

{$R *.lfm}

{ ------------------------------------------------------------------- window }

procedure TVisionGaugeForm.FormCreate(Sender: TObject);
begin
  { Everything this demo writes lands beside the executable. }
  FOutputDir := DemoExeDir;
  EvidenceBegin('298 industry vision gauge');

  FFrameBitmap := Graphics.TBitmap.Create;
  FFrameBitmap.PixelFormat := pf24bit;
  FProfileBitmap := Graphics.TBitmap.Create;
  FProfileBitmap.PixelFormat := pf24bit;
  FSeed := 20261127;

  { A stage trace next to the pictures is the only way to locate a fault in a
    GUI process that has no console. }
  FScene := TVisionGaugeScene.Create(DemoBoot('_298_Industry_VisionGauge'));
  FScene.Prepare;
  EvidenceNote(Format('scene ready seed=%d gauge=%s blobs=%d',
    [FSeed, DemoNum(FScene.GaugeMM, 3), FScene.BlobCount]));

  SetVDemoChinese(True);

  { The narrative lives in a real memo: it can be scrolled, selected and copied,
    which a paragraph painted into the picture could never be. }
  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('公差不可能比量具更严');
  MemoInfo.Lines.Add('0.05 mm/像素时，0.1 像素的边缘误差');
  MemoInfo.Lines.Add('已经是 5 微米：先做 GRR，再谈能力。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('数据与算法');
  MemoInfo.Lines.Add('灰度均值平面 → 亚像素半对比度穿越');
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

  LayoutKpiCells;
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

procedure TVisionGaugeForm.FormClose(Sender: TObject; var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  { The last state is left beside the exe as <exe>_screen.png, so a human run
    can be reviewed afterwards without repeating the clicks. }
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TVisionGaugeForm.FormShow(Sender: TObject);
begin
  RenderAll;
end;

procedure TVisionGaugeForm.FormResize(Sender: TObject);
begin
  LayoutKpiCells;
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TVisionGaugeForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  I, Slot, Wide: Integer;
begin
  { Each cell carries 4 px of BorderSpacing on both sides, so the strip spends
    8 px on the outer margins and 8 px per cell.  The last cell absorbs the
    remainder, otherwise rounding leaves a 1-3 px gutter at 100 % zoom. }
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  Wide := PanelKpi.ClientWidth - 40;
  Slot := Wide div 4;
  for I := 0 to 2 do
      Cells[I].Width := Slot;
  Cells[3].Width := Wide - 3 * Slot;
end;

procedure TVisionGaugeForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------ drawing }

procedure TVisionGaugeForm.RenderAll;
var
  W, H: Integer;
  Tick: QWord;
begin
  W := PaintFrame.ClientWidth;
  H := PaintFrame.ClientHeight;
  if (W >= 80) and (H >= 80) then
    begin
      Tick := GetTickCount64;
      if FFrame = nil then
        begin
          FFrame := NewLearnCanvas;
          { Z.DrawEngine rasterises CJK itself; the flag and the face name are
            kept only so the scene code ports without edits. }
          FFrame.NativeText := True;
          FFrame.FontFace := 'Microsoft YaHei UI';
        end;
      FFrame.SetSize(W, H, VDemoBg);
      FScene.DrawFrame(FFrame, 0, 0, W, H);
      FFrame.Flush;
      RasterToBitmap(FFrame, FFrameBitmap);
      PaintFrame.Invalidate;
      FRenderMs := GetTickCount64 - Tick;
    end;

  W := PaintProfile.ClientWidth;
  H := PaintProfile.ClientHeight;
  if (W >= 80) and (H >= 60) then
    begin
      if FProfile = nil then
        begin
          FProfile := NewLearnCanvas;
          FProfile.NativeText := True;
          FProfile.FontFace := 'Microsoft YaHei UI';
        end;
      FProfile.SetSize(W, H, VDemoBg);
      FScene.DrawProfileStrip(FProfile, 0, 0, W, H);
      FProfile.Flush;
      RasterToBitmap(FProfile, FProfileBitmap);
      PaintProfile.Invalidate;
    end;

  EvidenceNote(Format('render %dx%d %.0f ms', [PaintFrame.ClientWidth,
    PaintFrame.ClientHeight, FRenderMs]));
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

{ ---------------------------------------------------------------- KPI cells }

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
      Val3.Font.Color := clRed
  else
      Val3.Font.Color := clGreen;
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

{ ------------------------------------------------------------------ buttons }

procedure TVisionGaugeForm.BtnRemeasureClick(Sender: TObject);
begin
  FSeed := FSeed + 7919;
  FScene.Resample(FSeed);
  UpdateKpi;
  FillGrid;
  RenderAll;
  UpdateStatus('已重新测量');
  EvidenceNote(Format('remeasure seed=%d gauge=%s blobs=%d',
    [FSeed, DemoNum(FScene.GaugeMM, 3), FScene.BlobCount]));
end;

function TVisionGaugeForm.ExportCsv(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('index,area,centroid_x,centroid_y,fill_ratio,elongation');
    for I := 0 to FScene.BlobCount - 1 do
        Lines.Add(Format('%d,%d,%.3f,%.3f,%.4f,%.4f',
          [I + 1, FScene.BlobArea[I], FScene.BlobCentroidX[I],
           FScene.BlobCentroidY[I], FScene.BlobFill[I], FScene.BlobElongation[I]]));
    Lines.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TVisionGaugeForm.BtnExportCsvClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoFile('blobs', '.csv');
  if ExportCsv(FileName) then
    begin
      UpdateStatus('焊盘表已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TVisionGaugeForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 298 ／ 机器视觉测量台' + sLineBreak + sLineBreak
    + '一帧合成图像上做两件事：亚像素边缘测宽、亮焊盘分割。' + sLineBreak
    + '算法：Z.Industry.VisionMeasure + CVTOOL 连通域。' + sLineBreak + sLineBreak
    + '焊盘表是真表格，可以选中复制，也能导出 CSV。');
  EvidenceNote('about shown');
end;

procedure TVisionGaugeForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

procedure TVisionGaugeForm.ForceRender;
begin
  { A resize that arrives while the form is still hidden leaves the paint boxes
    at their design size; the self test calls this once the window is up. }
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TVisionGaugeForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FFrame = nil then
      Exit;
  FFrame.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok=' + BoolToStr(Result, True));
end;

function TVisionGaugeForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TVisionGaugeForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TVisionGaugeForm.FaultCount: Integer;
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
