unit _307_PickingDeskForm;

{

  Window for demo 307 - warehouse picking desk (LCL).

  Ported from S:\Industry_Demo\_307_Logistics_Picking\_307_PickingDeskForm.pas.

  The page a DC manager opens before a layout review: the aisle map with one
  order's tour drawn on it, the five steps a picking problem is usually sold in,
  and the zone split with the labour bill that pays for it.

      header / KPI strip (metres per order, walk share, walk hours, saving)
      +------------------------------------+----------------------------+
      | aisle map + 2-opt tour (big)       | five steps of walking      |
      |                                    | (painted)                  |
      |                                    |----------------------------|
      |                                    | zone split + labour bill   |
      +------------------------------------+----------------------------+

  Port notes:
    * TGridPanel does not exist in LCL: the four KPI cells are alLeft and are
      sized by LayoutKpiCells over the strip minus its own 4px padding, which is
      what the VCL grid divided;
    * VCL AlignWithMargins + Margins became BorderSpacing; the two dark cards on
      the right keep their 8px top gutter, which is visible because the body
      behind them is the light background;
    * three charts, three TLearnCanvas and three bitmaps, each rendered at
      exactly the size its paint box hands over;
    * the batch combo cannot carry an index while the window is being created
      (the win32 widgetset applies it to a half-built list box and fails with an
      invalid handle), so the selection is applied in FormShow behind a flag;
    * every caption is '--' in the .lfm and assigned here, so the designer file
      stays ASCII and cannot be turned into mojibake by a converter.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, LCLType, LazUTF8,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _307_PickingDeskScene;

type
  TPickingDeskForm = class(TForm)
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
    PanelSide: TPanel;
    PanelSteps: TPanel;
    LblStepsTitle: TLabel;
    PaintSteps: TPaintBox;
    PanelZones: TPanel;
    LblZonesTitle: TLabel;
    PaintZones: TPaintBox;
    PanelMap: TPanel;
    LblMapTitle: TLabel;
    LblMapTag: TLabel;
    PaintMap: TPaintBox;
    PanelBottom: TPanel;
    BtnResample: TButton;
    LblBatchCap: TLabel;
    ComboBatch: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintMapPaint(Sender: TObject);
    procedure PaintStepsPaint(Sender: TObject);
    procedure PaintZonesPaint(Sender: TObject);
    procedure BtnResampleClick(Sender: TObject);
    procedure ComboBatchChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPickingDeskScene;
    FMapCanvas, FStepsCanvas, FZonesCanvas: TLearnCanvas;
    FMapBitmap, FStepsBitmap, FZonesBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    { Set while the initial combo selection is applied, so a programmatic
      selection does not re-solve the tours before the first full pass. }
    FSilent: Boolean;
    FRenderMs: Double;
    procedure RenderAll;
    procedure RenderMap;
    procedure LayoutCards;
    procedure LayoutKpiCells;
    procedure UpdateKpi;
    procedure UpdateTag;
    procedure UpdateStatus(const ANote: string);
    function ExportPicking(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _307_PickingDeskForm as well, so the instance cannot be. }
  DemoForm307: TPickingDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_307_Logistics_Picking';

procedure TPickingDeskForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('307 logistics picking');

  FMapBitmap := Graphics.TBitmap.Create;
  FMapBitmap.PixelFormat := pf24bit;
  FStepsBitmap := Graphics.TBitmap.Create;
  FStepsBitmap.PixelFormat := pf24bit;
  FZonesBitmap := Graphics.TBitmap.Create;
  FZonesBitmap.PixelFormat := pf24bit;
  FSeed := 20261207;

  EvidenceNote('stage create.scene.begin');
  FScene := TPickingDeskScene.Create(DemoBoot(DemoFolder));
  FScene.Prepare;
  EvidenceNote(Format('scene ready base=%s slotted=%s batched=%s',
    [DemoNum(FScene.StepMetres(0), 2), DemoNum(FScene.StepMetres(4), 2),
     DemoNum(FScene.SavingMoney, 2)]));
  SetVDemoChinese(True);

  { Captions live here, not in the .lfm: the designer file stays ASCII and a non
    ASCII literal in it is a mojibake trap no converter catches. }
  Caption := '307 仓储拣选台 — 库内路径 / 分区 / 人工账';
  LblTitle.Caption := '仓储拣选效率台';
  LblSubtitle.Caption := '307 · 物流 · 一张库位图、五级行走台阶、一张人工账 · '
    + '行走按通道直角量，省下来的分钟按工时价折成钱';
  BtnClose.Caption := '关闭';
  LblMapTitle.Caption := '库内布局与拣货路径';
  LblStepsTitle.Caption := '单均行走的五个台阶';
  LblZonesTitle.Caption := '库位分区与人工账';
  BtnResample.Caption := '换一天订单';
  BtnExport.Caption := '导出拣货 CSV';
  BtnAbout.Caption := '关于';
  LblBatchCap.Caption := '合并单数';

  ComboBatch.Items.Clear;
  ComboBatch.Items.Add('2 单');
  ComboBatch.Items.Add('3 单');
  ComboBatch.Items.Add('4 单');
  ComboBatch.Items.Add('5 单');
  { The index is applied in FormShow: see the note in the port header. }

  EvidenceNote('stage create.captions.done');
  UpdateTag;
  LayoutKpiCells;
  FRenderMs := 0;
end;

procedure TPickingDeskForm.FormDestroy(Sender: TObject);
begin
  FMapCanvas.Free;
  FStepsCanvas.Free;
  FZonesCanvas.Free;
  FMapBitmap.Free;
  FStepsBitmap.Free;
  FZonesBitmap.Free;
  FScene.Free;
end;

procedure TPickingDeskForm.FormClose(Sender: TObject;
  var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TPickingDeskForm.FormShow(Sender: TObject);
begin
  { Controls are filled once the window exists, so the first paint already shows
    real numbers and a resample only touches live controls. }
  EvidenceNote('stage show.begin');
  if FSilent or (ComboBatch.ItemIndex < 0) then
    begin
      FSilent := True;
      try
        if ComboBatch.ItemIndex < 0 then
            ComboBatch.ItemIndex := Max(0, Min(3, FScene.BatchCount - 2));
      finally
        FSilent := False;
      end;
    end;
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
  EvidenceNote('stage show.render.done');
end;

procedure TPickingDeskForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPickingDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  LayoutKpiCells;
  LayoutCards;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TPickingDeskForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  I, Wide, Slot: Integer;
begin
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  { The strip is four equal slots here (unlike 306's 34/22/22/22), computed over
    the strip minus its own 4px padding: the .dfm puts GridKpi at Left=4 with
    Width = parent - 8, and using the outer width walks every later card to the
    right. }
  Wide := PanelKpi.ClientWidth - 8;
  Slot := Wide div 4;
  for I := 0 to 2 do
      Cells[I].Width := Slot - 8;
  Cells[3].Width := Wide - 3 * Slot - 8;
end;

{ ------------------------------------------------------------------- charts }

procedure TPickingDeskForm.LayoutCards;
var
  StepsH: Integer;
begin
  { The steps card keeps a floor; when the window gets short the zone card gives
    the height back, since five bars clip sooner than five lines of text. }
  StepsH := (PanelSide.ClientHeight * 46) div 100;
  if StepsH < 288 then
      StepsH := 288;
  if StepsH > PanelSide.ClientHeight - 214 then
      StepsH := PanelSide.ClientHeight - 214;
  if StepsH < 210 then
      StepsH := 210;
  if PanelSteps.Height <> StepsH then
      PanelSteps.Height := StepsH;
end;

procedure TPickingDeskForm.RenderMap;
var
  Ms: QWord;
begin
  { The map is the hero card and the only chart the preview captures. }
  if (PaintMap.ClientWidth < 120) or (PaintMap.ClientHeight < 80) then
      Exit;
  if FMapCanvas = nil then
    begin
      FMapCanvas := NewLearnCanvas;
      FMapCanvas.NativeText := True;
      FMapCanvas.FontFace := 'Microsoft YaHei UI';
    end;
  Ms := GetTickCount64;
  FMapCanvas.SetSize(PaintMap.ClientWidth, PaintMap.ClientHeight, VDemoPanel);
  FScene.DrawMap(FMapCanvas, 0, 0, PaintMap.ClientWidth, PaintMap.ClientHeight);
  FMapCanvas.Flush;
  RasterToBitmap(FMapCanvas, FMapBitmap);
  PaintMap.Invalidate;
  FRenderMs := GetTickCount64 - Ms;
end;

procedure TPickingDeskForm.RenderAll;
var
  Ms: QWord;
begin
  LayoutCards;
  Ms := GetTickCount64;
  if (PaintMap.ClientWidth >= 120) and (PaintMap.ClientHeight >= 80) then
    begin
      if FMapCanvas = nil then
        begin
          FMapCanvas := NewLearnCanvas;
          FMapCanvas.NativeText := True;
          FMapCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FMapCanvas.SetSize(PaintMap.ClientWidth, PaintMap.ClientHeight,
        VDemoPanel);
      FScene.DrawMap(FMapCanvas, 0, 0, PaintMap.ClientWidth,
        PaintMap.ClientHeight);
      FMapCanvas.Flush;
      RasterToBitmap(FMapCanvas, FMapBitmap);
      PaintMap.Invalidate;
    end;

  if (PaintSteps.ClientWidth >= 120) and (PaintSteps.ClientHeight >= 80) then
    begin
      if FStepsCanvas = nil then
        begin
          FStepsCanvas := NewLearnCanvas;
          FStepsCanvas.NativeText := True;
          FStepsCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FStepsCanvas.SetSize(PaintSteps.ClientWidth, PaintSteps.ClientHeight,
        VDemoPanel);
      FScene.DrawSteps(FStepsCanvas, 0, 0, PaintSteps.ClientWidth,
        PaintSteps.ClientHeight);
      FStepsCanvas.Flush;
      RasterToBitmap(FStepsCanvas, FStepsBitmap);
      PaintSteps.Invalidate;
    end;

  if (PaintZones.ClientWidth >= 120) and (PaintZones.ClientHeight >= 80) then
    begin
      if FZonesCanvas = nil then
        begin
          FZonesCanvas := NewLearnCanvas;
          FZonesCanvas.NativeText := True;
          FZonesCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FZonesCanvas.SetSize(PaintZones.ClientWidth, PaintZones.ClientHeight,
        VDemoPanel);
      FScene.DrawZones(FZonesCanvas, 0, 0, PaintZones.ClientWidth,
        PaintZones.ClientHeight);
      FZonesCanvas.Flush;
      RasterToBitmap(FZonesCanvas, FZonesBitmap);
      PaintZones.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render map %dx%d steps %dx%d zones %dx%d card=%d %.0f ms',
    [PaintMap.ClientWidth, PaintMap.ClientHeight,
     PaintSteps.ClientWidth, PaintSteps.ClientHeight,
     PaintZones.ClientWidth, PaintZones.ClientHeight, PanelSteps.Height,
     FRenderMs]));
end;

procedure TPickingDeskForm.PaintMapPaint(Sender: TObject);
begin
  { A paint box laid out after the last render would blit a bitmap of the wrong
    size, or nothing at all: re-render instead of showing stale pixels. }
  if (FMapBitmap = nil) or (FMapBitmap.Width <> PaintMap.ClientWidth)
    or (FMapBitmap.Height <> PaintMap.ClientHeight) then
      RenderMap;
  if (FMapBitmap <> nil) and (FMapBitmap.Width > 0) then
      PaintMap.Canvas.Draw(0, 0, FMapBitmap)
  else
    begin
      PaintMap.Canvas.Brush.Color := VDemoPanel;
      PaintMap.Canvas.FillRect(PaintMap.ClientRect);
    end;
end;

procedure TPickingDeskForm.PaintStepsPaint(Sender: TObject);
begin
  if (FStepsBitmap <> nil) and (FStepsBitmap.Width > 0) then
      PaintSteps.Canvas.Draw(0, 0, FStepsBitmap)
  else
    begin
      PaintSteps.Canvas.Brush.Color := VDemoPanel;
      PaintSteps.Canvas.FillRect(PaintSteps.ClientRect);
    end;
end;

procedure TPickingDeskForm.PaintZonesPaint(Sender: TObject);
begin
  if (FZonesBitmap <> nil) and (FZonesBitmap.Width > 0) then
      PaintZones.Canvas.Draw(0, 0, FZonesBitmap)
  else
    begin
      PaintZones.Canvas.Brush.Color := VDemoPanel;
      PaintZones.Canvas.FillRect(PaintZones.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TPickingDeskForm.UpdateKpi;
begin
  Cap1.Caption := '单均行走（米）';
  Val1.Caption := VFmtNum(FScene.StepMetres(4), 1);
  Det1.Caption := Format('现状 %s 米／合并 %d 单一次',
    [VFmtNum(FScene.StepMetres(0), 1), FScene.BatchCount]);

  Cap2.Caption := '行走占工时';
  Val2.Caption := VFmtNum(FScene.TravelShare * 100, 0) + '%';
  Det2.Caption := '其余是拣取与核对';

  Cap3.Caption := '日行走工时';
  Val3.Caption := VFmtNum(FScene.TravelHours, 1) + ' 小时';
  Det3.Caption := Format('现状 %s 小时', [VFmtNum(FScene.BeforeHours, 1)]);

  Cap4.Caption := '年省人工';
  Val4.Caption := VFmtNum(FScene.SavingMoney / 10000, 1) + ' 万';
  Det4.Caption := Format('每天省 %s 分钟／%s FTE',
    [VFmtNum(FScene.SavingMin, 0), VFmtNum(FScene.SavingFTE, 2)]);

  { Colour is a verdict: the saving either pays for the re-slotting shift, or it
    does not, and a minute a day is the line this sample is written to. }
  if FScene.SavingMin > 60 then
      Val4.Font.Color := $0050A050
  else
      Val4.Font.Color := $002020C0;
end;

procedure TPickingDeskForm.UpdateTag;
begin
  LblMapTag.Caption := Format('分区后 2-opt · 合并 %d 单 · %s 米/单',
    [FScene.BatchCount, VFmtNum(FScene.StepMetres(4), 1)]);
end;

procedure TPickingDeskForm.UpdateStatus(const ANote: string);
var
  Msg: string;
begin
  Msg := Format('单均 %s 米 ／ 行走 %s%% ／ 年省 %s 元 ／ %.0f ms ／ %s',
    [VFmtNum(FScene.StepMetres(4), 1), VFmtNum(FScene.TravelShare * 100, 0),
     VFmtNum(FScene.SavingMoney, 0), FRenderMs, ANote]);
  { LCL registers EllipsisPosition as a VCL compatibility property and then
    ignores it, so an over long status would be cut in the middle of a glyph.
    Eliding here keeps the VCL look and deletes whole code points only. }
  Canvas.Font.Assign(LblStatus.Font);
  if Canvas.TextWidth(Msg) > LblStatus.ClientWidth - 2 then
    begin
      while (Utf8Length(Msg) > 0)
        and (Canvas.TextWidth(Msg + '...') > LblStatus.ClientWidth - 2) do
          Utf8Delete(Msg, Utf8Length(Msg), 1);
      Msg := Msg + '...';
    end;
  LblStatus.Caption := Msg;
end;

{ ------------------------------------------------------------------ actions }

procedure TPickingDeskForm.BtnResampleClick(Sender: TObject);
begin
  { Racks stay where they are: only the order book is redealt, so the layout
    numbers hold and the walking numbers move. }
  Inc(FSeed, 7919);
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateTag;
  RenderAll;
  UpdateStatus(Format('换一天订单 ／ 单均 %s 米 ／ 年省 %s 元',
    [VFmtNum(FScene.StepMetres(4), 1), VFmtNum(FScene.SavingMoney, 0)]));
  EvidenceNote(Format('resample seed=%d per_order=%s saving=%s',
    [FSeed, DemoNum(FScene.StepMetres(4), 3), DemoNum(FScene.SavingMoney, 3)]));
end;

procedure TPickingDeskForm.ComboBatchChange(Sender: TObject);
begin
  if FSilent then
      Exit;
  FScene.SetBatch(ComboBatch.ItemIndex + 2);
  UpdateKpi;
  UpdateTag;
  RenderAll;
  UpdateStatus(Format('合并 %d 单一次 ／ 单均 %s 米',
    [FScene.BatchCount, VFmtNum(FScene.StepMetres(4), 1)]));
  EvidenceNote(Format('batch index=%d count=%d per_order=%s',
    [ComboBatch.ItemIndex, FScene.BatchCount, DemoNum(FScene.StepMetres(4), 3)]));
end;

function TPickingDeskForm.ExportPicking(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
  I: Integer;
  Total: Double;
begin
  Lines := TStringList.Create;
  try
    { The five steps and the zone split, then every number the KPI row quotes,
      so a reader can rebuild the page without the binary. }
    Lines.Add('step,metres_per_order,share_of_baseline_pct');
    for I := 0 to FScene.StepCount - 1 do
        Lines.Add(Format('%s,%.3f,%.2f', [FScene.StepTitle(I),
          FScene.StepMetres(I), FScene.StepShare(I)]));
    Lines.Add('zone,slots,picks_share_pct');
    Total := FScene.ZonePicks(0) + FScene.ZonePicks(1) + FScene.ZonePicks(2);
    if Total < 1 then
        Total := 1;
    for I := 0 to 2 do
        Lines.Add(Format('%s,%d,%.2f', [FScene.ZoneName(I), FScene.ZoneCount(I),
          FScene.ZonePicks(I) / Total * 100]));
    Lines.Add(Format('# batch=%d saving_min=%.2f saving_money=%.2f fte=%.3f '
      + 'travel_share=%.4f travel_hours=%.3f passes=%d skus=%d',
      [FScene.BatchCount, FScene.SavingMin, FScene.SavingMoney,
       FScene.SavingFTE, FScene.TravelShare, FScene.TravelHours,
       FScene.PassCount, FScene.SkuTotal]));
    { The file is written as utf-8 with a bom by hand: fpc's TStrings.SaveToFile
      takes no encoding parameter.  Encode once into a variable - calling
      UTF8Encode twice in one statement writes the length of one buffer from
      another. }
    Bom[0] := $EF;
    Bom[1] := $BB;
    Bom[2] := $BF;
    Utf8 := UTF8Encode(Lines.Text);
    Stream := TFileStream.Create(AFileName, fmCreate);
    try
      Stream.WriteBuffer(Bom, 3);
      if Utf8 <> '' then
          Stream.WriteBuffer(PChar(Utf8)^, Length(Utf8));
    finally
      Stream.Free;
    end;
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TPickingDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('picking_walk', '.csv');
  if ExportPicking(FileName) then
    begin
      UpdateStatus('台阶与分区已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TPickingDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 307 ／ 物流·仓储拣选' + sLineBreak + sLineBreak
    + Format('%d 个 SKU 摆在 4 条通道 × 6 个库位，每单 6 行、每天 300 单；'
      + '现状单均 %s 米，分区加 2-opt 再加合并 %d 单后 %s 米，年省 %s 元。',
      [FScene.SkuTotal, VFmtNum(FScene.StepMetres(0), 1), FScene.BatchCount,
       VFmtNum(FScene.StepMetres(4), 1), VFmtNum(FScene.SavingMoney, 0)])
    + sLineBreak + sLineBreak
    + '算法：Z.Industry.Warehouse（通道直角行走度量、S 形路径、最近邻＋2-opt、'
    + '合并单并集路径、按速度的库位重排、行走占比与人工成本换算）。'
    + sLineBreak + sLineBreak
    + '三张图各按自己那块矩形重画；合并单数下拉重解并集路径；'
    + '换一天订单只重抽订单、不动货位；导出 CSV 含五级台阶与三个分区。');
  EvidenceNote('about shown');
end;

procedure TPickingDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

procedure TPickingDeskForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      UpdateTag;
    end;
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TPickingDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FMapCanvas = nil then
      Exit;
  FMapCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok='
    + BoolToStr(Result, True));
end;

function TPickingDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPickingDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TPickingDeskForm.FaultCount: Integer;
var
  Lines: TStringList;
  I: Integer;
  T: string;
begin
  { A report without the counter must not pass silently, so the default is 1. }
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

end.
