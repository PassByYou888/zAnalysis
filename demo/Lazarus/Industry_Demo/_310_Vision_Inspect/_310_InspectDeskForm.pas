unit _310_InspectDeskForm;

{

  Window for demo 310 - visual inspection desk (LCL).

  Ported from S:\Industry_Demo\_310_Vision_Inspect\_310_InspectDeskForm.pas.

  The page a process engineer signs before buying a vision station: what the
  camera actually sees, where to put the cut-off, and what the change saves a
  day.

      header / KPI (cut-off, detection, false alarm, yearly saving)
      +----------------+------------------+-------------+
      | residual heat  | detection curve  | three daily |
      | good vs bad    | against false    | bills       |
      |                | alarm            |             |
      +----------------+------------------+-------------+

  Three cards side by side, one question each, read left to right as an
  argument: the machine sees something, the curve prices it, the ledger banks
  it.

  Controls: the two prices.  A scrap and a customer claim are not the same
  money, and moving either one moves the cut-off - that is the whole point of
  the page.

  Port notes:
    * the four KPI cells are a TGridPanel on Delphi (equal 25 % columns).  The
      LCL has no TGridPanel, so the four panels are alLeft children of a plain
      TPanel and LayoutKpiCells divides the same 1352 px into four 338 px slots
      with the same 8 px gutter the grid's margins produced;
    * the three cards are TDemoCards, one paint box each, so a WM_PAINT that is
      not a resize costs nothing and a resize costs one render per card;
    * ComboPrice.ItemIndex is set in FormShow behind FSilent, not in FormCreate:
      on the LCL setting the index on a csDropDownList before the form is shown
      raises EOSError 6 from the widgetset (same trap as demos 308 and 309).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, StrUtils, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  Z.Core, Z.MemoryRaster,
  IndustryDemo.Files, IndustryDemo.Host,
  LearnDemo.Canvas, LearnDemo.Kit, LearnDemo.Cards,
  Z.Industry.Inspect,
  _310_InspectDeskScene;

type
  TInspectDeskForm = class(TForm)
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
    PanelBottom: TPanel;
    LblPriceCap: TLabel;
    ComboPrice: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    PanelBody: TPanel;
    PanelMoney: TPanel;
    PaintMoney: TPaintBox;
    PanelSample: TPanel;
    PaintSample: TPaintBox;
    PanelRoc: TPanel;
    PaintRoc: TPaintBox;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintBoxPaint(Sender: TObject);
    procedure ComboPriceChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TInspectDeskScene;
    FCards: TDemoCards;
    FPopulated: Boolean;
    FResizedOnce: Boolean;
    FSilent: Boolean;
    FOutputDir: string;
    procedure LayoutKpiCells;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    function ExportLedger(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  DemoForm310: TInspectDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_310_Vision_Inspect';

procedure TInspectDeskForm.FormCreate(Sender: TObject);
begin
  { The Delphi window opened a data directory under the demo folder.  In this
    port every file lives beside the executable (rule 2 and 3 of the porting
    brief), and IndustryDemo.Files answers all of them from DemoOutFile, so
    there is no directory to create any more. }
  FScene := TInspectDeskScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);
  { Open <exe>_run.log first: every EvidenceNote after this point lands on disk
    as it happens, so a demo that hangs still shows how far it got.  The Delphi
    original relied on the dpr to do this; the port does it here because the
    form is the first thing that exists. }
  EvidenceBegin('310 vision inspection');

  Caption := '310 视觉质检经济台 — 残差热图 / 判定曲线 / 日账';
  LblTitle.Caption := '视觉质检经济台';
  LblSubtitle.Caption := '310 · 制造 · 相机看得见缺陷，看不见钱：漏一件赔 '
    + VFmtNum(FScene.MissPrice, 0) + ' 元、误杀一件只报废 '
    + VFmtNum(FScene.ScrapPrice, 0) + ' 元，门槛由这两笔钱算出来，不是拍在 0.5';
  BtnClose.Caption := '关闭';
  LblPriceCap.Caption := '两笔钱';
  BtnExport.Caption := '导出日账 CSV';
  BtnAbout.Caption := '关于';

  ComboPrice.Items.Clear;
  ComboPrice.Items.Add('默认：报废 22 / 索赔 260');
  ComboPrice.Items.Add('报废翻三倍：66 / 260');
  ComboPrice.Items.Add('索赔减半：22 / 130');
  { The index itself waits for FormShow - see the port note in the header. }

  FCards := TDemoCards.Create;
  { The order here is the order of the cards on screen: sample, roc, money.
    @ is the fpc way to hand over a method pointer as an argument. }
  FCards.Add(PaintSample, FScene, @FScene.DrawSamplePanel);
  FCards.Add(PaintRoc, FScene, @FScene.DrawRocPanel);
  FCards.Add(PaintMoney, FScene, @FScene.DrawMoneyPanel);

  LayoutKpiCells;
end;

procedure TInspectDeskForm.FormDestroy(Sender: TObject);
begin
  FCards.Free;
  FScene.Free;
end;

procedure TInspectDeskForm.FormShow(Sender: TObject);
begin
  if not FPopulated then
    begin
      FPopulated := True;
      { Pick the default price pair without letting the change handler run before
        the cards and the KPI strip are ready. }
      FSilent := True;
      ComboPrice.ItemIndex := 0;
      FSilent := False;
      LayoutKpiCells;
      RenderAll;
      UpdateKpi;
      UpdateStatus('样本已合成，门槛已按价格算好');
    end;
end;

procedure TInspectDeskForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { A user closing the window leaves the same evidence a --shot run does: the
    window exactly as it was handed over.  Failure to capture is not worth a
    dialog at shutdown, the run log already carries the fatal cases. }
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TInspectDeskForm.FormResize(Sender: TObject);
begin
  LayoutKpiCells;
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TInspectDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  if not FPopulated then
      Exit;
  if FResizedOnce then
      UpdateStatus('窗口尺寸变化后重绘')
  else
    begin
      FResizedOnce := True;
      UpdateStatus('样本已合成，门槛已按价格算好');
    end;
end;

procedure TInspectDeskForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  Wide, Slot, I: Integer;
begin
  { The Delphi grid gave every column 25 % of its client width (338 of 1352) and
    each cell 4 px of margin on both sides; reproduce exactly that arithmetic so
    the digits sit where the original put them at every width.  The last cell
    takes the remainder, which is what keeps the right edge flush when the width
    is not a multiple of four. }
  if PanelKpi = nil then
      Exit;
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  Wide := PanelKpi.ClientWidth - 8;
  if Wide < 4 then
      Exit;
  Slot := Wide div 4;
  for I := 0 to 2 do
      Cells[I].Width := Slot - 8;
  Cells[3].Width := Wide - 3 * Slot - 8;
end;

procedure TInspectDeskForm.PaintBoxPaint(Sender: TObject);
begin
  if FCards <> nil then
      FCards.BlitFor(Sender);
end;

procedure TInspectDeskForm.RenderAll;
begin
  if FCards = nil then
      Exit;
  FCards.RenderAll;
  PaintSample.Invalidate;
  PaintRoc.Invalidate;
  PaintMoney.Invalidate;
end;

procedure TInspectDeskForm.UpdateKpi;
var
  Ec: TInInspectEcon;
begin
  Ec := FScene.Econ;

  DemoKpi(Cap1, Val1, Det1, '最优门槛',
    VFmtNum(FScene.OptThreshold, 2),
    Format('d'' = %s，标准差 %s', [VFmtNum(FScene.DPrime, 2),
      VFmtNum(FScene.Sigma, 4)]));

  DemoKpi(Cap2, Val2, Det2, '检出率',
    VFmtNum(FScene.OptDetection * 100, 1) + '%',
    Format('人工约 %s%%，漏检 %s 件/天',
      [VFmtNum(FScene.ManualHit * 100, 0), VFmtNum(Ec.DefectsMissed, 1)]));

  DemoKpi(Cap3, Val3, Det3, '误杀率',
    VFmtNum(FScene.OptFalseAlarm * 100, 2) + '%',
    Format('好品报废 %s 件/天', [VFmtNum(Ec.GoodScrapped, 1)]),
    $002020C0);

  if Ec.SavingYearly > 0 then
    begin
      DemoKpi(Cap4, Val4, Det4, '年省',
        VFmtNum(Ec.SavingYearly / 10000, 1) + ' 万',
        Format('日省 %s 元，比人工线省 %s%%',
          [VFmtNum(Ec.SavingDaily, 0), VFmtNum(Ec.SavingPct * 100, 0)]),
        $0050A050);
    end
  else
      DemoKpi(Cap4, Val4, Det4, '年省', '不划算',
        '这个价格下不如继续人工全检', $002020C0);
end;

procedure TInspectDeskForm.UpdateStatus(const ANote: string);
var
  Ec: TInInspectEcon;
begin
  Ec := FScene.Econ;
  LblStatus.Caption := Format(
    '门槛 %s ／ 检出 %s%% ／ 误杀 %s%% ／ 日省 %s 元 ／ %.0f ms ／ %s',
    [VFmtNum(FScene.OptThreshold, 2), VFmtNum(FScene.OptDetection * 100, 1),
     VFmtNum(FScene.OptFalseAlarm * 100, 2), VFmtNum(Ec.SavingDaily, 0),
     FCards.TotalMs, ANote]);
end;

procedure TInspectDeskForm.ComboPriceChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  case ComboPrice.ItemIndex of
    1: FScene.SetPrices(66, 260);
    2: FScene.SetPrices(22, 130);
  else
    FScene.SetPrices(22, 260);
  end;
  RenderAll;
  UpdateKpi;
  UpdateStatus(ComboPrice.Text);
end;

function TInspectDeskForm.ExportLedger(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Ec, Es: TInInspectEcon;
  I, N: Integer;
  ManualMissed, ManualScrap: Double;
begin
  Ec := FScene.Econ;
  Es := FScene.EconStrict;
  { The manual line misses by its own hit rate; nobody scraps good parts by hand
    in this model, so its scrap column is zero rather than a guess. }
  ManualMissed := FScene.Units * FScene.BadRate * (1 - FScene.ManualHit);
  ManualScrap := 0;
  { A list rather than a TArray<string>: this unit is objfpc mode, where the
    Delphi array-concatenation idiom does not exist, and one writer in Cards
    serves both shapes. }
  Lines := TStringList.Create;
  try
    Lines.Add('# demo=310 vision_inspect prices=scrap:' +
      VFmtNum(FScene.ScrapPrice, 0) + '/miss:' + VFmtNum(FScene.MissPrice, 0));
    Lines.Add('d_prime,sigma,threshold,detection,false_alarm,cost_per_unit');
    Lines.Add(Format('%.4f,%.4f,%.4f,%.4f,%.6f,%.4f',
      [FScene.DPrime, FScene.Sigma, FScene.OptThreshold, FScene.OptDetection,
       FScene.OptFalseAlarm, FScene.OptCost]));
    Lines.Add('policy,total_per_day,machine,review,scrap,miss,missed_units,scrapped_units');
    Lines.Add(Format('manual,%.2f,0,%.2f,%.2f,%.2f,%.2f,%.2f',
      [Ec.ManualTotal, Ec.ManualLabor, ManualScrap, Ec.ManualMissCost,
       ManualMissed, ManualScrap]));
    Lines.Add(Format('station_optimum,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f',
      [Ec.AoiTotal, Ec.AoiMachine, Ec.AoiReviewLabor, Ec.AoiScrap, Ec.AoiMiss,
       Ec.DefectsMissed, Ec.GoodScrapped]));
    Lines.Add(Format('station_strict,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f',
      [Es.AoiTotal, Es.AoiMachine, Es.AoiReviewLabor, Es.AoiScrap, Es.AoiMiss,
       Es.DefectsMissed, Es.GoodScrapped]));
    Lines.Add('sample_index,good_residual,defect_residual');
    N := FScene.SampleTotal;
    for I := 0 to N - 1 do
        Lines.Add(Format('%d,%.5f,%.5f', [I, FScene.GoodScores(I),
          FScene.DefectScores(I)]));
    Result := DemoWriteCsv(AFileName, Lines);
  finally
    Lines.Free;
  end;
end;

procedure TInspectDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('inspection_ledger', '.csv');
  if ExportLedger(FileName) then
      UpdateStatus('已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 data 目录权限');
end;

procedure TInspectDeskForm.BtnAboutClick(Sender: TObject);
var
  Ec: TInInspectEcon;
begin
  Ec := FScene.Econ;
  ShowMessage('演示 310 ／ 制造·视觉质检' + sLineBreak + sLineBreak
    + Format('每天 %s 件面板，不良率 %s%%；漏检赔 %s 元、误杀报废 %s 元。'
      + '残差可分度 d''=%s，最优门槛 %s，检出 %s%%、误杀 %s%%。',
      [VFmtNum(FScene.Units, 0), VFmtNum(FScene.BadRate * 100, 1),
       VFmtNum(FScene.MissPrice, 0), VFmtNum(FScene.ScrapPrice, 0),
       VFmtNum(FScene.DPrime, 2), VFmtNum(FScene.OptThreshold, 2),
       VFmtNum(FScene.OptDetection * 100, 1),
       VFmtNum(FScene.OptFalseAlarm * 100, 2)])
    + sLineBreak
    + Format('人工线 %s 元/天，机器线 %s 元/天（设备 %s + 复判 %s + 报废 %s + 漏检 %s），'
      + '日省 %s 元、年省 %s 万。',
      [VFmtNum(Ec.ManualTotal, 0), VFmtNum(Ec.AoiTotal, 0),
       VFmtNum(Ec.AoiMachine, 0), VFmtNum(Ec.AoiReviewLabor, 0),
       VFmtNum(Ec.AoiScrap, 0), VFmtNum(Ec.AoiMiss, 0),
       VFmtNum(Ec.SavingDaily, 0), VFmtNum(Ec.SavingYearly / 10000, 1)])
    + sLineBreak + sLineBreak
    + '算法：Z.Industry.Inspect（纹理合成与缺陷注入、3x3 二项式模糊、Sobel 梯度、'
    + '模板残差峰值、正态 ROC、成本最优门槛的闭式解与网格互验、两条产线费用账）。'
    + sLineBreak + sLineBreak
    + '三张卡各按自己那块矩形重画；两笔钱在地栏可切换，门槛与日账同步重算；'
    + '导出的 CSV 含样本残差、两套价格门槛与三份日账。');
end;

procedure TInspectDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TInspectDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  { Card 0 is the sample card: the 452 px panel that carries the two heat maps
    and the score strip - the picture the Delphi --selftest wrote as _preview. }
  Result := FCards.SavePreview(0, AFileName);
end;

function TInspectDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TInspectDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TInspectDeskForm.FaultCount: Integer;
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

procedure TInspectDeskForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      FSilent := True;
      ComboPrice.ItemIndex := 0;
      FSilent := False;
      LayoutKpiCells;
      UpdateKpi;
    end;
  RenderAll;
  UpdateStatus('自检');
end;

end.
