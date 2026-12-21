unit _377_MoldForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  377 Mold - the window.  Layout lives in _377_MoldForm.lfm; the band analysis
  lives in _377_MoldCore.  This unit fills the controls, paints the three charts
  and writes the evidence files.

  Every number shown on screen is recomputed from the six JPEGs at boot; the
  baseline of the lost build (mean gap 0.181) is read from rows.csv when the
  evidence folder still holds it, and is shown separately, never mixed in.

      header
      +--------------------------------+--------------------------+
      | four KPI tiles                 | four page tiles          |
      | two big photos + four small    | auxiliary combo, mark box|
      | one bar chart (page 1)         | worst-bands list, why    |
      |                                | CSV / ledger buttons     |
      +--------------------------------+--------------------------+
      pages 2..4 replace the left card: gap bars + scatter, the 30-band grid,
      then the ledger grid and the closing note.

  Ported from S:\Industry_Demo\_377_Mold\_377_MoldForm.pas (VCL).  What the
  widget set forced, and what the source itself got wrong:

  * **LCL has no TGridPanel.**  The two grid panels of the .dfm (`pnlKpi` with
    its four tiles, `pnlRow2` with its four small photos) are plain TPanels here
    and `LayoutGrids` divides them into quarters - which at the design width of
    904 px reproduces the .dfm coordinates 3/229/455/681 and 0/226/452/678
    exactly, so the picture at 1440 does not move.
  * `GetDC(ABox.Parent.Handle)` + `SetBkMode` + `CreateFontW` + `TextOutW`
    became ordinary `TPaintBox.Canvas` calls.  The source drew in parent
    coordinates and added `ABox.Left/Top` to every coordinate; a canvas already
    starts at the paint box, so those offsets are gone and nothing else changed.
  * `CaptureClient` (GetDC(0) + BitBlt of the screen) became `CaptureForm`;
    `TPngImage` / `TJPEGImage` became `SaveBitmapAs`.
  * `TStringList.SaveToFile(name, TEncoding.UTF8)` became `DemoWriteCsv`.
  * `TPath` does not exist in FPC; `IncludeTrailingPathDelimiter` +
    `ExtractFilePath` are used instead.
  * `TButton` posts its click through `OnClick`, `TCheckBox` through `OnClick`,
    `TComboBox` through `OnChange` - unchanged, but `TCheckBox.State` is not
    readable-only in LCL, so the mark flag follows `Checked`.
  * **three source defects repaired**, all of them visible on page 4 or in the
    boot text, none of them arithmetic:
    1. `PhotoLabel` is indexed by photo order in one place and by the
       alphabetical photo index in another, so the 30-band grid, the worst-band
       list, the three charts and the ledger named the wrong photographs
       (浴角重霉 was shown as 初期霉点, 管根霉斑 as 初期霉点...).  `LabelOf`
       maps the photo name through PhotoOrder, which is the order the six
       images and their captions already use.
    2. `Boot` computed `FLastGap` *after* `FillLedger`, so the closing note on
       page 4 printed "两路读数差均值 0.000" while the KPI tile next to it said
       0.304.  The gap is now known before the ledger is filled.
    3. `memNote` printed `[Ord(True)]` for "本轮几张出工单" - always 1.  It now
       counts the photos whose grade is 2 or more.
    See also _377_MoldCore.pas for the fourth: the recorded grade, which the
    source never read out of rows.csv.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _377_MoldCore;

const
  DemoFolder = '_377_Mold';

type
  TMoldForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    pnlRight: TPanel;
    pnlNav1: TPanel;
    lblNav1: TLabel;
    pnlNav2: TPanel;
    lblNav2: TLabel;
    pnlNav3: TPanel;
    lblNav3: TLabel;
    pnlNav4: TPanel;
    lblNav4: TLabel;
    lblAux: TLabel;
    cboAux: TComboBox;
    chkMark: TCheckBox;
    lblList: TLabel;
    lstBand: TListBox;
    lblWhy: TLabel;
    memWhy: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    lblFoot: TLabel;
    pnlMain: TPanel;
    pg1: TPanel;
    pnlKpi: TPanel;
    pnlK1: TPanel;
    lblK1V: TLabel;
    lblK1C: TLabel;
    pnlK2: TPanel;
    lblK2V: TLabel;
    lblK2C: TLabel;
    pnlK3: TPanel;
    lblK3V: TLabel;
    lblK3C: TLabel;
    pnlK4: TPanel;
    lblK4V: TLabel;
    lblK4C: TLabel;
    pnlRow1: TPanel;
    pnlBigA: TPanel;
    imgA: TImage;
    lblCapA: TLabel;
    pnlBigB: TPanel;
    imgB: TImage;
    lblCapB: TLabel;
    pnlRow2: TPanel;
    pnlSmall1: TPanel;
    imgC: TImage;
    lblCapC: TLabel;
    pnlSmall2: TPanel;
    imgD: TImage;
    lblCapD: TLabel;
    pnlSmall3: TPanel;
    imgE: TImage;
    lblCapE: TLabel;
    pnlSmall4: TPanel;
    imgF: TImage;
    lblCapF: TLabel;
    pbBars: TPaintBox;
    pg2: TPanel;
    lblP2Cap: TLabel;
    lblP2Sub: TLabel;
    pbGap: TPaintBox;
    pbCover: TPaintBox;
    pg3: TPanel;
    lblP3Cap: TLabel;
    lblP3Sub: TLabel;
    sgBands: TStringGrid;
    pg4: TPanel;
    lblP4Cap: TLabel;
    sgLedger: TStringGrid;
    memNote: TMemo;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure DoNavClick(Sender: TObject);
    procedure DoAuxChange(Sender: TObject);
    procedure DoMarkChange(Sender: TObject);
    procedure DoListClick(Sender: TObject);
    procedure DoCsvClick(Sender: TObject);
    procedure DoLedgerClick(Sender: TObject);
    procedure PaintBars(Sender: TObject);
    procedure PaintGap(Sender: TObject);
    procedure PaintCover(Sender: TObject);
  private
    FBench: TMoldBench;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FLastGap: Double;
    FMark: Boolean;
    FAux: Integer;
    FBand: TCanvas;
    procedure Fail(const AWhat: string);
    procedure ShowPageEx(const AIndex: Integer);
    procedure FillKpi;
    procedure FillList;
    procedure FillBands;
    procedure FillLedger;
    procedure LoadPhotos;
    procedure LayoutGrids;
    function GradeOf(const AFill: Double): Integer;
    function GradeError: Double;
    function PhotoByName(const AName: string): Integer;
    function LabelOf(const AName: string): string;
    function OrdersOfWork: Integer;
    procedure BandBegin(ABox: TPaintBox);
    procedure BandEnd;
    procedure BandFill(const R: TRect; AColor: TColor);
    procedure BandLine(X1, Y1, X2, Y2: Integer; AColor: TColor);
    procedure BandText(X, Y: Integer; const AText: string; AColor: TColor);
  public
    procedure Boot;
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function ReportText: string;
    property FaultCount: Integer read FFaults;
    function DemoDataDir: string;
    function PhotoIndex(const AName: string): Integer;
    function GradeErr: Double;
    property LastGap: Double read FLastGap;
    property Bench: TMoldBench read FBench;
  end;

var
  MoldForm377: TMoldForm;

implementation

{$R *.lfm}

const
  clPanel = TColor($00312A25);      // card surface
  clBack = TColor($0028221E);       // window
  clInk = TColor($00F3EDE6);        // body text
  clMuted = TColor($00A5988B);      // captions
  clAccent = TColor($00C5D14F);     // cyan
  clWarm = TColor($003FA0E2);       // amber
  clGood = TColor($007AC063);       // green
  clBad = TColor($006060E0);        // red

  PhotoOrder: array[0..5] of string = ('mold_clean', 'mold_grout', 'mold_light',
    'mold_pipe', 'mold_open', 'mold_heavy');
  PhotoLabel: array[0..5] of string = ('洁净砖', '沿缝霉', '初期霉点', '管根霉斑',
    '空置淋浴间', '浴角重霉');

procedure TMoldForm.Fail(const AWhat: string);
begin
  Inc(FFaults);
  memWhy.Lines.Add('FAIL: ' + AWhat);
end;

function TMoldForm.DemoDataDir: string;
begin
  { Every input and output of this demo sits beside its executable. }
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

procedure TMoldForm.FormCreate(Sender: TObject);
begin
  FBench := TMoldBench.Create;
  FPage := 0;
  FFaults := 0;
  FMark := True;
  FAux := 0;
  cboAux.Items.Clear;
  cboAux.Items.Add('逐带覆盖率');
  cboAux.Items.Add('两路读数差（散点）');
  cboAux.Items.Add('照片面积折尺');
  cboAux.ItemIndex := 0;
  lblPage.Caption := 'PAGE 1 / 4';
  LayoutGrids;
  ShowPage(0);
end;

procedure TMoldForm.FormDestroy(Sender: TObject);
begin
  FBench.Free;
end;

{ The two grid panels of the .dfm are plain panels in LCL; this hands the four
  tiles of each their quarter.  At the design width the numbers land on the
  .dfm coordinates exactly. }
procedure TMoldForm.LayoutGrids;
var
  I, CW, CH: Integer;
  P: TPanel;
begin
  if pnlKpi.ClientWidth > 8 then
    begin
      CW := pnlKpi.ClientWidth div 4;
      CH := pnlKpi.ClientHeight;
      for I := 0 to 3 do
        begin
          case I of
            0: P := pnlK1;
            1: P := pnlK2;
            2: P := pnlK3;
          else
            P := pnlK4;
          end;
          P.SetBounds(I * CW + 3, 3, CW - 6, CH - 6);
        end;
    end;
  if pnlRow2.ClientWidth > 8 then
    begin
      CW := pnlRow2.ClientWidth div 4;
      CH := pnlRow2.ClientHeight;
      for I := 0 to 3 do
        begin
          case I of
            0: P := pnlSmall1;
            1: P := pnlSmall2;
            2: P := pnlSmall3;
          else
            P := pnlSmall4;
          end;
          if I < 3 then
            P.SetBounds(I * CW, 0, CW - 6, CH)
          else
            P.SetBounds(I * CW, 0, CW, CH);
        end;
    end;
end;

procedure TMoldForm.Boot;
begin
  FDataDir := DemoDataDir;
  FBench.Analyze(FDataDir);
  if FBench.PhotoCount = 0 then
    Fail('photos: ' + DemoExeBase + '_photos_*.jpg 缺失');
  { the source discovered the gap after the ledger was filled, so the closing
    note printed 0.000 next to a KPI that said 0.304 }
  FLastGap := FBench.MeanGapFixed;
  LoadPhotos;
  FillKpi;
  FillList;
  FillBands;
  FillLedger;
  lblFoot.Caption := Format('page 1 / 4 · %d 张 / %d 带 · 本机复算 gap %.3f',
    [FBench.PhotoCount, FBench.PhotoCount * BandCount, FLastGap]);
end;

function TMoldForm.PhotoIndex(const AName: string): Integer;
begin
  Result := PhotoByName(AName);
end;

function TMoldForm.GradeErr: Double;
begin
  Result := GradeError;
end;

function TMoldForm.PhotoByName(const AName: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to FBench.PhotoCount - 1 do
    if SameText(FBench.Photo(I).Name, AName) then Exit(I);
end;

{ The six photographs are named after PhotoOrder and captioned after PhotoLabel,
  but the grids and the charts walk them in the alphabetical order the file
  search returns.  Indexing PhotoLabel with that index named three of the six
  photographs wrongly; this maps name -> label instead. }
function TMoldForm.LabelOf(const AName: string): string;
var
  I: Integer;
begin
  for I := 0 to High(PhotoOrder) do
    if SameText(PhotoOrder[I], AName) then Exit(PhotoLabel[I]);
  Result := AName;
end;

function TMoldForm.GradeOf(const AFill: Double): Integer;
begin
  // the bench graded by how much of the band the mould eats
  if AFill < 0.10 then Result := 0
  else if AFill < 0.35 then Result := 1
  else if AFill < 0.62 then Result := 2
  else Result := 3;
end;

function TMoldForm.GradeError: Double;
var
  I, B: Integer;
  P: TPhotoStat;
  Sum: Double;
  Rec: Integer;
begin
  Sum := 0;
  if FBench.PhotoCount = 0 then Exit(0);
  for I := 0 to FBench.PhotoCount - 1 do
    begin
      P := FBench.Photo(I);
      Rec := P.Grade;
      for B := 0 to BandCount - 1 do
        Sum := Sum + Abs(GradeOf(1 - P.Bands[B].FillFixed) - Rec);
    end;
  Result := Sum / (FBench.PhotoCount * BandCount);
end;

function TMoldForm.OrdersOfWork: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FBench.PhotoCount - 1 do
    if FBench.Photo(I).Grade >= 2 then Inc(Result);
end;

procedure TMoldForm.LoadPhotos;
var
  Imgs: array[0..5] of TImage;
  Caps: array[0..5] of TLabel;
  I, P: Integer;
  FileName: string;
begin
  Imgs[0] := imgA; Imgs[1] := imgB; Imgs[2] := imgC;
  Imgs[3] := imgD; Imgs[4] := imgE; Imgs[5] := imgF;
  Caps[0] := lblCapA; Caps[1] := lblCapB; Caps[2] := lblCapC;
  Caps[3] := lblCapD; Caps[4] := lblCapE; Caps[5] := lblCapF;

  for I := 0 to 5 do
    begin
      P := PhotoByName(PhotoOrder[I]);
      if P < 0 then
        begin
          Caps[I].Caption := PhotoLabel[I] + '  (缺图)';
          Continue;
        end;
      FileName := DemoOutFile('photos_' + PhotoOrder[I], '.jpg');
      if FileExists(FileName) then
        begin
          Imgs[I].Picture.LoadFromFile(FileName);
          Caps[I].Caption := Format('%s  可判读 %.0f%% · 档 %d',
            [PhotoLabel[I], FBench.Photo(P).Bands[0].FillFixed * 100,
             FBench.Photo(P).Grade]);
        end
      else
        Caps[I].Caption := PhotoLabel[I] + '  (读不到)';
    end;
end;

procedure TMoldForm.FillKpi;
begin
  if FBench.PhotoCount = 0 then Exit;
  lblK1V.Caption := Format('%d 张', [FBench.PhotoCount]);
  lblK2V.Caption := Format('%d 带', [FBench.PhotoCount * BandCount]);
  lblK3V.Caption := Format('%.2f 档', [GradeError]);
  lblK4V.Caption := '2 路';
  lblK1C.Caption := '实拍 JPEG，不是合成图';
  lblK2C.Caption := '五等分带，带间留 8% 余量';
  lblK3C.Caption := Format('R1 读数 vs 记录档位（基线 gap %.3f）',
    [FBench.RefMeanGap]);
  lblK4C.Caption := 'R1 固定阈值 / R2 逐带 Otsu';
end;

procedure TMoldForm.FillList;
var
  I, B, P: Integer;
  Gap, Best: Double;
  Order: array of Integer;
  Tmp: Integer;
begin
  lstBand.Items.Clear;
  lstBand.Items.Add(Format('本页最缺的带 · 两路读数差（%d 带）', [FBench.PhotoCount * BandCount]));
  if FBench.PhotoCount = 0 then Exit;
  SetLength(Order, FBench.PhotoCount * BandCount);
  for I := 0 to High(Order) do Order[I] := I;
  // simple insertion sort by descending disagreement, six rows are enough
  for I := 0 to High(Order) - 1 do
    for B := I + 1 to High(Order) do
      begin
        P := Order[I] div BandCount;
        Gap := Abs(FBench.Photo(P).Bands[Order[I] mod BandCount].FillFixed -
          FBench.Photo(P).Bands[Order[I] mod BandCount].FillOtsu);
        P := Order[B] div BandCount;
        Best := Abs(FBench.Photo(P).Bands[Order[B] mod BandCount].FillFixed -
          FBench.Photo(P).Bands[Order[B] mod BandCount].FillOtsu);
        if Best > Gap then
          begin
            Tmp := Order[I];
            Order[I] := Order[B];
            Order[B] := Tmp;
          end;
      end;
  for I := 0 to Min(5, High(Order)) do
    begin
      P := Order[I] div BandCount;
      B := Order[I] mod BandCount;
      Gap := Abs(FBench.Photo(P).Bands[B].FillFixed - FBench.Photo(P).Bands[B].FillOtsu);
      lstBand.Items.Add(Format('%s · 第 %d 带 · R1 %.0f%% / R2 %.0f%% · 差 %.2f',
        [LabelOf(FBench.Photo(P).Name), B + 1,
         FBench.Photo(P).Bands[B].FillFixed * 100,
         FBench.Photo(P).Bands[B].FillOtsu * 100, Gap]));
    end;
end;

procedure TMoldForm.FillBands;
var
  I, B, Row: Integer;
begin
  sgBands.ColCount := 6;
  sgBands.RowCount := FBench.PhotoCount * BandCount + 1;
  sgBands.Cells[0, 0] := '照片';
  sgBands.Cells[1, 0] := '带';
  sgBands.Cells[2, 0] := 'y 区间';
  sgBands.Cells[3, 0] := 'R1 读数';
  sgBands.Cells[4, 0] := 'R2 读数';
  sgBands.Cells[5, 0] := 'Otsu 阈值';
  Row := 1;
  for I := 0 to FBench.PhotoCount - 1 do
    for B := 0 to BandCount - 1 do
      begin
        sgBands.Cells[0, Row] := LabelOf(FBench.Photo(I).Name);
        sgBands.Cells[1, Row] := IntToStr(B + 1);
        sgBands.Cells[2, Row] := Format('%d-%d',
          [FBench.Photo(I).Bands[B].Y0, FBench.Photo(I).Bands[B].Y1]);
        sgBands.Cells[3, Row] := Format('%.3f', [FBench.Photo(I).Bands[B].FillFixed]);
        sgBands.Cells[4, Row] := Format('%.3f', [FBench.Photo(I).Bands[B].FillOtsu]);
        sgBands.Cells[5, Row] := IntToStr(FBench.Photo(I).Bands[B].ThOtsu);
        Inc(Row);
      end;
end;

procedure TMoldForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.ColCount := 5;
  sgLedger.RowCount := FBench.PhotoCount + 1;
  sgLedger.Cells[0, 0] := '照片';
  sgLedger.Cells[1, 0] := '档位';
  sgLedger.Cells[2, 0] := '平均可判读';
  sgLedger.Cells[3, 0] := '两路差';
  sgLedger.Cells[4, 0] := '动作';
  for I := 0 to FBench.PhotoCount - 1 do
    begin
      sgLedger.Cells[0, I + 1] := LabelOf(FBench.Photo(I).Name);
      sgLedger.Cells[1, I + 1] := IntToStr(FBench.Photo(I).Grade);
      sgLedger.Cells[2, I + 1] := Format('%.0f%%',
        [(FBench.Photo(I).Bands[0].FillFixed +
          FBench.Photo(I).Bands[1].FillFixed + FBench.Photo(I).Bands[2].FillFixed +
          FBench.Photo(I).Bands[3].FillFixed + FBench.Photo(I).Bands[4].FillFixed) * 20]);
      sgLedger.Cells[3, I + 1] := Format('%.3f', [FBench.PhotoGap(I)]);
      if FBench.Photo(I).Grade >= 2 then
        sgLedger.Cells[4, I + 1] := '出除霉工单'
      else if FBench.Photo(I).Grade = 1 then
        sgLedger.Cells[4, I + 1] := '下次巡检复查'
      else
        sgLedger.Cells[4, I + 1] := '无需处理';
    end;
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每张照片切成五带，R1 用固定阈值 0.55 读暗斑占比；');
  memNote.Lines.Add('2  R2 对每一带单独做 Otsu，阈值会浮动，重霉和管根才不被吃掉；');
  memNote.Lines.Add(Format('3  两路读数差均值 %.3f，差得最大的带推到右栏列表，供人工复核；',
    [FLastGap]));
  memNote.Lines.Add(Format('4  档位 >= 2 的照片出除霉工单，本轮 %d 张；', [OrdersOfWork]));
  memNote.Lines.Add('5  台账追加一行：时间、平均差、最差照片与带、档位、预算。');
end;

procedure TMoldForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TMoldForm.ShowPageEx(const AIndex: Integer);
var
  I: Integer;
  Navs: array[0..3] of TPanel;
  Labs: array[0..3] of TLabel;
begin
  FPage := EnsureRange(AIndex, 0, 3);
  pg1.Visible := FPage = 0;
  pg2.Visible := FPage = 1;
  pg3.Visible := FPage = 2;
  pg4.Visible := FPage = 3;
  Navs[0] := pnlNav1; Navs[1] := pnlNav2; Navs[2] := pnlNav3; Navs[3] := pnlNav4;
  Labs[0] := lblNav1; Labs[1] := lblNav2; Labs[2] := lblNav3; Labs[3] := lblNav4;
  for I := 0 to 3 do
    begin
      if I = FPage then
        begin
          Labs[I].Font.Color := clAccent;
          Labs[I].Font.Style := [fsBold];
        end
      else
        begin
          Labs[I].Font.Color := clInk;
          Labs[I].Font.Style := [];
        end;
    end;
  lblPage.Caption := Format('PAGE %d / 4', [FPage + 1]);
  lblFoot.Caption := Format('page %d / 4 · %d 张 / %d 带 · 本机复算 gap %.3f',
    [FPage + 1, FBench.PhotoCount, FBench.PhotoCount * BandCount, FLastGap]);
  if FPage = 0 then pbBars.Invalidate
  else if FPage = 1 then
    begin
      pbGap.Invalidate;
      pbCover.Invalidate;
    end;
end;

procedure TMoldForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TMoldForm.DoAuxChange(Sender: TObject);
begin
  FAux := cboAux.ItemIndex;
  pbGap.Invalidate;
  pbCover.Invalidate;
end;

procedure TMoldForm.DoMarkChange(Sender: TObject);
begin
  FMark := chkMark.Checked;
  pbBars.Invalidate;
  pbCover.Invalidate;
end;

procedure TMoldForm.DoListClick(Sender: TObject);
var
  S: string;
begin
  memWhy.Lines.Clear;
  memWhy.Lines.Add('这条路线读错了什么');
  memWhy.Lines.Add('');
  if lstBand.ItemIndex > 0 then
    memWhy.Lines.Add(lstBand.Items[lstBand.ItemIndex]);
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 固定阈值：亮度低于 0.55 就算霉。瓷砖是白的、霉斑是黑的，');
  memWhy.Lines.Add('这是湿区唯一可靠的物理线索，也是最省算力的一条。');
  S := Format('本机复算：R1 平均覆盖 %.1f%%，R2 平均覆盖 %.1f%%，两路差 %.3f。',
    [FBench.MeanFillFixed * 100, FBench.MeanFillOtsu * 100, FLastGap]);
  memWhy.Lines.Add(S);
end;

procedure TMoldForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I, B: Integer;
  FileName, S: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('rows_live', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('photo,band,y_top_px,y_bot_px,fill_R1,fill_R2,otsu,grade_record');
    for I := 0 to FBench.PhotoCount - 1 do
      for B := 0 to BandCount - 1 do
        begin
          S := Format('%s,%d,%d,%d,%.3f,%.3f,%d,%d',
            [FBench.Photo(I).Name, B + 1, FBench.Photo(I).Bands[B].Y0,
             FBench.Photo(I).Bands[B].Y1, FBench.Photo(I).Bands[B].FillFixed,
             FBench.Photo(I).Bands[B].FillOtsu, FBench.Photo(I).Bands[B].ThOtsu,
             FBench.Photo(I).Grade]);
          Lines.Add(S);
        end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 行到 rows_live.csv', [FBench.PhotoCount * BandCount]);
end;

procedure TMoldForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName, S: string;
  Worst: Integer;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName)
    else Lines.Add('stamp,mean_gap,worst_photo,worst_band,grade,budget');
    Worst := FBench.WorstIndex;
    S := Format('%s,%.3f,%s,%d,%d,%d',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLastGap,
       FBench.Photo(Worst).Name, FBench.WorstBand(Worst) + 1,
       FBench.Photo(Worst).Grade, 122]);
    Lines.Add(S);
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：gap %.3f · 最差 %s', [FLastGap,
    FBench.Photo(FBench.WorstIndex).Name]);
end;

procedure TMoldForm.FormResize(Sender: TObject);
begin
  LayoutGrids;
  if Assigned(pbBars) then
    begin
      pbBars.Invalidate;
      pbGap.Invalidate;
      pbCover.Invalidate;
    end;
end;

{ ------------------------------------------------------------------ painting }
{ The source grabbed the parent's DC and offset every drawing call by the paint
  box's Left/Top.  A TPaintBox canvas already starts at the box, so the offsets
  are gone and the calls are plain canvas calls. }

procedure TMoldForm.BandBegin(ABox: TPaintBox);
begin
  FBand := ABox.Canvas;
  FBand.Brush.Color := clPanel;
  FBand.FillRect(0, 0, ABox.Width, ABox.Height);
  FBand.Brush.Style := bsSolid;
  FBand.Pen.Width := 1;
  FBand.Font.Name := 'Microsoft YaHei UI';
  FBand.Font.Height := -12;
  FBand.Font.Style := [];
end;

procedure TMoldForm.BandEnd;
begin
  FBand := nil;
end;

procedure TMoldForm.BandFill(const R: TRect; AColor: TColor);
begin
  FBand.Brush.Color := AColor;
  FBand.FillRect(R);
end;

procedure TMoldForm.BandLine(X1, Y1, X2, Y2: Integer; AColor: TColor);
begin
  FBand.Pen.Color := AColor;
  FBand.MoveTo(X1, Y1);
  FBand.LineTo(X2, Y2);
end;

procedure TMoldForm.BandText(X, Y: Integer; const AText: string; AColor: TColor);
begin
  FBand.Brush.Style := bsClear;
  FBand.Font.Color := AColor;
  FBand.TextOut(X, Y, AText);
  FBand.Brush.Style := bsSolid;
end;

procedure TMoldForm.PaintBars(Sender: TObject);
var
  W, H, I, B, X, Y, BarW, Gap: Integer;
  MaxV, V, Sum: Double;
begin
  BandBegin(pbBars);
  W := pbBars.Width;
  H := pbBars.Height;
  BandText(12, 8, '2 条读路线：每张照片的平均可判读率（R1 蓝 / R2 绿）', clMuted);

  MaxV := 1.0;
  Gap := 18;
  BarW := (W - 90 - Gap * FBench.PhotoCount * 2) div Max(1, FBench.PhotoCount * 2);
  if BarW < 6 then BarW := 6;
  for I := 0 to FBench.PhotoCount - 1 do
    for B := 0 to 1 do
      begin
        Sum := 0;
        for Y := 0 to BandCount - 1 do
          if B = 0 then Sum := Sum + FBench.Photo(I).Bands[Y].FillFixed
          else Sum := Sum + FBench.Photo(I).Bands[Y].FillOtsu;
        V := Sum / BandCount;
        X := 60 + (I * 2 + B) * (BarW + Gap);
        Y := H - 46 - Round((H - 96) * V / MaxV);
        if B = 0 then BandFill(Rect(X, Y, X + BarW, H - 46), clAccent)
        else BandFill(Rect(X, Y, X + BarW, H - 46), clGood);
      end;
  BandLine(48, H - 46, W - 12, H - 46, TColor($00473F38));
  for I := 0 to FBench.PhotoCount - 1 do
    BandText(60 + I * 2 * (BarW + Gap), H - 40, LabelOf(FBench.Photo(I).Name), clMuted);
  BandFill(Rect(W - 190, 12, W - 178, 24), clAccent);
  BandFill(Rect(W - 100, 12, W - 88, 24), clGood);
  BandText(W - 174, 8, 'R1', clInk);
  BandText(W - 84, 8, 'R2', clInk);
  BandLine(0, 0, W - 1, 0, TColor($003B342E));
  BandLine(0, H - 1, W - 1, H - 1, TColor($003B342E));
  BandLine(0, 0, 0, H - 1, TColor($003B342E));
  BandLine(W - 1, 0, W - 1, H - 1, TColor($003B342E));
  BandEnd;
end;

procedure TMoldForm.PaintGap(Sender: TObject);
var
  W, H, I, X, Y, BarW: Integer;
  V: Double;
  Cap: string;
begin
  BandBegin(pbGap);
  W := pbGap.Width;
  H := pbGap.Height;
  if FAux = 1 then Cap := '两条线读数差：越往右上，两路分歧越大'
  else if FAux = 2 then Cap := '照片面积折尺：每张照片按可判读率折算要除霉的面积'
  else Cap := 'R1 逐带可判读率：每张照片五条带，蓝 = R1，绿 = R2';
  BandText(12, 8, Cap, clMuted);

  BarW := (W - 100) div Max(1, FBench.PhotoCount * BandCount);
  if BarW < 4 then BarW := 4;
  for I := 0 to FBench.PhotoCount * BandCount - 1 do
    begin
      V := FBench.Photo(I div BandCount).Bands[I mod BandCount].FillFixed;
      X := 60 + I * BarW;
      Y := H - 46 - Round((H - 90) * V);
      BandFill(Rect(X, Y, X + BarW - 2, H - 46), clAccent);
      V := FBench.Photo(I div BandCount).Bands[I mod BandCount].FillOtsu;
      Y := H - 46 - Round((H - 90) * V);
      BandFill(Rect(X, Y, X + BarW - 2, Y + 3), clGood);
    end;

  BandLine(52, H - 46, W - 12, H - 46, TColor($00473F38));
  for I := 0 to FBench.PhotoCount - 1 do
    BandText(60 + I * BandCount * BarW, H - 40, LabelOf(FBench.Photo(I).Name), clMuted);
  BandLine(0, 0, W - 1, 0, TColor($003B342E));
  BandLine(0, H - 1, W - 1, H - 1, TColor($003B342E));
  BandLine(0, 0, 0, H - 1, TColor($003B342E));
  BandLine(W - 1, 0, W - 1, H - 1, TColor($003B342E));
  BandEnd;
end;

procedure TMoldForm.PaintCover(Sender: TObject);
var
  W, H, I, B, X, Y, PrevX, PrevY: Integer;
  V: Double;
begin
  BandBegin(pbCover);
  W := pbCover.Width;
  H := pbCover.Height;
  BandText(12, 8, '辅助视图：六张照片 × 五带，R1（蓝）与 R2（绿）两条折线', clMuted);
  BandLine(50, H - 36, W - 16, H - 36, TColor($00473F38));
  BandLine(50, 40, 50, H - 36, TColor($00473F38));
  BandText(20, 30, '100%', clMuted);
  BandText(24, H - 52, '0', clMuted);

  for B := 0 to 1 do
    begin
      PrevX := -1;
      PrevY := 0;
      for I := 0 to FBench.PhotoCount * BandCount - 1 do
        begin
          if B = 0 then V := FBench.Photo(I div BandCount).Bands[I mod BandCount].FillFixed
          else V := FBench.Photo(I div BandCount).Bands[I mod BandCount].FillOtsu;
          X := 50 + Round(I * (W - 80) / Max(1, FBench.PhotoCount * BandCount - 1));
          Y := H - 36 - Round((H - 90) * V);
          if PrevX >= 0 then
            if B = 0 then BandLine(PrevX, PrevY, X, Y, clAccent)
            else BandLine(PrevX, PrevY, X, Y, clGood);
          if FMark then
            if B = 0 then BandFill(Rect(X - 3, Y - 3, X + 4, Y + 4), clAccent)
            else BandFill(Rect(X - 3, Y - 3, X + 4, Y + 4), clGood);
          PrevX := X;
          PrevY := Y;
        end;
    end;
  for I := 0 to FBench.PhotoCount - 1 do
    begin
      X := 50 + Round((I * BandCount + 2) * (W - 80) / Max(1, FBench.PhotoCount * BandCount - 1));
      BandText(X - 20, H - 32, LabelOf(FBench.Photo(I).Name), clMuted);
    end;
  BandLine(0, 0, W - 1, 0, TColor($003B342E));
  BandLine(0, H - 1, W - 1, H - 1, TColor($003B342E));
  BandLine(0, 0, 0, H - 1, TColor($003B342E));
  BandLine(W - 1, 0, W - 1, H - 1, TColor($003B342E));
  BandEnd;
end;

procedure TMoldForm.ForceRender;
begin
  LayoutGrids;
  ShowPageEx(FPage);
  pbBars.Invalidate;
  pbGap.Invalidate;
  pbCover.Invalidate;
  Update;
end;

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

function TMoldForm.TotalControls: Integer;
begin
  Result := CountTree(Self);
end;

procedure DumpTree(const AControl: TWinControl; const ALines: TStringList;
  const ADepth: Integer);
var
  I: Integer;
  C: TControl;
  Pad, S: string;
begin
  SetLength(Pad, ADepth * 2);
  if Length(Pad) > 0 then FillChar(Pad[1], Length(Pad), ' ');
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      S := Format('%s%s %s  L%d T%d W%d H%d  vis=%s',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height,
         BoolToStr(C.Visible, True)]);
      ALines.Add(S);
      if C is TWinControl then
        DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TMoldForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    Lines.SaveToFile(AFile);
  finally
    Lines.Free;
  end;
end;

function TMoldForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TMoldForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 3 do
    begin
      ShowPageEx(I);
      Repaint;
      Application.ProcessMessages;
      Update;
      Sleep(80);
      Repaint;
      Application.ProcessMessages;
      if CaptureForm(Self, DemoOutFile(Format('page%d', [I + 1]), '.png')) then
        Inc(Result);
    end;
  ShowPageEx(0);
end;

function TMoldForm.ReportText: string;
var
  I, B, Over, Under: Integer;
  Sum, Th, ThMin, ThMax: Double;
begin
  Sum := 0;
  Th := 0;
  ThMin := 255;
  ThMax := 0;
  Over := 0;
  Under := 0;
  for I := 0 to FBench.PhotoCount - 1 do
    for B := 0 to BandCount - 1 do
      begin
        Sum := Sum + Abs(FBench.Photo(I).Bands[B].FillFixed -
          FBench.Photo(I).Bands[B].FillOtsu);
        Th := Th + FBench.Photo(I).Bands[B].ThOtsu;
        ThMin := Min(ThMin, FBench.Photo(I).Bands[B].ThOtsu);
        ThMax := Max(ThMax, FBench.Photo(I).Bands[B].ThOtsu);
        if FBench.Photo(I).Bands[B].FillFixed > 0.6 then Inc(Over);
        if FBench.Photo(I).Bands[B].FillFixed < 0.05 then Inc(Under);
      end;
  Result :=
    Format('photos=%d', [FBench.PhotoCount]) + sLineBreak +
    Format('bands=%d', [FBench.PhotoCount * BandCount]) + sLineBreak +
    Format('mean_fill_R1=%.3f', [FBench.MeanFillFixed]) + sLineBreak +
    Format('mean_fill_R2=%.3f', [FBench.MeanFillOtsu]) + sLineBreak +
    Format('mean_gap=%.3f', [FLastGap]) + sLineBreak +
    Format('otsu_min=%d', [Round(ThMin)]) + sLineBreak +
    Format('otsu_max=%d', [Round(ThMax)]) + sLineBreak +
    Format('otsu_mean=%.1f', [Th / Max(1, FBench.PhotoCount * BandCount)]) + sLineBreak +
    Format('bands_over_60pct=%d', [Over]) + sLineBreak +
    Format('bands_under_5pct=%d', [Under]) + sLineBreak +
    Format('ref_gap_loaded=%s', [BoolToStr(FBench.RefLoaded, True)]) + sLineBreak +
    Format('ref_gap_mean=%.3f', [FBench.RefMeanGap]) + sLineBreak +
    Format('grade_error=%.2f', [GradeError]) + sLineBreak +
    Format('worst_photo=%s', [FBench.Photo(FBench.WorstIndex).Name]) + sLineBreak +
    Format('worst_band=%d', [FBench.WorstBand(FBench.WorstIndex) + 1]) + sLineBreak +
    Format('data_dir=%s', [FDataDir]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('view=%dx%d', [pnlMain.Width, pnlMain.Height]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak +
    Format('faults=%d', [FFaults]) + sLineBreak;
end;

end.
