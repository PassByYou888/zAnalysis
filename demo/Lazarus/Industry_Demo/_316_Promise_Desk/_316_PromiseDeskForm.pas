unit _316_PromiseDeskForm;

{

  Window for demo 316 - the delivery promise board (LCL).

  Ported from S:\Industry_Demo\_316_Promise_Desk\_316_PromiseDeskForm.pas.

  Not a card show: this one is a departure board.  The window is dark, the rows
  are quotes, and the numbers are read left to right the way a planner reads a
  timetable.  The curve is the small picture on the right; the board is the
  argument.

      header
      KPI strip (seven days / what sales asked / the peak / the stock cash)
      +-------------------------------+---------------------------+
      | 发车板: one row per quoted    | 净利随承诺走（曲线）      |
      | promise, eight rows, the      | 钱去哪了（毛利拆四条）    |
      | selected row lit              |                           |
      +-------------------------------+---------------------------+

  Port notes:
    * the two paint boxes are alClient inside their cards, and the original
      keeps a two pixel left and a title-high top margin.  In LCL the equivalent
      of those margins is BorderSpacing, which alignment honours without an
      extra flag, so PaintBoard carries Left 2 / Top 36 and PaintCurve Left 2 /
      Top 52 - that is what puts the drawn header under the card title;
    * the card titles stay real TLabels in front of the paint box, so the board
      keeps its caption even though the paint box fills the card behind it;
    * both combos get their ItemIndex in FormShow behind FSilent (defect #19);
    * the preview is the board at box size in a pf24bit bitmap, so it can be
      compared with the Delphi _preview.png pixel for pixel.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _316_PromiseDeskScene;

type
  TPromiseDeskForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSub: TLabel;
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
    CardBoard: TPanel;
    LblBoardTitle: TLabel;
    LblBoardTag: TLabel;
    PaintBoard: TPaintBox;
    CardCurve: TPanel;
    LblCurveTitle: TLabel;
    LblCurveTag: TLabel;
    PaintCurve: TPaintBox;
    PanelBottom: TPanel;
    LblDayCap: TLabel;
    ComboDay: TComboBox;
    LblSvcCap: TLabel;
    ComboService: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintBoardPaint(Sender: TObject);
    procedure PaintCurvePaint(Sender: TObject);
    procedure ComboDayChange(Sender: TObject);
    procedure ComboServiceChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPromiseDeskScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FDay: Double;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawBoard(const C: TCanvas; const W, H: Integer);
    procedure DrawCurve(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer;
      const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  PromiseForm316: TPromiseDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_316_Promise_Desk';

{ The dark palette of the board, same integers as the Delphi window. }
var
  CDesk, CCard, CRow, CHair, CInk, CMuted, CAmber, CGreen, CRed, CCyan: TColor;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
end;

{ Figures on the board are monospaced, so the columns line up. }
procedure SayMono(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
end;

{ Right aligned figures: the anchor is the right edge of the column. }
procedure SayRight(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(XRight - C.TextWidth(S), Y, S);
  C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Width := 1;
end;

function Pick(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

function PickS(const ATest: Boolean; const AYes, ANo: string): string;
begin
  if ATest then Result := AYes else Result := ANo;
end;

function Wan(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0.0', AValue / 10000);
end;

function Num(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0', AValue);
end;

{ ------------------------------------------------------------------- window }

procedure TPromiseDeskForm.FormCreate(Sender: TObject);
begin
  { Every file this demo writes sits beside the executable. }
  EvidenceBegin('316 promise desk');

  CDesk := C_(14, 16, 20);
  CCard := C_(27, 30, 36);
  CRow := C_(23, 26, 31);
  CHair := C_(52, 57, 66);
  CInk := C_(232, 234, 238);
  CMuted := C_(138, 143, 152);
  CAmber := C_(232, 176, 75);
  CGreen := C_(79, 183, 131);
  CRed := C_(224, 96, 90);
  CCyan := C_(95, 168, 200);

  FScene := TPromiseDeskScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FDay := 5;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardBoard.Color := CCard;
  CardCurve.Color := CCard;

  Caption := '316 交付承诺台 — 48 小时到底值多少钱';
  LblTitle.Caption := '交付承诺台';
  LblSub.Caption := '316 · 制造 · 销售要的两天，是拿运费换日历；换到哪一天最划算，这张板子算给你看';
  BtnClose.Caption := '关闭';

  LblBoardTitle.Caption := '发 车 板';
  LblBoardTag.Caption := '每一行是承诺的天数，右边是这一年的账；亮行是正在看的那一行';
  LblCurveTitle.Caption := '净利随承诺走';
  LblCurveTag.Caption := '左边是曲线，右边是钱去哪了';

  LblDayCap.Caption := '看哪一档';
  LblSvcCap.Caption := '服务水平';
  BtnExport.Caption := '导出这张板';
  BtnAbout.Caption := '关于';

  ComboDay.Items.Clear;
  ComboDay.Items.Add('8 天');
  ComboDay.Items.Add('7 天');
  ComboDay.Items.Add('6 天');
  ComboDay.Items.Add('5 天');
  ComboDay.Items.Add('4 天');
  ComboDay.Items.Add('3 天');
  ComboDay.Items.Add('2 天');

  ComboService.Items.Clear;
  ComboService.Items.Add('90%');
  ComboService.Items.Add('95%');
  ComboService.Items.Add('98%');
  { The indices land in FormShow - see the port note in the header. }
end;

procedure TPromiseDeskForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPromiseDeskForm.FormShow(Sender: TObject);
begin
  FSilent := True;
  ComboDay.ItemIndex := 3;
  ComboService.ItemIndex := 1;
  FSilent := False;
  Layout;
  UpdateKpi;
  if FFatal <> '' then
      UpdateStatus('准备失败：' + FFatal)
  else
      UpdateStatus('板子摊开了，八档一起看');
end;

procedure TPromiseDeskForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing the window leaves the same evidence a --shot run leaves.  The click
    sweep can reach Close twice, so only the first pass captures. }
  if FClosed then
      Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TPromiseDeskForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPromiseDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintBoard.Invalidate;
  PaintCurve.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变了，板子重新排过');
  FReady := True;
end;

procedure TPromiseDeskForm.Layout;
var
  W, W4: Integer;
begin
  { Four KPI cells across the strip, then the board at 60 % of the body - never
    under 560 and never so wide that the curve loses its 300 px. }
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W4 := W div 4;
  Cell1.Width := W4;
  Cell2.Width := W4;
  Cell3.Width := W4;
  Cell4.Width := W4;

  W := PanelBody.ClientWidth;
  CardBoard.Width := W * 60 div 100;
  if CardBoard.Width < 560 then CardBoard.Width := 560;
  if CardBoard.Width > W - 300 then CardBoard.Width := W - 300;
end;

procedure TPromiseDeskForm.UpdateKpi;
var
  R7, R3, RB: TPromiseRow;
begin
  R7 := FScene.Eval(7);
  R3 := FScene.Eval(3);
  RB := FScene.Eval(FScene.BestDays);

  Cap1.Caption := '今天：七天承诺';
  Val1.Caption := Wan(R7.Net) + ' 万';
  Det1.Caption := Format('%s 件，运费 %.1f 元/件', [Num(R7.Demand),
    R7.FreightRate]);

  Cap2.Caption := '销售要的三天';
  Val2.Caption := Wan(R3.Net) + ' 万';
  Det2.Caption := Format('比七天%s %s 万，运费涨到 %.1f', [
    PickS(R3.Net < R7.Net, '少赚', '多赚'), Wan(Abs(R3.Net - R7.Net)),
    R3.FreightRate]);

  Cap3.Caption := Format('峰顶：%s 天', [FormatFloat('0.0', FScene.BestDays)]);
  Val3.Caption := Wan(RB.Net) + ' 万';
  Det3.Caption := Format('比七天多 %s 万，比三天多 %s 万', [
    Wan(RB.Net - R7.Net), Wan(RB.Net - R3.Net)]);

  Cap4.Caption := '压货的钱';
  Val4.Caption := Wan(R7.StockCash) + ' → ' + Wan(R3.StockCash) + ' 万';
  Det4.Caption := Format('承诺缩一半，库存反而少 %s 万', [
    Wan(R7.StockCash - R3.StockCash)]);
end;

procedure TPromiseDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('看 %s 天：净利 %s 万 ／ 需求 %s 件 ／ 运费 %.2f 元 ／ '
    + '库存现金 %s 万 ／ 服务水平 %s ／ %s',
    [FormatFloat('0', FDay), Wan(FScene.Eval(FDay).Net),
     Num(FScene.Eval(FDay).Demand), FScene.Eval(FDay).FreightRate,
     Wan(FScene.Eval(FDay).StockCash),
     FormatFloat('0%', FScene.Service), ANote]);
end;

{ -------------------------------------------------------------------- board }

procedure TPromiseDeskForm.DrawBoard(const C: TCanvas; const W, H: Integer);
const
  Rows: array[0..6] of Integer = (8, 7, 6, 5, 4, 3, 2);
var
  Days, I, Y, RowH, TextY, ColDay, ColDem, ColFr, ColCash, ColNet, ColDelta,
    ColTag: Integer;
  R, R7: TPromiseRow;
  Lit, IsBest, IsNow, IsAsk: Boolean;
  TagText: string;
  Delta: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  R7 := FScene.Eval(7);

  { the columns follow the card, so the board still reads on a small window }
  ColDay := 14;
  ColDem := W * 10 div 100;
  ColFr := W * 26 div 100;
  ColCash := W * 41 div 100;
  ColNet := W * 58 div 100;
  ColDelta := W * 75 div 100;
  ColTag := W - 90;

  { header: small amber caps, a hairline under }
  SayMono(C, ColDay, 8, 'DAYS', 8, CMuted);
  SayRight(C, ColFr - 16, 8, 'DEMAND', 8, CMuted);
  SayRight(C, ColCash - 16, 8, 'FREIGHT', 8, CMuted);
  SayRight(C, ColNet - 16, 8, 'STOCK 万', 8, CMuted);
  SayRight(C, ColDelta - 16, 8, 'NET 万', 8, CMuted);
  SayRight(C, ColTag - 16, 8, 'VS 7D', 8, CMuted);
  Seg(C, 10, 26, W - 12, 26, CHair);

  RowH := (H - 34) div 7;
  if RowH > 62 then RowH := 62;
  Y := 30;

  for I := 0 to 6 do
    begin
      Days := Rows[I];
      R := FScene.Eval(Days);
      Lit := Abs(Days - FDay) < 0.01;
      IsNow := Days = 7;
      IsAsk := Days = 3;
      IsBest := Abs(Days - FScene.BestDays) < 0.51;

      if Lit then
        Box(C, 8, Y, W - 10, Y + RowH - 2, CAmber)
      else if Odd(I) then
        Box(C, 8, Y, W - 10, Y + RowH - 2, CRow);

      TextY := Y + RowH div 2 - 11;

      if Lit then
        begin
          { The lit row is amber, so everything on it flips to the desk colour. }
          SayMono(C, ColDay, TextY, Format('%d', [Days]), 15, CDesk, True);
          SayRight(C, ColFr - 16, TextY, Num(R.Demand), 11, CDesk);
          SayRight(C, ColCash - 16, TextY, FormatFloat('0.00', R.FreightRate), 11, CDesk);
          SayRight(C, ColNet - 16, TextY, Wan(R.StockCash), 11, CDesk);
          SayRight(C, ColDelta - 16, TextY, Wan(R.Net), 12, CDesk, True);
        end
      else
        begin
          SayMono(C, ColDay, TextY, Format('%d', [Days]), 15, CInk, True);
          SayRight(C, ColFr - 16, TextY, Num(R.Demand), 11, CInk);
          SayRight(C, ColCash - 16, TextY, FormatFloat('0.00', R.FreightRate), 11,
            Pick(Days < 7, CRed, CInk));
          SayRight(C, ColNet - 16, TextY, Wan(R.StockCash), 11, CMuted);
          SayRight(C, ColDelta - 16, TextY, Wan(R.Net), 12,
            Pick(R.Net >= R7.Net, CGreen, CInk), True);
        end;

      Delta := R.Net - R7.Net;
      if Abs(Delta) < 1 then
        SayRight(C, ColTag - 16, TextY, '-', 11, Pick(Lit, CDesk, CMuted))
      else
        SayRight(C, ColTag - 16, TextY,
          PickS(Delta > 0, '+', '-') + Wan(Abs(Delta)), 11,
          Pick(Lit, CDesk, Pick(Delta > 0, CGreen, CRed)));

      TagText := '';
      if IsNow then TagText := '今日';
      if IsBest then TagText := '峰顶';
      if IsAsk then TagText := '销售要的';
      if IsNow and IsBest then TagText := '今日·峰顶';
      if TagText <> '' then
        Say(C, ColTag, TextY + 2, TagText, 8,
          Pick(Lit, CDesk, Pick(IsAsk, CRed, Pick(IsBest, CGreen, CMuted))));

      Y := Y + RowH;
    end;

  { the line the whole demo is about, under the board }
  Y := 30 + RowH * 7 + 6;
  if Y + 40 < H then
    begin
      Seg(C, 10, Y, W - 12, Y, CHair);
      Say(C, 12, Y + 8, '承诺缩一天，运费就多一截；缩到底，运费把毛利吃光。', 9, CMuted);
      Say(C, 12, Y + 26, '峰顶不在七天，也不在销售要的三天。', 9, CAmber);
    end;
end;

{ -------------------------------------------------------------------- curve }

procedure TPromiseDeskForm.DrawCurve(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, X, Y, Split, BarY, BarH, BarW, SegX, SegW: Integer;
  Lo, Hi, V, Days: Double;
  R, R7: TPromiseRow;
  Parts: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TColor;

  function YOf(const AValue: Double): Integer;
  begin
    Result := PY + PH - Round(PH * (AValue - Lo) / (Hi - Lo));
  end;

  function XOf(const ADays: Double): Integer;
  begin
    Result := PX + Round(PW * (ADays - 1) / 9);
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  R7 := FScene.Eval(7);

  { the top 58 % is the curve, the rest is where the margin went }
  Split := H * 58 div 100;
  PX := 62;
  PY := 22;
  PW := W - 62 - 20;
  PH := Split - 22 - 30;
  if PH < 100 then PH := 100;

  Lo := 0;
  Hi := 0;
  Days := 1;
  while Days <= 10 do
    begin
      V := FScene.Eval(Days).Net;
      if V < Lo then Lo := V;
      if V > Hi then Hi := V;
      Days := Days + 0.25;
    end;
  Hi := Hi * 1.10;
  Lo := Lo - Abs(Lo) * 0.16 - 1;
  if Hi - Lo < 1 then Hi := Lo + 1;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      SayMono(C, 6, Y - 7, FormatFloat('#,##0', (Hi - (Hi - Lo) * I / 4) / 10000),
        8, CMuted);
    end;
  SayMono(C, PX - 4, PY - 14, '万元', 8, CMuted);

  { zero line, in case the scan dips under it }
  if (Lo < 0) and (Hi > 0) then
    Seg(C, PX, YOf(0), PX + PW, YOf(0), C_(96, 102, 112));

  { the three quotes that matter: today, what sales asked, the peak }
  X := XOf(7);
  Seg(C, X, PY, X, PY + PH, C_(96, 102, 112));
  Say(C, X - 12, PY + 2, '七天', 8, CMuted);
  X := XOf(3);
  Seg(C, X, PY, X, PY + PH, CRed);
  Say(C, X - 24, PY + 2, '三天', 8, CRed);

  C.Pen.Color := CAmber;
  C.Pen.Width := 2;
  Days := 1;
  while Days <= 9.0001 do
    begin
      X := XOf(Days);
      Y := YOf(FScene.Eval(Days).Net);
      if Days = 1 then C.MoveTo(X, Y) else C.LineTo(X, Y);
      Days := Days + 0.25;
    end;
  C.Pen.Width := 1;

  X := XOf(FScene.BestDays);
  Y := YOf(FScene.BestNet);
  C.Brush.Color := CGreen;
  C.Pen.Color := CGreen;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  Say(C, X + 8, Y - 20, FormatFloat('0.00', FScene.BestDays) + ' 天', 9,
    CGreen, True);

  for I := 1 to 9 do
    begin
      X := XOf(I);
      SayMono(C, X - 3, PY + PH + 4, IntToStr(I), 8, CMuted);
    end;
  SayMono(C, PX + PW - 20, PY + PH + 16, '天', 8, CMuted);

  { --- where the gross margin goes, for the selected quote ---------------- }
  BarY := Split + 34;
  BarH := 26;
  BarW := W - 40;
  R := FScene.Eval(FDay);

  Say(C, 12, Split + 8, Format('钱去哪了：%s 天的 %s 元毛利', [
    FormatFloat('0', FDay), Num(R.Gross)]), 9, CInk, True);

  Parts[0] := R.Freight;
  Parts[1] := R.Carry;
  Parts[2] := R.Shortfall;
  Parts[3] := R.Net;
  Names[0] := '运费';
  Names[1] := '库存利息';
  Names[2] := '缺货';
  Names[3] := '留下';
  Cols[0] := CRed;
  Cols[1] := CCyan;
  Cols[2] := C_(150, 118, 60);
  Cols[3] := CGreen;

  SegX := 12;
  for I := 0 to 3 do
    begin
      SegW := Round(BarW * Parts[I] / R.Gross);
      if SegW < 0 then SegW := 0;
      Box(C, SegX, BarY, SegX + SegW, BarY + BarH, Cols[I]);
      if SegW > 44 then
        SayMono(C, SegX + 5, BarY + 5, FormatFloat('0%', Parts[I] / R.Gross), 9,
          CDesk, True);
      SegX := SegX + SegW;
    end;

  SegX := 12;
  for I := 0 to 3 do
    begin
      Box(C, SegX, BarY + BarH + 10, SegX + 9, BarY + BarH + 17, Cols[I]);
      Say(C, SegX + 13, BarY + BarH + 7, Format('%s %s 万', [Names[I],
        Wan(Parts[I])]), 8, CMuted);
      SegX := SegX + 108;
    end;

  if BarY + BarH + 44 < H then
    Say(C, 12, BarY + BarH + 36,
      '七天这一天，毛利里 ' + FormatFloat('0%', R.Net / R.Gross)
      + ' 留得下来；运费吃掉的那一块，就是"买日历"的钱。', 8, CMuted);
end;

procedure TPromiseDeskForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPromiseDeskForm.PaintBoardPaint(Sender: TObject);
begin
  try
    DrawBoard(PaintBoard.Canvas, PaintBoard.ClientWidth, PaintBoard.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintBoard.Canvas, PaintBoard.ClientWidth,
        PaintBoard.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPromiseDeskForm.PaintCurvePaint(Sender: TObject);
begin
  try
    DrawCurve(PaintCurve.Canvas, PaintCurve.ClientWidth, PaintCurve.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCurve.Canvas, PaintCurve.ClientWidth,
        PaintCurve.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TPromiseDeskForm.ComboDayChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  case ComboDay.ItemIndex of
    0: FDay := 8;
    1: FDay := 7;
    2: FDay := 6;
    3: FDay := 5;
    4: FDay := 4;
    5: FDay := 3;
  else
    FDay := 2;
  end;
  PaintBoard.Invalidate;
  PaintCurve.Invalidate;
  UpdateStatus('换了一档');
end;

procedure TPromiseDeskForm.ComboServiceChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  try
    case ComboService.ItemIndex of
      0: FScene.SetService(0.90);
      1: FScene.SetService(0.95);
    else
      FScene.SetService(0.98);
    end;
    UpdateKpi;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
  PaintBoard.Invalidate;
  PaintCurve.Invalidate;
  UpdateStatus('服务水换了，安全库存跟着动');
end;

procedure TPromiseDeskForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  D: Integer;
  R: TPromiseRow;
  FileName: string;
begin
  FileName := DemoOutFile('promise_board', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('days,demand,freight_rate,stock_cash,carry,shortfall,'
      + 'freight_cost,gross,net');
    for D := 2 to 8 do
      begin
        R := FScene.Eval(D);
        Lines.Add(Format('%d,%.0f,%.4f,%.0f,%.0f,%.0f,%.0f,%.0f,%.0f',
          [D, R.Demand, R.FreightRate, R.StockCash, R.Carry, R.Shortfall,
           R.Freight, R.Gross, R.Net]));
      end;
    Lines.Add(Format('# service=%.2f best_days=%.2f best_net=%.0f',
      [FScene.Service, FScene.BestDays, FScene.BestNet]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPromiseDeskForm.BtnAboutClick(Sender: TObject);
var
  R7, R3, RB: TPromiseRow;
begin
  R7 := FScene.Eval(7);
  R3 := FScene.Eval(3);
  RB := FScene.Eval(FScene.BestDays);
  ShowMessage('演示 316 ／ 制造·交付承诺' + sLineBreak + sLineBreak
    + Format('今天七天：净利 %s 元，需求 %s 件，运费 %.1f 元/件。',
      [Num(R7.Net), Num(R7.Demand), R7.FreightRate]) + sLineBreak
    + Format('销售要三天：净利 %s 元，需求 %s 件，运费 %.1f 元/件。',
      [Num(R3.Net), Num(R3.Demand), R3.FreightRate]) + sLineBreak
    + Format('峰顶 %.2f 天：净利 %s 元。', [FScene.BestDays, Num(RB.Net)])
    + sLineBreak + sLineBreak
    + '三件事同时动：需求随承诺缩短而涨（弹性 0.35），运费随日历缩短而涨'
    + '（七天 6 元、三天 14 元），库存现金几乎不动——因为天数少了，'
    + '日量却大了。' + sLineBreak + sLineBreak
    + Format('所以三天是拿 %s 元的运费去换 %s 元的毛利，净亏 %s 元。',
      [Num(R3.Freight - R7.Freight), Num(R3.Gross - R7.Gross),
       Num(R7.Net - R3.Net)]) + sLineBreak
    + '自检逐条验过：需求弹性、运费换算、安全库存、在库与在途、'
    + '毛利拆项、净利恒等式、峰顶两侧都更低、一天承诺必亏。');
end;

procedure TPromiseDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TPromiseDeskForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the board at box size, so it can be compared with the Delphi
    _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintBoard.ClientWidth);
    Bmp.Height := Math.Max(260, PaintBoard.ClientHeight);
    DrawBoard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPromiseDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPromiseDeskForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPromiseDeskForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPromiseDeskForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintBoard.Invalidate;
  PaintCurve.Invalidate;
  PaintBoard.Update;
  PaintCurve.Update;
end;

end.
