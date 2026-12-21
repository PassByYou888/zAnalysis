unit _368_TicketForm;

{

  368 - the window.  Layout in _368_TicketForm.dfm; this unit draws the two cards.

  Left: thirty of the two hundred test notes as a ledger.  One line per note:
  the row number, the class the best reader gave it, a bar for how long the
  machine was down, and a red cross where it was wrong.  Reading down that
  column is what a service manager does - the four classes band, and the
  crosses sit exactly where two classes use the same words.

  Right: five readers against four measures, as a heat grid, then what each
  one costs a year.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.jpeg, Vcl.Imaging.pngimage,
  _368_TicketScene;

type
  TTicketForm = class(TForm)
    pnlTop: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblBrand: TLabel;
    lblBrand2: TLabel;
    pnlKpi: TPanel;
    k1: TLabel;
    k1v: TLabel;
    k2: TLabel;
    k2v: TLabel;
    k3: TLabel;
    k3v: TLabel;
    k4: TLabel;
    k4v: TLabel;
    pnlBottom: TPanel;
    lblHint: TLabel;
    btnExport: TButton;
    btnAbout: TButton;
    pnlLeft: TPanel;
    pbLeft: TPaintBox;
    pnlRight: TPanel;
    pbRight: TPaintBox;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure pbLeftPaint(Sender: TObject);
    procedure pbRightPaint(Sender: TObject);
    procedure btnExportClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
  private
    FScene: TTicketScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure UpdateKpi;
  public
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

implementation

const
  ColBg = $00101820;
  ColCard = $00182030;
  ColEdge = $00304058;
  ColInk = $00F4F6FA;
  ColDim = $00A0B0C8;
  ColFaint = $00687C98;
  ColOk = $0070D090;
  ColBad = $006060E0;
  ColRoute: array [1 .. 5] of TColor =
    ($00F0A060, $00A0D060, $00FFC070, $0060C0F0, $00F090D0);

{$R *.dfm}

procedure TTicketForm.FormCreate(Sender: TObject);
begin
  Color := ColBg;
  pnlTop.Color := $000C141E;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000C141E;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;
  FScene := TTicketScene.Create;
  FScene.Prepare;
  FReady := True;
  UpdateKpi;
end;

procedure TTicketForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TTicketForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TTicketForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TTicketForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TTicketForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

{ ------------------------------------------------------------------ left }

procedure TTicketForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, Y, RowH, XChip, XBar, BarMax, BW: Integer;
  Plot: TRect;
  Col: TColor;
  C: Integer;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '两百张考试单里的三十张，一行一张',
    '色块＝它被判成的故障类；中间条＝停机时长；最右绿勾红叉＝判对没有');

  Plot := Rect(20, 92, W - 18, H - 86);
  AC.Brush.Color := $000C1218;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot);

  RowH := Plot.Height div (FScene.RowCount + 2);
  if RowH > 18 then RowH := 18;
  XChip := Plot.Left + 44;
  XBar := XChip + 76;
  BarMax := Plot.Right - 150 - XBar;

  TextAt(AC, Plot.Left + 8, Plot.Top + 4, '序', ColFaint, 8, False);
  TextAt(AC, XChip, Plot.Top + 4, '判给的类', ColFaint, 8, False);
  TextAt(AC, XBar, Plot.Top + 4, '停机', ColFaint, 8, False);
  TextAt(AC, Plot.Right - 52, Plot.Top + 4, '对错', ColFaint, 8, False);

  for I := 0 to FScene.RowCount - 1 do
    begin
      Y := Plot.Top + 22 + I * RowH;
      C := FScene.PredClsOf(I);
      Col := TColor(FScene.ClassColour(C));
      TextAt(AC, Plot.Left + 8, Y + 1, Format('%d', [I + 1]), ColFaint, 8, False);

      AC.Brush.Color := Col;
      AC.Pen.Color := Col;
      AC.Rectangle(XChip, Y, XChip + 62, Y + RowH - 4);
      TextAt(AC, XChip + 4, Y - 1, FScene.ClassName(C), $00101820, 8, True);

      BW := Round(FScene.HoursOf(I) / 8.0 * BarMax);
      AC.Brush.Color := $00304454;
      AC.Pen.Color := $00304454;
      AC.Rectangle(XBar, Y + RowH div 2 - 3, XBar + Max(3, BW), Y + RowH div 2 + 3);
      RightAt(AC, Plot.Right - 74, Y - 1, Format('%.1fh', [FScene.HoursOf(I)]), ColDim, 8, False);

      if FScene.RowOkOf(I) then
        begin
          AC.Pen.Color := ColOk;
          AC.Pen.Width := 2;
          AC.MoveTo(Plot.Right - 52, Y + 2);
          AC.LineTo(Plot.Right - 47, Y + RowH - 5);
          AC.LineTo(Plot.Right - 38, Y);
          AC.Pen.Width := 1;
        end
      else
        begin
          AC.Pen.Color := ColBad;
          AC.Pen.Width := 2;
          AC.MoveTo(Plot.Right - 51, Y);
          AC.LineTo(Plot.Right - 40, Y + RowH - 5);
          AC.MoveTo(Plot.Right - 40, Y);
          AC.LineTo(Plot.Right - 51, Y + RowH - 5);
          AC.Pen.Width := 1;
        end;
    end;

  TextAt(AC, Plot.Left, H - 60, '判错的几张都夹在中间：红叉不会单独出现，总在两类交接处。',
    ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 38, '四类工单的措辞互相串门：渗漏的单子里写"压力掉"，',
    ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 18, '卡滞的单子里也写"压力掉"——错判就错在这几个字上。', ColFaint, 10, False);
end;

{ ----------------------------------------------------------------- right }

procedure TTicketForm.DrawRight(const AC: TCanvas);
var
  W, H, I, R, C, X, Y, CellW, CellH, BarW: Integer;
  F: TkFit;
  Vals: array [1 .. 5, 1 .. 4] of Double;
  MaxV: array [1 .. 4] of Double;
  MaxBill: Double;
  Col: TColor;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五个读法，四把尺子',
    '格子越亮越好；最后一列是停机时长的误差，反过来看的');

  MaxV[1] := 0.01; MaxV[2] := 0.01; MaxV[3] := 0.01; MaxV[4] := 0.01;
  for R := 1 to 5 do
    begin
      F := FScene.FitOf(R);
      Vals[R, 1] := F.Acc;
      Vals[R, 2] := F.MacroF1;
      Vals[R, 3] := F.PartHit;
      Vals[R, 4] := Max(0, 1.0 - F.Mae / 4.0);
      for C := 1 to 4 do
        if Vals[R, C] > MaxV[C] then MaxV[C] := Vals[R, C];
    end;

  CellW := (W - 178) div 4;
  CellH := 32;
  TextAt(AC, 150, 74, '分类准确率', ColFaint, 8, False);
  TextAt(AC, 150 + CellW, 74, '宏 F1', ColFaint, 8, False);
  TextAt(AC, 150 + CellW * 2, 74, '备件命中', ColFaint, 8, False);
  TextAt(AC, 150 + CellW * 3, 74, '停机读回', ColFaint, 8, False);

  for R := 1 to 5 do
    begin
      Y := 92 + (R - 1) * (CellH + 6);
      F := FScene.FitOf(R);
      Col := ColRoute[R];
      TextAt(AC, 18, Y + 5, F.Key, Col, 11, True);
      TextAt(AC, 46, Y + 3, F.Name, ColInk, 9, False);
      if R = FScene.BestRoute then
        TextAt(AC, 46, Y + 18, '就是它', ColOk, 8, False);
      for C := 1 to 4 do
        begin
          Vals[R, C] := Vals[R, C] / MaxV[C];
          X := 150 + (C - 1) * CellW;
          AC.Brush.Color := RGB(Round(18 + 200 * Vals[R, C]),
            Round(24 + 180 * Vals[R, C]), Round(34 + 110 * Vals[R, C]));
          AC.Pen.Color := ColEdge;
          AC.Rectangle(X, Y, X + CellW - 8, Y + CellH);
          case C of
            1: TextAt(AC, X + 6, Y + 8, Format('%.3f', [F.Acc]), $00101820, 9, True);
            2: TextAt(AC, X + 6, Y + 8, Format('%.3f', [F.MacroF1]), $00101820, 9, True);
            3: TextAt(AC, X + 6, Y + 8, Format('%.3f', [F.PartHit]), $00101820, 9, True);
          else
            TextAt(AC, X + 6, Y + 8, Format('%.2fh', [F.Mae]), $00101820, 9, True);
          end;
        end;
    end;

  Y := 92 + 5 * (CellH + 6) + 22;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y - 10);
  AC.LineTo(W - 18, Y - 10);
  TextAt(AC, 18, Y, '一年为这五个读法各付多少', ColDim, 10, True);

  MaxBill := 1;
  for R := 1 to 5 do
    if FScene.FitOf(R).Bill > MaxBill then MaxBill := FScene.FitOf(R).Bill;
  MaxBill := MaxBill * 1.05;

  for R := 1 to 5 do
    begin
      F := FScene.FitOf(R);
      Y := Y + 24;
      Col := ColRoute[R];
      if R = FScene.BestRoute then Col := ColOk;
      TextAt(AC, 18, Y, F.Key, Col, 9, True);
      BarW := Round(F.Bill / MaxBill * (W - 340));
      AC.Brush.Color := Col;
      AC.Pen.Color := Col;
      AC.Rectangle(46, Y + 3, 46 + Max(2, BarW), Y + 14);
      RightAt(AC, W - 20, Y - 2, Format('%.0f 万', [F.Bill / 10000]), Col, 9,
        R = FScene.BestRoute);
      RightAt(AC, W - 20, Y + 12, Format('错 %d 张 · 索赔差 %.0f 万',
        [F.Reviews, F.Gap / 10000]), ColFaint, 8, False);
    end;

  Y := Y + 38;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y - 12);
  AC.LineTo(W - 18, Y - 12);

  F := FScene.FitOf(FScene.BestRoute);
  TextAt(AC, 18, Y, Format('最省的是 %s %s：错 %d 张，一年 %.0f 万。',
    [F.Key, F.Name, F.Reviews, F.Bill / 10000]), ColInk, 11, True);
  TextAt(AC, 18, Y + 26, Format('字典只认 %.0f%%：它认识的那三个词，一半的单子里根本没出现；',
    [FScene.FitOf(1).Acc * 100]), ColDim, 10, False);
  TextAt(AC, 18, Y + 48, Format('贝叶斯从四百张单里学到了全部八个词，认对 %.0f%%。',
    [FScene.FitOf(2).Acc * 100]), ColDim, 10, False);
  TextAt(AC, 18, Y + 76, Format('可惜错一张最贵的不是认错那一下：R1 索赔缺口 %.0f 万，R2 只有 %.0f 万。',
    [FScene.FitOf(1).Gap / 10000, FScene.FitOf(2).Gap / 10000]), ColFaint, 10, False);
end;

procedure TTicketForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TTicketForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TTicketForm.UpdateKpi;
var
  F: TkFit;
begin
  F := FScene.FitOf(FScene.BestRoute);
  k1v.Caption := F.Key + '  ' + F.Name;
  k2v.Caption := Format('%.1f %%', [F.Acc * 100]);
  k3v.Caption := Format('%d 张 / 200', [F.Reviews]);
  k4v.Caption := Format('%.0f 万 / 年', [F.Bill / 10000]);
  k1.Caption := '年账单最低的读法';
  k2.Caption := '考试窗认对多少';
  k3.Caption := '判错几张';
  k4.Caption := '一年备件加索赔';
  lblSub.Caption := Format('%d 张工单 · 前 %d 训练 · 后 %d 考试 · 四类故障',
    [600, 400, FScene.TestCount]);
end;

procedure TTicketForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TTicketForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TTicketForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TTicketForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Jpg: TJPEGImage;
  Png: TPngImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  try
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    DC := GetDC(Handle);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, 0, 0, SRCCOPY);
    finally
      ReleaseDC(Handle, DC);
    end;
    if SameText(ExtractFileExt(AFile), '.jpg') then
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.Assign(Bmp);
          Jpg.CompressionQuality := 88;
          Jpg.SaveToFile(AFile);
        finally
          Jpg.Free;
        end;
      end
    else
      begin
        Png := TPngImage.Create;
        try
          Png.Assign(Bmp);
          Png.SaveToFile(AFile);
        finally
          Png.Free;
        end;
      end;
    Result := True;
  finally
    Bmp.Free;
  end;
end;

function TTicketForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TTicketForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, R: Integer;
  F: TkFit;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  L := TStringList.Create;
  try
    L.Add('route,name,accuracy,macro_f1,part_hit,hours_mae,claim_error,reviews,sla,bill_per_year');
    for R := 1 to 5 do
      begin
        F := FScene.FitOf(R);
        L.Add(Format('%s,%s,%.4f,%.4f,%.4f,%.3f,%.4f,%d,%d,%.2f',
          [F.Key, F.Name, F.Acc, F.MacroF1, F.PartHit, F.Mae, F.CostRel,
           F.Reviews, F.Sla, F.Bill]));
      end;
    L.Add('');
    L.Add('row,predicted,truth,ok,hours');
    for I := 0 to FScene.RowCount - 1 do
      L.Add(Format('%d,%s,%s,%d,%.1f',
        [I + 1, FScene.ClassName(FScene.PredClsOf(I)),
         FScene.ClassName(FScene.TrueClsOf(I)), Ord(FScene.RowOkOf(I)),
         FScene.HoursOf(I)]));
    L.SaveToFile(DemoOutFile('ticket', '.csv'), TEncoding.UTF8);
    ShowMessage('已导出：' + DemoOutFile('ticket', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TTicketForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '售后工单：客户打电话，服务台随手记一句"客户来电：M-240 泵体，渗漏，停机 2.5 小时"。' + sLineBreak +
    '没人有时间把这六百张单子读一遍再去备件，所以要把它变成四个字段：' + sLineBreak +
    '哪一类故障、哪个件、停多久、该赔多少。' + sLineBreak +
    sLineBreak +
    '六百张单，四类各一百五（液压渗漏、阀件卡滞、电气控制、耗材更换），' + sLineBreak +
    '类轮着来，所以训练窗和考试窗里每类都有一半。前四百训练、后两百考试。' + sLineBreak +
    '每张单有两个自家词、最多两个邻类词；另外 18% 的单子客户什么也没说清，' + sLineBreak +
    '只有"报警、异常、复现"——那几张，谁都判不对，也没人该判对。' + sLineBreak +
    sLineBreak +
    '五个读法：' + sLineBreak +
    'R1 关键词字典：人工列的三词清单，缺的五个词它永远看不见。' + sLineBreak +
    'R2 朴素贝叶斯：字符二元组，拉普拉斯平滑。' + sLineBreak +
    'R3 类中心余弦：tf 向量求质心，比夹角。' + sLineBreak +
    'R4 五近邻：跟四百张训练单比余弦，取前五投票。' + sLineBreak +
    'R5 字典加贝叶斯：字典分放大三倍后与贝叶斯对数似然相加。' + sLineBreak +
    sLineBreak +
    '账：备件成套价 3200/1800/4500/600，索赔基数 4800/2600/6200/900，' + sLineBreak +
    '错一张要人工复核 45 元、发错一套件、索赔缺口按六成计提，' + sLineBreak +
    '把电气故障读成耗材再加 1800 元停线。两百张按一个月折算，乘十二。');
end;

end.
