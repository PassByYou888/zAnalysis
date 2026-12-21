unit _371_ParkingForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  371 - the window.  Layout in _371_ParkingForm.lfm; this unit paints the two cards.

  Left: the deck itself, twelve columns by ten rows, each cell shaded by how long
  that space was occupied over the month - the five hottest are outlined white.

  Right: the five ways of selling the same deck, one bar each, the bar being the
  month's takings, with the cars that had to be turned away beside it.

  Ported from S:\Industry_Demo\_371_Parking\_371_ParkingForm.pas (VCL).  What
  the widget set forced:

  * `Padding` on the two side panels does not exist in LCL; the aligned paint
    boxes take `BorderSpacing` 12/12/6/12 and 6/12/12/12 instead, which lands the
    same 646x660 and 678x660 client areas.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` became CaptureForm, and the
    source sets SavePreview = SaveWindow, so the preview is the window itself.
  * `ForceDirectories` + `TStringList.SaveToFile(name, TEncoding.UTF8)` became the
    shared DemoWriteCsv (UTF-8 with BOM, CRLF).
  * `RGB()` is not exported by LCL `Graphics`; `RGBToColor` is the same thing.
  * LayoutKpi is the source's own routine and is kept verbatim: it is what pulls
    the four KPI blocks onto an even grid out of the window width.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _371_ParkingScene;

type
  TParkingForm = class(TForm)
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
    FScene: TParkingScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    function HeatColor(AValue: Double; AMax: Double): TColor;
    procedure UpdateKpi;
    procedure LayoutKpi;
  public
    procedure Boot;
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

var
  ParkingForm371: TParkingForm;

implementation

{$R *.lfm}

const
  ColBg = $00120F0C;
  ColCard = $001A1712;
  ColEdge = $003A3428;
  ColInk = $00F4F0E8;
  ColDim = $00A79E8C;
  ColFaint = $006E6656;
  ColOk = $0070C080;
  ColHot = $00F0F0F0;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);

{ ------------------------------------------------------------------ helpers }

procedure TParkingForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TParkingForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TParkingForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

function TParkingForm.HeatColor(AValue: Double; AMax: Double): TColor;
var
  T: Double;
  R, G, B: Integer;
begin
  if AMax <= 0 then
    begin
      Result := $00282018;
      Exit;
    end;
  T := AValue / AMax;
  if T < 0 then T := 0;
  if T > 1 then T := 1;
  { cold slate -> amber, no red: red is kept for the turned-away numbers }
  R := Round(38 + T * (232 - 38));
  G := Round(40 + T * (168 - 40));
  B := Round(46 + T * (52 - 46));
  Result := RGBToColor(R, G, B);
end;

{ ------------------------------------------------------------------ left }

procedure TParkingForm.DrawLeft(const AC: TCanvas);
var
  W, H, R, C, X, Y, CW, CH, Gap, L, T, MaxCell: Integer;
  U, MaxU, MinU: Double;
  Cell: TRect;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  { the source's locals are called Left and Top, which FPC refuses as (5002)
    because TControl.Left / TControl.Top are in scope inside a form method;
    they are L and T here and nothing else changed }
  PaintCard(AC, Rect(0, 0, W, H), '120 个车位：颜色＝这个位一个月里被占着的时间',
    '12 列 x 10 行，白框是占用最狠的五个位；越靠坡道越挤');

  Gap := 4;
  L := 22;
  T := 92;
  CW := (W - 2 * 22 - (SpaceCols - 1) * Gap) div SpaceCols;
  CH := (H - T - 74 - (SpaceRows - 1) * Gap) div SpaceRows;
  { the source computes the smaller of the two cell sides and never uses it;
    kept so the port stays line for line with the original }
  MaxCell := Min(CW, CH);

  MaxU := 0;
  MinU := 1;
  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      begin
        if FScene.Util(R, C) > MaxU then MaxU := FScene.Util(R, C);
        if FScene.Util(R, C) < MinU then MinU := FScene.Util(R, C);
      end;
  if MaxU - MinU < 0.001 then MaxU := MinU + 0.001;

  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      begin
        X := L + C * (CW + Gap);
        Y := T + R * (CH + Gap);
        U := FScene.Util(R, C);
        AC.Brush.Color := HeatColor(U - MinU, MaxU - MinU);
        if FScene.IsHot(R, C) then
          begin
            AC.Pen.Color := ColHot;
            AC.Pen.Width := 2;
          end
        else
          begin
            AC.Pen.Color := ColEdge;
            AC.Pen.Width := 1;
          end;
        Cell := Rect(X, Y, X + CW, Y + CH);
        AC.Rectangle(Cell);
        if FScene.IsHot(R, C) then
          TextAt(AC, X + 5, Y + CH div 2 - 9, Format('%.0f%%', [U * 100]),
            $00101008, 9, True);
      end;

  AC.Pen.Width := 1;
  AC.Pen.Color := ColEdge;
  AC.Brush.Style := bsClear;
  TextAt(AC, 22, H - 52, Format('整层月均占用 %.0f%%，高峰时 %.0f%%；五个最挤的位都在坡道这一侧。',
    [FScene.DeckUtil, FScene.PeakUtil]), ColDim, 10, False);
  TextAt(AC, 22, H - 28, '同一个格子，R1 卖月租时它是死水，R3 夜间共享时它一晚能翻两次台。',
    ColFaint, 9, False);
end;

{ ----------------------------------------------------------------- right }

procedure TParkingForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, BarX, BarMax, BarLen, Pitch: Integer;
  M: TMethodInfo;
  Col: TColor;
  MaxRev, Share: Double;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五种卖法：同一层车库，同一份到店曲线',
    '条长＝这个月收进来多少钱；月租整月记账，临时停车 6 元/时');

  MaxRev := 0;
  for I := 1 to 5 do
    if FScene.Method(I).Revenue > MaxRev then MaxRev := FScene.Method(I).Revenue;

  { the bar lives on the name line, between the name and the money, so nothing
    can ever land on top of a paragraph }
  BarX := 232;
  BarMax := W - 20 - 118 - BarX;
  if BarMax < 60 then BarMax := 60;

  Pitch := 62;
  if H < 500 then Pitch := 56;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 96 + (I - 1) * Pitch;
      Col := ColRoute[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);

      { the 1 is typed Double on purpose: FPC would otherwise have to choose
        between Max(Integer) and Max(Double) for a Double and a literal }
      Share := M.Revenue / Max(MaxRev, Double(1));
      BarLen := Round(Share * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + 4, BarX + Max(3, BarLen), Y + 14);

      if M.Revenue / 10000 >= 1 then
        RightAt(AC, W - 20, Y, Format('%.1f 万元/月', [M.Revenue / 10000]), Col, 10,
          I = FScene.BestMethod)
      else
        RightAt(AC, W - 20, Y, Format('%.0f 元/月', [M.Revenue]), Col, 10,
          I = FScene.BestMethod);

      TextAt(AC, 46, Y + 20, Format('%s · 占用 %.0f%% · 进 %d · 拒 %d',
        [M.Note, M.UtilPct, M.Served, M.Rejected]), ColDim, 8, False);
    end;

  Y := 96 + 5 * Pitch + 2;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  TextAt(AC, 18, Y + 10, Format('最挣钱的是 %s %s：一个月 %.0f 元，只拒了 %d 辆。',
    [M.Key, M.Name, M.Revenue, M.Rejected]), ColInk, 11, True);
  TextAt(AC, 18, Y + 36, Format('全卖月租看着稳，实际只收 %.0f 元、把 %d 辆散客挡在门外；纯计时又漏掉夜间那一段。',
    [FScene.Method(1).Revenue, FScene.Method(1).Rejected]), ColDim, 9, False);
  TextAt(AC, 18, Y + 58, '卖不卖月租不是关键，同一批位能不能卖给第二拨人才是。', ColFaint, 9, False);
end;
{ ------------------------------------------------------------------ form }

procedure TParkingForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TParkingForm.Boot;
begin
  if FScene <> nil then Exit;
  { every run leaves <exe>_run.log behind, so a sweep can be read back later -
    the source printed nothing at all, which makes an automated click sweep
    impossible to audit }
  EvidenceBegin('371 parking deck, 120 spaces, five ways to sell them');
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TParkingScene.Create;
  EvidenceNote('scene created');
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TParkingForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TParkingForm.LayoutKpi;
var
  I, ColW: Integer;
  L: array [0 .. 3] of TLabel;
  V: array [0 .. 3] of TLabel;
begin
  L[0] := k1; L[1] := k2; L[2] := k3; L[3] := k4;
  V[0] := k1v; V[1] := k2v; V[2] := k3v; V[3] := k4v;
  ColW := (ClientWidth - 52) div 4;
  for I := 0 to 3 do
    begin
      L[I].Left := 26 + I * ColW;
      L[I].Width := ColW - 12;
      V[I].Left := 26 + I * ColW;
      V[I].Width := ColW - 12;
    end;
end;

procedure TParkingForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TParkingForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TParkingForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TParkingForm.UpdateKpi;
var
  M: TMethodInfo;
begin
  M := FScene.Method(FScene.BestMethod);
  k1.Caption := '五种卖法里最挣钱的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它一个月收多少';
  if M.Revenue / 10000 >= 1 then
    k2v.Caption := Format('%.1f 万元', [M.Revenue / 10000])
  else
    k2v.Caption := Format('%.0f 元', [M.Revenue]);
  k3.Caption := '它把多少辆车放进来';
  k3v.Caption := Format('%d 辆', [M.Served]);
  k4.Caption := '它一个月拒停多少辆';
  k4v.Caption := Format('%d 辆', [M.Rejected]);
  lblSub.Caption := Format('120 个车位 · 30 天 · 逐小时重放 · 整层月均占用 %.0f%%',
    [FScene.DeckUtil]);
end;

procedure TParkingForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TParkingForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TParkingForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TParkingForm.SaveWindow(const AFile: string): Boolean;
begin
  { GetDC/BitBlt return an all-black LCL window, so the shared raster helper
    grabs the widget set's own surface instead }
  Result := CaptureForm(Self, AFile);
end;

function TParkingForm.SavePreview(const AFile: string): Boolean;
begin
  { the source saves the whole window twice here, so the preview keeps that }
  Result := SaveWindow(AFile);
end;

procedure TParkingForm.btnExportClick(Sender: TObject);
var
  ACards: TStringList;
  I, R, C: Integer;
  M: TMethodInfo;
  Fn: string;
begin
  Fn := DemoOutFile('parking', '.csv');
  ACards := TStringList.Create;
  try
    ACards.Add('policy,name,note,revenue_month,served,rejected,util_pct');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        ACards.Add(Format('%s,%s,%s,%.0f,%d,%d,%.1f',
          [M.Key, M.Name, M.Note, M.Revenue, M.Served, M.Rejected, M.UtilPct]));
      end;
    ACards.Add('');
    ACards.Add('row,col,occupied_share,hot');
    for R := 0 to SpaceRows - 1 do
      for C := 0 to SpaceCols - 1 do
        ACards.Add(Format('%d,%d,%.3f,%d',
          [R + 1, C + 1, FScene.Util(R, C), Ord(FScene.IsHot(R, C))]));
    DemoWriteCsv(Fn, ACards);
    ShowMessage('已导出：' + Fn);
  finally
    ACards.Free;
  end;
end;

procedure TParkingForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '一层 120 个车位，12 列 x 10 行，重放 30 天、每天 24 小时。' + sLineBreak +
    '到店曲线是固定的：工作日早八点起爬、十点一个尖、午间略高、晚七点再一个尖；周末打六折。' + sLineBreak +
    sLineBreak +
    '五种卖法：' + sLineBreak +
    'R1 120 个位全签月租，260 元/月，散客只能捡漏。' + sLineBreak +
    'R2 一位不签，全部 6 元/时，平均停 2 小时。' + sLineBreak +
    'R3 110 个月租，18 点后同一批位再卖给散客。' + sLineBreak +
    'R4 70 个月租，占用过八成价格乘 1.5。' + sLineBreak +
    'R5 86 个月租，另留 34 个位可预约，锁位费 2 元不退。' + sLineBreak +
    sLineBreak +
    '每拒停一辆，少收 12 元；左图颜色是这个位一个月里被占用的小时占比，' + sLineBreak +
    '坡道侧与第一、二列周转最快，白框标出最狠的五个位。');
end;

end.
