unit _372_RebarForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  372 - the window.  Layout in _372_RebarForm.lfm; this unit paints the two cards.

  Left: eight of the packed stock bars, drawn to scale - each coloured block is a
  piece that came off that bar, the dark tail is what went in the scrap bin.

  Right: the five packing rules, one bar each, the bar being how many 12 m stock
  bars the shop has to draw, with the money beside it.

  Ported from S:\Industry_Demo\_372_Rebar\_372_RebarForm.pas (VCL).  What the
  widget set forced:

  * `Padding` on the two side panels became `BorderSpacing` on the aligned paint
    boxes (12/12/6/12 and 6/12/12/12), which reproduces the dfm's 646x660 and
    678x660 client areas.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` became `CaptureForm`; the
    source sets SavePreview = SaveWindow, so preview and ui are the same picture.
  * `ForceDirectories` + `TStringList.SaveToFile(name, TEncoding.UTF8)` became
    DemoWriteCsv.
  * LayoutKpi is the source's own routine, kept verbatim: the four KPI blocks
    follow the window width on a `26 + n x ((ClientWidth-52) div 4)` grid.
  * the About box is the source's text except for the two rules it mislabels -
    see the note inside btnAboutClick.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _372_RebarScene;

type
  TRebarForm = class(TForm)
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
    FScene: TRebarScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure LayoutKpi;
    procedure UpdateKpi;
  public
    procedure Boot;
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

var
  RebarForm372: TRebarForm;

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
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);
  ColDia: array [0 .. 2] of TColor = ($0060A0F0, $0058C088, $00E0A848);

{ ------------------------------------------------------------------ helpers }

procedure TRebarForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TRebarForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TRebarForm.PaintCard(const AC: TCanvas; const AR: TRect;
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

procedure TRebarForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, S, RowH, BarTop, BarH, X0, X1, Xw, SegX, SegW, HeadW: Integer;
  P: TBarPattern;
  Col: TColor;
  Gap: Integer;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '八根原材的排法：一根 12 米怎么切，料头剩多少',
    '彩色段＝这一刀切下来的料（蓝 12 / 绿 16 / 琥珀 20），黑段＝料头');

  HeadW := 74;
  X0 := 22 + HeadW;
  X1 := W - 118;
  Xw := X1 - X0;
  RowH := (H - 150) div Max(1, FScene.ShowCount);
  if RowH > 58 then RowH := 58;
  BarH := RowH - 26;
  if BarH > 26 then BarH := 26;

  for I := 0 to FScene.ShowCount - 1 do
    begin
      P := FScene.Pattern(I);
      BarTop := 92 + I * RowH;

      TextAt(AC, 22, BarTop + BarH div 2 - 8, Format('原材 %d', [I + 1]), ColDim, 9, False);

      AC.Pen.Color := ColEdge;
      AC.Brush.Color := $00110E0A;
      AC.Rectangle(X0, BarTop, X1, BarTop + BarH);

      SegX := X0;
      for S := 0 to P.Count - 1 do
        begin
          if S > 11 then Break;
          SegW := Round(P.Segs[S].Len / StockLen * Xw);
          if SegW < 2 then SegW := 2;
          case P.Segs[S].Dia of
            12: Col := ColDia[0];
            16: Col := ColDia[1];
          else
            Col := ColDia[2];
          end;
          AC.Brush.Color := Col;
          AC.Pen.Color := ColCard;
          AC.Rectangle(SegX + 1, BarTop + 1, SegX + SegW - 2, BarTop + BarH - 1);
          SegX := SegX + SegW;
        end;

      Gap := StockLen - P.Used;
      RightAt(AC, W - 18, BarTop + BarH div 2 - 8, Format('料头 %d dm', [Gap]),
        ColFaint, 8, False);
    end;

  TextAt(AC, 22, H - 46,
    Format('料单总长 %d 分米（%.1f 米），拼进 %d 根原材；每根平均只用掉 %.0f%%。',
      [FScene.DemandDm, FScene.DemandDm / 10,
       FScene.Method(FScene.BestMethod).Bars,
       100 - FScene.Method(FScene.BestMethod).WastePct]), ColDim, 10, False);
  if H >= 520 then
    TextAt(AC, 22, H - 24, '图上只画前八根。切得越满，暗色的料头越短——这就是省下来的钱。', ColFaint, 9, False);
end;

{ ----------------------------------------------------------------- right }

procedure TRebarForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, BarX, BarMax, BarLen, Pitch: Integer;
  M: TMethodInfo;
  Col: TColor;
  MaxBars: Integer;
  Share: Double;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五种排法：同一张料单、同一批原材',
    '条长＝要拿多少根原材；右边的钱含切断费与料头折价');

  MaxBars := 1;
  for I := 1 to 5 do
    if FScene.Method(I).Bars > MaxBars then MaxBars := FScene.Method(I).Bars;

  BarX := 210;
  BarMax := W - 20 - 128 - BarX;
  if BarMax < 60 then BarMax := 60;

  Pitch := (H - 240) div 5;
  if Pitch > 66 then Pitch := 66;
  if Pitch < 48 then Pitch := 48;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 96 + (I - 1) * Pitch;
      Col := ColRoute[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);

      Share := M.Bars / Max(1, MaxBars);
      BarLen := Round(Share * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + 4, BarX + Max(3, BarLen), Y + 14);

      RightAt(AC, W - 20, Y, Format('%d 根原材', [M.Bars]), Col, 10,
        I = FScene.BestMethod);
      TextAt(AC, 46, Y + 20, Format('%s · 料头 %.1f%% · 切 %d 刀',
        [M.Note, M.WastePct, M.Cuts]), ColDim, 8, False);
      RightAt(AC, W - 20, Y + 20, Format('%.0f 元', [M.Cost]), ColFaint, 8, False);
    end;

  Y := 96 + 5 * Pitch + 2;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  TextAt(AC, 18, Y + 10, Format('最省的是 %s %s：%d 根原材，%.0f 元。',
    [M.Key, M.Name, M.Bars, M.Cost]), ColInk, 11, True);
  { The source's closing line claims that splitting by diameter "costs two more
    bars and saves tool changes".  Both halves are wrong in its own numbers: R5
    takes 107 bars against R4's 106 (one more, not two) and the cut column is
    200 on every route, because the model charges one cut per piece and nothing
    for swapping stock.  The sentence now says what the table says, and names
    the saving it is not pricing. }
  TextAt(AC, 18, Y + 36,
    Format('按单切要 %d 根、料头 %.0f%%，一根一段要 %d 根。',
      [FScene.Method(1).Bars, FScene.Method(1).WastePct, FScene.Method(2).Bars]), ColDim, 9, False);
  TextAt(AC, 18, Y + 54,
    Format('按直径分批多拿 %d 根、账面还贵 %.0f 元，省的是换规格的麻烦，这笔账里没算。',
      [FScene.Method(5).Bars - M.Bars, FScene.Method(5).Cost - M.Cost]), ColDim, 9, False);
  TextAt(AC, 18, Y + 74, '省料不靠手快，靠把长的先排、把每段塞进最紧的那根缝。', ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ form }

procedure TRebarForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

{ The four KPI blocks follow the window: at the 1360 design width this puts them
  at 26 / 353 / 680 / 1007, and at 1180 the right-most value stays on screen. }
procedure TRebarForm.LayoutKpi;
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

procedure TRebarForm.Boot;
begin
  if FScene <> nil then Exit;
  { the source prints nothing while it runs; the shared run log is what lets an
    automated click sweep be read back afterwards }
  EvidenceBegin('372 rebar nesting, 200 cut lists, five packing rules');
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TRebarScene.Create;
  EvidenceNote('scene created');
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TRebarForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TRebarForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TRebarForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TRebarForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TRebarForm.UpdateKpi;
var
  M: TMethodInfo;
begin
  M := FScene.Method(FScene.BestMethod);
  k1.Caption := '五种排法里最省料的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它要拿多少根 12 米原材';
  k2v.Caption := Format('%d 根', [M.Bars]);
  k3.Caption := '它把多少料切进了料头';
  k3v.Caption := Format('%.1f %%', [M.WastePct]);
  k4.Caption := '原材加切断一共多少钱';
  k4v.Caption := Format('%.0f 元', [M.Cost]);
  lblSub.Caption := Format('200 条料单 · 总长 %.1f 米 · 原材 12 米 · 五种排法', [FScene.DemandDm / 10]);
end;

procedure TRebarForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TRebarForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TRebarForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TRebarForm.SaveWindow(const AFile: string): Boolean;
begin
  { GetDC/BitBlt grab an all-black LCL window, so the shared raster helper does
    the capture instead }
  Result := CaptureForm(Self, AFile);
end;

function TRebarForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TRebarForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, S: Integer;
  M: TMethodInfo;
  P: TBarPattern;
  Fn: string;
begin
  Fn := DemoOutFile('rebar', '.csv');
  L := TStringList.Create;
  try
    L.Add('method,name,note,bars,waste_dm,waste_pct,cuts,cost');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        L.Add(Format('%s,%s,%s,%d,%d,%.1f,%d,%.0f',
          [M.Key, M.Name, M.Note, M.Bars, M.WasteDm, M.WastePct, M.Cuts, M.Cost]));
      end;
    L.Add('');
    L.Add('bar,piece,length_dm,diameter_mm');
    for I := 0 to FScene.ShowCount - 1 do
      begin
        P := FScene.Pattern(I);
        for S := 0 to P.Count - 1 do
          if S <= 11 then
            L.Add(Format('%d,%d,%d,%d', [I + 1, S + 1, P.Segs[S].Len, P.Segs[S].Dia]));
      end;
    DemoWriteCsv(Fn, L);
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TRebarForm.btnAboutClick(Sender: TObject);
begin
  { The source's About text mislabels two of its own rules: R1 is a next fit
    ("keep cutting the bar in hand, never look back"), not a first fit, and R3
    is first fit in list order while R4 is the one that sorts long-first and
    also uses a first fit - the "best fit" (tightest gap) only happens inside
    the diameter groups of R5.  The rule names on the right-hand card are the
    source's own and are correct; only this paragraph is corrected here. }
  ShowMessage(
    '钢筋加工场：200 条下料单，每条的直径是 12 / 16 / 20 毫米，长度 1.2 到 11.6 米。' + sLineBreak +
    '原材统一 12 米一根，68 元；每切一刀 1.2 元；剩下的料头按 1.1 元/米算废料。' + sLineBreak +
    sLineBreak +
    '五种排法：' + sLineBreak +
    'R1 按单切：手里这根切到塞不下才换，已经封的料不回头（next fit）。' + sLineBreak +
    'R2 一根一段：每根原材只切一段，用来当"最费料"的参照。' + sLineBreak +
    'R3 第一适配：照料单顺序，塞进第一根还有缝的原材。' + sLineBreak +
    'R4 长料优先：按长度从长到短排，再第一根适配。' + sLineBreak +
    'R5 按直径分批：12/16/20 各排各的，组内塞最紧的缝（best fit）。' + sLineBreak +
    sLineBreak +
    '左图画的是最省那种排法的八根原材（在整批里等距抽样），彩色是切下来的料，黑的是料头。');
end;

end.
