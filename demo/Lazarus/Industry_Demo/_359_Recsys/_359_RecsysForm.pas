unit _359_RecsysForm;

{$mode objfpc}{$H+}

{

  Window for demo 359 - a recommendation ranker.

  The left card is the log as it really is: twenty-four rows, one per user,
  thirty cells, one per exposure, dark where the user clicked.  Under it the
  click-through of each slot, and the 1/sqrt(slot) line the propensity route
  divides by.  You can see the first cells are dark and the last are empty -
  that is the bias every model in this demo has to survive.

  The right card is what each route would put in front of one user: five rows of
  ten chips, shaded by the truth relevance of the chip, so a wrong row is
  visibly full of pale chips.  Under them the nDCG@10 of each route over all
  twenty-four users.

      header
      KPI (best route / nDCG / coverage / money)
      +---------------------------+-------------------------+
      | 24 x 30 click grid        | five routes x ten chips |
      | CTR by slot               | nDCG bars               |
      +---------------------------+-------------------------+
      bottom: user picker, export, about

  Ported from S:\Industry_Demo\_359_Recsys\_359_RecsysForm.pas (VCL).  The
  widget set is LCL now, so:

  * `TEncoding.UTF8` does not exist in FPC; the csv goes through DemoWriteCsv,
    which writes the same utf-8 with a BOM.
  * the preview and the window image go through the shared SaveBitmapAs /
    CaptureForm helpers, so a .png is a real png.
  * the 0.50 split is a typed Double constant: an untyped real is a Single
    under FPC and `Round(PanelBody.ClientWidth * 0.50)` can land a pixel away
    from dcc32 - 0.50 happens to be exact, but the neighbour values in this
    suite were not, so the habit stays.
  * `Min(1, x)` is written `Min(Double(1), x)`: FPC cannot choose between the
    Integer and Double overloads.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _359_RecsysScene;

type
  TRecsysForm = class(TForm)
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
    CardPart: TPanel;
    LblPartTitle: TLabel;
    LblPartTag: TLabel;
    PaintPart: TPaintBox;
    CardHeat: TPanel;
    LblHeatTitle: TLabel;
    LblHeatTag: TLabel;
    PaintHeat: TPaintBox;
    PanelBottom: TPanel;
    LblPickCap: TLabel;
    ComboPick: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPartPaint(Sender: TObject);
    procedure PaintHeatPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TRecsysScene;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawLog(const C: TCanvas; const W, H: Integer);
    procedure DrawLists(const C: TCanvas; const W, H: Integer);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  RecsysForm359: TRecsysForm;

implementation

{$R *.lfm}

const
  { share of the body the log card takes; the source writes 0.50 inline }
  PartShare: Double = 0.50;

function C_(const RIn, GIn, BIn: Byte): TColor;
begin
  Result := TColor(RIn or (GIn shl 8) or (BIn shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CViolet: TColor;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(X, Y, S); C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1; const ADash: Boolean = False);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  if ADash then C.Pen.Style := psDash else C.Pen.Style := psSolid;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Style := psSolid;
  C.Pen.Width := 1;
end;

function RouteColor(const ARoute: Integer): TColor;
begin
  case ARoute of
    1: Result := CRed;
    2: Result := CAmber;
    3: Result := CGreen;
    4: Result := CViolet;
  else
    Result := CBlue;
  end;
end;

{ relevance 0..1 to a shade of green: pale = wrong, dark = right }
function RelShade(const ARel: Double; const ARoute: Integer): TColor;
var
  K: Double;
begin
  K := Max(Double(0), Min(Double(1), ARel));
  if ARoute = 1 then
    Result := C_(Round(238 - 150 * K), Round(236 - 120 * K), Round(228 - 150 * K))
  else
    Result := C_(Round(236 - 190 * K), Round(240 - 90 * K), Round(232 - 180 * K));
end;

procedure TRecsysForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('359 recommendation ranker, five routes over 24 users');

  CDesk := C_(232, 231, 226);
  CCard := C_(252, 251, 248);
  CRule := C_(210, 208, 201);
  CInk := C_(33, 32, 29);
  CMuted := C_(120, 118, 112);
  CRed := C_(172, 46, 40);
  CGreen := C_(24, 104, 66);
  CBlue := C_(36, 76, 132);
  CAmber := C_(182, 120, 22);
  CViolet := C_(122, 60, 124);

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardPart.Color := CCard;
  CardHeat.Color := CCard;

  Caption := '359 推荐排序 — 第一格是亮的，第二十格是空的';
  LblTitle.Caption := '第 一 格 是 亮 的，第 二 十 格 是 空 的';
  LblSub.Caption := '359 · 自建日志（24 人 x 30 次曝光，180 件内容）· 真值＝0.65 主题余弦＋0.35 档位';
  BtnClose.Caption := '关闭';

  LblPartTitle.Caption := '日 志 就 长 这 样';
  LblPartTag.Caption := '深格＝点了；下面是每一格的点击率，和 1/sqrt(k) 那条衰减';
  LblHeatTitle.Caption := '五 条 路 线 给 这 个 人 的 十 个 位 置';
  LblHeatTag.Caption := '绿色越深＝真值越相关；浅色的那几排就是排错的';

  LblPickCap.Caption := '看哪个用户';
  BtnExport.Caption := '导出五路';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('用户 01');
  ComboPick.Items.Add('用户 02');
  ComboPick.Items.Add('用户 03');
  ComboPick.Items.Add('用户 04');
  ComboPick.Items.Add('用户 05');
  ComboPick.Items.Add('用户 06');
  ComboPick.ItemIndex := 0;
  FSel := 0;

  FScene := TRecsysScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TRecsysForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TRecsysForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看左边：前五格几乎全亮，后十格几乎是空的——这就是日志的偏见');
end;

procedure TRecsysForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRecsysForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  if FReady then UpdateStatus('窗口变了，网格与十格换行重排');
  FReady := True;
end;

procedure TRecsysForm.Layout;
var
  W: Integer;
begin
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W := W div 4;
  Cell1.Width := W;
  Cell2.Width := W;
  Cell3.Width := W;
  Cell4.Width := W;
  Cell1.Left := 4;
  Cell2.Left := Cell1.Left + W + 4;
  Cell3.Left := Cell2.Left + W + 4;
  Cell4.Left := Cell3.Left + W + 4;
  CardPart.Width := Round(PanelBody.ClientWidth * PartShare);
  CardHeat.Width := PanelBody.ClientWidth - CardPart.Width;
  CardHeat.Left := CardPart.Width;
end;

procedure TRecsysForm.UpdateKpi;
var
  S: TRecsysScene;
  B: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;

  Cap1.Caption := '谁 排 得 最 好';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := S.RouteOf(B).Name;

  Cap2.Caption := 'nDCG@10（24 人）';
  Val2.Caption := FormatFloat('0.000', S.RouteOf(B).Ndcg);
  Det2.Caption := Format('热榜只有 %.3f，最差 %.3f', [S.RouteOf(1).Ndcg,
    S.RouteOf(S.WorstRoute).Ndcg]);

  Cap3.Caption := '一 屏 能 覆 盖';
  Val3.Caption := FormatFloat('0.0', S.RouteOf(B).Cover * 100) + '%';
  Det3.Caption := Format('180 件里露出 %d 件；热榜只有 %d 件',
    [Round(S.RouteOf(B).Cover * 180), Round(S.RouteOf(1).Cover * 180)]);

  Cap4.Caption := '一 年 的 流 失 差';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('%s 一年 %.0f 万，%s %.0f 万', [S.RouteOf(S.BestRoute).Key,
    S.RouteOf(S.BestRoute).Bill / 10000, S.RouteOf(S.WorstRoute).Key,
    S.RouteOf(S.WorstRoute).Bill / 10000]);
end;

procedure TRecsysForm.UpdateStatus(const ANote: string);
var
  S: TRecsysScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.3f  ', [S.RouteOf(I).Key, S.RouteOf(I).Ndcg]);
  LblStatus.Caption := Format('nDCG：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TRecsysForm.DrawLog(const C: TCanvas; const W, H: Integer);
var
  S: TRecsysScene;
  L, T, AW, GH, CellW, CellH, U, K, PX, PY, CY, CH2: Integer;
  V, MaxC, Ref: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 26;
  T := 42;
  AW := W - L - 18;
  GH := Round(H * 0.52);
  CellW := AW div 30;
  CellH := GH div 24;
  if CellW < 5 then CellW := 5;
  if CellH < 5 then CellH := 5;

  Say(C, L, T - 18, '日 志：24 人 x 30 次曝光（深色＝点击）', 9, CInk, True);
  for U := 0 to 23 do
    begin
      PY := T + U * CellH;
      for K := 1 to 30 do
        begin
          PX := L + (K - 1) * CellW;
          if S.ClickAt(U, K) then
            Box(C, PX + 1, PY + 1, PX + CellW - 1, PY + CellH - 1, C_(46, 52, 44))
          else
            Box(C, PX + 1, PY + 1, PX + CellW - 1, PY + CellH - 1, C_(233, 232, 226));
        end;
    end;
  Say(C, 6, T + 6, 'U1', 8, CMuted);
  Say(C, 6, T + GH - 14, 'U24', 8, CMuted);

  { click-through of each slot, and the propensity the fifth route divides by }
  CY := T + GH + 42;
  CH2 := H - CY - 40;
  if CH2 < 70 then CH2 := 70;
  Box(C, L, CY, L + AW, CY + CH2, C_(250, 249, 246));
  MaxC := 0.05;
  for K := 1 to 30 do
    if S.CtrAt(K) > MaxC then MaxC := S.CtrAt(K);
  Seg(C, L, CY + CH2, L + AW, CY + CH2, CRule);
  for K := 1 to 30 do
    begin
      V := S.CtrAt(K);
      PX := L + Round((K - 0.5) / 30 * AW);
      PY := CY + CH2 - Round(V / MaxC * CH2);
      Box(C, PX - Round(AW / 60 * 0.7), PY, PX + Round(AW / 60 * 0.7), CY + CH2,
        C_(196, 198, 190));
      if K = 1 then C.MoveTo(PX, PY) else C.LineTo(PX, PY);
    end;
  for K := 1 to 30 do
    begin
      Ref := 1 / Sqrt(K) / Sqrt(1) / 3.2;
      PX := L + Round((K - 0.5) / 30 * AW);
      PY := CY + CH2 - Round(Min(Double(1), Ref / (MaxC / 0.32)) * CH2);
      if K = 1 then
        begin
          C.Pen.Color := CBlue;
          C.Pen.Width := 1;
          C.Pen.Style := psDash;
          C.MoveTo(PX, PY);
        end
      else C.LineTo(PX, PY);
    end;
  C.Pen.Style := psSolid;
  Say(C, L, CY - 16, '每一格的点击率（柱）与 1/sqrt(k) 衰减（蓝虚线）', 9, CInk, True);
  Say(C, L, CY + CH2 + 4, Format('第 1 格 %.0f%% → 第 20 格 %.0f%%：不是用户变了，是位置变了',
    [S.CtrAt(1) * 100, S.CtrAt(20) * 100]), 9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure TRecsysForm.DrawLists(const C: TCanvas; const W, H: Integer);
var
  S: TRecsysScene;
  Rt, K, L, T, RowH, ChipW, PX, PY, BarH, MaxB, Best: Integer;
  Item: Integer;
  V: Double;
  Col: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 46;
  T := 46;
  RowH := Round((H * 0.52) / 5);
  if RowH < 34 then RowH := 34;
  Best := S.BestRoute;

  Say(C, 8, T - 20, '用户 ' + FormatFloat('00', FSel + 1) + ' 的十个位置', 9, CInk, True);
  for Rt := 1 to 5 do
    begin
      Col := RouteColor(Rt);
      PY := T + (Rt - 1) * RowH;
      Say(C, 8, PY + RowH div 2 - 8, S.RouteOf(Rt).Key, 9, Col, Rt = Best);
      ChipW := (W - L - 62) div 10;
      for K := 0 to 9 do
        begin
          Item := S.TopOf(Rt, FSel, K + 1);
          PX := L + K * ChipW;
          V := S.TruthOf(FSel, Item);
          Box(C, PX + 1, PY + 3, PX + ChipW - 2, PY + RowH - 5, RelShade(V, Rt));
          Say(C, PX + 3, PY + 5, Format('%d', [Item]), 8, CInk);
          Say(C, PX + 3, PY + RowH - 20, Format('%.2f', [V]), 7, CMuted);
        end;
      Say(C, W - 56, PY + RowH div 2 - 8, Format('%.3f', [S.PerUserOf(Rt, FSel)]), 9,
        Col, True);
    end;

  { nDCG bars over all users }
  T := T + 5 * RowH + 24;
  BarH := (H - T - 40) div 5;
  if BarH < 18 then BarH := 18;
  MaxB := 1;
  for Rt := 1 to 5 do
    if Round(S.RouteOf(Rt).Ndcg * 1000) > MaxB then MaxB := Round(S.RouteOf(Rt).Ndcg * 1000);
  Say(C, 8, T - 18, 'nDCG@10（24 人平均）与一年的账', 9, CInk, True);
  for Rt := 1 to 5 do
    begin
      Col := RouteColor(Rt);
      PY := T + (Rt - 1) * BarH;
      Say(C, 8, PY + 1, S.RouteOf(Rt).Key, 9, Col, True);
      Box(C, 34, PY + 2, 34 + Round((W - 250) * S.RouteOf(Rt).Ndcg), PY + BarH - 8, Col);
      Say(C, W - 210, PY + 1, Format('%.3f  覆盖 %.0f%%  %.0f 万', [S.RouteOf(Rt).Ndcg,
        S.RouteOf(Rt).Cover * 100, S.RouteOf(Rt).Bill / 10000]), 9, CInk);
      if Rt = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(32, PY, W - 214, PY + BarH - 6);
          C.Pen.Width := 1;
        end;
    end;
  Say(C, 8, H - 16, '账：日活 120 万，nDCG 每低 0.05 一个月多流失 0.9%，一人一年 4.2 元',
    9, CMuted);
end;

{ ---------------------------------------------------------------- events }

procedure TRecsysForm.PaintPartPaint(Sender: TObject);
begin
  DrawLog(PaintPart.Canvas, PaintPart.ClientWidth, PaintPart.ClientHeight);
end;

procedure TRecsysForm.PaintHeatPaint(Sender: TObject);
begin
  DrawLists(PaintHeat.Canvas, PaintHeat.ClientWidth, PaintHeat.ClientHeight);
end;

procedure TRecsysForm.ComboPickChange(Sender: TObject);
begin
  if (ComboPick.ItemIndex >= 0) and (FScene <> nil) then
    begin
      FSel := ComboPick.ItemIndex;
      PaintHeat.Invalidate;
      UpdateStatus(Format('用户 %d：%s 排到 %.3f，%s 排到 %.3f', [FSel + 1,
        FScene.RouteOf(FScene.BestRoute).Key, FScene.PerUserOf(FScene.BestRoute, FSel),
        FScene.RouteOf(FScene.WorstRoute).Key, FScene.PerUserOf(FScene.WorstRoute, FSel)]));
    end;
end;

procedure TRecsysForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, K, Item: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('recsys', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,user,rank,item,truth');
    for I := 1 to 5 do
      for K := 0 to 9 do
        begin
          Item := FScene.TopOf(I, FSel, K + 1);
          L.Add(Format('%s,%d,%d,%d,%.3f', [FScene.RouteOf(I).Key, FSel + 1, K + 1,
            Item, FScene.TruthOf(FSel, Item)]));
        end;
    L.Add('');
    L.Add('route,name,ndcg,cover,per_user_ndcg');
    for I := 1 to 5 do
      L.Add(Format('%s,%s,%.4f,%.3f,%.4f', [FScene.RouteOf(I).Key, FScene.RouteOf(I).Name,
        FScene.RouteOf(I).Ndcg, FScene.RouteOf(I).Cover, FScene.PerUserOf(I, FSel)]));
    DemoWriteCsv(Fn, L);
    UpdateStatus('十个位置已写到 CSV');
  finally
    L.Free;
  end;
end;

procedure TRecsysForm.BtnAboutClick(Sender: TObject);
var
  S: TRecsysScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.3f  ', [S.RouteOf(I).Key, S.RouteOf(I).Ndcg]);
  ShowMessage('演示 359 ／ 推荐排序：人和内容都是本程序自己造的。24 个用户各有三个主题'
    + '偏好和一个档位偏好，180 件内容各有两条主题和一个档位，真值就是'
    + '0.65 乘主题余弦加 0.35 乘档位匹配。'
    + sLineBreak + sLineBreak
    + '日志是"第一格亮、第二十格空"的那种日志：每个人 30 次曝光，曝光位置按'
    + '1/sqrt(k) 打折，点击按真值给。所以日志里既有口味，也有位置。'
    + sLineBreak + sLineBreak
    + '五条路线的 nDCG@10：' + T
    + sLineBreak + sLineBreak
    + Format('R1 全站热榜 %.3f、只覆盖 %.0f%% 的内容：它根本没有"这个人"这个概念。',
      [S.RouteOf(1).Ndcg, S.RouteOf(1).Cover * 100])
    + Format('R2 共现计数 %.3f：两个被同一个人点过的东西就算像，可第一格的东西被点得多，'
      + '于是它学到的是位置。', [S.RouteOf(2).Ndcg])
    + Format('R5 同样的共现，但每次点击除以它所在位置的倾向，本意是去掉位置偏见：%.3f，'
      + '而 R2 是 %.3f。理论对、结果没赚：这份日志只有两百来个点击，'
      + '纠正带来的方差比它去掉的偏见还大。要让它赚钱，得先有几千个点击。',
      [S.RouteOf(5).Ndcg, S.RouteOf(2).Ndcg])
    + Format('R3 只看被点内容的内容标签，%.3f：它最不怕偏见，因为它压根不看"被点了多少次"。',
      [S.RouteOf(3).Ndcg])
    + Format('R4 八因子分解，%.3f，训练 %.1f 秒：它拟合的是"点没点"这个 0/1，'
      + '而"点没点"里有一半是位置，所以它把偏见也拟合进去了。',
      [S.RouteOf(4).Ndcg, S.RouteOf(4).Train])
    + sLineBreak + sLineBreak
    + Format('钱：日活 120 万，nDCG 每低 0.05 一个月多流失 0.9%% 的用户，一人一年 4.2 元。'
      + '%s 一年 %.0f 万，%s 一年 %.0f 万，换一条排序一年省 %.0f 万。',
      [S.RouteOf(S.BestRoute).Key, S.RouteOf(S.BestRoute).Bill / 10000,
      S.RouteOf(S.WorstRoute).Key, S.RouteOf(S.WorstRoute).Bill / 10000,
      S.GainPerYear / 10000])
    + sLineBreak + sLineBreak
    + '这个 demo 想说的不是"内容画像最好"。是：日志里的每一个点击都带着它出现的位置，'
    + '你不把这个位置除掉，模型就会把"第一格"当成"好内容"，'
    + '而且它看起来很努力——共现、分解、训练六秒，一样不少。');
end;

procedure TRecsysForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TRecsysForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintPart.ClientWidth);
    Bmp.Height := Max(420, PaintPart.ClientHeight);
    DrawLog(Bmp.Canvas, Bmp.Width, Bmp.Height);
    { the file must be a real png under its .png name, not a bmp }
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
end;

function TRecsysForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TRecsysForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TRecsysForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TRecsysForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  PaintPart.Update;
  PaintHeat.Update;
end;

end.
