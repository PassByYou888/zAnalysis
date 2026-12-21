unit _332_PartPickForm;

{

  Window for demo 332 - part selection from one sentence (LCL).

  Ported from S:\Industry_Demo\_332_PartPick\_332_PartPickForm.pas.

  No photograph here: this demo is a decision, so the left card is the ledger
  of twelve rows (three columns of truth per row: the four gates, the score,
  the money) and the right card is the shape of the same decision drawn twice -
  one hexagon for the best score, one for the roundest.  The two polygons are
  not the same part, and the card says why.

      header
      KPI strip (candidates / best score / roundest / downtime bill)
      +-----------------------------+----------------------------+
      | twelve-row ledger, gates     | two hexagons + axis table  |
      +-----------------------------+----------------------------+
      bottom: query picker, export, about

  Port notes:
    * nothing to load, so the window has no bitmap at all - both cards are pure
      canvas work, line for line from the Delphi source;
    * `Copy(Name, 1, 14)` becomes `UTF8Copy(...)`: FPC's `string` is a byte
      string, so a byte-truncated name would end on half a Chinese character
      and draw a broken glyph;
    * the preview is the LEFT card in this demo (the ledger), which is what the
      source asks for - the other demos preview the right card;
    * the picker index is set in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, LazUTF8,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _332_PartPickScene;

type
  TPartPickForm = class(TForm)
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
    CardPhoto: TPanel;
    LblPhotoTitle: TLabel;
    LblPhotoTag: TLabel;
    PaintPhoto: TPaintBox;
    CardCheck: TPanel;
    LblCheckTitle: TLabel;
    LblCheckTag: TLabel;
    PaintCheck: TPaintBox;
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
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPartPickScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FAlt: Boolean;
    FClosed: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawLedger(const C: TCanvas; const W, H: Integer);
    procedure DrawShape(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  PartPickForm332: TPartPickForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_332_PartPick';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;
  CPickBg, CBalBg, CFailBg: TColor;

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

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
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

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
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

procedure TPartPickForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('332 part pick');
  FOutDir := DemoExeDir;

  CDesk := C_(232, 234, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 213, 208);
  CInk := C_(32, 33, 31);
  CMuted := C_(116, 117, 112);
  CRed := C_(174, 56, 44);
  CGreen := C_(34, 104, 72);
  CBlue := C_(40, 74, 126);
  CAmber := C_(184, 130, 34);
  CPickBg := C_(233, 239, 249);
  CBalBg := C_(233, 244, 237);
  CFailBg := C_(248, 246, 244);

  FScene := TPartPickScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardPhoto.Color := CCard;
  CardCheck.Color := CCard;

  Caption := '332 选型台 — 一句话进来，两个零件出去';
  LblTitle.Caption := '选 型 台';
  LblSub.Caption := '332 · 3 号泵轴封 · 词表切句 → 六个槽位 → 十二条台账 → 综合分第一 与 六边形最圆';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '台 账 与 四 道 闸';
  LblPhotoTag.Caption := '每一行都是能报出的价格和交期；灰字 = 被哪一条闸挡在门外';
  LblCheckTitle.Caption := '两 个 形 状';
  LblCheckTag.Caption := '蓝 = 综合分第一，绿 = 六边形最圆；重合的部分才是"没有争议"';

  LblPickCap.Caption := '问法';
  BtnExport.Caption := '导出台账';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('今天就要 · 别太贵');
  ComboPick.Items.Add('明天要 · 不提价钱');
end;

procedure TPartPickForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPartPickForm.FormShow(Sender: TObject);
begin
  { The picker starts on the first phrasing, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 0;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('先按"今天就要、别太贵"跑一遍');
end;

procedure TPartPickForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TPartPickForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPartPickForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，台账列宽与雷达半径跟着重算');
  FReady := True;
end;

procedure TPartPickForm.Layout;
var
  W: Integer;
begin
  { The cells are not aligned in this window: the width is quartered and the
    left edges are walked, so the four stay in one row without an alLeft chain. }
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W := W div 4;
  Cell1.Width := W;
  Cell2.Width := W;
  Cell3.Width := W;
  Cell4.Width := W;
  Cell2.Left := Cell1.Left + W;
  Cell3.Left := Cell2.Left + W;
  Cell4.Left := Cell3.Left + W;

  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 57 div 100;
  if CardPhoto.Width < 520 then CardPhoto.Width := 520;
  if CardPhoto.Width > W - 340 then CardPhoto.Width := W - 340;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TPartPickForm.UpdateKpi;
var
  R: TPpResult;
  I, B: TPpItem;
begin
  if FAlt then R := FScene.Alt else R := FScene.Main;
  if (R.PickIdx < 0) or (R.BalanceIdx < 0) then Exit;
  I := R.Items[R.PickIdx];
  B := R.Items[R.BalanceIdx];

  Cap1.Caption := '候 选';
  Val1.Caption := IntToStr(R.PassCount) + '/' + IntToStr(Length(R.Items));
  Det1.Caption := '十二条台账里过四道闸的';

  Cap2.Caption := '综合分第一';
  Val2.Caption := FormatFloat('0.0', I.Score) + ' 分';
  Det2.Caption := I.Name + ' · ' + FormatFloat('0', I.Price) + ' 元';

  Cap3.Caption := '六边形最圆';
  Val3.Caption := FormatFloat('0.0', B.MinDim) + ' 最短边';
  Det3.Caption := B.Name + ' · ' + FormatFloat('0', B.Price) + ' 元';

  Cap4.Caption := '停机账';
  if R.Slots[4].Raw = '当天' then
    Val4.Caption := '0 元'
  else
    Val4.Caption := '6240 元';
  Det4.Caption := '260 元/时，多等一天账上多六千三';
end;

procedure TPartPickForm.UpdateStatus(const ANote: string);
var
  R: TPpResult;
begin
  if FAlt then R := FScene.Alt else R := FScene.Main;
  if (R.PickIdx < 0) or (R.BalanceIdx < 0) then
    begin
      LblStatus.Caption := '没有一条过闸 —— ' + ANote;
      Exit;
    end;
  LblStatus.Caption := Format('候选 %d/%d ／ 第一 %s %.1f 分 ／ 最圆 %s 最短边 %.0f ／ %d 个词 ｜ %s',
    [R.PassCount, Length(R.Items), R.Items[R.PickIdx].Name,
     R.Items[R.PickIdx].Score, R.Items[R.BalanceIdx].Name,
     R.Items[R.BalanceIdx].MinDim, Length(R.Tokens), ANote]);
end;

{ ------------------------------------------------------------------ ledger }

procedure TPartPickForm.DrawLedger(const C: TCanvas; const W, H: Integer);
var
  R: TPpResult;
  I, RowY, RowH, ColName, ColGate, ColBar, ColPrice, BarW, Fill: Integer;
  It: TPpItem;
  Acc: TColor;
  GateX: array [0 .. 3] of Integer;
  GateOn: Boolean;
  { not `Tag`: FPC refuses a local that shadows TComponent.Tag }
  Mark: string;
begin
  Box(C, 0, 0, W, H, CCard);
  if FAlt then R := FScene.Alt else R := FScene.Main;

  Say(C, 14, 6, '十二条台账，四道闸，一列分', 9, CInk, True);
  Say(C, 14, 24, '闸：内径 45 ／ 耐温 ≥120 ／ 交期 ≤1 天 ／ 单价 ≤100 元；'
    + '过了才进排序', 8, CMuted);

  ColName := 34;
  ColGate := Math.Max(ColName + 200, W * 42 div 100);
  ColBar := ColGate + 96;
  ColPrice := W - 132;
  RowH := 26;
  RowY := 48;

  Say(C, 12, RowY - 18, '序', 7, CMuted);
  Say(C, ColName, RowY - 18, '条目', 7, CMuted);
  Say(C, ColGate, RowY - 18, '尺', 7, CMuted);
  Say(C, ColGate + 26, RowY - 18, '温', 7, CMuted);
  Say(C, ColGate + 52, RowY - 18, '期', 7, CMuted);
  Say(C, ColGate + 78, RowY - 18, '价', 7, CMuted);
  Say(C, ColBar, RowY - 18, '综合分', 7, CMuted);
  Say(C, ColPrice, RowY - 18, '元 / 天', 7, CMuted);
  Seg(C, 12, RowY - 4, W - 12, RowY - 4, CRule);

  GateX[0] := ColGate;
  GateX[1] := ColGate + 26;
  GateX[2] := ColGate + 52;
  GateX[3] := ColGate + 78;

  for I := 0 to High(R.Items) do
    begin
      if RowY + RowH > H - 44 then Break;
      It := R.Items[I];
      if (I = R.PickIdx) then
        Box(C, 8, RowY - 3, W - 8, RowY + RowH - 6, CPickBg)
      else if (I = R.BalanceIdx) then
        Box(C, 8, RowY - 3, W - 8, RowY + RowH - 6, CBalBg)
      else if not It.HardPass then
        Box(C, 8, RowY - 3, W - 8, RowY + RowH - 6, CFailBg);

      if It.HardPass then Acc := CInk else Acc := CMuted;

      Mark := '';
      if I = R.PickIdx then Mark := '①';
      if I = R.BalanceIdx then Mark := Mark + '②';
      Say(C, 12, RowY, Format('%2d', [I + 1]), 8, Acc);
      Say(C, 26, RowY, Mark, 9, CBlue, True);

      { the name is cut to fourteen characters, not fourteen bytes }
      Say(C, ColName, RowY, UTF8Copy(It.Name, 1, 14), 8, Acc);
      if not It.HardPass then
        Say(C, ColName + 132, RowY, '✗ ' + It.Reject, 7, CRed);

      { four gates: a filled square means passed }
      GateOn := It.Dia = 45;
      Box(C, GateX[0], RowY + 4, GateX[0] + 8, RowY + 12,
        Pick(GateOn, CGreen, C_(214, 200, 196)));
      GateOn := It.Temp >= 120;
      Box(C, GateX[1], RowY + 4, GateX[1] + 8, RowY + 12,
        Pick(GateOn, CGreen, C_(214, 200, 196)));
      GateOn := It.LeadDays <= 1;
      Box(C, GateX[2], RowY + 4, GateX[2] + 8, RowY + 12,
        Pick(GateOn, CGreen, C_(214, 200, 196)));
      GateOn := It.Price <= 100;
      Box(C, GateX[3], RowY + 4, GateX[3] + 8, RowY + 12,
        Pick(GateOn, CGreen, C_(214, 200, 196)));

      BarW := Math.Max(60, ColPrice - ColBar - 12);
      Fill := Round(BarW * Math.Max(0, Math.Min(100, It.Score)) / 100);
      Box(C, ColBar, RowY + 4, ColBar + BarW, RowY + 13, C_(238, 238, 233));
      if It.HardPass then
        Box(C, ColBar, RowY + 4, ColBar + Fill, RowY + 13,
          Pick(I = R.PickIdx, CBlue, Pick(I = R.BalanceIdx, CGreen, C_(122, 140, 168))))
      else
        Box(C, ColBar, RowY + 4, ColBar + Fill, RowY + 13, C_(206, 200, 194));
      SayNum(C, ColBar + 46, RowY + 22, FormatFloat('0.0', It.Score), 7, Acc);

      SayNum(C, ColPrice + 44, RowY, FormatFloat('0', It.Price), 8, Acc);
      Say(C, ColPrice + 52, RowY, '／', 7, CMuted);
      if It.LeadDays = 0 then
        Say(C, ColPrice + 62, RowY, '当天', 7, Pick(It.HardPass, CGreen, CMuted))
      else
        Say(C, ColPrice + 62, RowY, IntToStr(It.LeadDays) + ' 天', 7, Acc);

      Inc(RowY, RowH);
    end;

  Seg(C, 12, H - 40, W - 12, H - 40, CRule);
  Say(C, 14, H - 34, '分 = 0.45 语义（相对余弦）+ 0.30 约束余量 + 0.15 现货 + 0.10 供应商；'
    + '没过闸者 ×0.55', 7, CMuted);
  Say(C, 14, H - 20, '相对余弦：以最像的那条为 100，不以 1.0 为 100 —— 四个字的条目永远到不了 1.0',
    7, CAmber);
end;

{ ------------------------------------------------------------------- shape }

function AxisAngle(const AIdx: Integer): Double;
begin
  Result := -Pi / 2 + AIdx * Pi / 3;
end;

procedure HexRing(const C: TCanvas; const CX, CY, R: Double; const AColor: TColor;
  const ADotted: Boolean);
var
  Pts: array [0 .. 5] of TPoint;
  I: Integer;
  Old: TPenStyle;
begin
  for I := 0 to 5 do
    begin
      Pts[I].X := Round(CX + R * Cos(AxisAngle(I)));
      Pts[I].Y := Round(CY + R * Sin(AxisAngle(I)));
    end;
  Old := C.Pen.Style;
  if ADotted then C.Pen.Style := psDot;
  C.Pen.Color := AColor;
  C.Pen.Width := 1;
  C.Brush.Style := bsClear;
  C.Polyline([Pts[0], Pts[1], Pts[2], Pts[3], Pts[4], Pts[5], Pts[0]]);
  C.Pen.Style := Old;
  C.Pen.Width := 1;
end;

procedure HexShape(const C: TCanvas; const CX, CY, R: Double;
  const Dims: array of Double; const ALine, AFill: TColor);
var
  Pts: array [0 .. 5] of TPoint;
  I: Integer;
begin
  for I := 0 to 5 do
    begin
      Pts[I].X := Round(CX + R * Math.Max(0, Math.Min(100, Dims[I])) / 100 * Cos(AxisAngle(I)));
      Pts[I].Y := Round(CY + R * Math.Max(0, Math.Min(100, Dims[I])) / 100 * Sin(AxisAngle(I)));
    end;
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := ALine;
  C.Pen.Width := 2;
  C.Polygon([Pts[0], Pts[1], Pts[2], Pts[3], Pts[4], Pts[5]]);
  C.Pen.Width := 1;
  C.Brush.Style := bsClear;
  for I := 0 to 5 do
    begin
      C.Brush.Color := ALine;
      C.Brush.Style := bsSolid;
      C.Ellipse(Pts[I].X - 3, Pts[I].Y - 3, Pts[I].X + 4, Pts[I].Y + 4);
      C.Brush.Style := bsClear;
    end;
end;

procedure TPartPickForm.DrawShape(const C: TCanvas; const W, H: Integer);
var
  R: TPpResult;
  It, Bt: TPpItem;
  I, CX, CY, Rad, TableY, RowY, ColL, ColR: Integer;
  DimsPick, DimsBal: array [0 .. 5] of Double;
  Lab: string;
  Px, Py, Ex, Ey: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  if FAlt then R := FScene.Alt else R := FScene.Main;

  Say(C, 14, 6, '同一批候选，两种画法', 9, CInk, True);
  Say(C, 14, 24, '六个轴都是 0–100；虚线六边形是 70 分及格线，短于它就叫有洞', 8, CMuted);

  if (R.PickIdx < 0) or (R.BalanceIdx < 0) then
    begin
      Say(C, 14, 60, '没有一条过闸，画不出形状', 11, CRed, True);
      Exit;
    end;

  It := R.Items[R.PickIdx];
  Bt := R.Items[R.BalanceIdx];
  for I := 0 to 5 do
    begin
      DimsPick[I] := It.Dims[I];
      DimsBal[I] := Bt.Dims[I];
    end;

  TableY := H - 172;
  { the radar lives between the legend and the axis table, so its radius comes
    from that band - a fixed radius slides the bottom labels into the table }
  Rad := ((TableY - 40) - 54) div 2 - 10;
  if Rad > (W - 190) div 2 then Rad := (W - 190) div 2;
  if Rad < 40 then Rad := 40;
  CX := W div 2;
  CY := (54 + (TableY - 40)) div 2;

  { grid: 25 / 50 / 75 / 100 }
  for I := 1 to 4 do
    HexRing(C, CX, CY, Rad * I / 4, C_(226, 226, 220), False);
  HexRing(C, CX, CY, Rad * 70 / 100, CAmber, True);

  for I := 0 to 5 do
    begin
      Px := Round(CX + Rad * Cos(AxisAngle(I)));
      Py := Round(CY + Rad * Sin(AxisAngle(I)));
      Seg(C, CX, CY, Px, Py, C_(233, 233, 227), 1);
      Lab := FScene.AxisName(I);
      Ex := Round(CX + (Rad + 26) * Cos(AxisAngle(I)));
      Ey := Round(CY + (Rad + 12) * Sin(AxisAngle(I)));
      Say(C, Ex - C.TextWidth(Lab) div 2, Ey - 8, Lab, 8, CMuted);
    end;

  HexShape(C, CX, CY, Rad, DimsBal, CGreen, C_(226, 241, 232));
  HexShape(C, CX, CY, Rad, DimsPick, CBlue, C_(228, 236, 248));

  { legend }
  Say(C, 14, 48, '● 综合分第一', 8, CBlue, True);
  Say(C, 116, 48, '● 六边形最圆', 8, CGreen, True);

  { axis table: where the two disagree, and by how much }
  Seg(C, 14, TableY - 10, W - 14, TableY - 10, CRule);
  ColL := 14;
  ColR := W div 2 + 10;
  Say(C, ColL, TableY, '轴', 7, CMuted);
  SayNum(C, ColR + 40, TableY, '① ' + FormatFloat('0', It.MinDim), 7, CBlue);
  SayNum(C, ColR + 110, TableY, '② ' + FormatFloat('0', Bt.MinDim), 7, CGreen);
  SayNum(C, W - 14, TableY, '差', 7, CMuted);
  RowY := TableY + 16;
  for I := 0 to 5 do
    begin
      Say(C, ColL, RowY, FScene.AxisName(I), 8, CInk);
      SayNum(C, ColR + 40, RowY, FormatFloat('0', It.Dims[I]), 8,
        Pick(It.Dims[I] < 70, CRed, CBlue));
      SayNum(C, ColR + 110, RowY, FormatFloat('0', Bt.Dims[I]), 8,
        Pick(Bt.Dims[I] < 70, CRed, CGreen));
      SayNum(C, W - 14, RowY, FormatFloat('+0;-0;0', Bt.Dims[I] - It.Dims[I]), 8, CMuted);
      Inc(RowY, 16);
    end;

  Say(C, ColL, RowY + 2, '① ' + It.Verdict + '；② ' + Bt.Verdict, 8, CInk, True);
  Say(C, ColL, RowY + 18, Format('98 分的语义救不了一条 37 分的耐温边 —— ② 赢在最短边 %.0f，① 赢在单价 %.0f 元和交期。',
    [Bt.MinDim, It.Price]), 8, CAmber);
end;

procedure TPartPickForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPartPickForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawLedger(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPartPickForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawShape(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TPartPickForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FAlt := ComboPick.ItemIndex = 1;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  if FAlt then
    UpdateStatus('去掉"别太贵"，两个贵的回到候选里，但价格这一维仍然算分')
  else
    UpdateStatus('把"别太贵"加回去，价格闸重新关上');
end;

procedure TPartPickForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R: TPpResult;
  I: Integer;
  It: TPpItem;
  FileName: string;
begin
  if FAlt then R := FScene.Alt else R := FScene.Main;
  FileName := DemoOutFile('part_pick', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('rank,name,hard_pass,reject,dia,temp,lead_days,price,rating,stock,'
      + 'sem,score,min_dim,area_pct,verdict');
    for I := 0 to High(R.Items) do
      begin
        It := R.Items[I];
        Lines.Add(Format('%d,%s,%d,%s,%d,%d,%d,%.2f,%.2f,%d,%.1f,%.2f,%.1f,%.1f,%s',
          [I + 1, StringReplace(It.Name, ',', ' ', [rfReplaceAll]),
           Ord(It.HardPass), StringReplace(It.Reject, ',', ' ', [rfReplaceAll]),
           It.Dia, It.Temp, It.LeadDays, It.Price, It.Rating, It.Stock, It.Sem,
           It.Score, It.MinDim, It.AreaPct, It.Verdict]));
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPartPickForm.BtnAboutClick(Sender: TObject);
var
  R: TPpResult;
begin
  if FAlt then R := FScene.Alt else R := FScene.Main;
  ShowMessage('演示 332 ／ 轴封选型：一句话 → 六个槽位 → 十二条台账 → 两个答案'
    + sLineBreak + sLineBreak
    + '为什么两个答案不一样：综合分是加权平均，它允许一条边很短的零件靠另外五条'
    + '拉回来；六边形看的是最短边。买备件的人真正怕的不是"不够好"，是"某一条'
    + '不够"，所以两个数都要报。'
    + sLineBreak + sLineBreak
    + '为什么"45"必须是一个独立词：如果它跟着"轴径"粘成"轴径45"，槽位就取不出'
    + '数值，只能整串去匹配；那种实现遇到"轴径 45"有空格就会失效。'
    + sLineBreak + sLineBreak
    + '为什么用相对余弦：四个字的条目和一句话的余弦永远到不了 1.0，把 1.0 当满分'
    + '会让所有分数挤在 40 分以下，看谁都像不合格。以最像的一条为 100，'
    + '分差才是可比的分差。'
    + sLineBreak + sLineBreak
    + Format('当前：%d 条过闸，① %s %.1f 分，② %s 最短边 %.0f。',
      [R.PassCount, R.Items[R.PickIdx].Name, R.Items[R.PickIdx].Score,
       R.Items[R.BalanceIdx].Name, R.Items[R.BalanceIdx].MinDim]));
end;

procedure TPartPickForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TPartPickForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the LEFT card in this demo - the ledger of twelve rows is the
    thing worth keeping, and that is what the Delphi source captures. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(460, PaintPhoto.ClientHeight);
    DrawLedger(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPartPickForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPartPickForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPartPickForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPartPickForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
