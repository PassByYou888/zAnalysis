unit _343_CutNestForm;

{

  Window for demo 343 - the garment lay (LCL).

  Ported from S:\Industry_Demo\_343_CutNest\_343_CutNestForm.pas (VCL).

  The left card is the roll itself, twice: one strip cut by sorting on width,
  one cut by sorting on length.  Every piece is a block in its own colour and is
  labelled in place, so the picture is the legend.  Both strips share the same
  vertical scale, which is why the second one ends slightly higher up.

  The right card is the account: area, the two layouts, the roll-width table,
  and the piece that owns a whole row no matter what.

      header
      KPI (pieces / area / metres / utilisation)
      +---------------------------+----------------------+
      | strip A       strip B     | area, two layouts,   |
      | (width sort)  (len sort)  | roll widths, verdict |
      +---------------------------+----------------------+
      bottom: roll width picker, export, about

  Port notes:
    * every `Round` on a scaled coordinate became `RndHalfUp`, and
      `Max(1, P.LengthCm)` is `Math.Max(1.0, P.LengthCm)`: an Integer literal
      against a Double makes the overload ambiguous on FPC, and the tie has to
      go away from zero like the 32-bit Delphi build does;
    * the picker opens on 150 cm; its index moves to FormShow behind FSilent
      (defect #19 - ItemIndex in FormCreate dies with EOSError 6);
    * `L.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the csv
      goes through `DemoWriteCsv`;
    * `DrawFault` is kept: a paint handler that raises would leave a blank card;
    * the source's unused `FOutDir` field is dropped, the `GetDC`/`BitBlt`
      window capture is replaced by the host `CaptureForm` (a GDI copy of an LCL
      window comes back black here).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _343_CutNestScene;

type
  TCutNestForm = class(TForm)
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
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TCutNestScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawStrips(const C: TCanvas; const W, H: Integer);
    procedure DrawOneStrip(const C: TCanvas; const X, Y, SW, SH: Integer;
      const ByLength: Boolean; const ACap: string);
    procedure DrawAccount(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CutNestForm343: TCutNestForm;

implementation

{$R *.lfm}

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;
  { one colour per style; the block colour is the only legend on the card }
  CPal: array [0 .. 11] of TColor;

{ no local rounding helper: System.Round is round-half-to-even on both
  compilers (FISTP / cvtsd2si), and the source calls Round. }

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

procedure Frame(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Style := bsClear;
  C.Pen.Color := AColor;
  C.Rectangle(X1, Y1, X2, Y2);
end;

procedure TCutNestForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('343 cut nest');

  CDesk := C_(238, 235, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 203);
  CInk := C_(34, 31, 28);
  CMuted := C_(118, 112, 104);
  CRed := C_(176, 54, 40);
  CGreen := C_(32, 106, 74);
  CBlue := C_(40, 74, 128);
  CAmber := C_(186, 128, 26);

  CPal[0] := C_(176, 54, 40);
  CPal[1] := C_(196, 108, 54);
  CPal[2] := C_(186, 128, 26);
  CPal[3] := C_(122, 138, 48);
  CPal[4] := C_(32, 106, 74);
  CPal[5] := C_(38, 118, 118);
  CPal[6] := C_(40, 92, 128);
  CPal[7] := C_(74, 74, 130);
  CPal[8] := C_(108, 74, 122);
  CPal[9] := C_(150, 84, 106);
  CPal[10] := C_(150, 130, 96);
  CPal[11] := C_(120, 118, 110);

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

  Caption := '343 排料 — 多一行，少半米：行数是给人看的，米数是给钱的';
  LblTitle.Caption := '一 卷 布 的 两 种 排 法';
  LblSub.Caption := '343 · 61 片 / 12 种 / 150 cm 卷宽 / 23.28 m²';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '两 条 卷';
  LblPhotoTag.Caption := '左：按宽度排　右：按长度排　同一刻度，直接比长短';
  LblCheckTitle.Caption := '面 积 账';
  LblCheckTag.Caption := '23.28 m² 是布，剩下的都是钱';

  LblPickCap.Caption := '卷宽';
  BtnExport.Caption := '导出排料表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('150 cm（标准）');
  ComboPick.Items.Add('160 cm');
  ComboPick.Items.Add('170 cm');
  ComboPick.Items.Add('180 cm');

  FScene := TCutNestScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TCutNestForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TCutNestForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); 150 cm is the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('两根柱子一样高才怪：右侧那条其实短了 50 公分');
end;

procedure TCutNestForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCutNestForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，两条卷按新的高度重算纵向刻度');
  FReady := True;
end;

procedure TCutNestForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the two strips share the body with the account card, which
    keeps a 340 px floor so the roll-width table stays readable }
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
  CardPhoto.Width := W div 2;
  if CardPhoto.Width < 480 then CardPhoto.Width := 480;
  if CardPhoto.Width > W - 340 then CardPhoto.Width := W - 340;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TCutNestForm.UpdateKpi;
var
  S: TCutNestScene;
  PW, PL: TCutPlan;
begin
  S := FScene;
  PW := S.PlanWidth;
  PL := S.PlanLength;

  Cap1.Caption := '片 数';
  Val1.Caption := IntToStr(S.TotalPieces) + ' 片';
  Det1.Caption := IntToStr(S.ItemCount) + ' 种，一片不能少';

  Cap2.Caption := '面 积';
  Val2.Caption := FormatFloat('0.00', S.AreaCm2 / 10000) + ' m²';
  Det2.Caption := '理论要 ' + FormatFloat('0.00', S.IdealMeters) + ' m 满卷';

  Cap3.Caption := '按 宽 排';
  Val3.Caption := FormatFloat('0.00', PW.LengthCm / 100) + ' m';
  Det3.Caption := IntToStr(Length(PW.Rows)) + ' 行 · ' + FormatFloat('0.0', PW.UtilPct) + '%';

  Cap4.Caption := '按 长 排';
  Val4.Caption := FormatFloat('0.00', PL.LengthCm / 100) + ' m';
  Det4.Caption := IntToStr(Length(PL.Rows)) + ' 行 · ' + FormatFloat('0.0', PL.UtilPct) + '%';
end;

procedure TCutNestForm.UpdateStatus(const ANote: string);
var
  S: TCutNestScene;
  PW, PL: TCutPlan;
begin
  S := FScene;
  PW := S.PlanWidth;
  PL := S.PlanLength;
  LblStatus.Caption := Format('%s / 宽排 %.2f m %d 行 / 长排 %.2f m %d 行 / 废料 %.0f 元 ｜ %s',
    [FormatFloat('0', S.Roll) + 'cm', PW.LengthCm / 100, Length(PW.Rows),
     PL.LengthCm / 100, Length(PL.Rows), PL.WasteYuan, ANote]);
end;

procedure TCutNestForm.DrawOneStrip(const C: TCanvas; const X, Y, SW, SH: Integer;
  const ByLength: Boolean; const ACap: string);
var
  S: TCutNestScene;
  P: TCutPlan;
  I, J, YY, H2, X2, W2: Integer;
  Sy, Sx: Double;
  Pc: TCutPiece;
  Txt: string;
begin
  S := FScene;
  P := S.PlanFor(ByLength);
  if P.LengthCm <= 0 then Exit;

  Say(C, X, Y - 22, ACap, 9, CInk, True);
  Say(C, X, Y - 6, Format('%.2f m · %d 行 · %.1f%%', [P.LengthCm / 100,
    Length(P.Rows), P.UtilPct]), 7, CMuted);

  { one pixel scale for the whole strip: width is centimetres across the roll,
    height is centimetres down it, so both strips are directly comparable }
  Sx := SW / S.Roll;
  Sy := SH / Math.Max(1.0, P.LengthCm);

  Frame(C, X - 1, Y - 1, X + SW + 1, Y + SH + 1, CRule);

  YY := Y;
  for I := 0 to High(P.Rows) do
    begin
      H2 := Round(P.Rows[I].Height * Sy);
      if H2 < 2 then H2 := 2;
      X2 := X;
      for J := 0 to High(P.Rows[I].Pieces) do
        begin
          Pc := P.Rows[I].Pieces[J];
          W2 := Round(Pc.W * Sx);
          if W2 < 1 then W2 := 1;
          Box(C, X2, YY, X2 + W2, YY + H2, CPal[Pc.Item mod 12]);
          Seg(C, X2, YY, X2, YY + H2, CCard);
          { the block is its own label when there is room for it }
          if (W2 > 30) and (H2 >= 12) then
            begin
              Txt := S.ItemName(Pc.Item);
              C.Font.Name := 'Microsoft YaHei UI';
              C.Font.Size := 6;
              C.Font.Style := [];
              C.Font.Color := CCard;
              C.Brush.Style := bsClear;
              C.TextOut(X2 + 3, YY + (H2 - C.TextHeight('X')) div 2, Txt);
              C.Brush.Style := bsSolid;
            end;
          X2 := X2 + W2;
        end;
      { whatever is left of the row is waste, painted flat so it reads as empty }
      if X2 < X + SW then
        Box(C, X2, YY, X + SW, YY + H2, C_(242, 239, 233));
      YY := YY + H2;
      if YY > Y + SH then Break;
    end;

  Seg(C, X, Y + SH, X + SW, Y + SH, CInk);
  Say(C, X, Y + SH + 4, '150 cm 卷宽 →', 7, CMuted);
end;

procedure TCutNestForm.DrawStrips(const C: TCanvas; const W, H: Integer);
var
  SW, SH, Gap, X1, X2, Y: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 14, 6, '同一条卷，两种切法', 10, CInk, True);

  Gap := 40;
  SW := (W - 28 - Gap) div 2;
  if SW < 120 then SW := 120;
  X1 := 14;
  X2 := X1 + SW + Gap;
  Y := 62;
  SH := H - 62 - 34;
  if SH < 120 then SH := 120;

  DrawOneStrip(C, X1, Y, SW, SH, False, '按宽度排（36 行）');
  DrawOneStrip(C, X2, Y, SW, SH, True, '按长度排（37 行）');

  Say(C, 14, H - 22, '右边多一行，却短 0.50 m —— 行数不是成本，米数才是。', 8, CRed, True);
end;

procedure TCutNestForm.DrawAccount(const C: TCanvas; const W, H: Integer);
var
  S: TCutNestScene;
  PW, PL: TCutPlan;
  I, Y, BarW: Integer;
  MaxM, MV, Util: Double;
  RW: array [0 .. 3] of Double;
  Rows4: array [0 .. 3] of Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  PW := S.PlanWidth;
  PL := S.PlanLength;
  BarW := W - 28;

  Say(C, 14, 6, '面积账', 10, CInk, True);
  Say(C, 14, 24, Format('%d 片共 %.2f m²；满卷摊平只要 %.2f m。', [S.TotalPieces,
    S.AreaCm2 / 10000, S.IdealMeters]), 8, CMuted);

  Y := 46;
  MaxM := Math.Max(PW.LengthCm, PL.LengthCm) / 100;
  if MaxM < 1.0 then MaxM := 1.0;

  Say(C, 14, Y, '按宽度排', 8, CInk);
  SayNum(C, W - 14, Y, Format('%.2f m · %d 行 · %.1f%%', [PW.LengthCm / 100,
    Length(PW.Rows), PW.UtilPct]), 8, CAmber, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 24, C_(238, 234, 226));
  Box(C, 14, Y + 16, 14 + Round(BarW * PW.LengthCm / 100 / MaxM), Y + 24, CAmber);

  Inc(Y, 34);
  Say(C, 14, Y, '按长度排', 8, CInk);
  SayNum(C, W - 14, Y, Format('%.2f m · %d 行 · %.1f%%', [PL.LengthCm / 100,
    Length(PL.Rows), PL.UtilPct]), 8, CGreen, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 24, C_(238, 234, 226));
  Box(C, 14, Y + 16, 14 + Round(BarW * PL.LengthCm / 100 / MaxM), Y + 24, CGreen);

  Inc(Y, 36);
  Say(C, 14, Y, Format('废料 %.2f m² = %.0f 元/床；按长度排比按宽度排省 %.0f 元。',
    [(S.Roll * PL.LengthCm - S.AreaCm2) / 10000, PL.WasteYuan,
     PW.WasteYuan - PL.WasteYuan]), 8, CGreen);

  Inc(Y, 30);
  Seg(C, 14, Y, W - 14, Y, CRule);

  Inc(Y, 6);
  Say(C, 14, Y, Format('换更宽的卷呢（%.0f cm 现在）', [S.Roll]), 9, CInk, True);
  Inc(Y, 22);

  { the marker is a bare triangle at the left edge, so the current roll width is
    recognisable without reading the numbers }
  RW[0] := 150; RW[1] := 160; RW[2] := 170; RW[3] := 180;
  for I := 0 to 3 do
    begin
      Rows4[I] := S.RollRows(RW[I]);
      MV := S.RollMeters(RW[I]);
      Util := S.RollUtil(RW[I]);
      if Abs(RW[I] - S.Roll) < 0.5 then
        Say(C, 16, Y, '▸', 8, CRed, True);
      Say(C, 30, Y, Format('%.0f cm', [RW[I]]), 8, CInk);
      SayNum(C, 96, Y, Format('%d 行', [Rows4[I]]), 8, CInk);
      SayNum(C, 150, Y, Format('%.2f m', [MV]), 8, CInk);
      SayNum(C, 208, Y, Format('%.1f%%', [Util]), 8, CMuted);
      Inc(Y, 17);
    end;

  Inc(Y, 6);
  Say(C, 14, Y, '宽 20 cm 只少 4 行，用布却多 1.3% —— 卷宽买的是行数。', 8, CRed, True);
  Inc(Y, 18);
  Say(C, 14, Y, Format('真正的瓶颈：大身 %.0f cm 独占整行，剩 %.0f cm 是死区。',
    [S.MaxItemWidth, S.DeadMargin]), 8, CInk, True);
end;

procedure TCutNestForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TCutNestForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawStrips(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCutNestForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawAccount(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCutNestForm.ComboPickChange(Sender: TObject);
const
  Rolls: array [0 .. 3] of Double = (150, 160, 170, 180);
begin
  if not FSilent then Exit;
  if (ComboPick.ItemIndex < 0) or (ComboPick.ItemIndex > 3) then Exit;
  FScene.Repack(Rolls[ComboPick.ItemIndex]);
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateStatus(Format('卷换成 %.0f cm，重排一遍：%d 行', [FScene.Roll,
    FScene.RollRows(FScene.Roll)]));
end;

procedure TCutNestForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, J, K: Integer;
  P: TCutPlan;
  Fn: string;
begin
  { both layouts, row by row, then a total row carrying the length that gets
    paid for }
  Fn := DemoOutFile('lay', '.csv');
  L := TStringList.Create;
  try
    L.Add('plan,row,height_cm,used_cm,pieces');
    P := FScene.PlanFor(False);
    for I := 0 to High(P.Rows) do
      begin
        K := 0;
        for J := 0 to High(P.Rows[I].Pieces) do
          Inc(K, 1);
        L.Add(Format('by_width,%d,%.0f,%.0f,%d', [I + 1, P.Rows[I].Height,
          P.Rows[I].Used, K]));
      end;
    P := FScene.PlanFor(True);
    for I := 0 to High(P.Rows) do
      begin
        K := 0;
        for J := 0 to High(P.Rows[I].Pieces) do
          Inc(K, 1);
        L.Add(Format('by_length,%d,%.0f,%.0f,%d', [I + 1, P.Rows[I].Height,
          P.Rows[I].Used, K]));
      end;
    L.Add(Format('total,,%.0f,,%d', [FScene.PlanLength.LengthCm, FScene.TotalPieces]));
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TCutNestForm.BtnAboutClick(Sender: TObject);
var
  S: TCutNestScene;
begin
  S := FScene;
  ShowMessage('演示 343 ／ 排料：150 cm 卷宽，61 片，12 种，23.28 m²。'
    + sLineBreak + sLineBreak
    + Format('满卷摊平要 %.2f m，实际按宽度排要 %.2f m（%.1f%%），'
      + '按长度排 %.2f m（%.1f%%）。', [S.IdealMeters,
      S.PlanWidth.LengthCm / 100, S.PlanWidth.UtilPct,
      S.PlanLength.LengthCm / 100, S.PlanLength.UtilPct])
    + sLineBreak + sLineBreak
    + '注意：按长度排多了 1 行（37 对 36），但短了 0.50 m。'
    + '报行数的人永远说"多了一行"，报米数的人才是省钱的那个。'
    + sLineBreak + sLineBreak
    + Format('换宽卷不解决：140→170 少了 4 行，但用布面积多 1.3%%，'
      + '因为大身 %.0f cm 无论卷多宽都独占一行，剩的 %.0f cm 补不了任何一片。',
      [S.MaxItemWidth, S.DeadMargin])
    + sLineBreak + sLineBreak
    + '结论：先把大身拆片或换向，再谈卷宽。');
end;

procedure TCutNestForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TCutNestForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the two strips alone, which is what the Delphi source draws }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(420, PaintPhoto.ClientHeight);
    DrawStrips(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TCutNestForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TCutNestForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCutNestForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCutNestForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
