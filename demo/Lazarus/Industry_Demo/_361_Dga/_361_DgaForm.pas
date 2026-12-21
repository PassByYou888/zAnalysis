unit _361_DgaForm;

{$mode objfpc}{$H+}

{

  Window for demo 361 - what the oil says about a transformer.

  The left card is the whole test set as a parallel-coordinates plot: five axes,
  one per gas, every one of the 420 test samples a thin line, and the seven
  class fingerprints drawn thick on top.  A route that only looks at ratios is
  reading the shape of these lines; a route that learns is reading the level.

  The right card is what the chosen route did to the 420 samples: a seven by
  seven confusion grid, then the five routes ranked by accuracy and by money
  side by side, because those two rankings do not have to agree.

      header
      KPI (most accurate / cheapest / missed arcs / money)
      +---------------------------+-------------------------+
      | 420 lines + 7 fingerprints| confusion grid          |
      |                           | five routes, two ranks  |
      +---------------------------+-------------------------+
      bottom: route picker, export, about

  Ported from S:\Industry_Demo\_361_Dga\_361_DgaForm.pas (VCL).  The widget set
  is LCL now, so:

  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` do not exist in FPC;
    the csv goes through DemoWriteCsv, which writes the same utf-8 with a BOM.
  * `TPngImage` / `TJPEGImage` / `BitBlt` are gone: the preview and the window
    image go through the shared SaveBitmapAs / CaptureForm helpers.
  * the 0.60 split of the body is a typed Double constant - an untyped real is a
    Single under FPC and `Round(ClientWidth * 0.60)` can land a pixel away.
  * `IfThen(cond, colourA, colourB)` is written as an if: FPC's IfThen overloads
    want a string, an Int64 or a Double, and a TColor fits none of them cleanly.

  Everything else - the five axes at AW*i/4, the decade grid at 1x/10x/100x/
  1000x, the light 420-line cloud, the thick seven fingerprints, the red
  worst-sample line with its five dots, the coloured confusion cells with their
  integer shade arithmetic, the green box on the cheapest route and the star on
  the most accurate one - is the source layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _361_DgaScene;

type
  TDgaForm = class(TForm)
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
    CardFinger: TPanel;
    LblFingerTitle: TLabel;
    LblFingerTag: TLabel;
    PaintFinger: TPaintBox;
    CardConf: TPanel;
    LblConfTitle: TLabel;
    LblConfTag: TLabel;
    PaintConf: TPaintBox;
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
    procedure PaintFingerPaint(Sender: TObject);
    procedure PaintConfPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TDgaScene;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawFinger(const C: TCanvas; const W, H: Integer);
    procedure DrawConf(const C: TCanvas; const W, H: Integer);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  DgaForm361: TDgaForm;

implementation

{$R *.lfm}

const
  { share of the body the fingerprint card takes; the source writes 0.60 }
  PartShare: Double = 0.60;
  GasName: array [0 .. 4] of string = ('H2', 'CH4', 'C2H2', 'C2H4', 'C2H6');

function C_(const RIn, GIn, BIn: Byte): TColor;
begin
  Result := TColor(RIn or (GIn shl 8) or (BIn shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CViolet,
  CTeal, CPaper: TColor;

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

function Tw(const C: TCanvas; const S: string): Integer;
begin
  Result := C.TextWidth(S);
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

function ClsColor(const ACls: Integer): TColor;
begin
  case ACls of
    0: Result := CGreen;
    1: Result := CBlue;
    2: Result := CAmber;
    3: Result := CRed;
    4: Result := CTeal;
    5: Result := CViolet;
  else
    Result := CInk;
  end;
end;

function ClsShort(const ACls: Integer): string;
begin
  case ACls of
    0: Result := '正常';
    1: Result := '局放';
    2: Result := '低能放电';
    3: Result := '高能放电';
    4: Result := '低温过热';
    5: Result := '中温过热';
  else
    Result := '高温过热';
  end;
end;

{ ---------------------------------------------------------------- lifecycle }

procedure TDgaForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('361 dissolved gas analysis, five routes over 420 test samples');

  CDesk := C_(231, 231, 227);
  CCard := C_(252, 251, 248);
  CPaper := C_(245, 244, 239);
  CRule := C_(208, 207, 200);
  CInk := C_(32, 32, 30);
  CMuted := C_(122, 120, 114);
  CRed := C_(170, 48, 40);
  CGreen := C_(22, 102, 64);
  CBlue := C_(34, 74, 130);
  CAmber := C_(180, 120, 22);
  CViolet := C_(120, 58, 122);
  CTeal := C_(20, 106, 110);

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardFinger.Color := CCard;
  CardConf.Color := CCard;

  Caption := '361 油中气体诊断 — 七类故障，五种说法';
  LblTitle.Caption := '五 种 读 法， 七 种 毛 病';
  LblSub.Caption := '361 · 自建 1400 个油样（每类 200，两成叠了第二种故障，对数噪声 0.26）· 训练 980 / 考试 420';
  BtnClose.Caption := '关闭';

  LblFingerTitle.Caption := '五 根 轴， 一 个 指 纹';
  LblFingerTag.Caption := '灰线＝420 个考试样本，粗线＝七类的平均指纹，红＝当前路线错得最贵的那一个';

  LblConfTitle.Caption := '这 条 路 线 判 成 了 什 么';
  LblConfTag.Caption := '行＝真值，列＝判断；绿＝判对，红＝判错，格里的数字是样本数';

  LblPickCap.Caption := '看哪条路线';
  BtnExport.Caption := '导出五条';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('R1 IEC 三比值');
  ComboPick.Items.Add('R2 Rogers 四比值');
  ComboPick.Items.Add('R3 Duval 三角');
  ComboPick.Items.Add('R4 类中心最近');
  ComboPick.Items.Add('R5 softmax 回归');
  ComboPick.ItemIndex := 4;
  FSel := 5;

  FScene := TDgaScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TDgaForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TDgaForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看那七条粗线的形状：比值表只读轴与轴之间的斜率，学习法还读高度');
end;

procedure TDgaForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TDgaForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintFinger.Invalidate;
  PaintConf.Invalidate;
  if FReady then UpdateStatus('窗口变了，五根轴与混淆格按新比例重排');
  FReady := True;
end;

procedure TDgaForm.Layout;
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
  CardFinger.Width := Round(PanelBody.ClientWidth * PartShare);
  CardConf.Width := PanelBody.ClientWidth - CardFinger.Width;
  CardConf.Left := CardFinger.Width;
end;

procedure TDgaForm.UpdateKpi;
var
  S: TDgaScene;
  B, M: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestF1;
  M := S.BestMoney;

  Cap1.Caption := '最 准 的 那 条';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := Format('F1 %.3f ／ %s', [S.RouteOf(B).F1, S.RouteOf(B).Name]);

  Cap2.Caption := '最 便 宜 的 那 条';
  Val2.Caption := S.RouteOf(M).Key;
  Det2.Caption := Format('%.0f 万/年 ／ 一年一万二千次油样', [S.RouteOf(M).Bill / 10000]);

  Cap3.Caption := '选 中 这 条 漏 掉 的 电 弧';
  Val3.Caption := Format('%d / 60', [S.MissD2Of(FSel)]);
  Det3.Caption := '一次漏判 = 65 万，一台变压器可能没了';

  Cap4.Caption := '一 年 差 多 少';
  Val4.Caption := Format('%.0f 万', [S.GainPerYear / 10000]);
  Det4.Caption := Format('最贵 %s 对最便宜 %s', [S.RouteOf(S.WorstMoney).Key,
    S.RouteOf(S.BestMoney).Key]);
end;

procedure TDgaForm.UpdateStatus(const ANote: string);
var
  S: TDgaScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.3f  ', [S.RouteOf(I).Key, S.RouteOf(I).F1]);
  LblStatus.Caption := Format('F1：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TDgaForm.DrawFinger(const C: TCanvas; const W, H: Integer);
var
  S: TDgaScene;
  L, T, AW, AH, GX, GY, I, K, CIdx, X, Y, X2, Y2: Integer;
  Lo, Hi, V: Double;
  Sample, Pred: Integer;

  function YOf(const AV: Double): Integer;
  begin
    Result := T + AH - Round((AV - Lo) / (Hi - Lo) * AH);
  end;

  function ClampY(const AY: Integer): Integer;
  begin
    Result := AY;
    if Result < T then Result := T;
    if Result > T + AH then Result := T + AH;
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 56;
  T := 46;
  AW := W - L - 152;
  AH := H - T - 88;
  if AW < 240 then AW := 240;
  if AH < 180 then AH := 180;
  Lo := -0.6;
  Hi := 3.2;

  Box(C, L - 8, T, L + AW + 8, T + AH, CPaper);

  { decade grid, so the height of a fingerprint is readable }
  for I := 0 to 3 do
    begin
      V := I * 1.0;
      GY := YOf(V);
      Seg(C, L - 8, GY, L + AW + 8, GY, C_(232, 230, 223));
      Say(C, 12, GY - 7, Format('%d', [Round(Power(10, V))]), 8, CMuted);
    end;
  Say(C, 12, T - 20, 'uL/L', 8, CMuted);

  { the 420 test samples: thin, light, all of them }
  C.Pen.Color := C_(228, 226, 219);
  C.Pen.Width := 1;
  for K := 0 to S.TestCount - 1 do
    begin
      CIdx := S.TestIdx(K);
      for I := 0 to 3 do
        begin
          X := L + Round(AW * I / 4);
          Y := ClampY(YOf(S.LogOf(CIdx, I)));
          X2 := L + Round(AW * (I + 1) / 4);
          Y2 := ClampY(YOf(S.LogOf(CIdx, I + 1)));
          C.MoveTo(X, Y);
          C.LineTo(X2, Y2);
        end;
    end;

  { the five axes on top of the cloud }
  for I := 0 to 4 do
    begin
      GX := L + Round(AW * I / 4);
      Seg(C, GX, T - 6, GX, T + AH + 6, C_(196, 194, 186));
      Say(C, GX - Tw(C, GasName[I]) div 2, T + AH + 12, GasName[I], 9, CInk, True);
    end;

  { the seven fingerprints }
  for CIdx := 0 to 6 do
    begin
      C.Pen.Color := ClsColor(CIdx);
      C.Pen.Width := 2;
      for I := 0 to 3 do
        begin
          X := L + Round(AW * I / 4);
          Y := ClampY(YOf(S.ProtoLog(CIdx, I)));
          X2 := L + Round(AW * (I + 1) / 4);
          Y2 := ClampY(YOf(S.ProtoLog(CIdx, I + 1)));
          C.MoveTo(X, Y);
          C.LineTo(X2, Y2);
        end;
      C.Pen.Width := 1;
    end;

  { the sample this route gets most expensively wrong }
  K := S.WorstSample(FSel);
  Sample := S.TestIdx(K);
  Pred := S.PredOf(FSel, K);
  C.Pen.Color := CRed;
  C.Pen.Width := 3;
  for I := 0 to 3 do
    begin
      X := L + Round(AW * I / 4);
      Y := ClampY(YOf(S.LogOf(Sample, I)));
      X2 := L + Round(AW * (I + 1) / 4);
      Y2 := ClampY(YOf(S.LogOf(Sample, I + 1)));
      C.MoveTo(X, Y);
      C.LineTo(X2, Y2);
    end;
  C.Pen.Width := 1;
  for I := 0 to 4 do
    begin
      X := L + Round(AW * I / 4);
      Y := ClampY(YOf(S.LogOf(Sample, I)));
      C.Brush.Color := CRed;
      C.Pen.Color := CRed;
      C.Ellipse(X - 3, Y - 3, X + 4, Y + 4);
    end;

  { legend in the right gutter }
  GX := L + AW + 22;
  for CIdx := 0 to 6 do
    begin
      GY := T + 4 + CIdx * 26;
      Box(C, GX, GY + 4, GX + 14, GY + 8, ClsColor(CIdx));
      Say(C, GX + 20, GY - 3, S.ClsKey(CIdx) + ' ' + ClsShort(CIdx), 9, CInk);
    end;
  GY := T + 4 + 7 * 26 + 12;
  Say(C, GX, GY, '红＝最贵的一错', 9, CRed, True);
  Say(C, GX, GY + 16, Format('%s 判成 %s', [S.ClsKey(S.ClsOf(Sample)),
    S.ClsKey(Pred)]), 9, CMuted);
  Say(C, GX, GY + 32, Format('该样 H2 %.0f uL/L', [Power(10, S.LogOf(Sample, 0))]), 8, CMuted);

  Say(C, L - 8, T - 22, '每 一 根 线 是 一 个 油 样，从左到右五口气', 9, CInk, True);
  Say(C, L - 8, H - 20, '纵轴对数：0.25 到 1600 uL/L；比值路线只看轴间斜率，学习法还看整体高度',
    9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure TDgaForm.DrawConf(const C: TCanvas; const W, H: Integer);
var
  S: TDgaScene;
  Cell, GX, GY, I, J, V, RowT, RowH, BarX, BarW, Best, BestM: Integer;
  F: Double;
  Txt: string;
  Shade: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  Cell := (W - 92) div 7;
  if Cell > 62 then Cell := 62;
  if Cell < 26 then Cell := 26;
  GX := 64;
  GY := 58;

  Say(C, 10, GY - 20, '真值 ↓', 8, CMuted);
  for J := 0 to 6 do
    Say(C, GX + J * Cell + Cell div 2 - Tw(C, S.ClsKey(J)) div 2, GY - 20,
      S.ClsKey(J), 9, ClsColor(J), True);
  for I := 0 to 6 do
    begin
      Say(C, 10, GY + I * Cell + Cell div 2 - 8, S.ClsKey(I), 9, ClsColor(I), True);
      for J := 0 to 6 do
        begin
          V := S.Confusion(FSel, I, J);
          if V = 0 then
              Box(C, GX + J * Cell + 1, GY + I * Cell + 1, GX + (J + 1) * Cell - 1,
                GY + (I + 1) * Cell - 1, C_(250, 249, 245))
          else if I = J then
              Box(C, GX + J * Cell + 1, GY + I * Cell + 1, GX + (J + 1) * Cell - 1,
                GY + (I + 1) * Cell - 1,
                C_(22 + 60 * (60 - V) div 60, 102 + 90 * (60 - V) div 60,
                  64 + 80 * (60 - V) div 60))
          else
              Box(C, GX + J * Cell + 1, GY + I * Cell + 1, GX + (J + 1) * Cell - 1,
                GY + (I + 1) * Cell - 1,
                C_(214 + 30 * (60 - V) div 60, 150 * V div 60 + 40, 140 * V div 60 + 40));
          if V >= 3 then
            begin
              Txt := IntToStr(V);
              { the digit is dark on a pale cell and pale on a dark one }
              if I = J then
                  Shade := C_(248, 248, 244)
              else
                  Shade := C_(60, 20, 16);
              Say(C, GX + J * Cell + Cell div 2 - Tw(C, Txt) div 2,
                GY + I * Cell + Cell div 2 - 9, Txt, 9, Shade);
            end;
        end;
    end;

  { the two rankings, side by side }
  RowT := GY + 7 * Cell + 30;
  RowH := (H - RowT - 16) div 5;
  if RowH > 40 then RowH := 40;
  if RowH < 22 then RowH := 22;
  Best := S.BestF1;
  BestM := S.BestMoney;

  Say(C, 10, RowT - 20, '路 线', 8, CMuted);
  Say(C, 100, RowT - 20, 'F1', 8, CMuted);
  Say(C, W - 96, RowT - 20, '万/年', 8, CMuted);
  Seg(C, 8, RowT - 4, W - 10, RowT - 4, CRule);

  BarX := 136;
  BarW := W - BarX - 104;
  if BarW < 60 then BarW := 60;
  for I := 1 to 5 do
    begin
      GY := RowT + (I - 1) * RowH;
      if I = Best then
        begin
          C.Brush.Color := C_(238, 244, 238);
          C.Pen.Style := psClear;
          C.FillRect(Rect(6, GY + 1, W - 8, GY + RowH - 3));
          C.Pen.Style := psSolid;
        end;
      if I = BestM then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(6, GY + 1, W - 8, GY + RowH - 3);
          C.Pen.Width := 1;
          C.Brush.Style := bsSolid;
        end;
      Say(C, 10, GY + RowH div 2 - 9, S.RouteOf(I).Key, 9, CInk, True);
      if I = Best then
          Say(C, 34, GY + RowH div 2 - 9, '*', 9, CGreen, True);
      Say(C, 48, GY + RowH div 2 - 9, S.RouteOf(I).Short, 9, CMuted);
      F := S.RouteOf(I).F1;
      Say(C, 100, GY + RowH div 2 - 9, Format('%.3f', [F]), 9, CInk);
      if I = Best then
          Shade := CGreen
      else
          Shade := C_(150, 148, 140);
      Box(C, BarX, GY + RowH div 2 - 4, BarX + Round(BarW * F), GY + RowH div 2 + 3,
        Shade);
      if I = BestM then
          Shade := CGreen
      else
          Shade := CInk;
      Say(C, W - 96, GY + RowH div 2 - 9, Format('%.0f', [S.RouteOf(I).Bill / 10000]),
        9, Shade);
    end;

  Say(C, 10, H - 16, '绿框＝账单最低，*＝F1 最高；两个名字不一定是同一条路线', 8, CMuted);
end;

{ ---------------------------------------------------------------- events }

procedure TDgaForm.PaintFingerPaint(Sender: TObject);
begin
  DrawFinger(PaintFinger.Canvas, PaintFinger.ClientWidth, PaintFinger.ClientHeight);
end;

procedure TDgaForm.PaintConfPaint(Sender: TObject);
begin
  DrawConf(PaintConf.Canvas, PaintConf.ClientWidth, PaintConf.ClientHeight);
end;

procedure TDgaForm.ComboPickChange(Sender: TObject);
begin
  if ComboPick.ItemIndex >= 0 then
    begin
      FSel := ComboPick.ItemIndex + 1;
      PaintFinger.Invalidate;
      PaintConf.Invalidate;
      UpdateKpi;
      UpdateStatus(Format('%s：F1 %.3f，把 %d 个故障读成正常，漏掉 %d 个电弧，一年 %.0f 万',
        [FScene.RouteOf(FSel).Key, FScene.RouteOf(FSel).F1,
        Round(FScene.RouteOf(FSel).Blind * 360), FScene.MissD2Of(FSel),
        FScene.RouteOf(FSel).Bill / 10000]));
    end;
end;

procedure TDgaForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, C: Integer;
  Row, Fn: string;
begin
  Fn := DemoOutFile('dga', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,f1,blind_pct,miss_D2,bill_yuan_per_year');
    for I := 1 to 5 do
      L.Add(Format('%s,%s,%.4f,%.2f,%d,%.0f',
        [FScene.RouteOf(I).Key, FScene.RouteOf(I).Name, FScene.RouteOf(I).F1,
        FScene.RouteOf(I).Blind * 100, FScene.RouteOf(I).MissD2,
        FScene.RouteOf(I).Bill]));
    L.Add('');
    L.Add('route,N,PD,D1,D2,T1,T2,T3');
    for I := 1 to 5 do
      begin
        Row := FScene.RouteOf(I).Key;
        for C := 0 to 6 do
          Row := Row + Format(',%.3f', [FScene.RecallOf(I, C)]);
        L.Add(Row);
      end;
    DemoWriteCsv(Fn, L);
    UpdateStatus('五条路线的成绩与七类召回已写到 CSV');
  finally
    L.Free;
  end;
end;

procedure TDgaForm.BtnAboutClick(Sender: TObject);
var
  S: TDgaScene;
  B, M, Wr: Integer;
begin
  S := FScene;
  B := S.BestF1;
  M := S.BestMoney;
  Wr := S.WorstMoney;
  ShowMessage('演示 361 ／ 油中气体诊断：1400 个油样是本程序造的，五个气体浓度'
    + '（H2、CH4、C2H2、C2H4、C2H6）按七类故障的指纹生成，每类 200 个，'
    + '两成叠了第二种故障——两个指纹在对数上按 6:4 混一次，所以这种样本'
    + '本来就长得不像任何一类。再给每口气加 0.26 的对数噪声。'
    + sLineBreak + sLineBreak
    + '考试集 420 个样本，七类各 60 个，五条路线判同一批。'
    + sLineBreak + sLineBreak
    + Format('R1 IEC 三比值 %.3f：把 C2H2/C2H4、CH4/H2、C2H4/C2H6 各切三档，'
      + '查表得结论。表里有个格子是"0 0 0"，标准说这是"无结论"，现场一律当正常；'
      + '局放那一格要 CH4/H2 低于 0.1、C2H4/C2H6 低于 1 同时成立，实际上只有 %.0f%% 的局放能同时踩中。',
      [S.RouteOf(1).F1, S.RecallOf(1, 1) * 100])
    + sLineBreak + sLineBreak
    + Format('R2 Rogers 四比值 %.3f：换四根轴重新编码，局放召回从 %.0f%% 抬到 %.0f%%，'
      + '代价是 T2 和 T3 的四位编码完全一样——表再准也分不开它们。',
      [S.RouteOf(2).F1, S.RecallOf(1, 1) * 100, S.RecallOf(2, 1) * 100])
    + sLineBreak + sLineBreak
    + Format('R3 Duval 三角 %.3f：只用三种碳氢气体的百分比。三角图上根本没有'
      + '"正常"这个区——它假定你已经知道有故障。所以正常样本 60 个全被判成故障，'
      + '正常召回 %.2f，中温过热也基本被推到高温。', [S.RouteOf(3).F1, S.RecallOf(3, 0)])
    + sLineBreak + sLineBreak
    + Format('R4 类中心最近 %.3f：训练集里每类算一个五维中心，考试样本归到最近的那个。'
      + '没有迭代、没有参数，却比两张四十年的表都准，因为它读的是浓度本身，'
      + '不是浓度之间的比值。', [S.RouteOf(4).F1])
    + sLineBreak + sLineBreak
    + Format('R5 softmax 回归 %.3f：42 个权重，批量梯度下降 900 轮。它和 R4 差得不多——'
      + '多出来的那点自由度，多半是在拟合那两成混合故障。', [S.RouteOf(5).F1])
    + sLineBreak + sLineBreak
    + Format('钱：误判不是一样贵。漏一个电弧 65 万，漏一个局放 6 万，把健康机组停一次 0.36 万。'
      + '考试集 420 个样本按一年一万二千次油样放大。最准的 %s 一年 %.0f 万，'
      + '最便宜的 %s 一年 %.0f 万，最贵的 %s 一年 %.0f 万。',
      [S.RouteOf(B).Key, S.RouteOf(B).Bill / 10000, S.RouteOf(M).Key,
      S.RouteOf(M).Bill / 10000, S.RouteOf(Wr).Key, S.RouteOf(Wr).Bill / 10000])
    + sLineBreak + sLineBreak
    + Format('所以这个 demo 的结论不是"上机器学习"。是：三张四十年的表全是比值表，'
      + '比值把"浓度有多高"这一维直接扔了——一台气体涨了十倍、比例没变的老机组，'
      + '在三张表眼里和健康机组一模一样。%s 只算了七类的均值，就把 F1 从 %.3f 抬到 %.3f。',
      [S.RouteOf(B).Key, S.RouteOf(1).F1, S.RouteOf(B).F1]));
end;

procedure TDgaForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TDgaForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintFinger.ClientWidth);
    Bmp.Height := Max(420, PaintFinger.ClientHeight);
    DrawFinger(Bmp.Canvas, Bmp.Width, Bmp.Height);
    { the file must be a real png under its .png name, not a bmp }
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
end;

function TDgaForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TDgaForm.ReportText: string;
begin
  if FFatal <> '' then
      Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
      Result := FScene.Report;
end;

function TDgaForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

procedure TDgaForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintFinger.Invalidate;
  PaintConf.Invalidate;
  PaintFinger.Update;
  PaintConf.Update;
end;

end.
