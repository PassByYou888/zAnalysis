unit _327_CorrugatedForm;

{

  Window for demo 327 - the flute bench (LCL).

  Ported from S:\Industry_Demo\_327_Corrugated\_327_CorrugatedForm.pas.

  A cross-section is a long thin thing, so it gets the full width of the left
  card, with the two halves bracketed and the travel of each half drawn as a
  measured band over it.  Under the strip the same two travels are drawn again
  as a pair of bars, so the crush is a picture, not a percentage in a table.
  The right card is the measuring card: height, pitch, crush, strength loss,
  and one verdict chip that moves with the box's duty class.

      header
      KPI strip (height left / height right / crush / verdict)
      +--------------------------------+----------------------+
      | 800x120 strip + travel bars    | measuring card       |
      +--------------------------------+----------------------+

  Port notes:
    * the strip is 800x120 grey bytes.  The Delphi window writes them into a
      pf24bit ScanLine with TRGBTriple, which LCL does not publish, so they go
      through a TLazIntfImage in the order B,G,R,A (same route as 318 to 326);
    * the cards keep the .dfm's alLeft / alClient pair and Layout only assigns
      CardPhoto.Width, so the align pass agrees with the code;
    * the combo starts on the duty class the scene settled on (index 1) and the
      index is set in FormShow behind FSilent (defect #19);
    * the orbit of the two bar fills is clamped with Math.Min, because `uses
      Windows` would otherwise pick the LongInt overload of Min (defect 319).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _327_CorrugatedScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TFlutePx = packed record B, G, R, A: Byte; end;
  TFluteRow = array[0..CgW - 1] of TFlutePx;
  PFluteRow = ^TFluteRow;

  TCorrugatedForm = class(TForm)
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
    FScene: TCorrugatedScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FBmp: TBitmap;
    procedure BuildBitmap;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawStrip(const C: TCanvas; const W, H: Integer);
    procedure DrawCard(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CorrugatedForm327: TCorrugatedForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_327_Corrugated';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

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

{ The cross-section: 800x120 grey bytes become a bitmap through an intf image. }
procedure FillFlute(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PFluteRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> CgW) or (ABmp.Height <> CgH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(CgW, CgH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to CgH - 1 do
      begin
        Row := PFluteRow(Img.GetDataLineStart(YY));
        for XX := 0 to CgW - 1 do
          begin
            VV := Q^;
            Inc(Q);
            Row^[XX].R := VV;
            Row^[XX].G := VV;
            Row^[XX].B := VV;
            Row^[XX].A := 255;
          end;
      end;
    ABmp.LoadFromIntfImage(Img);
  finally
    Img.Free;
  end;
end;

procedure TCorrugatedForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('327 corrugated crush');
  FOutDir := DemoExeDir;

  CDesk := C_(236, 234, 229);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 210, 203);
  CInk := C_(34, 33, 30);
  CMuted := C_(118, 114, 107);
  CRed := C_(176, 50, 40);
  CGreen := C_(38, 106, 72);
  CBlue := C_(42, 78, 132);
  CAmber := C_(186, 126, 34);

  FScene := TCorrugatedScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf32bit;
  FBmp.SetSize(CgW, CgH);
  if FFatal = '' then BuildBitmap;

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

  Caption := '327 瓦楞台 — 压扁的是楞高，不是楞距';
  LblTitle.Caption := '瓦 楞 台';
  LblSub.Caption := '327 · 纸板 · 左半还是圆的，右半被压扁了；楞距一点没变';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '横 截 面';
  LblPhotoTag.Caption := '800×120，0.10 mm/px；中线左右各一段，蓝带是这段的楞高包络';
  LblCheckTitle.Caption := '测 量 卡';
  LblCheckTag.Caption := '楞高、楞距、压溃率、边压损失 —— 四个数一句话';

  LblPickCap.Caption := '用途口径';
  BtnExport.Caption := '导出压溃单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add(FScene.ProfileName(0));
  ComboPick.Items.Add(FScene.ProfileName(1));
  ComboPick.Items.Add(FScene.ProfileName(2));
end;

procedure TCorrugatedForm.FormDestroy(Sender: TObject);
begin
  FBmp.Free;
  FScene.Free;
end;

procedure TCorrugatedForm.BuildBitmap;
begin
  FillFlute(FBmp, FScene.ImagePtr);
end;

procedure TCorrugatedForm.FormShow(Sender: TObject);
begin
  { The picker starts on the duty class the scene settled on, set here and not
    in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := FScene.Profile;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('按普载口径先判一次');
end;

procedure TCorrugatedForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TCorrugatedForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCorrugatedForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，截面按新宽度重铺');
  FReady := True;
end;

procedure TCorrugatedForm.Layout;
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
  CardPhoto.Width := W * 62 div 100;
  if CardPhoto.Width < 560 then CardPhoto.Width := 560;
  if CardPhoto.Width > W - 320 then CardPhoto.Width := W - 320;
  if CardPhoto.Width < 340 then CardPhoto.Width := 340;
end;

procedure TCorrugatedForm.UpdateKpi;
var
  R: TCorrRec;
begin
  R := FScene.Rec;
  Cap1.Caption := '左段楞高';
  Val1.Caption := FormatFloat('0.0', R.HeightL) + ' px';
  Det1.Caption := FormatFloat('0.00', R.HeightL * CgMMPerPx) + ' mm，还没进堆码机';

  Cap2.Caption := '右段楞高';
  Val2.Caption := FormatFloat('0.0', R.HeightR) + ' px';
  Det2.Caption := FormatFloat('0.00', R.HeightR * CgMMPerPx) + ' mm，被压过了';

  Cap3.Caption := '压溃率';
  Val3.Caption := FormatFloat('0.0', R.Crush) + '%';
  Det3.Caption := Format('边压强度跟着掉 %.1f%%', [R.Loss]);

  Cap4.Caption := '判定';
  Val4.Caption := FScene.Verdict;
  Det4.Caption := Format('%s：%s', [FScene.ProfileName(FScene.Profile),
    FScene.AllowText(FScene.Profile)]);
end;

procedure TCorrugatedForm.UpdateStatus(const ANote: string);
var
  R: TCorrRec;
begin
  R := FScene.Rec;
  LblStatus.Caption := Format('楞高 %.1f→%.1f px ／ 楞距 %d px（%.1f mm）／ '
    + '压溃 %.1f%% ／ %s —— %s',
    [R.HeightL, R.HeightR, R.PitchL, R.PitchL * CgMMPerPx, R.Crush,
     FScene.Verdict, ANote]);
end;

{ ---------------------------------------------------------------- the strip }

procedure TCorrugatedForm.DrawStrip(const C: TCanvas; const W, H: Integer);
var
  SW, SH, X0, Y0, BarY, BarH, Fill1, Fill2, Half: Integer;
  Sc: Double;
  R: TCorrRec;
begin
  Box(C, 0, 0, W, H, CCard);

  SW := W - 24;
  SH := SW * CgH div CgW;
  if SH > H * 45 div 100 then
    begin
      SH := H * 45 div 100;
      SW := SH * CgW div CgH;
    end;
  if (SW < 100) or (SH < 20) then Exit;
  X0 := 12;
  Y0 := 22;
  C.StretchDraw(Rect(X0, Y0, X0 + SW, Y0 + SH), FBmp);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(X0 - 1, Y0 - 1, X0 + SW + 1, Y0 + SH + 1);

  R := FScene.Rec;
  Sc := SW / CgW;
  Half := X0 + Round(CgHalf * Sc);
  Seg(C, Half, Y0 - 6, Half, Y0 + SH + 6, CBlue, 1);

  { the travel of each half, drawn where it was measured }
  C.Pen.Color := CBlue;
  C.Pen.Width := 1;
  C.Brush.Style := bsClear;
  C.Rectangle(X0 + 3, Y0 + 13, X0 + Round(CgHalf * Sc) - 3,
    Y0 + 13 + Round(R.HeightL * Sc));
  C.Pen.Color := CRed;
  C.Rectangle(Half + 3, Y0 + 13, X0 + SW - 3,
    Y0 + 13 + Round(R.HeightR * Sc));
  C.Pen.Width := 1;

  Say(C, X0, 4, Format('左段 %.1f px', [R.HeightL]), 8, CBlue, True);
  Say(C, Half + 3, 4, Format('右段 %.1f px', [R.HeightR]), 8, CRed, True);
  Say(C, X0 + SW - 120, 4, Format('楞距 %d px', [R.PitchL]), 8, CInk, True);

  { the pair of bars under the strip }
  BarY := Y0 + SH + 26;
  BarH := H - BarY - 22;
  if BarH < 20 then Exit;
  Box(C, X0, BarY, X0 + SW div 2 - 8, BarY + BarH, C_(243, 242, 238));
  Box(C, X0 + SW div 2 + 8, BarY, X0 + SW, BarY + BarH, C_(247, 238, 236));

  Fill1 := Round(BarH * Math.Min(1.0, R.HeightL / 60));
  Fill2 := Round(BarH * Math.Min(1.0, R.HeightR / 60));
  Box(C, X0, BarY + BarH - Fill1, X0 + SW div 2 - 8, BarY + BarH, CBlue);
  Box(C, X0 + SW div 2 + 8, BarY + BarH - Fill2, X0 + SW, BarY + BarH, CRed);

  Say(C, X0 + 4, BarY + BarH - Fill1 - 16, Format('%.1f', [R.HeightL]),
    9, CBlue, True);
  Say(C, X0 + SW div 2 + 12, BarY + BarH - Fill2 - 16, Format('%.1f',
    [R.HeightR]), 9, CRed, True);
  Say(C, X0, BarY + BarH + 4, '未被压过的一段', 8, CMuted);
  Say(C, X0 + SW div 2 + 8, BarY + BarH + 4,
    Format('压掉了 %.0f%% 的行程', [R.Crush]), 8, CMuted);
end;

{ ----------------------------------------------------------------- the card }

procedure TCorrugatedForm.DrawCard(const C: TCanvas; const W, H: Integer);
var
  R: TCorrRec;
  Y, BoxH: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;

  Say(C, 16, 10, '测 量 卡', 9, CInk, True);
  Seg(C, 14, 28, W - 14, 28, CRule);

  Y := 38;
  Say(C, 16, Y, '楞高 左 / 右', 9, CMuted);
  SayNum(C, W - 16, Y, Format('%.1f / %.1f px', [R.HeightL, R.HeightR]),
    11, CInk, True);
  Y := Y + 22;
  Say(C, 16, Y, '折合毫米', 9, CMuted);
  SayNum(C, W - 16, Y, Format('%.2f / %.2f mm',
    [R.HeightL * CgMMPerPx, R.HeightR * CgMMPerPx]), 11, CInk);
  Y := Y + 22;
  Say(C, 16, Y, '楞距 左 / 右', 9, CMuted);
  SayNum(C, W - 16, Y, Format('%d / %d px', [R.PitchL, R.PitchR]), 11, CInk);
  Y := Y + 22;
  Say(C, 16, Y, '板线占比', 9, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0.0', R.DarkFrac * 100) + '%', 11, CInk);

  Y := Y + 30;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Y := Y + 10;

  BoxH := 46;
  Box(C, 14, Y, W - 14, Y + BoxH, C_(250, 244, 242));
  Say(C, 26, Y + 6, '压溃率', 9, CMuted);
  Say(C, 26, Y + 20, FormatFloat('0.0', R.Crush) + '%', 18, CRed, True);
  SayNum(C, W - 26, Y + 8, Format('上限 %s',
    [FormatFloat('0', FScene.AllowCrush(FScene.Profile)) + '%']), 10, CInk);
  SayNum(C, W - 26, Y + 26, Format('边压 -%.1f%%', [R.Loss]), 10, CInk);

  Y := Y + BoxH + 10;
  Box(C, 14, Y, W - 14, Y + 34,
    Pick(FScene.VerdictIdx = 0, C_(237, 244, 239), C_(250, 236, 232)));
  Say(C, 26, Y + 8, FScene.Verdict, 13,
    Pick(FScene.VerdictIdx = 0, CGreen, CRed), True);
  SayNum(C, W - 26, Y + 12, FScene.ProfileName(FScene.Profile), 9, CInk);

  Y := Y + 44;
  if Y + 92 > H then Exit;
  Say(C, 16, Y, '为 什 么 只 量 高 度', 9, CInk, True);
  Say(C, 16, Y + 18, '压溃是"楞被压扁"，纸还是那张纸、楞距还是那个楞距，'
    + '所以楞距在左右两段几乎一样；', 8, CInk);
  Say(C, 16, Y + 34, '掉下去的只有高度。经验上高度每掉 1%，边压强度掉 1.2%，'
    + '纸箱堆到第五层就塌。', 8, CInk);
  Say(C, 16, Y + 54, Format('这一段压掉 %.1f%%，边压少 %.1f%%；'
    + '换成钱大约是 %.2f 元/㎡ 的赔偿。', [R.Crush, R.Loss, R.Crush * 0.02]),
    8, CMuted);
  Say(C, 16, Y + 74, '底栏换用途：同一张板，家电要判退，服装可以放行。', 8, CMuted);
end;

procedure TCorrugatedForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TCorrugatedForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawStrip(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCorrugatedForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawCard(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TCorrugatedForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetProfile(ComboPick.ItemIndex);
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了用途口径，同一张板另一个结论');
end;

procedure TCorrugatedForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R: TCorrRec;
  FileName: string;
begin
  FileName := DemoOutFile('flute_crush', '.csv');
  R := FScene.Rec;
  Lines := TStringList.Create;
  try
    Lines.Add('height_left_px,height_right_px,pitch_left_px,pitch_right_px,'
      + 'crush_pct,loss_pct,board_share,profile,allow_pct,verdict');
    Lines.Add(Format('%.2f,%.2f,%d,%d,%.2f,%.2f,%.4f,%s,%.0f,%s',
      [R.HeightL, R.HeightR, R.PitchL, R.PitchR, R.Crush, R.Loss, R.DarkFrac,
       FScene.ProfileName(FScene.Profile), FScene.AllowCrush(FScene.Profile),
       FScene.Verdict]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TCorrugatedForm.BtnAboutClick(Sender: TObject);
var
  R: TCorrRec;
begin
  R := FScene.Rec;
  ShowMessage('演示 327 ／ 瓦楞纸板·楞形压溃检测' + sLineBreak + sLineBreak
    + Format('左段楞高 %.1f px（%.2f mm），右段 %.1f px，压溃 %.1f%%，'
      + '边压损失 %.1f%%。', [R.HeightL, R.HeightL * CgMMPerPx, R.HeightR,
      R.Crush, R.Loss])
    + sLineBreak + sLineBreak
    + '测量只做两件事：' + sLineBreak
    + '① 每一列找最上和最下的纸板像素，把整段的上下极值之差当楞高；'
    + '② 每一列的纸板平均位置当作曲线，做自相关，峰值处就是楞距。'
    + sLineBreak + sLineBreak
    + Format('结果是楞距左右都是 %d px —— 压溃不会改变楞距，只改变高度。'
      + '这就是判据只能看高度的原因。', [R.PitchL])
    + sLineBreak + sLineBreak
    + '经验的换算：高度每丢 1%，边压强度丢 1.2%；'
    + '按 0.02 元/㎡ 每 1% 压溃折成赔偿。'
    + '底线随用途变：家电 10%、食品 15%、服装 25%。');
end;

procedure TCorrugatedForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TCorrugatedForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the measuring card at box size, so it can be compared with
    the Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(320, PaintCheck.ClientHeight);
    DrawCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TCorrugatedForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TCorrugatedForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCorrugatedForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCorrugatedForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
