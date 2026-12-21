unit _321_FabricGradeForm;

{

  Window for demo 321 - the roll grader (LCL).

  Ported from S:\Industry_Demo\_321_Fabric_Grade\_321_FabricGradeForm.pas.

  The roll is drawn the way it comes off the machine: a hundred metres down the
  page, with every defect ticked at the metre it was found.  The right card is
  the four point arithmetic and the grade line it lands on.

      header
      KPI strip (points / per hundred square yards / grade / rolls)
      +----------------------------+----------------------------------+
      | the roll, 0 to 100 m,      | the grade gauge, the four length  |
      | a tick per defect          | classes, and the verdict          |
      +----------------------------+----------------------------------+

  Port notes:
    * this window draws no bitmaps at all - the roll, the ticks, the gauge and
      the verdict are all canvas work - so there is no intf image here and the
      drawing code is the Delphi code line by line;
    * the KPI cells are absolutely placed in the .lfm, Layout walks
      Cell2..Cell4 by Left, exactly as the original does;
    * both paint boxes carry BorderSpacing L2/T36/R2/B2, all four sides;
    * the combo starts on 2# and is set in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _321_FabricGradeScene;

type
  TFabricGradeForm = class(TForm)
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
    FScene: TFabricGradeScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawRoll(const C: TCanvas; const W, H: Integer);
    procedure DrawGrade(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  FabricGradeForm321: TFabricGradeForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_321_Fabric_Grade';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CCloth: TColor;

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

procedure TFabricGradeForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('321 fabric grade');
  FOutDir := DemoExeDir;

  CDesk := C_(236, 233, 226);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 201);
  CInk := C_(38, 36, 32);
  CMuted := C_(126, 121, 110);
  CRed := C_(178, 62, 48);
  CGreen := C_(54, 112, 74);
  CBlue := C_(52, 88, 138);
  CAmber := C_(192, 138, 46);
  CCloth := C_(246, 244, 238);

  FScene := TFabricGradeScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FSel := 1;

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

  Caption := '321 验布台 — 四分制，按码算';
  LblTitle.Caption := '验 布 台';
  LblSub.Caption := '321 · 纺织 · 一匹布扣几分，不是验布工说了算，是每百平方码说了算';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '布 卷 展 开';
  LblPhotoTag.Caption := '纵轴是米数，横条是疵点的长度；条越长，扣分越多';
  LblCheckTitle.Caption := '扣 分 与 等 级';
  LblCheckTag.Caption := 'A ≤ 20、B ≤ 30、C ≤ 40，超了退回';

  LblPickCap.Caption := '看哪一卷';
  BtnExport.Caption := '导出验布单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('1# 卷');
  ComboPick.Items.Add('2# 卷');
  ComboPick.Items.Add('3# 卷');
end;

procedure TFabricGradeForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TFabricGradeForm.FormShow(Sender: TObject);
begin
  { The picker starts on 2#, set here and not in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 1;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('三卷布都摊开了');
end;

procedure TFabricGradeForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TFabricGradeForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TFabricGradeForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，布卷重排');
  FReady := True;
end;

procedure TFabricGradeForm.Layout;
var
  W: Integer;
begin
  { The cells are absolutely placed in this window: walk the left edges. }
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
  CardPhoto.Width := W * 46 div 100;
  if CardPhoto.Width < 430 then CardPhoto.Width := 430;
  if CardPhoto.Width > W - 420 then CardPhoto.Width := W - 420;
  if CardPhoto.Width < 220 then CardPhoto.Width := 220;
end;

procedure TFabricGradeForm.UpdateKpi;
var
  R: TRollRec;
begin
  R := FScene.Roll(FSel);

  Cap1.Caption := '一卷扣分';
  Val1.Caption := Format('%d 分', [R.Points]);
  Det1.Caption := Format('%d 处疵点，长的一律四分封顶', [R.Count]);

  Cap2.Caption := '每百平方码';
  Val2.Caption := FormatFloat('0.00', R.Per100);
  Det2.Caption := Format('布面 %.1f 平方码，按面积折算', [R.AreaYd2]);

  Cap3.Caption := '分级';
  Val3.Caption := R.Grade;
  Det3.Caption := Format('A ≤20、B ≤30、C ≤40；这一卷 %.1f', [R.Per100]);

  Cap4.Caption := '验一卷';
  Val4.Caption := '5 分钟';
  Det4.Caption := '人工逐米看，100 米走过去一遍';
end;

procedure TFabricGradeForm.UpdateStatus(const ANote: string);
var
  R: TRollRec;
begin
  R := FScene.Roll(FSel);
  LblStatus.Caption := Format('%s：%d 处疵点 · %d 分 · 每百平方码 %.2f · %s ／ %s',
    [ComboPick.Items[FSel], R.Count, R.Points, R.Per100, R.Grade, ANote]);
end;

{ ------------------------------------------------------------- the roll }

procedure TFabricGradeForm.DrawRoll(const C: TCanvas; const W, H: Integer);
var
  R: TRollRec;
  I, X0, X1, ClothTop, ClothBot, Y, BarLen, Thick, M: Integer;
  ScaleM: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Roll(FSel);

  X0 := 54;
  X1 := W - 22;
  { TForm already owns a Top, so the cloth edges get their own names. }
  ClothTop := 26;
  ClothBot := H - 58;
  if ClothBot - ClothTop < 120 then Exit;
  ScaleM := (ClothBot - ClothTop) / FbRollM;

  { the cloth itself }
  Box(C, X0, ClothTop, X1, ClothBot, CCloth);
  C.Pen.Color := CRule;
  C.Brush.Style := bsClear;
  C.Rectangle(X0, ClothTop, X1, ClothBot);

  { a faint weft every metre and a half, so the length reads as a length }
  I := 0;
  while I * 1.5 <= FbRollM do
    begin
      Y := ClothTop + Round(I * 1.5 * ScaleM);
      Seg(C, X0 + 1, Y, X1 - 1, Y, C_(238, 235, 227));
      Inc(I);
    end;

  { the ruler down the left edge }
  for M := 0 to 10 do
    begin
      Y := ClothTop + Round(M * 10 * ScaleM);
      Seg(C, X0 - 8, Y, X0, Y, CMuted);
      SayNum(C, X0 - 12, Y - 7, IntToStr(M * 10), 7, CMuted);
    end;
  Say(C, 6, ClothTop - 20, '米', 8, CMuted);

  { the defects: bar length is the defect length, colour is the class }
  for I := 0 to R.Count - 1 do
    begin
      Y := ClothTop + Round(R.Def[I].PosM * ScaleM);
      Thick := 3 + R.Def[I].Pts;
      BarLen := 14 + Round(R.Def[I].WidthIn * ((X1 - X0 - 80) / 24));
      if BarLen > X1 - X0 - 26 then BarLen := X1 - X0 - 26;
      case R.Def[I].AClass of
        0: C.Brush.Color := CGreen;
        1: C.Brush.Color := CAmber;
        2: C.Brush.Color := CBlue;
      else
        C.Brush.Color := CRed;
      end;
      C.Brush.Style := bsSolid;
      C.FillRect(Rect(X0 + 6, Y - Thick div 2, X0 + 6 + BarLen, Y + Thick div 2));
      if R.Def[I].Pts = 4 then
        Say(C, X0 + 12 + BarLen, Y - 8, Format('%s %d 分',
          [R.Def[I].Caption, R.Def[I].Pts]), 8, CRed);
    end;

  { the legend, under the cloth }
  Y := ClothBot + 8;
  Say(C, X0, Y, '≤3 寸 1 分', 8, CGreen);
  Say(C, X0 + 92, Y, '3–6 寸 2 分', 8, CAmber);
  Say(C, X0 + 190, Y, '6–9 寸 3 分', 8, CBlue);
  Say(C, X0 + 288, Y, '>9 寸 4 分', 8, CRed);
  Say(C, X0, Y + 18, Format('一卷 %.0f 米 × %.1f 米 = %.0f 平方米',
    [FbRollM, FbWidthM, FbRollM * FbWidthM]), 8, CMuted);
end;

{ ------------------------------------------------------------ the verdict }

procedure TFabricGradeForm.DrawGrade(const C: TCanvas; const W, H: Integer);
var
  R: TRollRec;
  GX, GY, GW, I, X, Y, RowH, TY, K: Integer;
  Cap: array[0..3] of string;
  Lo: array[0..3] of Double;
  Hi_: array[0..3] of Double;
  Col: array[0..3] of TColor;

  { Score to chart x, clamped to the gauge: the reject band ends at 50. }
  function XOf(const AScore: Double): Integer;
  begin
    Result := GX + Round(GW * AScore / 50);
    if Result > GX + GW then Result := GX + GW;
    if Result < GX then Result := GX;
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Roll(FSel);

  GX := 24;
  GY := 52;
  GW := W - 48;

  Say(C, 18, 12, '每百平方码扣分', 10, CInk, True);
  SayNum(C, GX + GW, 12, FormatFloat('0.00', R.Per100), 12,
    Pick(R.Accept, CInk, CRed), True);

  Cap[0] := 'A'; Lo[0] := 0; Hi_[0] := 20; Col[0] := CGreen;
  Cap[1] := 'B'; Lo[1] := 20; Hi_[1] := 30; Col[1] := CBlue;
  Cap[2] := 'C'; Lo[2] := 30; Hi_[2] := 40; Col[2] := CAmber;
  Cap[3] := '拒收'; Lo[3] := 40; Hi_[3] := 50; Col[3] := CRed;

  for I := 0 to 3 do
    begin
      Box(C, XOf(Lo[I]), GY, XOf(Hi_[I]), GY + 26, Col[I]);
      Say(C, XOf(Lo[I]) + 6, GY + 5, Cap[I], 9, CCard, True);
    end;

  { the marker: a triangle over the score, plus a hairline down }
  X := XOf(R.Per100);
  C.Brush.Color := CInk;
  C.Brush.Style := bsSolid;
  C.Polygon([Point(X, GY - 12), Point(X - 7, GY - 2), Point(X + 7, GY - 2)]);
  Seg(C, X, GY, X, GY + 30, CInk, 2);

  for I := 0 to 5 do
    begin
      X := XOf(I * 10);
      Seg(C, X, GY + 26, X, GY + 32, CMuted);
      SayNum(C, X + 12, GY + 32, IntToStr(I * 10), 8, CMuted);
    end;

  { the four length classes }
  TY := GY + 64;
  RowH := 24;
  Say(C, 18, TY, '尺 寸 档', 8, CMuted);
  SayNum(C, W - 210, TY, '处 数', 8, CMuted);
  SayNum(C, W - 130, TY, '小 计', 8, CMuted);
  SayNum(C, W - 40, TY, '单 处', 8, CMuted);
  Seg(C, 16, TY + RowH - 8, W - 16, TY + RowH - 8, CRule);

  Cap[0] := '≤3 寸';
  Cap[1] := '3–6 寸';
  Cap[2] := '6–9 寸';
  Cap[3] := '>9 寸';
  for I := 0 to 3 do
    begin
      Y := TY + RowH * (I + 1);
      Say(C, 22, Y + 5, Cap[I], 9, CInk);
      SayNum(C, W - 210, Y + 5, IntToStr(R.ClassCount[I]), 9, CInk);
      SayNum(C, W - 130, Y + 5, IntToStr(R.ClassPts[I]) + ' 分', 9, CInk);
      SayNum(C, W - 40, Y + 5, IntToStr(I + 1), 9, CMuted);
      Seg(C, 16, Y + RowH - 2, W - 16, Y + RowH - 2, C_(242, 239, 232));
    end;

  Y := TY + RowH * 5 + 6;
  Seg(C, 16, Y, W - 16, Y, CInk);
  Say(C, 22, Y + 8, Format('合计 %d 处', [R.Count]), 9, CInk, True);
  SayNum(C, W - 40, Y + 8, Format('%d 分', [R.Points]), 10, CInk, True);

  { the verdict, big, because that is what the truck driver asks }
  Y := Y + 44;
  if Y + 56 < H then
    begin
      Box(C, 16, Y, W - 16, Y + 52, Pick(R.Accept, C_(237, 244, 238), C_(250, 236, 233)));
      Say(C, 30, Y + 8, R.Grade, 22, Pick(R.Accept, CGreen, CRed), True);
      if R.Accept then
        Say(C, 140, Y + 16, '收：贴 A/B/C 标签入库', 11, CInk)
      else
        Say(C, 160, Y + 16, '退回：超 C 线 ' + FormatFloat('0.00',
          R.Per100 - FbGradeC) + ' 分', 11, CRed);
      Say(C, 30, Y + 32, Format('%d 分 ／ %.1f 平方码 × 100', [R.Points, R.AreaYd2]),
        8, CMuted);
    end;

  K := Y + 62;
  if K + 16 < H then
    Say(C, 18, K, '四分制：按长度定分，每处四分封顶；分数除以面积，才敢跟客户谈等。', 8, CMuted);
end;

procedure TFabricGradeForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TFabricGradeForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawRoll(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TFabricGradeForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawGrade(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TFabricGradeForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FSel := ComboPick.ItemIndex;
  if FSel < 0 then FSel := 1;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了一卷');
end;

procedure TFabricGradeForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I, J: Integer;
  R: TRollRec;
  FileName: string;
begin
  FileName := DemoOutFile('fabric_grade', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('roll,defect,pos_m,width_in,points,class,caption');
    for I := 0 to 2 do
      begin
        R := FScene.Roll(I);
        for J := 0 to R.Count - 1 do
          Lines.Add(Format('%d,%d,%.1f,%.1f,%d,%d,%s',
            [I + 1, J + 1, R.Def[J].PosM, R.Def[J].WidthIn, R.Def[J].Pts,
             R.Def[J].AClass, R.Def[J].Caption]));
      end;
    for I := 0 to 2 do
      begin
        R := FScene.Roll(I);
        Lines.Add(Format('# roll %d points=%d area=%.2f per100=%.2f grade=%s',
          [I + 1, R.Points, R.AreaYd2, R.Per100, R.Grade]));
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TFabricGradeForm.BtnAboutClick(Sender: TObject);
var
  R: TRollRec;
begin
  R := FScene.Roll(FSel);
  ShowMessage('演示 321 ／ 纺织·布卷四分制分级' + sLineBreak + sLineBreak
    + Format('%s：%d 处疵点，%d 分；布面 %.1f 平方码，'
      + '折成每百平方码 %.2f 分，判 %s。',
      [ComboPick.Items[FSel], R.Count, R.Points, R.AreaYd2, R.Per100, R.Grade])
    + sLineBreak + sLineBreak
    + '规则不是编的：≤3 寸 1 分、3–6 寸 2 分、6–9 寸 3 分、9 寸以上 4 分，'
    + '每处四分封顶——破一米长的洞，也只扣四分，这是四分制最反直觉的一条。'
    + sLineBreak + sLineBreak
    + '面积：100 米 × 1.5 米 = 150 平方米，1 平方米 = 1.19599 平方码，'
    + '所以一卷是 179.4 平方码，得分要除以 1.794 才是每百平方码的分。'
    + sLineBreak + sLineBreak
    + '三卷的结局：一卷 A、一卷 B、一卷 40.13 分，超 C 线 0.13 分被退回——'
    + '差这么一点，整卷布就得拉回去。'
    + sLineBreak + sLineBreak
    + '自检逐条验过：三卷的处数、每处 1~4 分、四个尺寸档的定分、'
    + '四分封顶、总分等于逐处相加、面积换算、分数随疵点上升、'
    + 'A/B/拒收三种结局、拒收卷超线不到一点五、四档处数与分数各自加得回总数、'
    + '疵点都落在 0~100 米之内。');
end;

procedure TFabricGradeForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TFabricGradeForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the verdict card at box size (576x640 at the default window),
    so it can be compared with the Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(400, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(360, PaintCheck.ClientHeight);
    DrawGrade(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TFabricGradeForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TFabricGradeForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TFabricGradeForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TFabricGradeForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
