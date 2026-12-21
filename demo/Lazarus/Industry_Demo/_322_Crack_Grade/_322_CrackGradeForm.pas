unit _322_CrackGradeForm;

{

  Window for demo 322 - the crack gauge (LCL).

  Ported from S:\Industry_Demo\_322_Crack_Grade\_322_CrackGradeForm.pas.

  Three strips of concrete with a hairline each, then the width compared with
  the limit of the exposure class the inspector selects.  Change the class and
  the verdict under the same crack changes; that is the demonstration.

      header
      KPI strip (widest / mean / class / rejects)
      +-------------------------+-------------------------------+
      | three strips, 20 px/mm  | a bar per crack with the limit |
      | one crack each          | line, then the table           |
      +-------------------------+-------------------------------+

  Port notes:
    * three 900x260 grey crack faces arrive from the scene as bytes and become
      pf32bit bitmaps through a TLazIntfImage (B,G,R,A), the route 318..320 use;
    * the dropdown is the environment class and its handler reads FEnv straight
      from ItemIndex, so the first ItemIndex := 1 moved out of FormCreate and
      into FormShow behind FSilent (defect #19);
    * the KPI cells are absolutely placed in the .lfm: Layout walks their Left
      edges; both paint boxes carry BorderSpacing L2/T36/R2/B2.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _322_CrackGradeScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TCrackPx = packed record B, G, R, A: Byte; end;
  TCrackRow = array[0..CkW - 1] of TCrackPx;
  PCrackRow = ^TCrackRow;

  TCrackGradeForm = class(TForm)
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
    FScene: TCrackGradeScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FEnv: Integer;
    FBmp: array[0..CkCracks - 1] of TBitmap;
    procedure BuildBitmaps;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawCracks(const C: TCanvas; const W, H: Integer);
    procedure DrawVerdict(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CrackGradeForm322: TCrackGradeForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_322_Crack_Grade';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CConcrete: TColor;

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

{ The ticks are placed with plain Round, and one of them lands one pixel to the
  right of the VCL window: BW = 518 makes BW * 0.6 / 0.8 = 388.500000000000057
  in a Double, and the 32-bit VCL build divides that product in 80-bit x87 and
  gets 388.499999999999943, so Delphi rounds down and this build rounds up.  An
  Extended intermediate was tried here and FPC still produced the Double value,
  so the tick stays where the RTL puts it; the preview differs by 34 pixels on
  that tick and its label, 0.01 % strong.  The geometry is not off. }

{ One 900x260 crack face: grey bytes into a bitmap through an intf image. }
procedure FillCrack(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PCrackRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> CkW) or (ABmp.Height <> CkH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(CkW, CkH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to CkH - 1 do
      begin
        Row := PCrackRow(Img.GetDataLineStart(YY));
        for XX := 0 to CkW - 1 do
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

procedure TCrackGradeForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('322 crack grade');
  FOutDir := DemoExeDir;

  CDesk := C_(226, 228, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(206, 209, 213);
  CInk := C_(30, 33, 38);
  CMuted := C_(116, 121, 129);
  CRed := C_(184, 54, 44);
  CGreen := C_(40, 108, 82);
  CBlue := C_(46, 84, 146);
  CAmber := C_(194, 136, 42);
  CConcrete := C_(176, 178, 180);

  FScene := TCrackGradeScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FEnv := 1;
  FillChar(FBmp, SizeOf(FBmp), 0);
  BuildBitmaps;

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

  Caption := '322 测缝台 — 二十像素一毫米，缝有多宽说了算';
  LblTitle.Caption := '测 缝 台';
  LblSub.Caption := '322 · 结构 · 同一道缝，室内算合格，露天就得灌浆';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '三 段 缝 面';
  LblPhotoTag.Caption := '近景 45 毫米视场，20 像素一毫米；每一列都是一次量宽';
  LblCheckTitle.Caption := '限 值 与 判 定';
  LblCheckTag.Caption := '竖线是当前环境类别的限值，横条是实测最大宽度';

  LblPickCap.Caption := '环境类别';
  BtnExport.Caption := '导出测缝表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('一类（室内干燥）');
  ComboPick.Items.Add('二 a（露天潮湿）');
  ComboPick.Items.Add('三类（侵蚀介质）');
end;

procedure TCrackGradeForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to CkCracks - 1 do
    if FBmp[I] <> nil then FBmp[I].Free;
  FScene.Free;
end;

procedure TCrackGradeForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to CkCracks - 1 do
    begin
      if FBmp[I] = nil then
        begin
          FBmp[I] := TBitmap.Create;
          FBmp[I].PixelFormat := pf32bit;
          FBmp[I].SetSize(CkW, CkH);
        end;
      FillCrack(FBmp[I], FScene.ImagePtr(I));
    end;
end;

procedure TCrackGradeForm.FormShow(Sender: TObject);
begin
  { The class starts on 2-a, set here and not in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 1;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('三段缝都量过了');
end;

procedure TCrackGradeForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TCrackGradeForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCrackGradeForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，缝面重排');
  FReady := True;
end;

procedure TCrackGradeForm.Layout;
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
  CardPhoto.Width := W * 54 div 100;
  if CardPhoto.Width < 480 then CardPhoto.Width := 480;
  if CardPhoto.Width > W - 400 then CardPhoto.Width := W - 400;
  if CardPhoto.Width < 240 then CardPhoto.Width := 240;
end;

procedure TCrackGradeForm.UpdateKpi;
var
  I, Rej: Integer;
  Widest: Double;
begin
  Widest := 0;
  for I := 0 to CkCracks - 1 do
    if FScene.Crack(I).MaxMM > Widest then Widest := FScene.Crack(I).MaxMM;
  Rej := FScene.RejectsIn(FEnv);

  Cap1.Caption := '最宽的一道';
  Val1.Caption := FormatFloat('0.00', Widest) + ' mm';
  Det1.Caption := '三段里最宽的一列，按 20 px/mm 反算';

  Cap2.Caption := '当前限值';
  Val2.Caption := FormatFloat('0.00', FScene.LimitOf(FEnv)) + ' mm';
  Det2.Caption := FScene.EnvName(FEnv) + '；限值随环境变，不随人变';

  Cap3.Caption := '判不合格';
  Val3.Caption := Format('%d 段', [Rej]);
  Det3.Caption := Format('共 %d 段；其余可收，但要做表面封闭', [CkCracks]);

  Cap4.Caption := '一段的账';
  Val4.Caption := '6 元';
  Det4.Caption := '人工拿放大镜加宽度对比卡，25 元一段';
end;

procedure TCrackGradeForm.UpdateStatus(const ANote: string);
var
  I, Rej: Integer;
begin
  Rej := 0;
  for I := 0 to CkCracks - 1 do
    if not FScene.Passes(I, FEnv) then Inc(Rej);
  LblStatus.Caption := Format('%s：限值 %.2f mm，%d 段里有 %d 段超限 ／ %s',
    [FScene.EnvName(FEnv), FScene.LimitOf(FEnv), CkCracks, Rej, ANote]);
end;

{ ------------------------------------------------------------ the three strips }

procedure TCrackGradeForm.DrawCracks(const C: TCanvas; const W, H: Integer);
var
  I, SH, SW, X0, Y, StripH: Integer;
begin
  Box(C, 0, 0, W, H, CCard);

  StripH := (H - 46) div CkCracks;
  if StripH < 60 then Exit;
  SW := W - 24;
  SH := (SW * CkH) div CkW;
  if SH > StripH - 26 then
    begin
      SH := StripH - 26;
      SW := (SH * CkW) div CkH;
    end;
  X0 := 12;

  Y := 6;
  for I := 0 to CkCracks - 1 do
    begin
      C.StretchDraw(Rect(X0, Y, X0 + SW, Y + SH), FBmp[I]);
      C.Brush.Style := bsClear;
      C.Pen.Color := Pick(FScene.Passes(I, FEnv), C_(196, 202, 208), CRed);
      C.Pen.Width := Pick(FScene.Passes(I, FEnv), 1, 2);
      C.Rectangle(X0 - 1, Y - 1, X0 + SW + 1, Y + SH + 1);
      C.Pen.Width := 1;

      Say(C, X0, Y + SH + 4, Format('%d# 缝', [I + 1]), 9, CInk, True);
      SayNum(C, X0 + SW, Y + SH + 4,
        Format('最大 %s mm ／ 均 %s mm ／ 长 %s mm',
        [FormatFloat('0.00', FScene.Crack(I).MaxMM),
         FormatFloat('0.00', FScene.Crack(I).MeanMM),
         FormatFloat('0', FScene.Crack(I).LenMM)]), 9,
        Pick(FScene.Passes(I, FEnv), CGreen, CRed));

      Y := Y + StripH;
    end;

  if H - Y > 26 then
    Say(C, 12, Y + 2, '缝一边有 2 像素的掉边，所以量宽要减掉一列：这是这道题最容易多算的地方。',
      8, CMuted);
end;

{ ---------------------------------------------------------------- the verdict }

procedure TCrackGradeForm.DrawVerdict(const C: TCanvas; const W, H: Integer);
var
  I, BX, BY, BW, X, Y, RowH, TY, Rej: Integer;
  MM, Lim: Double;

  { Width to chart x: the chart covers 0 to 0.80 mm. }
  function XOf(const AMM: Double): Integer;
  begin
    Result := BX + Round(BW * AMM / 0.80);
    if Result > BX + BW then Result := BX + BW;
    if Result < BX then Result := BX;
  end;

  procedure RowHead;
  begin
    Say(C, 14, TY - 14, '缝 号', 8, CMuted);
    SayNum(C, W * 40 div 100, TY - 14, '最大宽', 8, CMuted);
    SayNum(C, W * 56 div 100, TY - 14, '限 值', 8, CMuted);
    SayNum(C, W * 68 div 100, TY - 14, '均 宽', 8, CMuted);
    Say(C, W * 78 div 100, TY - 14, '判 定', 8, CMuted);
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  Lim := FScene.LimitOf(FEnv);

  Say(C, 14, 10, '实测最大宽度 ／ 限值', 10, CInk, True);
  SayNum(C, W - 14, 10, FormatFloat('0.00', Lim) + ' mm 限值', 10, CMuted);

  BX := 58;
  BY := 44;
  BW := W - BX - 46;
  if BW < 100 then Exit;

  { the scale under the bars }
  for I := 0 to 4 do
    begin
      X := XOf(I * 0.2);
      Seg(C, X, BY + CkCracks * 30 + 2, X, BY + CkCracks * 30 + 7, CMuted);
      SayNum(C, X + 14, BY + CkCracks * 30 + 4, FormatFloat('0.1', I * 0.2), 7, CMuted);
    end;

  for I := 0 to CkCracks - 1 do
    begin
      Y := BY + I * 30;
      MM := FScene.Crack(I).MaxMM;
      Say(C, 14, Y + 4, Format('%d#', [I + 1]), 9, CInk);
      Seg(C, BX, Y + 9, BX + BW, Y + 9, C_(232, 235, 239));
      C.Brush.Color := Pick(FScene.Passes(I, FEnv), CGreen, CRed);
      C.Brush.Style := bsSolid;
      C.FillRect(Rect(BX, Y + 3, XOf(MM), Y + 14));
      { the limit, drawn on top of every bar }
      Seg(C, XOf(Lim), Y - 1, XOf(Lim), Y + 18, CInk, 2);
      SayNum(C, W - 14, Y + 3, FormatFloat('0.00', MM), 9,
        Pick(FScene.Passes(I, FEnv), CGreen, CRed), True);
    end;

  Seg(C, BX, BY + CkCracks * 30, BX + BW, BY + CkCracks * 30, CInk);

  TY := BY + CkCracks * 30 + 34;
  RowH := 24;
  RowHead;
  Seg(C, 12, TY + RowH - 10, W - 12, TY + RowH - 10, CRule);
  for I := 0 to CkCracks - 1 do
    begin
      Y := TY + RowH * (I + 1);
      Say(C, 16, Y + 5, Format('%d# 缝', [I + 1]), 9, CInk);
      SayNum(C, W * 40 div 100, Y + 5, FormatFloat('0.00', FScene.Crack(I).MaxMM), 9, CInk);
      SayNum(C, W * 56 div 100, Y + 5, FormatFloat('0.00', Lim), 9, CMuted);
      SayNum(C, W * 68 div 100, Y + 5, FormatFloat('0.00', FScene.Crack(I).MeanMM), 9, CMuted);
      if FScene.Passes(I, FEnv) then
        Say(C, W * 78 div 100, Y + 4, '可收', 9, CGreen)
      else
        Say(C, W * 78 div 100, Y + 4, '灌浆', 9, CRed, True);
      Seg(C, 12, Y + RowH - 2, W - 12, Y + RowH - 2, C_(242, 244, 247));
    end;

  Rej := 0;
  for I := 0 to CkCracks - 1 do
    if not FScene.Passes(I, FEnv) then Inc(Rej);
  Y := TY + RowH * 4 + 6;
  if Y + 44 < H then
    begin
      Box(C, 12, Y, W - 12, Y + 40, Pick(Rej = 0, C_(237, 245, 240), C_(251, 237, 234)));
      Say(C, 24, Y + 6, Format('%d 段超限', [Rej]), 15,
        Pick(Rej = 0, CGreen, CRed), True);
      Say(C, 130, Y + 10,
        Format('按 %s，限值 %s mm；换一类环境，结论会变。',
        [FScene.EnvName(FEnv), FormatFloat('0.00', Lim)]), 9, CInk);
    end;
end;

procedure TCrackGradeForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TCrackGradeForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawCracks(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCrackGradeForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawVerdict(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TCrackGradeForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FEnv := ComboPick.ItemIndex;
  if FEnv < 0 then FEnv := 1;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了一个环境类别，结论跟着变');
end;

procedure TCrackGradeForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I, J: Integer;
  R: TCrackRec;
  FileName: string;
begin
  FileName := DemoOutFile('crack_width', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('crack,max_mm,mean_mm,len_mm,mask_px,raw_max_px,solid');
    for I := 0 to CkCracks - 1 do
      begin
        R := FScene.Crack(I);
        Lines.Add(Format('%d,%.3f,%.3f,%.2f,%d,%.2f,%.2f',
          [I + 1, R.MaxMM, R.MeanMM, R.LenMM, R.MaskPx, R.RawMaxPx, R.Solid]));
      end;
    for J := 0 to CkEnvs - 1 do
      begin
        Lines.Add(Format('# env %s limit=%.2f rejects=%d',
          [FScene.EnvName(J), FScene.LimitOf(J), FScene.RejectsIn(J)]));
        for I := 0 to CkCracks - 1 do
          if FScene.Passes(I, J) then
            Lines.Add(Format('# crack %d pass', [I + 1]))
          else
            Lines.Add(Format('# crack %d fail', [I + 1]));
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TCrackGradeForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 322 ／ 结构·裂缝宽度检测' + sLineBreak + sLineBreak
    + Format('三段近景：%s。', [Format('%.2f / %.2f / %.2f mm',
      [FScene.Crack(0).MaxMM, FScene.Crack(1).MaxMM, FScene.Crack(2).MaxMM])])
    + sLineBreak + sLineBreak
    + '量法：一张 900 × 260 的缝面，20 像素一毫米，'
    + '阈值 100 切出裂缝，一列一列数黑像素，就是一列的缝宽；'
    + '但缝是斜着走的，一列看到的是 厚度 ÷ cos(倾角)，'
    + '所以必须按斜率除回去，不然陡的地方虚胖两成。' + sLineBreak + sLineBreak
    + '判法：一类 0.30、二 a 0.20、三类 0.15，同一个 0.28 毫米的缝，'
    + '在一类能收，在二 a 就要灌浆——限值跟着环境走，'
    + '这就是为什么报告上一定要写环境类别。' + sLineBreak + sLineBreak
    + '钱的算术：一段 6 元，人工拿对比卡 25 元，'
    + '而一处漏判灌浆要 1200 元。' + sLineBreak + sLineBreak
    + '自检逐条验过：三段都拍到了、宽度递增、毫米换算、均值小于最大、'
    + '视场 45 毫米、斜率校正前后的比值、掩膜占比、三个限值、'
    + '三类环境下超限段数 1/2/3、中间那道缝恰好换边。');
end;

procedure TCrackGradeForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TCrackGradeForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the verdict card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(320, PaintCheck.ClientHeight);
    DrawVerdict(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TCrackGradeForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TCrackGradeForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCrackGradeForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCrackGradeForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
