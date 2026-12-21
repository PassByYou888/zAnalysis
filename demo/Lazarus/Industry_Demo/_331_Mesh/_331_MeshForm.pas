unit _331_MeshForm;

{

  Window for demo 331 - plain-weave screen cloth (LCL).

  Ported from S:\Industry_Demo\_331_Mesh\_331_MeshForm.pas.

  A woven cloth is a grating, so the left card carries two pictures of the same
  thing: the cloth itself, and the column-mean profile underneath it - the curve
  whose repetition is the pitch.  The bracket on the profile marks one period;
  the flats on the curve are the wires.  The right card is the grade card: mesh
  count, aperture, wire, open area against the job's floor.

      header
      KPI strip (mesh / pitch / aperture / verdict)
      +--------------------------------+----------------------+
      | cloth + column-mean profile     | grade card + sweep   |
      +--------------------------------+----------------------+

  Port notes:
    * the cloth is 400x400 grey bytes; they go into a pf32bit bitmap through a
      TLazIntfImage in B,G,R,A order, because LCL has no TRGBTriple;
    * the .dfm's alLeft / alClient pair is kept and Layout only sets
      CardPhoto.Width, so the align pass and the code agree;
    * the picker index is set in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _331_MeshScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TMePx = packed record B, G, R, A: Byte; end;
  TMeRow = array[0..MeW - 1] of TMePx;
  PMeRow = ^TMeRow;

  TMeshForm = class(TForm)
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
    FScene: TMeshScene;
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
    procedure DrawCloth(const C: TCanvas; const W, H: Integer);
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
  MeshForm331: TMeshForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_331_Mesh';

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

{ Width of a string in the face and size the caller is about to use, so a label
  can be parked to the right of the caption it would otherwise sit on. }
function TextW(const C: TCanvas; const S: string; const ASize: Integer;
  const ABold: Boolean; const AFace: string = 'Microsoft YaHei UI'): Integer;
begin
  C.Font.Name := AFace;
  C.Font.Size := ASize;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  Result := C.TextWidth(S);
end;

function VerdictColor(const AIdx: Integer): TColor;
begin
  case AIdx of
    0: Result := CGreen;
    1: Result := CAmber;
  else
    Result := CRed;
  end;
end;

{ The cloth: 400x400 grey bytes become a bitmap through an intf image. }
procedure FillMe(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PMeRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> MeW) or (ABmp.Height <> MeH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(MeW, MeH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to MeH - 1 do
      begin
        Row := PMeRow(Img.GetDataLineStart(YY));
        for XX := 0 to MeW - 1 do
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

procedure TMeshForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('331 mesh');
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

  FScene := TMeshScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf32bit;
  FBmp.SetSize(MeW, MeH);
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

  Caption := '331 滤网台 — 目数是数出来的，不是问出来的';
  LblTitle.Caption := '滤 网 台';
  LblSub.Caption := '331 · 不锈钢平织网 · 横竖各扫一条平均剖面，用自相关读周期';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '网 面 与 剖 面';
  LblPhotoTag.Caption := '上：400×400 平织；下：每列均值连成的曲线，一格一格的凸起就是丝';
  LblCheckTitle.Caption := '牌 号 卡';
  LblCheckTag.Caption := '目数、孔径、丝径、开孔率 —— 一条流量线';

  LblPickCap.Caption := '牌号带';
  BtnExport.Caption := '导出牌号单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add(FScene.ProfileName(0));
  ComboPick.Items.Add(FScene.ProfileName(1));
  ComboPick.Items.Add(FScene.ProfileName(2));
end;

procedure TMeshForm.FormDestroy(Sender: TObject);
begin
  FBmp.Free;
  FScene.Free;
end;

procedure TMeshForm.BuildBitmap;
begin
  FillMe(FBmp, FScene.ImagePtr);
end;

procedure TMeshForm.FormShow(Sender: TObject);
begin
  { The picker starts on the coarse band the scene settled on, set here and not
    in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := FScene.Profile;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('先按粗滤带判一次');
end;

procedure TMeshForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TMeshForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TMeshForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，网面与剖面按新宽度重铺');
  FReady := True;
end;

procedure TMeshForm.Layout;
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
  CardPhoto.Width := W * 60 div 100;
  if CardPhoto.Width < 540 then CardPhoto.Width := 540;
  if CardPhoto.Width > W - 330 then CardPhoto.Width := W - 330;
  if CardPhoto.Width < 340 then CardPhoto.Width := 340;
end;

procedure TMeshForm.UpdateKpi;
var
  R: TMeRec;
begin
  R := FScene.Rec;
  Cap1.Caption := '目 数';
  Val1.Caption := FormatFloat('0.0', R.MeshPerInch) + ' 目';
  Det1.Caption := '每英寸 25.4 mm，0.036 mm/px';

  Cap2.Caption := '周 期';
  Val2.Caption := IntToStr(R.PitchX) + ' px';
  Det2.Caption := '自相关峰，相关 ' + FormatFloat('0.00', R.PeakRatio);

  Cap3.Caption := '孔 径';
  Val3.Caption := FormatFloat('0.000', R.ApertureMM) + ' mm';
  Det3.Caption := '丝径 ' + FormatFloat('0.0', R.WirePx)
    + ' px = ' + FormatFloat('0.000', R.WirePx * MeMMPerPx) + ' mm';

  Cap4.Caption := '判定';
  Val4.Caption := R.Verdict;
  Det4.Caption := FScene.ProfileName(FScene.Profile) + '：开孔 '
    + FormatFloat('0.0', R.OpenArea * 100) + '%';
end;

procedure TMeshForm.UpdateStatus(const ANote: string);
var
  R: TMeRec;
begin
  R := FScene.Rec;
  LblStatus.Caption := Format('周期 %d px ／ 目数 %.1f ／ 丝径 %.1f px ／ 开孔 '
    + '%.1f%% ／ 相关 %.2f ｜ %s —— %s',
    [R.PitchX, R.MeshPerInch, R.WirePx, R.OpenArea * 100, R.PeakRatio,
     R.Verdict, ANote]);
end;

{ -------------------------------------------------------------- cloth+curve }

procedure TMeshForm.DrawCloth(const C: TCanvas; const W, H: Integer);
var
  SW, SH, X0, Y0, PlotY, PlotH, X, Px, Py, K, Bx: Integer;
  V, Sc, MinP, MaxP: Double;
  R: TMeRec;
  ClothCap, ProfCap: string;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;

  { the square has to leave room for the profile, so it is sized from what is
    left rather than from a fixed share of the card }
  SH := W - 28;
  if SH > Round((H - 70) * 0.58) then SH := Round((H - 70) * 0.58);
  SW := SH;
  if (SW < 80) or (SH < 80) then Exit;
  PlotH := H - (24 + SH + 26) - 26;
  if PlotH < 34 then Exit;
  X0 := 14;
  Y0 := 24;
  C.StretchDraw(Rect(X0, Y0, X0 + SW, Y0 + SH), FBmp);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(X0 - 1, Y0 - 1, X0 + SW + 1, Y0 + SH + 1);

  { one period bracketed on the cloth itself }
  Sc := SW / MeW;
  Seg(C, X0, Y0 - 6, X0 + Round(R.PitchX * Sc), Y0 - 6, CBlue, 2);
  Seg(C, X0, Y0 - 10, X0, Y0 - 2, CBlue, 1);
  Seg(C, X0 + Round(R.PitchX * Sc), Y0 - 10,
    X0 + Round(R.PitchX * Sc), Y0 - 2, CBlue, 1);

  { Deliberate deviation #3: the source parks this label four pixels right of
    the bracket, which puts it on top of the caption at y = 6 - unreadable in
    both builds.  Here the caption is drawn first and the period label is placed
    after its measured width, so the row reads left to right. }
  ClothCap := '平织 400×400，一格 = 一根丝 + 一个孔';
  Say(C, X0, 6, ClothCap, 8, CMuted);
  Say(C, X0 + TextW(C, ClothCap, 8, False) + 10, 6,
    IntToStr(R.PitchX) + ' px 一格', 7, CBlue, True);

  { the profile: this is what the autocorrelation eats }
  PlotY := Y0 + SH + 26;
  if PlotY + PlotH > H - 18 then Exit;
  ProfCap := '每列均值剖面（起伏的周期就是目数）';
  Say(C, X0, PlotY - 16, ProfCap, 8, CInk, True);

  MinP := 1e9;
  MaxP := -1e9;
  for X := 0 to MeW - 1 do
    begin
      V := FScene.ProfileAt(X);
      if V < MinP then MinP := V;
      if V > MaxP then MaxP := V;
    end;
  if MaxP - MinP < 1 then MaxP := MinP + 1;
  Box(C, X0, PlotY, X0 + SW, PlotY + PlotH, C_(247, 247, 244));

  C.Pen.Color := CBlue;
  C.Pen.Width := 1;
  for X := 0 to SW - 1 do
    begin
      K := Round(X * MeW / SW);
      if K > MeW - 1 then K := MeW - 1;
      Px := X0 + X;
      Py := PlotY + PlotH - 3 - Round((PlotH - 6) * (FScene.ProfileAt(K) - MinP)
        / (MaxP - MinP));
      if X = 0 then C.MoveTo(Px, Py) else C.LineTo(Px, Py);
    end;

  { mid level and the wire flats }
  Seg(C, X0, PlotY + PlotH div 2, X0 + SW, PlotY + PlotH div 2, C_(200, 200, 194));
  Bx := X0 + Round(R.PitchX * 0.5 * Sc);
  Seg(C, Bx, PlotY, Bx, PlotY + PlotH, CRed, 2);
  { same deviation as the cloth caption: the half period sits after the title,
    not on top of it }
  Say(C, X0 + TextW(C, ProfCap, 8, True) + 10, PlotY - 16, '半个周期', 7, CRed);
  Say(C, X0, PlotY + PlotH + 3, Format('剖面 %d 个样本 = %d 列，丝 %.1f px，'
    + '开孔 %.1f px', [MeW, MeW, R.WirePx, R.PitchX - R.WirePx]), 8, CMuted);
end;

{ ------------------------------------------------------------------ grade }

procedure TMeshForm.DrawGrade(const C: TCanvas; const W, H: Integer);
var
  R: TMeRec;
  Y, BarW, Fill, SpecX, K, Px, Py, ChartH, ChartX, ChartW: Integer;
  Lo, Hi: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;

  Say(C, 16, 10, '牌 号 卡', 9, CInk, True);
  Seg(C, 14, 28, W - 14, 28, CRule);

  Say(C, 16, 34, FormatFloat('0.0', R.MeshPerInch), 30,
    VerdictColor(R.VerdictIdx), True);
  Say(C, 70, 46, '目', 11, CMuted);
  SayNum(C, W - 16, 40, FormatFloat('0.000', R.ApertureMM) + ' mm 孔径', 9, CInk);

  Y := 84;
  Say(C, 16, Y, '丝径', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0.0', R.WirePx) + ' px ／ '
    + FormatFloat('0.000', R.WirePx * MeMMPerPx) + ' mm', 9, CInk);
  Y := Y + 18;
  Say(C, 16, Y, '周期', 8, CMuted);
  SayNum(C, W - 16, Y, IntToStr(R.PitchX) + ' px ／ '
    + FormatFloat('0.000', R.PitchX * MeMMPerPx) + ' mm', 9, CInk);

  { open area bar, with the job floor marked }
  Y := Y + 24;
  Say(C, 16, Y, '开 孔 率', 9, CInk, True);
  Y := Y + 18;
  BarW := W - 32;
  Fill := Round(BarW * R.OpenArea);
  if Fill < 0 then Fill := 0;
  if Fill > BarW then Fill := BarW;
  Box(C, 16, Y, 16 + BarW, Y + 16, C_(238, 238, 233));
  Box(C, 16, Y, 16 + Fill, Y + 16, Pick(R.OpenArea >= 0.30, CGreen, CAmber));
  SpecX := 16 + Round(BarW * 0.30);
  Seg(C, SpecX, Y - 4, SpecX, Y + 20, CInk, 2);
  Say(C, SpecX + 3, Y + 20, '流量底线 30%', 7, CInk);
  SayNum(C, 16 + BarW, Y + 20, FormatFloat('0.0', R.OpenArea * 100) + '%', 8, CInk);

  Y := Y + 40;
  Box(C, 14, Y, W - 14, Y + 34,
    Pick(R.VerdictIdx = 0, C_(236, 245, 239),
      Pick(R.VerdictIdx = 1, C_(250, 246, 232), C_(251, 235, 232))));
  Say(C, 24, Y + 8, R.Verdict, 12, VerdictColor(R.VerdictIdx), True);
  Y := Y + 44;

  { pitch sweep: a step curve, because the pitch is an integer }
  ChartH := 44;
  if Y + ChartH + 34 > H then Exit;
  Say(C, 16, Y, '切 点 扫 一 遍（纵轴读出的周期，px）', 8, CInk, True);
  ChartX := 16;
  ChartW := W - 32;
  Y := Y + 16;
  Box(C, ChartX, Y, ChartX + ChartW, Y + ChartH, C_(247, 247, 244));
  Lo := 1000;
  Hi := 0;
  for K := 0 to MeSweepN - 1 do
    begin
      if FScene.SweepP(K) < Lo then Lo := FScene.SweepP(K);
      if FScene.SweepP(K) > Hi then Hi := FScene.SweepP(K);
    end;
  if Hi - Lo < 4 then
    begin
      Lo := Lo - 2;
      Hi := Hi + 2;
    end;
  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  for K := 0 to MeSweepN - 1 do
    begin
      Px := ChartX + 4 + Round((ChartW - 8) * K / (MeSweepN - 1));
      Py := Y + ChartH - 4 - Round((ChartH - 8) * (FScene.SweepP(K) - Lo)
        / (Hi - Lo));
      if K = 0 then C.MoveTo(Px, Py) else C.LineTo(Px, Py);
    end;
  C.Pen.Width := 1;
  for K := 0 to MeSweepN - 1 do
    begin
      Px := ChartX + 4 + Round((ChartW - 8) * K / (MeSweepN - 1));
      Py := Y + ChartH - 4 - Round((ChartH - 8) * (FScene.SweepP(K) - Lo)
        / (Hi - Lo));
      Seg(C, Px - 2, Py, Px + 2, Py, CRed, 2);
    end;
  Say(C, ChartX + 4, Y + ChartH + 2, FormatFloat('0', FScene.SweepT(0)), 7, CMuted);
  SayNum(C, ChartX + ChartW, Y + ChartH + 2,
    FormatFloat('0', FScene.SweepT(MeSweepN - 1)), 7, CMuted);
  Say(C, 16, Y + ChartH + 16, '周期是整数，曲线只在格点上跳；说明读的是织法。',
    8, CMuted);
end;

procedure TMeshForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TMeshForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawCloth(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TMeshForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawGrade(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TMeshForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetProfile(ComboPick.ItemIndex);
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了牌号带，同一张网另一个结论');
end;

procedure TMeshForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R: TMeRec;
  FileName: string;
begin
  FileName := DemoOutFile('mesh_grade', '.csv');
  R := FScene.Rec;
  Lines := TStringList.Create;
  try
    Lines.Add('pitch_px,mesh_per_inch,wire_px,open_area,aperture_mm,'
      + 'peak_corr,threshold,profile,verdict');
    Lines.Add(Format('%d,%.3f,%.2f,%.4f,%.4f,%.4f,%.1f,%s,%s',
      [R.PitchX, R.MeshPerInch, R.WirePx, R.OpenArea, R.ApertureMM,
       R.PeakRatio, R.Threshold, FScene.ProfileName(FScene.Profile), R.Verdict]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TMeshForm.BtnAboutClick(Sender: TObject);
var
  R: TMeRec;
begin
  R := FScene.Rec;
  ShowMessage('演示 331 ／ 不锈钢平织网·目数与开孔率' + sLineBreak + sLineBreak
    + Format('周期 %d px、丝径 %.1f px、孔径 %.3f mm，目数 %.1f，开孔 %.1f%%；'
      + '自相关峰 %.2f。', [R.PitchX, R.WirePx, R.ApertureMM, R.MeshPerInch,
      R.OpenArea * 100, R.PeakRatio])
    + sLineBreak + sLineBreak
    + '为什么不用数丝：丝有粗细、有反光，边缘一抖就多一根少一根。'
    + '先按列求均值，得到一条起伏曲线，再做自相关——'
    + '曲线跟自己错开一个周期时最像，那个位移就是周期。'
    + sLineBreak + sLineBreak
    + '丝径取剖面上高于中位线的连续长度：中位线由剖面自己的最高和最低'
    + '算出来，所以阈值动一动，丝径也不会跟着跑。'
    + sLineBreak + sLineBreak
    + '0.036 mm/px 是写死的：图上没有比例尺，与其把它藏起来，'
    + '不如写在界面上。要换算更准，换一支带尺的镜头重拍。');
end;

procedure TMeshForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TMeshForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the grade card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel.  The height floor is 400 here, not 420
    as in the other demos - that is what the source asks for. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(400, PaintCheck.ClientHeight);
    DrawGrade(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TMeshForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TMeshForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TMeshForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TMeshForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
