unit _353_MeshForm;

{

  Window for demo 353 - the woven wire mesh (LCL).

  Ported from S:\Industry_Demo\_353_Mesh\_353_MeshForm.pas (VCL).

  Left card is the real photograph with one dot per hole and one green square
  that is exactly one pitch wide, plus a ruler strip under it that repeats the
  pitch: the number 33.9 px stops being a number and becomes a distance you can
  see.  The picker swaps the photograph for the mask and for the distance map C
  reads its radius from.

  Right card is a strip plot: three readings of the same opening laid on one
  0..100 % axis with the 12 % gate drawn behind them, then the two curves that
  produced B's answer (column profile, autocorrelation), then the three yearly
  bills as bars split into what the money is spent on.

      header
      KPI (holes / pitch / opening / money)
      +------------------------+----------------------------+
      | photo + pitch square   | three readings on one axis |
      | + ruler strip          | profile, autocorrelation   |
      |                        | three bills, pick          |
      +------------------------+----------------------------+
      bottom: picker (photo / mask / distance), export, about

  Port notes:
    * the photo is decoded with fcl-image into a 24 bit bitmap and the file is
      sniffed by magic bytes, because the reference image is a JPEG under a
      .png name (see the scene unit);
    * `L`/`T` became `PicLeft`/`PicTop` and the right edge of the axis became
      `AxisR`, because a local called `Top` compiles as the form's property and
      one called `R` shadows nothing but reads badly (recorded since 345);
    * the picker's index is set in FormShow behind FSilent (defect #19);
    * the export goes through `DemoWriteCsv`, the window capture through the
      host `CaptureForm`;
    * the preview is the LEFT card (DrawMesh) at 560 x 400 minimum, which is
      what the source asks for.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _353_MeshScene;

type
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
    FPhoto: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPhoto;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawMesh(const C: TCanvas; const W, H: Integer);
    procedure DrawReadings(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  MeshForm353: TMeshForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_353_Mesh';
  GatePct = 12.0;   { the plant's minimum clear opening for this duty }

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CPaie: TColor;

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

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1;
  const ADash: Boolean = False);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  if ADash then C.Pen.Style := psDash else C.Pen.Style := psSolid;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Style := psSolid;
  C.Pen.Width := 1;
end;

procedure Dot(const C: TCanvas; const X, Y, R: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Brush.Style := bsClear;
end;

procedure RingDot(const C: TCanvas; const X, Y, R: Integer;
  const AEdge, AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AEdge;
  C.Pen.Width := 2;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Pen.Width := 1;
  C.Brush.Style := bsClear;
end;

{ The sample lives beside the exe under the exe's own prefix, in the order the
  source scene uses.  This unit sniffs it by content as well, because the
  reference image is a JPEG payload named .png. }
function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_mesh_open', '.png');
  C[1] := DemoOutFile('photos_mesh', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

function SniffPng(const AFileName: string): Boolean;
var
  F: TFileStream;
  Sig: array [0 .. 3] of Byte;
  Got: Integer;
begin
  Result := False;
  if not FileExists(AFileName) then Exit;
  F := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
  try
    Got := F.Read(Sig, 4);
    Result := (Got = 4) and (Sig[0] = $89) and (Sig[1] = $50) and (Sig[2] = $4E)
      and (Sig[3] = $47);
  finally
    F.Free;
  end;
end;

procedure TMeshForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('353 woven mesh, three readings');

  CDesk := C_(236, 236, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 212, 206);
  CInk := C_(32, 34, 32);
  CMuted := C_(116, 118, 112);
  CRed := C_(172, 52, 44);
  CGreen := C_(30, 108, 72);
  CBlue := C_(38, 76, 130);
  CAmber := C_(184, 126, 24);
  CPaie := C_(232, 244, 236);   { the pass zone, very pale green }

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

  Caption := '353 矿筛网 — 开孔率到底是多少，三种量法吵给你听';
  LblTitle.Caption := '筛 网 的 孔 有 多 大，谁 说 了 算';
  LblSub.Caption := '353 · 实拍编织网 · 数孔 / 列投影自相关 / 距离变换：同一张网，三个读数，一本账';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '一 个 孔 一 个 点';
  LblPhotoTag.Caption := '绿框＝一格孔距，下方尺子把它重复';
  LblCheckTitle.Caption := '三 个 读 数，一 条 门 线';
  LblCheckTag.Caption := '66 ／ 70 ／ 18：差 48 个点，差的是阴影不是噪声';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出逐孔';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('照片 + 孔心');
  ComboPick.Items.Add('孔掩膜');
  ComboPick.Items.Add('距离图（内切半径）');

  FPhoto := Graphics.TBitmap.Create;

  FScene := TMeshScene.Create;
  try
    FScene.Prepare;
    LoadPhoto;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TMeshForm.LoadPhoto;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  Row: PByteArray;
  X, Y, W, H: Integer;
  Fn: string;
begin
  Fn := SamplePath;
  if not FileExists(Fn) then Exit;
  Img := TFPMemoryImage.Create(0, 0);
  try
    if SniffPng(Fn) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(Fn, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(Fn, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    W := Img.Width;
    H := Img.Height;
    if (W <= 0) or (H <= 0) then Exit;
    FPhoto.PixelFormat := pf24bit;
    FPhoto.SetSize(W, H);
    for Y := 0 to H - 1 do
      begin
        Row := PByteArray(FPhoto.ScanLine[Y]);
        for X := 0 to W - 1 do
          begin
            Col := Img.Colors[X, Y];
            Row^[X * 3] := Byte(Col.Blue shr 8);
            Row^[X * 3 + 1] := Byte(Col.Green shr 8);
            Row^[X * 3 + 2] := Byte(Col.Red shr 8);
          end;
      end;
  finally
    Img.Free;
  end;
end;

procedure TMeshForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPhoto.Free;
end;

procedure TMeshForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is the photograph, the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看孔距，再看三个读数，最后看账');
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
  if FReady then UpdateStatus('窗口变了，水平轴按新宽度重算');
  FReady := True;
end;

procedure TMeshForm.Layout;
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
  Cell2.Left := Cell1.Left + W;
  Cell3.Left := Cell2.Left + W;
  Cell4.Left := Cell3.Left + W;

  { the photograph is square, so this card only needs 44 % - the readings want
    the rest, and the axis they share is the widest thing in the window }
  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 44 div 100;
  if CardPhoto.Width < 420 then CardPhoto.Width := 420;
  if CardPhoto.Width > W - 420 then CardPhoto.Width := W - 420;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TMeshForm.UpdateKpi;
var
  S: TMeshScene;
  B: Integer;
begin
  S := FScene;
  Cap1.Caption := '孔 数';
  Val1.Caption := IntToStr(S.HoleCount) + ' 个';
  Det1.Caption := '面积 ≥200 px 的连通域';

  Cap2.Caption := '孔 距';
  Val2.Caption := FormatFloat('0.0', S.Pitch) + ' px';
  Det2.Caption := Format('最近邻中位；自相关说 lag %d', [S.Lag]);

  Cap3.Caption := '开 孔 率';
  Val3.Caption := FormatFloat('0.0', S.OpenA) + '%';
  Det3.Caption := Format('B 说 %.1f，C 说 %.1f', [S.OpenB, S.OpenC]);

  B := S.BestRoute;
  Cap4.Caption := '换 掉 数 孔 那 条';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('%s 路线 %.0f 元/张，现状 A 是 %.0f',
    [S.RouteAt(B).Key, S.RouteAt(B).Money / S.Screens,
    S.RouteAt(0).Money / S.Screens]);
end;

procedure TMeshForm.UpdateStatus(const ANote: string);
var
  S: TMeshScene;
begin
  S := FScene;
  LblStatus.Caption := Format('%d 孔 ／ 孔距 %.1f px ／ 开孔 A %.1f B %.1f C %.1f ／ lag %d corr %.2f ／ %s',
    [S.HoleCount, S.Pitch, S.OpenA, S.OpenB, S.OpenC, S.Lag, S.Corr, ANote]);
end;

{ ------------------------------------------------------------- left card }
procedure TMeshForm.DrawMesh(const C: TCanvas; const W, H: Integer);
var
  S: TMeshScene;
  I, N, PicLeft, PicTop, AW, AH, CX, CY, CellR: Integer;
  Sc, Sx, Sy, Step: Double;
  H1: TMeshHole;
  Src: Graphics.TBitmap;
  TickX, TickI: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '照片上的孔：一个点一个孔，绿框是一格', 10, CInk, True);
  Say(C, 14, 24, Format('%dx%d，Otsu %d，暗侧 %.1f%%（这就是 A 的开孔率）',
    [S.W, S.H, S.Level, S.OpenA]), 9, CMuted);

  PicLeft := 14;
  PicTop := 46;
  AW := W - 28;
  AH := H - PicTop - 76;
  if AH < 140 then AH := 140;

  if FMode = 0 then Src := FPhoto
  else if FMode = 1 then Src := S.MaskBitmap
  else Src := S.DistBitmap;

  if (Src <> nil) and (Src.Width > 0) and (Src.Height > 0) then
    begin
      if AW / Src.Width < AH / Src.Height then Sc := AW / Src.Width
      else Sc := AH / Src.Height;
      AW := Round(Src.Width * Sc);
      AH := Round(Src.Height * Sc);
      C.Brush.Style := bsSolid;
      C.StretchDraw(Rect(PicLeft, PicTop, PicLeft + AW, PicTop + AH), Src);
      C.Brush.Style := bsClear;
      C.Pen.Color := CMuted;
      C.Rectangle(PicLeft, PicTop, PicLeft + AW, PicTop + AH);
      C.Pen.Width := 1;
    end
  else
    begin
      Box(C, PicLeft, PicTop, PicLeft + AW, PicTop + AH, C_(240, 240, 236));
      Say(C, PicLeft + 12, PicTop + 12, '图片没加载进来', 11, CRed, True);
    end;

  Sx := AW / Math.Max(1, S.W);
  Sy := AH / Math.Max(1, S.H);
  N := S.HoleCount;
  for I := 0 to N - 1 do
    begin
      H1 := S.HoleAt(I);
      CX := PicLeft + Round(H1.Cx * Sx);
      CY := PicTop + Round(H1.Cy * Sy);
      if FMode = 0 then
        begin
          RingDot(C, CX, CY, 3, C_(255, 255, 255), C_(20, 20, 20));
          RingDot(C, CX, CY, 2, C_(255, 220, 120), C_(255, 220, 120));
        end
      else if FMode = 1 then
        Dot(C, CX, CY, 2, CAmber)
      else
        Dot(C, CX, CY, 2, CBlue);
    end;

  { one cell of the weave, drawn as a square of side = pitch }
  if (N > 0) and (FMode = 0) then
    begin
      H1 := S.HoleAt(N div 2);
      CX := PicLeft + Round(H1.Cx * Sx);
      CY := PicTop + Round(H1.Cy * Sy);
      CellR := Round(S.Pitch * (Sx + Sy) / 2);
      C.Brush.Style := bsClear;
      C.Pen.Color := CGreen;
      C.Pen.Width := 2;
      C.Rectangle(CX - CellR div 2, CY - CellR div 2, CX + CellR div 2,
        CY + CellR div 2);
      C.Pen.Width := 1;
      C.Brush.Style := bsSolid;
      Box(C, CX + CellR div 2 + 6, CY - 10, CX + CellR div 2 + 6 + 96, CY + 8, CCard);
      Say(C, CX + CellR div 2 + 8, CY - 10, FormatFloat('0.0', S.Pitch) + ' px 一格',
        9, CGreen, True);
    end;

  { the ruler: the same pitch, repeated, under the frame }
  TickI := 0;
  Step := S.Pitch * (Sx + Sy) / 2;
  if Step >= 4 then
    begin
      TickX := PicLeft;
      while (TickX <= PicLeft + AW) and (TickI < 40) do
        begin
          Seg(C, TickX, H - 62, TickX, H - 50, CGreen, 1);
          if TickI < 6 then
            Say(C, TickX + 3, H - 62, IntToStr(TickI), 8, CGreen);
          TickX := TickX + Round(Step);
          Inc(TickI);
        end;
      Seg(C, PicLeft, H - 46, PicLeft + AW, H - 46, CRule, 1);
      Say(C, PicLeft, H - 42, Format('尺子上每一格 %.1f 像素，一格就是一格孔；%d 格铺满 %d px 的壳',
        [S.Pitch, TickI, S.W]), 9, CMuted);
    end;

  Say(C, 14, H - 22, Format('%d 个孔；按 %.1f px 的孔距这张图该有 %d 格，少掉的是黏连的孔',
    [N, S.Pitch, Round(S.W / S.Pitch) * Round(S.H / S.Pitch)]), 10, CInk, True);
end;

{ ------------------------------------------------------------ right card }
procedure TMeshForm.DrawReadings(const C: TCanvas; const W, H: Integer);
var
  S: TMeshScene;
  I, Y, X, K, N, CL, CR, CT, CB, CH, CW, BarW, Best, MaxMoney: Integer;
  AxisL, AxisR, GateX, X1, X2, V: Integer;
  BandLo, BandHi, MaxP: Double;
  RT: TMeshRoute;
  Prof, Auto: TDoubleArr;
  Names: array [0 .. 2] of string;
  Subs: array [0 .. 2] of string;
  Cols: array [0 .. 2] of TColor;
  BarH, SegW, Acc: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '横 轴 只 有 一 个 意 思：这 块 网 有 多 少 是 空 的', 10, CInk, True);
  Say(C, 14, 24, Format('门线 %.0f%%（这份工况要求的最低开孔）；右边绿色区域才算“通”', [GatePct]),
    9, CMuted);

  Names[0] := 'A 数 孔';
  Names[1] := 'B 看 投 影';
  Names[2] := 'C 量 内 切 圆';
  Subs[0] := Format('%d 个孔，孔距 %.1f', [S.HoleCount, S.Pitch]);
  Subs[1] := Format('lag %d，相关 %.2f', [S.Lag, S.Corr]);
  Subs[2] := Format('半径中位 %.1f px', [S.RadMed]);
  Cols[0] := CBlue;
  Cols[1] := CGreen;
  Cols[2] := CAmber;

  AxisL := 190;
  AxisR := W - 74;
  GateX := AxisL + Round((AxisR - AxisL) * GatePct / 100);

  { two marks behind the three readings.  The pale band is where the clear area
    must lie: the inscribed circle is the floor, the square that just contains
    it is the ceiling, and the gap between them is pi/4.  A and B land far to
    the right of that band, which is the whole point - they answer another
    question. }
  BandLo := S.OpenC;
  BandHi := S.OpenC * 4 / Pi;
  X1 := AxisL + Round((AxisR - AxisL) * BandLo / 100);
  X2 := AxisL + Round((AxisR - AxisL) * BandHi / 100);
  Box(C, X1, 40, X2, 214, CPaie);
  Seg(C, X1, 40, X1, 214, CGreen, 1, True);
  Seg(C, X2, 40, X2, 214, CGreen, 1, True);
  Say(C, X1 + 4, 24, Format('通流面积 %.0f-%.0f%%：内切圆是下界，方孔是上界',
    [BandLo, BandHi]), 9, CGreen, True);
  Seg(C, GateX, 40, GateX, 214, CRed, 1, True);
  Say(C, GateX - 70, 44, Format('门线 %.0f%%', [GatePct]), 9, CRed);
  Say(C, AxisL, 214, '0', 9, CMuted);
  Say(C, AxisR - 22, 214, '100%', 9, CMuted);
  Seg(C, AxisL, 214, AxisR, 214, CMuted, 1);

  for I := 0 to 2 do
    begin
      Y := 60 + I * 50;
      RT := S.RouteAt(I);
      Say(C, 14, Y - 8, Names[I], 10, CInk, True);
      Say(C, 14, Y + 8, Subs[I], 9, CMuted);
      Seg(C, AxisL, Y, AxisR, Y, CRule, 1);
      X := AxisL + Round((AxisR - AxisL) * RT.OpenPct / 100);
      RingDot(C, X, Y, 6, CCard, Cols[I]);
      Seg(C, X, Y, X, 214, Cols[I], 1, True);
      Say(C, X + 10, Y - 16, FormatFloat('0.0', RT.OpenPct) + '%', 13, Cols[I], True);
    end;

  { what B actually looked at: the column profile and its autocorrelation }
  Say(C, 14, 232, 'B 的 两 张 曲 线', 10, CInk, True);
  Say(C, 130, 234, '左：每一列有多少是暗的；右：把这条曲线和自己错开 N 列对齐，看多像', 9, CMuted);

  CL := 16;
  CT := 254;
  CW := (W - 44) div 2;
  CH := 118;
  if CH > H - 470 then CH := H - 470;
  if CH < 70 then CH := 70;

  { left: column profile }
  Seg(C, CL, CT + CH, CL + CW, CT + CH, CMuted, 1);
  Seg(C, CL, CT, CL, CT + CH, CRule, 1);
  Prof := S.Profile;
  N := Length(Prof);
  if N > 1 then
    begin
      C.Pen.Color := CBlue;
      C.Pen.Width := 1;
      for X := 0 to CW - 1 do
        begin
          K := Round(X * (N - 1) / (CW - 1));
          V := CT + CH - Round(Prof[K] * CH);
          if X = 0 then C.MoveTo(CL + X, V) else C.LineTo(CL + X, V);
        end;
      { one tick per pitch: the period is what B is really measuring }
      K := 0;
      while K * S.Pitch <= S.W do
        begin
          X := CL + Round((K * S.Pitch) / S.W * (CW - 1));
          Seg(C, X, CT + CH, X, CT + CH + 6, CGreen, 1);
          Inc(K);
        end;
    end;
  Say(C, CL, CT + CH + 10, Format('%d 列，每 %0.1f 列一个刻度＝一格孔', [S.W, S.Pitch]),
    9, CMuted);

  { right: autocorrelation }
  CR := CL + CW + 12;
  Seg(C, CR, CT + CH, CR + CW, CT + CH, CMuted, 1);
  Auto := S.Auto;
  N := Length(Auto);
  MaxP := 0.001;
  for I := 0 to N - 1 do
    if Abs(Auto[I]) > MaxP then MaxP := Abs(Auto[I]);
  if N > 1 then
    begin
      C.Pen.Color := CAmber;
      for X := 0 to CW - 1 do
        begin
          K := Round(X * (N - 1) / (CW - 1));
          V := CT + CH div 2 - Round(Auto[K] / MaxP * (CH div 2 - 6));
          if X = 0 then C.MoveTo(CR + X, V) else C.LineTo(CR + X, V);
        end;
      Seg(C, CR, CT + CH div 2, CR + CW, CT + CH div 2, CRule, 1);
      K := Round((S.Lag - 8) * (CW - 1) / Math.Max(1, N - 1));
      Seg(C, CR + K, CT, CR + K, CT + CH, CRed, 1, True);
      Say(C, CR + K + 4, CT, Format('lag %d，%.2f', [S.Lag, S.Corr]), 10, CRed, True);
    end;
  Say(C, CR, CT + CH + 10, Format('错开 8～90 列，最像的是 %d 列＝孔距', [S.Lag]), 9, CMuted);

  { the bills }
  CB := CT + CH + 30;
  if CB > H - 200 then CB := H - 200;
  Seg(C, 14, CB, W - 14, CB, CRule, 1);
  Y := CB + 8;
  Say(C, 14, Y, '三 本 账', 10, CInk, True);
  Say(C, 90, Y + 2, Format('%d 张/年 · 白洗 %.0f 元 · 漏判 %.0f 元 · 算力 %.0f 元/时',
    [S.Screens, 1850.0, 8600.0, 6.0]), 9, CMuted);

  MaxMoney := 1;
  for I := 0 to 2 do
    if S.RouteAt(I).Money > MaxMoney then MaxMoney := Round(S.RouteAt(I).Money);
  Best := S.BestRoute;

  AxisL := 190;
  AxisR := W - 110;
  BarH := 20;
  for I := 0 to 2 do
    begin
      RT := S.RouteAt(I);
      Y := Y + 40 + I * 34;
      Say(C, 14, Y + 1, Names[I], 10, CInk, I = Best);
      BarW := Round((AxisR - AxisL) * RT.Money / MaxMoney);
      Acc := AxisL;
      SegW := Round(BarW * RT.MissMoney / Math.Max(RT.Money, Double(1)));
      Box(C, Acc, Y, Acc + Math.Max(SegW, 1), Y + BarH, CRed);
      Acc := Acc + Math.Max(SegW, 1);
      SegW := Round(BarW * RT.WashMoney / Math.Max(RT.Money, Double(1)));
      Box(C, Acc, Y, Acc + Math.Max(SegW, 1), Y + BarH, CAmber);
      Acc := Acc + Math.Max(SegW, 1);
      SegW := BarW - (Acc - AxisL);
      if SegW < 2 then SegW := 2;
      Box(C, Acc, Y, Acc + SegW, Y + BarH, C_(150, 152, 158));
      Say(C, Acc + SegW + 8, Y + 1, FormatFloat('0', RT.Money / 10000) + ' 万', 11, CInk, True);
      if I = Best then
        begin
          C.Brush.Style := bsClear;
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Rectangle(8, Y - 6, W - 16, Y + BarH + 4);
          C.Pen.Width := 1;
          Say(C, W - 84, Y + 2, '选这条', 11, CGreen, True);
        end;
    end;

  Y := Y + 40 + 34 + 2;
  if Y < H - 44 then Y := H - 44;
  Say(C, 14, Y, '红＝漏判（堵网当通网） ／ 琥珀＝白洗（好网送清洗间） ／ 灰＝算力（三条加起来不到 1 元）',
    9, CMuted);
  Say(C, 14, Y + 18, 'A、B 把钢丝底下的阴影算成了孔：网堵到只剩四成时它们还有 26%、28%，照样过门线',
    10, CRed, True);
end;

procedure TMeshForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 10, CInk);
end;

procedure TMeshForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight, FFatal)
    else
      DrawMesh(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TMeshForm.PaintCheckPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight, FFatal)
    else
      DrawReadings(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TMeshForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('掩膜里白的是孔，黑的是钢丝')
  else if FMode = 2 then UpdateStatus('距离图越亮离钢丝越远，C 取的就是这个亮度')
  else UpdateStatus('点落在孔心，方框的边长就是一格孔');
end;

procedure TMeshForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I: Integer;
  H1: TMeshHole;
  Fn: string;
begin
  Fn := DemoOutFile('holes', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('id,cx,cy,area,r_inradius');
    for I := 0 to FScene.HoleCount - 1 do
      begin
        H1 := FScene.HoleAt(I);
        Lst.Add(Format('%d,%.1f,%.1f,%d,%.2f', [I, H1.Cx, H1.Cy, H1.Area, H1.R]));
      end;
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TMeshForm.BtnAboutClick(Sender: TObject);
var
  S: TMeshScene;
  Cells, Best: Integer;
begin
  S := FScene;
  Best := S.BestRoute;
  Cells := Round(S.W / S.Pitch) * Round(S.H / S.Pitch);
  ShowMessage('演示 353 ／ 矿筛网：一张实拍编织网的照片。'
    + sLineBreak + sLineBreak
    + Format('标签说这块布开孔 42%%。三个读数：A 说 %.1f%%，B 说 %.1f%%，C 说 %.1f%%。'
      + '差 48 个点的不是噪声，是这三条线量的根本不是同一个东西。', [S.OpenA, S.OpenB, S.OpenC])
    + sLineBreak + sLineBreak
    + Format('A 数孔：灰度阈值 %d（Otsu %d 往暗侧挪了 25 级，让钢丝连成线），'
      + '暗侧占 %.1f%%，距离图上的最深点当孔心，数出 %d 个孔，最近邻孔距中位 %.1f px。'
      + '按 %.1f px 的孔距这张图该有 %d 格，A 只数出 %d 个——相邻的孔在钢丝背面连在一起，'
      + '连成一片的就成了一个孔。数孔这条路，病根就在这里。',
      [S.Level, S.Level + 25, S.OpenA, S.HoleCount, S.Pitch, S.Pitch, Cells, S.HoleCount])
    + sLineBreak + sLineBreak
    + Format('B 看投影：把每一列有多少暗像素连成曲线，跟自己错开 N 列比，lag %d 处最像（相关 %.2f），'
      + '那就是孔距；取中位列占比 %.1f%%。它不数孔，所以黏连不影响它，代价是什么孔都没看，'
      + '一片阴影也能喂出一个数。',
      [S.Lag, S.Corr, S.OpenB])
    + sLineBreak + sLineBreak
    + Format('C 量内切圆：距离变换在孔心读出半径 %.1f px，按圆面积算 %.1f%%。'
      + '这个数是个下界——孔是方的，内切圆只占方孔的 π/4；上界是外接的方孔，'
      + '也就是 %.1f%%。真实通流面积就在这两条线之间，宽窄正好是那个 0.785。',
      [S.RadMed, S.OpenC, S.OpenC * 4 / Pi])
    + sLineBreak + sLineBreak
    + Format('A 和 B 的 %.0f%%、%.0f%% 为什么比 C 的 %.0f%% 大出三倍多？因为暗侧里含有每根钢丝底下的阴影。'
      + '阴影和孔一样黑，阈值切不开它。用它判堵：一张堵到只剩四成通流面积的网，'
      + 'A 读出来还有 26%%，B 还有 28%%，都远在 %.0f%% 的门线右边，照样判通放过去。',
      [S.OpenA, S.OpenB, S.OpenC, GatePct])
    + sLineBreak + sLineBreak
    + '账：每年 1,200 张网要判，白洗一张 1,850 元（拆装＋停机＋药洗），'
    + '漏判一张 8,600 元（跑粗料＋返筛＋加急网），算力 6 元/时。'
    + Format('A 漏判 25%% 白洗 2%%，B 漏判 28%% 白洗 2%%，C 漏判 4%% 白洗 6%%，'
      + '于是 A %.0f 万、B %.0f 万、C %.0f 万。',
      [S.RouteAt(0).Money / 10000, S.RouteAt(1).Money / 10000, S.RouteAt(2).Money / 10000])
    + sLineBreak + sLineBreak
    + Format('选 %s：一年 %.0f 万，比现状 A 的 %.0f 万省 %.0f 万，合每张 %.0f 元。'
      + '算力在这一栏里只有 %.4f%%——三条路线的毫秒数差十倍，钱上几乎看不见，'
      + '贵的是判错。', [S.RouteAt(Best).Key, S.RouteAt(Best).Money / 10000,
      S.RouteAt(0).Money / 10000, S.GainPerYear / 10000, S.GainPerScreen,
      100 * S.RouteAt(0).AlgoMoney / S.RouteAt(0).Money]));
end;

procedure TMeshForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TMeshForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the left card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(400, PaintPhoto.ClientHeight);
    DrawMesh(Bmp.Canvas, Bmp.Width, Bmp.Height);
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
