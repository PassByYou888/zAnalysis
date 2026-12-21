unit _350_RopeForm;

{

  Window for demo 350 - the lay of a steel wire rope (LCL).

  Ported from S:\Industry_Demo\_350_Rope\_350_RopeForm.pas (VCL).

  Left card is the photograph with the measured wire direction drawn over it
  as five parallel lines plus the dashed normal they came from; the picker
  swaps it for the grey plane or the sobel magnitude.

  Right card is a rose: the orientation histogram folded onto a half disc,
  each bin a wedge, the peak wedge amber.  Under it sits the lay gauge -
  the same angle read as a lay length against the accepted band.

      header
      KPI (angle / lay / lay ratio / money)
      +----------------------------+----------------------+
      | photo + five lines         | rose + lay gauge     |
      +----------------------------+----------------------+
      bottom: picker, export, about

  Port notes:
    * the photo is decoded with fcl-image into a 24 bit bitmap,
      TBitmap.Assign(TPngImage) leaves zero pixels on LCL (346-349);
    * `L`/`T` became `PicLeft`/`PicTop`, and the rose card's `Top`, which is a
      Double here, became `GaugeTop`: inside a method `Top` compiles as the
      form's own property (defect of 345, hit again 346-349);
    * the picker's index is set in FormShow behind FSilent (defect #19);
    * `Lst.SaveToFile(name, TEncoding.UTF8)` goes through `DemoWriteCsv`, the
      source's `GetDC`/`BitBlt` capture through the host `CaptureForm`;
    * the preview is the ROSE card, not the photo - that is what the source
      asks for (it calls DrawRose on the offscreen bitmap).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _350_RopeScene;

type
  TRopeForm = class(TForm)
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
    FScene: TRopeScene;
    FPhoto: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPhoto;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawRope(const C: TCanvas; const W, H: Integer);
    procedure DrawRose(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  RopeForm350: TRopeForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_350_Rope';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CCardAlt, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

function IsPngFile(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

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
  const AColor: TColor; const AWidth: Integer = 1);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Width := 1;
end;

procedure DotMark(const C: TCanvas; const X, Y, ARad: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - ARad, Y - ARad, X + ARad, Y + ARad);
  C.Brush.Style := bsClear;
end;

procedure Dash(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
var
  I, N, DX, DY, X, Y: Integer;
  L: Double;
begin
  L := Sqrt(Sqr(X2 - X1) + Sqr(Y2 - Y1));
  if L < 1 then Exit;
  N := Trunc(L / 9);
  DX := Round((X2 - X1) / L * 9);
  DY := Round((Y2 - Y1) / L * 9);
  C.Pen.Color := AColor;
  for I := 0 to N do
    begin
      if Odd(I) then Continue;
      X := X1 + DX * I;
      Y := Y1 + DY * I;
      C.MoveTo(X, Y);
      C.LineTo(X + DX div 2, Y + DY div 2);
    end;
end;

{ the sample lives next to the exe under the exe's own prefix; the png is the
  one this demo was written against (1000 x 1000, asserted by the scene) }
function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_rope_strands', '.png');
  C[1] := DemoOutFile('photos_wirerope', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

procedure TRopeForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('350 rope lay angle');

  CDesk := C_(236, 236, 234);
  CCard := C_(253, 253, 252);
  CCardAlt := C_(244, 243, 240);
  CRule := C_(211, 211, 208);
  CInk := C_(30, 32, 34);
  CMuted := C_(115, 117, 118);
  CRed := C_(170, 46, 40);
  CGreen := C_(26, 104, 78);
  CBlue := C_(36, 72, 130);
  CAmber := C_(190, 132, 30);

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

  Caption := '350 钢丝绳捻角 — 从一张照片量出捻距，再折成钱';
  LblTitle.Caption := '钢 丝 往 哪 边 斜';
  LblSub.Caption := '350 · 实拍绳面 · Sobel 方向直方图 + 12 块中位 + 捻距换算';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '五 条 平 行 线 就 是 量 角 器';
  LblPhotoTag.Caption := '线沿钢丝，虚线是它们的法线';
  LblCheckTitle.Caption := '方 向 玫 瑰 图';
  LblCheckTag.Caption := '60 个方向格各投各的票，峰值那格是琥珀色';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出角度表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('照片 + 标线');
  ComboPick.Items.Add('灰阶');
  ComboPick.Items.Add('Sobel 幅值');

  FPhoto := Graphics.TBitmap.Create;

  FScene := TRopeScene.Create;
  try
    FScene.Prepare(SamplePath);
    LoadPhoto;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TRopeForm.LoadPhoto;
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
    if IsPngFile(Fn) then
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

procedure TRopeForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPhoto.Free;
end;

procedure TRopeForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is "photo + lines", the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('角度是投出来的，捻距是算出来的，钱是折出来的');
end;

procedure TRopeForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRopeForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，玫瑰图按新半径重画');
  FReady := True;
end;

procedure TRopeForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the photo takes 42 % of the body because the rose plus the
    lay gauge need the room }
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
  CardPhoto.Width := W * 42 div 100;
  if CardPhoto.Width < 360 then CardPhoto.Width := 360;
  if CardPhoto.Width > W - 420 then CardPhoto.Width := W - 420;
  if CardPhoto.Width < 260 then CardPhoto.Width := 260;
end;

procedure TRopeForm.UpdateKpi;
var
  S: TRopeScene;
begin
  S := FScene;
  Cap1.Caption := '钢 丝 方 向';
  Val1.Caption := FormatFloat('0.0', S.MedianDeg) + '°';
  Det1.Caption := Format('12 块中位，偏差 ±%.1f°', [S.SpreadDeg]);

  Cap2.Caption := '捻 距';
  Val2.Caption := FormatFloat('0', S.LayMm) + ' mm';
  Det2.Caption := Format('π·%.0f / tan %.1f°', [S.StrandMm, S.MedianDeg]);

  Cap3.Caption := '捻 距 倍 数';
  Val3.Caption := FormatFloat('0.0', S.LayRatio) + ' 倍';
  Det3.Caption := Format('带 %.1f–%.1f，%s', [S.BandLow, S.BandHigh, S.Verdict]);

  Cap4.Caption := '省 下 的 钱';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := FormatFloat('0.00', S.GainPerRope) + ' 元/根';
end;

procedure TRopeForm.UpdateStatus(const ANote: string);
var
  S: TRopeScene;
begin
  S := FScene;
  LblStatus.Caption := Format
    ('%.1f° → 捻距 %.0f mm ＝ %.1f 倍绳径 ／ 带 %.1f–%.1f ／ %s ／ %s',
    [S.MedianDeg, S.LayMm, S.LayRatio, S.BandLow, S.BandHigh, S.Verdict, ANote]);
end;

procedure TRopeForm.DrawRope(const C: TCanvas; const W, H: Integer);
var
  S: TRopeScene;
  PicLeft, PicTop, AW, AH, CX, CY, I, K, Half, Off, BX, BY: Integer;
  Sc, Ang, Nx, Ny: Double;
  Src: Graphics.TBitmap;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '照 片 上 的 钢 丝', 10, CInk, True);
  Say(C, 14, 26, Format('%dx%d，门线 %d，%.0f%% 的像素过了门线',
    [S.Width, S.Height, S.Gate, S.EdgePct * 100]), 8, CMuted);

  PicLeft := 14;
  PicTop := 48;
  AW := W - 28;
  AH := H - PicTop - 46;
  if AH < 120 then AH := 120;

  if FMode = 0 then Src := FPhoto
  else if FMode = 1 then Src := S.GreyBitmap
  else Src := S.EdgeBitmap;

  if (Src <> nil) and (Src.Width > 0) then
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
    end;

  CX := PicLeft + AW div 2;
  CY := PicTop + AH div 2;

  if FMode = 0 then
    begin
      { the normal came out of atan2(dy,dx) with y running down, so the wire
        direction on screen is the normal minus 90 }
      Ang := S.PeakDeg - 90;
      Half := Round(Sqrt(AW * AW + AH * AH) / 2);
      Nx := -Sin(DegToRad(Ang));
      Ny := Cos(DegToRad(Ang));
      for I := -2 to 2 do
        begin
          Off := I * (AH div 9);
          BX := CX + Round(Nx * Off);
          BY := CY + Round(Ny * Off);
          Seg(C,
            BX - Round(Cos(DegToRad(Ang)) * Half),
            BY - Round(Sin(DegToRad(Ang)) * Half),
            BX + Round(Cos(DegToRad(Ang)) * Half),
            BY + Round(Sin(DegToRad(Ang)) * Half),
            C_(255, 236, 160), 2);
        end;
      Dash(C, CX - Round(Cos(DegToRad(Ang + 90)) * Half),
        CY - Round(Sin(DegToRad(Ang + 90)) * Half),
        CX + Round(Cos(DegToRad(Ang + 90)) * Half),
        CY + Round(Sin(DegToRad(Ang + 90)) * Half), C_(120, 190, 240));
      DotMark(C, CX, CY, 4, CBlue);
      Box(C, CX + 10, CY - 28, CX + 80, CY - 6, C_(255, 250, 234));
      Say(C, CX + 14, CY - 26, FormatFloat('0.0', S.MedianDeg) + '°', 10, CAmber, True);
      for K := 0 to RBlockCount - 1 do
        if S.BlockOKAt(K) then
          begin
            BX := PicLeft + (K mod RBlockCols) * (AW div RBlockCols);
            BY := PicTop + (K div RBlockCols) * (AH div RBlockRows);
            Say(C, BX + 5, BY + 3, FormatFloat('0.0', S.BlockDegAt(K)), 7,
              C_(255, 255, 255));
          end;
    end;

  if FMode = 0 then
      Say(C, 14, H - 22,
        Format('五条线沿钢丝，虚线是梯度法线；%.1f° 就是它们与横轴的夹角',
        [S.MedianDeg]), 8, CInk, True)
  else if FMode = 1 then
      Say(C, 14, H - 22, '钢丝是亮脊，股间是暗沟；颜色对角度没有贡献', 8, CInk)
  else
      Say(C, 14, H - 22, '门线以上才投票，票重就是这里的亮度', 8, CInk);
end;

procedure TRopeForm.DrawRose(const C: TCanvas; const W, H: Integer);
var
  S: TRopeScene;
  I, CX, CY, R, Rr, X1, Y1, X2, Y2, PeakBin, GW: Integer;
  MaxW, V, A0, A1, GaugeTop, Bot, L, Rg, Ratio, X, XBand, XHi: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '方 向 玫 瑰 图', 10, CInk, True);
  Say(C, 14, 26, '每个边缘像素按梯度方向投票，票重是梯度大小；0°–180° 摊在上半圆',
    8, CMuted);

  { ---- the rose ---- }
  GW := W - 40;
  if GW > 520 then GW := 520;
  CX := 20 + GW div 2;
  R := H * 45 div 100;
  if R > GW div 2 then R := GW div 2;
  if R < 42 then R := 42;
  CY := 60 + R;

  Box(C, CX - R - 4, CY - R - 6, CX + R + 4, CY + 10, CCardAlt);

  MaxW := 1;
  for I := 0 to RBinCount - 1 do
    if S.HistAt(I) > MaxW then MaxW := S.HistAt(I);
  PeakBin := Round(S.PeakDeg / (180.0 / RBinCount));

  for I := 0 to RBinCount - 1 do
    begin
      V := Sqrt(S.HistAt(I) / MaxW);
      Rr := Round(R * V);
      if Rr < 2 then Continue;
      A0 := DegToRad(I * 3);
      A1 := DegToRad((I + 1) * 3 - 0.5);
      X1 := CX + Round(Cos(A0) * Rr);
      Y1 := CY - Round(Sin(A0) * Rr);
      X2 := CX + Round(Cos(A1) * Rr);
      Y2 := CY - Round(Sin(A1) * Rr);
      C.Brush.Style := bsSolid;
      if (I >= PeakBin - 1) and (I <= PeakBin + 1) then
        begin
          C.Brush.Color := CAmber;
          C.Pen.Color := CAmber;
        end
      else
        begin
          C.Brush.Color := C_(150, 168, 196);
          C.Pen.Color := C_(150, 168, 196);
        end;
      C.Polygon([Point(CX, CY), Point(X1, Y1), Point(X2, Y2)]);
    end;

  { rings and degree ticks, over the wedges }
  C.Brush.Style := bsClear;
  for I := 1 to 3 do
    begin
      C.Pen.Color := CRule;
      C.Ellipse(CX - Round(R * I / 3), CY - Round(R * I / 3),
        CX + Round(R * I / 3), CY + Round(R * I / 3));
    end;
  Seg(C, CX - R, CY, CX + R, CY, CInk);
  for I := 0 to 6 do
    begin
      A0 := DegToRad(I * 30);
      Seg(C, CX, CY, CX + Round(Cos(A0) * R), CY - Round(Sin(A0) * R), CRule);
      Say(C, CX + Round(Cos(A0) * (R + 4)) - 9, CY - Round(Sin(A0) * (R + 4)) - 6,
        IntToStr(I * 30) + '°', 7, CMuted);
    end;

  A0 := DegToRad(S.PeakDeg);
  Seg(C, CX, CY, CX + Round(Cos(A0) * R), CY - Round(Sin(A0) * R), CAmber, 2);
  Say(C, CX + Round(Cos(A0) * (R + 4)) + 2, CY - Round(Sin(A0) * (R + 4)) + 6,
    FormatFloat('0.1', S.PeakDeg) + '° 法线', 7, CAmber, True);

  A1 := DegToRad(S.PeakDeg - 90);
  Seg(C, CX, CY, CX + Round(Cos(A1) * R * 0.9), CY - Round(Sin(A1) * R * 0.9),
    CBlue, 2);
  Say(C, CX + Round(Cos(A1) * R * 0.9) + 2, CY - Round(Sin(A1) * R * 0.9) - 12,
    '钢丝 ' + FormatFloat('0.1', S.MedianDeg) + '°', 7, CBlue, True);

  { ---- the lay gauge: the same angle read as a length ---- }
  GaugeTop := CY + 34;
  if GaugeTop > H - 132 then GaugeTop := H - 132;
  Say(C, 16, Round(GaugeTop), '同 一 个 角 度，换 成 长 度 看', 9, CInk, True);
  Say(C, 16, Round(GaugeTop) + 18, Format('捻距 = π·D / tanα，D = %.0f mm 是给定值，不是量出来的',
    [S.StrandMm]), 7, CMuted);

  L := 34;
  Rg := W - 46;
  if Rg < L + 140 then Rg := L + 140;
  Bot := GaugeTop + 76;

  XBand := L + (Rg - L) * (S.BandLow - 2) / 23;
  XHi := L + (Rg - L) * (S.BandHigh - 2) / 23;
  Box(C, Round(XBand), Round(Bot) - 24, Round(XHi), Round(Bot) + 5, C_(224, 240, 230));
  Seg(C, Round(L), Round(Bot), Round(Rg), Round(Bot), CInk);

  for I := 1 to 5 do
    begin
      Ratio := I * 5;
      X := L + (Rg - L) * (Ratio - 2) / 23;
      Seg(C, Round(X), Round(Bot), Round(X), Round(Bot) + 4, CMuted);
      Say(C, Round(X) - 9, Round(Bot) + 6, IntToStr(I * 5) + '×', 7, CMuted);
    end;
  Say(C, Round(XBand) - 2, Round(Bot) + 22,
    Format('合格 %.0f–%.0f 倍 ＝ %.0f–%.0f mm', [S.BandLow, S.BandHigh,
    S.BandLow * S.StrandMm, S.BandHigh * S.StrandMm]), 7, CGreen, True);

  Ratio := S.LayRatio;
  if Ratio > 25 then Ratio := 25;
  if Ratio < 2 then Ratio := 2;
  X := L + (Rg - L) * (Ratio - 2) / 23;
  Seg(C, Round(X), Round(Bot) - 30, Round(X), Round(Bot), CRed, 2);
  C.Brush.Style := bsSolid;
  C.Brush.Color := CRed;
  C.Pen.Color := CRed;
  C.Polygon([Point(Round(X), Round(Bot)), Point(Round(X) - 6, Round(Bot) - 10),
    Point(Round(X) + 6, Round(Bot) - 10)]);
  C.Brush.Style := bsClear;
  Say(C, Math.Min(Round(X) + 7, W - 200), Round(Bot) - 30,
    Format('实测 %.1f 倍 ＝ %.0f mm', [S.LayRatio, S.LayMm]), 8, CRed, True);

  Say(C, 16, H - 22, Format('%s：%.0f mm，带内是 %.0f–%.0f mm', [S.Verdict,
    S.LayMm, S.BandLow * S.StrandMm, S.BandHigh * S.StrandMm]), 9, CInk, True);
end;

procedure TRopeForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TRopeForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawRope(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TRopeForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawRose(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TRopeForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('灰阶：钢丝是亮脊，股间是暗沟')
  else if FMode = 2 then UpdateStatus('幅值：亮的地方才投票，票重按亮度算')
  else UpdateStatus('五条线沿钢丝，虚线是它们的法线');
end;

procedure TRopeForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('angles', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('block,row,col,wire_deg,answered');
    for I := 0 to RBlockCount - 1 do
      Lst.Add(Format('%d,%d,%d,%.2f,%s', [I + 1, I div RBlockCols + 1,
        I mod RBlockCols + 1, FScene.BlockDegAt(I),
        BoolToStr(FScene.BlockOKAt(I), True)]));
    Lst.Add(Format('median,,,%.2f,', [FScene.MedianDeg]));
    Lst.Add(Format('global,,,%.2f,', [FScene.WireDeg]));
    Lst.Add(Format('spread,,,%.2f,', [FScene.SpreadDeg]));
    Lst.Add(Format('lay_mm,,,%.1f,', [FScene.LayMm]));
    Lst.Add(Format('lay_ratio,,,%.2f,', [FScene.LayRatio]));
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TRopeForm.BtnAboutClick(Sender: TObject);
var
  S: TRopeScene;
begin
  S := FScene;
  ShowMessage('演示 350 ／ 钢丝绳捻角：一张实拍绳面的照片。' + sLineBreak + sLineBreak
    + Format('Sobel 之后 %.0f%% 的像素过了门线 %d。', [S.EdgePct * 100, S.Gate])
    + sLineBreak + sLineBreak
    + Format('梯度的方向投进 60 个格子，票重是幅值，峰值 %.2f°（法线）；'
    + '钢丝本身在它 90° 之外，也就是 %.2f°。3° 一格太粗，所以峰值取相邻三格的加权质心。',
    [S.PeakDeg, S.WireDeg])
    + sLineBreak + sLineBreak
    + Format('绳在画面里是弯的，逐块峰值会漂，所以取 4×3 十二块的中位 %.2f°，'
    + '最大偏差 %.2f°。只看一块，弯曲就会被当成捻角变化。', [S.MedianDeg, S.SpreadDeg])
    + sLineBreak + sLineBreak
    + Format('捻距不是量出来的，是换算的：tanα = π·D／捻距，D = %.0f mm 是给定值。'
    + '%.1f° → %.0f mm，等于 %.1f 倍绳径；合格带 %.1f–%.1f 倍，所以%s。',
    [S.StrandMm, S.MedianDeg, S.LayMm, S.LayRatio, S.BandLow, S.BandHigh, S.Verdict])
    + sLineBreak + sLineBreak
    + Format('账：%.0f 根/年，%.0f 分钟一根，%.0f 元/时 → 人工 %.1f 万；'
    + '超差 %.0f%%、人工漏 %.0f%%、每起 %.0f 元 → 赔 %.1f 万；'
    + '上视觉后漏 10%% → %.1f 万；软件 %.0f 元。净省 %.1f 万/年，合 %.2f 元/根。',
    [S.RopesPerYear, S.MinutesPerRope, S.YuanPerHour, S.LaborSaved / 10000,
    S.OutTolShare * 100, S.MissShare * 100, S.CostPerFailure,
    S.MissedBefore / 10000, S.MissedAfter / 10000, S.CameraCost,
    S.GainPerYear / 10000, S.GainPerRope])
    + sLineBreak + sLineBreak
    + '这一页只管看得见的外股。内层断丝、绳芯锈，照片看不到，'
    + '所以结论是"复检"，不是"检验合格"。');
end;

procedure TRopeForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TRopeForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the rose card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(420, PaintCheck.ClientHeight);
    DrawRose(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TRopeForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TRopeForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TRopeForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TRopeForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
