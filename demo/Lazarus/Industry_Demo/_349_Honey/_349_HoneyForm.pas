unit _349_HoneyForm;

{

  Window for demo 349 - the honeycomb core (LCL).

  Ported from S:\Industry_Demo\_349_Honey\_349_HoneyForm.pas (VCL).

  Left card is the real photograph with one hexagon drawn per measured cell:
  the ring is the equivalent cell, and a regular hexagon's side is its
  circumradius, so the ring radius is the number the spec sheet quotes.  Toggle
  to see the void mask or the distance map the inradius comes from.

  Right card is the three ways of saying "how big is a cell", side by side,
  then the spread of the side, then the porosity ring and the money.

      header
      KPI (cells / side mm / porosity / money per year)
      +----------------------------+----------------------+
      | photo + hexagons           | three sizes, spread  |
      +----------------------------+----------------------+
      bottom: picker (photo / mask / distance), export, about

  Port notes:
    * the photo is decoded with fcl-image and copied into a 24 bit bitmap row by
      row - TBitmap.Assign(TJPEGImage) leaves the pixels at zero on LCL (demo
      346, again 347 and 348);
    * the picker's index is set in FormShow behind FSilent, never in FormCreate
      (defect #19), and ComboPickChange ignores the change that guard allows;
    * `L`/`T` became `PicLeft`/`PicTop` and the size card's `L, T, R, B` became
      `LX, TY, RX, BY`: a local named Left or Top compiles as the form's own
      property inside a method (defect of 345, hit again in 346-348);
    * `Lst.SaveToFile(name, TEncoding.UTF8)` goes through `DemoWriteCsv`, and the
      source's `GetDC`/`BitBlt` window capture through the host `CaptureForm`;
    * the source's unused `FOutDir` field is dropped.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _349_HoneyScene;

type
  THoneyForm = class(TForm)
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
    FScene: THoneyScene;
    FPhoto: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPhoto;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawCells(const C: TCanvas; const W, H: Integer);
    procedure DrawSizes(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  HoneyForm349: THoneyForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_349_Honey';
  { typed: used as a divisor when the millimetres are printed }
  PxMm: Double = 18.0;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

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

procedure Dot(const C: TCanvas; const X, Y, ARad: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - ARad, Y - ARad, X + ARad, Y + ARad);
  C.Brush.Style := bsClear;
end;

{ a regular hexagon has side = circumradius, which is why the ring is drawn with
  the measured side as its radius }
procedure Ring(const C: TCanvas; const X, Y, R: Integer; const APct: Double;
  const AOn, AOff: TColor);
var
  A: Double;
begin
  C.Brush.Style := bsSolid;
  C.Pen.Color := AOff;
  C.Pen.Width := 1;
  C.Brush.Color := AOff;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  if APct > 0 then
    begin
      A := APct / 100 * 2 * Pi;
      C.Brush.Color := AOn;
      C.Pen.Color := AOn;
      C.Pie(X - R, Y - R, X + R, Y + R, X + R, Y,
        X + Round(R * Cos(A)), Y - Round(R * Sin(A)));
    end;
  C.Brush.Color := C_(255, 255, 255);
  C.Pen.Color := C_(255, 255, 255);
  C.Ellipse(X - R + 22, Y - R + 22, X + R - 22, Y + R - 22);
  C.Brush.Style := bsClear;
  C.Pen.Width := 1;
end;

procedure HexRing(const C: TCanvas; const X, Y, S: Integer; const AColor: TColor);
var
  P: array [0 .. 6] of TPoint;
  I, K: Integer;
begin
  if S < 2 then Exit;
  for I := 0 to 6 do
    begin
      K := I mod 6;
      P[I].X := X + Round(S * Cos((30 + 60 * K) * Pi / 180));
      P[I].Y := Y + Round(S * Sin((30 + 60 * K) * Pi / 180));
    end;
  C.Brush.Style := bsClear;
  C.Pen.Color := AColor;
  C.Pen.Width := 1;
  C.Polyline(P);
  C.Brush.Style := bsClear;
end;

procedure THoneyForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('349 honeycomb core');

  CDesk := C_(238, 235, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 203);
  CInk := C_(34, 31, 28);
  CMuted := C_(118, 112, 104);
  CRed := C_(176, 54, 40);
  CGreen := C_(32, 106, 74);
  CBlue := C_(40, 74, 128);
  CAmber := C_(186, 128, 26);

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

  Caption := '349 蜂窝纸芯 — 一张照片量出孔边长、壁厚和孔隙率';
  LblTitle.Caption := '蜂 窝 芯 的 孔 有 多 大';
  LblSub.Caption := '349 · 实拍纸芯 · Otsu + 开运算 + 连通域 + 距离变换';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '每 个 孔 画 一 个 六 边 形';
  LblPhotoTag.Caption := '圈半径＝测出来的等效边长';
  LblCheckTitle.Caption := '三 种 说 法 一 个 孔';
  LblCheckTag.Caption := '面积、内切圆、孔距，各自差多少';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出逐孔';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('照片 + 六边形');
  ComboPick.Items.Add('孔掩膜');
  ComboPick.Items.Add('距离图（内切半径）');

  FPhoto := Graphics.TBitmap.Create;

  FScene := THoneyScene.Create;
  try
    FScene.Prepare;
    LoadPhoto;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure THoneyForm.LoadPhoto;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  Row: PByteArray;
  X, Y, W, H: Integer;
  Fn: string;
begin
  { the photo the hexagons are drawn on; fcl-image decode, row-wise copy into a
    pf24bit bitmap - see the unit header for why TBitmap is not asked to load it }
  Fn := DemoOutFile('photos_honey1', '.jpg');
  if not FileExists(Fn) then Fn := DemoOutFile('photos_honey_cells', '.png');
  if not FileExists(Fn) then Fn := DemoOutFile('photos_honey2', '.jpg');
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

procedure THoneyForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPhoto.Free;
end;

procedure THoneyForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is "photo + hexagons", the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看孔，再看壁，最后看钱');
end;

procedure THoneyForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure THoneyForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，六边形按新尺寸重画');
  FReady := True;
end;

procedure THoneyForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the photo takes 54 % of the body and the size card keeps a
    380 px floor so its three size bars and the ring still fit }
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
  if CardPhoto.Width < 420 then CardPhoto.Width := 420;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 280 then CardPhoto.Width := 280;
end;

procedure THoneyForm.UpdateKpi;
var
  S: THoneyScene;
begin
  S := FScene;
  Cap1.Caption := '孔 数';
  Val1.Caption := IntToStr(S.CellCount) + ' 个';
  Det1.Caption := '面积 ≥200 px 的孔';

  Cap2.Caption := '孔 边 长';
  Val2.Caption := FormatFloat('0.00', S.SideMm) + ' mm';
  Det2.Caption := FormatFloat('0.0', S.SideMedian) + ' px，18 px/mm';

  Cap3.Caption := '孔 隙 率';
  Val3.Caption := FormatFloat('0.0', S.PorosityPct) + '%';
  Det3.Caption := '孔面积／芯面积';

  Cap4.Caption := '省 下 的 钱';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := FormatFloat('0.000', S.GainPerM2) + ' 元/m²';
end;

procedure THoneyForm.UpdateStatus(const ANote: string);
var
  S: THoneyScene;
begin
  S := FScene;
  LblStatus.Caption := Format('%d 孔 ／ 边 %.1f px ／ 孔隙 %.1f%% ／ 壁 %.0f px ／ %s',
    [S.CellCount, S.SideMedian, S.PorosityPct, S.WallMedian, ANote]);
end;

procedure THoneyForm.DrawCells(const C: TCanvas; const W, H: Integer);
var
  S: THoneyScene;
  I, PicLeft, PicTop, AW, AH, CX, CY, R: Integer;
  Sc, Sx, Sy: Double;
  Cell: THoneyCell;
  Src: Graphics.TBitmap;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '照 片 上 的 孔', 10, CInk, True);
  Say(C, 14, 26, Format('%dx%d，Otsu %d，孔占 %.1f%%，开运算 1 px',
    [S.Width, S.Height, S.Level, S.VoidPct]), 8, CMuted);

  PicLeft := 14;
  PicTop := 48;
  AW := W - 28;
  AH := H - PicTop - 40;
  if AH < 120 then AH := 120;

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
    end;

  Sx := AW / Math.Max(1, S.Width);
  Sy := AH / Math.Max(1, S.Height);
  for I := 0 to S.CellCount - 1 do
    begin
      Cell := S.Cell(I);
      CX := PicLeft + Round(Cell.Cx * Sx);
      CY := PicTop + Round(Cell.Cy * Sy);
      R := Round(Cell.Side * (Sx + Sy) / 2);
      if R < 3 then R := 3;
      if FMode = 0 then
        begin
          HexRing(C, CX, CY, R, C_(255, 255, 255));
          Dot(C, CX, CY, 2, CAmber);
        end
      else if FMode = 1 then
        HexRing(C, CX, CY, R, CAmber)
      else
        begin
          HexRing(C, CX, CY, R, C_(255, 240, 180));
          Dot(C, CX, CY, 2, CBlue);
        end;
    end;

  Say(C, 14, H - 22, Format('%d 个孔，边长中位 %.1f px（%.0f–%.0f），变异 %.1f%%',
    [S.CellCount, S.SideMedian, S.SideMin, S.SideMax, S.SideCvPct]), 8, CInk, True);
end;

procedure THoneyForm.DrawSizes(const C: TCanvas; const W, H: Integer);
var
  S: THoneyScene;
  I, LX, TY, RX, BY, X, Y, N, BinW, V, MaxN: Integer;
  Bin: array [0 .. 11] of Integer;
  Cell: THoneyCell;
  SideA, SideB, SideC, MaxSide, MinSide: Double;
  MedX: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '同 一 个 孔，三 种 说 法', 10, CInk, True);
  Say(C, 14, 26, '按面积、按内切圆、按孔距，谁大谁小', 8, CMuted);

  { three ways of saying the same cell }
  SideA := S.SideMedian;
  SideB := 2 * S.InRadiusMedian / Sqrt(3);
  SideC := (S.PitchMedian - S.WallMedian) / 2;
  MaxSide := Max(SideA, Max(SideB, SideC));
  MinSide := Min(SideA, Min(SideB, SideC));

  LX := 96;
  RX := W - 40;
  TY := 58;
  Say(C, 14, TY + 2, '按面积', 8, CMuted);
  Say(C, 14, TY + 26, '按内切圆', 8, CMuted);
  Say(C, 14, TY + 50, '按孔距', 8, CMuted);
  for I := 0 to 2 do
    begin
      if I = 0 then SideB := SideA
      else if I = 1 then SideB := 2 * S.InRadiusMedian / Sqrt(3)
      else SideB := (S.PitchMedian - S.WallMedian) / 2;
      Y := TY + 2 + I * 24;
      X := LX + Round((RX - LX) * SideB / MaxSide);
      if I = 0 then Box(C, LX, Y, X, Y + 13, CBlue)
      else Box(C, LX, Y, X, Y + 13, CAmber);
      Say(C, X + 6, Y - 2, FormatFloat('0.0', SideB) + ' px', 8, CInk, True);
    end;
  Say(C, LX, TY + 74, Format('三个口径最大差 %.1f px ＝ %.2f mm；报价单只写一个数',
    [MaxSide - MinSide, (MaxSide - MinSide) / PxMm]), 7, CMuted);

  { spread of the side, twelve bins }
  Say(C, 14, TY + 96, '边 长 分 布', 9, CInk, True);
  for I := 0 to 11 do Bin[I] := 0;
  MaxN := 1;
  if S.SideMax > S.SideMin then
    for I := 0 to S.CellCount - 1 do
      begin
        Cell := S.Cell(I);
        V := Trunc((Cell.Side - S.SideMin) / (S.SideMax - S.SideMin) * 11.999);
        if V < 0 then V := 0;
        if V > 11 then V := 11;
        Inc(Bin[V]);
        if Bin[V] > MaxN then MaxN := Bin[V];
      end;
  LX := 30;
  RX := W - 26;
  BY := TY + 196;
  if BY > H - 150 then BY := H - 150;
  BinW := (RX - LX) div 12;
  for I := 0 to 11 do
    begin
      X := LX + I * BinW;
      V := Round((BY - (TY + 116)) * Bin[I] / MaxN);
      Box(C, X + 2, BY - V, X + BinW - 2, BY, C_(120, 140, 176));
    end;
  Seg(C, LX, BY, RX, BY, CInk);
  if S.SideMax > S.SideMin then
    begin
      MedX := LX + Round((RX - LX) * (S.SideMedian - S.SideMin) / (S.SideMax - S.SideMin));
      Seg(C, MedX, TY + 112, MedX, BY, CRed, 2);
      Say(C, MedX + 4, TY + 100, FormatFloat('0.0', S.SideMedian), 8, CRed, True);
    end;
  Say(C, LX, BY + 4, FormatFloat('0.0', S.SideMin) + ' px', 7, CMuted);
  Say(C, RX - 54, BY + 4, FormatFloat('0.0', S.SideMax) + ' px', 7, CMuted);

  { porosity ring and money }
  Y := BY + 30;
  Say(C, 14, Y, '孔 隙 率', 9, CInk, True);
  Ring(C, 40, Y + 22, 33, S.PorosityPct, CRed, C_(226, 222, 214));
  Say(C, 132, Y + 8, Format('孔 %.1f%% ／ 芯 %.1f%%', [S.VoidPct, S.CorePct]), 8, CMuted);
  Say(C, 132, Y + 30, Format('孔距 %.1f px，壁 %.0f px', [S.PitchMedian, S.WallMedian]),
    8, CMuted);
  Say(C, 132, Y + 52, Format('年 %.0f 张，每 200 张抽 1 张', [S.SheetsPerYear]), 7, CMuted);
  Say(C, 132, Y + 74, Format('净省 %.0f 元/年', [S.GainPerYear]), 9, CRed, True);
end;

procedure THoneyForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure THoneyForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawCells(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure THoneyForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawSizes(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure THoneyForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('掩膜里孔是白的，壁是黑的')
  else if FMode = 2 then UpdateStatus('距离图的亮心就是内切半径')
  else UpdateStatus('六边形的边＝面积折出来的等效边长');
end;

procedure THoneyForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I: Integer;
  Cell: THoneyCell;
  Fn: string;
begin
  Fn := DemoOutFile('cells', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('id,area,cx,cy,side_px,side_mm,inradius_px,occupancy');
    for I := 0 to FScene.CellCount - 1 do
      begin
        Cell := FScene.Cell(I);
        Lst.Add(Format('%d,%d,%.1f,%.1f,%.1f,%.2f,%.1f,%.3f',
          [I, Cell.Area, Cell.Cx, Cell.Cy, Cell.Side, Cell.Side / PxMm,
          Cell.InRadius, Cell.Occupancy]));
      end;
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure THoneyForm.BtnAboutClick(Sender: TObject);
var
  S: THoneyScene;
begin
  S := FScene;
  ShowMessage('演示 349 ／ 蜂窝纸芯：一张实拍纸芯的照片。'
    + sLineBreak + sLineBreak
    + Format('Otsu 灰度阈值 %d，孔占 %.1f%%。开运算 1 px 把糊住两个孔之间的纸毛剪开，'
      + '连通域数出 %d 个孔。',
      [S.Level, S.VoidPct, S.CellCount])
    + sLineBreak + sLineBreak
    + Format('边长不是量出来的，是算出来的：等边六边形面积 = (3√3/2)·边²，'
      + '所以边 = √(2·面积/(3√3))。中位 %.1f px，按 18 px/mm 折 %.2f mm。',
      [S.SideMedian, S.SideMm])
    + sLineBreak + sLineBreak
    + Format('同一批孔，三种说法差得出来：按面积 %.1f、按内切圆(2r/√3) %.1f、'
      + '按孔距减壁 %.1f px。报价单只写一个数，另外两个口径就藏在这一栏里。',
      [S.SideMedian, 2 * S.InRadiusMedian / Sqrt(3),
      (S.PitchMedian - S.WallMedian) / 2])
    + sLineBreak + sLineBreak
    + Format('孔隙率 %.1f%%（孔／芯），孔距 %.1f px，壁 %.0f px。'
      + '相机是斜着拍的，上下两端的孔本来就不一样大，所以上面给的是中位和变异 %.1f%%，'
      + '不给一个"整张纸的孔尺寸"。',
      [S.PorosityPct, S.PitchMedian, S.WallMedian, S.SideCvPct])
    + sLineBreak + sLineBreak
    + Format('账：人工抽检 %.0f 元/年，漏检损失从 %.0f 降到 %.0f 元，相机 %.0f 元，'
      + '净省 %.0f 元/年，合 %.3f 元/m²。',
      [S.LaborSaved, S.MissedLossBefore, S.MissedLossAfter, S.CameraCost,
      S.GainPerYear, S.GainPerM2]));
end;

procedure THoneyForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function THoneyForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the photo card alone, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(400, PaintPhoto.ClientHeight);
    DrawCells(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function THoneyForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function THoneyForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function THoneyForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure THoneyForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
