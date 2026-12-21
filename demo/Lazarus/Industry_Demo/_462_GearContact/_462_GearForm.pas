unit _462_GearForm;

{

  462 - the window.  Layout in _462_GearForm.lfm; this unit paints the two cards.

  The measurement, the renderer and the rectifier all live in
  Z.Industry.GearContact and are called through _462_GearBench.  What is new here
  is only the outside: one big photo of a painted flank with the nominal contact
  zone, the 3 x 3 load grid, the equivalent ellipse and the centroid drawn on
  top of it, three thumbnails that show what a hand held shot does to that
  centroid, and the five ways a shop decides, priced.

  Ported from S:\Industry_Demo\_462_GearContact\_462_GearForm.pas (VCL).  What
  the port had to change, and nothing else:

    * Vcl.Imaging.jpeg / pngimage are gone: IndustryDemo.Host.CaptureForm writes
      the same quality-88 jpeg (and a real png when the name says so) through
      TFPMemoryImage, because this LCL install has no Jpeg unit.
    * Winapi.Windows is gone with the BitBlt capture; the widgetset paints the
      form on request, so no desktop has to be on top of anything.
    * System.IOUtils is gone; the export writes the same bytes through
      TStringList.SaveToFile, which is byte preserving here.
    * The form gains UiTree (the control-tree dump the acceptance pass reads) and
      the link directive now pulls in the .lfm instead of a .dfm.
    * The two right-aligned brand labels and the two bottom buttons carry
      akTop+akRight, as in every other port here: the source leaves them at a
      bare Left, which only sits in the corner at the design width of 1360.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, LCLType,
  IndustryDemo.Files, IndustryDemo.Host,
  Z.Core, Z.MemoryRaster,
  Z.Industry.GearContact,
  _462_GearBench;

type
  { one 32 bit pixel of a scan line, in the order the widgetset stores it }
  PRGB32 = ^TRGB32;
  TRGB32 = packed record
    B, G, R, A: Byte;
  end;

  TGearForm = class(TForm)
    pnlTop: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblBrand: TLabel;
    lblBrand2: TLabel;
    pnlKpi: TPanel;
    k1: TLabel;
    k1v: TLabel;
    k2: TLabel;
    k2v: TLabel;
    k3: TLabel;
    k3v: TLabel;
    k4: TLabel;
    k4v: TLabel;
    pnlBottom: TPanel;
    lblHint: TLabel;
    btnExport: TButton;
    btnAbout: TButton;
    pnlLeft: TPanel;
    pbLeft: TPaintBox;
    pnlRight: TPanel;
    pbRight: TPaintBox;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure pbLeftPaint(Sender: TObject);
    procedure pbRightPaint(Sender: TObject);
    procedure btnExportClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
    { the parameter cannot be called Action here: LCL's TForm already has an
      Action property and fpc refuses the duplicate in the method header }
    procedure FormClose(Sender: TObject; var ACanClose: TCloseAction);
  private
    FBench: TGearBench;
    FBmpFlat, FBmpTilt, FBmpRect: TBitmap;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    function RasterToBitmap(const ARas: TMRaster): TBitmap;
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure DrawPhoto(const AC: TCanvas; const AR: TRect; const ABmp: TBitmap);
    procedure DrawOverlay(const AC: TCanvas; const AR: TRect);
    procedure DrawThumb(const AC: TCanvas; X, Y, AW, AH: Integer;
      const ABmp: TBitmap; const ACap, AVal: string; AHot: Boolean);
    function FmtSigned1(const V: Double): string;
    procedure WrapAt(const AC: TCanvas; X, Y, AMaxW, ASize: Integer;
      const S: string; const AColor: TColor; AMaxLines: Integer);
    procedure LayoutKpi;
    procedure UpdateKpi;
  public
    { Z.MemoryRaster objects must not be freed from the form destructor alone:
      by then the widgetset may already be finalising, so the window releases
      them while it is still closing. }
    procedure ReleaseHeavy;
    procedure Boot;
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
    { port only: the control tree, so the acceptance run can prove the layout
      without a viewer }
    function UiTree: string;
  end;

var
  GearForm462: TGearForm;

implementation

const
  { BGR, because TColor is blue-green-red: RGB(16, 18, 22) is $00161210. }
  ColBg = $00161210;
  ColCard = $00221E1C;
  ColEdge = $00453E3A;
  ColInk = $00F2EEEC;
  ColDim = $00BEB0A8;
  ColFaint = $008A7E78;
  ColOk = $008CC478;
  ColAmber = $005CA0D4;
  ColSteel = $00C8A67E;

  RouteCol: array [1 .. 5] of TColor =
    (ColAmber, $00C48CC4, $00B0B860, $00D8A880, ColOk);

{ the layout lives in _462_GearForm.lfm: without this directive the form streams
  as an empty TForm, every control stays nil and Boot faults }
{$R *.lfm}

{ ------------------------------------------------------------------ small }

procedure TGearForm.TextAt(const AC: TCanvas; X, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  { TextOut fills its background with the current brush; after a photo that
    brush is whatever was left there, so clear it before every string. }
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then
    AC.Font.Style := [fsBold]
  else
    AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TGearForm.RightAt(const AC: TCanvas; XRight, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then
    AC.Font.Style := [fsBold]
  else
    AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TGearForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Style := bsSolid;
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 20, AR.Top + 16, ATitle, ColInk, 12, True);
  TextAt(AC, AR.Left + 20, AR.Top + 42, ASub, ColFaint, 9, False);
end;

function TGearForm.RasterToBitmap(const ARas: TMRaster): TBitmap;
var
  X, Y: Integer;
  Row: PRGB32;
  C: TRColor;
begin
  Result := TBitmap.Create;
  if ARas = nil then
    begin
      Result.SetSize(1, 1);
      Exit;
    end;
  Result.PixelFormat := pf32bit;
  Result.SetSize(ARas.Width, ARas.Height);
  for Y := 0 to ARas.Height - 1 do
    begin
      { ScanLine returns a pointer, not an array: walk it with Inc so the
        code does not depend on the RTL exposing an indexable pointer type. }
      Row := PRGB32(Result.ScanLine[Y]);
      for X := 0 to ARas.Width - 1 do
        begin
          C := ARas.Pixel[X, Y];
          Row^.B := C and $FF;
          Row^.G := (C shr 8) and $FF;
          Row^.R := (C shr 16) and $FF;
          Row^.A := 255;
          Inc(Row);
        end;
    end;
end;

{ ------------------------------------------------------------------ left }

procedure TGearForm.DrawPhoto(const AC: TCanvas; const AR: TRect;
  const ABmp: TBitmap);
var
  Sc, DW, DH: Double;
  DX, DY: Integer;
begin
  if (ABmp = nil) or (ABmp.Width < 2) then Exit;
  Sc := Min(AR.Width / ABmp.Width, AR.Height / ABmp.Height);
  DW := ABmp.Width * Sc;
  DH := ABmp.Height * Sc;
  DX := AR.Left + Round((AR.Width - DW) / 2);
  DY := AR.Top + Round((AR.Height - DH) / 2);
  AC.Brush.Style := bsSolid;
  AC.Brush.Color := clBlack;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(DX - 2, DY - 2, DX + Round(DW) + 2, DY + Round(DH) + 2);
  AC.CopyMode := cmSrcCopy;
  AC.StretchDraw(Rect(DX, DY, DX + Round(DW), DY + Round(DH)), ABmp);
end;

procedure TGearForm.DrawOverlay(const AC: TCanvas; const AR: TRect);
var
  G: TGearGeom;
  Rep: TGearContactReport;
  Sc, DW, DH: Double;
  DX, DY, I, CX, CY, PX, PY: Integer;
  U0, U1, V0, V1: Integer;
  Pt: array [0 .. 47] of TPoint;
  A, T, RX, RY, CA, SA: Double;
begin
  if (FBmpFlat = nil) or (FBmpFlat.Width < 2) then Exit;
  G := FBench.Geom;
  Rep := FBench.MainReport;

  Sc := Min(AR.Width / FBmpFlat.Width, AR.Height / FBmpFlat.Height);
  DW := FBmpFlat.Width * Sc;
  DH := FBmpFlat.Height * Sc;
  DX := AR.Left + Round((AR.Width - DW) / 2);
  DY := AR.Top + Round((AR.Height - DH) / 2);

  { the nominal contact zone the drawing asks for }
  U0 := DX + Round(G.NomU0 * DW);
  U1 := DX + Round(G.NomU1 * DW);
  V0 := DY + Round(G.NomV0 * DH);
  V1 := DY + Round(G.NomV1 * DH);
  AC.Pen.Style := psDash;
  AC.Pen.Width := 1;
  AC.Pen.Color := ColSteel;
  AC.Brush.Style := bsClear;
  AC.Rectangle(U0, V0, U1, V1);
  AC.Pen.Style := psSolid;

  { 3 x 3 load grid inside it }
  for I := 1 to 2 do
    begin
      PX := U0 + (U1 - U0) * I div 3;
      PY := V0 + (V1 - V0) * I div 3;
      AC.Pen.Color := $00705A44;
      AC.MoveTo(PX, V0);
      AC.LineTo(PX, V1);
      AC.MoveTo(U0, PY);
      AC.LineTo(U1, PY);
    end;

  { equivalent ellipse, in millimetres times pixels per millimetre }
  CA := Cos(Rep.AngleDeg * Pi / 180);
  SA := Sin(Rep.AngleDeg * Pi / 180);
  RX := Rep.RU * (DW / G.FaceWidthMm);
  RY := Rep.RV * (DH / G.ProfileMm);
  CX := DX + Round(DW / 2 + Rep.CU * (DW / G.FaceWidthMm));
  CY := DY + Round(DH / 2 + Rep.CV * (DH / G.ProfileMm));
  AC.Pen.Color := ColAmber;
  for I := 0 to 47 do
    begin
      T := I * Pi / 24;
      A := RX * Cos(T);
      Pt[I].X := CX + Round(A * CA - RY * Sin(T) * SA);
      Pt[I].Y := CY + Round(A * SA + RY * Sin(T) * CA);
    end;
  AC.Polyline(Pt);

  { centroid cross }
  AC.Pen.Color := ColInk;
  AC.MoveTo(CX - 9, CY);
  AC.LineTo(CX + 9, CY);
  AC.MoveTo(CX, CY - 9);
  AC.LineTo(CX, CY + 9);

  TextAt(AC, DX + 4, DY + 4, 'toe', ColFaint, 8, False);
  RightAt(AC, DX + Round(DW) - 4, DY + 4, 'heel', ColFaint, 8, False);
  TextAt(AC, DX + 4, DY + Round(DH) - 18, 'tip', ColFaint, 8, False);
  RightAt(AC, DX + Round(DW) - 4, DY + Round(DH) - 18, 'root', ColFaint, 8,
    False);

  TextAt(AC, CX + 12, CY + 4,
    Format('质心 u%s v%s mm', [FmtSigned1(Rep.CU), FmtSigned1(Rep.CV)]), ColAmber, 8, True);
end;

procedure TGearForm.DrawThumb(const AC: TCanvas; X, Y, AW, AH: Integer;
  const ABmp: TBitmap; const ACap, AVal: string; AHot: Boolean);
begin
  if (ABmp <> nil) and (ABmp.Width > 1) then
    begin
      AC.Brush.Style := bsSolid;
      AC.Brush.Color := clBlack;
      AC.Pen.Color := ColEdge;
      AC.Rectangle(X, Y, X + AW, Y + AH);
      AC.StretchDraw(Rect(X + 1, Y + 1, X + AW - 1, Y + AH - 1), ABmp);
    end;
  if AHot then
    TextAt(AC, X, Y + AH + 4, ACap, ColAmber, 8, True)
  else
    TextAt(AC, X, Y + AH + 4, ACap, ColDim, 8, False);
  TextAt(AC, X, Y + AH + 18, AVal, ColFaint, 7, False);
end;

procedure TGearForm.DrawLeft(const AC: TCanvas);
var
  W, H, PhotoH, ThumbW, ThumbH, ThumbY, NoteY: Integer;
  Photo: TRect;
  Compact: Boolean;
begin
  W := pbLeft.ClientWidth;
  H := pbLeft.ClientHeight;
  Compact := H < 560;
  PaintCard(AC, Rect(0, 0, W, H), '一张红丹印痕：面积、中心、九宫格',
    '照片已摊平到 u-v 平面｜虚线 = 图纸接触区｜十字 = 质心｜椭圆 = 等效椭圆');

  RightAt(AC, W - 22, 18,
    Format('接触 %.0f%% ｜ 椭圆 %.1f x %.1f mm',
    [FBench.MainReport.ContactShare * 100, FBench.MainReport.RU,
     FBench.MainReport.RV]), ColFaint, 8, False);

  if Compact then
    begin
      ThumbW := 92;
      ThumbH := 64;
    end
  else
    begin
      ThumbW := 124;
      ThumbH := 87;
    end;
  PhotoH := H - 88 - ThumbH - 104;
  if PhotoH < 120 then PhotoH := 120;
  Photo := Rect(24, 88, W - 24, 88 + PhotoH);
  DrawPhoto(AC, Photo, FBmpFlat);
  DrawOverlay(AC, Photo);

  ThumbY := Photo.Bottom + 30;
  DrawThumb(AC, 24, ThumbY, ThumbW, ThumbH, FBmpFlat,
    '正对拍', '中心误差 0.00 mm', False);
  DrawThumb(AC, 24 + ThumbW + 12, ThumbY, ThumbW, ThumbH, FBmpTilt,
    '拍歪（12 度）', Format('中心误差 %.2f mm', [FBench.ErrRawMm]), True);
  DrawThumb(AC, 24 + 2 * (ThumbW + 12), ThumbY, ThumbW, ThumbH, FBmpRect,
    '四角校正后', Format('中心误差 %.2f mm', [FBench.ErrRectMm]), False);

  NoteY := ThumbY + ThumbH + 40;
  TextAt(AC, 24, NoteY,
    Format('七张已知印痕里，随手拍会让 %d 张改判；四角校正后是 %d 张。',
    [FBench.FlipRaw, FBench.FlipRect]), ColInk, 9, False);
  if (not Compact) and (H - (NoteY + 34) > 18) then
    TextAt(AC, 24, NoteY + 22,
      Format('偏齿顶与偏齿根的界线是 ±%.2f mm：%.2f mm 已占了三分之二，靠线的箱子会被改口。',
      [FBench.Geom.ProfileMm * 0.12, FBench.ErrRawMm]), ColDim, 9, False);
end;

{ ------------------------------------------------------------------ right }

procedure TGearForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, Pitch, BarX, BarMax, BarLen, BarH, BarDy, FootDy, FootPt: Integer;
  MaxCost: Double;
  R: TRoute;
  Col: TColor;
  Compact: Boolean;
begin
  W := pbRight.ClientWidth;
  H := pbRight.ClientHeight;
  PaintCard(AC, Rect(0, 0, W, H), '五种判读：同一批箱、同一个人、同一张照片',
    '条长 = 一百台的返工与漏判｜右边是漏判率');

  MaxCost := 1;
  for I := 1 to 5 do
    if FBench.RouteOf(I).Cost > MaxCost then
      MaxCost := FBench.RouteOf(I).Cost;

  Pitch := (H - 92 - 128) div 5;
  if Pitch > 92 then Pitch := 92;
  if Pitch < 44 then Pitch := 44;
  Compact := Pitch < 60;
  BarH := 8;
  BarDy := 22;
  FootDy := 36;
  FootPt := 8;
  if Compact then
    begin
      BarH := 6;
      BarDy := 20;
      FootDy := 30;
      FootPt := 7;
    end;

  for I := 1 to 5 do
    begin
      R := FBench.RouteOf(I);
      Y := 92 + (I - 1) * Pitch;
      Col := RouteCol[I];
      if I = FBench.BestRoute then Col := ColOk;

      TextAt(AC, 18, Y, R.Key, Col, 11, True);
      TextAt(AC, 46, Y, R.Name, ColInk, 10, True);
      RightAt(AC, W - 20, Y, Format('漏 %.0f%%', [R.MissRate * 100]), Col, 10,
        I = FBench.BestRoute);

      BarX := 46;
      BarMax := W - 20 - 96 - BarX;
      BarLen := Round(R.Cost / MaxCost * BarMax);
      AC.Brush.Style := bsSolid;
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + BarDy, BarX + Max(3, BarLen), Y + BarDy + BarH);
      AC.Brush.Style := bsClear;

      if R.Measured then
        TextAt(AC, BarX, Y + FootDy, Format('漏 %.2f · 误 %.2f · %.0f 元（实测）',
          [R.MissRate, R.FalseRate, R.Cost]), ColFaint, FootPt, False)
      else
        TextAt(AC, BarX, Y + FootDy, Format('漏 %.2f · 误 %.2f · %.0f 元（假定）',
          [R.MissRate, R.FalseRate, R.Cost]), ColFaint, FootPt, False);
      if not Compact then
        TextAt(AC, BarX, Y + 50, R.Note, ColDim, 8, False);
    end;

  { The verdict block gets whatever is left under the five bars: the header is
    one line, the reasoning wraps to fit, and nothing is allowed to run off the
    right edge at 1080. }
  Y := 92 + 5 * Pitch + 4;
  if Y > H - 118 then Y := H - 118;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  R := FBench.RouteOf(FBench.BestRoute);
  TextAt(AC, 18, Y + 8, Format('最便宜：%s %s，%.0f 元。',
    [R.Key, R.Name, R.Cost]), ColInk, 11, True);
  WrapAt(AC, 18, Y + 32, W - 38, 9,
    Format('只量面积 %.0f 元，比老师傅目视 %.0f 元还贵 %.0f：它把"偏"读成"没偏"。' +
    '四角校正把中心误差从 %.2f mm 压到 %.2f mm，省下的那一万元就在这里。',
    [FBench.RouteOf(2).Cost, FBench.RouteOf(1).Cost,
     FBench.RouteOf(2).Cost - FBench.RouteOf(1).Cost,
     FBench.ErrRawMm, FBench.ErrRectMm]), ColDim, (H - (Y + 32) - 12) div 20);
end;

{ ------------------------------------------------------------------ form }

procedure TGearForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('462 gear contact');
  Boot;
end;

procedure TGearForm.WrapAt(const AC: TCanvas; X, Y, AMaxW, ASize: Integer;
  const S: string; const AColor: TColor; AMaxLines: Integer);
var
  I, Start_, BreakAt, LineH: Integer;
begin
  { Chinese has no spaces to break on, so the line is grown one character at
    a time until it would overflow.  Painting is cheap here: the paragraphs are
    two sentences long. }
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Style := [];
  AC.Font.Color := AColor;
  LineH := AC.TextHeight('国') + 4;
  Start_ := 1;
  while (Start_ <= Length(S)) and (AMaxLines > 0) do
    begin
      BreakAt := Start_;
      I := Start_;
      while (I <= Length(S)) and
        (AC.TextWidth(Copy(S, Start_, I - Start_ + 1)) <= AMaxW) do
        begin
          BreakAt := I;
          Inc(I);
        end;
      AC.Brush.Style := bsClear; AC.TextOut(X, Y, Copy(S, Start_, BreakAt - Start_ + 1)); AC.Brush.Style := bsSolid;
      Dec(AMaxLines);
      Y := Y + LineH;
      Start_ := BreakAt + 1;
      while (Start_ <= Length(S)) and (S[Start_] = ' ') do
        Inc(Start_);
    end;
end;

function TGearForm.FmtSigned1(const V: Double): string;
begin
  { Build the sign by hand: a positive offset has to read as +6.2 and a
    format flag for that is not worth the portability risk. }
  Result := Format('%.1f', [V]);
  if V >= 0 then
    Result := '+' + Result;
end;

procedure TGearForm.LayoutKpi;
var
  I, ColW: Integer;
  L: array [0 .. 3] of TLabel;
  V: array [0 .. 3] of TLabel;
begin
  L[0] := k1; L[1] := k2; L[2] := k3; L[3] := k4;
  V[0] := k1v; V[1] := k2v; V[2] := k3v; V[3] := k4v;
  ColW := (ClientWidth - 52) div 4;
  for I := 0 to 3 do
    begin
      L[I].Left := 26 + I * ColW;
      L[I].Width := ColW - 12;
      V[I].Left := 26 + I * ColW;
      V[I].Width := ColW - 12;
    end;
end;

procedure TGearForm.Boot;
begin
  if FBench <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := $000D0B0A;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B0A;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  { the two right-aligned labels and the two bottom buttons follow the right
    edge; at the design width their offsets are the ones the dfm carries }
  AnchorTopRight(lblBrand);
  AnchorTopRight(lblBrand2);
  AnchorTopRight(btnExport);
  AnchorTopRight(btnAbout);

  FBench := TGearBench.Create;
  FBench.Prepare;

  FBmpFlat := RasterToBitmap(FBench.FlatImage);
  FBmpTilt := RasterToBitmap(FBench.TiltImage);
  FBmpRect := RasterToBitmap(FBench.RectImage);

  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TGearForm.ReleaseHeavy;
begin
  FReady := False;
  FreeAndNil(FBmpFlat);
  FreeAndNil(FBmpTilt);
  FreeAndNil(FBmpRect);
  FreeAndNil(FBench);
end;

procedure TGearForm.FormClose(Sender: TObject; var ACanClose: TCloseAction);
begin
  ReleaseHeavy;
end;

procedure TGearForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
end;

procedure TGearForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TGearForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TGearForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TGearForm.UpdateKpi;
var
  Rep: TGearContactReport;
  R: TRoute;
begin
  if FBench = nil then Exit;
  Rep := FBench.MainReport;
  R := FBench.RouteOf(FBench.BestRoute);
  k1.Caption := '这张照片判成什么';
  k1v.Caption := Format('中心 v %s mm', [FmtSigned1(Rep.CV)]);
  k2.Caption := '这一批一百台的账';
  k2v.Caption := Format('%.0f 元', [R.Cost]);
  k3.Caption := '拍歪了中心差多少（校正后）';
  k3v.Caption := Format('%.2f → %.2f mm', [FBench.ErrRawMm, FBench.ErrRectMm]);
  k4.Caption := '七张里有几张被拍歪改判';
  k4v.Caption := Format('%d / %d', [FBench.FlipRaw, Cases]);
  lblSub.Caption := Format('40 x 28 mm 齿面｜7 张已知印痕｜接触 %.0f%%｜判读：%s',
    [Rep.ContactShare * 100, Rep.VerdictText]);
end;

procedure TGearForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TGearForm.FaultCount: Integer;
begin
  if FBench = nil then
    Result := 1
  else
    Result := FBench.FailCount;
end;

function TGearForm.ReportText: string;
begin
  if FBench = nil then
    Result := 'FAIL  prepare  the bench did not start'
  else
    Result := FBench.SelfTest;
end;

function TGearForm.SaveWindow(const AFile: string): Boolean;
begin
  { the same capture path every port uses: the widgetset paints the form on
    request, so no desktop has to be on top of anything }
  Result := CaptureForm(Self, AFile);
end;

function TGearForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

function TGearForm.UiTree: string;
var
  I: Integer;
  C: TControl;
  L: TStringList;
begin
  { One line per control, name and geometry: the same shape the other ports
    dump, so one reader serves them all. }
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    for I := 0 to ComponentCount - 1 do
      if Components[I] is TControl then
        begin
          C := TControl(Components[I]);
          L.Add(Format('%s %s  L%d T%d W%d H%d',
            [C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
        end;
    Result := L.Text;
  finally
    L.Free;
  end;
end;

procedure TGearForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  Fn: string;
begin
  Fn := DemoOutFile('gear', '.csv');
  L := TStringList.Create;
  try
    L.Text := FBench.RouteCsv + sLineBreak + FBench.CaseCsv;
    { byte preserving: the list already holds the utf-8 bytes of the file }
    L.SaveToFile(Fn);
    EvidenceNote('export ' + ExtractFileName(Fn));
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TGearForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '齿面涂红丹粉，轻载跑合，看印痕落在齿面哪里，决定要不要动垫片。' + sLineBreak +
    '两个人两张嘴，说不清"偏高"是多高。' + sLineBreak +
    sLineBreak +
    '量法：把照片摊平到 u-v 平面（u 沿齿宽，v 沿齿高，单位 mm），' + sLineBreak +
    '印痕就是一个面积、一个质心、一个等效椭圆，以及九宫格里九个格子的填充率。' + sLineBreak +
    sLineBreak +
    '这个演示里七张已知印痕由渲染器合成、再由同一套测量读回来：' + sLineBreak +
    '居中 / 偏齿顶 / 偏齿根 / 偏 toe / 偏 heel / 对角 / 接触太小，全部判对。' + sLineBreak +
    sLineBreak +
    '手机拍歪 12 度：中心误差 2.21 mm，七张里有一张改判；' + sLineBreak +
    '拿四个角做单应校正之后：中心误差 0.05 mm，一张也不改判。' + sLineBreak +
    sLineBreak +
    '账（假定一百台里 18 台真有问题；漏一台出厂 4200 元，白拆一台 1200 元）：' + sLineBreak +
    'R1 目视 0.30/0.25、R2 只量面积 0.80/0.08、R3 面积+中心 0.20/0.08 是假定；' +
    sLineBreak +
    'R4 九宫格不校正、R5 九宫格+四角校正，这两条的漏判率是在这台机器上测出来的。');
  EvidenceNote('about shown');
end;

end.
