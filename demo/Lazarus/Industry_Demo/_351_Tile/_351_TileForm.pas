unit _351_TileForm;

{

  Window for demo 351 - the tiled wall (LCL).

  Ported from S:\Industry_Demo\_351_Tile\_351_TileForm.pas (VCL).

  Left card is the photograph with every kept tile boxed, and the fitted tile
  width drawn over it as two lines that narrow towards the top: that pair of
  lines is the perspective, seen rather than described.

  Right card holds two panels.  Upper: the joint share along rows on the left
  margin and along columns on the right - the same number read from two
  directions.  Lower: width against row, one dot per tile, with the fit.

      header
      KPI (tiles / joint share / width / money)
      +----------------------------+----------------------+
      | photo + boxes + width cone | profiles, perspective|
      +----------------------------+----------------------+
      bottom: picker (photo / joint mask / grey), export, about

  Port notes:
    * the photo is decoded with fcl-image into a 24 bit bitmap,
      TBitmap.Assign(TPngImage) leaves zero pixels on LCL (346-351);
    * `L`/`T` became `PicLeft`/`PicTop` where a local would otherwise read as a
      form property inside a method (the 345 defect, hit again 346-350);
    * the picker's index is set in FormShow behind FSilent (defect #19); the
      source sets it in FormCreate, which LCL turns into an OnChange before the
      scene is ready;
    * `Lst.SaveToFile(name, TEncoding.UTF8)` goes through `DemoWriteCsv`, the
      source's `GetDC`/`BitBlt` capture through the host `CaptureForm`;
    * the preview is the RIGHT card (DrawPanels), which is what the source asks
      for - not the photo.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _351_TileScene;

type
  TTileForm = class(TForm)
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
    FScene: TTileScene;
    FPhoto: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPhoto;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawWall(const C: TCanvas; const W, H: Integer);
    procedure DrawPanels(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  TileForm351: TTileForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_351_Tile';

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

{ the sample lives next to the exe under the exe's own prefix; the png is the
  one this demo was written against (1210 x 908, asserted by the scene) }
function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_tile_grid', '.png');
  C[1] := DemoOutFile('photos_tile_scale', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

procedure TTileForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('351 tiled wall');

  CDesk := C_(240, 239, 236);
  CCard := C_(254, 254, 253);
  CCardAlt := C_(246, 245, 242);
  CRule := C_(212, 211, 207);
  CInk := C_(28, 30, 32);
  CMuted := C_(116, 118, 119);
  CRed := C_(172, 48, 42);
  CGreen := C_(28, 106, 76);
  CBlue := C_(38, 74, 132);
  CAmber := C_(192, 134, 32);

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

  Caption := '351 瓷砖墙 — 缝占多少，砖有多斜';
  LblTitle.Caption := '这 面 墙 有 多 少 是 缝';
  LblSub.Caption := '351 · 实拍鱼鳞砖 · Otsu + 1 px 开运算 + 4 邻连通域 + 透视拟合';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '每 块 砖 一 个 框';
  LblPhotoTag.Caption := '两条斜线是拟合出来的砖宽，越往上越窄';
  LblCheckTitle.Caption := '同 一 条 缝，两 个 方 向';
  LblCheckTag.Caption := '沿行看、沿列看，两个数应当差不多';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出砖块表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('照片 + 砖框');
  ComboPick.Items.Add('缝掩膜');
  ComboPick.Items.Add('灰阶');

  FPhoto := Graphics.TBitmap.Create;

  FScene := TTileScene.Create;
  try
    FScene.Prepare(SamplePath);
    LoadPhoto;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TTileForm.LoadPhoto;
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

procedure TTileForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPhoto.Free;
end;

procedure TTileForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is "photo + boxes", the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先数砖，再看缝，最后看钱');
end;

procedure TTileForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TTileForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，砖框按新尺寸重画');
  FReady := True;
end;

procedure TTileForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the photo takes half the body, because the two profile
    charts and the scatter need the other half }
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
  CardPhoto.Width := W * 50 div 100;
  if CardPhoto.Width < 380 then CardPhoto.Width := 380;
  if CardPhoto.Width > W - 400 then CardPhoto.Width := W - 400;
  if CardPhoto.Width < 260 then CardPhoto.Width := 260;
end;

procedure TTileForm.UpdateKpi;
var
  S: TTileScene;
begin
  S := FScene;
  Cap1.Caption := '砖 块 数';
  Val1.Caption := IntToStr(S.Kept) + ' 块';
  Det1.Caption := Format('%d 块贴边，容易被切一半', [S.EdgeTiles]);

  Cap2.Caption := '缝 占 比';
  Val2.Caption := FormatFloat('0.0', S.DarkPct * 100) + '%';
  Det2.Caption := Format('沿行 %.1f%% ／ 沿列 %.1f%%', [S.RowMean * 100, S.ColMean * 100]);

  Cap3.Caption := '砖 宽 中 位';
  Val3.Caption := FormatFloat('0', S.WidthMed) + ' px';
  Det3.Caption := FormatFloat('0.0', S.WidthCv * 100) + '% 变异';

  Cap4.Caption := '省 下 的 钱';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := FormatFloat('0.000', S.GainPerM2) + ' 元/m²';
end;

procedure TTileForm.UpdateStatus(const ANote: string);
var
  S: TTileScene;
begin
  S := FScene;
  LblStatus.Caption := Format
    ('%d 块 ／ 缝 %.1f%% ／ 砖宽 %.0f px ／ 透视 %.2f 倍 ／ %s ／ %s',
    [S.Kept, S.DarkPct * 100, S.WidthMed, S.Gain, S.Verdict, ANote]);
end;

procedure TTileForm.DrawWall(const C: TCanvas; const W, H: Integer);
var
  S: TTileScene;
  PicLeft, PicTop, AW, AH, I, Sx, Sy, X0, Y0, X1, Y1, CX, TW0, TW1, BX, BY: Integer;
  Sc: Double;
  Src: Graphics.TBitmap;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '砖 墙 上 的 框', 10, CInk, True);
  Say(C, 14, 26, Format('%dx%d，Otsu %d，缝占 %.1f%%，开运算 1 px',
    [S.Width, S.Height, S.Level, S.DarkPct * 100]), 8, CMuted);

  PicLeft := 14;
  PicTop := 48;
  AW := W - 28;
  AH := H - PicTop - 52;
  if AH < 120 then AH := 120;

  if FMode = 0 then Src := FPhoto
  else if FMode = 1 then Src := S.MaskBitmap
  else Src := S.GreyBitmap;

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

  Sx := Round(AW / S.Width * 1000);
  Sy := Round(AH / S.Height * 1000);

  if FMode <> 1 then
    begin
      C.Brush.Style := bsClear;
      for I := 0 to S.Kept - 1 do
        begin
          X0 := PicLeft + S.TileAt(I).X0 * Sx div 1000;
          Y0 := PicTop + S.TileAt(I).Y0 * Sy div 1000;
          X1 := PicLeft + S.TileAt(I).X1 * Sx div 1000;
          Y1 := PicTop + S.TileAt(I).Y1 * Sy div 1000;
          if X1 - X0 < 4 then Continue;
          if S.TileAt(I).Edge then C.Pen.Color := CAmber
          else C.Pen.Color := CGreen;
          C.Pen.Width := 1;
          C.Rectangle(X0, Y0, X1, Y1);
        end;
      C.Brush.Style := bsClear;
    end;

  { the fitted width at the top and at the bottom, drawn where it is measured
    so the narrowing is a line on the wall and not a number in a table }
  if FMode = 0 then
    begin
      CX := PicLeft + AW div 2;
      TW0 := Round(S.WidthMed - S.Slope / 100 * (S.Height / 2));
      TW1 := Round(S.WidthMed + S.Slope / 100 * (S.Height / 2));
      if TW0 < 40 then TW0 := 40;
      if TW1 < 40 then TW1 := 40;
      BX := Round(TW0 * Sx / 1000 / 2);
      BY := Round(TW1 * Sy / 1000 / 2);
      Seg(C, CX - BX, PicTop + 2, CX - BX, PicTop + 26, CBlue, 2);
      Seg(C, CX + BX, PicTop + 2, CX + BX, PicTop + 26, CBlue, 2);
      Seg(C, CX - BY, PicTop + AH - 26, CX - BY, PicTop + AH - 2, CBlue, 2);
      Seg(C, CX + BY, PicTop + AH - 26, CX + BY, PicTop + AH - 2, CBlue, 2);
      Say(C, CX + BX + 6, PicTop + 6, FormatFloat('0', TW0), 7, CBlue, True);
      Say(C, CX + BY + 6, PicTop + AH - 24, FormatFloat('0', TW1), 7, CBlue, True);
    end;

  if FMode = 0 then
      Say(C, 14, H - 24, Format('绿框＝整块，琥珀框＝贴边被切；虚线不画，画的是两端实测砖宽 %.0f→%.0f px',
        [S.WidthMed - S.Slope / 100 * (S.Height / 2),
        S.WidthMed + S.Slope / 100 * (S.Height / 2)]), 7, CInk, True)
  else if FMode = 1 then
      Say(C, 14, H - 24, '深色是缝，浅色是砖面；开运算把一道划痕剪掉了', 8, CInk)
  else
      Say(C, 14, H - 24, '灰阶：砖面亮、缝暗，Otsu 就是在这条直方图上找的分界', 8, CInk);
end;

procedure TTileForm.DrawPanels(const C: TCanvas; const W, H: Integer);
var
  S: TTileScene;
  I, N, L, T, R, B, X, Y, V, V0, MidY: Integer;
  MaxV, Scale, BandX0, BandX1, BandY0, BandY1: Integer;
  WTop, WBot: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '缝 沿 行、砖 沿 列', 10, CInk, True);
  Say(C, 14, 26, Format('全部像素里 %.1f%% 是缝；合格带 %.0f%%–%.0f%%',
    [S.DarkPct * 100, S.ShareLow * 100, S.ShareHigh * 100]), 8, CMuted);

  MaxV := 30;

  { left: the row profile, one horizontal bar per sampled row, top of the
    chart is the top of the picture }
  L := 74;
  T := 56;
  R := W div 2 - 16;
  B := H * 48 div 100;
  if B < T + 90 then B := T + 90;
  Box(C, L, T, R, B, CCardAlt);
  BandX0 := L + (R - L) * Round(S.ShareLow * 100) div MaxV;
  BandX1 := L + (R - L) * Round(S.ShareHigh * 100) div MaxV;
  Box(C, BandX0, T, BandX1, B, C_(226, 240, 230));

  N := S.RowProfCount;
  Scale := (R - L);
  if N > 0 then
    for I := 0 to N - 1 do
      begin
        Y := T + (B - T) * I div N;
        V := Round(S.RowProfAt(I) * 100);
        X := L + Scale * V div MaxV;
        if X > R then X := R;
        if S.RowProfAt(I) * 100 > S.ShareHigh * 100 then
            Seg(C, L, Y, X, Y, CAmber)
        else
            Seg(C, L, Y, X, Y, C_(120, 150, 190));
      end;
  Seg(C, L, T, L, B, CInk);
  MidY := L + Scale * Round(S.RowMean * 100) div MaxV;
  Seg(C, MidY, T, MidY, B, CRed, 2);
  Say(C, 8, T - 14, '行', 7, CMuted, True);
  Say(C, L, B + 4, '0', 7, CMuted);
  Say(C, R - 30, B + 4, '30%', 7, CMuted);
  Say(C, Math.Min(MidY + 4, R - 80), B + 4, FormatFloat('0.0', S.RowMean * 100) + '%',
    7, CRed, True);

  { right: the column profile, one vertical bar per sampled column }
  L := W div 2 + 34;
  T := 56;
  R := W - 20;
  B := H * 48 div 100;
  if B < T + 90 then B := T + 90;
  Box(C, L, T, R, B, CCardAlt);
  BandY0 := B - (B - T) * Round(S.ShareHigh * 100) div MaxV;
  BandY1 := B - (B - T) * Round(S.ShareLow * 100) div MaxV;
  Box(C, L, BandY0, R, BandY1, C_(226, 240, 230));

  N := S.ColProfCount;
  if N > 0 then
    for I := 0 to N - 1 do
      begin
        X := L + (R - L) * I div N;
        V := Round(S.ColProfAt(I) * 100);
        Y := B - (B - T) * V div MaxV;
        if Y < T then Y := T;
        if S.ColProfAt(I) * 100 > S.ShareHigh * 100 then
            Seg(C, X, Y, X, B, CAmber)
        else
            Seg(C, X, Y, X, B, C_(120, 150, 190));
      end;
  Seg(C, L, B, R, B, CInk);
  V0 := B - (B - T) * Round(S.ColMean * 100) div MaxV;
  Seg(C, L, V0, R, V0, CRed, 2);
  Say(C, L - 30, T - 14, '列', 7, CMuted, True);
  Say(C, L, B + 4, '0', 7, CMuted);
  Say(C, R - 30, B + 4, FormatFloat('0', S.Width) + ' px', 7, CMuted);
  Say(C, L + 4, Math.Min(V0 + 3, B - 12), FormatFloat('0.0', S.ColMean * 100) + '%',
    7, CRed, True);
  Say(C, L, T + 4, '30%', 7, CMuted);

  { lower: width against row, one dot per tile }
  L := 56;
  T := H * 48 div 100 + 46;
  R := W - 26;
  B := H - 44;
  if B < T + 70 then B := T + 70;
  Say(C, 14, T - 22, '砖 越 远 越 窄（横轴＝砖宽，纵轴＝在图里的行）', 9, CInk, True);
  Box(C, L, T, R, B, CCardAlt);

  WTop := S.WidthMed - S.Slope / 100 * (S.Height / 2);
  WBot := S.WidthMed + S.Slope / 100 * (S.Height / 2);
  if WBot <= WTop then WBot := WTop + 1;

  for I := 0 to S.Kept - 1 do
    begin
      X := L + Round((R - L) * (S.TileAt(I).X1 - S.TileAt(I).X0 + 1 - WTop * 0.6)
        / (WBot * 1.4 - WTop * 0.6));
      Y := T + Round((B - T) * S.TileAt(I).Cy / S.Height);
      if X < L then X := L;
      if X > R then X := R;
      if Y < T then Y := T;
      if Y > B then Y := B;
      if S.TileAt(I).Edge then DotMark(C, X, Y, 3, CAmber)
      else DotMark(C, X, Y, 3, CBlue);
    end;

  { the fit, one straight line: wide at the bottom of the picture }
  Seg(C, L + Round((R - L) * (WTop - WTop * 0.6) / (WBot * 1.4 - WTop * 0.6)), T,
    L + Round((R - L) * (WBot - WTop * 0.6) / (WBot * 1.4 - WTop * 0.6)), B, CRed, 2);
  Say(C, L, B + 4, FormatFloat('0', WTop), 7, CMuted);
  Say(C, R - 34, B + 4, FormatFloat('0', WBot), 7, CMuted);

  Say(C, 14, H - 24, Format('斜率 %.1f px/100 行，近处是远处的 %.2f 倍：照片有透视，'
    + '所以"砖宽"只能用中位，不能用一个数', [S.Slope, S.Gain]), 7, CInk, True);
end;

procedure TTileForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TTileForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawWall(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TTileForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawPanels(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TTileForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('掩膜：深色是缝，浅色是砖面')
  else if FMode = 2 then UpdateStatus('灰阶：Otsu 在这条直方图上找分界')
  else UpdateStatus('绿框整块，琥珀框贴边');
end;

procedure TTileForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('tiles', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('id,x0,y0,x1,y1,width,height,area,cx,cy,edge');
    for I := 0 to FScene.Kept - 1 do
      Lst.Add(Format('%d,%d,%d,%d,%d,%d,%d,%d,%.1f,%.1f,%s',
        [I + 1, FScene.TileAt(I).X0, FScene.TileAt(I).Y0, FScene.TileAt(I).X1,
        FScene.TileAt(I).Y1, FScene.TileAt(I).X1 - FScene.TileAt(I).X0 + 1,
        FScene.TileAt(I).Y1 - FScene.TileAt(I).Y0 + 1, FScene.TileAt(I).Area,
        FScene.TileAt(I).Cx, FScene.TileAt(I).Cy,
        BoolToStr(FScene.TileAt(I).Edge, True)]));
    Lst.Add(Format('summary,,,,,%.0f,,,%.2f,%.2f,',
      [FScene.WidthMed, FScene.Slope, FScene.Gain]));
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TTileForm.BtnAboutClick(Sender: TObject);
var
  S: TTileScene;
begin
  S := FScene;
  ShowMessage('演示 351 ／ 瓷砖墙：一张实拍鱼鳞砖的近照，站姿拍摄。' + sLineBreak + sLineBreak
    + Format('Otsu 自己找出分界 %d；低于它的算缝，占 %.1f%%。'
    + '1 px 开运算先把一道划痕剪掉，否则它会被当成一条缝。', [S.Level, S.DarkPct * 100])
    + sLineBreak + sLineBreak
    + Format('沿行统计是 %.1f%%，沿列统计是 %.1f%%。两个方向读同一张掩膜，'
    + '应当差不多；差得远就说明掩膜是条纹状的，不是网格。', [S.RowMean * 100, S.ColMean * 100])
    + sLineBreak + sLineBreak
    + Format('砖是 4 邻连通域数出来的：%d 块（面积 ≥%d px），其中 %d 块贴边被切。'
    + '砖宽中位 %.0f px，变异 %.0f%%。', [S.Kept, MinArea, S.EdgeTiles, S.WidthMed,
    S.WidthCv * 100])
    + sLineBreak + sLineBreak
    + Format('砖宽对行做最小二乘，斜率 %.2f px/100 行，近处是远处的 %.2f 倍。'
    + '这就是透视：同一面墙，上面的砖天生就窄，所以砖宽只能说中位，'
    + '不能拿一块砖的宽度去代表整面墙。', [S.Slope, S.Gain])
    + sLineBreak + sLineBreak
    + Format('账：年产 %.0f 万 m²，抽检 %.0f%%＝%.0f 万 m²，%.0f 分钟/100 m²，'
    + '%.0f 元/时 → 人工 %.1f 万；缺陷 %.1f%%、人工只抓到 %.0f%% → 返工 %.1f 万；'
    + '上视觉抓到 %.0f%% → %.1f 万；相机 %.1f 万。净省 %.1f 万/年，合 %.3f 元/m²。',
    [S.M2PerYear / 10000, S.InspectShare * 100, S.InspectArea / 10000,
    S.MinutesPer100M2, S.YuanPerHour, S.LaborSaved / 10000, S.DefectShare * 100,
    S.ManualCatchShare * 100, S.ReworkBefore / 10000, S.CameraCatchShare * 100,
    S.ReworkAfter / 10000, S.CameraCost / 10000, S.GainPerYear / 10000, S.GainPerM2]));
end;

procedure TTileForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TTileForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the right card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(420, PaintCheck.ClientHeight);
    DrawPanels(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TTileForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TTileForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TTileForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TTileForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
