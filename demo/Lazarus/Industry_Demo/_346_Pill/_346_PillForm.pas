unit _346_PillForm;

{

  Window for demo 346 - tablets that touch (LCL).

  Ported from S:\Industry_Demo\_346_Pill\_346_PillForm.pas (VCL).

  Left card is the real photograph with the work drawn on top: every kept
  component gets a box, components that are too big for one tablet get a red
  box, and every marker from the distance transform gets a cross.  Blue boxes
  plus crosses is the honest count.

  Right card is the three-answer stack and the area histogram that explains
  why the filter exists.

      header
      KPI (components / kept / markers / per touch)
      +----------------------------+----------------------+
      | photo + boxes + crosses    | three counts + areas |
      +----------------------------+----------------------+
      bottom: picker (what to overlay), export, about

  Port notes:
    * the two offsets inside DrawPhoto are called PicLeft / PicTop: a local
      named Left or Top binds silently to TControl's published property on FPC
      (defect of demo 345) and the picture would be drawn at window coordinates;
    * `TPath.Combine` and `SameText` are replaced (no System.IOUtils here, and
      SameText inside a GUI process reaches the locale - EOSError 6, defect #19);
    * the photo is read from `<exe prefix>_pill_cluster.jpg` next to the exe, so
      the exe plus that one file can be copied anywhere;
    * the picker opens on item 0 (boxes + peaks); its index moves to FormShow
      behind FSilent (defect #19), and `ComboPickChange` ignores the index the
      combo sets before that;
    * `L.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the csv
      goes through `DemoWriteCsv`;
    * the source's unused `FOutDir` field is dropped and its GetDC/BitBlt
      window capture is replaced by the host `CaptureForm`.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _346_PillScene;

type
  TPillForm = class(TForm)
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
    FScene: TPillScene;
    FImg: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadImage;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPhoto(const C: TCanvas; const W, H: Integer);
    procedure DrawCounts(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  PillForm346: TPillForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_346_Pill';
  CMinArea = 260;
  { typed, so the bar and the box rule are the same numbers the source means }
  BarScale: Double = 0.62;
  TouchFactor: Double = 1.6;
  { the smallest median the "one touch" arithmetic will divide by }
  SmallMed: Double = 0.01;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

function IfThenColor(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

{ ASCII compare: SameText would call into the locale (defect #19) }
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

procedure TPillForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('346 pill count');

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

  Caption := '346 数药片 — 连成一坨的一片，比数少的更贵';
  LblTitle.Caption := '数 不 清 的 那 一 坨';
  LblSub.Caption := '346 · 白片黑盘 · Otsu 分割 · 连通域 vs 距离变换峰';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '原 图 上 干 活';
  LblPhotoTag.Caption := '红框＝疑似多片粘连；蓝框＝单片；＋＝距离变换峰';
  LblCheckTitle.Caption := '三 个 答 案';
  LblCheckTag.Caption := '连通域 / 面积闸 / 分水岭峰';

  LblPickCap.Caption := '叠加层';
  BtnExport.Caption := '导出逐片面积';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('框 + 峰（全开）');
  ComboPick.Items.Add('只看框');
  ComboPick.Items.Add('只看峰');

  FImg := Graphics.TBitmap.Create;

  FScene := TPillScene.Create;
  try
    FScene.Prepare;
    LoadImage;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TPillForm.LoadImage;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  Row: PByteArray;
  X, Y, W, H: Integer;
  Fn: string;
begin
  { the same decoder the scene uses: fcl-image into a TFPMemoryImage, then one
    row-wise copy into a pf24bit bitmap (B, G, R per pixel).  The scene unit's
    header explains why TBitmap is not asked to decode the file itself. }
  Fn := DemoOutFile('pill_cluster', '.jpg');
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
    FImg.PixelFormat := pf24bit;
    FImg.SetSize(W, H);
    for Y := 0 to H - 1 do
      begin
        Row := PByteArray(FImg.ScanLine[Y]);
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

procedure TPillForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FImg.Free;
end;

procedure TPillForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is "boxes plus peaks", the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('三个数字并排站着，谁也别说自己是对的');
end;

procedure TPillForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPillForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，照片按新的框内比例重排');
  FReady := True;
end;

procedure TPillForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the photo takes 60 % of the body and the counts keep a
    320 px floor so the histogram still fits }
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
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 320 then CardPhoto.Width := W - 320;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TPillForm.UpdateKpi;
var
  S: TPillScene;
begin
  S := FScene;
  Cap1.Caption := '连 通 域';
  Val1.Caption := IntToStr(S.BlobCount);
  Det1.Caption := '数少了，粘一起的算一个';

  Cap2.Caption := '过 面 积 闸';
  Val2.Caption := IntToStr(S.KeptCount);
  Det2.Caption := '中位面积 ' + FormatFloat('0', S.MedianArea);

  Cap3.Caption := '分 水 岭 峰';
  Val3.Caption := IntToStr(S.MarkerCount);
  Det3.Caption := '一片一个峰，粘连拆开';

  Cap4.Caption := '每 个 区 域';
  Val4.Caption := FormatFloat('0.00', S.PiecesPerTouch) + ' 片';
  Det4.Caption := '超过 1 就是粘连';
end;

procedure TPillForm.UpdateStatus(const ANote: string);
var
  S: TPillScene;
begin
  S := FScene;
  LblStatus.Caption := Format('%d 连通域 ／ %d 过闸 ／ %d 峰 ／ 阈值 %d ／ 掩膜 %.1f%% ｜ %s',
    [S.BlobCount, S.KeptCount, S.MarkerCount, S.Level, S.MaskPct, ANote]);
end;

procedure TPillForm.DrawPhoto(const C: TCanvas; const W, H: Integer);
var
  S: TPillScene;
  I, PicLeft, PicTop, AW, AH: Integer;
  Sc, Sx, Sy: Double;
  P: TPoint;
  B: TPillBlob;
  { nested because they close over PicLeft / PicTop / Sx / Sy }
  function MX(const X: Double): Integer;
  begin
    Result := PicLeft + Round(X * Sx);
  end;
  function MY(const Y: Double): Integer;
  begin
    Result := PicTop + Round(Y * Sy);
  end;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '照片上直接量', 10, CInk, True);
  Say(C, 14, 26, Format('原图 %dx%d，Otsu 阈值 %d，掩膜占 %.1f%%', [S.Width, S.Height,
    S.Level, S.MaskPct]), 8, CMuted);

  PicLeft := 14;
  PicTop := 48;
  AW := W - 28;
  AH := H - PicTop - 40;
  if AH < 120 then AH := 120;

  if (FImg.Width > 0) and (FImg.Height > 0) then
    begin
      { fit the photo into the card, keep its aspect }
      if AW / FImg.Width < AH / FImg.Height then Sc := AW / FImg.Width
      else Sc := AH / FImg.Height;
      AW := Round(FImg.Width * Sc);
      AH := Round(FImg.Height * Sc);
      C.Brush.Style := bsSolid;
      C.StretchDraw(Rect(PicLeft, PicTop, PicLeft + AW, PicTop + AH), FImg);
      C.Brush.Style := bsClear;
      C.Pen.Color := CMuted;
      C.Rectangle(PicLeft, PicTop, PicLeft + AW, PicTop + AH);
      C.Pen.Width := 1;
    end;
  Sx := AW / Math.Max(1, S.Width);
  Sy := AH / Math.Max(1, S.Height);

  if FMode = 0 then
    begin
      for I := 0 to S.BlobCount - 1 do
        begin
          B := S.Blob(I);
          if B.Area < 20 then Continue;
          if B.Kept and (B.Area > TouchFactor * S.MedianArea) then
            C.Pen.Color := CRed
          else if B.Kept then
            C.Pen.Color := CBlue
          else
            C.Pen.Color := C_(150, 146, 138);
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(MX(B.X1), MY(B.Y1), MX(B.X2) + 1, MY(B.Y2) + 1);
          C.Pen.Width := 1;
        end;
    end;

  if FMode = 2 then
    begin
      for I := 0 to S.BlobCount - 1 do
        begin
          B := S.Blob(I);
          if B.Area < CMinArea then Continue;
          C.Pen.Color := C_(150, 146, 138);
          C.Brush.Style := bsClear;
          C.Rectangle(MX(B.X1), MY(B.Y1), MX(B.X2) + 1, MY(B.Y2) + 1);
        end;
      for I := 0 to S.MarkerCount - 1 do
        begin
          P := S.Marker(I);
          C.Pen.Color := CRed;
          C.Pen.Width := 2;
          C.MoveTo(MX(P.X) - 5, MY(P.Y));
          C.LineTo(MX(P.X) + 5, MY(P.Y));
          C.MoveTo(MX(P.X), MY(P.Y) - 5);
          C.LineTo(MX(P.X), MY(P.Y) + 5);
          C.Pen.Width := 1;
        end;
    end
  else if FMode = 0 then
    begin
      for I := 0 to S.MarkerCount - 1 do
        begin
          P := S.Marker(I);
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.MoveTo(MX(P.X) - 5, MY(P.Y));
          C.LineTo(MX(P.X) + 5, MY(P.Y));
          C.MoveTo(MX(P.X), MY(P.Y) - 5);
          C.LineTo(MX(P.X), MY(P.Y) + 5);
          C.Pen.Width := 1;
        end;
    end;

  Say(C, 14, H - 22, Format('红框 %d 个：面积超过中位数的 1.6 倍', [S.TouchingBlobs]),
    8, CRed, True);
end;

procedure TPillForm.DrawCounts(const C: TCanvas; const W, H: Integer);
var
  S: TPillScene;
  Y, BarW, I, Bucket: Integer;
  Buckets: array [0 .. 5] of Integer;
  MaxB, Fill, Area, Med: Integer;
  Txt: string;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  BarW := W - 28;

  Say(C, 14, 6, '三个答案', 10, CInk, True);
  Say(C, 14, 24, '同一张图，三种数法，三个数', 8, CMuted);

  Y := 48;
  Say(C, 14, Y, '连通域（会数少）', 8, CMuted);
  SayNum(C, W - 14, Y, IntToStr(S.BlobCount) + ' 个', 12, C_(150, 146, 138), True);
  Inc(Y, 26);
  Say(C, 14, Y, '过面积闸（丢掉碎屑）', 8, CMuted);
  SayNum(C, W - 14, Y, IntToStr(S.KeptCount) + ' 个', 12, CBlue, True);
  Inc(Y, 26);
  Say(C, 14, Y, '距离变换峰（拆开粘连）', 8, CMuted);
  SayNum(C, W - 14, Y, IntToStr(S.MarkerCount) + ' 个', 12, CRed, True);

  Inc(Y, 32);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 6);

  Say(C, 14, Y, '逐片面积分布', 9, CInk, True);
  Inc(Y, 22);
  for I := 0 to 5 do Buckets[I] := 0;
  Med := Round(S.MedianArea);
  for I := 0 to S.BlobCount - 1 do
    begin
      Area := S.Blob(I).Area;
      if Area < CMinArea then Bucket := 0
      else if Area < Med then Bucket := 1
      else if Area < Round(1.4 * Med) then Bucket := 2
      else if Area < Round(2.0 * Med) then Bucket := 3
      else if Area < Round(3.0 * Med) then Bucket := 4
      else Bucket := 5;
      Inc(Buckets[Bucket]);
    end;
  MaxB := 1;
  for I := 0 to 5 do
    if Buckets[I] > MaxB then MaxB := Buckets[I];
  for I := 0 to 5 do
    begin
      Txt := '<闸';
      case I of
        1: Txt := '小片';
        2: Txt := '单片';
        3: Txt := '1.4x';
        4: Txt := '2x';
        5: Txt := '3x+';
      end;
      Say(C, 14, Y, Txt, 7, CMuted);
      Fill := Round(BarW * BarScale * Buckets[I] / MaxB);
      Box(C, 56, Y + 1, 56 + Math.Max(2, Fill), Y + 9,
        IfThenColor(I >= 3, CRed, CBlue));
      SayNum(C, W - 14, Y, IntToStr(Buckets[I]), 7, CInk);
      Inc(Y, 15);
    end;

  Inc(Y, 8);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 6);

  if Y + 20 < H then
    begin
      Say(C, 14, Y, Format('拆出来 %d 片，都是少数的。', [S.ExtraFromSplit]), 8, CRed, True);
      Inc(Y, 18);
      Say(C, 14, Y, '盒装 30 片：少 1 片整盒报废。', 8, CInk);
      Inc(Y, 16);
      Say(C, 14, Y, Format('按连通域数，每 %d 盒就错一盒。', [Math.Max(1, Round(30 / Math.Max(SmallMed,
        S.PiecesPerTouch)))]), 8, CMuted);
    end;
end;

procedure TPillForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPillForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPhoto(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPillForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawCounts(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPillForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('只留框：看粘连的地方框有多宽')
  else if FMode = 2 then UpdateStatus('只留峰：粘连里出现了两个十字')
  else UpdateStatus('框和峰一起看：一个框里几个十字，就是几片');
end;

procedure TPillForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  B: TPillBlob;
  Fn: string;
begin
  Fn := DemoOutFile('blobs', '.csv');
  L := TStringList.Create;
  try
    L.Add('id,area,x1,y1,x2,y2,cx,cy,kept,touching');
    for I := 0 to FScene.BlobCount - 1 do
      begin
        B := FScene.Blob(I);
        L.Add(Format('%d,%d,%d,%d,%d,%d,%.1f,%.1f,%d,%d', [I, B.Area, B.X1, B.Y1,
          B.X2, B.Y2, B.Cx, B.Cy, Ord(B.Kept),
          Ord(B.Kept and (B.Area > TouchFactor * FScene.MedianArea))]));
      end;
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPillForm.BtnAboutClick(Sender: TObject);
var
  S: TPillScene;
begin
  S := FScene;
  ShowMessage('演示 346 ／ 数药片：一张 800×600 的真实俯拍，白片黑盘。'
    + sLineBreak + sLineBreak
    + Format('Otsu 阈值 %d，掩膜占 %.1f%%。四邻连通域数出 %d 个，'
      + '面积闸留下 %d 个，距离变换峰找到 %d 个。',
      [S.Level, S.MaskPct, S.BlobCount, S.KeptCount, S.MarkerCount])
    + sLineBreak + sLineBreak
    + Format('连通域少数的原因很直白：两片挨在一起，四邻接就把它们连成一个。'
      + '平均每个区域 %.2f 片，%d 个区域面积超过中位数的 1.6 倍。',
      [S.PiecesPerTouch, S.TouchingBlobs])
    + sLineBreak + sLineBreak
    + '距离变换给每片一个内切圆深度，深度图上的局部峰就是片的中心。'
    + '一片一个峰，粘连自然被拆开 —— 这就是分水岭的种子。'
    + sLineBreak + sLineBreak
    + '所以药房那台数片机如果只有连通域，每盒 30 片都会少数；'
    + '按片卖的时候，少数的那部分是自己吃进的成本。');
end;

procedure TPillForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TPillForm.SavePreview(const AFileName: string): Boolean;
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
    DrawPhoto(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPillForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPillForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPillForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPillForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
