unit _352_SteelForm;

{

  Window for demo 352 - one pain point, three routes (LCL).

  Ported from S:\Industry_Demo\_352_Steel\_352_SteelForm.pas (VCL).

  Left card is the photograph with one route's finds drawn over it: red for
  the long ones (the rejects), amber for the short ones (the false reviews).
  The picker switches routes, so the same picture shows three different
  opinions.

  Right card is the three bills, one bar each, split into what the money is
  spent on: missed scratches, false reviews, compute.  The segments are drawn
  to scale against the worst bill, which is why the compute sliver is a
  hairline - that is the whole argument of the demo.

      header
      KPI (bill A / bill B / bill C / saved)
      +----------------------------+----------------------+
      | photo + one route's finds  | three bills, split   |
      +----------------------------+----------------------+
      bottom: route picker, export, about

  Port notes:
    * the photo is decoded with fcl-image into a 24 bit bitmap,
      TBitmap.Assign(TPngImage) leaves zero pixels on LCL (346-352);
    * `L`/`T` became `PicLeft`/`PicTop` inside the drawing methods, because a
      local called `Top` compiles as the form's own property (345 defect);
    * the picker's index is set in FormShow behind FSilent (defect #19);
    * the export goes through `DemoWriteCsv`, the window capture through the
      host `CaptureForm`;
    * the preview is the RIGHT card (DrawBills) at 520 x 400 minimum, which is
      what the source asks for.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _352_SteelScene;

type
  TSteelForm = class(TForm)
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
    FScene: TSteelScene;
    FPhoto: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPhoto;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawFinds(const C: TCanvas; const W, H: Integer);
    procedure DrawBills(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  SteelForm352: TSteelForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_352_Steel';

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

{ the sample lives next to the exe under the exe's own prefix; the png is the
  one this demo was written against (800 x 533, asserted by the scene) }
function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_steel_scratches', '.png');
  C[1] := DemoOutFile('photos_abrasive', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

procedure TSteelForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('352 steel scratches, three routes');

  CDesk := C_(232, 232, 230);
  CCard := C_(252, 252, 251);
  CCardAlt := C_(243, 243, 241);
  CRule := C_(208, 208, 205);
  CInk := C_(26, 28, 30);
  CMuted := C_(114, 116, 118);
  CRed := C_(168, 44, 40);
  CGreen := C_(24, 104, 74);
  CBlue := C_(34, 70, 128);
  CAmber := C_(188, 130, 28);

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

  Caption := '352 拉丝钢划痕 — 一个痛点，三条路线，三张账单';
  LblTitle.Caption := '三 条 路，谁 便 宜';
  LblSub.Caption := '352 · 实拍拉丝钢 · 全局门线 / 沿毛丝方向 / 暗通道残差';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '同 一 张 图，三 种 看 法';
  LblPhotoTag.Caption := '红框＝最长的那一块，琥珀＝短块；框大不等于划痕长';
  LblCheckTitle.Caption := '三 张 账 单';
  LblCheckTag.Caption := '漏检、误判、算力，按最贵的那张等比缩';

  LblPickCap.Caption := '看哪条路线';
  BtnExport.Caption := '导出三条清单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('A 全局门线');
  ComboPick.Items.Add('B 沿毛丝方向');
  ComboPick.Items.Add('C 暗通道残差');

  FPhoto := Graphics.TBitmap.Create;

  FScene := TSteelScene.Create;
  try
    FScene.Prepare(SamplePath);
    LoadPhoto;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TSteelForm.LoadPhoto;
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

procedure TSteelForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPhoto.Free;
end;

procedure TSteelForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is route A, the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('三条路线都跑完了，账在右边');
end;

procedure TSteelForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TSteelForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，三张账单按新宽度重画');
  FReady := True;
end;

procedure TSteelForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the photo takes 52 % of the body here, because the bills
    are three short bars and do not need the room the tile charts did }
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
  CardPhoto.Width := W * 52 div 100;
  if CardPhoto.Width < 380 then CardPhoto.Width := 380;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 260 then CardPhoto.Width := 260;
end;

procedure TSteelForm.UpdateKpi;
var
  S: TSteelScene;
begin
  S := FScene;
  Cap1.Caption := 'A 全 局 门 线';
  Val1.Caption := FormatFloat('0', S.RouteAt(0).Total / 10000) + ' 万';
  Det1.Caption := Format('%d 条候选，%d 条长，漏 %.0f%%',
    [S.RouteAt(0).Candidates, S.RouteAt(0).LongCount, S.RouteAt(0).MissRate * 100]);

  Cap2.Caption := 'B 沿 毛 丝 方 向';
  Val2.Caption := FormatFloat('0', S.RouteAt(1).Total / 10000) + ' 万';
  Det2.Caption := Format('%d 条候选，%d 条长，漏 %.0f%%',
    [S.RouteAt(1).Candidates, S.RouteAt(1).LongCount, S.RouteAt(1).MissRate * 100]);

  Cap3.Caption := 'C 暗 通 道 残 差';
  Val3.Caption := FormatFloat('0', S.RouteAt(2).Total / 10000) + ' 万';
  Det3.Caption := Format('%d 条候选，%d 条长，漏 %.0f%%',
    [S.RouteAt(2).Candidates, S.RouteAt(2).LongCount, S.RouteAt(2).MissRate * 100]);

  Cap4.Caption := '最 贵 减 最 省';
  Val4.Caption := FormatFloat('0', S.SavedPerYear / 10000) + ' 万';
  Det4.Caption := Format('选 %s，少花这么多/年',
    [S.RouteAt(S.BestRoute).Tag]);
end;

procedure TSteelForm.UpdateStatus(const ANote: string);
var
  S: TSteelScene;
begin
  S := FScene;
  LblStatus.Caption := Format('A %.0f 万 ／ B %.0f 万 ／ C %.0f 万 ／ 省 %.0f 万/年 ／ %s',
    [S.RouteAt(0).Total / 10000, S.RouteAt(1).Total / 10000,
    S.RouteAt(2).Total / 10000, S.SavedPerYear / 10000, ANote]);
end;

procedure TSteelForm.DrawFinds(const C: TCanvas; const W, H: Integer);
var
  S: TSteelScene;
  PicLeft, PicTop, AW, AH, I, Sx, Sy, X0, Y0, X1, Y1, Rt, N: Integer;
  Sc: Double;
  Route: TRoute;
  Comp: TComp;
  Src: Graphics.TBitmap;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  Rt := FMode;
  if Rt > 2 then Rt := 2;
  Route := S.RouteAt(Rt);

  Say(C, 14, 6, '这 一 条 路 线 找 到 的', 10, CInk, True);
  Say(C, 14, 26, Format('%s · 门线 %.1f · 掩膜占 %.1f%% · %d 条（长 %d）· %.0f ms',
    [Route.Tag, Route.Door, Route.MaskShare * 100, Route.Candidates,
    Route.LongCount, Route.Ms]), 8, CMuted);

  PicLeft := 14;
  PicTop := 48;
  AW := W - 28;
  AH := H - PicTop - 52;
  if AH < 120 then AH := 120;

  if FMode = 2 then Src := S.MaskBitmap else Src := FPhoto;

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
  N := S.CompCount(Rt);
  C.Brush.Style := bsClear;
  for I := 0 to N - 1 do
    begin
      Comp := S.CompAt(Rt, I);
      X0 := PicLeft + Comp.X0 * Sx div 1000 - 2;
      Y0 := PicTop + Comp.Y0 * Sy div 1000 - 2;
      X1 := PicLeft + Comp.X1 * Sx div 1000 + 2;
      Y1 := PicTop + Comp.Y1 * Sy div 1000 + 2;
      if X1 < X0 + 4 then X1 := X0 + 4;
      if Y1 < Y0 + 4 then Y1 := Y0 + 4;
      if Comp.Len >= 150 then C.Pen.Color := CRed
      else C.Pen.Color := CAmber;
      C.Pen.Width := 2;
      C.Rectangle(X0, Y0, X1, Y1);
    end;
  C.Pen.Width := 1;
  C.Brush.Style := bsClear;

  Say(C, 14, H - 24, Format('红 %d 条长（最长 %d px）／ 琥珀 %d 条短；'
    + '框的大小要配填充率看：A 的最大框 238x133 只填 8%%，是一张网', [Route.LongCount,
    Route.LongestLen, Route.ShortCount]), 7, CInk, True);
end;

procedure TSteelForm.DrawBills(const C: TCanvas; const W, H: Integer);
var
  S: TSteelScene;
  I, PicLeft, Rt, BarTop, Bh, MaxTotal, Len, MLen, FLen, CLen, Best: Integer;
  Route: TRoute;
  TotTxt: string;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '三 张 账 单，同 一 个 年 产', 10, CInk, True);
  Say(C, 14, 26, Format('%.0f 万张/年 · 漏一张 %.0f 元 · 误判一张 %.3f 元 · 算力 %.0f 元/时',
    [S.SheetsPerYear / 10000, S.YuanPerMiss, S.YuanPerFalseReview,
    S.YuanPerComputeHour]), 8, CMuted);

  MaxTotal := 1;
  for I := 0 to 2 do
    if Round(S.RouteAt(I).Total) > MaxTotal then MaxTotal := Round(S.RouteAt(I).Total);

  PicLeft := 76;
  Rt := W - 96;
  BarTop := 60;
  Bh := (H - 120) div 4;
  if Bh < 22 then Bh := 22;
  if Bh > 56 then Bh := 56;
  Best := S.BestRoute;

  for I := 0 to 2 do
    begin
      Route := S.RouteAt(I);
      BarTop := 60 + I * (Bh + 26);
      Say(C, 12, BarTop + 2, Copy(Route.Tag, 1, 1), 12, CInk, True);
      Say(C, 12, BarTop + 22, Format('%.0f ms', [Route.Ms]), 7, CMuted);

      { the bar is scaled to the worst bill, so the segments are comparable
        across routes and not only within one }
      Len := Round((Rt - PicLeft) * Route.Total / MaxTotal);
      MLen := Round((Rt - PicLeft) * Route.MissLoss / MaxTotal);
      FLen := Round((Rt - PicLeft) * Route.FalseCost / MaxTotal);
      CLen := Len - MLen - FLen;
      if CLen < 2 then CLen := 2;
      Box(C, PicLeft, BarTop, PicLeft + MLen, BarTop + Bh, CRed);
      Box(C, PicLeft + MLen, BarTop, PicLeft + MLen + FLen, BarTop + Bh, CAmber);
      Box(C, PicLeft + MLen + FLen, BarTop, PicLeft + MLen + FLen + CLen,
        BarTop + Bh, C_(150, 152, 156));
      if I = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(PicLeft - 1, BarTop - 3, PicLeft + Len + 2, BarTop + Bh + 2);
          C.Pen.Width := 1;
          C.Brush.Style := bsClear;
          Say(C, PicLeft + Len + 8, BarTop + 2, '选这条', 9, CGreen, True);
        end;
      TotTxt := FormatFloat('0', Route.Total / 10000) + ' 万';
      Say(C, Rt + 4, BarTop + 2, TotTxt, 8, CInk, True);
      Say(C, PicLeft, BarTop + Bh + 3, Format('漏 %.0f ／ 误 %.0f ／ 算 %.2f 万（%d 条短）',
        [Route.MissLoss / 10000, Route.FalseCost / 10000, Route.ComputeCost / 10000,
        Route.ShortCount]), 7, CMuted);
    end;

  BarTop := 60 + 3 * (Bh + 26) + 4;
  Box(C, 12, BarTop, 34, BarTop + 10, CRed);
  Say(C, 40, BarTop - 2, '漏检损失', 8, CInk);
  Box(C, 108, BarTop, 130, BarTop + 10, CAmber);
  Say(C, 136, BarTop - 2, '误判复核', 8, CInk);
  Box(C, 204, BarTop, 226, BarTop + 10, C_(150, 152, 156));
  Say(C, 232, BarTop - 2, '算力（几乎看不见，这就是结论）', 8, CInk);

  Say(C, 14, H - 24, Format('漏检占 %s 的 %.1f%%，算力占 %.2f%%：省算力省不出钱，'
    + '少漏一条才是钱', [S.RouteAt(Best).Tag,
    S.RouteAt(Best).MissLoss / S.RouteAt(Best).Total * 100,
    S.RouteAt(Best).ComputeCost / S.RouteAt(Best).Total * 100]), 7, CRed, True);
end;

procedure TSteelForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TSteelForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawFinds(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TSteelForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawBills(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TSteelForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  case FMode of
    0: UpdateStatus('A：一个全局门线，什么都放进来');
    1: UpdateStatus('B：沿毛丝方向平滑，方向一致的划痕被抹掉');
  else
    UpdateStatus('C：减掉自己的邻域，毛丝一起没了');
  end;
end;

procedure TSteelForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I, K: Integer;
  One: TComp;
  Fn: string;
begin
  Fn := DemoOutFile('routes', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('route,id,x0,y0,x1,y1,area,len,long');
    for K := 0 to 2 do
      for I := 0 to FScene.CompCount(K) - 1 do
        begin
          One := FScene.CompAt(K, I);
          Lst.Add(Format('%s,%d,%d,%d,%d,%d,%d,%d,%s',
            [Copy(FScene.RouteAt(K).Tag, 1, 1), I + 1, One.X0, One.Y0, One.X1,
            One.Y1, One.Area, One.Len, BoolToStr(One.Len >= 150, True)]));
        end;
    Lst.Add('bill,,A,' + FormatFloat('0', FScene.RouteAt(0).Total) + ',,B,'
      + FormatFloat('0', FScene.RouteAt(1).Total) + ',,C,'
      + FormatFloat('0', FScene.RouteAt(2).Total));
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 ' + ExtractFileName(Fn) + '（三条清单＋三张账单）');
end;

procedure TSteelForm.BtnAboutClick(Sender: TObject);
var
  S: TSteelScene;
begin
  S := FScene;
  ShowMessage('演示 352 ／ 拉丝钢划痕：一张实拍旧板，深浅不一的划痕。'
    + sLineBreak + sLineBreak
    + '三条路线，三种想法：' + sLineBreak
    + 'A 灰阶→Sobel→一个全局门线→连通域。最简单，什么都放进来。' + sLineBreak
    + 'B 先找毛丝方向，沿它平滑，剩下的才算异常。原理对，但和毛丝同向的划痕被一起抹掉。'
    + sLineBreak
    + 'C 取暗通道，减去大半径邻域均值，看残差。划痕比它自己的邻域暗，与毛丝无关。'
    + sLineBreak + sLineBreak
    + Format('实测：A %d 条（长 %d，最长 %d px）；B %d 条（长 %d，最长 %d px，'
    + '毛丝方向 %.0f°）；C %d 条（长 %d，最长 %d px）。',
    [S.RouteAt(0).Candidates, S.RouteAt(0).LongCount, S.RouteAt(0).LongestLen,
    S.RouteAt(1).Candidates, S.RouteAt(1).LongCount, S.RouteAt(1).LongestLen,
    S.BrushDeg, S.RouteAt(2).Candidates, S.RouteAt(2).LongCount, S.RouteAt(2).LongestLen])
    + sLineBreak + sLineBreak
    + Format('账：%.0f 万张/年。漏检 %.0f 元/张，误判复核 %.3f 元/条，算力 %.0f 元/时。'
    + '漏检率 A %.0f%%、B %.0f%%、C %.0f%%。',
    [S.SheetsPerYear / 10000, S.YuanPerMiss, S.YuanPerFalseReview,
    S.YuanPerComputeHour, S.RouteAt(0).MissRate * 100, S.RouteAt(1).MissRate * 100,
    S.RouteAt(2).MissRate * 100])
    + sLineBreak + sLineBreak
    + Format('%s：总账 %.0f 万 ＝ 漏检 %.0f ＋ 误判 %.0f ＋ 算力 %.2f 万。',
    [S.RouteAt(0).Tag, S.RouteAt(0).Total / 10000, S.RouteAt(0).MissLoss / 10000,
    S.RouteAt(0).FalseCost / 10000, S.RouteAt(0).ComputeCost / 10000])
    + sLineBreak
    + Format('%s：总账 %.0f 万 ＝ 漏检 %.0f ＋ 误判 %.0f ＋ 算力 %.2f 万。',
    [S.RouteAt(1).Tag, S.RouteAt(1).Total / 10000, S.RouteAt(1).MissLoss / 10000,
    S.RouteAt(1).FalseCost / 10000, S.RouteAt(1).ComputeCost / 10000])
    + sLineBreak
    + Format('%s：总账 %.0f 万 ＝ 漏检 %.0f ＋ 误判 %.0f ＋ 算力 %.2f 万。',
    [S.RouteAt(2).Tag, S.RouteAt(2).Total / 10000, S.RouteAt(2).MissLoss / 10000,
    S.RouteAt(2).FalseCost / 10000, S.RouteAt(2).ComputeCost / 10000])
    + sLineBreak + sLineBreak
    + Format('三张账的差别不在算力：算力占 %.2f%%，漏检占 %.1f%%。'
    + '想省钱就别在毫秒上省，要在漏检率上省。',
    [S.RouteAt(S.BestRoute).ComputeCost / S.RouteAt(S.BestRoute).Total * 100,
    S.RouteAt(S.BestRoute).MissLoss / S.RouteAt(S.BestRoute).Total * 100]));
end;

procedure TSteelForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TSteelForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the right card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(400, PaintCheck.ClientHeight);
    DrawBills(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TSteelForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TSteelForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TSteelForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TSteelForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
