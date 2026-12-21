unit _373_CropForm;

{

  373 - the window.  Layout in _373_CropForm.dfm; this unit paints the two cards.

  Left: the field itself, twenty by twelve plots, each cell shaded by the dry
  matter that plot put on over the season, the weakest twenty-four outlined in
  white - those are the ones a zone map would hit first.

  Right: the five watering rules, one bar each, the bar being what the season
  earned after water and urea are paid for.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.jpeg, Vcl.Imaging.pngimage,
  _373_CropScene;

type
  TCropForm = class(TForm)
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
  private
    FScene: TCropScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    function LeafColor(AValue: Double; AMax: Double): TColor;
    procedure LayoutKpi;
    procedure UpdateKpi;
  public
    procedure Boot;
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

implementation

const
  ColBg = $00120F0C;
  ColCard = $001A1712;
  ColEdge = $003A3428;
  ColInk = $00F4F0E8;
  ColDim = $00A79E8C;
  ColFaint = $006E6656;
  ColOk = $0070C080;
  ColWeak = $00F0F0F0;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);

{$R *.dfm}

{ ------------------------------------------------------------------ helpers }

procedure TCropForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TCropForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TCropForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

function TCropForm.LeafColor(AValue: Double; AMax: Double): TColor;
var
  T: Double;
  R, G, B: Integer;
begin
  if AMax <= 0 then
    begin
      Result := $001A1A12;
      Exit;
    end;
  T := AValue / AMax;
  if T < 0 then T := 0;
  if T > 1 then T := 1;
  { dark olive through to young green: low plots read as bare ground }
  R := Round(46 + T * (96 - 46));
  G := Round(54 + T * (196 - 54));
  B := Round(38 + T * (74 - 38));
  Result := RGB(R, G, B);
end;

{ ------------------------------------------------------------------ left }

procedure TCropForm.DrawLeft(const AC: TCanvas);
var
  W, H, R, C, X, Y, CW, CH, Gap, Left, Top: Integer;
  V, MaxV, MinV, Sum, Mean: Double;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '240 个地块的苗情：颜色＝这一季攒下的干物质',
    '20 列 x 12 行；白框是最弱的 24 块，也就是分区管理要先去的地方（图为 R5 那一版）');

  { the field is uniformly good, so shade on min..max, not on 0..max, or every
    cell comes out the same green and the card says nothing }
  MaxV := 0.0001;
  MinV := 1.0E9;
  Sum := 0;
  for R := 0 to CropRows - 1 do
    for C := 0 to CropCols - 1 do
      begin
        V := FScene.PlotFinal(R, C);
        Sum := Sum + V;
        if V > MaxV then MaxV := V;
        if V < MinV then MinV := V;
      end;
  Mean := Sum / PlotCount;
  if MaxV - MinV < 0.001 then MaxV := MinV + 0.001;

  Gap := 3;
  Left := 22;
  Top := 90;
  CW := (W - 2 * 22 - (CropCols - 1) * Gap) div CropCols;
  CH := (H - Top - 104 - (CropRows - 1) * Gap) div CropRows;

  for R := 0 to CropRows - 1 do
    for C := 0 to CropCols - 1 do
      begin
        X := Left + C * (CW + Gap);
        Y := Top + R * (CH + Gap);
        V := FScene.PlotFinal(R, C);
        AC.Brush.Color := LeafColor(V - MinV, MaxV - MinV);
        if FScene.IsWeak(R, C) then
          begin
            AC.Pen.Color := ColWeak;
            AC.Pen.Width := 2;
          end
        else
          begin
            AC.Pen.Color := ColCard;
            AC.Pen.Width := 1;
          end;
        AC.Rectangle(X, Y, X + CW, Y + CH);
      end;
  AC.Pen.Width := 1;

  TextAt(AC, 22, H - 60, Format('全田 %.1f 吨，24 公顷折 %.1f 吨/公顷；最弱的一角在左下：地势低、排水差。',
    [FScene.Method(FScene.BestMethod).YieldT,
     FScene.Method(FScene.BestMethod).YieldT / 24]), ColDim, 10, False);
  if H >= 520 then
    TextAt(AC, 22, H - 34, '同一块地，R2 靠眼睛看的时候它已经停长三天了；R5 提前两天给它加水加氮。', ColFaint, 9, False);
end;

{ ----------------------------------------------------------------- right }

procedure TCropForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, BarX, BarMax, BarLen, Pitch: Integer;
  M: TMethodInfo;
  Col: TColor;
  MaxNet, Share: Double;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五种管法：同一块地、同一场雨',
    '条长＝扣掉水费和尿素之后剩下多少钱；右边的钱已经是净收入');

  MaxNet := 1;
  for I := 1 to 5 do
    if FScene.Method(I).Net > MaxNet then MaxNet := FScene.Method(I).Net;

  BarX := 200;
  BarMax := W - 20 - 132 - BarX;
  if BarMax < 60 then BarMax := 60;

  Pitch := (H - 240) div 5;
  if Pitch > 66 then Pitch := 66;
  if Pitch < 48 then Pitch := 48;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 96 + (I - 1) * Pitch;
      Col := ColRoute[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);

      Share := M.Net / MaxNet;
      BarLen := Round(Share * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + 4, BarX + Max(3, BarLen), Y + 14);

      RightAt(AC, W - 20, Y, Format('%.1f 万元', [M.Net / 10000]), Col, 10,
        I = FScene.BestMethod);

      TextAt(AC, 46, Y + 20, M.Note, ColDim, 8, False);
      RightAt(AC, W - 20, Y + 20, Format('收 %.0f 吨', [M.YieldT]), ColFaint, 8, False);
    end;

  Y := 96 + 5 * Pitch + 2;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  TextAt(AC, 18, Y + 10, Format('净收入最高的是 %s %s：%.1f 万元。',
    [M.Key, M.Name, M.Net / 10000]), ColInk, 11, True);
  TextAt(AC, 18, Y + 36, Format('固定日历多浇 %.0f m3 只多收 %.1f 吨；看叶子省水，却少收 %.0f 吨。',
    [FScene.Method(1).WaterM3 - M.WaterM3, FScene.Method(1).YieldT - M.YieldT, M.YieldT - FScene.Method(2).YieldT]), ColDim, 9, False);
  TextAt(AC, 18, Y + 58, '水和肥都不缺，缺的是「哪块地现在缺」。', ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ form }

procedure TCropForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TCropForm.LayoutKpi;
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

procedure TCropForm.Boot;
begin
  if FScene <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TCropScene.Create;
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TCropForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TCropForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TCropForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TCropForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TCropForm.UpdateKpi;
var
  M, M1: TMethodInfo;
begin
  M := FScene.Method(FScene.BestMethod);
  M1 := FScene.Method(1);
  k1.Caption := '五种管法里净收入最高的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它一季收多少吨';
  k2v.Caption := Format('%.1f 吨', [M.YieldT]);
  k3.Caption := '它比固定日历省多少水';
  k3v.Caption := Format('%.0f m3', [M1.WaterM3 - M.WaterM3]);
  k4.Caption := '扣掉水肥之后净赚多少';
  k4v.Caption := Format('%.1f 万元', [M.Net / 10000]);
  lblSub.Caption := Format('240 个地块 · 30 天 · 全季雨量 %.0f mm · 五种浇水追肥办法',
    [FScene.RainTotal]);
end;

procedure TCropForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TCropForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TCropForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TCropForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Jpg: TJPEGImage;
  Png: TPngImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  try
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    DC := GetDC(Handle);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, 0, 0, SRCCOPY);
    finally
      ReleaseDC(Handle, DC);
    end;
    if SameText(ExtractFileExt(AFile), '.jpg') then
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.Assign(Bmp);
          Jpg.CompressionQuality := 88;
          Jpg.SaveToFile(AFile);
        finally
          Jpg.Free;
        end;
      end
    else
      begin
        Png := TPngImage.Create;
        try
          Png.Assign(Bmp);
          Png.SaveToFile(AFile);
        finally
          Png.Free;
        end;
      end;
    Result := True;
  finally
    Bmp.Free;
  end;
end;

function TCropForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TCropForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, R, C: Integer;
  M: TMethodInfo;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  L := TStringList.Create;
  try
    L.Add('rule,name,note,yield_t,water_m3,urea_kg,cost,net,mean_canopy');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        L.Add(Format('%s,%s,%s,%.2f,%.0f,%.0f,%.0f,%.0f,%.3f',
          [M.Key, M.Name, M.Note, M.YieldT, M.WaterM3, M.UreaKg, M.Cost,
           M.Net, M.MeanCanopy]));
      end;
    L.Add('');
    L.Add('row,col,dry_matter,weakest_quarter');
    for R := 0 to CropRows - 1 do
      for C := 0 to CropCols - 1 do
        L.Add(Format('%d,%d,%.3f,%d',
          [R + 1, C + 1, FScene.PlotFinal(R, C), Ord(FScene.IsWeak(R, C))]));
    L.SaveToFile(DemoOutFile('crop', '.csv'), TEncoding.UTF8);
    ShowMessage('已导出：' + DemoOutFile('crop', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TCropForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '24 公顷麦田切成 20 x 12 共 240 个 0.1 公顷的地块，逐日重放 30 天。' + sLineBreak +
    '每块地有自己的持水量、氮量和排水系数；每天长势按 logistic 走一步，' + sLineBreak +
    '受水和氮里更缺的那一个压制；蒸发蒸腾按冠层大小扣水，氮随长势消耗。' + sLineBreak +
    sLineBreak +
    '五种管法：' + sLineBreak +
    'R1 固定日历：三天一水、十天一肥，不看天。' + sLineBreak +
    'R2 看叶子：叶子发黄且土很干才浇，一次肥不追。' + sLineBreak +
    'R3 只看墒情：探头干就浇，一季追两次肥。' + sLineBreak +
    'R4 墒情 + 长势：土干或长势停才浇，氮低于 0.42 补肥。' + sLineBreak +
    'R5 分区变量：每块地各判各的，最弱的一成加水加氮。' + sLineBreak +
    sLineBreak +
    '账：2600 元/吨、水 1.4 元/m3、尿素 4.2 元/kg；左图是 R5 那一版收完的地块干物质。');
end;

end.
