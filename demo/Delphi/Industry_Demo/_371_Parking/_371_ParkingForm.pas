unit _371_ParkingForm;

{

  371 - the window.  Layout in _371_ParkingForm.dfm; this unit paints the two cards.

  Left: the deck itself, twelve columns by ten rows, each cell shaded by how long
  that space was occupied over the month - the five hottest are outlined white.

  Right: the five ways of selling the same deck, one bar each, the bar being the
  month's takings, with the cars that had to be turned away beside it.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.jpeg, Vcl.Imaging.pngimage,
  _371_ParkingScene;

type
  TParkingForm = class(TForm)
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
    FScene: TParkingScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    function HeatColor(AValue: Double; AMax: Double): TColor;
    procedure UpdateKpi;
    procedure LayoutKpi;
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
  ColHot = $00F0F0F0;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);

{$R *.dfm}

{ ------------------------------------------------------------------ helpers }

procedure TParkingForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TParkingForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TParkingForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

function TParkingForm.HeatColor(AValue: Double; AMax: Double): TColor;
var
  T: Double;
  R, G, B: Integer;
begin
  if AMax <= 0 then
    begin
      Result := $00282018;
      Exit;
    end;
  T := AValue / AMax;
  if T < 0 then T := 0;
  if T > 1 then T := 1;
  { cold slate -> amber, no red: red is kept for the turned-away numbers }
  R := Round(38 + T * (232 - 38));
  G := Round(40 + T * (168 - 40));
  B := Round(46 + T * (52 - 46));
  Result := RGB(R, G, B);
end;

{ ------------------------------------------------------------------ left }

procedure TParkingForm.DrawLeft(const AC: TCanvas);
var
  W, H, R, C, X, Y, CW, CH, Gap, Left, Top, MaxCell: Integer;
  U, MaxU, MinU: Double;
  Cell: TRect;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '120 个车位：颜色＝这个位一个月里被占着的时间',
    '12 列 x 10 行，白框是占用最狠的五个位；越靠坡道越挤');

  Gap := 4;
  Left := 22;
  Top := 92;
  CW := (W - 2 * 22 - (SpaceCols - 1) * Gap) div SpaceCols;
  CH := (H - Top - 74 - (SpaceRows - 1) * Gap) div SpaceRows;
  MaxCell := Min(CW, CH);

  MaxU := 0;
  MinU := 1;
  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      begin
        if FScene.Util(R, C) > MaxU then MaxU := FScene.Util(R, C);
        if FScene.Util(R, C) < MinU then MinU := FScene.Util(R, C);
      end;
  if MaxU - MinU < 0.001 then MaxU := MinU + 0.001;

  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      begin
        X := Left + C * (CW + Gap);
        Y := Top + R * (CH + Gap);
        U := FScene.Util(R, C);
        AC.Brush.Color := HeatColor(U - MinU, MaxU - MinU);
        if FScene.IsHot(R, C) then
          begin
            AC.Pen.Color := ColHot;
            AC.Pen.Width := 2;
          end
        else
          begin
            AC.Pen.Color := ColEdge;
            AC.Pen.Width := 1;
          end;
        Cell := Rect(X, Y, X + CW, Y + CH);
        AC.Rectangle(Cell);
        if FScene.IsHot(R, C) then
          TextAt(AC, X + 5, Y + CH div 2 - 9, Format('%.0f%%', [U * 100]),
            $00101008, 9, True);
      end;

  AC.Pen.Width := 1;
  AC.Pen.Color := ColEdge;
  AC.Brush.Style := bsClear;
  TextAt(AC, 22, H - 52, Format('整层月均占用 %.0f%%，高峰时 %.0f%%；五个最挤的位都在坡道这一侧。',
    [FScene.DeckUtil, FScene.PeakUtil]), ColDim, 10, False);
  TextAt(AC, 22, H - 28, '同一个格子，R1 卖月租时它是死水，R3 夜间共享时它一晚能翻两次台。',
    ColFaint, 9, False);
end;

{ ----------------------------------------------------------------- right }

procedure TParkingForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, BarX, BarMax, BarLen, Pitch: Integer;
  M: TMethodInfo;
  Col: TColor;
  MaxRev, Share: Double;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五种卖法：同一层车库，同一份到店曲线',
    '条长＝这个月收进来多少钱；月租整月记账，临时停车 6 元/时');

  MaxRev := 0;
  for I := 1 to 5 do
    if FScene.Method(I).Revenue > MaxRev then MaxRev := FScene.Method(I).Revenue;

  { the bar lives on the name line, between the name and the money, so nothing
    can ever land on top of a paragraph }
  BarX := 232;
  BarMax := W - 20 - 118 - BarX;
  if BarMax < 60 then BarMax := 60;

  Pitch := 62;
  if H < 500 then Pitch := 56;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 96 + (I - 1) * Pitch;
      Col := ColRoute[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);

      Share := M.Revenue / Max(MaxRev, 1);
      BarLen := Round(Share * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + 4, BarX + Max(3, BarLen), Y + 14);

      if M.Revenue / 10000 >= 1 then
        RightAt(AC, W - 20, Y, Format('%.1f 万元/月', [M.Revenue / 10000]), Col, 10,
          I = FScene.BestMethod)
      else
        RightAt(AC, W - 20, Y, Format('%.0f 元/月', [M.Revenue]), Col, 10,
          I = FScene.BestMethod);

      TextAt(AC, 46, Y + 20, Format('%s · 占用 %.0f%% · 进 %d · 拒 %d',
        [M.Note, M.UtilPct, M.Served, M.Rejected]), ColDim, 8, False);
    end;

  Y := 96 + 5 * Pitch + 2;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  TextAt(AC, 18, Y + 10, Format('最挣钱的是 %s %s：一个月 %.0f 元，只拒了 %d 辆。',
    [M.Key, M.Name, M.Revenue, M.Rejected]), ColInk, 11, True);
  TextAt(AC, 18, Y + 36, Format('全卖月租看着稳，实际只收 %.0f 元、把 %d 辆散客挡在门外；纯计时又漏掉夜间那一段。',
    [FScene.Method(1).Revenue, FScene.Method(1).Rejected]), ColDim, 9, False);
  TextAt(AC, 18, Y + 58, '卖不卖月租不是关键，同一批位能不能卖给第二拨人才是。', ColFaint, 9, False);
end;
{ ------------------------------------------------------------------ form }

procedure TParkingForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TParkingForm.Boot;
begin
  if FScene <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TParkingScene.Create;
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TParkingForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TParkingForm.LayoutKpi;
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

procedure TParkingForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TParkingForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TParkingForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TParkingForm.UpdateKpi;
var
  M: TMethodInfo;
begin
  M := FScene.Method(FScene.BestMethod);
  k1.Caption := '五种卖法里最挣钱的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它一个月收多少';
  if M.Revenue / 10000 >= 1 then
    k2v.Caption := Format('%.1f 万元', [M.Revenue / 10000])
  else
    k2v.Caption := Format('%.0f 元', [M.Revenue]);
  k3.Caption := '它把多少辆车放进来';
  k3v.Caption := Format('%d 辆', [M.Served]);
  k4.Caption := '它一个月拒停多少辆';
  k4v.Caption := Format('%d 辆', [M.Rejected]);
  lblSub.Caption := Format('120 个车位 · 30 天 · 逐小时重放 · 整层月均占用 %.0f%%',
    [FScene.DeckUtil]);
end;

procedure TParkingForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TParkingForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TParkingForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TParkingForm.SaveWindow(const AFile: string): Boolean;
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

function TParkingForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TParkingForm.btnExportClick(Sender: TObject);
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
    L.Add('policy,name,note,revenue_month,served,rejected,util_pct');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        L.Add(Format('%s,%s,%s,%.0f,%d,%d,%.1f',
          [M.Key, M.Name, M.Note, M.Revenue, M.Served, M.Rejected, M.UtilPct]));
      end;
    L.Add('');
    L.Add('row,col,occupied_share,hot');
    for R := 0 to SpaceRows - 1 do
      for C := 0 to SpaceCols - 1 do
        L.Add(Format('%d,%d,%.3f,%d',
          [R + 1, C + 1, FScene.Util(R, C), Ord(FScene.IsHot(R, C))]));
    L.SaveToFile(DemoOutFile('parking', '.csv'), TEncoding.UTF8);
    ShowMessage('已导出：' + DemoOutFile('parking', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TParkingForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '一层 120 个车位，12 列 x 10 行，重放 30 天、每天 24 小时。' + sLineBreak +
    '到店曲线是固定的：工作日早八点起爬、十点一个尖、午间略高、晚七点再一个尖；周末打六折。' + sLineBreak +
    sLineBreak +
    '五种卖法：' + sLineBreak +
    'R1 120 个位全签月租，260 元/月，散客只能捡漏。' + sLineBreak +
    'R2 一位不签，全部 6 元/时，平均停 2 小时。' + sLineBreak +
    'R3 110 个月租，18 点后同一批位再卖给散客。' + sLineBreak +
    'R4 70 个月租，占用过八成价格乘 1.5。' + sLineBreak +
    'R5 86 个月租，另留 34 个位可预约，锁位费 2 元不退。' + sLineBreak +
    sLineBreak +
    '每拒停一辆，少收 12 元；左图颜色是这个位一个月里被占用的小时占比，' + sLineBreak +
    '坡道侧与第一、二列周转最快，白框标出最狠的五个位。');
end;

end.
