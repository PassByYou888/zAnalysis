unit _374_ContainerForm;

{

  374 - the window.  Layout in _374_ContainerForm.dfm; this unit paints the two cards.

  Left: the block as the ship left it.  Twelve bays, five tiers each, the colour
  of a box being how soon the truck wants it - bright is "this morning", dark is
  "next week".  A box outlined in white is a soon box with something on top of
  it: that is a reshuffle waiting to happen, and you can count them by eye.

  Right: the five rules, one bar each, the bar being crane lifts for the whole
  shift, and the money that the lifts cost at 380 yuan an hour.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.jpeg, Vcl.Imaging.pngimage,
  _374_ContainerScene;

type
  TContainerForm = class(TForm)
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
    FScene: TContainerScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    function PickColor(APick: Integer): TColor;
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
  ColBg = $00100E0B;      { #0B0E10 page }
  ColCard = $001A1612;    { #12161A card }
  ColEdge = $003A3128;    { #28313A hairline }
  ColInk = $00E8F0F4;     { #F4F0E8 body text }
  ColDim = $00A8B4BE;     { #BEB4A8 secondary }
  ColFaint = $00807A70;   { #707A80 faint }
  ColWarn = $004B8CF0;    { #F08C4B amber }
  ColOk = $0078C08A;      { #8AC078 green }
  ColCool = $00D1A05C;    { #5CA0D1 blue }

  RouteCol: array [1 .. 5] of TColor =
    (ColCool, $00C08AC0, $0060B0A8, $0080A0D8, ColOk);

{$R *.dfm}

{ ------------------------------------------------------------------ small }

procedure TContainerForm.TextAt(const AC: TCanvas; X, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  { TextOut fills its background with the current brush; after a cell has been
    painted that brush is the cell colour, and every label turns into a chip. }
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

procedure TContainerForm.RightAt(const AC: TCanvas; XRight, Y: Integer;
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

procedure TContainerForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 20, AR.Top + 16, ATitle, ColInk, 12, True);
  TextAt(AC, AR.Left + 20, AR.Top + 42, ASub, ColFaint, 9, False);
end;

function TContainerForm.PickColor(APick: Integer): TColor;
var
  T: Double;
  R, G, B: Integer;
begin
  { 1 = wanted this morning (amber), 60 = wanted next week (deep blue). }
  T := (APick - 1) / (Boxes - 1);
  if T < 0 then T := 0;
  if T > 1 then T := 1;
  R := Round(255 - 200 * T);
  G := Round(186 - 120 * T);
  B := Round(84 + 62 * T);
  Result := RGB(R, G, B);
end;

{ ------------------------------------------------------------------ left }

procedure TContainerForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, B, T, X, Y, CW, CHt, Gap, GX, GY, Pick: Integer;
  R: TRect;
begin
  { ClipRect is the damaged region, not the box - paint from the control's own
    client size or every row lands on top of the next one. }
  W := pbLeft.ClientWidth;
  H := pbLeft.ClientHeight;
  R := Rect(0, 0, W, H);
  PaintCard(AC, R, '六十个箱子挤在六十个位里：颜色 = 提箱序',
    Format('%d 个贝 x %d 层；白框 = 早班要提、上面却压着别的箱（共 %d 个）',
    [Bays, Tiers, FScene.BuriedCount]));

  { axis }
  GX := 62;
  GY := 96;
  Gap := 5;
  CW := (W - GX - 22 - (Bays - 1) * Gap) div Bays;
  CHt := (H - GY - 104 - (Tiers - 1) * Gap) div Tiers;

  for B := 0 to Bays - 1 do
    begin
      X := GX + B * (CW + Gap);
      for T := 0 to Tiers - 1 do
        begin
          { tier 0 is the bottom of the stack, so paint it lowest }
          Y := GY + (Tiers - 1 - T) * (CHt + Gap);
          Pick := FScene.PickAt(B, T);
          AC.Brush.Color := PickColor(Pick);
          if FScene.IsBuried(B, T) then
            begin
              AC.Pen.Color := ColInk;
              AC.Pen.Width := 2;
            end
          else
            begin
              AC.Pen.Color := ColCard;
              AC.Pen.Width := 1;
            end;
          AC.Rectangle(X, Y, X + CW, Y + CHt);
          AC.Pen.Width := 1;

          { the pick number, small, only where the cell is tall enough }
          if CHt >= 26 then
            begin
              AC.Font.Name := 'Consolas';
              AC.Font.Size := 7;
              AC.Font.Style := [];
              AC.Font.Color := ColBg;
              AC.Brush.Style := bsClear; AC.TextOut(X + 3, Y + CHt div 2 - 7, IntToStr(Pick)); AC.Brush.Style := bsSolid;
            end;
        end;
      TextAt(AC, X + 2, GY + Tiers * (CHt + Gap) + 2, 'B' + IntToStr(B + 1),
        ColFaint, 8, False);
    end;

  { tier ruler on the far left }
  for T := 0 to Tiers - 1 do
    begin
      Y := GY + (Tiers - 1 - T) * (CHt + Gap);
      TextAt(AC, 24, Y + CHt div 2 - 7, 'T' + IntToStr(T + 1), ColFaint, 8, False);
    end;

  TextAt(AC, 22, H - 60, Format('全场 %d 位 %d 箱，满场：翻箱没有空位可用，' +
    '吊起一只、掏出目标、再放回去，一只箱两手。', [Bays * Tiers, Boxes]),
    ColDim, 9, False);
  TextAt(AC, 22, H - 34, '左下角那一片深色的，都是下周才走的箱——它们压着的却是今早的箱。',
    ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ right }

procedure TContainerForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, Pitch, BarX, BarMax, BarLen, MaxMoves, BarH, BarDy, FootDy, FootPt: Integer;
  M: TMethodInfo;
  R: TRect;
  Col: TColor;
  Compact: Boolean;
begin
  W := pbRight.ClientWidth;
  H := pbRight.ClientHeight;
  R := Rect(0, 0, W, H);
  PaintCard(AC, R, '五种提法：同一票船、同一批卡车、同一台场桥',
    '条长 = 全场吊机手数（提箱 60 手 + 预排与翻箱各两首），右边是台时费');

  MaxMoves := 1;
  for I := 1 to 5 do
    if FScene.Method(I).CraneMoves > MaxMoves then
      MaxMoves := FScene.Method(I).CraneMoves;

  { Bottom 128 px belong to the conclusion.  On a 1080 x 700 window that leaves
    about 47 px a row, which is a head and a bar and nothing else - the foot line
    drops to 7 pt and the rule note is skipped entirely. }
  Pitch := (H - 92 - 128) div 5;
  if Pitch > 92 then Pitch := 92;
  if Pitch < 44 then Pitch := 44;
  Compact := Pitch < 60;
  BarH := 8;
  BarDy := 22;
  if Compact then
    begin
      BarH := 6;
      BarDy := 20;
    end;
  FootDy := 36;
  FootPt := 8;
  if Compact then
    begin
      FootDy := 28;
      FootPt := 7;
    end;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 92 + (I - 1) * Pitch;
      Col := RouteCol[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);
      RightAt(AC, W - 20, Y, Format('%d 手', [M.CraneMoves]), Col, 10,
        I = FScene.BestMethod);

      BarX := 46;
      BarMax := W - 20 - 96 - BarX;
      BarLen := Round(M.CraneMoves / MaxMoves * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + BarDy, BarX + Max(3, BarLen), Y + BarDy + BarH);
      AC.Brush.Style := bsClear;

      TextAt(AC, BarX, Y + FootDy, Format('预排 %d 贝 · 翻箱 %d 只',
        [M.PreBays, M.Reshuffle]), ColFaint, FootPt, False);
      RightAt(AC, W - 20, Y + FootDy, Format('%.0f 元', [M.Cost]), ColFaint,
        FootPt, False);
      if not Compact then
        TextAt(AC, BarX, Y + 50, M.Note, ColDim, 8, False);
    end;

  Y := 92 + 5 * Pitch + 4;
  if Y > H - 118 then Y := H - 118;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  TextAt(AC, 18, Y + 8, Format('最省的是 %s %s：%d 手、%.0f 元。',
    [M.Key, M.Name, M.CraneMoves, M.Cost]), ColInk, 11, True);
  TextAt(AC, 18, Y + 34, Format('全贝重排花 %d 手只省 %d 只翻箱；排前三贝花 %d 手省 %d 只。',
    [FScene.Method(2).PreMoves, FScene.Method(2).Reshuffle - M.Reshuffle,
     M.PreMoves, FScene.Method(1).Reshuffle - M.Reshuffle]), ColDim, 9, False);
  if H - (Y + 56) > 16 then
    TextAt(AC, 18, Y + 56, '钱不在「排得多」，在「排对贝」。', ColFaint, 9, False);
end;
{ ------------------------------------------------------------------ form }

procedure TContainerForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TContainerForm.LayoutKpi;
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

procedure TContainerForm.Boot;
begin
  if FScene <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TContainerScene.Create;
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TContainerForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TContainerForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TContainerForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TContainerForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TContainerForm.UpdateKpi;
var
  M, M1: TMethodInfo;
begin
  M := FScene.Method(FScene.BestMethod);
  M1 := FScene.Method(1);
  k1.Caption := '五种提法里最省的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它整个班要吊多少手';
  k2v.Caption := Format('%d 手', [M.CraneMoves]);
  k3.Caption := '不整理要多吊多少手';
  k3v.Caption := Format('%d 手', [M1.CraneMoves - M.CraneMoves]);
  k4.Caption := '省下来的台时折多少钱';
  k4v.Caption := Format('%.0f 元', [M1.Cost - M.Cost]);
  lblSub.Caption := Format('%d 贝 x %d 层 = %d 箱 · 一票船、%d 张提箱单 · 五种提箱顺序',
    [Bays, Tiers, Boxes, Boxes]);
end;

procedure TContainerForm.ForceRender;
begin

  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TContainerForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TContainerForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TContainerForm.SaveWindow(const AFile: string): Boolean;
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

function TContainerForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TContainerForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, B, T: Integer;
  M: TMethodInfo;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  L := TStringList.Create;
  try
    L.Add('rule,name,note,pre_bays,pre_moves,reshuffle,crane_moves,machine_min,cost');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        L.Add(Format('%s,%s,%s,%d,%d,%d,%d,%.1f,%.0f',
          [M.Key, M.Name, M.Note, M.PreBays, M.PreMoves, M.Reshuffle,
           M.CraneMoves, M.MachineMin, M.Cost]));
      end;
    L.Add('');
    L.Add('bay,tier,pick,buried');
    for B := 0 to Bays - 1 do
      for T := 0 to Tiers - 1 do
        L.Add(Format('%d,%d,%d,%d',
          [B + 1, T + 1, FScene.PickAt(B, T), Ord(FScene.IsBuried(B, T))]));
    L.SaveToFile(DemoOutFile('container', '.csv'), TEncoding.UTF8);
    ShowMessage('已导出：' + DemoOutFile('container', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TContainerForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '六十个箱子挤在十二个贝、每个贝五层，满场。提箱单是船公司按卡车到港时间排的，' + sLineBreak +
    '船上的堆法跟它没关系，于是早班的箱子常被压在最底下。' + sLineBreak +
    sLineBreak +
    '满场意味着不能"先放到旁边"：吊起一只、掏出目标、再放回去，被压一只就是两手。' + sLineBreak +
    '预排一个贝要五手（借一个空贝倒手，整贝按提箱序放回）。' + sLineBreak +
    sLineBreak +
    '五种提法：' + sLineBreak +
    'R1 不整理：船怎么堆就怎么提。' + sLineBreak +
    'R2 全贝重排：靠泊前把十二个贝全部翻一遍。' + sLineBreak +
    'R3 排前六贝：只排前六个。' + sLineBreak +
    'R4 排前三贝：只排最早两小时要提的。' + sLineBreak +
    'R5 只救压箱：哪个贝压住了早箱就排哪个贝。' + sLineBreak +
    sLineBreak +
    '账：场桥 380 元/小时，一手 0.4 分钟（翻箱按两手算）；左图是船靠泊时的原始堆型，' + sLineBreak +
    '颜色越亮表示卡车来得越早，白框就是被压住的早箱。');
end;

end.
