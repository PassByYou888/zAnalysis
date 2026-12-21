unit _461_RollForm;

{

  461 - the window.  Layout in _461_RollForm.lfm; this unit paints the two cards.

  Ported from S:\Industry_Demo\_461_RollMark\_461_RollForm.pas (VCL).  What the
  port had to change, and nothing else:

    * Vcl.Imaging.jpeg / pngimage are gone: IndustryDemo.Host.CaptureForm writes
      the same quality-88 jpeg (and a real png when the name says so) through
      TFPMemoryImage, because this LCL install has no Jpeg unit.
    * Winapi.Windows / Messages are gone with the BitBlt capture; the widgetset
      paints the form itself, so no desktop has to be on top of anything.
    * The form gains UiTree (the control-tree dump the acceptance pass reads) and
      the link directive now pulls in the .lfm instead of a .dfm.
    * The two right-aligned brand labels and the two bottom buttons carry
      akTop+akRight, as in every other port here: the source leaves them at a
      bare Left, which only sits in the corner at the design width of 1360.

  Left card: the last twenty three metres of the web.  Thirty marks along it,
  then the same window seen through three combs - one per candidate roller - and
  the count of marks that sit on a tooth of each.  The comb is the whole idea of
  the demo: you do not measure a gap, you count how many marks agree with a period.

  Right card: the five ways a shift decides which roller to change, one bar each,
  the bar being stop time plus the web that went in the bin.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, LCLType,
  IndustryDemo.Files, IndustryDemo.Host,
  _461_RollScene;

type
  TRollForm = class(TForm)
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
    FScene: TRollScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure LayoutKpi;
    procedure UpdateKpi;
  public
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
  RollForm461: TRollForm;

implementation

const
  { BGR, because TColor is blue-green-red: RGB(18, 20, 26) is $001A1412. }
  ColBg = $001A1412;
  ColCard = $00261E1C;
  ColEdge = $004A3E3A;
  ColInk = $00F2EEEC;
  ColDim = $00BEB0A8;
  ColFaint = $008A7E78;
  ColOk = $008CC478;
  ColAmber = $005CA0D4;
  ColRed = $005A5AD2;

  RouteCol: array [1 .. 5] of TColor =
    (ColAmber, $00C48CC4, $00B0B860, $00D8A880, ColOk);

{ the layout lives in _461_RollForm.lfm: without this directive the form streams
  as an empty TForm, every control stays nil and Boot faults }
{$R *.lfm}

{ ------------------------------------------------------------------ small }

procedure TRollForm.TextAt(const AC: TCanvas; X, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  { TextOut fills the text background with the current brush.  After a filled
    rectangle that brush is the fill colour, so every label becomes a chip;
    clear it before every string. }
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

procedure TRollForm.RightAt(const AC: TCanvas; XRight, Y: Integer;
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

procedure TRollForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Style := bsSolid;
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 20, AR.Top + 16, ATitle, ColInk, 12, True);
  TextAt(AC, AR.Left + 20, AR.Top + 42, ASub, ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ left }

procedure TRollForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, C, X, Y, GX, GR, WebTop, WebH, CombTop, CombRow, ScoreTop,
    ScorePitch, K, Teeth, ToothX, NoteY, Pts: Integer;
  WinLen, Lam, Per, D: Double;
  M: TMark;
  Compact: Boolean;
begin
  W := pbLeft.ClientWidth;
  H := pbLeft.ClientHeight;
  Compact := H < 560;
  PaintCard(AC, Rect(0, 0, W, H), '二十三米、三十个点：三把梳子谁咬得住',
    '点 = 出口报的位置｜齿 = 该辊转一圈印一次的位置｜落在齿上才算它印的');

  WinLen := FScene.WindowLen;
  GX := 62;
  GR := W - 26;

  RightAt(AC, W - 22, 18, Format('窗口 %.1f m / %d 个点', [WinLen, Marks]),
    ColFaint, 8, False);

  WebTop := 84;
  WebH := 40;
  if Compact then WebH := 34;

  { --- the web, with the thirty positions ------------------------------ }
  AC.Brush.Style := bsSolid;
  AC.Brush.Color := $002E2622;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(GX - 6, WebTop, GR + 6, WebTop + WebH);
  AC.Pen.Width := 1;

  for I := 0 to Marks - 1 do
    begin
      M := FScene.MarkAt(I);
      X := GX + Round(M.Pos / WinLen * (GR - GX));
      if M.OnRoll then
        begin
          AC.Pen.Color := ColAmber;
          AC.Pen.Width := 2;
          AC.MoveTo(X, WebTop + 6);
          AC.LineTo(X, WebTop + WebH - 6);
        end
      else
        begin
          { A stain is a hollow circle: same size on the web, but it will not
            stand on any comb, and the eye should be able to see that. }
          AC.Pen.Color := ColRed;
          AC.Pen.Width := 1;
          AC.Brush.Color := ColCard;
          AC.Ellipse(X - 4, WebTop + WebH div 2 - 4, X + 4,
            WebTop + WebH div 2 + 4);
        end;
    end;
  AC.Pen.Width := 1;
  AC.Brush.Style := bsClear;

  TextAt(AC, GX - 6, WebTop + WebH + 3, '0', ColFaint, 8, False);
  RightAt(AC, GR + 6, WebTop + WebH + 3, Format('%.1f m', [WinLen]),
    ColFaint, 8, False);

  { --- the three combs ------------------------------------------------- }
  CombTop := WebTop + WebH + 30;
  if Compact then CombRow := 52 else CombRow := 74;

  for C := 1 to Rolls do
    begin
      Y := CombTop + (C - 1) * (CombRow + 8);
      Lam := FScene.Lambda(C);

      AC.Brush.Style := bsSolid;
      AC.Brush.Color := $00221C1A;
      AC.Pen.Color := ColEdge;
      AC.Rectangle(GX - 6, Y, GR + 6, Y + CombRow);
      AC.Brush.Style := bsClear;

      if C = FScene.TrueRoll then
        TextAt(AC, 8, Y + 4, Format('%d 号辊', [C]), ColAmber, 9, True)
      else
        TextAt(AC, 8, Y + 4, Format('%d 号辊', [C]), ColDim, 9, False);
      TextAt(AC, 8, Y + 20, Format('Φ%.0f', [FScene.Diameter(C) * 1000]),
        ColFaint, 8, False);
      TextAt(AC, 8, Y + 34, Format('齿 %d', [Round(Lam * 1000)]), ColFaint, 8,
        False);

      { Teeth: one per revolution across the window.  Forty three of them on
        the small roller, and the eye can still count the ones that a mark
        agrees with. }
      Teeth := Floor(WinLen / Lam);
      AC.Pen.Color := $00504640;
      for K := 0 to Teeth do
        begin
          ToothX := GX + Round(K * Lam / WinLen * (GR - GX));
          if ToothX > GR + 4 then Break;
          AC.MoveTo(ToothX, Y + 8);
          AC.LineTo(ToothX, Y + 22);
        end;

      { The marks that sit on this comb's teeth: one dot per vote. }
      Per := FScene.PhaseOf(C);
      for I := 0 to Marks - 1 do
        begin
          M := FScene.MarkAt(I);
          D := Abs(M.Pos / Lam - Floor(M.Pos / Lam) - Per / Lam);
          if D > 0.5 then D := 1 - D;
          if D * Lam <= TolM then
            begin
              X := GX + Round(M.Pos / WinLen * (GR - GX));
              AC.Brush.Color := ColAmber;
              AC.Pen.Color := ColCard;
              AC.Ellipse(X - 3, Y + CombRow - 18, X + 3, Y + CombRow - 12);
            end;
        end;
      AC.Brush.Style := bsClear;

      if C = FScene.TrueRoll then
        RightAt(AC, GR - 2, Y + CombRow - 34,
          Format('咬住 %d / %d', [FScene.HitOf(C), Marks]), ColAmber, 9, True)
      else
        RightAt(AC, GR - 2, Y + CombRow - 34,
          Format('咬住 %d / %d', [FScene.HitOf(C), Marks]), ColDim, 9, False);
    end;

  { --- the score of each comb ------------------------------------------ }
  ScoreTop := CombTop + 3 * (CombRow + 8) + 10;
  if Compact then ScorePitch := 22 else ScorePitch := 30;

  TextAt(AC, 8, ScoreTop - 18, '咬住的比例', ColFaint, 8, False);
  for C := 1 to Rolls do
    begin
      Y := ScoreTop + (C - 1) * ScorePitch;
      TextAt(AC, 8, Y, Format('%d 号', [C]), ColDim, 8, False);
      AC.Brush.Style := bsSolid;
      if C = FScene.TrueRoll then
        AC.Brush.Color := ColAmber
      else
        AC.Brush.Color := $005A5048;
      AC.Pen.Color := ColEdge;
      AC.Rectangle(46, Y + 2, 46 + Max(3, Round(FScene.ScoreOf(C) * (GR - 60))),
        Y + ScorePitch - 14);
      AC.Brush.Style := bsClear;
      RightAt(AC, W - 26, Y, Format('%.0f%%', [FScene.ScoreOf(C) * 100]),
        ColFaint, 8, False);
    end;

  { --- reading notes --------------------------------------------------- }
  NoteY := ScoreTop + 3 * ScorePitch + 12;
  Pts := 9;
  if Compact then Pts := 8;
  TextAt(AC, 22, NoteY,
    Format('%d 号辊齿距 %.0f mm：三十个点里有 %d 个正好落在齿上。',
    [FScene.TrueRoll, FScene.Lambda(FScene.TrueRoll) * 1000,
     FScene.HitOf(FScene.TrueRoll)]), ColInk, Pts, False);
  TextAt(AC, 22, NoteY + 24,
    '另外两个周期只能咬住两三个，六个空心点谁也咬不住——它们是路上蹭的。',
    ColDim, Pts, False);
  if H - (NoteY + 52) > 24 then
    TextAt(AC, 22, H - 30,
      '相位一致到 0.6 mm 以内，才敢在停机之前就指名哪一根。', ColFaint, 8, False);
end;

{ ------------------------------------------------------------------ right }

procedure TRollForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, Pitch, BarX, BarMax, BarLen, BarH, BarDy, FootDy, FootPt: Integer;
  MaxCost: Double;
  R: TRoute;
  Col: TColor;
  Compact: Boolean;
begin
  W := pbRight.ClientWidth;
  H := pbRight.ClientHeight;
  PaintCard(AC, Rect(0, 0, W, H), '五种判法：同一卷 web、同一批点、同一个班',
    '条长 = 停机 + 废卷的账｜右边是它指到哪一根');

  MaxCost := 1;
  for I := 1 to 5 do
    if FScene.RouteOf(I).Cost > MaxCost then
      MaxCost := FScene.RouteOf(I).Cost;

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
      R := FScene.RouteOf(I);
      Y := 92 + (I - 1) * Pitch;
      Col := RouteCol[I];
      if I = FScene.BestRoute then Col := ColOk;

      TextAt(AC, 18, Y, R.Key, Col, 11, True);
      TextAt(AC, 46, Y, R.Name, ColInk, 10, True);
      if R.Right then
        RightAt(AC, W - 20, Y, Format('判成 %d 号', [R.Answer]), Col, 10,
          I = FScene.BestRoute)
      else
        RightAt(AC, W - 20, Y, Format('判成 %d 号 · 错', [R.Answer]), ColRed, 10,
          True);

      BarX := 46;
      BarMax := W - 20 - 96 - BarX;
      BarLen := Round(R.Cost / MaxCost * BarMax);
      AC.Brush.Style := bsSolid;
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + BarDy, BarX + Max(3, BarLen), Y + BarDy + BarH);
      AC.Brush.Style := bsClear;

      TextAt(AC, BarX, Y + FootDy, Format('停 %.0f 分 + 废 %.0f m = %.0f 元',
        [R.StopMin, R.WasteM, R.Cost]), ColFaint, FootPt, False);
      if not Compact then
        TextAt(AC, BarX, Y + 50, R.Note, ColDim, 8, False);
    end;

  Y := 92 + 5 * Pitch + 4;
  if Y > H - 118 then Y := H - 118;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  R := FScene.RouteOf(FScene.BestRoute);
  TextAt(AC, 18, Y + 8, Format('最便宜：%s %s，%.0f 元。',
    [R.Key, R.Name, R.Cost]), ColInk, 11, True);
  TextAt(AC, 18, Y + 34, Format('三根全拆 %.0f 元，比先摸最脏那根再返工 %.0f 元还省 %.0f。',
    [FScene.RouteOf(2).Cost, FScene.RouteOf(3).Cost,
     FScene.RouteOf(3).Cost - FScene.RouteOf(2).Cost]), ColDim, 9, False);
  if H - (Y + 56) > 16 then
    TextAt(AC, 18, Y + 56, '不判断反而更省；判断错才最贵。', ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ form }

procedure TRollForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('461 roll mark');
  Boot;
end;

procedure TRollForm.LayoutKpi;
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

procedure TRollForm.Boot;
begin
  if FScene <> nil then Exit;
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

  FScene := TRollScene.Create;
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TRollForm.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FScene);
end;

procedure TRollForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TRollForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TRollForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TRollForm.UpdateKpi;
var
  R: TRoute;
begin
  if FScene = nil then Exit;
  R := FScene.RouteOf(FScene.BestRoute);
  k1.Caption := '三十个点指出来的是哪一根';
  k1v.Caption := Format('%d 号辊  %d mm', [FScene.TrueRoll,
    Round(FScene.Lambda(FScene.TrueRoll) * 1000)]);
  k2.Caption := '这一次停机 + 废卷的账';
  k2v.Caption := Format('%.0f 元', [R.Cost]);
  k3.Caption := '洗最脏那根要多花多少';
  k3v.Caption := Format('%.0f 元', [FScene.RouteOf(3).Cost - R.Cost]);
  k4.Caption := '三十个点里多少个对得上';
  k4v.Caption := Format('%d / %d', [FScene.HitOf(FScene.TrueRoll), Marks]);
  { %d, not %f: StopYuanPerMin and WasteYuanPerM are untyped integer
    constants, and Format(%f, [20]) raises EConvertError - which shows up as
    a modal box and looks exactly like a hang when nobody is at the machine. }
  lblSub.Caption := Format('停机 %d 元/分、废卷 %d 元/米；三根导辊 Φ171 / Φ240 / Φ302',
    [StopYuanPerMin, WasteYuanPerM]);
end;

procedure TRollForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TRollForm.FaultCount: Integer;
begin
  if FScene = nil then
    Result := 1
  else
    Result := FScene.FailCount;
end;

function TRollForm.ReportText: string;
begin
  if FScene = nil then
    Result := 'FAIL  prepare  the scene did not start'
  else
    Result := FScene.SelfTest;
end;

function TRollForm.SaveWindow(const AFile: string): Boolean;
begin
  { the same capture path every port uses: the widgetset paints the form on
    request, so no desktop has to be on top of anything }
  Result := CaptureForm(Self, AFile);
end;

function TRollForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

function TRollForm.UiTree: string;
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

procedure TRollForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  F1: string;
begin
  F1 := DemoOutFile('roll', '.csv');
  L := TStringList.Create;
  try
    L.Text := FScene.RouteCsv;
    L.Add('');
    L.Add('roller,dia_mm,lambda_mm,dirt,hit,score,phase_mm,resid_mm');
    for I := 1 to Rolls do
      L.Add(Format('%d,%.0f,%.1f,%.2f,%d,%.3f,%.1f,%.2f',
        [I, FScene.Diameter(I) * 1000, FScene.Lambda(I) * 1000, FScene.Dirt(I),
         FScene.HitOf(I), FScene.ScoreOf(I), FScene.PhaseOf(I) * 1000,
         FScene.ResidOf(I) * 1000]));
    L.Add('');
    L.Add('index,pos_m,on_roller');
    for I := 0 to Marks - 1 do
      L.Add(Format('%d,%.3f,%d',
        [I + 1, FScene.MarkAt(I).Pos, Ord(FScene.MarkAt(I).OnRoll)]));
    L.SaveToFile(F1);
    EvidenceNote('export ' + ExtractFileName(F1));
    ShowMessage('已导出：' + F1);
  finally
    L.Free;
  end;
end;

procedure TRollForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '一卷 web 从三个导辊上过。其中一个脏了，每转一圈就在布面上印一个点，' + sLineBreak +
    '所以它的点间隔恒等于 π × 辊径，而且相位固定。出口只给你一张位置清单。' + sLineBreak +
    sLineBreak +
    '这个例子：最后 23 米里报了 30 个点，24 个是 2 号辊（Φ240，齿距 754 mm）印的，' + sLineBreak +
    '另外 6 个是路上蹭的随机脏点。' + sLineBreak +
    sLineBreak +
    '五种判法：' + sLineBreak +
    'R1 换最粗的那根：间隔最大 = 辊最大，猜 3 号，错。' + sLineBreak +
    'R2 三根全拆洗：不判断，一次停够，对，但很贵。' + sLineBreak +
    'R3 摸一遍洗最脏的：印脏东西的那根一直在把脏蹭到布上，反而最干净，猜 1 号，错。' + sLineBreak +
    'R4 三把梳子一起数：三个候选周期各数一遍，取落在齿上最多的。' + sLineBreak +
    'R5 梳子 + 相位复核：再核一次相位是否一致，把随机脏点剔掉。' + sLineBreak +
    sLineBreak +
    '账：停机 20 元/分，废卷 4 元/米。判错要多跑 250 到 300 米才敢确认。');
  EvidenceNote('about shown');
end;

end.
