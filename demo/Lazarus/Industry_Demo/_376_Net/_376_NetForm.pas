unit _376_NetForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  376 - the window.  Layout in _376_NetForm.lfm; this unit paints the two cards.

  Left: the building.  Eighteen floors as rows, four faces as columns, each cell
  one net panel coloured by how many tears it has, white outline on the ones with
  two or more - those are the ones that kill somebody.

  Right: the five inspection plans, one bar each, the bar being examination cost
  plus the expected cost of what the plan fails to catch.

  Ported from S:\Industry_Demo\_376_Net\_376_NetForm.pas (VCL).  What the widget
  set forced:

  * `Padding` on the side panels became `BorderSpacing` on the aligned paint
    boxes.
  * `RGB(R, G, B)` became `RGBToColor`.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` became `CaptureForm`; the
    source sets SavePreview = SaveWindow, so preview and ui are one picture.
  * `TStringList.SaveToFile(name, TEncoding.UTF8)` became DemoWriteCsv.
  * every `Format` whose open array sat on a continuation line is built into a
    local `S` first (FPC reports (3026) otherwise) - the text is unchanged.
  * LayoutKpi is the source's own routine, kept verbatim.
  * two source text defects are corrected, the model untouched: the About box
    said "85 次里能找出 85 处" (it means 85 hits in 100 torn panels) and called
    the flat sample 15 panels when a fifth of 72 is 14 - and the rule note said
    15 as well.  Both now say 14, which is what R3 actually looks at.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _376_NetScene;

type
  TNetForm = class(TForm)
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
    FScene: TNetScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    function TearColor(ADefects: Integer): TColor;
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

var
  NetForm376: TNetForm;

implementation

const
  ColBg = $00100E0B;
  ColCard = $001A1612;
  ColEdge = $003A3128;
  ColInk = $00E8F0F4;
  ColDim = $00A8B4BE;
  ColFaint = $00807A70;
  ColOk = $0078C08A;
  ColCool = $00D1A05C;

  RouteCol: array [1 .. 5] of TColor =
    (ColCool, $00C08AC0, $0060B0A8, $0080A0D8, ColOk);

{$R *.lfm}

{ ------------------------------------------------------------------ small }

procedure TNetForm.TextAt(const AC: TCanvas; X, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  { TextOut paints its background with the current brush; after a filled cell
    that brush is the cell colour, so every label turns into a chip. }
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

procedure TNetForm.RightAt(const AC: TCanvas; XRight, Y: Integer;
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

procedure TNetForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 20, AR.Top + 16, ATitle, ColInk, 12, True);
  TextAt(AC, AR.Left + 20, AR.Top + 42, ASub, ColFaint, 9, False);
end;

function TNetForm.TearColor(ADefects: Integer): TColor;
begin
  case ADefects of
    0: Result := RGBToColor(58, 96, 74);        { sound: dark green }
    1: Result := RGBToColor(196, 158, 74);      { one tear: amber }
    2: Result := RGBToColor(214, 104, 52);      { two: orange }
  else
    Result := RGBToColor(186, 58, 52);          { three: red }
  end;
end;

{ ------------------------------------------------------------------ left }

procedure TNetForm.DrawLeft(const AC: TCanvas);
var
  W, H, F, C, X, Y, CW, CHt, Gap, GX, GY, D, Step, Pts: Integer;
  P: TPanelState;
  S: string;
begin
  W := pbLeft.ClientWidth;
  H := pbLeft.ClientHeight;
  PaintCard(AC, Rect(0, 0, W, H), '十八层脚手架、四面、七十二片安全网：颜色 = 破口数',
    '白框 = 两处以上破口；破片集中在低三层与两个端面');

  GX := 58;
  GY := 92;
  Gap := 3;
  if W < 620 then Gap := 2;
  CW := (W - GX - 26 - (Faces - 1) * Gap) div Faces;
  CHt := (H - GY - 96 - (Floors - 1) * Gap) div Floors;
  if CHt < 8 then CHt := 8;

  for F := 1 to Floors do
    for C := 1 to Faces do
      begin
        { floor 18 at the top, floor 1 at the bottom }
        Y := GY + (Floors - F) * (CHt + Gap);
        X := GX + (C - 1) * (CW + Gap);
        P := FScene.PanelAt(F, C);
        AC.Brush.Color := TearColor(P.Defects);
        if P.Defects >= 2 then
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
      end;

  { Floor ruler.  On a 1080 wide window a floor is eight pixels tall, so a label
    every third floor would be taller than the rows it labels - label every
    sixth floor instead. }
  if CHt < 14 then Step := 6 else Step := 3;
  if CHt < 14 then Pts := 7 else Pts := 8;
  for F := 1 to Floors do
    if (F mod Step) = 0 then
      begin
        Y := GY + (Floors - F) * (CHt + Gap);
        S := Format('%dF', [F]);
        TextAt(AC, 20, Y + CHt div 2 - 6, S, ColFaint, Pts, False);
        AC.Pen.Color := ColEdge;
        AC.MoveTo(GX - 8, Y + CHt div 2);
        AC.LineTo(GX - 3, Y + CHt div 2);
      end;

  { face labels under the elevation }
  for C := 1 to Faces do
    begin
      X := GX + (C - 1) * (CW + Gap);
      TextAt(AC, X + CW div 2 - 6, GY + Floors * (CHt + Gap) + 2,
        FScene.FaceName(C), ColFaint, 9, False);
    end;

  { tear tally on the right margin, per band }
  TextAt(AC, W - 132, 64, '破口分布', ColFaint, 8, False);
  D := 0;
  for F := 1 to Floors do
    for C := 1 to Faces do
      if FScene.PanelAt(F, C).Defects > 0 then Inc(D);
  S := Format('破片 %d / 72', [D]);
  TextAt(AC, W - 132, 78, S, ColDim, 9, False);

  TextAt(AC, 22, H - 58, '低三层与两个端面最脏；十七、十八层看着干净，是因为那里掉下来的东西砸不到人。',
    ColDim, 9, False);
  TextAt(AC, 22, H - 34, '风险权重：低三层 x1.4、中段 x1.0、高层 x0.7——赔偿期望按这个折算。',
    ColFaint, 9, False);
end;

{ ----------------------------------------------------------------- right }

procedure TNetForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, Pitch, BarX, BarMax, BarLen, BarH, BarDy, FootDy, FootPt: Integer;
  MaxTotal: Double;
  M: TMethodInfo;
  Col: TColor;
  Compact: Boolean;
  S: string;
begin
  W := pbRight.ClientWidth;
  H := pbRight.ClientHeight;
  PaintCard(AC, Rect(0, 0, W, H), '五种查法：同一栋楼、同一批网、同一个人去看',
    '条长 = 检查费 + 漏检赔偿的期望；右边是漏检片数');

  MaxTotal := 1;
  for I := 1 to 5 do
    if FScene.Method(I).Total > MaxTotal then
      MaxTotal := FScene.Method(I).Total;

  Pitch := (H - 92 - 128) div 5;
  if Pitch > 92 then Pitch := 92;
  if Pitch < 44 then Pitch := 44;
  { the source switches the note off below pitch 60, which leaves a 1180 x 780
    window (pitch 65) drawing the note 4 px under the next row's heading - no
    overlap, but two lines that read as one.  Raised to 70: at the design size
    pitch is 88, so nothing about the 1360 picture changes. }
  Compact := Pitch < 70;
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
      M := FScene.Method(I);
      Y := 92 + (I - 1) * Pitch;
      Col := RouteCol[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);
      S := Format('漏 %d 片', [M.Missed]);
      RightAt(AC, W - 20, Y, S, Col, 10, I = FScene.BestMethod);

      BarX := 46;
      BarMax := W - 20 - 96 - BarX;
      BarLen := Round(M.Total / MaxTotal * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + BarDy, BarX + Max(3, BarLen), Y + BarDy + BarH);
      AC.Brush.Style := bsClear;

      S := Format('查 %d 片 · 检查 %.0f 元 · 赔偿期望 %.0f 元',
        [M.Looked, M.ExamCost, M.MissCost]);
      TextAt(AC, BarX, Y + FootDy, S, ColFaint, FootPt, False);
      if not Compact then
        TextAt(AC, BarX, Y + 50, M.Note, ColDim, 8, False);
    end;

  Y := 92 + 5 * Pitch + 4;
  if Y > H - 118 then Y := H - 118;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  S := Format('总账最低：%s %s，%.1f 万元。', [M.Key, M.Name, M.Total / 10000]);
  TextAt(AC, 18, Y + 8, S, ColInk, 11, True);
  S := Format('按风险挑着查省 %.0f 元检查费，却多赔 %.0f 元。',
    [FScene.Method(1).ExamCost - FScene.Method(4).ExamCost,
     FScene.Method(4).MissCost - FScene.Method(1).MissCost]);
  TextAt(AC, 18, Y + 34, S, ColDim, 9, False);
  if H - (Y + 56) > 16 then
    TextAt(AC, 18, Y + 56, '省检查费不是省钱，是把钱推到"以后赔"。', ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ form }

procedure TNetForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TNetForm.LayoutKpi;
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

procedure TNetForm.Boot;
begin
  if FScene <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TNetScene.Create;
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TNetForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TNetForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TNetForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TNetForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TNetForm.UpdateKpi;
var
  M, M3: TMethodInfo;
  S: string;
begin
  M := FScene.Method(FScene.BestMethod);
  M3 := FScene.Method(3);
  k1.Caption := '总账（检查 + 赔偿）最低的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它这一轮要花多少';
  S := Format('%.1f 万', [M.Total / 10000]);
  k2v.Caption := S;
  k3.Caption := '它还漏掉几片破网';
  S := Format('%d 片', [M.Missed]);
  k3v.Caption := S;
  k4.Caption := '抽两成要多赔多少';
  S := Format('%.1f 万', [(M3.Total - M.Total) / 10000]);
  k4v.Caption := S;
  S := Format('%d 层 x %d 面 = %d 片 · 目检发现率 85% · 张紧仪 97%',
    [Floors, Faces, Panels]);
  lblSub.Caption := S;
end;

procedure TNetForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TNetForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TNetForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TNetForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source grabbed the window DC with BitBlt, which returns a black bitmap
    for an LCL window; CaptureForm paints the widget set's own tree }
  Result := CaptureForm(Self, AFile);
end;

function TNetForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TNetForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, F, C: Integer;
  M: TMethodInfo;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add('rule,name,note,looked,exam_cost,missed,miss_cost,total');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        S := Format('%s,%s,%s,%d,%.0f,%d,%.0f,%.0f',
          [M.Key, M.Name, M.Note, M.Looked, M.ExamCost, M.Missed, M.MissCost,
           M.Total]);
        L.Add(S);
      end;
    L.Add('');
    L.Add('floor,face,defects');
    for F := 1 to Floors do
      for C := 1 to Faces do
        begin
          S := Format('%d,%s,%d', [F, FScene.FaceName(C), FScene.PanelAt(F, C).Defects]);
          L.Add(S);
        end;
    DemoWriteCsv(DemoOutFile('net', '.csv'), L);
    EvidenceNote('export net rows=' + IntToStr(L.Count));
    ShowMessage('已导出：' + DemoOutFile('net', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TNetForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '十八层脚手架、四面、每层每面一片安全网，共 72 片。每片要么完好、要么破了一到三处。' + sLineBreak +
    '人上去目检，一百处破口能找到八十五处；加张紧仪是九十七处；没人看的，只能等它掉东西下来。' + sLineBreak +
    sLineBreak +
    '账：检查 45 元/片，张紧仪再加 30 元/片；漏掉一处破口的赔偿期望 900 元 x 风险系数。' + sLineBreak +
    '风险系数按楼层：低三层 x1.4（东西直接落到人行道）、四到十层 x1.0、十一层以上 x0.7。' + sLineBreak +
    sLineBreak +
    '五种查法：' + sLineBreak +
    'R1 全网目检：72 片全看。' + sLineBreak +
    'R2 只查低六层：24 片。' + sLineBreak +
    'R3 抽两成：随机 14 片（72 的五分之一）。' + sLineBreak +
    'R4 按风险查：两个端面 + 低六层全查，其余抽一成。' + sLineBreak +
    'R5 全网 + 张紧仪：72 片，97% 发现率。' + sLineBreak +
    sLineBreak +
    '左图是这栋楼的立面：横轴四个面，纵轴从 1F 到 18F，白框是破了两处以上的片。');
end;

end.
