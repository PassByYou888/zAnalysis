unit _370_RealShelfForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  370 - the window.  Layout in _370_RealShelfForm.lfm; this unit draws the two cards.

  Left: the six photographs themselves, each with the facings the five routes
  agree are empty outlined in red - the evidence is the picture, not a chart.

  Right: the five routes as one bar each, the bar length being how many facings
  that route calls empty out of the 240 on the six photographs, plus what its
  calls cost in a year.

  Ported from S:\Industry_Demo\_370_RealShelf\_370_RealShelfForm.pas (VCL).  What
  the widget set forced:

  * the two paint boxes keep their Align = alClient and take the inner margins
    the VCL dfm wrote as `Padding`: LCL panels have no Padding, aligned children
    honour BorderSpacing instead, and 12/12/6/12 land 6/12/12/12 reproduce the
    646x660 and 678x660 client areas of the dfm.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` are replaced by CaptureForm,
    and the source sets SavePreview = SaveWindow, so the preview is the window.
  * `ForceDirectories` / `TStringList.SaveToFile(name, TEncoding.UTF8)` are
    replaced by the shared DemoWriteCsv, and the source's debug trace
    `<exe>_trace.txt` becomes a line in the shared `<exe>_run.log`.
  * `TPath.Combine` in the scene became IncludeTrailingPathDelimiter.

  About the photographs.  The source ships none, and the demo is nothing without
  them, so six real store shelf photographs were fetched for this port and are
  installed beside the executable as _370_RealShelf_photos_shelf1..6.jpg (they
  are also the files this demo reads at run time).  Photo 1 is 1280x720 and is
  the one the `photos` check asks to be wider than 1000 px; photos 2 to 6 are
  800x600.  Photo 3 is a wall of chip bags and photo 5 is a white-labelled can
  shelf, which is what the hint line at the bottom of the card talks about -
  light packaging is exactly what a colour-only route mistakes for an empty
  facing.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _370_ShelfReadScene;

type
  TRealShelfForm = class(TForm)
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
    FScene: TPhotoScene;
    FFatal: string;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure DrawPhoto(const AC: TCanvas; AIndex: Integer; const AR: TRect);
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

var
  RealShelfForm370: TRealShelfForm;

implementation

{$R *.lfm}

const
  ColBg = $00120F0C;
  ColCard = $001A1712;
  ColEdge = $003A3428;
  ColInk = $00F4F0E8;
  ColDim = $00A79E8C;
  ColFaint = $006E6656;
  ColOk = $0070C080;
  ColMark = $004040E8;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);

{ ------------------------------------------------------------------ helpers }

procedure TRealShelfForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TRealShelfForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S);
  AC.Brush.Style := bsSolid;
end;

procedure TRealShelfForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

{ ------------------------------------------------------------------ left }

procedure TRealShelfForm.DrawPhoto(const AC: TCanvas; AIndex: Integer; const AR: TRect);
const
  X0F = 0.08;
  X1F = 0.93;
  Y0F = 0.16;
  Y1F = 0.94;
var
  Bmp: TBitmap;
  R, C, X, Y, W, H: Integer;
  Info: TPhotoInfo;
begin
  Info := FScene.Photo(AIndex);
  AC.Brush.Color := $000B0906;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  if not Info.Loaded then
    begin
      TextAt(AC, AR.Left + 12, AR.Top + 12, 'photo missing', ColFaint, 10, False);
      Exit;
    end;

  Bmp := FScene.Image(AIndex);
  AC.StretchDraw(AR, Bmp);

  W := Round((X1F - X0F) * AR.Width);
  H := Round((Y1F - Y0F) * AR.Height);
  AC.Pen.Color := ColMark;
  AC.Pen.Width := 2;
  AC.Brush.Style := bsClear;
  for R := 0 to FScene.Rows - 1 do
    for C := 0 to FScene.Cols - 1 do
      if FScene.IsConsEmpty(AIndex, R, C) then
        begin
          X := AR.Left + Round(X0F * AR.Width) + C * W div FScene.Cols;
          Y := AR.Top + Round(Y0F * AR.Height) + R * H div FScene.Rows;
          AC.Rectangle(X + 1, Y + 1, X + W div FScene.Cols - 1,
            Y + H div FScene.Rows - 1);
        end;
  AC.Brush.Style := bsSolid;
  AC.Pen.Width := 1;
end;

procedure TRealShelfForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, R, C, CW, CH, X, Y, GapX, GapY: Integer;
  Cell: TRect;
  Info: TPhotoInfo;
  Col: TColor;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '六张门店照片：红框是五条路线一致认为空着的面位',
    '照片本身就是数据；每一格按四层十面切开，纹理和颜色一起看');

  GapX := 16;
  GapY := 30;
  CW := (W - 2 * 22 - 2 * GapX) div 3;
  CH := (H - 96 - 112 - GapY) div 2;

  for I := 0 to 5 do
    begin
      R := I div 3;
      C := I mod 3;
      X := 22 + C * (CW + GapX);
      Y := 90 + R * (CH + GapY);
      Cell := Rect(X, Y, X + CW, Y + CH);

      DrawPhoto(AC, I, Cell);

      Info := FScene.Photo(I);
      TextAt(AC, X, Y + CH + 6, Info.Caption, ColDim, 9, False);
      if Info.ConsEmpty > 0 then Col := ColMark else Col := ColFaint;
      RightAt(AC, X + CW, Y + CH + 6, Format('空 %d 格', [Info.ConsEmpty]), Col, 9, True);
    end;

  TextAt(AC, 22, H - 54, '红框不是猜的：五条路线里有三条以上说"这里没有包装"，才框。',
    ColDim, 10, False);
  TextAt(AC, 22, H - 32, '照片 3 的白色薯片袋、照片 5 的白底罐头标最容易被当成空位——这就是只看颜色的代价。',
    ColFaint, 9, False);
end;

{ ----------------------------------------------------------------- right }

procedure TRealShelfForm.DrawRight(const AC: TCanvas);
var
  W, Y, I, BarX, BarMax, BarLen, Total: Integer;
  M: TMethodInfo;
  Col: TColor;
begin
  W := pbRight.Width;
  PaintCard(AC, Rect(0, 0, W, pbRight.Height), '五条路线：同六张照片，五种读法',
    '条长＝它一共标出多少面位空着（六张照片共 240 个面位）');

  Total := FScene.PhotoCount * FScene.Rows * FScene.Cols;
  BarX := 18;
  BarMax := W - 40;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 100 + (I - 1) * 64;
      Col := ColRoute[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);
      TextAt(AC, 46, Y + 18, Format('%s · 与共识一致 %.0f%% · 标出 %d',
        [M.Note, M.Acc * 100, M.Flags]), ColFaint, 8, False);

      if M.Bill < 10000 then
        RightAt(AC, W - 20, Y, Format('%.0f 元/年', [M.Bill]), Col, 10,
          I = FScene.BestMethod)
      else
        RightAt(AC, W - 20, Y, Format('%.0f 万/年', [M.Bill / 10000]), Col, 10,
          I = FScene.BestMethod);
      RightAt(AC, W - 20, Y + 18, Format('对 %d · 漏 %d · 白跑 %d',
        [M.Right, M.Miss, M.FalseAlarm]), ColFaint, 8, False);

      BarLen := Round(M.Flags / Max(1, Total) * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + 44, BarX + Max(2, BarLen), Y + 52);
    end;

  Y := 100 + 5 * 64 - 2;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y - 8);
  AC.LineTo(W - 18, Y - 8);

  M := FScene.Method(FScene.BestMethod);
  TextAt(AC, 18, Y, Format('最靠得住的是 %s %s：%d 个面位标对，一年 %.0f 元。',
    [M.Key, M.Name, M.Right, M.Bill]), ColInk, 11, True);
  TextAt(AC, 18, Y + 28, Format('只看纹理的 R1 标了 %d 个、白跑 %d 次；只看颜色的 R2 标了 %d 个、漏 %d 个。',
    [FScene.Method(1).Flags, FScene.Method(1).FalseAlarm,
     FScene.Method(2).Flags, FScene.Method(2).Miss]), ColDim, 10, False);
  TextAt(AC, 18, Y + 52, '两种证据一起看，才分得清"真的空了"和"包装本来就是浅色"。', ColFaint, 10, False);
end;

{ ------------------------------------------------------------------ form }

procedure TRealShelfForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TRealShelfForm.Boot;
var
  Dir: string;
begin
  if FScene <> nil then Exit;

  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('370 six shelf photographs, five ways to read a facing');

  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  Dir := DemoExeDir;
  FScene := TPhotoScene.Create(Dir);
  EvidenceNote('scene created');
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
  FReady := True;
  UpdateKpi;
  LayoutKpi;
end;

procedure TRealShelfForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TRealShelfForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

{ The four KPI blocks are laid out on a 26 + n * (width div 4) grid.  At the
  design width of 1360 this reproduces the .lfm coordinates (26 / 366 / 706 /
  1046) exactly, and it keeps the right-most block inside the client area once
  the window is dragged narrower - a fixed Left would leave "2400 yuan a year"
  cut in half at 1180 pixels wide. }
procedure TRealShelfForm.LayoutKpi;
var
  W, Step, I: Integer;
  Box: array [0 .. 3] of TLabel;
  Val: array [0 .. 3] of TLabel;
begin
  if pnlKpi = nil then Exit;
  W := pnlKpi.ClientWidth;
  if W <= 0 then Exit;
  Step := W div 4;
  Box[0] := k1;  Box[1] := k2;  Box[2] := k3;  Box[3] := k4;
  Val[0] := k1v; Val[1] := k2v; Val[2] := k3v; Val[3] := k4v;
  for I := 0 to 3 do
  begin
    if Box[I] <> nil then Box[I].Left := 26 + I * Step;
    if Val[I] <> nil then Val[I].Left := 26 + I * Step;
  end;
end;

procedure TRealShelfForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TRealShelfForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TRealShelfForm.UpdateKpi;
var
  M: TMethodInfo;
begin
  if FScene = nil then Exit;
  M := FScene.Method(FScene.BestMethod);
  k1.Caption := '五条路线里最靠得住的一条';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它与共识一致多少';
  k2v.Caption := Format('%.0f %%', [M.Acc * 100]);
  k3.Caption := '它标出多少空位（共 240）';
  k3v.Caption := Format('%d 格', [M.Flags]);
  k4.Caption := '照它补货，一年白跑加漏损';
  if M.Bill < 10000 then
    k4v.Caption := Format('%.0f 元 / 年', [M.Bill])
  else
    k4v.Caption := Format('%.0f 万 / 年', [M.Bill / 10000]);
  lblSub.Caption := Format('6 张照片 · 每张 4 层 x 10 面 = 240 个面位 · 共识空着 %d 个',
    [FScene.ConsTotal]);
end;

procedure TRealShelfForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TRealShelfForm.FaultCount: Integer;
begin
  if FScene = nil then
    begin
      Result := 1;
      Exit;
    end;
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

function TRealShelfForm.ReportText: string;
begin
  if FScene = nil then
    begin
      Result := 'FAIL  prepare  ' + FFatal;
      Exit;
    end;
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TRealShelfForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TRealShelfForm.SavePreview(const AFile: string): Boolean;
begin
  { the source saves the whole window twice here, so the preview keeps that }
  Result := SaveWindow(AFile);
end;

procedure TRealShelfForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, R, C: Integer;
  M: TMethodInfo;
  Fn: string;
begin
  Fn := DemoOutFile('shelf_read', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,note,flags,right,miss,false_alarm,agreement,bill_per_year');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        L.Add(Format('%s,%s,%s,%d,%d,%d,%d,%.3f,%.0f',
          [M.Key, M.Name, M.Note, M.Flags, M.Right, M.Miss, M.FalseAlarm, M.Acc, M.Bill]));
      end;
    L.Add('');
    L.Add('photo,row,col,empty_by_consensus');
    for I := 0 to FScene.PhotoCount - 1 do
      for R := 0 to FScene.Rows - 1 do
        for C := 0 to FScene.Cols - 1 do
          L.Add(Format('%d,%d,%d,%d',
            [I + 1, R + 1, C + 1, Ord(FScene.IsConsEmpty(I, R, C))]));
    DemoWriteCsv(Fn, L);
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TRealShelfForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '六张门店货架照片，正面平视，每张四层、每层十个面位。' + sLineBreak +
    '空着的面位露出货架背板和价签槽：几乎没有纵向纹理，也几乎没有颜色。' + sLineBreak +
    sLineBreak +
    '每条路线只用了照片里的两三个数：' + sLineBreak +
    'R1 只看纹理：纹理几乎为零就算空。' + sLineBreak +
    'R2 只看颜色：灰得没有色差就算空。' + sLineBreak +
    'R3 纹理加颜色，两个都要低。' + sLineBreak +
    'R4 纹理加同行比较：还要跟这一层其他面位的亮度接近。' + sLineBreak +
    'R5 再加左右邻居：自己和左右都平，才算空。' + sLineBreak +
    sLineBreak +
    '没有人工标注的真值，所以用五条的多数票当共识，再拿每条去对共识；' + sLineBreak +
    '账：一个面位空一个月丢 380 元毛利，白跑一趟 25 元，每月巡检四次，年账乘十二。' + sLineBreak +
    sLineBreak +
    '照片是示例素材，与程序放在同一个目录下，命名 _370_RealShelf_photos_shelf1..6.jpg，' + sLineBreak +
    '换成自家门店的照片即可（只要文件名不变、正面平视、每张四层十面）。');
end;

end.
