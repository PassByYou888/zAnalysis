unit _471_TorqueAuditForm;

{

  471 - the deck.  Three pages:

    1  every bolt on one torque-angle plot, with the pass window drawn on it
    2  only the ten that failed, and what kind of failure they are
    3  what to do with the lot, and the CSV

}

interface

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.Types, System.StrUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.Grids, Vcl.ExtCtrls,
  Vcl.Imaging.pngimage,
  IndustryDemo.Files,
  _471_TorqueAuditScene;

const
  AudPages = 3;
  CBg = 1974824;
  CCard = 2435633;
  CInk = 15986150;
  CMuted = 10852491;
  CGrid = 10526880;
  CGood = 8431580;
  CWarn = 2584831;
  CBad = 4474623;
  CAccent = 3970800;

type
  TAuditForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    pnlK1: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    pnlK2: TPanel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    pnlK3: TPanel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    pnlK4: TPanel;
    lblK4v: TLabel;
    lblK4c: TLabel;
    pnlNav: TPanel;
    btnP1: TButton;
    btnP2: TButton;
    btnP3: TButton;
    lblStatus: TLabel;
    pnlBody: TPanel;
    pnlP1: TPanel;
    pbPlot: TPaintBox;
    lblNote1: TLabel;
    pnlP2: TPanel;
    sgBad: TStringGrid;
    pbCount: TPaintBox;
    pnlP3: TPanel;
    memoConc: TMemo;
    btnCsv: TButton;
    lblNote3: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pbPlotPaint(Sender: TObject);
    procedure pbCountPaint(Sender: TObject);
    procedure sgBadDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
    procedure btnCsvClick(Sender: TObject);
  private
    FAudit: TAuditScene;
    FPage: Integer;
    FCsv: string;
    procedure Boot;
    procedure StyleGrid;
    procedure ForceRender;
    procedure RefreshDeck;
    procedure ShowPageEx(const AIndex: Integer);
    procedure DrawPlot(ACanvas: TCanvas; const ARect: TRect);
    procedure DrawCounts(ACanvas: TCanvas; const ARect: TRect);
    function ColourOf(const ACode: string): TColor;
    procedure FillGrid;
    procedure ComposeMemo;
  public
    { the deck is laid out at 1360x900; a shorter desktop only trims the
      body panel, so the pages are checked against the body they got }
    function PageFits: Boolean;
    procedure ShowPage(const AIndex: Integer);
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    function SaveWindow(const AFile: string): Boolean;
    property Scene: TAuditScene read FAudit;
  end;

var
  AuditForm: TAuditForm;

implementation

{$R *.dfm}

function PrintWindowX(hWnd: HWND; hdcBlt: HDC; nFlags: UINT): BOOL;
  stdcall; external 'user32.dll' name 'PrintWindow';

procedure PutText(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean;
  const AAlign: TAlignment);
var
  F: TFont;
  R: TRect;
begin
  F := TFont.Create;
  try
    F.Name := 'Microsoft YaHei UI';
    F.Size := ASize;
    F.Color := AColor;
    F.Charset := GB2312_CHARSET;
    if ABold then
      F.Style := [fsBold];
    ACanvas.Font.Assign(F);
    ACanvas.Brush.Style := bsClear;
    R := ARect;
    DrawText(ACanvas.Handle, PChar(AText), Length(AText), R,
      DT_SINGLELINE or DT_VCENTER or DT_NOPREFIX or
      IfThen(AAlign = taCenter, DT_CENTER, IfThen(AAlign = taRightJustify, DT_RIGHT, DT_LEFT)));
  finally
    F.Free;
  end;
end;

function RectOf(const ALeft, ATop, AWidth, AHeight: Integer): TRect;
begin
  Result := Rect(ALeft, ATop, ALeft + AWidth, ATop + AHeight);
end;

function TAuditForm.TotalControls: Integer;

  function Walk(const AControl: TControl): Integer;
  var
    I: Integer;
  begin
    Result := 1;
    if AControl is TWinControl then
      for I := 0 to TWinControl(AControl).ControlCount - 1 do
        Result := Result + Walk(TWinControl(AControl).Controls[I]);
  end;

var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ComponentCount - 1 do
    if Components[I] is TControl then
      Result := Result + Walk(TControl(Components[I]));
end;

function TAuditForm.PageFits: Boolean;
var
  I, J: Integer;
  P: TPanel;
begin
  Result := pnlBody.ClientHeight > 0;
  if not Result then
      Exit;
  for I := 0 to pnlBody.ControlCount - 1 do
    if pnlBody.Controls[I] is TPanel then
      begin
        P := TPanel(pnlBody.Controls[I]);
        for J := 0 to P.ControlCount - 1 do
          if (P.Controls[J].Top + P.Controls[J].Height) >
            pnlBody.ClientHeight then
              Result := False;
      end;
end;

procedure TAuditForm.FormCreate(Sender: TObject);
begin
  FAudit := TAuditScene.Create;
  FPage := 0;
  Boot;
end;

procedure TAuditForm.FormDestroy(Sender: TObject);
begin
  FAudit.Free;
end;

procedure TAuditForm.Boot;
begin
  FAudit.Prepare;
  FillGrid;
  StyleGrid;
  ComposeMemo;
  ShowPageEx(0);
end;

procedure TAuditForm.StyleGrid;
var
  I: Integer;
begin
  sgBad.Font.Name := 'Microsoft YaHei UI';
  sgBad.Font.Size := 10;
  sgBad.Font.Color := CInk;
  sgBad.Color := CCard;
  sgBad.FixedColor := CBg;
  sgBad.RowHeights[0] := 32;
  for I := 1 to sgBad.RowCount - 1 do
    sgBad.RowHeights[I] := 30;
end;

procedure TAuditForm.ForceRender;
begin
  if FPage = 0 then
    pbPlot.Invalidate
  else if FPage = 1 then
    begin
      pbCount.Invalidate;
      sgBad.Invalidate;
    end;
end;

procedure TAuditForm.RefreshDeck;
var
  S: TAuditScene;
begin
  S := FAudit;
  lblK1v.Caption := IntToStr(S.BadCount) + ' / ' + IntToStr(AudBolts);
  lblK1c.Caption := '不过判据的螺栓';
  lblK2v.Caption := IntToStr(S.CodeCount('SHORT-ANGLE'));
  lblK2c.Caption := '扭矩到了但角度不够（二次打）';
  lblK3v.Caption := IntToStr(S.CodeCount('RELAXED'));
  lblK3c.Caption := '24 h 后夹紧力掉了的';
  lblK4v.Caption := S.Verdict;
  lblK4c.Caption := '判定：有假紧就不放行';
  if S.Verdict = 'REJECT LOT' then
    lblK4v.Font.Color := CBad
  else if S.Verdict = 'REWORK' then
    lblK4v.Font.Color := CWarn
  else
    lblK4v.Font.Color := CGood;
  lblStatus.Caption := Format('峰值 %.0f±%.0f Nm，转角 %.0f..%.0f 度，残余 ≥ %.0f%% 峰值；%d 颗不过',
    [AudTarget, AudTol, AudAngleLo, AudAngleHi, AudResidualMin * 100, S.BadCount]);
end;

procedure TAuditForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlP2.Visible := AIndex = 1;
  pnlP3.Visible := AIndex = 2;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, AudPages]);
  btnP1.Font.Color := CMuted;
  btnP2.Font.Color := CMuted;
  btnP3.Font.Color := CMuted;
  case AIndex of
    0: btnP1.Font.Color := CAccent;
    1: btnP2.Font.Color := CAccent;
    2: btnP3.Font.Color := CAccent;
  end;
  RefreshDeck;
  ForceRender;
end;

procedure TAuditForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TAuditForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag);
end;

procedure TAuditForm.FormResize(Sender: TObject);
begin
  ForceRender;
end;

function TAuditForm.ColourOf(const ACode: string): TColor;
begin
  if ACode = 'LOW-TORQUE' then
    Result := CBad
  else if ACode = 'HIGH-TORQUE' then
    Result := 15376570
  else if ACode = 'SHORT-ANGLE' then
    Result := CWarn
  else if ACode = 'RELAXED' then
    Result := 7847040
  else
    Result := CGood;
end;

procedure TAuditForm.DrawPlot(ACanvas: TCanvas; const ARect: TRect);
var
  I, X0, Y0, Wd, Ht, Px, Py, Gx, Gy: Integer;
  B: TBolt;
  X, Y: Double;
  R: TRect;

  function Sx(const AAngle: Double): Integer;
  begin
    Result := X0 + Round(AAngle / 150 * Wd);
  end;

  function Sy(const ATorque: Double): Integer;
  begin
    Result := Y0 + Ht - Round((ATorque - 70) / 100 * Ht);
  end;

begin
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  X0 := ARect.Left + 70;
  Y0 := ARect.Top + 48;
  Wd := ARect.Width - 150;
  Ht := ARect.Height - 110;

  { the pass window }
  R := Rect(Sx(AudAngleLo), Sy(AudTarget + AudTol), Sx(AudAngleHi), Sy(AudTarget - AudTol));
  ACanvas.Brush.Color := 2106152;
  ACanvas.FillRect(R);
  ACanvas.Brush.Style := bsClear;
  ACanvas.Pen.Color := CGood;
  ACanvas.Pen.Width := 2;
  ACanvas.Rectangle(R);
  PutText(ACanvas, RectOf(R.Left + 8, R.Top + 4, 240, 18), '合格窗口', 9, CGood, True, taLeftJustify);

  { grid and axis labels }
  ACanvas.Pen.Color := CGrid;
  ACanvas.Pen.Width := 1;
  for I := 0 to 5 do
    begin
      Gy := Sy(70 + I * 20);
      ACanvas.MoveTo(X0, Gy);
      ACanvas.LineTo(X0 + Wd, Gy);
      PutText(ACanvas, RectOf(X0 - 54, Gy - 9, 48, 18), Format('%.0f', [70 + I * 20.0]), 8, CMuted, False, taRightJustify);
    end;
  for I := 0 to 5 do
    begin
      Gx := Sx(I * 30);
      ACanvas.MoveTo(Gx, Y0);
      ACanvas.LineTo(Gx, Y0 + Ht);
      PutText(ACanvas, RectOf(Gx - 30, Y0 + Ht + 6, 60, 18), Format('%.0f', [I * 30.0]), 8, CMuted, False, taCenter);
    end;
  PutText(ACanvas, RectOf(X0, Y0 + Ht + 24, Wd, 18), '转角（度，过贴合点之后）', 9, CMuted, False, taCenter);
  PutText(ACanvas, RectOf(ARect.Left + 8, Y0 - 26, 240, 18), '峰值扭矩 Nm', 9, CMuted, False, taLeftJustify);

  { one dot per bolt, colour = verdict }
  for I := 0 to AudBolts - 1 do
    begin
      B := FAudit.Bolt[I];
      Px := Sx(B.Angle);
      Py := Sy(B.Torque);
      ACanvas.Brush.Color := ColourOf(B.Code);
      ACanvas.Pen.Color := CBg;
      ACanvas.Pen.Width := 1;
      ACanvas.Ellipse(Px - 5, Py - 5, Px + 5, Py + 5);
    end;

  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Top, ARect.Width - 24, 18),
    '72 颗螺栓的扭矩-转角；落在绿框外的不一定都坏，但每一颗都要有说法',
    9, CMuted, False, taLeftJustify);
  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Bottom - 26, ARect.Width - 24, 20),
    '红 = 扭矩不够 · 紫 = 超扭 · 黄 = 角度不够（二次打） · 蓝 = 24 h 后松弛 · 绿 = 合格',
    9, CMuted, False, taLeftJustify);
end;

procedure TAuditForm.pbPlotPaint(Sender: TObject);
begin
  DrawPlot(pbPlot.Canvas, pbPlot.ClientRect);
end;

procedure TAuditForm.DrawCounts(ACanvas: TCanvas; const ARect: TRect);
const
  Cap: array [0 .. 4] of string = ('OK', 'LOW-TORQUE', 'HIGH-TORQUE', 'SHORT-ANGLE', 'RELAXED');
var
  I, X0, Y0, Wd, Ht, Y, Len, MaxV: Integer;
  Cnt: array [0 .. 4] of Integer;
  S: TAuditScene;
begin
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  S := FAudit;
  MaxV := 1;
  for I := 0 to 4 do
    begin
      Cnt[I] := S.CodeCount(Cap[I]);
      if Cnt[I] > MaxV then
        MaxV := Cnt[I];
    end;

  X0 := ARect.Left + 150;
  Y0 := ARect.Top + 28;
  Wd := ARect.Width - 300;
  Ht := ARect.Height - 70;
  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Top, ARect.Width - 24, 18),
    '按判据分组：同一批里坏法不一样，处理方式也不一样', 9, CMuted, False, taLeftJustify);

  for I := 0 to 4 do
    begin
      Y := Y0 + I * (Ht div 5);
      PutText(ACanvas, RectOf(ARect.Left + 14, Y, 130, 22), Cap[I], 9,
        ColourOf(Cap[I]), I = 0, taLeftJustify);
      Len := Round(Cnt[I] / MaxV * Wd);
      ACanvas.Brush.Color := ColourOf(Cap[I]);
      if Len > 0 then
        ACanvas.Rectangle(X0, Y + 2, X0 + Len, Y + 20);
      PutText(ACanvas, RectOf(X0 + Len + 8, Y, 90, 22),
        Format('%d 颗', [Cnt[I]]), 9, CInk, False, taLeftJustify);
    end;

  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Bottom - 24, ARect.Width - 24, 20),
    'LOW 和 SHORT 是没夹紧，要重打；HIGH 是过头，要换件；RELAXED 是夹紧力自己掉了，要查垫片',
    9, CMuted, False, taLeftJustify);
end;

procedure TAuditForm.pbCountPaint(Sender: TObject);
begin
  DrawCounts(pbCount.Canvas, pbCount.ClientRect);
end;

procedure TAuditForm.FillGrid;
const
  Head: array [0 .. 6] of string = ('螺栓号', '峰值 Nm', '转角 度', '残余 Nm', '残余/峰值', '判据', '现场说法');
var
  I, Row: Integer;
  B: TBolt;
begin
  sgBad.ColCount := 7;
  sgBad.RowCount := FAudit.BadCount + 1;
  sgBad.ColWidths[0] := 100;
  sgBad.ColWidths[1] := 120;
  sgBad.ColWidths[2] := 110;
  sgBad.ColWidths[3] := 120;
  sgBad.ColWidths[4] := 120;
  sgBad.ColWidths[5] := 150;
  sgBad.ColWidths[6] := 600;
  for I := 0 to 6 do
    sgBad.Cells[I, 0] := Head[I];
  Row := 0;
  for I := 0 to AudBolts - 1 do
    begin
      B := FAudit.Bolt[I];
      if B.Code = 'OK' then
        Continue;
      Inc(Row);
      sgBad.Cells[0, Row] := Format('%02d', [B.Id]);
      sgBad.Cells[1, Row] := Format('%.1f', [B.Torque]);
      sgBad.Cells[2, Row] := Format('%.1f', [B.Angle]);
      sgBad.Cells[3, Row] := Format('%.1f', [B.Residual]);
      sgBad.Cells[4, Row] := Format('%.2f', [B.Residual / Max(1E-6, B.Torque)]);
      sgBad.Cells[5, Row] := B.Code;
      sgBad.Cells[6, Row] := B.Note;
    end;
end;

procedure TAuditForm.sgBadDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  S: string;
  TC: TColor;
begin
  S := sgBad.Cells[ACol, ARow];
  sgBad.Canvas.Brush.Color := CCard;
  if ARow = 0 then
    sgBad.Canvas.Brush.Color := CBg;
  sgBad.Canvas.FillRect(Rect);
  TC := CInk;
  if (ARow > 0) and (ACol = 5) then
    TC := ColourOf(S);
  sgBad.Canvas.Font.Color := TC;
  sgBad.Canvas.Font.Name := 'Microsoft YaHei UI';
  sgBad.Canvas.Font.Size := 10;
  if ACol = 5 then
    sgBad.Canvas.Font.Style := [fsBold];
  InflateRect(Rect, -6, 0);
  DrawText(sgBad.Canvas.Handle, PChar(S), Length(S), Rect,
    DT_SINGLELINE or DT_VCENTER or DT_LEFT or DT_NOPREFIX);
  sgBad.Canvas.Font.Style := [];
end;

procedure TAuditForm.ComposeMemo;
var
  I: Integer;
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add('471 拧紧扭矩三判据');
    L.Add('');
    for I := 0 to FAudit.Report.Count - 1 do
      L.Add(FAudit.Report[I]);
    L.Add('');
    L.Add('三条判据为什么要一起看');
    L.Add('只看峰值：二次打能打出好看的扭矩，但螺栓根本没转，夹紧力是假的。');
    L.Add('只看角度：有的螺栓转角漂亮，扭矩却超了，螺纹已经在屈服。');
    L.Add('都不看残余：拧完就松的那几颗，扳手上的读数完全正常。');
    L.Add('');
    L.Add('现在该做什么');
    L.Add(FAudit.Verdict + '：' + FAudit.VerdictText);
    memoConc.Lines.Assign(L);
  finally
    L.Free;
  end;
end;

procedure TAuditForm.btnCsvClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  B: TBolt;
begin
  L := TStringList.Create;
  try
    L.Add('bolt,torque_nm,angle_deg,residual_nm,residual_ratio,code,note');
    for I := 0 to AudBolts - 1 do
      begin
        B := FAudit.Bolt[I];
        L.Add(Format('%d,%.1f,%.1f,%.1f,%.3f,%s,%s',
          [B.Id, B.Torque, B.Angle, B.Residual, B.Residual / Max(1E-6, B.Torque),
           B.Code, B.Note]));
      end;
    L.Add(Format('summary,bolts=%d,bad=%d,verdict=%s', [AudBolts, FAudit.BadCount, FAudit.Verdict]));
    FCsv := DemoOutFile('rows', '.csv');
    L.SaveToFile(FCsv);
    lblNote3.Caption := '已导出：' + ExtractFileName(FCsv);
    lblNote3.Font.Color := CGood;
  finally
    L.Free;
  end;
end;

function TAuditForm.SaveWindow(const AFile: string): Boolean;
var
  B: TBitmap;
  P: TPoint;
  DC: HDC;
begin
  Result := False;
  B := TBitmap.Create;
  try
    B.PixelFormat := pf24bit;
    B.Width := ClientWidth;
    B.Height := ClientHeight;
    SetWindowPos(Handle, HWND_TOPMOST, 0, 0, 0, 0,
      SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
    BringToFront;
    Application.ProcessMessages;
    Sleep(180);
    P := ClientToScreen(Point(0, 0));
    DC := GetDC(0);
    try
      BitBlt(B.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    SetWindowPos(Handle, HWND_NOTOPMOST, 0, 0, 0, 0,
      SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
    with TPngImage.Create do
      try
        Assign(B);
        SaveToFile(AFile);
      finally
        Free;
      end;
    Result := True;
  finally
    B.Free;
  end;
end;

function TAuditForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to AudPages - 1 do
    begin
      ShowPageEx(I);
      Application.ProcessMessages;
      Sleep(80);
      if SaveWindow(IncludeTrailingPathDelimiter(ADir) +
        ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
        Format('_page%d.png', [I + 1])) then
        Inc(Result);
    end;
end;

end.
