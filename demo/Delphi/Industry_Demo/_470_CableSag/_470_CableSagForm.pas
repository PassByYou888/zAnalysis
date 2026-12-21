unit _470_CableSagForm;

{

  470 - the deck.  Three pages, everything drawn from the model:

    1  the route profile: ground, towers, conductor at 60 C, clearance marks
    2  the ten spans as numbers, and the margin as bars
    3  what it means, and the CSV a planner can take away

}

interface

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.Types, System.StrUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.Grids, Vcl.ExtCtrls,
  Vcl.Imaging.pngimage,
  IndustryDemo.Files,
  _470_CableSagScene;

const
  SagPages = 3;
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
  TCableForm = class(TForm)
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
    pbProfile: TPaintBox;
    lblNote1: TLabel;
    pnlP2: TPanel;
    sgSpan: TStringGrid;
    pbBars: TPaintBox;
    pnlP3: TPanel;
    memoConc: TMemo;
    btnCsv: TButton;
    lblNote3: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pbProfilePaint(Sender: TObject);
    procedure pbBarsPaint(Sender: TObject);
    procedure sgSpanDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
    procedure btnCsvClick(Sender: TObject);
  private
    FCable: TCableScene;
    FPage: Integer;
    FCsv: string;
    procedure Boot;
    procedure StyleGrid;
    procedure ForceRender;
    procedure RefreshDeck;
    procedure ShowPageEx(const AIndex: Integer);
    procedure DrawProfile(ACanvas: TCanvas; const ARect: TRect);
    procedure DrawMarginBars(ACanvas: TCanvas; const ARect: TRect);
    procedure FillGrid;
    procedure ComposeMemo;
  public
    { the deck is laid out at 1360x900; a shorter desktop only trims the
      body panel, so the pages are checked against the body they got }
    function PageFits: Boolean;
    function SaveWindow(const AFile: string): Boolean;
    procedure ShowPage(const AIndex: Integer);
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    property Scene: TCableScene read FCable;
  end;

var
  CableForm: TCableForm;

implementation

function PrintWindowX(hWnd: HWND; hdcBlt: HDC; nFlags: UINT): BOOL;
  stdcall; external 'user32.dll' name 'PrintWindow';

{$R *.dfm}

const
  { the drawing palette of the suite, kept local so the form does not depend
    on another demo's unit }
  CLine = 13158600;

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

function TCableForm.TotalControls: Integer;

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

function TCableForm.PageFits: Boolean;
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

procedure TCableForm.FormCreate(Sender: TObject);
begin
  FCable := TCableScene.Create;
  FPage := 0;
  Boot;
end;

procedure TCableForm.FormDestroy(Sender: TObject);
begin
  FCable.Free;
end;

procedure TCableForm.Boot;
begin
  FCable.Prepare;
  FillGrid;
  StyleGrid;
  ComposeMemo;
  ShowPageEx(0);
end;

procedure TCableForm.StyleGrid;
var
  I: Integer;
begin
  sgSpan.Font.Name := 'Microsoft YaHei UI';
  sgSpan.Font.Size := 10;
  sgSpan.Font.Color := CInk;
  sgSpan.Color := CCard;
  sgSpan.FixedColor := CBg;
  sgSpan.RowHeights[0] := 32;
  for I := 1 to sgSpan.RowCount - 1 do
    sgSpan.RowHeights[I] := 28;
end;

procedure TCableForm.ForceRender;
begin
  if FPage = 0 then
    pbProfile.Invalidate
  else if FPage = 1 then
    begin
      pbBars.Invalidate;
      sgSpan.Invalidate;
    end;
end;

procedure TCableForm.RefreshDeck;
var
  W: TCableScene;
begin
  W := FCable;
  lblK1v.Caption := Format('%.2f m', [W.Span[W.WorstSpan].Clear60]);
  lblK1c.Caption := '最差跨 60 C 净空（限 ' + Format('%.2f', [SagLimitM]) + ' m）';
  lblK2v.Caption := IntToStr(W.FailCount) + ' / ' + IntToStr(SagSpans);
  lblK2c.Caption := '低于限值的跨数';
  lblK3v.Caption := Format('%.0f m', [W.TotalLength]);
  lblK3c.Caption := '线路长度 · 10 跨';
  lblK4v.Caption := W.Verdict;
  lblK4c.Caption := '判定：低于限值就要重算张力';
  if W.FailCount > 0 then
    lblK4v.Font.Color := CBad
  else if W.WarnCount > 0 then
    lblK4v.Font.Color := CWarn
  else
    lblK4v.Font.Color := CGood;
  lblStatus.Caption := Format('60 C 最热工况：%d 跨低于 %.2f m，%d 跨进入关注区；合计 %.0f m',
    [W.FailCount, SagLimitM, W.WarnCount, W.TotalLength]);
end;

procedure TCableForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlP2.Visible := AIndex = 1;
  pnlP3.Visible := AIndex = 2;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, SagPages]);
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

procedure TCableForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TCableForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag);
end;

procedure TCableForm.FormResize(Sender: TObject);
begin
  ForceRender;
end;

procedure TCableForm.DrawProfile(ACanvas: TCanvas; const ARect: TRect);
var
  I, K, Steps: Integer;
  Tot, Acc, X, U, Y, Ground, Top, Sag, Clr, Px, Py: Double;
  X0, Y0, Wd, Ht: Integer;
  R: TRect;
begin
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);

  X0 := ARect.Left + 44;
  Y0 := ARect.Top + 16;
  Wd := ARect.Width - 96;
  Ht := ARect.Height - 76;

  { the frame of the drawing, 0 m at the bottom, 40 m at the top }
  ACanvas.Pen.Color := CGrid;
  ACanvas.Pen.Width := 1;
  for K := 0 to 4 do
    begin
      Py := Y0 + Ht - K * Ht / 4;
      ACanvas.MoveTo(X0, Round(Py));
      ACanvas.LineTo(X0 + Wd, Round(Py));
      PutText(ACanvas, RectOf(X0 - 40, Round(Py) - 9, 36, 18),
        Format('%.0f m', [K * 10.0]), 8, CMuted, False, taRightJustify);
    end;

  Tot := FCable.TotalLength;
  if Tot <= 0 then
    Exit;

  { ground: a half sine per span, highest in the middle }
  ACanvas.Pen.Color := 7763574;
  ACanvas.Pen.Width := 2;
  Steps := 24;
  ACanvas.MoveTo(X0, Round(Y0 + Ht));
  Acc := 0;
  for I := 0 to SagSpans - 1 do
    begin
      for K := 1 to Steps do
        begin
          U := K / Steps;
          Ground := FCable.Span[I].Ground * Sin(Pi * U);
          Px := X0 + ((Acc + U * FCable.Span[I].LenM) / Tot) * Wd;
          Py := Y0 + Ht - Ground / 40 * Ht;
          ACanvas.LineTo(Round(Px), Round(Py));
        end;
      Acc := Acc + FCable.Span[I].LenM;
    end;

  { towers }
  Acc := 0;
  for I := 0 to SagSpans - 1 do
    begin
      Px := X0 + (Acc / Tot) * Wd;
      ACanvas.Pen.Color := CLine;
      ACanvas.Pen.Width := 3;
      ACanvas.MoveTo(Round(Px), Round(Y0 + Ht));
      ACanvas.LineTo(Round(Px), Round(Y0 + Ht - FCable.Span[I].TwrA / 40 * Ht));
      Acc := Acc + FCable.Span[I].LenM;
    end;
  Px := X0 + Wd;
  ACanvas.Pen.Color := CLine;
  ACanvas.MoveTo(Round(Px), Round(Y0 + Ht));
  ACanvas.LineTo(Round(Px), Round(Y0 + Ht - FCable.Span[SagSpans - 1].TwrB / 40 * Ht));

  { conductor at 60 C, one parabola per span }
  Acc := 0;
  for I := 0 to SagSpans - 1 do
    begin
      ACanvas.Pen.Color := CAccent;
      ACanvas.Pen.Width := 2;
      Steps := 30;
      for K := 0 to Steps do
        begin
          U := K / Steps;
          Top := FCable.Span[I].TwrA + (FCable.Span[I].TwrB - FCable.Span[I].TwrA) * U;
          Sag := 4 * FCable.SagAt(I, SagHotT) * U * (1 - U);
          Px := X0 + ((Acc + U * FCable.Span[I].LenM) / Tot) * Wd;
          Py := Y0 + Ht - (Top - Sag) / 40 * Ht;
          if K = 0 then
            ACanvas.MoveTo(Round(Px), Round(Py))
          else
            ACanvas.LineTo(Round(Px), Round(Py));
        end;
      Acc := Acc + FCable.Span[I].LenM;
    end;

  { the clearance we are arguing about, on the worst span }
  I := FCable.WorstSpan;
  if FCable.Span[I].State = 'FAIL' then
    begin
      Acc := 0;
      for K := 0 to I - 1 do
        Acc := Acc + FCable.Span[K].LenM;
      Px := X0 + ((Acc + FCable.Span[I].LenM / 2) / Tot) * Wd;
      Clr := FCable.Span[I].Clear60;
      Py := Y0 + Ht - (FCable.Span[I].Ground + Clr) / 40 * Ht;
      ACanvas.Pen.Color := CBad;
      ACanvas.Pen.Width := 2;
      ACanvas.MoveTo(Round(Px), Round(Y0 + Ht - FCable.Span[I].Ground / 40 * Ht));
      ACanvas.LineTo(Round(Px), Round(Py));
      PutText(ACanvas, RectOf(Round(Px) + 8, Round(Py) - 26, 260, 18),
        Format('span %d  60 C 净空 %.2f m', [FCable.Span[I].Id, Clr]),
        9, CBad, True, taLeftJustify);
    end;

  R := RectOf(ARect.Left + 12, ARect.Bottom - 26, ARect.Width - 24, 20);
  PutText(ACanvas, R,
    Format('红线 = 最后一跨的净空；限值 %.2f m，关注 %.2f m；全线 %.0f m', [SagLimitM, SagWarnM, Tot]),
    9, CMuted, False, taLeftJustify);
end;

procedure TCableForm.pbProfilePaint(Sender: TObject);
begin
  DrawProfile(pbProfile.Canvas, pbProfile.ClientRect);
end;

procedure TCableForm.DrawMarginBars(ACanvas: TCanvas; const ARect: TRect);
var
  I, X0, Y0, Wd, Ht, Y, Mid, L: Integer;
  Frac: Double;
begin
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  X0 := ARect.Left + 120;
  Y0 := ARect.Top + 24;
  Wd := ARect.Width - 200;
  Ht := ARect.Height - 72;

  { zero line: the limit; bars to the right have margin, to the left are short }
  Mid := X0 + Wd div 3;
  ACanvas.Pen.Color := CGrid;
  ACanvas.MoveTo(Mid, Y0 - 8);
  ACanvas.LineTo(Mid, Y0 + Ht + 8);
  PutText(ACanvas, RectOf(Mid - 60, Y0 - 24, 120, 16), '限值 0', 8, CMuted, False, taCenter);
  PutText(ACanvas, RectOf(X0, Y0 - 24, 120, 16), '不够', 8, CBad, False, taLeftJustify);
  PutText(ACanvas, RectOf(Mid + Wd div 3, Y0 - 24, 160, 16), '余量充足', 8, CGood, False, taLeftJustify);

  for I := 0 to SagSpans - 1 do
    begin
      Y := Y0 + I * (Ht div SagSpans);
      PutText(ACanvas, RectOf(ARect.Left + 14, Y - 2, 96, 18),
        Format('span %02d', [FCable.Span[I].Id]), 9, CInk, False, taLeftJustify);
      Frac := FCable.Span[I].Margin / 12;   { +-12 m fills the half width }
      if Frac > 1 then
        Frac := 1;
      if Frac < -1 then
        Frac := -1;
      L := Round(Frac * (Wd div 3));
      if L < 0 then
        begin
          ACanvas.Brush.Color := CBad;
          ACanvas.Rectangle(Mid + L, Y, Mid, Y + 14);
        end
      else
        begin
          if FCable.Span[I].State = 'WARN' then
            ACanvas.Brush.Color := CWarn
          else
            ACanvas.Brush.Color := CGood;
          ACanvas.Rectangle(Mid, Y, Mid + Max(2, L), Y + 14);
        end;
      PutText(ACanvas, RectOf(Mid + L + IfThen(L < 0, -84, 8), Y - 1, 80, 18),
        Format('%.1f m', [FCable.Span[I].Margin]), 9, CInk, False, taRightJustify);
    end;

  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Bottom - 26, ARect.Width - 24, 20),
    '条长 = 60 C 净空减限值（满格 12 m）；红色向左是欠的，黄条是只剩不到 1.5 m 的跨',
    9, CMuted, False, taLeftJustify);
end;

procedure TCableForm.pbBarsPaint(Sender: TObject);
begin
  DrawMarginBars(pbBars.Canvas, pbBars.ClientRect);
end;

procedure TCableForm.FillGrid;
const
  Head: array [0 .. 6] of string = ('跨号', '档距 m', '弧垂 60C m', '净空 60C m', '余量 m', '状态', '备注');
var
  I, C: Integer;
  S: TSpan;
begin
  sgSpan.ColCount := 7;
  sgSpan.RowCount := SagSpans + 1;
  sgSpan.ColWidths[0] := 90;
  sgSpan.ColWidths[1] := 110;
  sgSpan.ColWidths[2] := 130;
  sgSpan.ColWidths[3] := 130;
  sgSpan.ColWidths[4] := 110;
  sgSpan.ColWidths[5] := 100;
  sgSpan.ColWidths[6] := 660;
  for C := 0 to 6 do
    sgSpan.Cells[C, 0] := Head[C];
  for I := 0 to SagSpans - 1 do
    begin
      S := FCable.Span[I];
      sgSpan.Cells[0, I + 1] := Format('%02d', [S.Id]);
      sgSpan.Cells[1, I + 1] := Format('%.0f', [S.LenM]);
      sgSpan.Cells[2, I + 1] := Format('%.2f', [S.Sag60]);
      sgSpan.Cells[3, I + 1] := Format('%.2f', [S.Clear60]);
      sgSpan.Cells[4, I + 1] := Format('%.2f', [S.Margin]);
      sgSpan.Cells[5, I + 1] := S.State;
      sgSpan.Cells[6, I + 1] := S.Note;
    end;
end;

procedure TCableForm.sgSpanDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  S: string;
  TC: TColor;
begin
  S := sgSpan.Cells[ACol, ARow];
  sgSpan.Canvas.Brush.Color := CCard;
  if ARow = 0 then
    sgSpan.Canvas.Brush.Color := CBg;
  sgSpan.Canvas.FillRect(Rect);
  TC := CInk;
  if (ARow > 0) and (ACol = 5) then
    begin
      if S = 'FAIL' then
        TC := CBad
      else if S = 'WARN' then
        TC := CWarn
      else
        TC := CGood;
    end;
  if (ARow > 0) and (ACol = 4) and (StrToFloatDef(S, 0) < 0) then
    TC := CBad;
  sgSpan.Canvas.Font.Color := TC;
  sgSpan.Canvas.Font.Name := 'Microsoft YaHei UI';
  sgSpan.Canvas.Font.Size := 10;
  if ACol = 5 then
    sgSpan.Canvas.Font.Style := [fsBold];
  InflateRect(Rect, -6, 0);
  DrawText(sgSpan.Canvas.Handle, PChar(S), Length(S), Rect,
    DT_SINGLELINE or DT_VCENTER or DT_LEFT or DT_NOPREFIX);
  sgSpan.Canvas.Font.Style := [];
end;

procedure TCableForm.ComposeMemo;
var
  I: Integer;
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add('470 架空线弧垂与对地净空');
    L.Add('');
    for I := 0 to FCable.Report.Count - 1 do
      L.Add(FCable.Report[I]);
    L.Add('');
    L.Add('怎么读这张表');
    L.Add('弧垂随温度涨：60 C 的弧垂比 40 C 大，净空是塔高减地面再减弧垂，长跨最先不够。');
    L.Add('一跨不够不是把全线张力拉紧就完事：相邻跨的弧垂会跟着变，要按耐张段重算。');
    L.Add('');
    L.Add('现在该做什么');
    L.Add(FCable.Verdict + '：' + FCable.VerdictText);
    memoConc.Lines.Assign(L);
  finally
    L.Free;
  end;
end;

procedure TCableForm.btnCsvClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  S: TSpan;
begin
  L := TStringList.Create;
  try
    L.Add('span,length_m,tower_a_m,tower_b_m,ground_m,sag40_m,sag60_m,clear60_m,margin_m,state,note');
    for I := 0 to SagSpans - 1 do
      begin
        S := FCable.Span[I];
        L.Add(Format('%d,%.0f,%.1f,%.1f,%.1f,%.3f,%.3f,%.3f,%.3f,%s,%s',
          [S.Id, S.LenM, S.TwrA, S.TwrB, S.Ground, S.Sag40, S.Sag60, S.Clear60,
           S.Margin, S.State, S.Note]));
      end;
    L.Add(Format('summary,limit=%.3f,warn=%.3f,fail=%d,warn_count=%d,verdict=%s',
      [SagLimitM, SagWarnM, FCable.FailCount, FCable.WarnCount, FCable.Verdict]));
    FCsv := DemoOutFile('rows', '.csv');
    L.SaveToFile(FCsv);
    lblNote3.Caption := '已导出：' + ExtractFileName(FCsv);
    lblNote3.Font.Color := CGood;
  finally
    L.Free;
  end;
end;

function TCableForm.SaveWindow(const AFile: string): Boolean;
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
    P := Point(0, 0);
    DC := GetDC(Handle);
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

function TCableForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SagPages - 1 do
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
