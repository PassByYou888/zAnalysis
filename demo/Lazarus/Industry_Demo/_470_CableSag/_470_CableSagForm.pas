unit _470_CableSagForm;

{

  470 - the window.

  Three pages, everything drawn from the model:

    1  the route profile: ground, towers, conductor at 60 C, clearance marks
    2  the ten spans as numbers, and the margin as bars
    3  what it means, and the CSV a planner can take away

  Every control on this form comes from _470_CableSagForm.lfm.  This unit only
  fills them and paints the two charts; it never creates a control.

  Ported from S:\Industry_Demo\_470_CableSag\_470_CableSagForm.pas.  What
  changed, and why:

    * System.* / Vcl.* / Winapi.* became the plain LCL unit names, and the form
      is a straight translation of the author's .dfm, so the geometry on screen
      is the designer's.
    * PutText no longer calls Win32 DrawText: the baseline is measured, which
      behaves the same on every widgetset and keeps the charts on the pixel grid.
    * Every filled bar sets Brush.Style := bsSolid next to Pen.Style := psClear.
      PutText leaves the brush clear, VCL still fills an ellipse or a rectangle
      in that state and LCL paints nothing, so an explicit style is the only way
      to get the same picture on both (see the 469 note in the porting KB).
    * SaveWindow goes through IndustryDemo.Host.CaptureForm instead of a desktop
      BitBlt behind a top-most window: no window server, no frame offset.
    * The CSV is written beside the executable through IndustryDemo.Files, and
      the single argument SaveToFile is already UTF-8 under LCL.
    * LayoutDeck was added: the designer fixed every coordinate for 1360x900 and
      at 1280 the fourth KPI card, the page canvases and the page number ran off
      the right edge.  At 1360 it reproduces the designer geometry exactly.
    * UiTree was added so the acceptance pass can prove the anchors without a
      viewer.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, Types, StrUtils,
  Graphics, Controls, Forms, Dialogs, StdCtrls, Grids, ExtCtrls, LCLType,
  IndustryDemo.Files, IndustryDemo.Host,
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
  CAccent = 3970800;      { RGB 240 150 60 }
  CLine = 13158600;       { tower legs, RGB 168 168 200 }

type
  TCableForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    pnlK1: TPanel;
    pnlK2: TPanel;
    pnlK3: TPanel;
    pnlK4: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    lblK3v: TLabel;
    lblK3c: TLabel;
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
    procedure btnCsvClick(Sender: TObject);
    procedure sgSpanDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
  private
    FCable: TCableScene;
    FPage: Integer;
    FCsv: string;
    procedure ShowPageEx(const AIndex: Integer);
    procedure LayoutDeck;
    procedure RefreshDeck;
    procedure StyleGrid;
    procedure FillGrid;
    procedure DrawProfile(ACanvas: TCanvas; const ARect: TRect);
    procedure DrawMarginBars(ACanvas: TCanvas; const ARect: TRect);
    procedure ComposeMemo;
  public
    { the deck is laid out at 1360x900; a shorter desktop only trims the
      body panel, so the pages are checked against the body they got }
    function PageFits: Boolean;
    procedure Boot;
    procedure ForceRender;
    function ExportCsv: string;
    function TotalControls: Integer;
    function SavePages(const ADir: string): Integer;
    function SaveWindow(const AFile: string): Boolean;
    procedure ShowPage(const AIndex: Integer);
    { port only: the control tree, so the acceptance run can prove the layout }
    function UiTree: string;
    property Scene: TCableScene read FCable;
    property Page: Integer read FPage;
    property CsvFile: string read FCsv;
  end;

var
  CableForm: TCableForm;

implementation

{$R *.lfm}

type
  TAlign2 = (taLeft, taCenter, taRight);

procedure PutText(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  ASize: Integer; AColor: TColor; ABold: Boolean; AAlign: TAlign2);
var
  X, Y: Integer;
begin
  ACanvas.Brush.Style := bsClear;
  ACanvas.Font.Name := 'Microsoft YaHei UI';
  ACanvas.Font.Size := ASize;
  ACanvas.Font.Color := AColor;
  if ABold then
    ACanvas.Font.Style := [fsBold]
  else
    ACanvas.Font.Style := [];

  case AAlign of
    taCenter: X := ARect.Left + (ARect.Width - ACanvas.TextWidth(AText)) div 2;
    taRight: X := ARect.Right - ACanvas.TextWidth(AText);
  else
    X := ARect.Left;
  end;
  Y := ARect.Top + (ARect.Height - ACanvas.TextHeight('Ag')) div 2;
  ACanvas.TextOut(X, Y, AText);
end;

function RectOf(const ALeft, ATop, AWidth, AHeight: Integer): TRect;
begin
  Result := Rect(ALeft, ATop, ALeft + AWidth, ATop + AHeight);
end;

{ ------------------------------------------------------------------- shell }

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
          if P.Controls[J].Visible and
            ((P.Controls[J].Top + P.Controls[J].Height) >
             pnlBody.ClientHeight) then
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
  RefreshDeck;
  LayoutDeck;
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
  case FPage of
    0: pbProfile.Invalidate;
    1:
      begin
        pbBars.Invalidate;
        sgSpan.Invalidate;
      end;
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

procedure TCableForm.LayoutDeck;
var
  I, Card, X, PageH, BodyW: Integer;
  Cards, Values, Caps: array [0 .. 3] of TControl;
begin
  { The designer fixed every coordinate for 1360x900 and the deck still looks
    exactly like that at that size.  Narrower windows are the reason this
    routine exists: the fourth KPI card ended at 1346, the page canvases at
    1348 and the page number at 1344, so at 1280 all three were clipped.
    Everything below is the same arithmetic the designer did, written against
    ClientWidth, so the proportions hold at any width. }
  BodyW := pnlBody.ClientWidth;
  PageH := pnlBody.ClientHeight;
  if (BodyW < 400) or (PageH < 200) then
      Exit;

  lblPage.Left := ClientWidth - 184;
  lblDeck.Left := lblPage.Left;

  if ClientWidth - 520 > 120 then
      lblStatus.Width := ClientWidth - 520;

  Cards[0] := pnlK1;
  Cards[1] := pnlK2;
  Cards[2] := pnlK3;
  Cards[3] := pnlK4;
  Values[0] := lblK1v;
  Values[1] := lblK2v;
  Values[2] := lblK3v;
  Values[3] := lblK4v;
  Caps[0] := lblK1c;
  Caps[1] := lblK2c;
  Caps[2] := lblK3c;
  Caps[3] := lblK4c;
  Card := (ClientWidth - 28 - 24) div 4;
  X := 14;
  for I := 0 to 3 do
    begin
      Cards[I].SetBounds(X, 8, Card, 72);
      Values[I].Width := Card - 28;
      Caps[I].Width := Card - 28;
      Inc(X, Card + 8);
    end;

  pbProfile.SetBounds(12, 8, BodyW - 24, PageH - 88);
  lblNote1.SetBounds(14, pbProfile.Top + pbProfile.Height + 8, BodyW - 30, 20);

  sgSpan.SetBounds(12, 8, BodyW - 24, 320);
  pbBars.SetBounds(12, 340, BodyW - 24, PageH - 392);

  memoConc.Height := PageH - 128;
  btnCsv.Top := memoConc.Top + memoConc.Height + 14;
  lblNote3.Top := btnCsv.Top + 8;
end;

procedure TCableForm.ShowPageEx(const AIndex: Integer);
var
  B: array [0 .. SagPages - 1] of TButton;
  I: Integer;
begin
  if (AIndex < 0) or (AIndex >= SagPages) then
      Exit;
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlP2.Visible := AIndex = 1;
  pnlP3.Visible := AIndex = 2;
  B[0] := btnP1;
  B[1] := btnP2;
  B[2] := btnP3;
  { the author marks the page in front by colouring the caption; the Windows
    theme paints TButton captions itself and ignores Font.Color, so the weight
    carries the same meaning on every widgetset (see the 469 note in the KB) }
  for I := 0 to SagPages - 1 do
    if I = FPage then
      begin
        B[I].Font.Color := CAccent;
        B[I].Font.Style := [fsBold];
      end
    else
      begin
        B[I].Font.Color := CMuted;
        B[I].Font.Style := [];
      end;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, SagPages]);
  RefreshDeck;
  ForceRender;
end;

procedure TCableForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TCableForm.FormResize(Sender: TObject);
begin
  LayoutDeck;
  ForceRender;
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

function TCableForm.UiTree: string;
var
  L: TStringList;

  procedure Walk(const AControl: TControl; const ADepth: Integer); forward;

  procedure WalkChildren(const AWin: TWinControl; const ADepth: Integer);
  var
    K: Integer;
  begin
    for K := 0 to AWin.ControlCount - 1 do
      Walk(AWin.Controls[K], ADepth);
  end;

  procedure Walk(const AControl: TControl; const ADepth: Integer);
  var
    S: string;
  begin
    S := StringOfChar(' ', ADepth * 2) + AControl.ClassName + ' ' + AControl.Name +
      Format('  L%d T%d W%d H%d', [AControl.Left, AControl.Top,
      AControl.Width, AControl.Height]);
    if AControl.Visible then
        S := S + ' vis'
    else
        S := S + ' hid';
    L.Add(S);
    if AControl is TWinControl then
        WalkChildren(TWinControl(AControl), ADepth + 1);
  end;

begin
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d body %dx%d', [ClientWidth, ClientHeight,
      pnlBody.ClientWidth, pnlBody.ClientHeight]));
    { walk the control tree from the form, exactly once per control: iterating
      the component list as well would print every child twice, because a child
      control is owned by the form }
    WalkChildren(Self, 0);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

procedure TCableForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag);
end;

{ ------------------------------------------------------------------ charts }

procedure TCableForm.DrawProfile(ACanvas: TCanvas; const ARect: TRect);
var
  I, K, Steps: Integer;
  Tot, Acc, X, U, Y, Ground, Tp, Sag, Clr, Px, Py: Double;
  X0, Y0, Wd, Ht: Integer;
  R: TRect;
begin
  ACanvas.Brush.Style := bsSolid;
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
        Format('%.0f m', [K * 10.0]), 8, CMuted, False, taRight);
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
          Tp := FCable.Span[I].TwrA + (FCable.Span[I].TwrB - FCable.Span[I].TwrA) * U;
          Sag := 4 * FCable.SagAt(I, SagHotT) * U * (1 - U);
          Px := X0 + ((Acc + U * FCable.Span[I].LenM) / Tot) * Wd;
          Py := Y0 + Ht - (Tp - Sag) / 40 * Ht;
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
        9, CBad, True, taLeft);
    end;

  R := RectOf(ARect.Left + 12, ARect.Bottom - 26, ARect.Width - 24, 20);
  PutText(ACanvas, R,
    Format('红线 = 最后一跨的净空；限值 %.2f m，关注 %.2f m；全线 %.0f m', [SagLimitM, SagWarnM, Tot]),
    9, CMuted, False, taLeft);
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
  ACanvas.Brush.Style := bsSolid;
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
  PutText(ACanvas, RectOf(X0, Y0 - 24, 120, 16), '不够', 8, CBad, False, taLeft);
  PutText(ACanvas, RectOf(Mid + Wd div 3, Y0 - 24, 160, 16), '余量充足', 8, CGood, False, taLeft);

  for I := 0 to SagSpans - 1 do
    begin
      Y := Y0 + I * (Ht div SagSpans);
      PutText(ACanvas, RectOf(ARect.Left + 14, Y - 2, 96, 18),
        Format('span %02d', [FCable.Span[I].Id]), 9, CInk, False, taLeft);
      Frac := FCable.Span[I].Margin / 12;   { +-12 m fills the half width }
      if Frac > 1 then
        Frac := 1;
      if Frac < -1 then
        Frac := -1;
      L := Round(Frac * (Wd div 3));
      { PutText leaves the brush clear; VCL would still fill the rectangle in
        that state and LCL would draw nothing, so the fill style is explicit }
      ACanvas.Brush.Style := bsSolid;
      ACanvas.Pen.Style := psSolid;
      ACanvas.Pen.Width := 1;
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
        Format('%.1f m', [FCable.Span[I].Margin]), 9, CInk, False, taRight);
    end;

  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Bottom - 26, ARect.Width - 24, 20),
    '条长 = 60 C 净空减限值（满格 12 m）；红色向左是欠的，黄条是只剩不到 1.5 m 的跨',
    9, CMuted, False, taLeft);
end;

procedure TCableForm.pbBarsPaint(Sender: TObject);
begin
  DrawMarginBars(pbBars.Canvas, pbBars.ClientRect);
end;

function TCableForm.ExportCsv: string;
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
    Result := FCsv;
  finally
    L.Free;
  end;
end;

procedure TCableForm.btnCsvClick(Sender: TObject);
begin
  ExportCsv;
  lblNote3.Caption := '已导出：' + ExtractFileName(FCsv);
  lblNote3.Font.Color := CGood;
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
  { the note column takes whatever the other six leave behind: a fixed 660 is
    wider than the body at 1600x1000, and the tail of every note fell off the
    right edge of the grid }
  sgSpan.ColWidths[6] := Max(160, sgSpan.ClientWidth - 670 - 6);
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
  sgSpan.Canvas.Brush.Style := bsSolid;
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
  InflateRect(Rect, -6, 0);
  PutText(sgSpan.Canvas, Rect, S, 10, TC, ACol = 5, taLeft);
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

{ ------------------------------------------------------------------ output }

function TCableForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TCableForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  F: string;
begin
  Result := 0;
  for I := 0 to SagPages - 1 do
    begin
      ShowPageEx(I);
      Application.ProcessMessages;
      Sleep(80);
      F := IncludeTrailingPathDelimiter(ADir) + DemoExeBase + Format('_page%d.png', [I + 1]);
      if SaveWindow(F) then
        Inc(Result);
    end;
end;

end.
