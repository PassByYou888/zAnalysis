unit _460_WeaveForm;

{

  460 - the window.  Layout in _460_WeaveForm.lfm; this unit paints the two cards.

  Ported from S:\Industry_Demo\_460_WeaveEnd\_460_WeaveForm.pas (VCL).  The
  cloth generator, the period reader and the 36 cloth bench all live in
  _460_WeaveBench, which stands on Z.Industry.WeaveGeom.  What is new here is
  only the outside: one cloth on the wall with the broken end marked where the
  reader put it and where it really is, the cross-section the reader looked at,
  and the 36 cell grid where every cloth has a known answer.

  The page is light on purpose: this is a mill floor, not a control room.

  Port notes, all of them mechanical:

    * Vcl.Imaging is not used: the window image goes out through
      IndustryDemo.Host.SaveBitmapAs, which writes a real jpeg at the same
      quality 88 the Delphi harness used.
    * The photo blit is TCanvas.CopyRect instead of a Win32 BitBlt, so the card
      paints the same on any widgetset.
    * The two right-aligned brand labels and the two buttons in the bottom strip
      carry akTop+akRight.  The source leaves them at a bare Left, which only
      sits in the corner at the design width of 1360; with the anchor the look at
      1360 is identical and the labels stay inside the window when it is made
      smaller.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, LCLType,
  Z.Core, Z.MemoryRaster,
  IndustryDemo.Files, IndustryDemo.Host,
  _460_WeaveBench;

type
  { one 32 bit pixel of a scan line, in the order the widgetset stores it }
  PRGB32 = ^TRGB32;
  TRGB32 = packed record
    B, G, R, A: Byte;
  end;

  TWeaveForm = class(TForm)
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
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
  private
    FBench: TWeaveBench;
    FBmp: TBitmap;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure WrapAt(const AC: TCanvas; X, Y, AMaxW, ASize: Integer;
      const S: string; const AColor: TColor; AMaxLines: Integer);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    function RasterToBitmap(const ARas: TMRaster): TBitmap;
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure DrawCloth(const AC: TCanvas; const AR: TRect);
    procedure DrawProfile(const AC: TCanvas; const AR: TRect);
    procedure LayoutKpi;
    procedure UpdateKpi;
  public
    { The raster lives in a Z.Core pool, so it is released while the window is
      still closing rather than from a destructor that runs after finalisation }
    procedure ReleaseHeavy;
    procedure Boot;
    procedure ForceRender;
    function SaveWindow(const AFile: string): Boolean;
    function SavePreview(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
    { port only: the control tree, so the acceptance run can prove the layout
      without a viewer }
    function UiTree: string;
  end;

var
  WeaveForm460: TWeaveForm;

implementation

{ The layout is streamed from _460_WeaveForm.lfm.  Without this directive the
  form comes up as an empty TForm: no control is created, OnCreate is never
  linked, and Boot faults on the first panel it touches. }
{$R *.lfm}

const
  { BGR, because TColor is blue-green-red }
  ColBg = $00F4F1EC;
  ColTop = $00EAE4DC;
  ColCard = $00FFFFFF;
  ColEdge = $00D5CEC2;
  ColInk = $00121820;
  ColDim = $00585060;
  ColFaint = $00686050;
  ColOk = $0050A050;
  ColBad = $004040E0;
  ColRefuse = $00B8B2A8;

  RouteCol: array [1 .. 5] of TColor =
    (ColBad, $002080C0, ColRefuse, ColOk, $00307050);

{ ------------------------------------------------------------------ small }

procedure TWeaveForm.TextAt(const AC: TCanvas; X, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  { TextOut fills its background with the current brush; after a photo that
    brush is whatever was left there, so clear it before every string }
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then
    AC.Font.Style := [fsBold]
  else
    AC.Font.Style := [];
  AC.Brush.Style := bsClear;
  AC.TextOut(X, Y, S);
  AC.Brush.Style := bsSolid;
end;

procedure TWeaveForm.RightAt(const AC: TCanvas; XRight, Y: Integer;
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
  AC.Brush.Style := bsClear;
  AC.TextOut(XRight - AC.TextWidth(S), Y, S);
  AC.Brush.Style := bsSolid;
end;

procedure TWeaveForm.WrapAt(const AC: TCanvas; X, Y, AMaxW, ASize: Integer;
  const S: string; const AColor: TColor; AMaxLines: Integer);
var
  I, Start_, BreakAt, LineH: Integer;
begin
  { Chinese has no spaces to break on, so the line grows one character at a
    time until it would overflow }
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Style := [];
  AC.Font.Color := AColor;
  LineH := AC.TextHeight('国') + 4;
  Start_ := 1;
  while (Start_ <= Length(S)) and (AMaxLines > 0) do
    begin
      BreakAt := Start_;
      I := Start_;
      while (I <= Length(S)) and
        (AC.TextWidth(Copy(S, Start_, I - Start_ + 1)) <= AMaxW) do
        begin
          BreakAt := I;
          Inc(I);
        end;
      AC.Brush.Style := bsClear;
      AC.TextOut(X, Y, Copy(S, Start_, BreakAt - Start_ + 1));
      AC.Brush.Style := bsSolid;
      Dec(AMaxLines);
      Y := Y + LineH;
      Start_ := BreakAt + 1;
      while (Start_ <= Length(S)) and (S[Start_] = ' ') do
        Inc(Start_);
    end;
end;

procedure TWeaveForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Style := bsSolid;
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 20, AR.Top + 14, ATitle, ColInk, 12, True);
  TextAt(AC, AR.Left + 20, AR.Top + 38, ASub, ColFaint, 9, False);
end;

function TWeaveForm.RasterToBitmap(const ARas: TMRaster): TBitmap;
var
  X, Y: Integer;
  Row: PRGB32;
  C: TRColor;
begin
  Result := TBitmap.Create;
  if ARas = nil then
    begin
      Result.SetSize(1, 1);
      Exit;
    end;
  Result.PixelFormat := pf32bit;
  Result.SetSize(ARas.Width, ARas.Height);
  for Y := 0 to ARas.Height - 1 do
    begin
      { ScanLine returns a pointer, not an array: walk it with Inc }
      Row := PRGB32(Result.ScanLine[Y]);
      for X := 0 to ARas.Width - 1 do
        begin
          C := ARas.Pixel[X, Y];
          Row^.B := C and $FF;
          Row^.G := (C shr 8) and $FF;
          Row^.R := (C shr 16) and $FF;
          Row^.A := 255;
          Inc(Row);
        end;
    end;
end;

{ ------------------------------------------------------------------ left }

procedure TWeaveForm.DrawCloth(const AC: TCanvas; const AR: TRect);
var
  M: TClothCase;
  SrcW, SrcH, SrcX, SrcY, DX, DY, PX, TX: Integer;
begin
  if (FBmp = nil) or (FBmp.Width < 2) then Exit;
  M := FBench.MainCase;

  { One to one, around the defect.  A whole 640 px cloth squeezed into the card
    turns into a grey haze and the missing end - five pixels wide - disappears;
    at 1:1 the yarns and the gap between them are both countable. }
  SrcW := Min(FBmp.Width, AR.Width - 8);
  SrcH := Min(FBmp.Height, AR.Height - 30);
  SrcX := Round(M.AtPx) - SrcW div 2;
  if SrcX < 0 then SrcX := 0;
  if SrcX > FBmp.Width - SrcW then SrcX := FBmp.Width - SrcW;
  SrcY := (FBmp.Height - SrcH) div 2;

  DX := AR.Left + (AR.Width - SrcW) div 2;
  DY := AR.Top;

  AC.Brush.Style := bsSolid;
  AC.Brush.Color := clBlack;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(DX - 2, DY - 2, DX + SrcW + 2, DY + SrcH + 2);
  { CopyRect instead of BitBlt: identical pixels, no Win32 handle to leak }
  AC.CopyRect(Rect(DX, DY, DX + SrcW, DY + SrcH), FBmp.Canvas,
    Rect(SrcX, SrcY, SrcX + SrcW, SrcY + SrcH));

  { where the reader says the end is missing, and where it really is }
  if M.Found then
    begin
      PX := DX + Round(M.AtPx) - SrcX;
      AC.Pen.Color := ColBad;
      AC.Pen.Width := 2;
      AC.MoveTo(PX, DY);
      AC.LineTo(PX, DY + SrcH);
    end;
  if M.TruthPx > 1 then
    begin
      TX := DX + Round(M.TruthPx) - SrcX;
      AC.Pen.Color := ColOk;
      AC.Pen.Width := 2;
      AC.Pen.Style := psDash;
      AC.MoveTo(TX, DY);
      AC.LineTo(TX, DY + SrcH);
      AC.Pen.Style := psSolid;
    end;
  AC.Pen.Width := 1;

  TextAt(AC, DX, DY + SrcH + 4, '1:1 放大，裁的是断经附近的 400 px', ColFaint, 8, False);
  RightAt(AC, DX + SrcW, DY + SrcH + 4, '红 = 读出位置｜绿虚线 = 真值', ColFaint, 8, False);
end;

procedure TWeaveForm.DrawProfile(const AC: TCanvas; const AR: TRect);
var
  P: specialize TArray<Double>;
  I, X0, Y0, II: Integer;
  MinV, MaxV, V: Double;
  R3: TRect;
begin
  P := FBench.MainProfile;
  AC.Brush.Style := bsSolid;
  AC.Brush.Color := $00FAF8F4;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 10, AR.Top + 6, '读的就是这条剖面：整幅取平均后，纱的节律', ColFaint, 8, False);
  if Length(P) < 8 then Exit;

  R3 := Rect(AR.Left + 10, AR.Top + 26, AR.Right - 10, AR.Bottom - 8);
  MinV := P[0];
  MaxV := P[0];
  for I := 0 to High(P) do
    begin
      if P[I] < MinV then MinV := P[I];
      if P[I] > MaxV then MaxV := P[I];
    end;
  if MaxV - MinV < 1E-6 then Exit;
  AC.Pen.Color := $00307050;
  AC.Pen.Width := 1;
  for I := 0 to High(P) do
    begin
      V := (P[I] - MinV) / (MaxV - MinV);
      X0 := R3.Left + Round(I * R3.Width / High(P));
      Y0 := R3.Bottom - Round(V * R3.Height);
      if I = 0 then
        AC.MoveTo(X0, Y0)
      else
        AC.LineTo(X0, Y0);
    end;
  { mark the column the reader reported }
  II := Round(FBench.MainCase.AtPx / ClothW * R3.Width);
  if (II > 0) and (II < R3.Width) then
    begin
      AC.Pen.Color := ColBad;
      AC.Pen.Width := 2;
      AC.MoveTo(R3.Left + II, R3.Top);
      AC.LineTo(R3.Left + II, R3.Bottom);
    end;
  AC.Pen.Width := 1;
end;

procedure TWeaveForm.DrawLeft(const AC: TCanvas);
var
  W, H, ClothH, ProfH, NoteY: Integer;
  Cloth: TRect;
  M: TClothCase;
  Compact: Boolean;
begin
  W := pbLeft.ClientWidth;
  H := pbLeft.ClientHeight;
  Compact := H < 560;
  PaintCard(AC, Rect(0, 0, W, H), '一块布：断经在哪儿',
    '绿虚线 = 真值｜红线 = 读出位置｜下面是整幅平均后的明暗剖面');

  RightAt(AC, W - 22, 16, Format('纱距 %.2f px ｜ 解释度 %.2f',
    [FBench.MainCase.PeriodPx, FBench.MainCase.Fit]), ColFaint, 8, False);

  ProfH := 96;
  if Compact then ProfH := 76;
  ClothH := H - 82 - ProfH - 40;
  if ClothH < 120 then ClothH := 120;
  Cloth := Rect(24, 82, W - 24, 82 + ClothH);
  DrawCloth(AC, Cloth);
  DrawProfile(AC, Rect(24, Cloth.Bottom + 10, W - 24, Cloth.Bottom + 10 + ProfH));

  M := FBench.MainCase;
  NoteY := Cloth.Bottom + 10 + ProfH + 6;
  if H - NoteY > 18 then
    TextAt(AC, 24, NoteY,
      Format('真值 %.0f px，读成 %.0f px；剖面里那一下缺口就是它。',
      [M.TruthPx, M.AtPx]), ColInk, 9, False);
end;

{ ------------------------------------------------------------------ right }

procedure TWeaveForm.DrawRight(const AC: TCanvas);
var
  W, H, I, PitchI, TiltI, Dirty, Col0, Row0, CW, CH, X0, Y0, Rows, RowH,
    StepY: Integer;
  C: TClothCase;
  R: TRoute;
  Grid, Cell: TRect;
  Fill: TColor;
  Compact: Boolean;
  Caption_, S: string;
  Best: Integer;
begin
  W := pbRight.ClientWidth;
  H := pbRight.ClientHeight;
  Compact := H < 560;
  PaintCard(AC, Rect(0, 0, W, H), '36 块布：一套算法、真值全知道',
    '每一行是一个倾角，每两列是一种经密：左干净、右断经');

  { 6 pitches x 2 truth = 12 columns, 3 tilts = 3 rows }
  Rows := 3;
  RowH := 92;
  if Compact then RowH := 74;
  Grid := Rect(52, 78, W - 20, 78 + Rows * RowH);
  CW := Grid.Width div 12;
  CH := Grid.Height div Rows;
  for TiltI := 0 to 2 do
    for PitchI := 0 to 5 do
      for Dirty := 0 to 1 do
        begin
          { the bench index was built as pitch fastest, then tilt, then broken }
          I := (TiltI * 6 + PitchI) + Dirty * 18;
          C := FBench.CaseOf(I);
          Col0 := PitchI * 2 + Dirty;
          Row0 := TiltI;
          Cell := Rect(Grid.Left + Col0 * CW + 2, Grid.Top + Row0 * CH + 2,
            Grid.Left + (Col0 + 1) * CW - 2, Grid.Top + (Row0 + 1) * CH - 3);
          case C.Kind of
            1: Fill := ColOk;
            2: Fill := ColBad;
          else
            Fill := ColRefuse;
          end;
          if C.Kind <> 3 then
            begin
              { a hit on a broken cloth and a clean cloth passed are both green;
                a refusal keeps the paper colour so it reads as "no answer" }
              AC.Brush.Color := Fill;
            end
          else
            AC.Brush.Color := $00EDE8E0;
          AC.Brush.Style := bsSolid;
          AC.Pen.Color := ColEdge;
          AC.Rectangle(Cell);

          if C.Kind = 3 then
            Caption_ := '拒绝'
          else if C.Kind = 1 then
            begin
              if C.HasMiss then Caption_ := '命中' else Caption_ := '干净';
            end
          else
            begin
              if C.HasMiss then Caption_ := '漏' else Caption_ := '误报';
            end;

          { At 1080 the card is 370 px wide and a cell only 26 px, so the old
            left-aligned text ran into its neighbour; below 40 px centre both
            lines instead, and drop the pitch into the row header. }
          if CW < 40 then
            begin
              AC.Font.Size := 7;
              S := Caption_;
              AC.Font.Color := IfThen(C.Kind = 3, ColFaint, clWhite);
              AC.Brush.Style := bsClear;
              AC.TextOut(Cell.Left + (Cell.Width - AC.TextWidth(S)) div 2,
                Cell.Top + (Cell.Height - AC.TextHeight(S)) div 2, S);
              AC.Brush.Style := bsSolid;
              AC.Font.Size := 8;
            end
          else
            begin
              if C.Kind = 3 then
                TextAt(AC, Cell.Left + 6, Cell.Top + 6, Format('%.1f', [C.Pitch]),
                  ColFaint, 8, False)
              else
                TextAt(AC, Cell.Left + 6, Cell.Top + 6, Format('%.1f', [C.Pitch]),
                  clWhite, 8, False);
              if C.Kind = 3 then
                TextAt(AC, Cell.Left + 6, Cell.Top + 22, Caption_, ColFaint, 8, False)
              else
                TextAt(AC, Cell.Left + 6, Cell.Top + 22, Caption_, clWhite, 8, True);
            end;
        end;

  { in the narrow layout the pitch is named once per column pair, above }
  if CW < 40 then
    for PitchI := 0 to 5 do
      begin
        S := Format('%.1f', [Pitches[PitchI]]);
        AC.Font.Color := ColInk;
        AC.Font.Size := 8;
        AC.Brush.Style := bsClear;
        AC.TextOut(Grid.Left + (PitchI * 2) * CW + CW - AC.TextWidth(S) div 2,
          Grid.Top - 16, S);
        AC.Brush.Style := bsSolid;
      end;

  { tilt labels on the left edge of every row }
  for TiltI := 0 to 2 do
    begin
      Y0 := Grid.Top + TiltI * CH + CH div 2 - 8;
      TextAt(AC, 6, Y0, Format('%.0f', [Tilts[TiltI]]), ColFaint, 8, False);
      TextAt(AC, 26, Y0, '度', ColFaint, 8, False);
    end;

  Y0 := Grid.Bottom + 12;
  RightAt(AC, W - 20, Y0, Format('命中 %d / 18 ｜ 误报 %d / 18 ｜ 拒绝 %d',
    [FBench.Hit, FBench.FalseAlarm, FBench.Refused]), ColInk, 10, True);

  AC.Pen.Color := ColEdge;
  AC.MoveTo(20, Y0 + 22);
  AC.LineTo(W - 20, Y0 + 22);

  StepY := 24;
  if Compact then StepY := 20;
  Best := FBench.BestRoute;
  Y0 := Y0 + 30;
  for I := 1 to 5 do
    begin
      R := FBench.RouteOf(I);
      if I = Best then
        TextAt(AC, 20, Y0, Format('%s %s', [R.Key, R.Name]), ColOk, 10, True)
      else
        TextAt(AC, 20, Y0, Format('%s %s', [R.Key, R.Name]),
          RouteCol[I], 10, False);
      S := Format('命中 %d ｜ 误报 %d', [R.Hit, R.FalseAlarm]);
      RightAt(AC, W - 20, Y0, S, ColDim, 9, False);
      Inc(Y0, StepY);
    end;

  if H - Y0 > 34 then
    WrapAt(AC, 20, Y0 + 4, W - 40, 9,
      '面积这一把尺子在干净布上读出 26.3%、在断经布上 26.0%——同一个数，' +
      '所以它要么全响、要么全哑。', ColDim, (H - Y0 - 8) div 20);
end;

{ ------------------------------------------------------------------ form }

procedure TWeaveForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('460 weave end');
  Boot;
end;

procedure TWeaveForm.LayoutKpi;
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

procedure TWeaveForm.Boot;
begin
  if FBench <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := ColTop;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := ColTop;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  { the two right-aligned labels and the two bottom buttons follow the right
    edge; at the design width their offsets are the ones the dfm carries }
  AnchorTopRight(lblBrand);
  AnchorTopRight(lblBrand2);
  AnchorTopRight(btnExport);
  AnchorTopRight(btnAbout);

  { VCL hands the focus to the first control in tab order when a window
    activates, which is why the Export button carries a focus ring in the
    reference capture even though the dfm names no ActiveControl.  LCL leaves
    the focus on the form, so name the control here and the look matches. }
  if CanFocus then
    ActiveControl := btnExport;

  FBench := TWeaveBench.Create;
  try
    FBench.Prepare;
    FBmp := RasterToBitmap(FBench.Image_);
  except
    on E: Exception do
      begin
        { a broken bench must leave a note, not a blank page }
        EvidenceNote('bench failed: ' + E.ClassName + ': ' + E.Message);
        FreeAndNil(FBench);
        Exit;
      end;
  end;

  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;
procedure TWeaveForm.ReleaseHeavy;
begin
  FReady := False;
  FreeAndNil(FBmp);
  FreeAndNil(FBench);
end;

procedure TWeaveForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  ReleaseHeavy;
end;

procedure TWeaveForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
end;

procedure TWeaveForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TWeaveForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TWeaveForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TWeaveForm.UpdateKpi;
var
  M: TClothCase;
begin
  if FBench = nil then Exit;
  M := FBench.MainCase;
  k1.Caption := '面积读到的数（干净 / 断经）';
  k1v.Caption := Format('%.1f%% / %.1f%%', [FBench.CleanShare, FBench.DirtyShare]);
  k2.Caption := '周期法：命中 / 误报';
  k2v.Caption := Format('%d / %d', [FBench.Hit, FBench.FalseAlarm]);
  k3.Caption := '经密太低、主动拒绝的布';
  k3v.Caption := Format('%d 块', [FBench.Refused]);
  k4.Caption := '这块布：读出位置 / 真值';
  k4v.Caption := Format('%.0f / %.0f px', [M.AtPx, M.TruthPx]);
  lblSub.Caption := Format('640 x 480 布面｜纱距 %.2f px｜倾角 %.1f°｜解释度 %.2f',
    [M.PeriodPx, M.AngleDeg, M.Fit]);
end;

procedure TWeaveForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TWeaveForm.FaultCount: Integer;
begin
  if FBench = nil then
    Result := 1
  else
    Result := FBench.FailCount;
end;

function TWeaveForm.ReportText: string;
begin
  if FBench = nil then
    Result := 'FAIL  prepare  the bench did not start'
  else
    Result := FBench.SelfTest;
end;

function TWeaveForm.SaveWindow(const AFile: string): Boolean;
begin
  { the same capture path every port uses: the widgetset paints the form on
    request, so no desktop has to be on top of anything }
  Result := CaptureForm(Self, AFile);
end;

function TWeaveForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

function TWeaveForm.UiTree: string;
var
  I: Integer;
  C: TControl;
  L: TStringList;
begin
  { One line per control, name and geometry: the same shape the four-point
    family dumps, so one reader serves both. }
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

procedure TWeaveForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  F1: string;
begin
  F1 := DemoOutFile('weave_cases', '.csv');
  L := TStringList.Create;
  try
    L.Text := FBench.RouteCsv + sLineBreak + FBench.CaseCsv;
    L.SaveToFile(F1);
    EvidenceNote('export ' + ExtractFileName(F1));
    ShowMessage('已导出：' + F1);
  finally
    L.Free;
  end;
end;

procedure TWeaveForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '一根断经只有 4-6 px 宽，占整幅 0.4%；而干净布上 26% 的像素都离本行中值很远。' +
    sLineBreak +
    '面积阈值设 20% 则天天误报，设 32% 则断经永不触发 —— 不是阈值没调好，是问题问错了。' +
    sLineBreak + sLineBreak +
    '编织自己有周期：整幅取平均之后，纱的明暗节律一夜都不变；少一根纱，节律里就塌下去一块。' +
    sLineBreak +
    '周期法在 36 块已知布上：断经命中 10 / 18、干净误报 0 / 18，报出的位置 9 / 10 落在真值 ±2.5 个纱距内。' +
    sLineBreak +
    '另外 11 块布经密只有 3.6-4.4 px，1 px 采样对周期欠采样，几何解释度不足，算法主动拒绝 —— ' +
    '这是能力边界，不是 bug：换更高分辨率的相机，或按 2 倍降采样后重读。');
  EvidenceNote('about shown');
end;

end.
