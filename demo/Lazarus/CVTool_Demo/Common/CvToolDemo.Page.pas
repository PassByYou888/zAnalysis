unit CvToolDemo.Page;

{
  Card model and page composition for the CVTOOL demo suite.

  Ported from S:\CVTool_Demo\Common\CvToolDemo.Page.pas (Delphi) to
  Lazarus/FPC.  What changed and why:
    * System.* RTL prefixes -> plain FPC unit names.  TObjectList<T> comes from
      FPC's Generics.Collections, which has the same owning-list contract;
    * the {$DEFINE FPC_DELPHI_MODE} prologue became {$MODE DELPHI}{$H+}, the
      only effect that define had;
    * nothing else.  The layout constants, the wrap algorithm, the chip hit
      testing and the acceptance report are byte-for-byte the Delphi behaviour,
      because the screenshots of the port must be comparable with the originals.

  A page is pure data: it runs algorithms in Build and registers the results as
  cards, tags, metrics and notes.  It never draws and never touches a window,
  which is why a page can be rebuilt at any time (that is what the parameter
  chips do) and why the same page can be rendered headless for acceptance.

  One card owns one raster.  The page frees them all on reset, so a rebuild
  cannot leak the previous run's images.

  Parameter chips: AddCardParam attaches a name/value pair to a card.  The chip
  is both a label and a control - clicking it steps the value and asks the page
  to rebuild - so a demo has real interactive knobs without inventing a widget
  per algorithm.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types, Generics.Collections, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Canvas;

type
  { A clickable parameter chip.  The rect is in board coordinates and is filled
    during composition, so hit testing needs no second layout pass. }
  TCVParamChip = class
  public
    Name: string;
    Value: string;
    Rect: TRect;
  end;

  TCVCard = class
  private
    FParams: TObjectList<TCVParamChip>;
    function GetParam(const Index: Integer): TCVParamChip;
    function GetParamCount: Integer;
  public
    Title: string;
    Desc: string;
    Badge: string;
    Accent: TRColor;
    Raster: TMRaster;
    Nearest: Boolean;
    { Where the raster landed on the board during the last layout.  A paintable
      card needs it to turn a board click into an image coordinate. }
    ImageRect: TRect;
    { True when the page wants pointer input on this card, in which case the
      surface routes the drag to TCVPage.PaintCard instead of the chip stepper. }
    Paintable: Boolean;
    constructor Create;
    destructor Destroy; override;
    procedure AddParam(const AName, AValue: string);
    function ParamByName(const AName: string): TCVParamChip;
    property Params[const Index: Integer]: TCVParamChip read GetParam;
    property ParamCount: Integer read GetParamCount;
  end;

  TCVPage = class
  private
    FId: string;
    FTitle: string;
    FSubtitle: string;
    FCards: TObjectList<TCVCard>;
    FTags: TStringList;
    FMetrics: TStringList;
    FNotes: TStringList;
    { Page wide knobs, shown as the parameter strip under the tags.  A page wide
      knob differs from a card knob only in where it is displayed. }
    FParams: TStringList;
    FParamChips: TObjectList<TCVParamChip>;
    FBuildMS: Double;
    FBuildCount: Integer;
    FSelfCheckMsg: string;
    FBrush: Integer;
    procedure ClearCards;
    function GetCard(const Index: Integer): TCVCard;
    function GetCardCount: Integer;
    function WrapText(const Canvas: TCVCanvas; const Text: string;
      const Size, MaxWidth, MaxLines: Integer): TStringList;
    function Layout(const Canvas: TCVCanvas; const BoardWidth: Integer;
      const Draw: Boolean; const OriginY: Integer): Integer;
  protected
    { Runs the algorithms and registers the results.  Called on every rebuild. }
    procedure Build; virtual;
    { Called after the user stepped a chip; the value already sits in the card
      store, so read it back with CardParamByName and write your field. }
    procedure CardParamChanged(const Index: Integer; const Name: string); virtual;
    { Pointer input on a paintable card, in image coordinates after the page has
      scaled them: Phase is 'down', 'move' or 'up'.  The page repaints the card
      raster in place and returns True when it changed, which asks the surface
      for a repaint without a rebuild. }
    function PaintCard(const Index, CX, CY: Integer;
      const Phase: string): Boolean; virtual;
  public
    constructor Create(const AId, ATitle, ASubtitle: string);
    destructor Destroy; override;

    procedure AddCard(const ATitle, ADesc, ABadge: string; const ARaster: TMRaster;
      const AAccent: TRColor; const ANearest: Boolean = False);
    procedure AddCardParam(const Index: Integer; const AName, AValue: string);
    { Page wide parameter: AddParam registers or replaces the value, ParamValue
      reads it, SetParam overwrites it.  A rebuild always re-registers with
      AddParam, so the strip shows what the last build actually used. }
    procedure AddParam(const AName, AValue: string);
    procedure SetParam(const AName, AValue: string);
    function ParamValue(const AName: string): string;
    procedure AddTag(const ATag: string);
    procedure AddMetric(const AName, AValue: string);
    procedure AddNote(const AText: string);
    function CardParamByName(const Index: Integer; const AName: string): string;
    { Page level self check.  A page that finds an algorithm result contradicting
      its own ground truth calls Fail and then Exit: the message is traced, shown
      as a note on the board and counted as a failure by Report, so the problem
      cannot be mistaken for a cosmetic oddity.  The name is spelled Fail on
      purpose - it reads at the call site - and the method shadows nothing in
      FPC, which has no System.Fail. }
    procedure Fail(const AMsg: string);

    { Drops every card (and its rasters) so Build can run again. }
    procedure Reset;
    { Full rebuild, timed for the status line. }
    procedure Rebuild;

    { Composes the whole board into Canvas, which must be BoardHeight tall. }
    procedure Render(const Canvas: TCVCanvas; const BoardWidth: Integer);
    { Height the board needs at this width.  Same walk as Render, no painting. }
    function BoardHeight(const BoardWidth: Integer): Integer;

    { Maps a board coordinate to a chip and steps its value.  Returns True when
      a chip was hit, in which case the caller must rebuild and re-render. }
    function StepParamAt(const X, Y: Integer; out ACard: Integer;
      out AName: string): Boolean;
    { Steps a named chip of a card by roughly 15 percent, honouring the page's
      own clamps through CardParamChanged. }
    function StepParam(const Index: Integer; const AName: string): Boolean;

    { Enumerates every chip the last layout produced, page strip first, then the
      chips under each card.  The surface uses it to drive clicks from a test
      script without hard coded coordinates, so the same automation works for
      every page in this family.  Returns False once AIndex runs past the end. }
    function ChipInfo(const AIndex: Integer; out ACard: Integer;
      out AName: string; out ARect: TRect): Boolean;

    { Adds a raster card that also takes pointer input.  The page keeps no
      pointer to the bitmap: CardRaster hands it back on demand, because a
      rebuild replaces every raster. }
    procedure SetCardPaintable(const Index: Integer; const Value: Boolean);
    function CardRaster(const Index: Integer): TMRaster;
    { Routes a board coordinate to the paintable card that contains it. }
    function PaintCardAt(const X, Y: Integer; const Phase: string): Boolean;

    { Brush radius in image pixels, shared by any page that paints a mask. }
    property Brush: Integer read FBrush write FBrush;

    { Acceptance report.  TOTAL_FAIL=0 means the page is complete. }
    function Report: string;
    function StatusLine: string;
    function Fingerprint: string;

    property Id: string read FId;
    property Title: string read FTitle;
    property Subtitle: string read FSubtitle;
    property CardCount: Integer read GetCardCount;
    property Cards[const Index: Integer]: TCVCard read GetCard;
    property BuildMS: Double read FBuildMS;
  end;

implementation

const
  CMargin = 26;
  CGap = 16;
  CCardPad = 14;
  { Square image plate on the left, text column on the right.  Most CVTOOL
    outputs are square or near square, so a full width image band would waste
    half of every card. }
  CImageBox = 288;
  CTextGap = 16;
  CDescLines = 6;
  CDescSize = 11;
  CDescGap = 15;

{ TCVCard }

constructor TCVCard.Create;
begin
  inherited Create;
  FParams := TObjectList<TCVParamChip>.Create(True);
  Raster := nil;
  Accent := CvAccent;
  Nearest := False;
end;

destructor TCVCard.Destroy;
begin
  FParams.Free;
  if Raster <> nil then
      DisposeObject(Raster);
  inherited;
end;

procedure TCVCard.AddParam(const AName, AValue: string);
var
  P: TCVParamChip;
begin
  P := ParamByName(AName);
  if P = nil then
    begin
      P := TCVParamChip.Create;
      P.Name := AName;
      FParams.Add(P);
    end;
  P.Value := AValue;
end;

function TCVCard.ParamByName(const AName: string): TCVParamChip;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to FParams.Count - 1 do
    if SameText(FParams[I].Name, AName) then
        Exit(FParams[I]);
end;

function TCVCard.GetParam(const Index: Integer): TCVParamChip;
begin
  Result := FParams[Index];
end;

function TCVCard.GetParamCount: Integer;
begin
  Result := FParams.Count;
end;

{ TCVPage }

constructor TCVPage.Create(const AId, ATitle, ASubtitle: string);
begin
  inherited Create;
  FId := AId;
  FTitle := ATitle;
  FSubtitle := ASubtitle;
  FCards := TObjectList<TCVCard>.Create(True);
  FTags := TStringList.Create;
  FMetrics := TStringList.Create;
  FNotes := TStringList.Create;
  FParams := TStringList.Create;
  FParamChips := TObjectList<TCVParamChip>.Create(True);
  FBuildMS := 0;
  FBuildCount := 0;
  { A brush that is too thin is invisible at card scale; six image pixels reads
    as a stroke on a 200 px crop without swallowing it. }
  FBrush := 6;
end;

destructor TCVPage.Destroy;
begin
  FParamChips.Free;
  FParams.Free;
  FNotes.Free;
  FMetrics.Free;
  FTags.Free;
  FCards.Free;
  inherited;
end;

procedure TCVPage.Build;
begin
  { A page with nothing to show still opens; subclasses override this. }
end;

procedure TCVPage.CardParamChanged(const Index: Integer; const Name: string);
begin
  { Default: ignore.  Pages that expose knobs override it. }
end;

procedure TCVPage.ClearCards;
begin
  FCards.Clear;
  FTags.Clear;
  FMetrics.Clear;
  FNotes.Clear;
  { A rebuild is allowed to fix a failed self check, so the flag cannot survive
    Reset. }
  FSelfCheckMsg := '';
end;

procedure TCVPage.AddParam(const AName, AValue: string);
begin
  if Trim(AName) = '' then
      Exit;
  if FParams.IndexOfName(AName) < 0 then
      FParams.Add(AName + '=' + AValue)
  else
      FParams.Values[AName] := AValue;
end;

procedure TCVPage.SetParam(const AName, AValue: string);
begin
  AddParam(AName, AValue);
end;

function TCVPage.ParamValue(const AName: string): string;
begin
  Result := FParams.Values[AName];
end;

procedure TCVPage.Reset;
begin
  ClearCards;
end;

procedure TCVPage.Rebuild;
var
  T0: TDateTime;
begin
  Reset;
  T0 := Now;
  try
    Build;
  finally
    FBuildMS := (Now - T0) * 24 * 60 * 60 * 1000;
    Inc(FBuildCount);
  end;
end;

procedure TCVPage.AddCard(const ATitle, ADesc, ABadge: string;
  const ARaster: TMRaster; const AAccent: TRColor; const ANearest: Boolean);
var
  C: TCVCard;
begin
  C := TCVCard.Create;
  C.Title := ATitle;
  C.Desc := ADesc;
  C.Badge := ABadge;
  C.Raster := ARaster;
  C.Accent := AAccent;
  C.Nearest := ANearest;
  FCards.Add(C);
end;

procedure TCVPage.AddCardParam(const Index: Integer; const AName, AValue: string);
begin
  if (Index < 0) or (Index >= FCards.Count) then
      Exit;
  FCards[Index].AddParam(AName, AValue);
end;

procedure TCVPage.AddTag(const ATag: string);
begin
  if Trim(ATag) <> '' then
      FTags.Add(ATag);
end;

procedure TCVPage.AddMetric(const AName, AValue: string);
begin
  FMetrics.Add(AName + '=' + AValue);
end;

procedure TCVPage.AddNote(const AText: string);
begin
  FNotes.Add(AText);
end;

{ Records a contradiction between the page's ground truth and the algorithm.
  Kept as data, not an exception: the board still renders, so the reader sees
  the evidence and the report shows the page as failed. }
procedure TCVPage.Fail(const AMsg: string);
begin
  if FSelfCheckMsg = '' then
      FSelfCheckMsg := AMsg
  else
      FSelfCheckMsg := FSelfCheckMsg + ' | ' + AMsg;
  CvTrace('selfcheck', AMsg);
  AddNote('SELF CHECK FAILED: ' + AMsg);
end;

function TCVPage.CardParamByName(const Index: Integer; const AName: string): string;
var
  P: TCVParamChip;
begin
  Result := '';
  { Negative index addresses the page wide strip, which lets a page handle its
    own knobs and card knobs in one CardParamChanged method. }
  if Index < 0 then
      Exit(ParamValue(AName));
  if (Index >= FCards.Count) then
      Exit;
  P := FCards[Index].ParamByName(AName);
  if P <> nil then
      Result := P.Value;
end;

function TCVPage.GetCard(const Index: Integer): TCVCard;
begin
  Result := FCards[Index];
end;

function TCVPage.GetCardCount: Integer;
begin
  Result := FCards.Count;
end;

{ Wraps by measured pixel width.  A Latin glyph is narrower than a CJK one, so
  cutting on a character count would either clip long words or waste half the
  panel.  The last line is ellipsised when the text does not fit. }
function TCVPage.WrapText(const Canvas: TCVCanvas; const Text: string;
  const Size, MaxWidth, MaxLines: Integer): TStringList;
var
  S, Line, Candidate: string;
  I, Cut, BestBreak: Integer;
  W: Double;
begin
  Result := TStringList.Create;
  S := Trim(Text);
  while (S <> '') and ((MaxLines <= 0) or (Result.Count < MaxLines)) do
    begin
      Cut := 0;
      BestBreak := 0;
      for I := 1 to Length(S) do
        begin
          Candidate := Copy(S, 1, I);
          W := Canvas.TextSize(Candidate, Size)[0];
          if W > MaxWidth then
              Break;
          Cut := I;
          if CharInSet(S[I], [' ', ',', ';', '|', '/', '+', '-']) then
              BestBreak := I;
        end;
      if Cut = 0 then
          Cut := 1
      else if (Cut < Length(S)) and (BestBreak > 0) and (Cut - BestBreak < 10) then
          Cut := BestBreak;
      Line := Trim(Copy(S, 1, Cut));
      S := Trim(Copy(S, Cut + 1, Length(S)));
      { A single overlong token must still be cut, otherwise the loop would
        never advance. }
      if (Line = '') and (S <> '') then
        begin
          Line := Copy(S, 1, 1);
          S := Copy(S, 2, Length(S));
        end;
      Result.Add(Line);
    end;
  if (S <> '') and (Result.Count > 0) then
    begin
      Line := Result[Result.Count - 1];
      while (Length(Line) > 3) and (Canvas.TextSize(Line + '...', Size)[0] > MaxWidth) do
          Delete(Line, Length(Line), 1);
      Result[Result.Count - 1] := Line + '...';
    end;
end;

function DrawChip(const Canvas: TCVCanvas; const X, Y: Integer;
  const Text: string; const Accent: TRColor; const Filled: Boolean): Integer;
var
  W: Integer;
begin
  W := Ceil(Canvas.TextSize(Text, 10)[0]) + 18;
  if Filled then
      Canvas.FillRect(X, Y, X + W, Y + 20, Accent)
  else
    begin
      { A chip is a control, so it must look like one: raised plate, one pixel
        border, and a short accent bar on the leading edge. }
      Canvas.FillRect(X, Y, X + W, Y + 20, CvPanelRaised);
      Canvas.FillRect(X, Y, X + W, Y + 1, CvBorder);
      Canvas.FillRect(X, Y + 19, X + W, Y + 20, CvBorder);
      Canvas.FillRect(X, Y, X + 1, Y + 20, CvBorder);
      Canvas.FillRect(X + W - 1, Y, X + W, Y + 20, CvBorder);
      Canvas.FillRect(X + 1, Y + 1, X + 4, Y + 19, Accent);
    end;
  if Filled then
      Canvas.DrawText(Text, X + 8, Y + 5, 10, CvBgDeep)
  else
      Canvas.DrawText(Text, X + 9, Y + 5, 10, CvInk);
  Result := W;
end;

{ The single layout routine.  Draw=False measures, Draw=True paints and also
  records chip rectangles for hit testing.  Keeping one routine is what makes
  the scroll extent and the picture agree to the pixel. }
function TCVPage.Layout(const Canvas: TCVCanvas; const BoardWidth: Integer;
  const Draw: Boolean; const OriginY: Integer): Integer;
var
  Y, I, J, Col, Row, CardW, CardH, Cols, Rows, X0, ChipX, ChipY,
    ChipRowY: Integer;
  Lines: TStringList;
  TextY, TextX, TextW: Double;
  R: TRectV2;
  Scale, DW, DH: Double;
  MetricCols, MetricW, MetricRows: Integer;
  Card: TCVCard;
  P: TCVParamChip;
begin
  Y := OriginY;

  { ---- header ---- }
  if Draw then
    begin
      Canvas.DrawText(FId, CMargin, Y, 11, CvDim);
      Canvas.DrawTextFit(FTitle, CMargin, Y + 18, 26, BoardWidth - CMargin, CvInk);
    end;
  Y := Y + 18 + 34;
  if FSubtitle <> '' then
    begin
      Lines := WrapText(Canvas, FSubtitle, 13, BoardWidth - CMargin * 2, 2);
      try
        if Draw then
          for I := 0 to Lines.Count - 1 do
              Canvas.DrawText(Lines[I], CMargin, Y + I * 18, 13, CvMuted);
        Y := Y + Lines.Count * 18;
      finally
        Lines.Free;
      end;
    end;

  { ---- tags ---- }
  if FTags.Count > 0 then
    begin
      Y := Y + 10;
      X0 := CMargin;
      for I := 0 to FTags.Count - 1 do
        begin
          if Draw then
              X0 := X0 + DrawChip(Canvas, X0, Y, FTags[I], CvAccentCyan, False) + 8
          else
              X0 := X0 + Ceil(Canvas.TextSize(FTags[I], 10)[0]) + 24;
        end;
      Y := Y + 20 + 10;
    end;

  { ---- page parameter strip ---- }
  if FParams.Count > 0 then
    begin
      Y := Y + 10;
      X0 := CMargin + Ceil(Canvas.TextSize('PARAMETERS', 10)[0]) + 12;
      if Draw then
        begin
          FParamChips.Clear;
          Canvas.DrawText('PARAMETERS', CMargin, Y + 5, 10, CvDim);
        end;
      for I := 0 to FParams.Count - 1 do
        begin
          if Draw then
            begin
              P := TCVParamChip.Create;
              P.Name := FParams.Names[I];
              P.Value := FParams.ValueFromIndex[I];
              P.Rect := Rect(X0, Y, 0, 0);
              P.Rect.Right := X0 + DrawChip(Canvas, X0, Y,
                P.Name + ' ' + P.Value, CvAccent, False);
              P.Rect.Bottom := Y + 20;
              FParamChips.Add(P);
              X0 := P.Rect.Right + 8;
            end
          else
              X0 := X0 + Ceil(Canvas.TextSize(FParams.Names[I] + ' ' +
                FParams.ValueFromIndex[I], 10)[0]) + 28;
        end;
      Y := Y + 20 + 10;
    end;

  { ---- cards ---- }
  Y := Y + 12;
  Cols := 2;
  if BoardWidth < 900 then
      Cols := 1;
  CardW := (BoardWidth - CMargin * 2 - CGap * (Cols - 1)) div Cols;
  Rows := (FCards.Count + Cols - 1) div Cols;
  { One row of cards is one image plate tall plus the card padding. }
  CardH := CCardPad * 2 + CImageBox;

  for I := 0 to FCards.Count - 1 do
    begin
      Card := FCards[I];
      Col := I mod Cols;
      Row := I div Cols;
      X0 := CMargin + Col * (CardW + CGap);
      ChipY := Y + Row * (CardH + CGap);

      if Draw then
        begin
          Canvas.FillRect(X0, ChipY, X0 + CardW, ChipY + CardH, CvPanel);
          Canvas.FillRect(X0, ChipY, X0 + CardW, ChipY + 3, Card.Accent);
          { A one pixel border keeps two adjacent dark cards separable. }
          Canvas.FillRect(X0, ChipY, X0 + CardW, ChipY + 1, CvBorder);
          Canvas.FillRect(X0, ChipY + CardH - 1, X0 + CardW, ChipY + CardH, CvBorder);
          Canvas.FillRect(X0, ChipY, X0 + 1, ChipY + CardH, CvBorder);
          Canvas.FillRect(X0 + CardW - 1, ChipY, X0 + CardW, ChipY + CardH, CvBorder);
        end;

      { image plate: fitted inside the square box and matted exactly where it
        lands, so a wide plate shows two neutral bands instead of a black hole }
      if (Card.Raster <> nil) and (Card.Raster.Width > 0) and
        (Card.Raster.Height > 0) then
        begin
          DW := CImageBox;
          DH := CImageBox;
          Scale := Min(DW / Card.Raster.Width, DH / Card.Raster.Height);
          DW := Card.Raster.Width * Scale;
          DH := Card.Raster.Height * Scale;
          R := RectV2(X0 + CCardPad + (CImageBox - DW) / 2,
            ChipY + CCardPad + (CImageBox - DH) / 2,
            X0 + CCardPad + (CImageBox - DW) / 2 + DW,
            ChipY + CCardPad + (CImageBox - DH) / 2 + DH);
          { Recorded on every pass, drawn or not, so a hit test issued right
            after BoardHeight still has valid geometry. }
          Card.ImageRect := Rect(Round(R[0, 0]), Round(R[0, 1]),
            Round(R[1, 0]), Round(R[1, 1]));
          if Draw then
            begin
              Canvas.FillRect(R[0, 0] - 1, R[0, 1] - 1, R[1, 0] + 1, R[1, 1] + 1,
                CvBorder);
              Canvas.FillRect(R[0, 0], R[0, 1], R[1, 0], R[1, 1], CvBgDeep);
              Canvas.DrawRaster(Card.Raster, Card.Raster.BoundsRectV2, R,
                not Card.Nearest, 1.0);
            end;
        end
      else if Draw then
          Canvas.FillRect(X0 + CCardPad, ChipY + CCardPad,
            X0 + CCardPad + CImageBox, ChipY + CCardPad + CImageBox, CvBgDeep);

      { text column }
      TextX := X0 + CCardPad + CImageBox + CTextGap;
      TextW := CardW - CCardPad * 2 - CImageBox - CTextGap;
      TextY := ChipY + CCardPad + 2;

      if Draw then
        begin
          Canvas.DrawTextFit(Card.Title, TextX, TextY, 16, TextX + TextW, CvInk);
          if Card.Badge <> '' then
              Canvas.DrawTextFit(Card.Badge, TextX, TextY + 22, 11,
                TextX + TextW, Card.Accent);
        end;
      TextY := TextY + 44;

      { description, capped so the chip row always has room }
      Lines := WrapText(Canvas, Card.Desc, CDescSize, Round(TextW), CDescLines);
      try
        if Draw then
          for J := 0 to Lines.Count - 1 do
              Canvas.DrawText(Lines[J], TextX, TextY + J * CDescGap,
                CDescSize, CvMuted);
      finally
        Lines.Free;
      end;

      { parameter chips: label = knob, click steps it.  The row is pinned to the
        bottom of the plate so a two chip card and a three chip card align. }
      ChipX := Round(TextX);
      ChipRowY := ChipY + CardH - CCardPad - 22;
      for J := 0 to Card.ParamCount - 1 do
        begin
          P := Card.Params[J];
          if Draw then
            begin
              P.Rect := Rect(ChipX, ChipRowY, 0, 0);
              P.Rect.Right := ChipX + DrawChip(Canvas, ChipX, ChipRowY,
                P.Name + ' ' + P.Value, Card.Accent, False);
              P.Rect.Bottom := ChipRowY + 20;
              if P.Rect.Right > X0 + CardW - CCardPad then
                  P.Rect.Right := X0 + CardW - CCardPad;
              ChipX := P.Rect.Right + 6;
            end
          else
              ChipX := ChipX + Ceil(Canvas.TextSize(P.Name + ' ' + P.Value, 10)[0])
                + 22;
        end;
    end;

  if FCards.Count > 0 then
      Y := Y + Rows * (CardH + CGap) - CGap;

  { ---- metrics ---- }
  if FMetrics.Count > 0 then
    begin
      Y := Y + 18;
      if Draw then
          Canvas.DrawText('METRICS', CMargin, Y, 12, CvDim);
      Y := Y + 20;
      MetricCols := 3;
      if BoardWidth < 900 then
          MetricCols := 2;
      MetricW := (BoardWidth - CMargin * 2 - CGap * (MetricCols - 1)) div MetricCols;
      MetricRows := (FMetrics.Count + MetricCols - 1) div MetricCols;
      if Draw then
        begin
          Canvas.FillRect(CMargin, Y, BoardWidth - CMargin,
            Y + MetricRows * 24 + 8, CvPanel);
          for I := 0 to FMetrics.Count - 1 do
            begin
              Col := I mod MetricCols;
              Row := I div MetricCols;
              X0 := CMargin + Col * (MetricW + CGap);
              Canvas.DrawText(FMetrics.Names[I], X0 + 10, Y + 6 + Row * 24, 10, CvMuted);
              { A metric value can be a long text, and a text drawn past the
                column edge runs into the next label.  The value column is
                bounded by the panel edge of this cell, so it shrinks then
                truncates instead of bleeding. }
              Canvas.DrawTextFit(FMetrics.ValueFromIndex[I],
                X0 + 10 + MetricW div 2, Y + 6 + Row * 24, 10, X0 + MetricW, CvInk);
            end;
        end;
      Y := Y + MetricRows * 24 + 8;
    end;

  { ---- notes ---- }
  if FNotes.Count > 0 then
    begin
      Y := Y + 14;
      if Draw then
          Canvas.DrawText('NOTES', CMargin, Y, 12, CvDim);
      Y := Y + 18;
      for I := 0 to FNotes.Count - 1 do
        begin
          Lines := WrapText(Canvas, FNotes[I], 11, BoardWidth - CMargin * 2 - 14, 3);
          try
            if Draw then
              begin
                Canvas.FillRect(CMargin, Y + 4, CMargin + 4, Y + 8, CvAccent);
                for J := 0 to Lines.Count - 1 do
                    Canvas.DrawText(Lines[J], CMargin + 12, Y + J * 15, 11, CvMuted);
              end;
            Y := Y + Lines.Count * 15 + 4;
          finally
            Lines.Free;
          end;
        end;
    end;

  { ---- footer ---- }
  Y := Y + 22;
  if Draw then
    begin
      Canvas.FillRect(CMargin, Y, BoardWidth - CMargin, Y + 1, CvBorder);
      Canvas.DrawText('CVTOOL demo suite  |  ' + FId + '  |  ' +
        IntToStr(FCards.Count) + ' cards  |  ' + IntToStr(FMetrics.Count) +
        ' metrics  |  ' + CvFmtMS(FBuildMS) + ' build  |  ' +
        'click a parameter chip to step it, F5 rebuilds, Esc closes',
        CMargin, Y + 8, 10, CvDim);
    end;
  Y := Y + 30;

  Result := Y;
end;

function TCVPage.BoardHeight(const BoardWidth: Integer): Integer;
var
  Canvas: TCVCanvas;
begin
  { Measuring needs a canvas only for text metrics.  A 1x1 raster is enough;
    nothing is painted. }
  Canvas := NewCvCanvas;
  try
    Canvas.NativeText := True;
    Canvas.SetSize(1, 1, CvBg);
    Result := Layout(Canvas, BoardWidth, False, 0);
  finally
    Canvas.Free;
  end;
end;

procedure TCVPage.Render(const Canvas: TCVCanvas; const BoardWidth: Integer);
begin
  Canvas.SetSize(BoardWidth, Max(1, BoardHeight(BoardWidth)), CvBg);
  { Layout paints and fills each chip rectangle as it goes, so hit testing after
    a render uses exactly the geometry that was drawn. }
  Layout(Canvas, BoardWidth, True, 0);
  Canvas.Flush;
end;

function TCVPage.StepParamAt(const X, Y: Integer; out ACard: Integer;
  out AName: string): Boolean;
var
  I, J: Integer;
  C: TCVCard;
  P: TCVParamChip;
begin
  Result := False;
  ACard := -1;
  AName := '';
  { The page strip is checked first: its chips sit above the cards, so they are
    never overlapped, but the order keeps the intent explicit. }
  for I := 0 to FParamChips.Count - 1 do
    begin
      P := FParamChips[I];
      if (P.Rect.Right > P.Rect.Left) and PtInRect(P.Rect, Point(X, Y)) then
        begin
          ACard := -1;
          AName := P.Name;
          Exit(True);
        end;
    end;
  for I := 0 to FCards.Count - 1 do
    begin
      C := FCards[I];
      for J := 0 to C.ParamCount - 1 do
        begin
          P := C.Params[J];
          if (P.Rect.Right > P.Rect.Left) and PtInRect(P.Rect, Point(X, Y)) then
            begin
              ACard := I;
              AName := P.Name;
              Exit(True);
            end;
        end;
    end;
end;

function TCVPage.ChipInfo(const AIndex: Integer; out ACard: Integer;
  out AName: string; out ARect: TRect): Boolean;
var
  I, N: Integer;
  C: TCVCard;
  P: TCVParamChip;
begin
  Result := False;
  ACard := -1;
  AName := '';
  ARect := Rect(0, 0, 0, 0);
  N := AIndex;
  { The page strip comes first so a script can step a whole page parameter with
    index 0 regardless of how many cards the page owns. }
  if (N >= 0) and (N < FParamChips.Count) then
    begin
      P := FParamChips[N];
      ACard := -1;
      AName := P.Name;
      ARect := P.Rect;
      Exit(True);
    end;
  Dec(N, FParamChips.Count);
  if N < 0 then
      Exit;
  for I := 0 to FCards.Count - 1 do
    begin
      C := FCards[I];
      if N < C.ParamCount then
        begin
          P := C.Params[N];
          ACard := I;
          AName := P.Name;
          ARect := P.Rect;
          Exit(True);
        end;
      Dec(N, C.ParamCount);
    end;
end;

function TCVPage.StepParam(const Index: Integer; const AName: string): Boolean;
var
  P: TCVParamChip;
  OldText, NewText: string;
  F, Step: Double;
  IsInt: Boolean;
begin
  Result := False;
  P := nil;
  if Index < 0 then
      OldText := Trim(ParamValue(AName))
  else
    begin
      if Index >= FCards.Count then
          Exit;
      P := FCards[Index].ParamByName(AName);
      if P = nil then
          Exit;
      OldText := Trim(P.Value);
    end;
  if OldText = '' then
      Exit;

  IsInt := (Pos('.', OldText) = 0) and (Pos(',', OldText) = 0);
  if not TryStrToFloat(StringReplace(OldText, ',', '.', [rfReplaceAll]), F) then
      Exit(False);

  { Roughly 15 percent per click: enough to change the picture, small enough to
    stay inside most clamps.  Integers step by at least one. }
  Step := Abs(F) * 0.15;
  if IsInt then
    begin
      Step := Max(1, Round(Step));
      NewText := IntToStr(Round(F) + Round(Step));
    end
  else
    begin
      Step := Max(0.1, Step);
      NewText := CvFmtFloat(F + Step, 2);
    end;

  { The store is the source of truth: the page reads it back through
    CardParamByName inside CardParamChanged and applies its own clamp.  A page
    level chip (Index < 0) has already been written to the store above and has no
    card to mirror, so the card callback is not fired for it: pages index their
    card list with that value and would read an empty string back. }
  if Index < 0 then
    begin
      SetParam(AName, NewText);
      Exit(True);
    end;

  P.Value := NewText;
  CardParamChanged(Index, AName);
  Result := True;
end;

function TCVPage.PaintCard(const Index, CX, CY: Integer;
  const Phase: string): Boolean;
begin
  { Default: the card is inert.  Pages that paint override this. }
  Result := False;
end;

procedure TCVPage.SetCardPaintable(const Index: Integer; const Value: Boolean);
begin
  if (Index >= 0) and (Index < FCards.Count) then
      FCards[Index].Paintable := Value;
end;

function TCVPage.CardRaster(const Index: Integer): TMRaster;
begin
  if (Index >= 0) and (Index < FCards.Count) then
      Result := FCards[Index].Raster
  else
      Result := nil;
end;

function TCVPage.PaintCardAt(const X, Y: Integer; const Phase: string): Boolean;
var
  I: Integer;
  C: TCVCard;
  R: TRect;
  CX, CY, W, H: Integer;
begin
  Result := False;
  for I := FCards.Count - 1 downto 0 do
    begin
      C := FCards[I];
      if not C.Paintable then
          Continue;
      R := C.ImageRect;
      if (R.Right <= R.Left) or not PtInRect(R, Point(X, Y)) then
          Continue;
      W := C.Raster.Width;
      H := C.Raster.Height;
      if (W <= 0) or (H <= 0) then
          Exit;
      { The image is drawn scaled into ImageRect, so a board coordinate maps back
        with the same rectangle.  Clamping keeps a stroke that leaves the edge
        from writing outside the bitmap. }
      CX := (X - R.Left) * W div Max(1, R.Right - R.Left);
      CY := (Y - R.Top) * H div Max(1, R.Bottom - R.Top);
      CX := EnsureRange(CX, 0, W - 1);
      CY := EnsureRange(CY, 0, H - 1);
      Exit(PaintCard(I, CX, CY, Phase));
    end;
end;

function TCVPage.Report: string;
var
  L: TStringList;
  I, J, Fails, NonBlank: Integer;
  C: TCVCard;
  X, Y, SampleStep: Integer;
  Pixel: TRasterColor;
  FirstColor: TRasterColor;
  Uniform: Boolean;
begin
  L := TStringList.Create;
  try
    Fails := 0;
    L.Add('PAGE=' + FId);
    L.Add('TITLE=' + FTitle);
    L.Add('CARDS=' + IntToStr(FCards.Count));
    L.Add('TAGS=' + FTags.CommaText);
    L.Add('PARAMS=' + FParams.CommaText);
    L.Add('METRICS=' + IntToStr(FMetrics.Count));
    { The values are echoed too: a timing that reads as 4030 on a 288 px card
      is ambiguous to a human and impossible to check from a screenshot, but it
      is trivial to check in the report. }
    for I := 0 to FMetrics.Count - 1 do
        L.Add('METRIC' + IntToStr(I) + '=' + FMetrics[I]);
    L.Add('NOTES=' + IntToStr(FNotes.Count));
    L.Add('BUILD_MS=' + CvFmtFloat(FBuildMS, 1));
    L.Add('BUILD_COUNT=' + IntToStr(FBuildCount));
    if FCards.Count = 0 then
      begin
        L.Add('CHECK cards_present=FAIL');
        Inc(Fails);
      end
    else
        L.Add('CHECK cards_present=PASS');

    for I := 0 to FCards.Count - 1 do
      begin
        C := FCards[I];
        if (C.Raster = nil) or (C.Raster.Width <= 0) or (C.Raster.Height <= 0) then
          begin
            L.Add(Format('CARD%d=%s|EMPTY|FAIL', [I, C.Title]));
            Inc(Fails);
            Continue;
          end;

        { A card whose pixels are all identical carries no information: either
          the algorithm returned nothing or the blit failed.  The scan runs on
          almost every pixel; a coarse grid inverts the purpose, because a
          sparse line chart legitimately spends most of its area on background
          and would be reported as a blank card. }
        NonBlank := 0;
        Uniform := True;
        FirstColor := C.Raster.Pixel[0, 0];
        SampleStep := 1;
        if Int64(C.Raster.Width) * C.Raster.Height > 600000 then
            SampleStep := 2;
        Y := 0;
        while Y < C.Raster.Height do
          begin
            X := 0;
            while X < C.Raster.Width do
              begin
                Pixel := C.Raster.Pixel[X, Y];
                if (Pixel and $FFFFFF) <> 0 then
                    Inc(NonBlank);
                if Pixel <> FirstColor then
                    Uniform := False;
                Inc(X, SampleStep);
              end;
            Inc(Y, SampleStep);
          end;

        L.Add(Format('CARD%d=%s|%dx%d|nonblank=%d|params=%d|%s',
          [I, C.Title, C.Raster.Width, C.Raster.Height, NonBlank, C.ParamCount,
           IfThen(Uniform, 'UNIFORM_WARN', 'VARIED')]));
        if Uniform then
          begin
            L.Add(Format('CHECK card%d_has_variation=FAIL', [I]));
            Inc(Fails);
          end
        else
            L.Add(Format('CHECK card%d_has_variation=PASS', [I]));

        for J := 0 to C.ParamCount - 1 do
          if Trim(C.Params[J].Value) = '' then
            begin
              L.Add(Format('CHECK card%d_param%d_value=FAIL', [I, J]));
              Inc(Fails);
            end;
      end;

    { A page that called Fail is not complete even when every card rendered. }
    if FSelfCheckMsg <> '' then
      begin
        L.Add('CHECK page_self_check=FAIL ' + FSelfCheckMsg);
        Inc(Fails);
      end
    else
        L.Add('CHECK page_self_check=PASS');

    L.Add('TOTAL_FAIL=' + IntToStr(Fails));
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TCVPage.StatusLine: string;
begin
  { The status bar is the only place a reader looks without scrolling, so a
    failed self check has to win over the counters. }
  if FSelfCheckMsg <> '' then
      Exit('SELF CHECK FAILED: ' + FSelfCheckMsg);
  Result := Format('%d cards | %d tags | %d metrics | build %s',
    [FCards.Count, FTags.Count, FMetrics.Count, CvFmtMS(FBuildMS)]);
end;

{ Cheap identity of the rendered content: cards, tag and metric names.  The
  surface logs it before and after an interactive session, so a broken rebuild
  path shows up as an unchanged fingerprint. }
function TCVPage.Fingerprint: string;
var
  I: Integer;
begin
  Result := IntToStr(FCards.Count) + '/' + IntToStr(FTags.Count) + '/' +
    IntToStr(FMetrics.Count) + '/';
  for I := 0 to FCards.Count - 1 do
      Result := Result + FCards[I].Title + ',';
end;

end.
