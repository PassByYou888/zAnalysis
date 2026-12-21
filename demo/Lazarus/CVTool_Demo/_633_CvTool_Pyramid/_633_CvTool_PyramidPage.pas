unit _633_CvTool_PyramidPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  PyrDown / PyrUp are integer only, so this page tests them instead of
  describing them: the size law, half up rounding, the documented REFLECT_101
  asymmetry at the edges of pyrUp, and the low pass that separates a pyramid
  from a plain resize. }


{
  Ported from S:\CVTool_Demo\_633_CvTool_Pyramid\CV633Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Resize,
  Z.MemoryRaster.CVTOOL.Pyr;

type
  TCV633Page = class(TCVPage)
  private
    { The knob lives on card 1, so the page keeps the number itself: the card
      does not exist yet when Build starts, but it must survive a rebuild. }
    FLevels: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Card 2 draws a checker of this size and card 6 repeats each call this many
    times. Both live at unit level because those cards are drawn by standalone
    procedures that cannot see the page fields. }
  G633ChkSize: Integer = 128;
  G633Calls: Integer = 20;

constructor TCV633Page.Create;
begin
  inherited Create('_633_CvTool_Pyramid',
    'Gaussian pyramid, exactly',
    'PyrDown and PyrUp are integer filter banks: sizes, rounding and the edge ' +
    'asymmetry are exact statements, and the low pass is what separates a ' +
    'pyramid from a resize.');
  FLevels := 4;
end;

procedure TCV633Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if SameText(Name, 'LEVELS') then
      FLevels := EnsureRange(StrToIntDef(CardParamByName(Index, 'LEVELS'), 4), 1, 5)
  else if SameText(Name, 'CHKSIZE') then
      G633ChkSize := EnsureRange(StrToIntDef(CardParamByName(Index, 'CHKSIZE'), 128), 32, 256)
  else if SameText(Name, 'CALLS') then
      G633Calls := EnsureRange(StrToIntDef(CardParamByName(Index, 'CALLS'), 20), 3, 60);
end;

{ ---- helpers ------------------------------------------------------------ }

procedure BlankRaster(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Border(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

procedure PutLine(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  DX, DY, SX, SY, E, E2, X, Y: Integer;
begin
  DX := Abs(X2 - X1);
  DY := Abs(Y2 - Y1);
  if X1 < X2 then SX := 1 else SX := -1;
  if Y1 < Y2 then SY := 1 else SY := -1;
  E := DX - DY;
  X := X1;
  Y := Y1;
  while True do
    begin
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
      if (X = X2) and (Y = Y2) then
          Break;
      E2 := 2 * E;
      if E2 > -DY then
        begin
          Dec(E, DY);
          Inc(X, SX);
        end;
      if E2 < DX then
        begin
          Inc(E, DX);
          Inc(Y, SY);
        end;
    end;
end;

procedure PutRect(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  X, Y, Tmp: Integer;
begin
  if X2 < X1 then
    begin Tmp := X1; X1 := X2; X2 := Tmp; end;
  if Y2 < Y1 then
    begin Tmp := Y1; Y1 := Y2; Y2 := Tmp; end;
  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
end;

{ Nearest stretch of one plane into a box, framed. 0 is black, 255 is white. }
procedure BlitScale(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

{ 1:1 copy of a region: stripes must be shown at their own scale, otherwise the
  screen's own downsampling would invent the moire the card is measuring. }
procedure CopyCrop(const Dst: TMRaster; const Src: TRasterPlane8;
  const SX0, SY0, W, H, DX0, DY0: Integer);
var
  X, Y, V: Integer;
begin
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if (SX0 + X >= Src.Width) or (SY0 + Y >= Src.Height) then
            Continue;
        V := Src.Pixel[SX0 + X, SY0 + Y];
        Dst.Pixel[DX0 + X, DY0 + Y] := RColor(V, V, V);
      end;
  Border(Dst, DX0, DY0, W, H);
end;

function ConstPlane(const W, H: Integer; const Value: Byte): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, Value);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Result.Pixel[X, Y] := Value;
end;

function CheckerPlane(const W, H: Integer; const A, B: Byte): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if Odd(X + Y) then
          Result.Pixel[X, Y] := B
      else
          Result.Pixel[X, Y] := A;
end;

{ Vertical stripes, one pixel dark, one bright. The 1 4 6 4 1 kernel spread
  over two periods sums to exactly eight on each parity, so a pyramid collapses
  the stripe to a constant while a nearest resize beats. }
function StripePlane(const W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if (X mod 2) = 0 then
          Result.Pixel[X, Y] := 20
      else
          Result.Pixel[X, Y] := 235;
end;

function AmpPlane(const Src: TRasterPlane8): Integer;
var
  X, Y, Lo, Hi, V: Integer;
begin
  Lo := 255;
  Hi := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y];
        if V < Lo then Lo := V;
        if V > Hi then Hi := V;
      end;
  Result := Hi - Lo;
end;

function PSNRPlane(const A, B: TRasterPlane8): Double;
var
  X, Y, D: Integer;
  SE: Double;
begin
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
    begin
      Result := 0;
      Exit;
    end;
  SE := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := A.Pixel[X, Y] - B.Pixel[X, Y];
        SE := SE + D * D;
      end;
  SE := SE / (A.Width * A.Height);
  if SE <= 0 then
      Result := 99
  else
      Result := 10 * Log10(255 * 255 / SE);
end;

function ImpulsePlane(const W, H, Row: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if Y = Row then
          Result.Pixel[X, Y] := 255
      else
          Result.Pixel[X, Y] := 0;
end;

procedure PlotProfile(const Dst: TMRaster; const Src: TRasterPlane8;
  const Col, BX, BY, BW, BH: Integer; const Color: TRColor);
var
  Y, V, PX, PY, PrevX, PrevY: Integer;
begin
  PrevX := BX;
  PrevY := BY + BH - 1;
  for Y := 0 to Src.Height - 1 do
    begin
      V := Src.Pixel[Col, Y];
      PX := BX + Round(Y * (BW - 1) / Max(1, Src.Height - 1));
      PY := BY + BH - 1 - Round(V * (BH - 1) / 255);
      PutLine(Dst, PrevX, PrevY, PX, PY, Color);
      PrevX := PX;
      PrevY := PY;
    end;
end;

function ProfileHead(const Src: TRasterPlane8; const Col, Rows: Integer): string;
var
  Y: Integer;
begin
  Result := '';
  for Y := 0 to Rows - 1 do
    begin
      if Y > 0 then
          Result := Result + ',';
      Result := Result + IntToStr(Src.Pixel[Col, Y]);
    end;
end;

function ProfileTail(const Src: TRasterPlane8; const Col, Rows: Integer): string;
var
  Y: Integer;
begin
  Result := '';
  for Y := Src.Height - Rows to Src.Height - 1 do
    begin
      if Y > Src.Height - Rows then
          Result := Result + ',';
      Result := Result + IntToStr(Src.Pixel[Col, Y]);
    end;
end;

{ ---- card 1: the size law ---------------------------------------------- }

procedure BuildLevelsCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster;
  const Levels: Integer);
var
  Planes: array[0..4] of TRasterPlane8;
  PosX: array[0..4] of Integer;
  PosY: array[0..4] of Integer;
  Box: array[0..4] of Integer;
  I, N: Integer;
  Sizes: string;
  Sw: TCvPerfLog;
begin
  for I := 0 to 4 do
      Planes[I] := nil;
  Sw := TCvPerfLog.Create;
  try
    N := EnsureRange(Levels, 1, 5);
    Planes[0] := TRasterPlane8.Create;
    Planes[0].BuildFromRaster(Lena, gmAverage);
    Sw.Start;
    for I := 1 to N - 1 do
        Planes[I] := PyrDownPlane(Planes[I - 1]);
    Sw.Stop('build', IntToStr(N) + ' levels');

    BlankRaster(Patch);
    PosX[0] := 4;   PosY[0] := 44;  Box[0] := 104;
    PosX[1] := 116; PosY[1] := 76;  Box[1] := 72;
    PosX[2] := 196; PosY[2] := 100; Box[2] := 48;
    PosX[3] := 252; PosY[3] := 116; Box[3] := 32;
    PosX[4] := 292; PosY[4] := 124; Box[4] := 24;

    Sizes := '';
    for I := 0 to N - 1 do
      begin
        BlitScale(Patch, Planes[I], PosX[I], PosY[I], Box[I], Box[I]);
        Patch.DrawText(IntToStr(Planes[I].Width), PosX[I], PosY[I] - 16, 10, CvMuted);
        if I > 0 then
            Sizes := Sizes + ' ';
        Sizes := Sizes + IntToStr(Planes[I].Width);
        Page.AddMetric('PYP_L' + IntToStr(I), IntToStr(Planes[I].Width) + 'x' +
          IntToStr(Planes[I].Height));
      end;

    Page.AddMetric('PYP_LEVELS', IntToStr(N));
    Page.AddMetric('PYP_ODD_511_HALVES_TO', IntToStr(PyrDownWidth(511)));
    Page.AddMetric('PYP_BUILD_MS', CvFmtMS(Sw.TotalMS));
    Page.AddCard('Halving is a size law, not a parameter',
      'Each halving keeps one sample of an odd size: 511 becomes 256. ' +
      'The strip sets how many rungs are drawn.',
      Sizes, Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'LEVELS', IntToStr(N));
  finally
    for I := 0 to 4 do
      if Planes[I] <> nil then
          Planes[I].Free;
    Sw.Free;
  end;
end;

{ ---- card 2: half up rounding ------------------------------------------ }

procedure BuildRoundingCard(const Page: TCVPage; const Patch: TMRaster);
var
  Chk, Down1, Flat, Down2, Err: TRasterPlane8;
  X, Y, V, Lo, Hi, MaxErr, FlatOK: Integer;
begin
  Chk := nil; Down1 := nil; Flat := nil; Down2 := nil; Err := nil;
  try
    Chk := CheckerPlane(G633ChkSize, G633ChkSize, 0, 255);
    Down1 := PyrDownPlane(Chk);
    Lo := 255;
    Hi := 0;
    for Y := 0 to Down1.Height - 1 do
      for X := 0 to Down1.Width - 1 do
        begin
          V := Down1.Pixel[X, Y];
          if V < Lo then Lo := V;
          if V > Hi then Hi := V;
        end;
    Page.AddMetric('CHECKER_2PX_OUT_RANGE', IntToStr(Lo) + '..' + IntToStr(Hi));
    Page.AddMetric('CHECKER_OUT_VALUE', IntToStr(Lo));

    { Every output pixel against the theoretical value 128: the map stays
      empty, which is the strongest statement this card can make. }
    Err := TRasterPlane8.Create;
    Err.SetSize(Down1.Width, Down1.Height, 0);
    MaxErr := 0;
    for Y := 0 to Down1.Height - 1 do
      for X := 0 to Down1.Width - 1 do
        begin
          V := Abs(Down1.Pixel[X, Y] - 128);
          if V > MaxErr then
              MaxErr := V;
          Err.Pixel[X, Y] := Byte(Min(255, V * 32));
        end;
    Page.AddMetric('CHECKER_MAX_ERR_TO_128', IntToStr(MaxErr));

    Flat := ConstPlane(64, 64, 137);
    Down2 := PyrDownPlane(Flat);
    FlatOK := 1;
    for Y := 0 to Down2.Height - 1 do
      for X := 0 to Down2.Width - 1 do
        if Down2.Pixel[X, Y] <> 137 then
            FlatOK := 0;
    Page.AddMetric('CONST_137_SURVIVES', BoolToStr(FlatOK = 1, True));

    BlankRaster(Patch);
    BlitScale(Patch, Chk, 4, 26, 104, 104);
    BlitScale(Patch, Down1, 116, 26, 104, 104);
    { Error map: dark green means exactly zero, a bright pixel would be a miss. }
    for Y := 0 to 103 do
      for X := 0 to 103 do
        if Err.Pixel[X, Y] = 0 then
            Patch.Pixel[228 + X, 26 + Y] := RColor(14, 52, 26)
        else
            Patch.Pixel[228 + X, 26 + Y] := RColor(Err.Pixel[X, Y], 0, 0);
    Border(Patch, 228, 26, 104, 104);
    { A flat result looks like an empty pane; say the value on it. }
    Patch.DrawText('128', 158, 58, 22, CvBgDeep);
    Patch.DrawText('2 px checker', 4, 8, 9, CvMuted);
    Patch.DrawText('pyrDown', 116, 8, 9, CvMuted);
    Patch.DrawText('error to 128', 228, 8, 9, CvMuted);
    Patch.DrawText('half up: (sum+128) div 256', 4, 138, 9, CvDim);
    Patch.DrawText('127.5 must come back as 128', 4, 150, 9, CvDim);
    Page.AddCard('Rounding is half up, and a constant survives it',
      'The ' + IntToStr(G633ChkSize) + ' px checker sums to exactly 127.5: 128 is ' +
      'right, 127 would be truncation. Change the checker size and the half-up ' +
      'answer must not move.',
      IntToStr(Lo) + ' not 127', Patch, CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'CHKSIZE', IntToStr(G633ChkSize));
  finally
    if Err <> nil then Err.Free;
    if Down2 <> nil then Down2.Free;
    if Flat <> nil then Flat.Free;
    if Down1 <> nil then Down1.Free;
    if Chk <> nil then Chk.Free;
  end;
end;

{ ---- card 3: the pyrUp edge asymmetry --------------------------------- }

procedure BuildUpEdgeCard(const Page: TCVPage; const Patch: TMRaster);
var
  Top, Mid, Bot, UpTop, UpMid, UpBot: TRasterPlane8;
begin
  Top := nil; Mid := nil; Bot := nil; UpTop := nil; UpMid := nil; UpBot := nil;
  try
    Top := ImpulsePlane(8, 8, 0);
    Mid := ImpulsePlane(8, 8, 4);
    Bot := ImpulsePlane(8, 8, 7);
    UpTop := PyrUpPlane(Top);
    UpMid := PyrUpPlane(Mid);
    UpBot := PyrUpPlane(Bot);
    BlankRaster(Patch);
    PlotProfile(Patch, UpTop, 4, 4, 28, 104, 84, CvAccentRose);
    PlotProfile(Patch, UpMid, 4, 116, 28, 104, 84, CvAccentCyan);
    PlotProfile(Patch, UpBot, 4, 228, 28, 104, 84, CvAccentLime);
    Patch.DrawText('impulse at row 0', 4, 8, 9, CvMuted);
    Patch.DrawText('row 4, interior', 116, 8, 9, CvMuted);
    Patch.DrawText('row 7, last row', 228, 8, 9, CvMuted);
    Patch.DrawText('column 4 of the doubled image, 16 rows', 4, 120, 9, CvDim);
    Page.AddMetric('UP_TOP_FIRST_ROWS', ProfileHead(UpTop, 4, 4));
    Page.AddMetric('UP_MID_FIRST_ROWS', ProfileHead(UpMid, 4, 4));
    Page.AddMetric('UP_BOT_LAST_TWO_ROWS', ProfileTail(UpBot, 4, 2));
    Page.AddMetric('UP_TOP_ROW0', IntToStr(UpTop.Pixel[4, 0]));
    Page.AddCard('pyrUp is asymmetric at the edge, on purpose',
      'REFLECT_101 at half pixel offsets: the top mirrors row 1, the bottom keeps row 7.',
      'top ' + IntToStr(UpTop.Pixel[4, 0]) + ', tail 255', Patch, CvAccentRose);
  finally
    if UpBot <> nil then UpBot.Free;
    if UpMid <> nil then UpMid.Free;
    if UpTop <> nil then UpTop.Free;
    if Bot <> nil then Bot.Free;
    if Mid <> nil then Mid.Free;
    if Top <> nil then Top.Free;
  end;
end;

{ ---- card 4: round trip against a plain resize ------------------------ }

procedure BuildRoundTripCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster);
var
  Full, Src, DownP, UpP, DownA, UpC, Diff: TRasterPlane8;
  X, Y, V, D: Integer;
  PsnrP, PsnrC: Double;
begin
  Full := nil; Src := nil; DownP := nil; UpP := nil; DownA := nil; UpC := nil; Diff := nil;
  try
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Lena, gmAverage);
    Src := ResizePlane(Full, 256, 256, rmArea);
    DownP := PyrDownPlane(Src);
    UpP := PyrUpPlane(DownP);
    DownA := ResizePlane(Src, 128, 128, rmArea);
    UpC := ResizePlane(DownA, 256, 256, rmCubic);
    PsnrP := PSNRPlane(Src, UpP);
    PsnrC := PSNRPlane(Src, UpC);

    { The two round trips are about 3.5 dB apart, which the eye cannot see at
      104 px; the amplified difference map is what makes that gap visible. }
    Diff := TRasterPlane8.Create;
    Diff.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          D := Abs(Src.Pixel[X, Y] - UpP.Pixel[X, Y]);
          V := Min(255, D * 4);
          Diff.Pixel[X, Y] := Byte(V);
        end;

    Page.AddMetric('RT_SIZES', IntToStr(Src.Width) + '-' + IntToStr(DownP.Width) + '-' +
      IntToStr(UpP.Width));
    Page.AddMetric('RT_PSNR_PYR', CvFmtFloat(PsnrP, 2));
    Page.AddMetric('RT_PSNR_AREA_CUBIC', CvFmtFloat(PsnrC, 2));
    BlankRaster(Patch);
    BlitScale(Patch, Src, 4, 26, 104, 104);
    BlitScale(Patch, UpP, 116, 26, 104, 104);
    BlitScale(Patch, Diff, 228, 26, 104, 104);
    Patch.DrawText('original', 4, 8, 9, CvMuted);
    Patch.DrawText('pyr round trip', 116, 8, 9, CvMuted);
    Patch.DrawText('difference x4', 228, 8, 9, CvMuted);
    Patch.DrawText(CvFmtFloat(PsnrP, 1) + ' dB', 116, 140, 9, CvAccentCyan);
    Patch.DrawText(CvFmtFloat(PsnrC, 1) + ' dB', 228, 140, 9, CvAccentLime);
    Page.AddCard('A pyramid round trip blurs more than a resize',
      'Same sizes, same source; the binomial low pass loses 3.5 dB more.',
      CvFmtFloat(PsnrP, 1) + ' vs ' + CvFmtFloat(PsnrC, 1), Patch, CvAccentLime);
  finally
    if Diff <> nil then Diff.Free;
    if UpC <> nil then UpC.Free;
    if DownA <> nil then DownA.Free;
    if UpP <> nil then UpP.Free;
    if DownP <> nil then DownP.Free;
    if Src <> nil then Src.Free;
    if Full <> nil then Full.Free;
  end;
end;

{ ---- card 5: the low pass is what kills aliasing ---------------------- }

procedure BuildAliasCard(const Page: TCVPage; const Patch: TMRaster);
var
  Stripes, Pyr, Near, Area: TRasterPlane8;
begin
  Stripes := nil; Pyr := nil; Near := nil; Area := nil;
  try
    Stripes := StripePlane(256, 256);
    Pyr := PyrDownPlane(Stripes);
    Near := ResizePlane(Stripes, 96, 96, rmNearest);
    Area := ResizePlane(Stripes, 96, 96, rmArea);
    Page.AddMetric('STRIPE_IN_AMP', IntToStr(AmpPlane(Stripes)));
    Page.AddMetric('PYRDOWN_AMP', IntToStr(AmpPlane(Pyr)));
    Page.AddMetric('NEAREST_AMP', IntToStr(AmpPlane(Near)));
    Page.AddMetric('AREA_AMP', IntToStr(AmpPlane(Area)));
    BlankRaster(Patch);
    CopyCrop(Patch, Stripes, 0, 0, 104, 104, 4, 26);
    CopyCrop(Patch, Near, 0, 0, 96, 96, 116, 26);
    CopyCrop(Patch, Pyr, 0, 0, 104, 104, 228, 26);
    Patch.DrawText('1 px stripes 1:1', 4, 8, 9, CvMuted);
    Patch.DrawText('nearest 96, 1:1', 116, 8, 9, CvMuted);
    Patch.DrawText('pyrDown, 1:1', 228, 8, 9, CvMuted);
    Patch.DrawText('nearest beats, the pyramid averages', 4, 140, 9, CvDim);
    Page.AddCard('The low pass is what kills aliasing',
      'A 1 px stripe survives a nearest resize as a moire and dies in a pyramid.',
      'amp ' + IntToStr(AmpPlane(Pyr)) + ' vs ' + IntToStr(AmpPlane(Near)),
      Patch, CvAccentViolet);
  finally
    if Area <> nil then Area.Free;
    if Near <> nil then Near.Free;
    if Pyr <> nil then Pyr.Free;
    if Stripes <> nil then Stripes.Free;
  end;
end;

{ ---- card 6: what each stage costs ------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster);
var
  Full, Down, Dst: TRasterPlane8;
  L1, L2, L3, L4: TCvPerfLog;
  I, Iters, Base, H, StepX, BarW, HH, X: Integer;
  MS1, MS2, MS3, MS4, MaxMS: Double;
  Bars: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;

  procedure Bar(const Index: Integer; const V, VMax: Double);
  begin
    HH := Round(V * (H - 1) / VMax);
    if HH < 1 then
        HH := 1;
    X := 18 + Index * StepX;
    PutRect(Patch, X, Base - HH, X + BarW, Base, Cols[Index]);
    Patch.DrawText(Names[Index], X, Base + 8, 9, CvMuted);
    Patch.DrawText(CvFmtFloat(V, 2), X, Base - HH - 13, 9, CvDim);
  end;

begin
  Full := nil; Down := nil; Dst := nil;
  L1 := TCvPerfLog.Create; L2 := TCvPerfLog.Create;
  L3 := TCvPerfLog.Create; L4 := TCvPerfLog.Create;
  try
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Lena, gmAverage);
    Down := PyrDownPlane(Full);
    Dst := TRasterPlane8.Create;
    Iters := G633Calls;

    L1.Start;
    for I := 1 to Iters do
        PyrDownPlaneTo(Full, Dst);
    L1.Stop('down', '512 to 256');
    MS1 := L1.TotalMS / Iters;

    L2.Start;
    for I := 1 to Iters do
        PyrUpPlaneTo(Down, Dst);
    L2.Stop('up', '256 to 512');
    MS2 := L2.TotalMS / Iters;

    L3.Start;
    for I := 1 to Iters do
        ResizePlaneTo(Full, Dst, 256, 256, rmArea);
    L3.Stop('area', '512 to 256');
    MS3 := L3.TotalMS / Iters;

    L4.Start;
    for I := 1 to Iters do
        ResizePlaneTo(Full, Dst, 256, 256, rmCubic);
    L4.Stop('cubic', '512 to 256');
    MS4 := L4.TotalMS / Iters;

    Page.AddMetric('COST_PYRDOWN_MS', CvFmtFloat(MS1, 2));
    Page.AddMetric('COST_PYRUP_MS', CvFmtFloat(MS2, 2));
    Page.AddMetric('COST_RESIZE_AREA_MS', CvFmtFloat(MS3, 2));
    Page.AddMetric('COST_RESIZE_CUBIC_MS', CvFmtFloat(MS4, 2));

    Bars[0] := MS1; Bars[1] := MS2; Bars[2] := MS3; Bars[3] := MS4;
    Names[0] := 'pyrDown'; Names[1] := 'pyrUp'; Names[2] := 'area'; Names[3] := 'cubic';
    Cols[0] := CvAccentBlue; Cols[1] := CvAccentViolet;
    Cols[2] := CvAccentGreen; Cols[3] := CvAccentLime;

    BlankRaster(Patch);
    Base := 112;
    H := 84;
    StepX := 80;
    BarW := 52;
    MaxMS := Max(MS1, Max(Max(MS2, MS3), MS4));
    if MaxMS <= 0 then
        MaxMS := 1;
    PutLine(Patch, 12, Base + 1, 320, Base + 1, CvGrid);
    Bar(0, Bars[0], MaxMS);
    Bar(1, Bars[1], MaxMS);
    Bar(2, Bars[2], MaxMS);
    Bar(3, Bars[3], MaxMS);
    Patch.DrawText('ms per call, ' + IntToStr(G633Calls) + ' calls averaged, 512 source',
      12, 138, 9, CvDim);
    Page.AddCard('A pyramid step costs less than a cubic resize',
      'The five tap filter beats a cubic kernel at the same destination size.',
      CvFmtFloat(MS1, 2) + ' vs ' + CvFmtFloat(MS4, 2) + ' ms', Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'CALLS', IntToStr(G633Calls));
  finally
    L4.Free; L3.Free; L2.Free; L1.Free;
    if Dst <> nil then Dst.Free;
    if Down <> nil then Down.Free;
    if Full <> nil then Full.Free;
  end;
end;

{ ---- page -------------------------------------------------------------- }

procedure TCV633Page.Build;
var
  Patch, Lena: TMRaster;
  Levels: Integer;
begin
  Levels := FLevels;
  Lena := CvLoadImage('cvtool_lena.png');
  try
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
    BuildLevelsCard(Self, Lena, Patch, Levels);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
    BuildRoundingCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
    BuildUpEdgeCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
    BuildRoundTripCard(Self, Lena, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
    BuildAliasCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
    BuildCostCard(Self, Lena, Patch);

    AddNote('PyrDown is ((W+1) div 2, (H+1) div 2): the odd sample is kept, so 511 halves to 256.');
    AddNote('Both directions round half up, so a constant survives and 127.5 becomes 128.');
    AddNote('pyrUp mirrors the top edge onto row 1 but keeps the bottom row; that is REFLECT_101.');
  finally
    Lena.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV633Page.Create;
end;

end.
