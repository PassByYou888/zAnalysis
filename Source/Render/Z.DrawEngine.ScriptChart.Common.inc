{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Common                                         * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ *                                                     * }
{ * Small string / number helpers, public name lookups, colour and geometry * }
{ * helpers. Everything here is free of state, so it is safe to move around. * }
{ ************************************************************************** }

const
  { Backslash is written as a character code so the shape scanner never has to
    rely on escape rules. }
  BackSlash = #92;
  { Auxiliary text inside a node: smaller than the label, separated by a thin
    gap measured in label font sizes. }
  SCNoteFontScale = 0.78;
  SCNoteGapScale = 0.30;
  { Breathing room a text band must keep from the silhouette it sits in. }
  SCBandPad = 3.0;

type
  { Result of scanning one arrow token. LabelText carries the "A -- text --> B"
    form, where the label sits inside the arrow rather than in |...|. }
  TScriptArrowInfo = record
    Style: TScriptChartEdgeStyle;
    HasArrow: Boolean;
    Bidirectional: Boolean;
    LabelText: SystemString;
  end;

{ ---------------------------------------------------------------------------- }
{ Text file loading                                                            }
{ ---------------------------------------------------------------------------- }

{ SystemString is *not* the same type on the two compilers: under FPC this
  library uses an AnsiString that carries UTF-8 bytes, under Delphi it is a
  UnicodeString. Reading bytes straight into it (SetLength(S, Size) +
  ReadBuffer(S[1], Size), the obvious implementation) therefore only works for
  the FPC case. Under Delphi it allocates two bytes per character, fills the
  first half with the file contents and leaves the rest zeroed, so the parser
  sees interleaved #0 bytes, finds almost no line breaks and turns a twelve
  node script into a single node. That is exactly what happened the first time
  this unit was compiled with dcc64.

  The fix is to read the bytes into a TBytes, drop a UTF-8 BOM, then decode:
  FPC keeps the bytes verbatim and tags the string as CP_UTF8 (the same tagging
  TPascalString.GetText does), Delphi decodes with TEncoding. A file that is not
  valid UTF-8 is treated as a legacy raw payload and passed through unchanged,
  which is what the old byte-exact reader did. }
function SCDecodeTextBytes(const Data: TBytes): SystemString;
begin
  { One encoding policy for the whole library: Z.DrawEngine.Chart.Base owns it,
    the chart data reader uses it, and this diagram reader delegates to it so a
    script, a CSV and a chart document can never disagree about what a byte
    means. }
  Result := ChartDecodeTextBytes(Data);
end;

function ScriptChartLoadTextFile(const FileName: SystemString;
  out Text: SystemString): Boolean;
begin
  { Same reader, same policy as the chart data layer; see ChartLoadTextFile. }
  Result := ChartLoadTextFile(FileName, Text);
end;

{ ---------------------------------------------------------------------------- }
{ Text building                                                               }
{ ---------------------------------------------------------------------------- }

{ Grows a text buffer by one character.

  Under FPC `S := S + C` is not a byte append: the result is built in
  DefaultSystemCodePage, so a CP_UTF8 string is *converted* whenever a char is
  concatenated. On a Chinese Windows that conversion runs through CP936 and a
  label like 用户提交 comes back as twelve question marks - every UTF-8 byte is an
  invalid CP936 byte. Growing the string in place never converts anything, so
  every builder of user text (labels, ids, titles, notes, tokens) uses this. }
procedure SCAddChar(var S: SystemString; const C: SystemChar); inline;
begin
  SetLength(S, Length(S) + 1);
  S[Length(S)] := C;
end;

{ Appends one string to another without letting the compiler normalise the code
  page, which is the same hazard as SCAddChar. Used wherever two pieces of user
  text are joined (notes, wrapped lines, heading paths). }
procedure SCAppendText(var Dst: SystemString; const Src: SystemString);
var
  n0, i: Integer;
begin
  n0 := Length(Dst);
  if Length(Src) = 0 then
    Exit;
  SetLength(Dst, n0 + Length(Src));
  for i := 1 to Length(Src) do
    Dst[n0 + i] := Src[i];
end;

{ ---------------------------------------------------------------------------- }
{ Label text                                                                   }
{ ---------------------------------------------------------------------------- }

{ Diagram labels arrive as HTML fragments in practice: an assistant writes
  A["<b>API</b><br/>gateway"]. The model has no rich text, so formatting tags are
  dropped and the line-break tag becomes a real line break. Only the tags that
  actually appear in diagram labels are handled, which keeps a label that
  legitimately contains "<string>" or "<3" intact. }
function SCNormalizeLabelText(const S: SystemString): SystemString;
const
  Tags: array [0 .. 17] of SystemString = (
    'b', 'i', 'u', 'em', 'strong', 'code', 'small', 'span', 'font', 'center',
    'div', 'p', 'mark', 's', 'sub', 'sup', 'tt', 'pre');
var
  i, Q, k, m, n: Integer;
  Tag, Name: SystemString;
  Known: Boolean;
begin
  { The output is written into a preallocated buffer instead of being grown per
    character: see SCAddChar for why "Result := Result + S[i]" destroys UTF-8. }
  SetLength(Result, Length(S));
  n := 0;
  i := 1;
  while i <= Length(S) do
  begin
    if S[i] <> '<' then
    begin
      Inc(n);
      Result[n] := S[i];
      Inc(i);
      Continue;
    end;
    Q := i + 1;
    while (Q <= Length(S)) and (S[Q] <> '>') and (S[Q] <> '<') do
      Inc(Q);
    if (Q > Length(S)) or (S[Q] <> '>') then
    begin
      { A comparison operator, not a tag: keep the character as text. }
      Inc(n);
      Result[n] := S[i];
      Inc(i);
      Continue;
    end;
    Tag := Trim(Copy(S, i + 1, Q - i - 1));
    Name := LowerCase(Tag);
    if (Name <> '') and (Name[1] = '/') then
      Name := Trim(Copy(Name, 2, Length(Name)));
    { Only the leading word counts as the tag name, so "span class=x" is still
      recognised as a span. }
    k := 1;
    while (k <= Length(Name)) and (Name[k] > ' ') and (Name[k] <> '/') do
      Inc(k);
    Name := Copy(Name, 1, k - 1);
    if Name = 'br' then
    begin
      Inc(n);
      Result[n] := #10;
      i := Q + 1;
      Continue;
    end;
    Known := False;
    for k := 0 to High(Tags) do
      if Tags[k] = Name then
        Known := True;
    if Known then
      i := Q + 1
    else
    begin
      for m := i to Q do
      begin
        Inc(n);
        Result[n] := S[m];
      end;
      i := Q + 1;
    end;
  end;
  SetLength(Result, n);
{$IFDEF FPC}
  { Declare the bytes as UTF-8 without converting: they came from a UTF-8
    source and the buffer itself was built with the default code page. }
  SetCodePage(RawByteString(Result), CP_UTF8, False);
{$ENDIF}
end;

{ ---------------------------------------------------------------------------- }
{ Small string helpers                                                         }
{ ---------------------------------------------------------------------------- }

function SCTokenAt(const S: SystemString; var P: Integer): SystemString;
begin
  Result := '';
  while (P <= Length(S)) and (S[P] <= ' ') do
    Inc(P);
  while (P <= Length(S)) and (S[P] > ' ') do
  begin
    SCAddChar(Result, S[P]);
    Inc(P);
  end;
end;

{ Removes a mermaid comment: everything from %% to the end of the line. }
function SCStripComment(const S: SystemString): SystemString;
var
  P: Integer;
begin
  P := Pos('%%', S);
  if P > 0 then
    Result := Copy(S, 1, P - 1)
  else
    Result := S;
end;

{ Removes one layer of double quotes from an edge label and turns the doubled
  quote escape back into a single quote: |"say ""hi"" today"| reads as
  say "hi" today. Mermaid quotes these labels whenever the text contains a
  delimiter, so leaving the quotes in place paints them on the canvas. }
function SCUnquoteLabel(const S: SystemString): SystemString;
var
  i: Integer;
begin
  Result := Trim(S);
  if (Length(Result) >= 2) and (Result[1] = '"') and
    (Result[Length(Result)] = '"') then
    Result := Copy(Result, 2, Length(Result) - 2);
  i := 1;
  while i < Length(Result) do
  begin
    if (Result[i] = '"') and (Result[i + 1] = '"') then
    begin
      Delete(Result, i + 1, 1);
      Continue;
    end;
    Inc(i);
  end;
  Result := Trim(Result);
end;

function SCNormalizeRect(const R: TRectV2): TRectV2;
begin
  Result := ChartRect(Math.Min(R[0, 0], R[1, 0]), Math.Min(R[0, 1], R[1, 1]),
    Math.Max(R[0, 0], R[1, 0]), Math.Max(R[0, 1], R[1, 1]));
end;

{ Position key of a node inside its rank band. UseKeys = False ignores the
  data supplied order key and falls back to the declaration index. }
function SCOrderKeyOf(const N: TScriptChartNode; const UseKeys: Boolean): Double;
begin
  if UseKeys and N.HasOrderKey then
    Result := N.OrderKey
  else
    Result := N.Index;
end;

function SCPointInRect(const P: TVec2; const R: TRectV2): Boolean;
begin
  Result := (P[0] >= R[0, 0]) and (P[0] <= R[1, 0]) and
    (P[1] >= R[0, 1]) and (P[1] <= R[1, 1]);
end;

{ Visual lines joined with LF, the form the canvas text API expects. }
function SCJoinLines(const Lines: TScriptChartStringArray): SystemString;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(Lines) do
  begin
    if i > 0 then
      SCAddChar(Result, #10);
    SCAppendText(Result, Lines[i]);
  end;
end;

{ Shortest distance from P to the segment A-B, in the same units. }
function SCSegmentDistance(const P, A, B: TVec2): Double;
var
  ABx, ABy, L2, T: Double;
begin
  ABx := B[0] - A[0];
  ABy := B[1] - A[1];
  L2 := ABx * ABx + ABy * ABy;
  if L2 <= ChartEpsilon then
    Exit(Hypot(P[0] - A[0], P[1] - A[1]));
  T := ((P[0] - A[0]) * ABx + (P[1] - A[1]) * ABy) / L2;
  if T < 0 then
    T := 0
  else if T > 1 then
    T := 1;
  Result := Hypot(P[0] - (A[0] + T * ABx), P[1] - (A[1] + T * ABy));
end;

function SCPolylineDistance(const P: TVec2; const Pts: TArrayVec2): Double;
var
  i: Integer;
  D: Double;
begin
  Result := 1.0E30;
  for i := 0 to High(Pts) - 1 do
  begin
    D := SCSegmentDistance(P, Pts[i], Pts[i + 1]);
    if D < Result then
      Result := D;
  end;
end;

function SCToDEVec(const P: TVec2): TDEVec;
begin
  Result[0] := P[0];
  Result[1] := P[1];
end;

{ ---------------------------------------------------------------------------- }

{ Name helpers                                                                 }
{ ---------------------------------------------------------------------------- }

function ScriptChartShapeName(const S: TScriptChartNodeShape): SystemString;
begin
  case S of
    snsRound: Result := 'round';
    snsStadium: Result := 'stadium';
    snsCircle: Result := 'circle';
    snsDiamond: Result := 'diamond';
    snsHexagon: Result := 'hexagon';
    snsParallelogram: Result := 'parallelogram';
    snsSubroutine: Result := 'subroutine';
    snsCylinder: Result := 'cylinder';
  else
    Result := 'rect';
  end;
end;

function ScriptChartShapeFromName(const S: SystemString;
  const Default: TScriptChartNodeShape): TScriptChartNodeShape;
var
  T: SystemString;
begin
  T := LowerCase(Trim(S));
  if (T = 'rect') or (T = 'box') or (T = 'square') then
    Exit(snsRect);
  if (T = 'round') or (T = 'rounded') or (T = 'roundrect') then
    Exit(snsRound);
  if (T = 'stadium') or (T = 'pill') then
    Exit(snsStadium);
  if (T = 'circle') or (T = 'ellipse') then
    Exit(snsCircle);
  if (T = 'diamond') or (T = 'rhombus') or (T = 'decision') then
    Exit(snsDiamond);
  if (T = 'hexagon') then
    Exit(snsHexagon);
  if (T = 'parallelogram') or (T = 'data') then
    Exit(snsParallelogram);
  if (T = 'subroutine') or (T = 'subprocess') then
    Exit(snsSubroutine);
  { Mermaid calls the database form [(name)]; "data" already means the
    parallelogram here, so the cylinder answers to storage-oriented names. }
  if (T = 'cylinder') or (T = 'db') or (T = 'database') or (T = 'storage') or
    (T = 'disk') then
    Exit(snsCylinder);
  Result := Default;
end;

function ScriptChartDirectionName(const D: TScriptChartDirection): SystemString;
begin
  case D of
    scdBottomUp: Result := 'BT';
    scdLeftRight: Result := 'LR';
    scdRightLeft: Result := 'RL';
  else
    Result := 'TD';
  end;
end;

function ScriptChartRouteName(const R: TScriptChartEdgeRoute): SystemString;
begin
  case R of
    serStraight: Result := 'straight';
    serElbow: Result := 'elbow';
  else
    Result := 'curve';
  end;
end;

function ScriptChartKindName(const K: TScriptChartKind): SystemString;
begin
  case K of
    sckUserFlow: Result := 'userflow';
    sckBlock: Result := 'block';
  else
    Result := 'flowchart';
  end;
end;

function ScriptChartOrderingName(const O: TScriptChartOrdering): SystemString;
begin
  case O of
    scoDeclaration: Result := 'declaration';
    scoData: Result := 'data';
  else
    Result := 'auto';
  end;
end;

{ Inverse of the four name helpers above. Every lookup returns Default when the
  text is not recognised, so callers can treat an unknown word as "keep the
  current value" instead of failing. The accepted spellings are exactly the
  ones the script header accepts (case insensitive), plus the long forms people
  type in a Markdown info string, e.g. "top-down" or "left_right". }

function ScriptChartDirectionFromName(const S: SystemString;
  const Default: TScriptChartDirection): TScriptChartDirection;
var
  T: SystemString;
begin
  T := UpperCase(Trim(S));
  { Direction names are also written as words; strip the separators so the
    comparison does not depend on hyphens or underscores. }
  T := StringReplace(T, '-', '', [rfReplaceAll]);
  T := StringReplace(T, '_', '', [rfReplaceAll]);
  T := StringReplace(T, ' ', '', [rfReplaceAll]);
  if (T = 'TD') or (T = 'TB') or (T = 'TOPTOBOTTOM') or (T = 'TOPDOWN') or
    (T = 'DOWN') then
    Exit(scdTopDown);
  if (T = 'BT') or (T = 'BOTTOMTOTOP') or (T = 'BOTTOMUP') or (T = 'UP') then
    Exit(scdBottomUp);
  if (T = 'LR') or (T = 'LEFTRIGHT') then
    Exit(scdLeftRight);
  if (T = 'RL') or (T = 'RIGHTLEFT') then
    Exit(scdRightLeft);
  Result := Default;
end;

function ScriptChartRouteFromName(const S: SystemString;
  const Default: TScriptChartEdgeRoute): TScriptChartEdgeRoute;
var
  T: SystemString;
begin
  T := LowerCase(Trim(S));
  if (T = 'straight') or (T = 'line') or (T = 'direct') then
    Exit(serStraight);
  if (T = 'elbow') or (T = 'ortho') or (T = 'orthogonal') or (T = 'step') then
    Exit(serElbow);
  if (T = 'curve') or (T = 'curved') or (T = 'bezier') then
    Exit(serCurve);
  Result := Default;
end;

function ScriptChartKindFromName(const S: SystemString;
  const Default: TScriptChartKind): TScriptChartKind;
var
  T: SystemString;
begin
  T := LowerCase(Trim(S));
  if (T = 'flowchart') or (T = 'flow') or (T = 'graph') or (T = 'diagram') then
    Exit(sckFlowchart);
  if (T = 'userflow') or (T = 'user-flow') or (T = 'user_flow') or (T = 'user') then
    Exit(sckUserFlow);
  if (T = 'block') or (T = 'block-beta') or (T = 'block_beta') or (T = 'blocks') then
    Exit(sckBlock);
  Result := Default;
end;

function ScriptChartOrderingFromName(const S: SystemString;
  const Default: TScriptChartOrdering): TScriptChartOrdering;
var
  T: SystemString;
begin
  T := LowerCase(Trim(S));
  if (T = 'auto') or (T = 'barycenter') or (T = 'sweep') then
    Exit(scoAuto);
  if (T = 'declaration') or (T = 'declared') or (T = 'script') or (T = 'source') then
    Exit(scoDeclaration);
  if (T = 'data') or (T = 'table') or (T = 'csv') or (T = 'order') then
    Exit(scoData);
  Result := Default;
end;

{ Name validity. A lookup alone cannot answer this: it returns the default for
  garbage, exactly as it does for a legitimate name that happens to equal the
  default. Probing every enum value does: a real name changes at least one
  probe, garbage changes none. }

function ScriptChartDirectionIsValid(const S: SystemString): Boolean;
var
  D: TScriptChartDirection;
begin
  Result := False;
  if Trim(S) = '' then
    Exit;
  for D := Low(TScriptChartDirection) to High(TScriptChartDirection) do
    if ScriptChartDirectionFromName(S, D) <> D then
      Exit(True);
end;

function ScriptChartRouteIsValid(const S: SystemString): Boolean;
var
  R: TScriptChartEdgeRoute;
begin
  Result := False;
  if Trim(S) = '' then
    Exit;
  for R := Low(TScriptChartEdgeRoute) to High(TScriptChartEdgeRoute) do
    if ScriptChartRouteFromName(S, R) <> R then
      Exit(True);
end;

function ScriptChartKindIsValid(const S: SystemString): Boolean;
var
  K: TScriptChartKind;
begin
  Result := False;
  if Trim(S) = '' then
    Exit;
  for K := Low(TScriptChartKind) to High(TScriptChartKind) do
    if ScriptChartKindFromName(S, K) <> K then
      Exit(True);
end;

function ScriptChartOrderingIsValid(const S: SystemString): Boolean;
var
  O: TScriptChartOrdering;
begin
  Result := False;
  if Trim(S) = '' then
    Exit;
  for O := Low(TScriptChartOrdering) to High(TScriptChartOrdering) do
    if ScriptChartOrderingFromName(S, O) <> O then
      Exit(True);
end;

{ ---------------------------------------------------------------------------- }
{ Colour parsing                                                               }
{ ---------------------------------------------------------------------------- }

function SCTryColor(const S: SystemString; out C: TDEColor): Boolean;
var
  T: SystemString;
begin
  T := Trim(S);
  Result := False;
  if T = '' then
    Exit;
  if T[1] = '#' then
  begin
    C := ChartColorHex(T);
    Exit(True);
  end;
  T := LowerCase(T);
  if T = 'black' then C := ChartColor(0, 0, 0, 1)
  else if T = 'white' then C := ChartColor(1, 1, 1, 1)
  else if T = 'red' then C := ChartColorHex('#E15759')
  else if T = 'green' then C := ChartColorHex('#59A14F')
  else if T = 'blue' then C := ChartColorHex('#4E79A7')
  else if T = 'orange' then C := ChartColorHex('#F28E2B')
  else if T = 'yellow' then C := ChartColorHex('#EDC948')
  else if T = 'gray' then C := ChartColorHex('#9CA3AF')
  else if T = 'grey' then C := ChartColorHex('#9CA3AF')
  else if T = 'transparent' then C := ChartColor(0, 0, 0, 0)
  else
    Exit(False);
  Result := True;
end;

{ ---------------------------------------------------------------------------- }
{ Geometry helpers                                                             }
{ ---------------------------------------------------------------------------- }

function SCPointOnRect(const R: TRectV2; const Toward: TVec2): TVec2;
var
  C, D: TVec2;
  HW, HH, TX, TY, T: Double;
begin
  C := ChartRectCentrePoint(R);
  D[0] := Toward[0] - C[0];
  D[1] := Toward[1] - C[1];
  HW := ChartRectWidth(R) * 0.5;
  HH := ChartRectHeight(R) * 0.5;
  if (Abs(D[0]) < ChartEpsilon) and (Abs(D[1]) < ChartEpsilon) then
    Exit(C);
  { Scale the direction until it touches whichever half plane is hit first. }
  if Abs(D[0]) > ChartEpsilon then
    TX := HW / Abs(D[0])
  else
    TX := 1.0E30;
  if Abs(D[1]) > ChartEpsilon then
    TY := HH / Abs(D[1])
  else
    TY := 1.0E30;
  T := Math.Min(TX, TY);
  Result[0] := C[0] + D[0] * T;
  Result[1] := C[1] + D[1] * T;
end;

function SCFacePoint(const R: TRectV2; const Face: TSCEdgeFace; const Offset: Double): TVec2;
var
  C: TVec2;
  MaxOffset, O: Double;
begin
  C := ChartRectCentrePoint(R);
  { Slots must stay on the face; a huge edge count is clamped instead of
    wrapping around a corner. }
  case Face of
    sefTop, sefBottom:
      begin
        MaxOffset := Math.Max(0, ChartRectWidth(R) * 0.5 - 8);
        O := EnsureRange(Offset, -MaxOffset, MaxOffset);
        Result[0] := C[0] + O;
        if Face = sefTop then
          Result[1] := R[0, 1]
        else
          Result[1] := R[1, 1];
      end;
  else
    begin
      MaxOffset := Math.Max(0, ChartRectHeight(R) * 0.5 - 8);
      O := EnsureRange(Offset, -MaxOffset, MaxOffset);
      Result[1] := C[1] + O;
      if Face = sefLeft then
        Result[0] := R[0, 0]
      else
        Result[0] := R[1, 0];
    end;
  end;
end;

function SCFaceNormal(const Face: TSCEdgeFace): TVec2;
begin
  case Face of
    sefTop: Result := ChartVec(0, -1);
    sefBottom: Result := ChartVec(0, 1);
    sefLeft: Result := ChartVec(-1, 0);
  else
    Result := ChartVec(1, 0);
  end;
end;

function SCSampleCubic(const P0, C1, C2, P1: TVec2; const Steps: Integer): TArrayVec2;
var
  i, N: Integer;
  T, U, A, B, C, D: Double;
begin
  N := Math.Max(4, Steps);
  SetLength(Result, N + 1);
  for i := 0 to N do
  begin
    T := i / N;
    U := 1 - T;
    A := U * U * U;
    B := 3 * U * U * T;
    C := 3 * U * T * T;
    D := T * T * T;
    Result[i][0] := P0[0] * A + C1[0] * B + C2[0] * C + P1[0] * D;
    Result[i][1] := P0[1] * A + C1[1] * B + C2[1] * C + P1[1] * D;
  end;
end;

function SCPolylineLength(const Pts: TArrayVec2): Double;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Length(Pts) - 2 do
    Result := Result + Sqrt(Sqr(Pts[i + 1, 0] - Pts[i, 0]) + Sqr(Pts[i + 1, 1] - Pts[i, 1]));
end;

function SCPointAtLength(const Pts: TArrayVec2; const Distance: Double): TVec2;
var
  i: Integer;
  Seg, Remain, F: Double;
begin
  if Length(Pts) = 0 then
    Exit(ChartVec(0, 0));
  if Length(Pts) = 1 then
    Exit(Pts[0]);
  Remain := Math.Max(0, Distance);
  for i := 0 to Length(Pts) - 2 do
  begin
    Seg := Sqrt(Sqr(Pts[i + 1, 0] - Pts[i, 0]) + Sqr(Pts[i + 1, 1] - Pts[i, 1]));
    if (Seg <= ChartEpsilon) then
      Continue;
    if Remain <= Seg then
    begin
      F := Remain / Seg;
      Result[0] := Pts[i, 0] + (Pts[i + 1, 0] - Pts[i, 0]) * F;
      Result[1] := Pts[i, 1] + (Pts[i + 1, 1] - Pts[i, 1]) * F;
      Exit;
    end;
    Remain := Remain - Seg;
  end;
  Result := Pts[High(Pts)];
end;

function SCRoundRectPoints(const R: TRectV2; const Radius: Double;
  const SegPerCorner: Integer): TArrayVec2;
var
  L, T, Rt, B, Rad, Cx, Cy, A: Double;
  i, N, Corner: Integer;
begin
  L := R[0, 0];
  T := R[0, 1];
  Rt := R[1, 0];
  B := R[1, 1];
  Rad := Math.Max(0, Math.Min(Radius, Math.Min(Rt - L, B - T) * 0.5));
  N := Math.Max(2, SegPerCorner);
  if Rad <= ChartEpsilon then
  begin
    SetLength(Result, 4);
    Result[0] := ChartVec(L, T);
    Result[1] := ChartVec(Rt, T);
    Result[2] := ChartVec(Rt, B);
    Result[3] := ChartVec(L, B);
    Exit;
  end;
  SetLength(Result, 4 * (N + 1));
  for Corner := 0 to 3 do
  begin
    case Corner of
      0: begin Cx := Rt - Rad; Cy := T + Rad; A := -Pi / 2; end;   { top-right }
      1: begin Cx := Rt - Rad; Cy := B - Rad; A := 0; end;         { bottom-right }
      2: begin Cx := L + Rad; Cy := B - Rad; A := Pi / 2; end;     { bottom-left }
      3: begin Cx := L + Rad; Cy := T + Rad; A := Pi; end;         { top-left }
    end;
    for i := 0 to N do
      Result[Corner * (N + 1) + i] := ChartVec(Cx + Cos(A + Pi / 2 * i / N) * Rad,
        Cy + Sin(A + Pi / 2 * i / N) * Rad);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Silhouette width at a vertical offset                                        }
{ ---------------------------------------------------------------------------- }

{ Radius of the elliptical cap of a cylinder node. Measurement, the band-width
  rule and the painter all call this, so a node cannot be sized for one cap and
  painted with another. }
function ScriptChartCylinderCap(const H, W: Double): Double;
begin
  Result := Math.Min(Math.Min(H * 0.20, W * 0.30), H * 0.5);
  if Result < 2 then
    Result := Math.Max(0, Math.Min(2, H * 0.5));
end;

{ Usable horizontal room of a node silhouette at Depth design pixels above or
  below its centre, for a candidate W x H box. This is the question the layout
  has to answer before it may place a label or a note band: a rectangle is W
  wide everywhere, a diamond is not, and a note painted at the bottom of a
  diamond would otherwise cross the outline.

  Depth is measured from the box centre, +Depth points down. The function
  mirrors the point sets DrawNodeShape builds, so width and paint cannot drift
  apart. A depth outside the box clamps to 0. }
function ScriptChartBandWidth(const Shape: TScriptChartNodeShape;
  const W, H, Depth, CornerRadius: Double): Double;
var
  T, R, Dy, Inset, Skew: Double;
begin
  Result := W;
  if (W <= 0) or (H <= 0) then
    Exit(0);
  T := Abs(Depth) / (H * 0.5);
  if T > 1 then
    Exit(0);
  case Shape of
    snsDiamond:
      { Rhombus: width shrinks linearly from W at the centre to 0 at a tip. }
      Result := W * (1 - T);
    snsCircle:
      { Ellipse with semiaxes W/2 and H/2. }
      Result := W * Sqrt(Math.Max(0, 1 - T * T));
    snsHexagon:
      begin
        { The clip at the left and right tips is Inset wide; the flat top and
          bottom edges keep W - 2*Inset, the middle holds the full W. }
        Inset := Math.Min(W * 0.12, H * 0.6);
        Result := W - 2 * Inset * (1 - T);
      end;
    snsParallelogram:
      begin
        { The slanted sides shift rather than taper, so every height loses the
          same Skew in width. }
        Skew := Math.Min(W * 0.18, 14);
        Result := W - Skew;
      end;
    snsRound, snsStadium:
      begin
        if Shape = snsStadium then
          R := Math.Min(W, H) * 0.5
        else
          R := Math.Min(CornerRadius, Math.Min(W, H) * 0.5);
        { Only the corner arcs narrow the box, and only past their start. }
        Dy := Abs(Depth) - (H * 0.5 - R);
        if Dy > 0 then
          Result := W - 2 * (R - Sqrt(Math.Max(0, R * R - Dy * Dy)));
      end;
    snsCylinder:
      begin
        { A cylinder is a rectangle plus two elliptical caps. The flat walls
          fill the middle; inside the caps the width follows the ellipse. }
        R := ScriptChartCylinderCap(H, W);
        Dy := Abs(Depth) - (H * 0.5 - R);
        if Dy > 0 then
          Result := W * Sqrt(Math.Max(0, 1 - Sqr(Dy / R)));
      end;
  end;
end;

{ ---------------------------------------------------------------------------- }
