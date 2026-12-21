{ ************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Parse                                          * }
{ * Included by Z.DrawEngine.ScriptChart.pas inside its implementation     * }
{ * part, in the same order as the original unit so that declaration order  * }
{ * still decides what a helper may call.                                   * }
{ * The script dialect: header, subgraph, note, statement and the parse loop. * }
{ ************************************************************************** }
{ Parsing                                                                      }
{ ---------------------------------------------------------------------------- }

function TScriptChart.ParseHeaderLine(const Line: SystemString): Boolean;
var
  P: Integer;
  W, D: SystemString;
  NewKind: TScriptChartKind;
  NewDir: TScriptChartDirection;
  UsedDir: Boolean;
begin
  P := 1;
  W := SCTokenAt(Line, P);
  if SameText(W, 'flowchart') or SameText(W, 'graph') then
    NewKind := sckFlowchart
  else if SameText(W, 'userflow') or SameText(W, 'user-flow') or
    SameText(W, 'user_flow') then
    NewKind := sckUserFlow
  else if SameText(W, 'block') or SameText(W, 'block-beta') or
    SameText(W, 'block_beta') then
    NewKind := sckBlock
  else
    Exit(False);

  NewDir := scdTopDown;
  UsedDir := False;
  repeat
    D := UpperCase(SCTokenAt(Line, P));
    if D = '' then
      Break;
    if (D = 'TD') or (D = 'TB') then
    begin
      NewDir := scdTopDown;
      UsedDir := True;
    end
    else if D = 'BT' then
    begin
      NewDir := scdBottomUp;
      UsedDir := True;
    end
    else if D = 'LR' then
    begin
      NewDir := scdLeftRight;
      UsedDir := True;
    end
    else if D = 'RL' then
    begin
      NewDir := scdRightLeft;
      UsedDir := True;
    end
    else
      AddWarning(0, Format('header token "%s" ignored', [D]));
  until False;

  FKind := NewKind;
  FKindUserSet := True;
  { Without SoA direction token the dialect default applies. Note that the
    field may still hold a default from a previous parse of a different
    dialect, so it must be reset here rather than only at ParseScript entry. }
  if not FDirectionUserSet then
  begin
    if UsedDir then
      FDirection := NewDir
    else if FKind = sckUserFlow then
      FDirection := scdLeftRight
    else
      FDirection := scdTopDown;
  end;
  if not FRouteUserSet then
  begin
    if FKind = sckBlock then
      FRoute := serElbow
    else
      FRoute := serCurve;
  end;
  case FKind of
    sckUserFlow: FDefaultShape := snsRound;
  else
    FDefaultShape := snsRect;
  end;
  Result := True;
end;

function TScriptChart.ParseSubgraphLine(const S: SystemString; const LineNo: Integer): Boolean;
var
  P: Integer;
  ID, Title, W: SystemString;
  G: TScriptChartGroup;
  N: Integer;
begin
  P := 1;
  W := SCTokenAt(S, P);
  if not SameText(W, 'subgraph') then
    Exit(False);

  while (P <= Length(S)) and (S[P] <= ' ') do
    Inc(P);
  ID := '';
  Title := '';
  if (P <= Length(S)) and (S[P] = '"') then
  begin
    Inc(P);
    while (P <= Length(S)) and (S[P] <> '"') do
    begin
      SCAddChar(ID, S[P]);
      Inc(P);
    end;
    if P <= Length(S) then
      Inc(P);
  end
  else
  begin
    while (P <= Length(S)) and (S[P] > ' ') and (S[P] <> '[') do
    begin
      SCAddChar(ID, S[P]);
      Inc(P);
    end;
  end;

  if Trim(ID) = '' then
  begin
    SetError(LineNo, 'subgraph without a name');
    Exit(False);
  end;

  { Optional [Title] or "Title" after the id. }
  while (P <= Length(S)) and (S[P] <= ' ') do
    Inc(P);
  if (P <= Length(S)) and (S[P] = '[') then
  begin
    Inc(P);
    while (P <= Length(S)) and (S[P] <> ']') do
    begin
      SCAddChar(Title, S[P]);
      Inc(P);
    end;
    if P <= Length(S) then
      Inc(P);
  end
  else if (P <= Length(S)) and (S[P] = '"') then
  begin
    Inc(P);
    while (P <= Length(S)) and (S[P] <> '"') do
    begin
      SCAddChar(Title, S[P]);
      Inc(P);
    end;
    if P <= Length(S) then
      Inc(P);
  end;

  Title := Trim(Title);
  if (Title <> '') and ((Title[1] = '"') or (Title[1] = '[')) then
    Title := Trim(Title);

  G := EnsureGroup(Trim(ID), Title);
  N := Length(FGroupStack);
  SetLength(FGroupStack, N + 1);
  FGroupStack[N] := G;
  FCurrentGroup := G;
  Result := True;
end;

{ Turns the escape sequence backslash-n into a real line break, so a note can
  hold several visual lines from a single statement. The buffer is preallocated:
  growing a string per character would convert the UTF-8 bytes (see SCAddChar). }
function SCExpandEscapes(const S: SystemString): SystemString;
var
  i, n: Integer;
begin
  SetLength(Result, Length(S) * 2 + 1);
  n := 0;
  i := 1;
  while i <= Length(S) do
  begin
    if (S[i] = BackSlash) and (i < Length(S)) then
    begin
      if S[i + 1] = 'n' then
      begin
        Inc(n);
        Result[n] := #10;
        Inc(i, 2);
        Continue;
      end;
      if S[i + 1] = 't' then
      begin
        Inc(n);
        Result[n] := ' ';
        Inc(n);
        Result[n] := ' ';
        Inc(i, 2);
        Continue;
      end;
    end;
    Inc(n);
    Result[n] := S[i];
    Inc(i);
  end;
  SetLength(Result, n);
{$IFDEF FPC}
  SetCodePage(RawByteString(Result), CP_UTF8, False);
{$ENDIF}
end;

function SCUnquote(const S: SystemString): SystemString;
begin
  Result := Trim(S);
  if (Length(Result) >= 2) and (Result[1] = '"') and
    (Result[Length(Result)] = '"') then
    Result := Trim(Copy(Result, 2, Length(Result) - 2));
  Result := SCExpandEscapes(Result);
end;

function TScriptChart.ParseNoteLine(const Line: SystemString; const LineNo: Integer;
  var ChartNote: SystemString): Boolean;
var
  P, Q: Integer;
  ID, Text, W, W2, Side: SystemString;
begin
  Result := True;
  P := 1;
  W := SCTokenAt(Line, P);
  if not SameText(W, 'note') then
    Exit(False);

  while (P <= Length(Line)) and (Line[P] <= ' ') do
    Inc(P);
  if P > Length(Line) then
  begin
    AddWarning(LineNo, '"note" without any text was ignored');
    Exit;
  end;

  if Line[P] = '"' then
  begin
    { "note "text"" attaches to the chart itself, not to a node. }
    Text := SCUnquote(Copy(Line, P, Length(Line)));
    if Trim(Text) = '' then
      AddWarning(LineNo, 'empty chart note was ignored')
    else if ChartNote = '' then
      ChartNote := Text
    else
      ChartNote := ChartNote + ' ' + Text;
    Exit;
  end;

  ID := '';
  while (P <= Length(Line)) and (Line[P] > ' ') do
  begin
    SCAddChar(ID, Line[P]);
    Inc(P);
  end;
  { "note left of A", "note right of A" and "note over A" put the text beside or
    above a node in mermaid's sequence notation. The offset itself is not part
    of the model, so the text is attached to the node and the ignored side is
    reported once. A side word that is not followed by "of" stays an id, which
    keeps "note left" meaning a node literally called left. }
  Side := '';
  Q := P;
  { Dispatching on the id token itself: "note right of A", "note left of A" and
    "note over A" name the side first. A guide word that is not followed by "of"
    stays an id, so "note left" still means a node literally called left. A
    colon after the id already ended it, which keeps "note right: text" meaning
    a node called right. }
  if Pos(':', ID) = 0 then
  begin
    W := LowerCase(ID);
    if (W = 'left') or (W = 'right') then
    begin
      W2 := LowerCase(SCTokenAt(Line, Q));
      if W2 = 'of' then
      begin
        Side := W;
        ID := '';
        P := Q;
      end;
    end
    else if W = 'over' then
    begin
      Side := W;
      ID := '';
    end;
  end;
  if ID = '' then
  begin
    while (P <= Length(Line)) and (Line[P] <= ' ') do
      Inc(P);
    while (P <= Length(Line)) and (Line[P] > ' ') do
    begin
      SCAddChar(ID, Line[P]);
      Inc(P);
    end;
  end;
  { "note A: text" is the mermaid spelling; the trailing colon is the separator,
    not part of the node id. }
  while (ID <> '') and ((ID[Length(ID)] = ':') or (ID[Length(ID)] = ',')) do
    ID := Copy(ID, 1, Length(ID) - 1);
  if Pos(',', ID) > 0 then
  begin
    AddWarning(LineNo, Format('note spans several nodes: only "%s" got the text',
      [Copy(ID, 1, Pos(',', ID) - 1)]));
    ID := Copy(ID, 1, Pos(',', ID) - 1);
  end;
  while (P <= Length(Line)) and (Line[P] <= ' ') do
    Inc(P);
  Text := SCUnquote(Copy(Line, P, Length(Line)));
  if (Text <> '') and (Text[1] = ':') then
    Text := SCUnquote(Copy(Text, 2, Length(Text)));
  if Trim(Text) = '' then
  begin
    AddWarning(LineNo, Format('note for "%s" has no text and was ignored', [ID]));
    Exit;
  end;
  if Side <> '' then
    AddWarning(LineNo, Format('note side "%s" is not modelled: the text was ' +
      'attached to node "%s" instead', [Side, ID]));
  { Queued: the node may be declared further down the script. }
  FPendingNotes.Add(ID + #1 + Text);
end;

{ Node, edge and group texts are HTML fragments in real answers, so every text
  field that came from the script is normalised once, after the whole script
  parsed. Doing it here instead of at each assignment keeps the five arrow forms
  and the two label forms in agreement. }
procedure TScriptChart.NormalizeAllLabels;
var
  i: Integer;
begin
  for i := 0 to High(FNodes) do
  begin
    FNodes[i].LabelText := Trim(SCNormalizeLabelText(FNodes[i].LabelText));
    FNodes[i].NoteText := Trim(SCNormalizeLabelText(FNodes[i].NoteText));
  end;
  for i := 0 to High(FEdges) do
    FEdges[i].LabelText := Trim(SCNormalizeLabelText(FEdges[i].LabelText));
  for i := 0 to High(FGroups) do
    FGroups[i].Title := Trim(SCNormalizeLabelText(FGroups[i].Title));
end;

procedure TScriptChart.ApplyPendingNotes;
var
  i, Q: Integer;
  S, ID, Text: SystemString;
  N: TScriptChartNode;
begin
  for i := 0 to FPendingNotes.Count - 1 do
  begin
    S := FPendingNotes[i];
    Q := Pos(#1, S);
    if Q = 0 then
      Continue;
    ID := Copy(S, 1, Q - 1);
    Text := Copy(S, Q + 1, Length(S) - Q);
    N := FindNode(ID);
    if N = nil then
    begin
      AddWarning(0, Format('note for unknown node "%s" was ignored', [ID]));
      Continue;
    end;
    if Trim(N.NoteText) = '' then
      N.NoteText := Text
    else
      N.NoteText := N.NoteText + #10 + Text;
    N.NoteExplicit := True;
  end;
  FPendingNotes.Clear;
end;

{ Scans one arrow at S[P..]. Handles the three mermaid arrow families:
    --  solid,   ==  thick,   -.  dotted
  with an optional label written either inside the arrow (-- text -->) or in
  a following |text| block (handled by ParseStatement).
  Returns False when the text at P is not an arrow at all. }
function TScriptChart.ParseStatement(const S: SystemString; const LineNo: Integer): Boolean;

var
  P: Integer;
  Sources, Targets: TScriptChartNodeArray;
  A: TScriptArrowInfo;
  i, j: Integer;

  procedure SkipSpace;
  begin
    while (P <= Length(S)) and (S[P] <= ' ') do
      Inc(P);
  end;

  function ReadArrow(out A: TScriptArrowInfo): Boolean;
  var
    Q, Q2: Integer;
  begin
    A.Style := sesSolid;
    A.HasArrow := True;
    A.Bidirectional := False;
    A.LabelText := '';
    Result := False;

    { Bidirectional forms first: they share the '<' prefix. }
    if Copy(S, P, 4) = '<-->' then
    begin
      A.Bidirectional := True;
      Inc(P, 4);
      Exit(True);
    end;
    if Copy(S, P, 3) = '<--' then
    begin
      Q := PosEx('-->', S, P + 3);
      if Q > 0 then
      begin
        A.LabelText := Trim(Copy(S, P + 3, Q - (P + 3)));
        A.Bidirectional := True;
        P := Q + 3;
        Exit(True);
      end;
    end;

    { Thick family. }
    if Copy(S, P, 3) = '==>' then
    begin
      A.Style := sesThick;
      Inc(P, 3);
      Exit(True);
    end;
    if Copy(S, P, 3) = '===' then
    begin
      A.Style := sesThick;
      A.HasArrow := False;
      Inc(P, 3);
      Exit(True);
    end;
    if Copy(S, P, 2) = '==' then
    begin
      Q := PosEx('==>', S, P + 2);
      if Q > 0 then
      begin
        A.Style := sesThick;
        A.LabelText := Trim(Copy(S, P + 2, Q - (P + 2)));
        P := Q + 3;
        Exit(True);
      end;
    end;

    { Dotted family. }
    if Copy(S, P, 4) = '-.->' then
    begin
      A.Style := sesDotted;
      Inc(P, 4);
      Exit(True);
    end;
    { Dotted open / cross ends first: "-.-o" starts with "-.-", so the plain
      three character form below would otherwise swallow it. }
    if (Copy(S, P, 4) = '-.-o') or (Copy(S, P, 4) = '-.-x') then
    begin
      A.Style := sesDotted;
      A.HasArrow := False;
      Inc(P, 4);
      Exit(True);
    end;
    if Copy(S, P, 3) = '-.-' then
    begin
      A.Style := sesDotted;
      A.HasArrow := False;
      Inc(P, 3);
      Exit(True);
    end;
    if Copy(S, P, 2) = '-.' then
    begin
      Q := PosEx('.->', S, P + 2);
      if Q > 0 then
      begin
        A.Style := sesDotted;
        A.LabelText := Trim(Copy(S, P + 2, Q - (P + 2)));
        P := Q + 3;
        Exit(True);
      end;
    end;

    { Solid family. Longest terminators are tested first so '-->' is not
      mistaken for the '--' label prefix. }
    if Copy(S, P, 3) = '-->' then
    begin
      Inc(P, 3);
      Exit(True);
    end;
    if Copy(S, P, 3) = '---' then
    begin
      A.HasArrow := False;
      Inc(P, 3);
      Exit(True);
    end;
    { Mermaid's open and cross ends: "A --o B" ends in a circle, "A --x B" in a
      cross. Neither carries an arrow head, so they map to an undirected link;
      the renderer draws the line and nothing else. Tested before the generic
      "--" label branch, which would otherwise read "o B" as the label. }
    if (Copy(S, P, 3) = '--o') or (Copy(S, P, 3) = '--x') then
    begin
      A.HasArrow := False;
      Inc(P, 3);
      Exit(True);
    end;
    if Copy(S, P, 2) = '--' then
    begin
      Q := PosEx('-->', S, P + 2);
      Q2 := PosEx('---', S, P + 2);
      if (Q2 > 0) and ((Q = 0) or (Q2 < Q)) then
      begin
        A.LabelText := Trim(Copy(S, P + 2, Q2 - (P + 2)));
        A.HasArrow := False;
        P := Q2 + 3;
        Exit(True);
      end;
      if Q > 0 then
      begin
        A.LabelText := Trim(Copy(S, P + 2, Q - (P + 2)));
        P := Q + 3;
        Exit(True);
      end;
    end;
  end;

  { Mermaid 11 can write a node as id followed by an at-sign and a brace block
    holding key-value pairs. The attribute names are close to the shape words
    used by the data table, but not identical, so they get their own mapping.
    False means the name is not known; the caller keeps the default silhouette
    and reports it. }
  function AttrShape(const AName: SystemString;
    out AShape: TScriptChartNodeShape): Boolean;
  var
    K: SystemString;
  begin
    K := LowerCase(Trim(AName));
    Result := True;
    if (K = 'rect') or (K = 'rectangle') or (K = 'proc') or (K = 'process') then
      AShape := snsRect
    else if (K = 'rounded') or (K = 'round') or (K = 'event') then
      AShape := snsRound
    else if (K = 'stadium') or (K = 'pill') or (K = 'terminal') then
      AShape := snsStadium
    else if (K = 'circle') or (K = 'circ') then
      AShape := snsCircle
    else if (K = 'diamond') or (K = 'decision') or (K = 'question') or
      (K = 'dq') then
      AShape := snsDiamond
    else if (K = 'hexagon') or (K = 'prepare') then
      AShape := snsHexagon
    else if (K = 'lean-r') or (K = 'lean-l') or (K = 'parallelogram') or
      (K = 'in-out') or (K = 'io') then
      AShape := snsParallelogram
    else if (K = 'subroutine') or (K = 'framed') or (K = 'subproc') or
      (K = 'fr-rect') then
      AShape := snsSubroutine
    else if (K = 'cyl') or (K = 'cylinder') or (K = 'database') or (K = 'db') or
      (K = 'disk') then
      AShape := snsCylinder
    else if (K = 'doc') or (K = 'document') or (K = 'text') then
      AShape := snsRect
    else
      Result := False;
  end;

  function ReadNodeRef(out N: TScriptChartNode): Boolean;
  var
    ID, Open, CloseTok, Raw: SystemString;
    Ch: Char;
    IsShapeAt, ApproxShape: Boolean;
    Q: Integer;
    Key, AttrValue, IgnoredKeys: SystemString;
    AttrKind: TScriptChartNodeShape;
  begin
    N := nil;
    SkipSpace;
    ID := '';
    while P <= Length(S) do
    begin
      Ch := S[P];
      if (Ch = ' ') or (Ch = #9) or (Ch = '[') or (Ch = '(') or (Ch = '{') or
        (Ch = ']') or (Ch = ')') or (Ch = '}') or (Ch = '&') or (Ch = ';') or
        (Ch = '|') or (Ch = '"') or (Ch = '<') or (Ch = '>') or (Ch = '@') then
        Break;
      { Stop before an arrow that starts with '-' or '='. }
      if (Ch = '-') and (P < Length(S)) and
        ((S[P + 1] = '-') or (S[P + 1] = '.') or (S[P + 1] = '>')) then
        Break;
      if (Ch = '=') and (P < Length(S)) and (S[P + 1] = '=') then
        Break;
      SCAddChar(ID, Ch);
      Inc(P);
    end;
    if Trim(ID) = '' then
      Exit(False);

    N := EnsureNode(Trim(ID));
    SkipSpace;

    { Attribute form: an at-sign followed by a brace block, as in
      id at-sign brace, keys shape and label. Only those two change the
      picture; icon/class/style/pos are reported once and dropped. }
    if (P <= Length(S)) and (S[P] = '@') and (P < Length(S)) and
      (S[P + 1] = '{') then
    begin
      Inc(P, 2);
      IgnoredKeys := '';
      while (P <= Length(S)) and (S[P] <> '}') do
      begin
        { Key: everything up to ':' with spaces removed. }
        Key := '';
        while (P <= Length(S)) and (S[P] <> ':') and (S[P] <> '}') and
          (S[P] <> ',') do
        begin
          if (S[P] <> ' ') and (S[P] <> #9) then
            SCAddChar(Key, S[P]);
          Inc(P);
        end;
        if (P > Length(S)) or (S[P] = '}') then
          Break;
        if S[P] = ',' then
        begin
          Inc(P);
          Continue;
        end;
        Inc(P);
        { A value in double quotes keeps its spaces; a bare value ends at a
          comma or at the closing brace. }
        SkipSpace;
        AttrValue := '';
        if (P <= Length(S)) and (S[P] = '"') then
        begin
          Inc(P);
          while P <= Length(S) do
          begin
            if (S[P] = '"') and (P < Length(S)) and (S[P + 1] = '"') then
            begin
              SCAddChar(AttrValue, '"');
              Inc(P, 2);
              Continue;
            end;
            if S[P] = '"' then
              Break;
            SCAddChar(AttrValue, S[P]);
            Inc(P);
          end;
          if P > Length(S) then
          begin
            SetError(LineNo, Format('node "%s": unterminated quoted value in the ' +
              'attribute block', [N.ID]));
            Exit(False);
          end;
          Inc(P);
        end
        else
        begin
          while (P <= Length(S)) and (S[P] <> ',') and (S[P] <> '}') do
          begin
            SCAddChar(AttrValue, S[P]);
            Inc(P);
          end;
          AttrValue := Trim(AttrValue);
        end;

        if LowerCase(Key) = 'shape' then
        begin
          if AttrShape(AttrValue, AttrKind) then
          begin
            N.Shape := AttrKind;
            N.ShapeExplicit := True;
            { The model has no wavy-bottom document box and no torn-edge
              document, so those names fall back to a plain rectangle. }
            if (LowerCase(AttrValue) = 'doc') or
              (LowerCase(AttrValue) = 'document') or
              (LowerCase(AttrValue) = 'text') then
              AddWarning(LineNo, Format('node "%s": shape "%s" is drawn as a ' +
                'rectangle, the model has no document silhouette',
                [N.ID, AttrValue]));
          end
          else
            AddWarning(LineNo, Format('node "%s": unknown attribute shape "%s", ' +
              'a rectangle is drawn', [N.ID, AttrValue]));
        end
        else if LowerCase(Key) = 'label' then
        begin
          if AttrValue <> '' then
          begin
            N.LabelText := AttrValue;
            N.LabelExplicit := True;
          end;
        end
        else if Key <> '' then
        begin
          if IgnoredKeys <> '' then
            SCAppendText(IgnoredKeys, ', ');
          SCAppendText(IgnoredKeys, Key);
        end;
        SkipSpace;
        if (P <= Length(S)) and (S[P] = ',') then
          Inc(P);
      end;
      if (P > Length(S)) or (S[P] <> '}') then
      begin
        SetError(LineNo, Format('node "%s": unterminated attribute block', [N.ID]));
        Exit(False);
      end;
      Inc(P);
      if IgnoredKeys <> '' then
        AddWarning(LineNo, Format('node "%s": attribute(s) %s are not supported ' +
          'and were ignored', [N.ID, IgnoredKeys]));
      Exit(True);
    end;

    IsShapeAt := (P <= Length(S)) and ((S[P] = '[') or (S[P] = '(') or
      (S[P] = '{') or (S[P] = '>'));
    if not IsShapeAt then
      Exit(True);

    { Shape and label. Quoted labels may contain closing brackets. }
    ApproxShape := False;
    case S[P] of
      '(':
        begin
          if Copy(S, P, 2) = '((' then
          begin
            N.Shape := snsCircle;
            Open := '((';
            CloseTok := '))';
          end
          else if Copy(S, P, 2) = '([' then
          begin
            N.Shape := snsStadium;
            Open := '([';
            CloseTok := '])';
          end
          else
          begin
            N.Shape := snsRound;
            Open := '(';
            CloseTok := ')';
          end;
        end;
      '[':
        begin
          if Copy(S, P, 2) = '[[' then
          begin
            N.Shape := snsSubroutine;
            Open := '[[';
            CloseTok := ']]';
          end
          else if Copy(S, P, 2) = '[(' then
          begin
            { Mermaid's database form: [(storage)]. Without this branch the
              parentheses would leak into the label as literal text. }
            N.Shape := snsCylinder;
            Open := '[(';
            CloseTok := ')]';
          end
          else if Copy(S, P, 2) = '[/' then
          begin
            N.Shape := snsParallelogram;
            Open := '[/';
            CloseTok := '/]';
          end
          else if Copy(S, P, 2) = '[' + BackSlash then
          begin
            N.Shape := snsParallelogram;
            Open := '[' + BackSlash;
            CloseTok := BackSlash + ']';
          end
          else
          begin
            N.Shape := snsRect;
            Open := '[';
            CloseTok := ']';
          end;
        end;
      '{':
        begin
          if Copy(S, P, 2) = '{{' then
          begin
            N.Shape := snsHexagon;
            Open := '{{';
            CloseTok := '}}';
          end
          else
          begin
            N.Shape := snsDiamond;
            Open := '{';
            CloseTok := '}';
          end;
        end;
      '>':
        begin
          { Mermaid's flag/asymmetric box, written >label]. There is no flag
            silhouette in the model, so the parallelogram stands in for it and
            the substitution is reported rather than hidden. }
          N.Shape := snsParallelogram;
          Open := '>';
          CloseTok := ']';
          ApproxShape := True;
        end;
    else
      Exit(True);
    end;

    N.ShapeExplicit := True;
    Inc(P, Length(Open));
    Raw := '';
    if (P <= Length(S)) and (S[P] = '"') then
    begin
      Inc(P);
      while P <= Length(S) do
      begin
        { Mermaid escapes a double quote inside a quoted label by doubling it,
          so A["say ""hi"""] means the label say "hi". }
        if (S[P] = '"') and (P < Length(S)) and (S[P + 1] = '"') then
        begin
          SCAddChar(Raw, '"');
          Inc(P, 2);
          Continue;
        end;
        if S[P] = '"' then
          Break;
        SCAddChar(Raw, S[P]);
        Inc(P);
      end;
      if P > Length(S) then
      begin
        SetError(LineNo, Format('node "%s": unterminated quoted label', [N.ID]));
        Exit(False);
      end;
      Inc(P);
      if Copy(S, P, Length(CloseTok)) <> CloseTok then
      begin
        SetError(LineNo, Format('node "%s": missing "%s" after quoted label', [N.ID, CloseTok]));
        Exit(False);
      end;
      Inc(P, Length(CloseTok));
    end
    else
    begin
      Q := PosEx(CloseTok, S, P);
      if Q = 0 then
      begin
        SetError(LineNo, Format('node "%s": missing "%s"', [N.ID, CloseTok]));
        Exit(False);
      end;
      Raw := Copy(S, P, Q - P);
      P := Q + Length(CloseTok);
    end;
    N.LabelText := Trim(Raw);
    N.LabelExplicit := N.LabelText <> '';
    { Empty brackets ("id[]") mean "inherit label and shape from the data
      table". A plain rectangle is the default silhouette, so only a
      distinctive bracket form (diamond, circle, ...) pins the shape against
      the table. }
    N.ShapeExplicit := N.Shape <> snsRect;
    if ApproxShape then
      AddWarning(LineNo, Format('node "%s": the flag box is drawn as a ' +
        'parallelogram, which is the nearest silhouette the model has', [N.ID]));
    Result := True;
  end;

  function ReadNodeGroup(out Arr: TScriptChartNodeArray): Boolean;
  var
    N: TScriptChartNode;
    Cnt: Integer;
    More: Boolean;
  begin
    SetLength(Arr, 0);
    Result := False;
    repeat
      if not ReadNodeRef(N) then
        Exit(False);
      Cnt := Length(Arr);
      SetLength(Arr, Cnt + 1);
      Arr[Cnt] := N;
      SkipSpace;
      More := (P <= Length(S)) and (S[P] = '&');
      if More then
        Inc(P);
    until not More;
    Result := True;
  end;

  function ReadEdgeLabelBlock(var Txt: SystemString): Boolean;
  var
    Q: Integer;
  begin
    { A var parameter, not out: FPC zero-initialises out parameters, which
      would erase the label already captured from "-- text -->". Only a real
      |...| block replaces it. }
    Result := False;
    if (P > Length(S)) or (S[P] <> '|') then
      Exit;
    Q := PosEx('|', S, P + 1);
    if Q = 0 then
    begin
      SetError(LineNo, 'unterminated |edge label|');
      Exit;
    end;
    Txt := SCUnquoteLabel(Copy(S, P + 1, Q - (P + 1)));
    P := Q + 1;
    Result := True;
  end;

begin
  P := 1;
  SkipSpace;
  if P > Length(S) then
    Exit(True);

  if not ReadNodeGroup(Sources) then
  begin
    SetError(LineNo, Format('cannot read a node near column %d', [P]));
    Exit(False);
  end;

  while True do
  begin
    SkipSpace;
    if P > Length(S) then
      Break;
    if not ReadArrow(A) then
    begin
      SetError(LineNo, Format('expected an arrow near column %d', [P]));
      Exit(False);
    end;
    SkipSpace;
    if ReadEdgeLabelBlock(A.LabelText) then
      SkipSpace;
    if not ReadNodeGroup(Targets) then
    begin
      SetError(LineNo, Format('expected a target node near column %d', [P]));
      Exit(False);
    end;
    for i := 0 to High(Sources) do
      for j := 0 to High(Targets) do
        AddEdge(Sources[i], Targets[j], A.Style, A.HasArrow, A.Bidirectional, A.LabelText);
    Sources := Targets;
  end;
  Result := True;
end;

function TScriptChart.ParseScript: Boolean;
var
  Lines: TCore_StringList;
  Raw, Line: SystemString;
  i, LineNo, P, StartPos: Integer;
  W: SystemString;
  HeaderSeen: Boolean;
  { A header is only legal before the first statement. Without this flag a
    header written halfway down the script would silently re-pick the dialect
    and the direction, which is exactly what the diagnostic below forbids. }
  SawStatement: Boolean;
  G: TScriptChartGroup;
  ChartNote: SystemString;
  { Statement splitting: one source line may hold several ';' separated
    statements, which is how compact generated diagrams are written. }
  Stmt, D: SystemString;
  Ch: Char;
  k, Nesting, StmtStart: Integer;
  InQuote, StmtOk: Boolean;
begin
  Result := False;
  ClearGraph;
  FLastError := '';
  FWarningList.Clear;
  FClipped := False;
  FContentBounds := ChartRect(0, 0, 0, 0);
  { A chart caption written by the script is regenerated on every parse; one
    set through the property survives scripts that do not mention it. }
  if FChartNoteFromScript then
    FChartNote := '';
  FChartNoteFromScript := False;
  ChartNote := '';

  { Defaults that the dialect implies, before any header is read. }
  case FKind of
    sckUserFlow:
      begin
        if not FDirectionUserSet then
          FDirection := scdLeftRight;
        if not FRouteUserSet then
          FRoute := serCurve;
        FDefaultShape := snsRound;
      end;
    sckBlock:
      begin
        if not FDirectionUserSet then
          FDirection := scdTopDown;
        if not FRouteUserSet then
          FRoute := serElbow;
        FDefaultShape := snsRect;
      end;
  else
    begin
      if not FDirectionUserSet then
        FDirection := scdTopDown;
      if not FRouteUserSet then
        FRoute := serCurve;
      FDefaultShape := snsRect;
    end;
  end;

  Lines := TCore_StringList.Create;
  try
    Raw := FScript;
    { Manual line split keeps line numbers stable for CRLF and LF alike. }
    StartPos := 1;
    i := 1;
    while i <= Length(Raw) + 1 do
    begin
      if (i > Length(Raw)) or (Raw[i] = #10) then
      begin
        Line := Copy(Raw, StartPos, i - StartPos);
        StartPos := i + 1;
        if (Line <> '') and (Line[Length(Line)] = #13) then
          Delete(Line, Length(Line), 1);
        Lines.Add(Line);
      end;
      Inc(i);
    end;

    HeaderSeen := False;
    SawStatement := False;
    for LineNo := 0 to Lines.Count - 1 do
    begin
      Line := Trim(SCStripComment(Lines[LineNo]));
      if Line = '' then
        Continue;

      if (not HeaderSeen) and (not SawStatement) then
      begin
        if ParseHeaderLine(Line) then
        begin
          HeaderSeen := True;
          Continue;
        end;
        { A script without a header is legal: the kind defaults stand. }
      end;

      P := 1;
      W := LowerCase(SCTokenAt(Line, P));
      if (W = 'flowchart') or (W = 'graph') or (W = 'block') or (W = 'block-beta') or
        (W = 'block_beta') or (W = 'userflow') or (W = 'user-flow') or
        (W = 'user_flow') then
      begin
        SetError(LineNo + 1, 'the diagram header must be the first statement');
      end
      else if W = 'subgraph' then
      begin
        if not ParseSubgraphLine(Line, LineNo + 1) then
          Break;
      end
      else if W = 'end' then
      begin
        if Length(FGroupStack) = 0 then
          AddWarning(LineNo + 1, '"end" without an open subgraph')
        else
        begin
          SetLength(FGroupStack, Length(FGroupStack) - 1);
          if Length(FGroupStack) > 0 then
            FCurrentGroup := FGroupStack[High(FGroupStack)]
          else
            FCurrentGroup := nil;
        end;
      end
      else if W = 'columns' then
        AddWarning(LineNo + 1, 'the "columns" grid directive is not supported; layered placement is used')
      else if (W = 'classdef') or (W = 'class') or (W = 'style') or (W = 'linkstyle') then
        AddWarning(LineNo + 1, Format('"%s" styling is not supported; use the data table', [W]))
      else if (W = 'click') or (W = 'acctitle') or (W = 'accdescr') or (W = 'title') then
        AddWarning(LineNo + 1, Format('"%s" is not supported and was ignored', [W]))
      else if W = 'note' then
      begin
        if not ParseNoteLine(Line, LineNo + 1, ChartNote) then
          Break;
      end
      else if W = 'direction' then
      begin
        { "direction LR" is legal Mermaid inside a subgraph and after the header.
          This model keeps a single direction for the whole chart, so a per
          group one is reported instead of silently reshaping the group. }
        D := UpperCase(Trim(Copy(Line, P, MaxInt)));
        if FCurrentGroup <> nil then
          AddWarning(LineNo + 1, 'per-subgraph "direction" is ignored: the chart keeps one direction')
        else if not ScriptChartDirectionIsValid(D) then
          AddWarning(LineNo + 1, Format('unknown direction "%s" in a direction statement', [D]))
        else if not FDirectionUserSet then
          FDirection := ScriptChartDirectionFromName(D, FDirection);
      end
      else
      begin
        { One line may hold several ';' separated statements. A ';' inside
          brackets or inside a quoted label belongs to the label, so the split
          tracks nesting and quote state; a doubled quote ("") inside a quoted
          label is an escaped quote, not the end of the label. }
        StmtStart := 1;
        Nesting := 0;
        InQuote := False;
        StmtOk := True;
        k := 1;
        while k <= Length(Line) do
        begin
          Ch := Line[k];
          if InQuote then
          begin
            if (Ch = '"') and (k < Length(Line)) and (Line[k + 1] = '"') then
              Inc(k)
            else if Ch = '"' then
              InQuote := False;
          end
          else
            case Ch of
              '"':
                InQuote := True;
              '[', '(', '{':
                Inc(Nesting);
              ']', ')', '}':
                if Nesting > 0 then
                  Dec(Nesting);
              ';':
                if Nesting = 0 then
                begin
                  Stmt := Trim(Copy(Line, StmtStart, k - StmtStart));
                  if Stmt <> '' then
                    StmtOk := ParseStatement(Stmt, LineNo + 1);
                  StmtStart := k + 1;
                end;
            end;
          if not StmtOk then
            Break;
          Inc(k);
        end;
        if not StmtOk then
          Break;
        Stmt := Trim(Copy(Line, StmtStart, MaxInt));
        if Stmt <> '' then
          if not ParseStatement(Stmt, LineNo + 1) then
            Break;
      end;

      SawStatement := True;
      if FLastError <> '' then
        Break;
    end;

    if FLastError = '' then
    begin
      if Length(FGroupStack) > 0 then
        AddWarning(0, Format('%d subgraph(s) were not closed with "end"', [Length(FGroupStack)]));
      for i := 0 to High(FGroups) do
      begin
        G := FGroups[i];
        if G.Parent <> nil then
          G.Depth := G.Parent.Depth + 1;
      end;
      ApplyPendingNotes;
      NormalizeAllLabels;
      if Trim(ChartNote) <> '' then
      begin
        FChartNote := ChartNote;
        FChartNoteFromScript := True;
      end;
      ApplyDataBinding;
    end;
  finally
    Lines.Free;
  end;

  Result := FLastError = '';
end;

{ ---------------------------------------------------------------------------- }

