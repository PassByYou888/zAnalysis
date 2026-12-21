{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Data                                                  * }
{ * Column oriented data table used by every chart.                          * }
{ *                                                                           * }
{ * A table owns named columns; a column is either numeric or textual.         * }
{ * Series bind to columns by name, which is what lets a caller "hand over     * }
{ * data columns, pick a chart type and set parameters".                       * }
{ *                                                                           * }
{ * CSV import is deliberately self contained: no dependency on the rest of    * }
{ * the Z data stack, deterministic number parsing (dot decimal separator)     * }
{ * and quoted-field support.                                                  * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Data;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine.Chart.Base;

type
  TChartColumnKind = (cckNumber, cckText);

  TChartColumn = class(TCore_Object_Intermediate)
  private
    FName: SystemString;
    FKind: TChartColumnKind;
    FNumbers: array of Double;
    FTexts: array of SystemString;
    FHasValue: array of Boolean;
    FRowCount: Integer;
    function GetNumber(const Row: Integer): Double;
    function GetText(const Row: Integer): SystemString;
  public
    constructor Create(const AName: SystemString; const AKind: TChartColumnKind); virtual;

    property Name: SystemString read FName;
    property Kind: TChartColumnKind read FKind;
    property RowCount: Integer read FRowCount;

    procedure Clear;
    procedure SetRowCount(const Value: Integer);
    procedure SetNumber(const Row: Integer; const Value: Double);
    procedure SetText(const Row: Integer; const Value: SystemString);
    function HasValue(const Row: Integer): Boolean;
    { Returns the value as a number; textual values are parsed on demand. }
    property Numbers[const Row: Integer]: Double read GetNumber;
    { Returns the value as text; numeric values are formatted on demand. }
    property Texts[const Row: Integer]: SystemString read GetText;
  end;

  TChartDataTable = class(TCore_Object_Intermediate)
  private
    FColumns: array of TChartColumn;
    FRowCount: Integer;
    function GetColumnCount: Integer;
    function GetColumnByIndex(const Index: Integer): TChartColumn;
    function GetColumnByName(const AName: SystemString): TChartColumn;
  protected
    procedure SetRowCount(const Value: Integer);
  public
    constructor Create; virtual;
    destructor Destroy; override;

    procedure Clear;

    { Adds a column. An existing column with the same name (case insensitive)
      is returned instead of creating a duplicate. }
    function AddColumn(const AName: SystemString;
      const AKind: TChartColumnKind = cckNumber): TChartColumn;
    function FindColumn(const AName: SystemString): TChartColumn;
    function IndexOfColumn(const AName: SystemString): Integer;
    function EnsureColumn(const AName: SystemString;
      const AKind: TChartColumnKind = cckNumber): TChartColumn;

    property ColumnCount: Integer read GetColumnCount;
    property Columns[const Index: Integer]: TChartColumn read GetColumnByIndex;
    property Column[const AName: SystemString]: TChartColumn read GetColumnByName;
    property RowCount: Integer read FRowCount write SetRowCount;

    { Appends an empty row and returns its index. }
    function AddRow: Integer;
    procedure SetNumber(const ColumnName: SystemString; const Row: Integer; const Value: Double);
    procedure SetText(const ColumnName: SystemString; const Row: Integer; const Value: SystemString);
    function GetNumber(const ColumnName: SystemString; const Row: Integer;
      const Default: Double = 0): Double;
    function GetText(const ColumnName: SystemString; const Row: Integer): SystemString;

    { CSV import. DelimiterChar = #0 means "auto detect" (comma, semicolon or
      tab, whichever occurs most often in the header line). }
    function LoadCSVFile(const FileName: SystemString;
      const DelimiterChar: Char = #0): Boolean;
    function LoadCSVText(const Text: SystemString;
      const DelimiterChar: Char = #0): Boolean;

    { Compact textual dump used by diagnostics. }
    function ToText: SystemString;
  end;

{ Parses one CSV record. Handles quoted fields and doubled quotes. }
function ChartParseCSVLine(const Line: SystemString; const Delimiter: Char): TChartStringArray;
function ChartGuessDelimiter(const HeaderLine: SystemString): Char;

implementation

{ ---------------------------------------------------------------------------- }
{ TChartColumn                                                                 }
{ ---------------------------------------------------------------------------- }

constructor TChartColumn.Create(const AName: SystemString; const AKind: TChartColumnKind);
begin
  inherited Create;
  FName := AName;
  FKind := AKind;
  FRowCount := 0;
end;

procedure TChartColumn.Clear;
begin
  FRowCount := 0;
  SetLength(FNumbers, 0);
  SetLength(FTexts, 0);
  SetLength(FHasValue, 0);
end;

procedure TChartColumn.SetRowCount(const Value: Integer);
var
  N: Integer;
begin
  if Value < 0 then
    Exit;
  N := FRowCount;
  if Value = N then
    Exit;
  SetLength(FNumbers, Value);
  SetLength(FTexts, Value);
  SetLength(FHasValue, Value);
  if Value > N then
  begin
    { New cells start as "no value" so charts can distinguish an explicit zero
      from a missing sample. }
    FillChar(FHasValue[N], (Value - N) * SizeOf(Boolean), 0);
  end;
  FRowCount := Value;
end;

procedure TChartColumn.SetNumber(const Row: Integer; const Value: Double);
begin
  if Row < 0 then
    Exit;
  if Row >= FRowCount then
    SetRowCount(Row + 1);
  FNumbers[Row] := Value;
  FHasValue[Row] := True;
end;

procedure TChartColumn.SetText(const Row: Integer; const Value: SystemString);
var
  V: Double;
begin
  if Row < 0 then
    Exit;
  if Row >= FRowCount then
    SetRowCount(Row + 1);
  FTexts[Row] := Value;
  FHasValue[Row] := True;
  { A textual value that parses as a number is also stored numerically, so a
    "text" column created by CSV auto detection can still feed a numeric
    series without an extra conversion pass. }
  if ChartTryStrToFloat(Value, V) then
    FNumbers[Row] := V
  else if (Value <> '') and (FKind = cckNumber) then
  begin
    { The column was created as numeric but now receives a non-numeric label.
      Keeping the numeric kind would make GetText report a formatted zero and
      would feed a meaningless value to a numeric axis, so promote the whole
      column to text. Rows already stored keep their numeric value, and
      GetText falls back to formatting it. }
    FKind := cckText;
  end;
end;

function TChartColumn.HasValue(const Row: Integer): Boolean;
begin
  Result := (Row >= 0) and (Row < FRowCount) and FHasValue[Row];
end;

function TChartColumn.GetNumber(const Row: Integer): Double;
begin
  if (Row < 0) or (Row >= FRowCount) then
    Exit(0);
  if FHasValue[Row] then
  begin
    if FKind = cckNumber then
      Exit(FNumbers[Row]);
    if FTexts[Row] <> '' then
    begin
      if ChartTryStrToFloat(FTexts[Row], FNumbers[Row]) then
        Exit(FNumbers[Row]);
      Exit(0);
    end;
    Result := FNumbers[Row];
  end
  else
    Result := 0;
end;

function TChartColumn.GetText(const Row: Integer): SystemString;
begin
  if (Row < 0) or (Row >= FRowCount) then
    Exit('');
  if FKind = cckText then
  begin
    if FTexts[Row] <> '' then
      Exit(FTexts[Row]);
    if FHasValue[Row] then
      Exit(ChartFormatNumber(FNumbers[Row], 3));
    Exit('');
  end;
  if FHasValue[Row] then
    Result := ChartFormatNumber(FNumbers[Row], 3)
  else
    Result := '';
end;

{ ---------------------------------------------------------------------------- }
{ TChartDataTable                                                              }
{ ---------------------------------------------------------------------------- }

constructor TChartDataTable.Create;
begin
  inherited Create;
  FRowCount := 0;
end;

destructor TChartDataTable.Destroy;
begin
  Clear;
  inherited Destroy;
end;

procedure TChartDataTable.Clear;
var
  i: Integer;
begin
  for i := 0 to High(FColumns) do
    FColumns[i].Free;
  SetLength(FColumns, 0);
  FRowCount := 0;
end;

function TChartDataTable.GetColumnCount: Integer;
begin
  Result := Length(FColumns);
end;

function TChartDataTable.GetColumnByIndex(const Index: Integer): TChartColumn;
begin
  if (Index >= 0) and (Index < Length(FColumns)) then
    Result := FColumns[Index]
  else
    Result := nil;
end;

function TChartDataTable.GetColumnByName(const AName: SystemString): TChartColumn;
begin
  Result := FindColumn(AName);
end;

function TChartDataTable.IndexOfColumn(const AName: SystemString): Integer;
var
  i: Integer;
begin
  for i := 0 to High(FColumns) do
    if SameText(FColumns[i].Name, AName) then
      Exit(i);
  Result := -1;
end;

function TChartDataTable.FindColumn(const AName: SystemString): TChartColumn;
var
  i: Integer;
begin
  i := IndexOfColumn(AName);
  if i >= 0 then
    Result := FColumns[i]
  else
    Result := nil;
end;

function TChartDataTable.AddColumn(const AName: SystemString;
  const AKind: TChartColumnKind): TChartColumn;
var
  N: Integer;
  LName: SystemString;
begin
  Result := FindColumn(AName);
  if Result <> nil then
    Exit;

  LName := Trim(AName);
  if LName = '' then
    LName := 'Column' + IntToStr(Length(FColumns) + 1);
  N := Length(FColumns);
  SetLength(FColumns, N + 1);
  FColumns[N] := TChartColumn.Create(LName, AKind);
  FColumns[N].SetRowCount(FRowCount);
  Result := FColumns[N];
end;

function TChartDataTable.EnsureColumn(const AName: SystemString;
  const AKind: TChartColumnKind): TChartColumn;
begin
  Result := AddColumn(AName, AKind);
end;

procedure TChartDataTable.SetRowCount(const Value: Integer);
var
  i: Integer;
begin
  if Value < 0 then
    Exit;
  FRowCount := Value;
  for i := 0 to High(FColumns) do
    FColumns[i].SetRowCount(Value);
end;

function TChartDataTable.AddRow: Integer;
begin
  SetRowCount(FRowCount + 1);
  Result := FRowCount - 1;
end;

procedure TChartDataTable.SetNumber(const ColumnName: SystemString; const Row: Integer;
  const Value: Double);
var
  C: TChartColumn;
begin
  C := EnsureColumn(ColumnName, cckNumber);
  if Row >= FRowCount then
    SetRowCount(Row + 1);
  C.SetNumber(Row, Value);
end;

procedure TChartDataTable.SetText(const ColumnName: SystemString; const Row: Integer;
  const Value: SystemString);
var
  C: TChartColumn;
  D: Double;
begin
  if ChartTryStrToFloat(Value, D) then
  begin
    SetNumber(ColumnName, Row, D);
    Exit;
  end;
  C := EnsureColumn(ColumnName, cckText);
  if Row >= FRowCount then
    SetRowCount(Row + 1);
  C.SetText(Row, Value);
end;

function TChartDataTable.GetNumber(const ColumnName: SystemString; const Row: Integer;
  const Default: Double): Double;
var
  C: TChartColumn;
begin
  C := FindColumn(ColumnName);
  if (C = nil) or (Row < 0) or (Row >= C.RowCount) or (not C.HasValue(Row)) then
    Exit(Default);
  Result := C.Numbers[Row];
end;

function TChartDataTable.GetText(const ColumnName: SystemString; const Row: Integer): SystemString;
var
  C: TChartColumn;
begin
  C := FindColumn(ColumnName);
  if (C = nil) or (Row < 0) or (Row >= C.RowCount) then
    Exit('');
  Result := C.Texts[Row];
end;

{ Removes the quoting of one CSV field: the surrounding pair of quotes, and the
  doubled quotes that escape a quote inside. Copy and Delete only, because a
  string rebuilt character by character passes every character through the
  default code page and would turn a UTF-8 header into '??????'. }
function ChartUnquoteCSVField(const S: SystemString): SystemString;
var
  P: Integer;
begin
  Result := S;
  if (Length(Result) >= 2) and (Result[1] = '"') and
    (Result[Length(Result)] = '"') then
    Result := Copy(Result, 2, Length(Result) - 2);
  P := Pos('""', Result);
  while P > 0 do
  begin
    Delete(Result, P, 1);
    P := Pos('""', Result);
  end;
end;

{ Splits one CSV line. Fields are copied as slices and unquoted afterwards: the
  earlier implementation appended every character with "Field := Field + C",
  which converts the Char through the default code page -- a UTF-8 byte such as
  $E5 became '?' and a Chinese header row arrived as "??????". }
function ChartParseCSVLine(const Line: SystemString; const Delimiter: Char): TChartStringArray;
var
  i, N, StartPos: Integer;
  InQuotes: Boolean;
  C: Char;
  Part: SystemString;

  procedure EmitField(const StopPos: Integer);
  begin
    Part := Copy(Line, StartPos, StopPos - StartPos);
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := ChartUnquoteCSVField(Part);
  end;

begin
  SetLength(Result, 0);
  InQuotes := False;
  StartPos := 1;
  N := Length(Line);
  i := 1;
  while i <= N do
  begin
    C := Line[i];
    if InQuotes then
    begin
      if C = '"' then
      begin
        if (i < N) and (Line[i + 1] = '"') then
          { A doubled quote is an escape; skip it here, the unquote step drops
            one of the pair. }
          Inc(i, 2)
        else
        begin
          InQuotes := False;
          Inc(i);
        end;
      end
      else
        Inc(i);
    end
    else if C = Delimiter then
    begin
      EmitField(i);
      Inc(i);
      StartPos := i;
    end
    else
    begin
      { A quote opens a quoted field only at the field start; anywhere else it
        is a literal quote. }
      if (C = '"') and (i = StartPos) then
        InQuotes := True;
      Inc(i);
    end;
  end;
  EmitField(N + 1);
end;

function ChartGuessDelimiter(const HeaderLine: SystemString): Char;
var
  Comma, Semi, Tab: Integer;
  i: Integer;
begin
  Comma := 0;
  Semi := 0;
  Tab := 0;
  for i := 1 to Length(HeaderLine) do
    case HeaderLine[i] of
      ',': Inc(Comma);
      ';': Inc(Semi);
      #9: Inc(Tab);
    end;
  if Tab > Comma then
  begin
    if Tab > Semi then
      Exit(#9)
    else
      Exit(';');
  end;
  if Semi > Comma then
    Exit(';');
  Result := ',';
end;

function TChartDataTable.LoadCSVFile(const FileName: SystemString;
  const DelimiterChar: Char): Boolean;
var
  Text: SystemString;
begin
  Result := False;
  { The encoding policy belongs to the library, not to TStringList: a UTF-8 CSV
    without a BOM would otherwise be decoded with the system code page and every
    Chinese header would arrive as mojibake, silently. }
  if not ChartLoadTextFile(FileName, Text) then
    Exit;
  Result := LoadCSVText(Text, DelimiterChar);
end;

function TChartDataTable.LoadCSVText(const Text: SystemString;
  const DelimiterChar: Char): Boolean;
var
  Lines: TCore_StringList;
  Fields: TChartStringArray;
  Delimiter: Char;
  i, j, R, ColCount: Integer;
  Line, FirstLine: SystemString;
  C: TChartColumn;
  NumericCount, NonEmptyCount: Integer;
  V: Double;
  Header: TChartStringArray;
  Position: Integer;

  function NextLine: SystemString;
  var
    Cr, Lf, P: Integer;
  begin
    Result := '';
    if Position > Lines.Count then
      Exit;
    Result := Lines[Position];
    Inc(Position);
    { Guard against CRLF remnants that some string lists keep. }
    Cr := Pos(#13, Result);
    if Cr > 0 then
      Delete(Result, Cr, 1);
    Lf := Pos(#10, Result);
    if Lf > 0 then
      Delete(Result, Lf, 1);
  end;

begin
  Result := False;
  if Trim(Text) = '' then
    Exit;

  Clear;
  Lines := TCore_StringList.Create;
  try
    Lines.Text := Text;
    { Remove a UTF-8 byte order mark from the first record. }
    if (Lines.Count > 0) and (Lines[0] <> '') then
    begin
      Line := Lines[0];
      if (Length(Line) >= 3) and (Ord(Line[1]) = $EF) and (Ord(Line[2]) = $BB) and
        (Ord(Line[3]) = $BF) then
        Lines[0] := Copy(Line, 4, MaxInt);
    end;

    if Lines.Count = 0 then
      Exit;

    FirstLine := Lines[0];
    if DelimiterChar = #0 then
      Delimiter := ChartGuessDelimiter(FirstLine)
    else
      Delimiter := DelimiterChar;

    Header := ChartParseCSVLine(FirstLine, Delimiter);
    { A single field on the header line means there is no real header; treat
      the first row as data and generate column names. }
    if (Length(Header) = 1) and (Pos(',', FirstLine) = 0) and
      (Pos(';', FirstLine) = 0) and (Pos(#9, FirstLine) = 0) then
    begin
      ColCount := 1;
      AddColumn('Value', cckText);
      Position := 0;
      Header := nil;
    end
    else
    begin
      ColCount := Length(Header);
      for j := 0 to ColCount - 1 do
        AddColumn(Header[j], cckText);
      Position := 1;
    end;

    R := 0;
    while Position < Lines.Count do
    begin
      Line := NextLine;
      if Trim(Line) = '' then
        Continue;
      Fields := ChartParseCSVLine(Line, Delimiter);
      if Length(Fields) > ColCount then
        ColCount := Length(Fields);
      if R >= RowCount then
        SetRowCount(R + 1);
      for j := 0 to Length(Fields) - 1 do
      begin
        if j >= ColumnCount then
          AddColumn('Column' + IntToStr(j + 1), cckText);
        { Empty CSV cells are treated as missing samples rather than as a
          zero, which is what chart series need to render gaps. }
        if Trim(Fields[j]) <> '' then
          Columns[j].SetText(R, Trim(Fields[j]));
      end;
      Inc(R);
    end;

    { Auto detect the column kind: a column is numeric when every non empty
      cell parses as a number. }
    for j := 0 to ColumnCount - 1 do
    begin
      C := Columns[j];
      NumericCount := 0;
      NonEmptyCount := 0;
      for i := 0 to C.RowCount - 1 do
        if C.HasValue(i) and (Trim(C.Texts[i]) <> '') then
        begin
          Inc(NonEmptyCount);
          if ChartTryStrToFloat(C.Texts[i], V) then
            Inc(NumericCount);
        end;
      if (NonEmptyCount > 0) and (NumericCount = NonEmptyCount) then
        C.FKind := cckNumber
      else
        C.FKind := cckText;
    end;

    Result := (RowCount > 0) and (ColumnCount > 0);
  finally
    Lines.Free;
  end;
end;

function TChartDataTable.ToText: SystemString;
var
  i, j: Integer;
  Line: SystemString;
begin
  Result := 'TChartDataTable rows=' + IntToStr(FRowCount) + ' columns=' +
    IntToStr(ColumnCount) + sLineBreak;
  for j := 0 to ColumnCount - 1 do
  begin
    if Columns[j].Kind = cckNumber then
      Line := '  [' + Columns[j].Name + '] number: '
    else
      Line := '  [' + Columns[j].Name + '] text: ';
    for i := 0 to Math.Min(FRowCount, 8) - 1 do
    begin
      if i > 0 then
        Line := Line + ', ';
      Line := Line + Columns[j].Texts[i];
    end;
    Result := Result + Line + sLineBreak;
  end;
end;

end.

