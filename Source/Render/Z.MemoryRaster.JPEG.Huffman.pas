{ ****************************************************************************** }
{ * memory Rasterization JPEG support                                          * }
{ ****************************************************************************** }

unit Z.MemoryRaster.JPEG.Huffman;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$R-}

interface

uses Z.Core, Z.MemoryStream, Z.MemoryRaster.JPEG.Type_LIB, Z.MemoryRaster.JPEG.BitStream;

type
  TEntropyCoder = class(TJPEG_Persistent)
  public
    constructor Create; virtual;
  end;

  // Entropy coders indexed by the huffman table destination id (0..3).
  // Reading an index that does not exist yet only grows the list; the slots
  // stay nil until the owner assigns a coder, which is how the coder detects
  // tables that are referenced but were never defined.
  TEntropyCoderList = class(TBig_Object_List<TEntropyCoder>)
  private
    function GetItem_(Index: NativeInt): TEntropyCoder;
    procedure SetItem_(Index: NativeInt; const Value: TEntropyCoder);
  public
    property Items[Index: NativeInt]: TEntropyCoder read GetItem_ write SetItem_; default;
  end;

  // Generic Huffman coder implementing shared methods
  THuffmanCoder = class(TEntropyCoder)
  protected
    FCodes: array of THuffmanCode;
  public
    procedure GenerateCodeTable(Table_: THuffmanTable); virtual;
  end;

  // Generic Huffman decoder
  THuffmanDecoder = class(THuffmanCoder)
  protected
    FLookup: array of THuffmanLookupTable;
    FLookupCount: Word;
  public
    FCountCodes: Integer;
    FCountBits: Integer;
    procedure AddToLookupTable(Table, Code, Len, Value: Integer);
    procedure GenerateLookupTables(Table: THuffmanTable); virtual;
  end;

  // General 8-bit huffman decoder
  T8bitHuffmanDecoder = class(THuffmanDecoder)
  public
    procedure GenerateLookupTables(Table: THuffmanTable); override;
  end;

  THuffmanNode = class(TCore_Object_Intermediate)
  private
    FBitCount: Integer;
    FCount: Integer;
    FCode: PHuffmanCode;
    FB0: THuffmanNode;
    FB1: THuffmanNode;
  public
    destructor Destroy; override;
    property BitCount: Integer read FBitCount write FBitCount;
    property Count: Integer read FCount write FCount;
    property Code: PHuffmanCode read FCode write FCode;
    property B0: THuffmanNode read FB0 write FB0;
    property B1: THuffmanNode read FB1 write FB1;
  end;

  // Sorted scratch list of huffman tree nodes used while building a code table.
  //
  // This used to be a TCustomSortedList (array backed TList).  It is now a
  // TBig_Object_List, but the insertion position must stay bit identical to
  // the old binary search, otherwise tie ordering changes and the generated
  // huffman code tables - hence the encoded stream - would change as well.
  THuffmanNodeList = class(TBig_Object_List<THuffmanNode>)
  private
    function GetItem_(Index: NativeInt): THuffmanNode;
  protected
    function DoCompare(Item1, Item2: THuffmanNode): Integer;
  public
    // Sorted insert; returns the position the node was inserted at.
    function AddNode(Item_: THuffmanNode): NativeInt;
    procedure Delete(Index: NativeInt);
    property Items[Index: NativeInt]: THuffmanNode read GetItem_; default;
  end;

  // General 8-bit huffman encoder
  T8bitHuffmanEncoder = class(THuffmanCoder)
  private
    FHistogram: T8bitHuffmanHistogram;
    FNodes: THuffmanNodeList;
    function GetHistogram: P8bitHuffmanHistogram;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure GenerateCodeTable(Table_: THuffmanTable); override;
    procedure OptimiseHuffmanFromHistogram(var Item: TDHTMarkerInfo);
    property Histogram: P8bitHuffmanHistogram read GetHistogram;
  end;

  // Specific Huffman DC baseline decoder
  TDCBaselineHuffmanDecoder = class(T8bitHuffmanDecoder)
  public
    procedure DecodeMcuBlock(var Block_: TMCUBlock; Reader_: TBitReader);
  end;

  // Specific Huffman AC baseline decoder
  TACBaselineHuffmanDecoder = class(T8bitHuffmanDecoder)
  public
    procedure DecodeMcuBlock(var Block_: TMCUBlock; Reader_: TBitReader; ZigZag_: PZigZagArray);
    procedure DecodeMcuBlockSkip(Reader_: TBitReader);
  end;

  // Specific Huffman DC baseline encoder
  TDCBaselineHuffmanEncoder = class(T8bitHuffmanEncoder)
  public
    procedure EncodeMcuBlock(var Block_: TMCUBlock; Writer_: TBitWriter);
  end;

  // Specific Huffman AC baseline encoder
  TACBaselineHuffmanEncoder = class(T8bitHuffmanEncoder)
  public
    procedure EncodeMcuBlock(var Block_: TMCUBlock; Writer_: TBitWriter);
  end;

  TDCProgressiveHuffmanDecoder = class(TDCBaselineHuffmanDecoder)
  public
    procedure DecodeProgFirst(var Block_: TMCUBlock; Reader_: TBitReader; ApproxLow: Integer);
    procedure DecodeProgRefine(var Block_: TMCUBlock; Reader_: TBitReader; ApproxLow: Integer);
  end;

  TACProgressiveHuffmanDecoder = class(TACBaselineHuffmanDecoder)
  public
    procedure DecodeProgFirst(var Block_: TMCUBlock; Reader_: TBitReader; var EOBRun: Integer; SSStart, SSEnd, ApproxLow: Integer);
    procedure DecodeProgRefine(var Block_: TMCUBlock; Reader_: TBitReader; var EOBRun: Integer; SSStart, SSEnd, ApproxLow: Integer);
  end;

implementation

// Precomputed table for number of bits needed to represent |value|
var
  HuffmanCountBitsTable: array[0..255] of Byte;

procedure InitHuffmanCountBitsTable;
var
  i, v: Integer;
begin
  for i := 0 to 255 do
  begin
    v := i;
    if v = 0 then
      HuffmanCountBitsTable[i] := 0
    else
    begin
      HuffmanCountBitsTable[i] := 0;
      while v > 0 do
      begin
        inc(HuffmanCountBitsTable[i]);
        v := v shr 1;
      end;
    end;
  end;
end;

function HuffmanCountBits(Value: Integer): Integer; inline;
var
  v: Cardinal;
begin
  v := Abs(Value);
  if v <= 255 then
    Result := HuffmanCountBitsTable[v]
  else
  begin
    Result := 0;
    while v > 0 do
    begin
      inc(Result);
      v := v shr 1;
    end;
  end;
end;

{ TEntropyCoder }

constructor TEntropyCoder.Create;
begin
  inherited Create;
end;

function TEntropyCoderList.GetItem_(Index: NativeInt): TEntropyCoder;
begin
  while Num <= Index do
      Add(nil);
  Result := inherited Items[Index];
end;

procedure TEntropyCoderList.SetItem_(Index: NativeInt; const Value: TEntropyCoder);
begin
  while Num <= Index do
      Add(nil);
  inherited Items[Index] := Value;
end;

{ THuffmanCoder }

procedure THuffmanCoder.GenerateCodeTable(Table_: THuffmanTable);
var
  i, k, Idx, Len: Integer;
  Code, Size: Integer;
  MaxVal: Integer;
begin
  Code := 0;
  MaxVal := 0;
  Size := Table_[0]^.L;
  k := 0;
  Len := Table_.Count;
  while k < Len do
  begin
    while (k < Len) and (Table_[k]^.L = Size) do
    begin
      Table_[k]^.Code := Code;
      if Table_[k]^.V > MaxVal then
        MaxVal := Table_[k]^.V;
      inc(Code);
      inc(k);
    end;
    Code := Code shl 1;
    inc(Size);
  end;

  SetLength(FCodes, MaxVal + 1);
  for i := 0 to Table_.Count - 1 do
  begin
    Idx := Table_[i]^.V;
    FCodes[Idx].L := Table_[i]^.L;
    FCodes[Idx].V := Table_[i]^.V;
    FCodes[Idx].Code := Table_[i]^.Code;
  end;
end;

{ THuffmanDecoder }

procedure THuffmanDecoder.AddToLookupTable(Table, Code, Len, Value: Integer);
var
  i, Iter, Mask: Integer;
  Base: Integer;
  Next: Integer;
  Lookup: PHuffmanLookupTable;
begin
  Lookup := @FLookup[Table];
  if Len <= 8 then
  begin
    Iter := 1 shl (8 - Len);
    Base := Code shl (8 - Len);
    for i := 0 to Iter - 1 do
    begin
      Lookup^.Len[Base + i] := Len;
      Lookup^.Value[Base + i] := Value;
    end;
  end
  else
  begin
    Base := Code shr (Len - 8);
    Next := Lookup^.Value[Base];
    if Next = 0 then
    begin
      inc(FLookupCount);
      if (length(FLookup) <= FLookupCount) then
        SetLength(FLookup, length(FLookup) * 2);
      Next := FLookupCount;
      FLookup[Table].Value[Base] := Next;
    end;
    Mask := 1 shl (Len - 8) - 1;
    AddToLookupTable(Next, Code and Mask, Len - 8, Value);
  end;
end;

procedure THuffmanDecoder.GenerateLookupTables(Table: THuffmanTable);
begin
  GenerateCodeTable(Table);
  SetLength(FLookup, 0);
  SetLength(FLookup, 4);
  FLookupCount := 0;
end;

{ T8bitHuffmanDecoder }

procedure T8bitHuffmanDecoder.GenerateLookupTables(Table: THuffmanTable);
var
  i: Integer;
begin
  inherited;
  for i := 0 to length(FCodes) - 1 do
    if FCodes[i].L > 0 then
      AddToLookupTable(0, FCodes[i].Code, FCodes[i].L, i);
end;

{ THuffmanNode }

destructor THuffmanNode.Destroy;
begin
  DisposeObject(FB0);
  FB0 := nil;
  DisposeObject(FB1);
  FB1 := nil;
  inherited Destroy;
end;

{ THuffmanNodeList }

function THuffmanNodeList.DoCompare(Item1, Item2: THuffmanNode): Integer;
begin
  Result := CompareInteger(Item1.BitCount, Item2.BitCount);
  if Result = 0 then
    Result := -CompareInteger(Item1.Count, Item2.Count);
end;

function THuffmanNodeList.AddNode(Item_: THuffmanNode): NativeInt;
var
  AMin, AMax, Idx: NativeInt;
  Found: Boolean;
begin
  // Exact copy of the binary search that TCustomSortedList.Find used, including
  // the early exit on an equal key, so equal nodes land at the same positions.
  AMin := 0;
  AMax := Num;
  Idx := 0;
  Found := False;
  while AMin < AMax do
    begin
      Idx := (AMin + AMax) div 2;
      case DoCompare(Items[Idx], Item_) of
        - 1: AMin := Idx + 1;
        0: begin
             Found := True;
             break;
           end;
        1: AMax := Idx;
      end;
    end;
  if not Found then
      Idx := AMin;
  if Idx >= Num then
    begin
      inherited Add(Item_);
      Result := Num - 1;
    end
  else
    begin
      Insert(Item_, List[Idx]);
      Result := Idx;
    end;
end;

function THuffmanNodeList.GetItem_(Index: NativeInt): THuffmanNode;
begin
  Result := inherited Items[Index];
end;

procedure THuffmanNodeList.Delete(Index: NativeInt);
begin
  if (Index >= 0) and (Index < Num) then
      Remove_P(List[Index]);
end;

{ T8bitHuffmanEncoder }

constructor T8bitHuffmanEncoder.Create;
begin
  inherited Create;
  FNodes := THuffmanNodeList.Create(False);
end;

destructor T8bitHuffmanEncoder.Destroy;
begin
  DisposeObject(FNodes);
  FNodes := nil;
  inherited Destroy;
end;

procedure T8bitHuffmanEncoder.GenerateCodeTable(Table_: THuffmanTable);
var
  i: Integer;
begin
  if Table_.Count = 0 then
  begin
    SetLength(FCodes, 256);
    for i := 0 to 255 do
      FCodes[i].V := i;
    exit;
  end;
  inherited;
end;

function T8bitHuffmanEncoder.GetHistogram: P8bitHuffmanHistogram;
begin
  Result := @FHistogram;
end;

procedure T8bitHuffmanEncoder.OptimiseHuffmanFromHistogram(var Item: TDHTMarkerInfo);
var
  i: Integer;
  N, N0, N1, Top: THuffmanNode;

  procedure AddBranch(Branch_: THuffmanNode; BitCount_: Integer);
  begin
    if assigned(Branch_.B0.Code) then
    begin
      Branch_.B0.BitCount := BitCount_;
      FNodes.AddNode(Branch_.B0);
    end
    else
      AddBranch(Branch_.B0, BitCount_ + 1);

    if assigned(Branch_.B1.Code) then
    begin
      Branch_.B1.BitCount := BitCount_;
      FNodes.AddNode(Branch_.B1);
    end
    else
      AddBranch(Branch_.B1, BitCount_ + 1);
  end;

begin
  if not assigned(FNodes) then
    FNodes := THuffmanNodeList.Create(False);

  FNodes.Clear;
  for i := 0 to length(FCodes) - 1 do
  begin
    if FHistogram[i] = 0 then
      continue;
    N := THuffmanNode.Create;
    N.Code := @FCodes[i];
    N.Count := FHistogram[i];
    FNodes.AddNode(N);
  end;

  SetLength(Item.BitValues, FNodes.Count);
  for i := 0 to 15 do
    Item.BitLengths[i] := 0;
  if FNodes.Count = 0 then
    exit;

  while FNodes.Count >= 2 do
  begin
    N0 := FNodes[FNodes.Count - 1];
    N1 := FNodes[FNodes.Count - 2];
    FNodes.Delete(FNodes.Count - 1);
    FNodes.Delete(FNodes.Count - 1);
    N := THuffmanNode.Create;
    N.B0 := N0;
    N.B1 := N1;
    N.Count := N0.Count + N1.Count;
    FNodes.AddNode(N);
  end;

  Top := FNodes[0];
  FNodes.Clear;

  if assigned(Top.Code) then
  begin
    Top.BitCount := 1;
    FNodes.AddNode(Top);
  end
  else
    AddBranch(Top, 1);

  N := FNodes[FNodes.Count - 1];
  N.BitCount := N.BitCount + 1;

  while FNodes[FNodes.Count - 1].BitCount > 16 do
  begin
    N0 := FNodes[FNodes.Count - 1];
    N1 := FNodes[FNodes.Count - 2];
    FNodes.Delete(FNodes.Count - 1);
    FNodes.Delete(FNodes.Count - 1);

    i := FNodes.Count - 1;
    while FNodes[i].BitCount > N0.BitCount - 2 do
      dec(i);
    N := FNodes[i];
    FNodes.Delete(i);

    N.BitCount := N.BitCount + 1;
    N0.BitCount := N0.BitCount - 1;
    N1.BitCount := N.BitCount;

    FNodes.AddNode(N);
    FNodes.AddNode(N0);
    FNodes.AddNode(N1);
  end;

  for i := 0 to FNodes.Count - 1 do
  begin
    N := FNodes[i];
    inc(Item.BitLengths[N.BitCount - 1]);
    Item.BitValues[i] := N.Code^.V;
  end;
  FNodes.Clear;
  Top.Free;
end;

{ TDCBaselineHuffmanDecoder }

procedure TDCBaselineHuffmanDecoder.DecodeMcuBlock(var Block_: TMCUBlock; Reader_: TBitReader);
var
  S, Code: SmallInt;
  Bits: Word;
  Idx, Len: Byte;
  Table: PHuffmanLookupTable;
begin
  Idx := Reader_.ThisByte^;
  Table := @FLookup[0];
  Len := Table^.Len[Idx];
  S := Table^.Value[Idx];
  if Len = 0 then
  begin
    Idx := Reader_.NextByte^;
    Table := @FLookup[S];
    Len := 8 + Table^.Len[Idx];
    S := Table^.Value[Idx];
  end;

  Reader_.ConsumeBits(Len);
  inc(FCountCodes, Len);

  inc(FCountBits, S);
  case S of
    0: Code := Block_.PPred^;
    1:
    begin
      if Reader_.GetBits(1) = 1 then
        Code := Block_.PPred^ + 1
      else
        Code := Block_.PPred^ - 1;
    end;
    else
    begin
      Bits := Reader_.GetBits(S);
      if Bits < cExtendTest[S] then
        Code := Block_.PPred^ + Bits + cExtendOffset[S]
      else
        Code := Block_.PPred^ + Bits;
    end;
  end;

  Block_.Values^[0] := Code;
  Block_.PPred^ := Code;
end;

{ TACBaselineHuffmanDecoder }

procedure TACBaselineHuffmanDecoder.DecodeMcuBlock(var Block_: TMCUBlock; Reader_: TBitReader; ZigZag_: PZigZagArray);
var
  k, kz: Integer;
  Values: PCoefBlock;
  RS, R, S: Integer;
  Bits, Idx, Len: Integer;
  Table1, Table2: PHuffmanLookupTable;
  ThisByte: PByte;
begin
  Table1 := @FLookup[0];
  ThisByte := Reader_.ThisByte;
  Values := Block_.Values;

  k := 1;
  repeat
    Idx := ThisByte^;
    Len := Table1^.Len[Idx];
    RS := Table1^.Value[Idx];
    if Len = 0 then
    begin
      Idx := Reader_.NextByte^;
      Table2 := @FLookup[RS];
      Len := 8 + Table2^.Len[Idx];
      RS := Table2^.Value[Idx];
    end;

    Reader_.ConsumeBits(Len);
    inc(FCountCodes, Len);
    R := RS shr 4;
    S := RS and $0F;

    if S = 0 then
    begin
      if R = 15 then
      begin
        inc(k, 16);
        continue;
      end
      else
        break;
    end;

    inc(k, R);
    Bits := Reader_.GetBits(S);
    inc(FCountBits, S);
    kz := ZigZag_^[k];
    if kz > 0 then
    begin
      if S = 1 then
      begin
        if Bits = 0 then
          Values^[kz] := -1
        else
          Values^[kz] := 1;
      end
      else
      begin
        if Bits < cExtendTest[S] then
          Values^[kz] := Bits + cExtendOffset[S]
        else
          Values^[kz] := Bits;
      end;
    end;
    inc(k);
  until k > 63;
end;

procedure TACBaselineHuffmanDecoder.DecodeMcuBlockSkip(Reader_: TBitReader);
var
  k: Integer;
  RS, R, S: Integer;
  Idx, Len: Integer;
  Table1, Table2: PHuffmanLookupTable;
  ThisByte: PByte;
begin
  Table1 := @FLookup[0];
  ThisByte := Reader_.ThisByte;
  k := 1;
  repeat
    Idx := ThisByte^;
    Len := Table1^.Len[Idx];
    RS := Table1^.Value[Idx];
    if Len = 0 then
    begin
      Idx := Reader_.NextByte^;
      Table2 := @FLookup[RS];
      Len := 8 + Table2^.Len[Idx];
      RS := Table2^.Value[Idx];
    end;

    Reader_.ConsumeBits(Len);
    R := RS shr 4;
    S := RS and $0F;

    if S = 0 then
    begin
      if R = 15 then
      begin
        inc(k, 16);
        continue;
      end
      else
        break;
    end;

    inc(k, R + 1);
    Reader_.GetBits(S);
  until k > 63;
end;

{ TDCBaselineHuffmanEncoder }

procedure TDCBaselineHuffmanEncoder.EncodeMcuBlock(var Block_: TMCUBlock; Writer_: TBitWriter);
var
  S, Diff: SmallInt;
begin
  Diff := Block_.Values^[0] - Block_.PPred^;
  Block_.PPred^ := Block_.Values^[0];
  S := HuffmanCountBits(Diff);
  Writer_.PutCodeExtend(@FCodes[S], Diff, S);
end;

{ TACBaselineHuffmanEncoder }

procedure TACBaselineHuffmanEncoder.EncodeMcuBlock(var Block_: TMCUBlock; Writer_: TBitWriter);
var
  k: Integer;
  Values: PCoefBlock;
  RS, R, S, Diff: Integer;
begin
  Values := Block_.Values;
  R := 0;
  k := 1;
  repeat
    Diff := Values^[cJpegInverseZigZag8x8[k]];
    inc(k);
    if Diff = 0 then
    begin
      inc(R);
      continue;
    end;
    while R >= 16 do
    begin
      Writer_.PutCode(@FCodes[$F0]);
      dec(R, 16);
    end;
    S := HuffmanCountBits(Diff);
    RS := R shl 4 + S;
    R := 0;
    Writer_.PutCodeExtend(@FCodes[RS], Diff, S);
  until k = 64;

  if R > 0 then
    Writer_.PutCode(@FCodes[$00]);
end;

{ TDCProgressiveHuffmanDecoder }

procedure TDCProgressiveHuffmanDecoder.DecodeProgFirst(var Block_: TMCUBlock; Reader_: TBitReader; ApproxLow: Integer);
var
  S, Code: SmallInt;
  Bits: Word;
  Idx, Len: Byte;
  Table: PHuffmanLookupTable;
begin
  Idx := Reader_.ThisByte^;
  Table := @FLookup[0];
  Len := Table^.Len[Idx];
  S := Table^.Value[Idx];
  if Len = 0 then
  begin
    Idx := Reader_.NextByte^;
    Table := @FLookup[S];
    Len := 8 + Table^.Len[Idx];
    S := Table^.Value[Idx];
  end;

  Reader_.ConsumeBits(Len);

  Code := 0;
  if S > 0 then
  begin
    Bits := Reader_.GetBits(S);
    if Bits < cExtendTest[S] then
      Code := Bits + cExtendOffset[S]
    else
      Code := Bits;
  end;
  inc(Code, Block_.PPred^);
  Block_.PPred^ := Code;
  Block_.Values^[0] := Code shl ApproxLow;
end;

procedure TDCProgressiveHuffmanDecoder.DecodeProgRefine(var Block_: TMCUBlock; Reader_: TBitReader; ApproxLow: Integer);
var
  Plus: Integer;
  Value: PSmallInt;
begin
  Plus := 1 shl ApproxLow;
  Value := @Block_.Values^[0];
  if Reader_.GetBits(1) = 1 then
  begin
    if Value^ > 0 then
      inc(Value^, Plus)
    else
      dec(Value^, Plus);
  end;
end;

{ TACProgressiveHuffmanDecoder }

procedure TACProgressiveHuffmanDecoder.DecodeProgFirst(var Block_: TMCUBlock; Reader_: TBitReader; var EOBRun: Integer; SSStart, SSEnd, ApproxLow: Integer);
var
  k, kz: Integer;
  Values: PCoefBlock;
  RS, R, S: Integer;
  Idx, Len: Integer;
  Table1, Table2: PHuffmanLookupTable;
  ThisByte, NextByte: PByte;
begin
  if EOBRun > 0 then
  begin
    dec(EOBRun);
    exit;
  end;

  Table1 := @FLookup[0];
  ThisByte := Reader_.ThisByte;
  NextByte := Reader_.NextByte;
  Values := Block_.Values;

  k := SSStart;
  while k <= SSEnd do
  begin
    Idx := ThisByte^;
    Len := Table1^.Len[Idx];
    RS := Table1^.Value[Idx];
    if Len = 0 then
    begin
      Idx := NextByte^;
      Table2 := @FLookup[RS];
      Len := 8 + Table2^.Len[Idx];
      RS := Table2^.Value[Idx];
    end;

    Reader_.ConsumeBits(Len);
    R := RS shr 4;
    S := RS and $0F;

    if S <> 0 then
    begin
      inc(k, R);
      R := Reader_.GetBits(S);
      if R < cExtendTest[S] then
        S := R + cExtendOffset[S]
      else
        S := R;
      kz := cJpegInverseZigZag8x8[k];
      if kz > 0 then
        Values^[kz] := S shl ApproxLow;
    end
    else
    begin
      if R = 15 then
      begin
        inc(k, 15);
      end
      else
      begin
        EOBRun := 1 shl R;
        if R > 0 then
        begin
          R := Reader_.GetBits(R);
          inc(EOBRun, R);
        end;
        dec(EOBRun);
        break;
      end;
    end;
    inc(k);
  end;
end;

procedure TACProgressiveHuffmanDecoder.DecodeProgRefine(var Block_: TMCUBlock; Reader_: TBitReader; var EOBRun: Integer; SSStart, SSEnd, ApproxLow: Integer);
var
  k, kz: Integer;
  Values: PCoefBlock;
  RS, R, S, Plus: Integer;
  Idx, Len: Integer;
  Table1, Table2: PHuffmanLookupTable;
  ThisByte, NextByte: PByte;
begin
  Plus := 1 shl ApproxLow;
  Table1 := @FLookup[0];
  ThisByte := Reader_.ThisByte;
  NextByte := Reader_.NextByte;
  Values := Block_.Values;

  k := SSStart;

  if EOBRun = 0 then
  begin
    while k <= SSEnd do
    begin
      Idx := ThisByte^;
      Len := Table1^.Len[Idx];
      RS := Table1^.Value[Idx];
      if Len = 0 then
      begin
        Idx := NextByte^;
        Table2 := @FLookup[RS];
        Len := 8 + Table2^.Len[Idx];
        RS := Table2^.Value[Idx];
      end;

      Reader_.ConsumeBits(Len);
      R := RS shr 4;
      S := RS and $0F;

      if (S = 0) and (R < 15) then
      begin
        EOBRun := 1 shl R;
        if R <> 0 then
        begin
          R := Reader_.GetBits(R);
          inc(EOBRun, R);
        end;
        break;
      end;

      if S <> 0 then
      begin
        case Reader_.GetBits(1) of
          1: S := Plus;
          0: S := -Plus;
        end;
      end;

      repeat
        kz := cJpegInverseZigZag8x8[k];
        if Values^[kz] <> 0 then
        begin
          if Reader_.GetBits(1) = 1 then
          begin
            if Values^[kz] > 0 then
              inc(Values^[kz], Plus)
            else
              dec(Values^[kz], Plus);
          end;
        end
        else
        begin
          dec(R);
          if R < 0 then
            break;
        end;
        inc(k);
      until k > SSEnd;

      if k <= SSEnd then
      begin
        if S <> 0 then
        begin
          kz := cJpegInverseZigZag8x8[k];
          if kz > 0 then
            Values^[kz] := S;
        end;
      end;
      inc(k);
    end;
  end;

  if EOBRun > 0 then
  begin
    while k <= SSEnd do
    begin
      kz := cJpegInverseZigZag8x8[k];
      if Values^[kz] <> 0 then
      begin
        if Reader_.GetBits(1) = 1 then
        begin
          if Values^[kz] > 0 then
            inc(Values^[kz], Plus)
          else
            dec(Values^[kz], Plus);
        end;
      end;
      inc(k);
    end;
    dec(EOBRun);
  end;
end;

initialization
  InitHuffmanCountBitsTable;
end.
