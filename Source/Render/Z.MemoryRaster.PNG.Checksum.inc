{ CRC32 (PNG variant) and the lookup tables shared by the codec. }

var
  /// <summary>CRC32 table for the reflected polynomial $EDB88320.</summary>
  PNG_CRC_Table: array [0 .. 255] of Cardinal;

/// <summary>Fills the CRC32 and absolute value tables. Called once at startup.</summary>
procedure PNG_Init_Tables;
var
  i, j: Integer;
  c: Cardinal;
begin
  for i := 0 to 255 do
    begin
      c := Cardinal(i);
      for j := 0 to 7 do
        if (c and 1) <> 0 then
            c := $EDB88320 xor (c shr 1)
        else
            c := c shr 1;
      PNG_CRC_Table[i] := c;
    end;

  // |signed byte| used by the filter cost heuristics: a byte in 128..255
  // stands for a negative difference, so its magnitude is 256 - b.
  for i := 0 to 255 do
    if i < 128 then
        PNG_Abs_Table[i] := Byte(i)
    else
        PNG_Abs_Table[i] := Byte(256 - i);
end;

/// <summary>Feeds Count bytes into a running CRC register (not complemented).</summary>
function PNG_CRC32_Update(Seed: Cardinal; Data: PByte; Count: NativeInt): Cardinal;
var
  i: NativeInt;
begin
  Result := Seed;
  for i := 0 to Count - 1 do
    begin
      Result := PNG_CRC_Table[(Result xor Data^) and $FF] xor (Result shr 8);
      Inc(Data);
    end;
end;

/// <summary>Complement a running register into the value stored in the file.</summary>
function PNG_CRC32_Finish(Seed: Cardinal): Cardinal; inline;
begin
  Result := Seed xor $FFFFFFFF;
end;

/// <summary>CRC32 of one contiguous buffer.</summary>
function PNG_CRC32_Buffer(Data: PByte; Count: NativeInt): Cardinal; inline;
begin
  Result := PNG_CRC32_Finish(PNG_CRC32_Update($FFFFFFFF, Data, Count));
end;
