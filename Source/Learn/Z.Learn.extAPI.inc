{ ****************************************************************************** }
{ * learn api                                                                  * }
{ ****************************************************************************** }

{$REGION 'extAPI'}


procedure LAdd(var f: TLFloat; const Value: TLFloat);
begin
  f := f + Value;
end;

procedure LSub(var f: TLFloat; const Value: TLFloat);
begin
  f := f - Value;
end;

procedure LMul(var f: TLFloat; const Value: TLFloat);
begin
  f := f * Value;
end;

procedure LDiv(var f: TLFloat; const Value: TLFloat);
begin
  f := LSafeDivF(f, Value);
end;

function LSafeDivF(const s, d: TLFloat): TLFloat;
begin
  Result := s / d;
  if IsNan(Result) then
      Result := 0;
end;

procedure LSetVec(var v: TLVec; const VDef: TLFloat);
var
  i: TLInt;
begin
  for i := 0 to length(v) - 1 do
      v[i] := VDef;
end;

procedure LSetVec(var v: TLIVec; const VDef: TLInt);
var
  i: TLInt;
begin
  for i := 0 to length(v) - 1 do
      v[i] := VDef;
end;

procedure LSetVec(var v: TLBVec; const VDef: Boolean);
var
  i: TLInt;
begin
  for i := 0 to length(v) - 1 do
      v[i] := VDef;
end;

procedure LSetMatrix(var M: TLMatrix; const VDef: TLFloat);
var
  i: TLInt;
begin
  for i := 0 to length(M) - 1 do
      LSetVec(M[i], VDef);
end;

procedure LSetMatrix(var M: TLIMatrix; const VDef: TLInt);
var
  i: TLInt;
begin
  for i := 0 to length(M) - 1 do
      LSetVec(M[i], VDef);
end;

procedure LSetMatrix(var M: TLBMatrix; const VDef: Boolean);
var
  i: TLInt;
begin
  for i := 0 to length(M) - 1 do
      LSetVec(M[i], VDef);
end;

function LVecCopy(const v: TLVec): TLVec;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[i] := v[i];
end;

function LVecCopy(const v: TLVec; const index, Count: TLInt): TLVec;
var
  i: TLInt;
begin
  SetLength(Result, Count);
  for i := 0 to Count - 1 do
      Result[i] := v[i + index];
end;

function LVecCopy(const v: TLIVec): TLIVec;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[i] := v[i];
end;

function LVecCopy(const v: TLIVec; const index, Count: TLInt): TLIVec;
var
  i: TLInt;
begin
  SetLength(Result, Count);
  for i := 0 to Count - 1 do
      Result[i] := v[i + index];
end;

function LVecCopy(const v: TLBVec): TLBVec;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[i] := v[i];
end;

function LVecCopy(const v: TLBVec; const index, Count: TLInt): TLBVec;
var
  i: TLInt;
begin
  SetLength(Result, Count);
  for i := 0 to Count - 1 do
      Result[i] := v[i + index];
end;

function LMatrixCopy(const v: TLMatrix): TLMatrix;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[i] := LVecCopy(v[i]);
end;

function LMatrixCopy(const v: TLIMatrix): TLIMatrix;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[i] := LVecCopy(v[i]);
end;

function LMatrixCopy(const v: TLBMatrix): TLBMatrix;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[i] := LVecCopy(v[i]);
end;

function LVecInvert(const v: TLVec): TLVec;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[length(v) - 1 - i] := v[i];
end;

function LIVecInvert(const v: TLIVec): TLIVec;
var
  i: TLInt;
begin
  SetLength(Result, length(v));
  for i := 0 to length(v) - 1 do
      Result[length(v) - 1 - i] := v[i];
end;

function LIVec(const s: TPascalString): TLIVec;
var
  t: TTextParsing;
  SplitOutput: TP_ArrayString;
  c, i, j: NativeInt;
begin
  t := TTextParsing.Create(s, tsText, nil);
  c := t.SplitChar(1, ', ', '', SplitOutput);
  if c > 0 then
    begin
      SetLength(Result, c);

      j := 0;
      for i := 0 to length(SplitOutput) - 1 do
        if umlGetNumTextType(SplitOutput[i]) <> ntUnknow then
          begin
            Result[j] := umlStrToInt(SplitOutput[i]);
            inc(j);
          end;
    end;
  DisposeObject(t);
end;

function LIVec(const veclen: TLInt; const VDef: TLInt): TLIVec;
begin
  SetLength(Result, veclen);
  LSetVec(Result, VDef);
end;

function LIVec(const veclen: TLInt): TLIVec;
begin
  SetLength(Result, veclen);
  LSetVec(Result, 0);
end;

function LVec(): TLVec;
begin
  SetLength(Result, 0);
end;

function LVec(const veclen: TLInt; const VDef: TLFloat): TLVec;
begin
  SetLength(Result, veclen);
  LSetVec(Result, VDef);
end;

function LVec(const veclen: TLInt): TLVec;
begin
  SetLength(Result, veclen);
  LSetVec(Result, 0);
end;

function LVec(const v: TLVec): TPascalString;
begin
  Result := TKDTree.Vec(v);
end;

function LVec(const M: TLMatrix; const veclen: TLInt): TLVec;
var
  i, j, ii: TLInt;
begin
  ii := 0;
  Result := LVec(veclen);
  for i := 0 to length(M) - 1 do
    for j := 0 to length(M[i]) - 1 do
      if ii < veclen then
        begin
          Result[ii] := M[i, j];
          inc(ii);
        end
      else
          Exit;
end;

function LVec(const M: TLMatrix): TLVec;
var
  i, L: TLInt;
begin
  L := 0;
  for i := 0 to length(M) - 1 do
      inc(L, length(M[i]));
  Result := LVec(M, L);
end;

function LVec(const s: TPascalString): TLVec;
begin
  Result := TKDTree.Vec(s.Text);
end;

function LVec(const s: TPascalString; const veclen: TLInt): TLVec;
var
  i: TLInt;
  v: TLVec;
begin
  v := TKDTree.Vec(s.Text);
  Result := LVec(veclen);
  for i := 0 to length(v) - 1 do
    if i < veclen then
        Result[i] := v[i]
    else
        Break;
end;

function LVec(const v: TLVec; const ShortFloat: Boolean): TPascalString;
var
  i: TLInt;
begin
  Result := '';
  for i := 0 to length(v) - 1 do
    begin
      if i > 0 then
          Result.Append(' ');

      if ShortFloat then
          Result.Append(umlShortFloatToStr(v[i]))
      else
          Result.Append(umlFloatToStr(v[i]));
    end;
end;

function LVec(const M: TLBMatrix; const veclen: TLInt): TLBVec;
var
  i, j, ID: TLInt;
begin
  ID := 0;
  SetLength(Result, veclen);
  for i := 0 to length(M) - 1 do
    for j := 0 to length(M[i]) - 1 do
      if ID < veclen then
        begin
          Result[ID] := M[i, j];
          inc(ID);
        end
      else
          Exit;
end;

function LVec(const M: TLBMatrix): TLBVec;
var
  i, L: TLInt;
begin
  L := 0;
  for i := 0 to length(M) - 1 do
      inc(L, length(M[i]));
  Result := LVec(M, L);
end;

function LVec(const M: TLIMatrix; const veclen: TLInt): TLIVec;
var
  i, j, ID: TLInt;
begin
  ID := 0;
  SetLength(Result, veclen);
  for i := 0 to length(M) - 1 do
    for j := 0 to length(M[i]) - 1 do
      if ID < veclen then
        begin
          Result[ID] := M[i, j];
          inc(ID);
        end
      else
          Exit;
end;

function LVec(const M: TLIMatrix): TLIVec;
var
  i, L: TLInt;
begin
  L := 0;
  for i := 0 to length(M) - 1 do
      inc(L, length(M[i]));
  Result := LVec(M, L);
end;

function ExpressionToLVec(const s: TPascalString; const_vl: THashVariantList): TLVec;
var
  eVec: TExpressionValueVector;
  i: TLInt;
begin
  eVec := EvaluateExpressionVector(s, const_vl);
  SetLength(Result, length(eVec));
  for i := 0 to length(eVec) - 1 do
      Result[i] := eVec[i];
  SetLength(eVec, 0);
end;

function ExpressionToLVec(const s: TPascalString): TLVec;
begin
  Result := ExpressionToLVec(s, nil);
end;

function ExpLVec(const s: TPascalString; const_vl: THashVariantList): TLVec;
begin
  Result := ExpressionToLVec(s, const_vl);
end;

function ExpLVec(const s: TPascalString): TLVec;
begin
  Result := ExpLVec(s, nil);
end;

function ExpressionToLIVec(const s: TPascalString; const_vl: THashVariantList): TLIVec;
var
  eVec: TExpressionValueVector;
  i: TLInt;
begin
  eVec := EvaluateExpressionVector(s, const_vl);
  SetLength(Result, length(eVec));
  for i := 0 to length(eVec) - 1 do
      Result[i] := eVec[i];
  SetLength(eVec, 0);
end;

function ExpressionToLIVec(const s: TPascalString): TLIVec;
begin
  Result := ExpressionToLIVec(s, nil);
end;

function ExpLIVec(const s: TPascalString; const_vl: THashVariantList): TLIVec;
begin
  Result := ExpressionToLIVec(s, const_vl);
end;

function ExpLIVec(const s: TPascalString): TLIVec;
begin
  Result := ExpLIVec(s, nil);
end;

function LSpearmanVec(const M: TLMatrix; const veclen: TLInt): TLVec;
begin
  Result := LVec(M, veclen);
  SpearmanRank(Result, length(Result));
end;

function LAbsMaxVec(const v: TLVec): TLFloat;
var
  i: TLInt;
begin
  Result := AbsReal(v[0]);

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Max(Result, AbsReal(v[i]));
end;

function LMaxVec(const v: TLVec): TLFloat;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMaxVec: empty vector');
      Exit;
    end;
  Result := v[0];

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Max(Result, v[i]);
end;

function LMaxVec(const v: TLIVec): TLInt;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMaxVec: empty vector');
      Exit;
    end;
  Result := v[0];

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Max(Result, v[i]);
end;

function LMaxVec(const v: TLMatrix): TLFloat;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMaxVec: empty matrix');
      Exit;
    end;
  Result := LMaxVec(v[0]);

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Max(Result, LMaxVec(v[i]));
end;

function LMaxVec(const v: TLIMatrix): TLInt;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMaxVec: empty matrix');
      Exit;
    end;
  Result := LMaxVec(v[0]);

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Max(Result, LMaxVec(v[i]));
end;

function LMinVec(const v: TLVec): TLFloat;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMinVec: empty vector');
      Exit;
    end;
  Result := v[0];

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Min(Result, v[i]);
end;

function LMinVec(const v: TLIVec): TLInt;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMinVec: empty vector');
      Exit;
    end;
  Result := v[0];

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Min(Result, v[i]);
end;

function LMinVec(const v: TLMatrix): TLFloat;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMinVec: empty matrix');
      Exit;
    end;
  Result := LMinVec(v[0]);

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Min(Result, LMinVec(v[i]));
end;

function LMinVec(const v: TLIMatrix): TLInt;
var
  i: TLInt;
begin
  if length(v) = 0 then
    begin
      Result := 0;
      RaiseInfo('LMinVec: empty matrix');
      Exit;
    end;
  Result := LMinVec(v[0]);

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
        Result := Min(Result, LMinVec(v[i]));
end;

function LMaxVecIndex(const v: TLVec): TLInt;
var
  i: TLInt;
  k: TLFloat;
begin
  if length(v) = 0 then
    begin
      // No index exists for an empty vector; -1 lets callers detect it.
      Result := -1;
      RaiseInfo('LMaxVecIndex: empty vector');
      Exit;
    end;
  k := v[0];
  Result := 0;

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
      if v[i] > k then
        begin
          Result := i;
          k := v[i];
        end;
end;

function LMinVecIndex(const v: TLVec): TLInt;
var
  i: TLInt;
  k: TLFloat;
begin
  if length(v) = 0 then
    begin
      Result := -1;
      RaiseInfo('LMinVecIndex: empty vector');
      Exit;
    end;
  k := v[0];
  Result := 0;

  if length(v) > 1 then
    for i := 1 to length(v) - 1 do
      if v[i] < k then
        begin
          Result := i;
          k := v[i];
        end;
end;

function LDistance(const v1, v2: TLVec): TLFloat;
begin
  Result := TKDTree.Distance(v1, v2);
end;

function LMin_Distance(const v1, v2: TLVec): TLFloat;
begin
  Result := TKDTree.Distance(v1, v2);
end;

function LMin_Distance(const v: TLVec; const M: TLMatrix): TLFloat;
var
  i: TLInt;
begin
  if length(M) = 0 then
    begin
      Result := MaxRealNumber;
      RaiseInfo('LMin_Distance: empty matrix');
      Exit;
    end;
  Result := LMin_Distance(v, M[0]);
  for i := 1 to length(M) - 1 do
      Result := Min(Result, LMin_Distance(v, M[i]));
end;

function LMin_Distance(const M: TLMatrix; const v: TLVec): TLFloat;
begin
  Result := LMin_Distance(v, M);
end;

function LMin_Distance(const M1, M2: TLMatrix): TLFloat;
var
  i: TLInt;
begin
  if length(M1) = 0 then
    begin
      Result := MaxRealNumber;
      RaiseInfo('LMin_Distance: empty matrix');
      Exit;
    end;
  if length(M2) = 0 then
    begin
      Result := MaxRealNumber;
      RaiseInfo('LMin_Distance: empty matrix');
      Exit;
    end;
  Result := LMin_Distance(M1[0], M2);
  for i := 1 to length(M1) - 1 do
      Result := Min(Result, LMin_Distance(M1[i], M2));
end;

function LHamming(const v1, v2: TLVec): TLInt;
var
  i: TLInt;
  i1, i2: TLInt;
begin
  Result := 0;
  for i := 0 to length(v1) - 1 do
    begin
      i1 := Trunc(v1[i]);
      i2 := Trunc(v2[i]);
      inc(Result, i1 xor i2);
    end;
end;

function LHamming(const v1, v2: TLIVec): TLInt;
var
  i: TLInt;
begin
  Result := 0;
  for i := 0 to length(v1) - 1 do
      inc(Result, v1[i] xor v2[i]);
end;

procedure LClampF(var v: TLFloat; const min_, max_: TLFloat);
begin
  if min_ > max_ then
      LClampF(v, max_, min_)
  else if v > max_ then
      v := max_
  else if v < min_ then
      v := min_;
end;

procedure LClampI(var v: TLInt; const min_, max_: TLInt);
begin
  if min_ > max_ then
      LClampI(v, max_, min_)
  else if v > max_ then
      v := max_
  else if v < min_ then
      v := min_;
end;

function LClamp(const v: TLFloat; const min_, max_: TLFloat): TLFloat;
begin
  if min_ > max_ then
      Result := LClamp(v, max_, min_)
  else if v > max_ then
      Result := max_
  else if v < min_ then
      Result := min_
  else
      Result := v;
end;

function LClamp(const v: TLInt; const min_, max_: TLInt): TLInt;
begin
  if min_ > max_ then
      Result := LClamp(v, max_, min_)
  else if v > max_ then
      Result := max_
  else if v < min_ then
      Result := min_
  else
      Result := v;
end;

function LComplex(X, Y: TLFloat): TLComplex;
begin
  Result.X := X;
  Result.Y := Y;
end;

function LComplex(f: TLFloat): TLComplex;
begin
  Result.X := f;
  Result.Y := f;
end;

{ Maps a destination index to the nearest source index.
  A destination with a single sample has no interval to scale; pinning it to
  index 0 is the only meaningful choice.  The clamp also protects callers from
  a rounding result outside the source range. }
function LZoomSourceIndex(const DstIndex, DstCount, SrcCount: TLInt): TLInt; inline;
begin
  if (DstCount <= 1) or (SrcCount <= 1) then
      Result := 0
  else
      Result := Round(DstIndex / (DstCount - 1) * (SrcCount - 1));

  if Result < 0 then
      Result := 0
  else if Result >= SrcCount then
      Result := SrcCount - 1;
end;

procedure ZoomLineF(const Source, dest: PLMatrix; const pass, SourceWidth, SourceHeight, DestWidth, DestHeight: TLInt);
var
  j: TLInt;
  SourceIInt, SourceJInt: TLInt;
begin
  { The source column depends only on `pass`; hoisting it out of the row loop
    avoids one division and one Round per destination pixel. }
  SourceIInt := LZoomSourceIndex(pass, DestWidth, SourceWidth);
  for j := 0 to DestHeight - 1 do
    begin
      SourceJInt := LZoomSourceIndex(j, DestHeight, SourceHeight);
      dest^[j, pass] := Source^[SourceJInt, SourceIInt];
    end;
end;

procedure LZoomMatrix(var Source, dest: TLMatrix; const DestWidth, DestHeight: TLInt);
var
  SourceWidth, SourceHeight: TLInt;
  SourceP, DestP: PLMatrix;
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: TLInt);
  begin
    ZoomLineF(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
  end;
{$ENDIF FPC}
{$IFNDEF Parallel}
  procedure DoFor;
  var
    pass: TLInt;
  begin
    for pass := 0 to DestWidth - 1 do
        ZoomLineF(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
  end;
{$ENDIF Parallel}


begin
  { Degenerate requests used to allocate the destination and then skip the
    fill loop, returning a matrix of zeros.  Reject impossible sizes and make
    the one-row / one-column / one-pixel cases use the normal mapping path. }
  if (DestWidth <= 0) or (DestHeight <= 0) then
    begin
      SetLength(dest, 0, 0);
      Exit;
    end;
  if length(Source) = 0 then
    begin
      SetLength(dest, 0, 0);
      Exit;
    end;

  SourceHeight := length(Source);
  SourceWidth := length(Source[0]);
  SetLength(dest, DestHeight, DestWidth);
  if SourceWidth = 0 then
      Exit;

  SourceP := @Source;
  DestP := @dest;

{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(Nested_ParallelFor, 0, DestWidth - 1);
{$ELSE FPC}
  DelphiParallelFor(0, DestWidth - 1, procedure(pass: TLInt)
    begin
      ZoomLineF(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

procedure ZoomLineI(const Source, dest: PLIMatrix; const pass, SourceWidth, SourceHeight, DestWidth, DestHeight: TLInt);
var
  j: TLInt;
  SourceIInt, SourceJInt: TLInt;
begin
  SourceIInt := LZoomSourceIndex(pass, DestWidth, SourceWidth);
  for j := 0 to DestHeight - 1 do
    begin
      SourceJInt := LZoomSourceIndex(j, DestHeight, SourceHeight);
      dest^[j, pass] := Source^[SourceJInt, SourceIInt];
    end;
end;

procedure LZoomMatrix(var Source, dest: TLIMatrix; const DestWidth, DestHeight: TLInt);
var
  SourceWidth, SourceHeight: TLInt;
  SourceP, DestP: PLIMatrix;
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: TLInt);
  begin
    ZoomLineI(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
  end;
{$ENDIF FPC}
{$IFNDEF Parallel}
  procedure DoFor;
  var
    pass: TLInt;
  begin
    for pass := 0 to DestWidth - 1 do
        ZoomLineI(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
  end;
{$ENDIF Parallel}


begin
  if (DestWidth <= 0) or (DestHeight <= 0) then
    begin
      SetLength(dest, 0, 0);
      Exit;
    end;
  if length(Source) = 0 then
    begin
      SetLength(dest, 0, 0);
      Exit;
    end;

  SourceHeight := length(Source);
  SourceWidth := length(Source[0]);
  SetLength(dest, DestHeight, DestWidth);
  if SourceWidth = 0 then
      Exit;

  SourceP := @Source;
  DestP := @dest;

{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(Nested_ParallelFor, 0, DestWidth - 1);
{$ELSE FPC}
  DelphiParallelFor(0, DestWidth - 1, procedure(pass: TLInt)
    begin
      ZoomLineI(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

procedure ZoomLineB(const Source, dest: PLBMatrix; const pass, SourceWidth, SourceHeight, DestWidth, DestHeight: TLInt);
var
  j: TLInt;
  SourceIInt, SourceJInt: TLInt;
begin
  SourceIInt := LZoomSourceIndex(pass, DestWidth, SourceWidth);
  for j := 0 to DestHeight - 1 do
    begin
      SourceJInt := LZoomSourceIndex(j, DestHeight, SourceHeight);
      dest^[j, pass] := Source^[SourceJInt, SourceIInt];
    end;
end;

procedure LZoomMatrix(var Source, dest: TLBMatrix; const DestWidth, DestHeight: TLInt);
var
  SourceWidth, SourceHeight: TLInt;
  SourceP, DestP: PLBMatrix;
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: TLInt);
  begin
    ZoomLineB(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
  end;
{$ENDIF FPC}
{$IFNDEF Parallel}
  procedure DoFor;
  var
    pass: TLInt;
  begin
    for pass := 0 to DestWidth - 1 do
        ZoomLineB(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
  end;
{$ENDIF Parallel}


begin
  if (DestWidth <= 0) or (DestHeight <= 0) then
    begin
      SetLength(dest, 0, 0);
      Exit;
    end;
  if length(Source) = 0 then
    begin
      SetLength(dest, 0, 0);
      Exit;
    end;

  SourceHeight := length(Source);
  SourceWidth := length(Source[0]);
  SetLength(dest, DestHeight, DestWidth);
  if SourceWidth = 0 then
      Exit;

  SourceP := @Source;
  DestP := @dest;

{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(Nested_ParallelFor, 0, DestWidth - 1);
{$ELSE FPC}
  DelphiParallelFor(0, DestWidth - 1, procedure(pass: TLInt)
    begin
      ZoomLineB(SourceP, DestP, pass, SourceWidth, SourceHeight, DestWidth, DestHeight);
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

procedure LSaveVec(var Source: TLVec; dest: TCore_Stream);
var
  w: TLInt;
begin
  w := length(Source);
  dest.write(w, SizeOf(TLInt));
  // An empty vector has no element 0; writing the header alone is correct.
  if w > 0 then
      dest.write(Source[0], w * SizeOf(TLFloat));
end;

procedure LLoadVec(Source: TCore_Stream; var dest: TLVec);
var
  w: TLInt;
begin
  Source.read(w, SizeOf(TLInt));
  // A negative or absurd count from a corrupt stream must not reach SetLength.
  if (w < 0) or (w > MaxInt div SizeOf(TLFloat)) then
      RaiseInfo('LLoadVec: invalid vector length %d', [w]);
  SetLength(dest, w);
  if w > 0 then
      Source.read(dest[0], w * SizeOf(TLFloat));
end;

procedure LSaveVec(var Source: TLIVec; dest: TCore_Stream);
var
  w: TLInt;
begin
  w := length(Source);
  dest.write(w, SizeOf(TLInt));
  dest.write(Source[0], w * SizeOf(TLInt));
end;

procedure LLoadVec(Source: TCore_Stream; var dest: TLIVec);
var
  w: TLInt;
begin
  Source.read(w, SizeOf(TLInt));
  if (w < 0) or (w > MaxInt div SizeOf(TLInt)) then
      RaiseInfo('LLoadVec: invalid vector length %d', [w]);
  SetLength(dest, w);
  if w > 0 then
      Source.read(dest[0], w * SizeOf(TLInt));
end;

procedure LSaveMatrix(var Source: TLMatrix; dest: TCore_Stream);
var
  j: TLInt;
  w, h: TLInt;
begin
  h := length(Source);
  // A zero-row matrix has no first row to measure.
  if h > 0 then
      w := length(Source[0])
  else
      w := 0;
  dest.write(h, SizeOf(TLInt));
  dest.write(w, SizeOf(TLInt));

  for j := 0 to h - 1 do
      if w > 0 then
          dest.write(Source[j][0], w * SizeOf(TLFloat));
end;

procedure LLoadMatrix(Source: TCore_Stream; var dest: TLMatrix);
var
  j: TLInt;
  w, h: TLInt;
begin
  Source.read(h, SizeOf(TLInt));
  Source.read(w, SizeOf(TLInt));
  if (h < 0) or (w < 0) or (h > MaxInt div SizeOf(TLFloat)) then
      RaiseInfo('LLoadMatrix: invalid matrix size %dx%d', [h, w]);
  SetLength(dest, h, w);

  for j := 0 to h - 1 do
      if w > 0 then
          Source.read(dest[j][0], w * SizeOf(TLFloat));
end;

procedure LSaveMatrix(var Source: TLIMatrix; dest: TCore_Stream);
var
  j: TLInt;
  w, h: TLInt;
begin
  h := length(Source);
  if h > 0 then
      w := length(Source[0])
  else
      w := 0;
  dest.write(h, SizeOf(TLInt));
  dest.write(w, SizeOf(TLInt));

  for j := 0 to h - 1 do
      if w > 0 then
          dest.write(Source[j][0], w * SizeOf(TLInt));
end;

procedure LLoadMatrix(Source: TCore_Stream; var dest: TLIMatrix);
var
  j: TLInt;
  w, h: TLInt;
begin
  Source.read(h, SizeOf(TLInt));
  Source.read(w, SizeOf(TLInt));
  if (h < 0) or (w < 0) or (h > MaxInt div SizeOf(TLInt)) then
      RaiseInfo('LLoadMatrix: invalid matrix size %dx%d', [h, w]);
  SetLength(dest, h, w);

  for j := 0 to h - 1 do
      if w > 0 then
          Source.read(dest[j][0], w * SizeOf(TLInt));
end;

procedure LSaveMatrix(var Source: TLBMatrix; dest: TCore_Stream);
var
  j: TLInt;
  w, h: TLInt;
begin
  h := length(Source);
  if h > 0 then
      w := length(Source[0])
  else
      w := 0;
  dest.write(h, SizeOf(TLInt));
  dest.write(w, SizeOf(TLInt));

  for j := 0 to h - 1 do
      if w > 0 then
          dest.write(Source[j][0], w);
end;

procedure LLoadMatrix(Source: TCore_Stream; var dest: TLBMatrix);
var
  j: TLInt;
  w, h: TLInt;
begin
  Source.read(h, SizeOf(TLInt));
  Source.read(w, SizeOf(TLInt));
  if (h < 0) or (w < 0) then
      RaiseInfo('LLoadMatrix: invalid matrix size %dx%d', [h, w]);
  SetLength(dest, h, w);

  for j := 0 to h - 1 do
      if w > 0 then
          Source.read(dest[j][0], w);
end;

function LDA(const M: TLMatrix; const cv: TLVec; const Nclass: TLInt; var sInfo: TPascalString; var output: TLMatrix): Boolean;
var
  rInfo: TLInt;
  buff: TLMatrix;
  w, h, cl, j: TLInt;
begin
  h := length(M);
  if h = 0 then
    begin
      sInfo := 'empty training matrix';
      Result := False;
      Exit;
    end;
  w := length(M[0]);
  cl := length(cv);
  // The copy loop assumes one label per row and a non-empty row width.
  if (w = 0) or (cl <> h) or (Nclass < 2) then
    begin
      sInfo := 'invalid training matrix or label vector';
      Result := False;
      Exit;
    end;
  for j := 0 to h - 1 do
    if length(M[j]) < w then
      begin
        sInfo := 'ragged training matrix';
        Result := False;
        Exit;
      end;
  SetLength(buff, h, w + 1);
  for j := 0 to length(M) - 1 do
    begin
      CopyPtr(@M[j][0], @buff[j][0], w * SizeOf(TLFloat));
      buff[j][w] := cv[j];
    end;

  FisherLDAN(buff, h, w, Nclass, rInfo, output);

  SetLength(buff, 0, 0);

  case rInfo of
    1: sInfo := 'task is solved';
    2: sInfo := 'there was a multicollinearity in training set, but task has been solved';
    -1: sInfo := 'incorrect parameters was passed (NPoints<0, NVars<1, NClasses<2)';
    -2: sInfo := 'there is a point with class number outside of [0..NClasses-1]';
    -4: sInfo := 'internal EVD subroutine hasn''''t converged';
    else sInfo := 'unknow';
  end;

  Result := rInfo in [1, 2];
end;

function LDA(const M: TLMatrix; const cv: TLVec; const Nclass: TLInt; var sInfo: TPascalString; var output: TLVec): Boolean;
var
  rInfo: TLInt;
  buff: TLMatrix;
  w, h, cl, j: TLInt;
begin
  h := length(M);
  if h = 0 then
    begin
      sInfo := 'empty training matrix';
      Result := False;
      Exit;
    end;
  w := length(M[0]);
  cl := length(cv);
  // The copy loop assumes one label per row and a non-empty row width.
  if (w = 0) or (cl <> h) or (Nclass < 2) then
    begin
      sInfo := 'invalid training matrix or label vector';
      Result := False;
      Exit;
    end;
  for j := 0 to h - 1 do
    if length(M[j]) < w then
      begin
        sInfo := 'ragged training matrix';
        Result := False;
        Exit;
      end;
  SetLength(buff, h, w + 1);
  for j := 0 to length(M) - 1 do
    begin
      CopyPtr(@M[j][0], @buff[j][0], w * SizeOf(TLFloat));
      buff[j][w] := cv[j];
    end;

  { The label column holds values 0..Nclass-1.  Passing Nclass+1 here made
    ALGLIB treat one extra, empty class as valid, which polluted the within-
    class scatter estimate and changed the returned discriminant. }
  FisherLDA(buff, h, w, Nclass, rInfo, output);

  SetLength(buff, 0, 0);

  case rInfo of
    1: sInfo := 'task is solved';
    2: sInfo := 'there was a multicollinearity in training set, but task has been solved';
    -1: sInfo := 'incorrect parameters was passed (NPoints<0, NVars<1, NClasses<2)';
    -2: sInfo := 'there is a point with class number outside of [0..NClasses-1]';
    -4: sInfo := 'internal EVD subroutine hasn''''t converged';
    else sInfo := 'unknow';
  end;

  Result := rInfo in [1, 2];
end;

function PCAParamsValid(const buff: TLMatrix; const NPoints, NVars: TLInt): Boolean;
var
  i: TLInt;
begin
  Result := False;
  if (NPoints < 0) or (NVars < 1) or (NPoints > length(buff)) then
      Exit;
  for i := 0 to NPoints - 1 do
    if length(buff[i]) < NVars then
        Exit;
  Result := True;
end;

function PCA(const buff: TLMatrix; const NPoints, NVars: TLInt; var v: TLVec; var M: TLMatrix): TLInt;
begin
  if not PCAParamsValid(buff, NPoints, NVars) then
    begin
      Result := -1;
      Exit;
    end;
  PCABuildBasis(buff, NPoints, NVars, Result, v, M);
end;

function PCA(const buff: TLMatrix; const NPoints, NVars: TLInt; var M: TLMatrix): TLInt;
var
  s: TLVec;
begin
  if not PCAParamsValid(buff, NPoints, NVars) then
    begin
      Result := -1;
      Exit;
    end;
  PCABuildBasis(buff, NPoints, NVars, Result, s, M);
end;

function KMeans(const Source: TLMatrix; const NVars, k: TLInt; var KArray: TLMatrix; var kIndex: TLIVec): Boolean;
var
  bakseed: TLInt;
begin
  bakseed := GetMT19937Seed;
  SetMT19937Seed(0);
  try
      Result := KMeansCluster(Source, NVars, k, 1, KArray, kIndex) = 1;
  finally
      SetMT19937Seed(bakseed);
  end;
end;

function LMatrix(const L1, l2: TLInt): TLMatrix;
begin
  SetLength(Result, L1, l2);
end;

function LBMatrix(const L1, l2: TLInt): TLBMatrix;
begin
  SetLength(Result, L1, l2);
end;

function LIMatrix(const L1, l2: TLInt): TLIMatrix;
begin
  SetLength(Result, L1, l2);
end;

function ExpressionToLMatrix(w, h: TLInt; const s: TPascalString; const_vl: THashVariantList): TLMatrix;
var
  EM: TExpressionValueMatrix;
  i, j: TLInt;
begin
  SetLength(Result, 0, 0);
  EM := EvaluateExpressionMatrix(w, h, s, const_vl);
  if length(EM) = 0 then
      Exit;

  SetLength(Result, h, w);
  for j := 0 to h - 1 do
    for i := 0 to w - 1 do
        Result[j, i] := EM[j, i];
  SetLength(EM, 0, 0);
end;

function ExpressionToLMatrix(w, h: TLInt; const s: TPascalString): TLMatrix;
begin
  Result := ExpressionToLMatrix(w, h, s, nil);
end;

function LMatrix_Centroid(dim: TLInt; M: TLMatrix): TLVec;
var
  f: TLFloat;
  i, j: Integer;
begin
  Result := LVec(dim);
  if length(M) = 0 then
      Exit;
  // The column loop would read past a narrower row.
  if (dim > 0) and (dim > length(M[0])) then
      RaiseInfo('LMatrix_Centroid: dim %d exceeds row width %d', [dim, length(M[0])]);
  f := 1.0 / length(M);

  for j := 0 to dim - 1 do
    for i := 0 to length(M) - 1 do
        Result[j] := Result[j] + M[i, j];

  for j := 0 to dim - 1 do
      Result[j] := Result[j] * f;
end;

function Compute_Minimized_Distance_Index_From_LMatrix(v: TLVec; dim: TLInt; M: TLMatrix): TLInt;
var
  dist_vec: TLVec;
  i: TLInt;
begin
  dist_vec := LVec(length(M));
  for i := 0 to length(M) - 1 do
    begin
      dist_vec[i] := Abs(
{$IFDEF SSE_Optimize_Disntance_Compute}
      SSE_Distance_D(dim, @v[0], @M[i, 0])
{$ELSE SSE_Optimize_Disntance_Compute}
      Pascal_Distance_D(dim, @v[0], @M[i, 0])
{$ENDIF SSE_Optimize_Disntance_Compute}
      );
    end;
  Result := LMinVecIndex(dist_vec);
  SetLength(dist_vec, 0);
end;

function Compute_Minimized_Distance_Index_From_LMatrix(v: TLVec; dim: TLInt; M: TLMatrix; var dist: TLFloat): TLInt;
var
  dist_vec: TLVec;
  i: TLInt;
begin
  dist := -1;
  dist_vec := LVec(length(M));
  for i := 0 to length(M) - 1 do
    begin
      dist_vec[i] := Abs(
{$IFDEF SSE_Optimize_Disntance_Compute}
      SSE_Distance_D(dim, @v[0], @M[i, 0])
{$ELSE SSE_Optimize_Disntance_Compute}
      Pascal_Distance_D(dim, @v[0], @M[i, 0])
{$ENDIF SSE_Optimize_Disntance_Compute}
      );
    end;
  Result := LMinVecIndex(dist_vec);
  dist := dist_vec[Result];
  SetLength(dist_vec, 0);
end;

function Auto_Cluster(L: TLearn; var cluster_num: TLInt): TLIVec;
var
  kd: TKDTree;
  i: TLInt;
  p: PKDTree_Node;
begin
  if L = nil then
      RaiseInfo('Auto_Cluster: nil learn engine');
  if L.Count = 0 then
    begin
      cluster_num := 0;
      Result := nil;
      Exit;
    end;
  cluster_num := Round(sqrt(L.Count div 2)); // magic cluster
  if cluster_num < 2 then
      cluster_num := 2;
  kd := L.BuildKDTree_Cluster(cluster_num, True);
  SetLength(Result, L.Count);
  for i := 0 to L.Count - 1 do
    begin
      p := kd.Search(L[i]^.m_in);
      // An empty or dimension-mismatched tree returns nil.
      if p <> nil then
          Result[i] := p^.Vec^.index
      else
          Result[i] := -1;
    end;
  DisposeObject(kd);
end;

function KMean_Cluster(L: TLearn; cluster_num: TLInt): TLIVec;
var
  kd: TKDTree;
  i: TLInt;
  p: PKDTree_Node;
begin
  if L = nil then
      RaiseInfo('KMean_Cluster: nil learn engine');
  if L.Count = 0 then
    begin
      Result := nil;
      Exit;
    end;
  kd := L.BuildKDTree_Cluster(cluster_num, True);
  SetLength(Result, L.Count);
  for i := 0 to L.Count - 1 do
    begin
      p := kd.Search(L[i]^.m_in);
      if p <> nil then
          Result[i] := p^.Vec^.index
      else
          Result[i] := -1;
    end;
  DisposeObject(kd);
end;

{$ENDREGION 'extAPI'}
