{ ****************************************************************************** }
{ * Sobol low-discrepancy sequence (port of NLopt's sobolseq.c)                * }
{ *                                                                            * }
{ * Supplies the quasi-random point generator used by the *_LDS variants of    * }
{ * MLSL (GN_MLSL_LDS / GD_MLSL_LDS / G_MLSL_LDS).  A sequence of dimension     * }
{ * sdim (1..SOBOL_MAXDIM = 1111) is built from the primitive binary           * }
{ * polynomials in SOBOL_A and the starting direction numbers in SOBOL_MINIT;  * }
{ * both tables are generated from nlopt\src\util\soboldata.h by                * }
{ * tools\gen_sobol_data.ps1, never copied by hand.                            * }
{ *                                                                            * }
{ * The 32-bit fixed-point arithmetic of the original is reproduced exactly:   * }
{ * x[i] is kept as a LongWord whose binary point sits after bit b[i], and one * }
{ * step XORs the direction number selected by the rightmost zero bit of the   * }
{ * point counter into it.  The sequence therefore matches the C library       * }
{ * bit for bit, which is what makes an end-to-end MLSL_LDS comparison with    * }
{ * nlopt.dll meaningful.                                                      * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.Sobol;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types;

type
  { Sobol generator.  Construction never fails: an out-of-range dimension
    (0 or > SOBOL_MAXDIM) yields an inert object whose Valid method returns
    False, mirroring nlopt_sobol_create returning NULL.  Callers then fall back
    to pseudo-random sampling exactly as mlsl.c does. }
  TNloptSobol = class(TCore_InterfacedObject_Intermediate)
  private
    FDim: Integer;
    FValid: Boolean;
    FData: array of LongWord;   { 32 direction levels, FDim entries per level }
    FX: array of LongWord;      { current point, fixed point after bit FB[i] }
    FB: array of Integer;
    FN: LongWord;               { number of points generated so far }
    procedure Set_Up;
    { One step of the recurrence.  Returns False when the 32-bit counter is
      exhausted (2^32-1 points), which needs a 64-bit version to go further. }
    function Gen_01(var x: TLVec): Boolean;
  public
    constructor Create(const sdim: Integer);

    function Valid: Boolean;
    function Dim_Count: Integer;

    { Next point in (0,1)^sdim.  x is resized to sdim when it is shorter;
      an inert generator leaves x untouched. }
    procedure Next_01(var x: TLVec);

    { Next point scaled onto [lb[i], ub[i]].  lb and ub are 0-based arrays. }
    procedure Next(lb, ub: PLFloat; var x: TLVec);

    { Discard npts points.  Mirrors nlopt_sobol_skip: the count of points to
      skip is reduced to the largest power of two smaller than npts, as
      suggested by Joe and Kuo.  x is used as scratch space. }
    procedure Skip(const npts: Integer; var x: TLVec);
  end;

implementation

{$I Z.Learn.NLOPT.Sobol_Data.inc}

{ Position of the rightmost (least significant) zero bit of av, in 0..31.
  Equivalent to __builtin_ctz(~av) used by the C code, written as a loop so
  no magic constant or compiler intrinsic is required. }
function Right_Zero_32(const av: LongWord): Integer;
var
  v: LongWord;
begin
  v := av;
  Result := 0;
  while (v and 1) <> 0 do
    begin
      Inc(Result);
      v := v shr 1;
    end;
end;

constructor TNloptSobol.Create(const sdim: Integer);
begin
  inherited Create;
  FDim := sdim;
  FValid := (sdim >= 1) and (sdim <= SOBOL_MAXDIM);
  if FValid then
    Set_Up;
end;

procedure TNloptSobol.Set_Up;
var
  i, j, k, deg, t: Integer;
  a, av: LongWord;
  idx, idx2: Integer;
begin
  SetLength(FData, 32 * FDim);
  SetLength(FX, FDim);
  SetLength(FB, FDim);

  { Dimension 1 (index 0) is the special-case Sobol sequence: every direction
    number equals 1, which yields the van der Corput sequence in base 2. }
  for j := 0 to 31 do
    FData[j * FDim] := 1;

  for i := 1 to FDim - 1 do
    begin
      av := SOBOL_A[i - 1];

      { deg is the degree of the primitive polynomial, i.e. the position of
        its most significant set bit. }
      deg := 0;
      a := av;
      while a <> 0 do
        begin
          Inc(deg);
          a := a shr 1;
        end;
      Dec(deg);

      { The first deg direction numbers come straight from the table. }
      for j := 0 to deg - 1 do
        FData[j * FDim + i] := SOBOL_MINIT[j * SOBOL_COLS + (i - 1)];

      { The rest follow the recurrence of Bratley and Fox:
        m_j = m_(j-d) XOR sum over k of a_k * m_(j-d+k) * 2^(d-k). }
      { Subscripts are spelled with parentheses: Delphi comments do not nest,
        so a brace inside a brace comment ends it. }
      for j := deg to 31 do
        begin
          a := av;
          idx := j * FDim + i;
          FData[idx] := FData[(j - deg) * FDim + i];
          for k := 0 to deg - 1 do
            begin
              idx2 := (j - deg + k) * FDim + i;
              FData[idx] := FData[idx] xor (((a and 1) * FData[idx2]) shl (deg - k));
              a := a shr 1;
            end;
        end;
    end;

  for i := 0 to FDim - 1 do
    begin
      FX[i] := 0;
      FB[i] := 0;
    end;
  FN := 0;
end;

function TNloptSobol.Valid: Boolean;
begin
  Result := FValid;
end;

function TNloptSobol.Dim_Count: Integer;
begin
  Result := FDim;
end;

function TNloptSobol.Gen_01(var x: TLVec): Boolean;
var
  c, b, i: Integer;
  d: Int64;
begin
  { n == 2^32-1 would need the 64-bit version of the sequence. }
  if FN = High(LongWord) then
    Exit(False);

  c := Right_Zero_32(FN);
  Inc(FN);

  for i := 0 to FDim - 1 do
    begin
      b := FB[i];
      if b >= c then
        begin
          { The binary point of x[i] is already at or beyond position c, so the
            direction number can be used without renormalising x[i]. }
          FX[i] := FX[i] xor (FData[c * FDim + i] shl (b - c));
          d := Int64(1) shl (b + 1);
        end
      else
        begin
          { x[i] must be shifted up first, and its binary point moves to c. }
          FX[i] := (FX[i] shl (c - b)) xor FData[c * FDim + i];
          FB[i] := c;
          d := Int64(1) shl (c + 1);
        end;
      { The C code divides by the 32-bit value "1U << (b+1)".  Using Int64
        keeps the b = 31 case exact instead of wrapping to 1, but that point is
        unreachable before 2^31 samples. }
      x[i] := FX[i] / d;
    end;
  Result := True;
end;

procedure TNloptSobol.Next_01(var x: TLVec);
var
  i: Integer;
begin
  if not FValid then
    Exit;
  if Length(x) < FDim then
    SetLength(x, FDim);
  if not Gen_01(x) then
    { nlopt_sobol_next01 falls back on pseudo-random numbers when the sequence
      is exhausted; the same fallback keeps the sampler usable. }
    for i := 0 to FDim - 1 do
      x[i] := NLOPT_URand(0.0, 1.0);
end;

procedure TNloptSobol.Next(lb, ub: PLFloat; var x: TLVec);
var
  i: Integer;
begin
  if not FValid then
    Exit;
  Next_01(x);
  for i := 0 to FDim - 1 do
    x[i] := lb[i] + (ub[i] - lb[i]) * x[i];
end;

procedure TNloptSobol.Skip(const npts: Integer; var x: TLVec);
var
  k: Integer;
begin
  if not FValid then
    Exit;
  { Gen_01 writes sdim entries, so the scratch vector has to be large enough. }
  if Length(x) < FDim then
    SetLength(x, FDim);
  k := 1;
  while (k * 2) < npts do
    k := k * 2;
  while k > 0 do
    begin
      Gen_01(x);
      Dec(k);
    end;
end;

end.
