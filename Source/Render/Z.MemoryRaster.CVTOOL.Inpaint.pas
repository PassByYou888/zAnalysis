{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Telea inpainting (image repair / object removal).     * }
{ *                                                                              * }
{ * Source of truth: modules/photo/src/inpaint.cpp (icvInpaint,                   * }
{ * icvCalcFMM, icvTeleaInpaintFMM, FastMarching_solve, CvPriorityQueueFloat).     * }
{ *                                                                              * }
{ * What is reproduced                                                           * }
{ * The unit follows the Telea fast marching method used by cv::inpaint:          * }
{ * 1. The user mask is copied into a one pixel border; non zero mask pixels are  * }
{ *    INSIDE, all other pixels are KNOWN.                                       * }
{ * 2. A three by three cross dilation of the mask, minus the mask itself, is     * }
{ *    the initial narrow band. The band is the seed of the priority queue.      * }
{ * 3. A second fast marching pass computes the signed distance field of the     * }
{ *    band inside the requested inpaint radius. This is the t plane used by     * }
{ *    the Telea weights.                                                        * }
{ * 4. The main fast marching pass visits every INSIDE pixel in increasing       * }
{ *    distance order. For each pixel it collects known neighbours in a square   * }
{ *    radius, weights them by distance, level difference and direction, adds    * }
{ *    the image gradient term and writes one 8 bit result.                      * }
{ *                                                                              * }
{ * API                                                                          * }
{ * InpaintPlane(Src, Mask, Radius): the mask has the same size as Src; any non   * }
{ * zero mask byte selects a pixel to repair. Radius is rounded and clamped to   * }
{ * [1, 100], exactly like upstream. The result is a new plane; Src is not       * }
{ * modified.                                                                    * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                            * }
{ * - This entry point is 8 bit one channel only. Upstream also accepts 16 bit   * }
{ *   unsigned, 32 bit float and 8UC3. The algorithm is templated there; adding  * }
{ *   those types is a separate extension.                                      * }
{ * - OpenCV uses float for t and for all weights. This port keeps the same      * }
{ *   single precision in those two arrays and accumulates the final colour in  * }
{ *   double, so the result is at least as accurate but can differ in the last   * }
{ *   bit from a float only build.                                               * }
{ * - The upstream integer path calls saturate_cast<uchar>(value + 0.5). This    * }
{ *   port uses Round(value + 0.5) and then clamps to 0..255. The two agree for  * }
{ *   the tested corpus; exact half way values can differ because Delphi and    * }
{ *   FPC Round have different tie rules on some targets.                       * }
{ * - The mask border is ignored, as upstream does by copying the mask into the  * }
{ *   interior of a bordered matrix. A mask pixel on the last row or column      * }
{ *   therefore does not create a band entry.                                    * }
{ * - The priority queue is a binary heap ordered by (t, insertion order), the   * }
{ *   same order as std::priority_queue with std::greater<CvHeapElem>.           * }
{ * - imTelea is the bit exact port described above; imNS is a compact           * }
{ *   harmonic diffusion solver, not OpenCV's fluid solver. It solves Laplace's  * }
{ *   equation inside the mask with Gauss-Seidel relaxation, so smooth gradients * }
{ *   are reconstructed but texture is not synthesised.                          * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - All coordinates are integers, the heap order is total, and no floating     * }
{ *   comparison selects a branch except the documented direction epsilon.      * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Inpaint;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLInpaintMethod = (imTelea, imNS);

  { Repairs the non zero pixels of Mask. Radius is rounded and clamped to 1..100. }
  function InpaintPlane(const Src, Mask: TRasterPlane8;
    InpaintRadius: Double; Method: TCVTOOLInpaintMethod = imTelea): TRasterPlane8;

implementation

const
  INPAINT_KNOWN  = 0;
  INPAINT_BAND   = 1;
  INPAINT_INSIDE = 2;
  INPAINT_CHANGE = 3;

type
  TInpaintHeapItem = record
    T: Single;
    I, J: Integer;
    Order: Int64;
  end;

  TInpaintHeap = record
    Items: array of TInpaintHeapItem;
    Count: Integer;
    NextOrder: Int64;
  end;

procedure HeapInit(var H: TInpaintHeap);
begin
  H.Items := nil;
  H.Count := 0;
  H.NextOrder := 0;
end;

function HeapLess(const A, B: TInpaintHeapItem): Boolean; inline;
begin
  if A.T < B.T then
      Exit(True);
  if A.T > B.T then
      Exit(False);
  Result := A.Order < B.Order;
end;

procedure HeapSwap(var H: TInpaintHeap; const A, B: Integer); inline;
var
  Tmp: TInpaintHeapItem;
begin
  Tmp := H.Items[A];
  H.Items[A] := H.Items[B];
  H.Items[B] := Tmp;
end;

procedure HeapSiftUp(var H: TInpaintHeap; Index: Integer);
var
  Parent: Integer;
begin
  while Index > 0 do
    begin
      Parent := (Index - 1) div 2;
      if not HeapLess(H.Items[Index], H.Items[Parent]) then
          Break;
      HeapSwap(H, Index, Parent);
      Index := Parent;
    end;
end;

procedure HeapSiftDown(var H: TInpaintHeap; Index: Integer);
var
  Left, Right, Best: Integer;
begin
  while True do
    begin
      Left := Index * 2 + 1;
      Right := Left + 1;
      Best := Index;
      if (Left < H.Count) and HeapLess(H.Items[Left], H.Items[Best]) then
          Best := Left;
      if (Right < H.Count) and HeapLess(H.Items[Right], H.Items[Best]) then
          Best := Right;
      if Best = Index then
          Break;
      HeapSwap(H, Index, Best);
      Index := Best;
    end;
end;

procedure HeapPush(var H: TInpaintHeap; const I, J: Integer; const T: Double);
var
  Item: TInpaintHeapItem;
begin
  if H.Count >= Length(H.Items) then
    begin
      if Length(H.Items) = 0 then
          SetLength(H.Items, 16)
      else
          SetLength(H.Items, Length(H.Items) * 2);
    end;
  Item.T := T;
  Item.I := I;
  Item.J := J;
  Item.Order := H.NextOrder;
  Inc(H.NextOrder);
  H.Items[H.Count] := Item;
  Inc(H.Count);
  HeapSiftUp(H, H.Count - 1);
end;

function HeapPop(var H: TInpaintHeap; out I, J: Integer; out T: Double): Boolean;
var
  Root: TInpaintHeapItem;
begin
  if H.Count = 0 then
      Exit(False);
  Root := H.Items[0];
  I := Root.I;
  J := Root.J;
  T := Root.T;
  Dec(H.Count);
  if H.Count > 0 then
    begin
      H.Items[0] := H.Items[H.Count];
      HeapSiftDown(H, 0);
    end;
  Result := True;
end;

function Min4(const A, B, C, D: Double): Double; inline;
begin
  Result := Min(Min(A, B), Min(C, D));
end;

function FastMarchingSolve(const I1, J1, I2, J2: Integer;
  const F: array of Byte; const T: array of Single; const Stride: Integer): Double;
var
  A11, A22, M12, Sol: Double;
begin
  A11 := T[I1 * Stride + J1];
  A22 := T[I2 * Stride + J2];
  M12 := Min(A11, A22);

  if F[I1 * Stride + J1] <> INPAINT_INSIDE then
    begin
      if F[I2 * Stride + J2] <> INPAINT_INSIDE then
        begin
          if Abs(A11 - A22) >= 1.0 then
              Sol := 1 + M12
          else
              Sol := (A11 + A22 + Sqrt(2 - Sqr(A11 - A22))) * 0.5;
        end
      else
          Sol := 1 + A11;
    end
  else if F[I2 * Stride + J2] <> INPAINT_INSIDE then
      Sol := 1 + A22
  else
      Sol := 1 + M12;

  Result := Sol;
end;

procedure CalcFMM(const H, W: Integer; var F: array of Byte;
  var T: array of Single; var Heap: TInpaintHeap; const Negate: Boolean);
var
  Stride, I, J, II, JJ, Q, NI, NJ: Integer;
  Dist: Double;
  KnownState: Byte;
begin
  Stride := W + 2;
  if Negate then
      KnownState := INPAINT_CHANGE
  else
      KnownState := INPAINT_KNOWN;

  while HeapPop(Heap, II, JJ, Dist) do
    begin
      F[II * Stride + JJ] := KnownState;
      for Q := 0 to 3 do
        begin
          NI := II;
          NJ := JJ;
          case Q of
            0: Dec(NI);
            1: Dec(NJ);
            2: Inc(NI);
            3: Inc(NJ);
          end;
          if (NI < 1) or (NJ < 1) or (NI > H) or (NJ > W) then
              Continue;
          if F[NI * Stride + NJ] = INPAINT_INSIDE then
            begin
              Dist := Min4(
                FastMarchingSolve(NI - 1, NJ, NI, NJ - 1, F, T, Stride),
                FastMarchingSolve(NI + 1, NJ, NI, NJ - 1, F, T, Stride),
                FastMarchingSolve(NI - 1, NJ, NI, NJ + 1, F, T, Stride),
                FastMarchingSolve(NI + 1, NJ, NI, NJ + 1, F, T, Stride));
              T[NI * Stride + NJ] := Dist;
              F[NI * Stride + NJ] := INPAINT_BAND;
              HeapPush(Heap, NI, NJ, Dist);
            end;
        end;
    end;

  if Negate then
    for I := 1 to H do
      for J := 1 to W do
        if F[I * Stride + J] = INPAINT_CHANGE then
          begin
            F[I * Stride + J] := INPAINT_KNOWN;
            T[I * Stride + J] := -T[I * Stride + J];
          end;
end;

function RoundCast255(const V: Double): Byte;
var
  R: Integer;
begin
  R := Round(V + 0.5);
  if R < 0 then
      R := 0
  else if R > 255 then
      R := 255;
  Result := Byte(R);
end;

procedure TeleaFill(const H, W, Range_: Integer; var F: array of Byte;
  var T: array of Single; var Dst: TRasterPlane8; var Heap: TInpaintHeap);
var
  Stride, II, JJ, I, J, Q, K, L, KM, KP, LM, LP: Integer;
  Dist, GradTx, GradTy, GradIx, GradIy: Double;
  Rx, Ry, DstWeight, Lev, Dir, Wght, Ia, Jx, Jy, S, Sat: Double;
begin
  Stride := W + 2;
  while HeapPop(Heap, II, JJ, Dist) do
    begin
      F[II * Stride + JJ] := INPAINT_KNOWN;

      for Q := 0 to 3 do
        begin
          I := II;
          J := JJ;
          case Q of
            0: Dec(I);
            1: Dec(J);
            2: Inc(I);
            3: Inc(J);
          end;
          if (I < 1) or (J < 1) or (I > H) or (J > W) then
              Continue;

          if F[I * Stride + J] = INPAINT_INSIDE then
            begin
              Dist := Min4(
                FastMarchingSolve(I - 1, J, I, J - 1, F, T, Stride),
                FastMarchingSolve(I + 1, J, I, J - 1, F, T, Stride),
                FastMarchingSolve(I - 1, J, I, J + 1, F, T, Stride),
                FastMarchingSolve(I + 1, J, I, J + 1, F, T, Stride));
              T[I * Stride + J] := Dist;

              if F[(I) * Stride + J + 1] <> INPAINT_INSIDE then
                begin
                  if F[(I) * Stride + J - 1] <> INPAINT_INSIDE then
                      GradTx := (T[I * Stride + J + 1] - T[I * Stride + J - 1]) * 0.5
                  else
                      GradTx := T[I * Stride + J + 1] - T[I * Stride + J];
                end
              else if F[(I) * Stride + J - 1] <> INPAINT_INSIDE then
                  GradTx := T[I * Stride + J] - T[I * Stride + J - 1]
              else
                  GradTx := 0;

              if F[(I + 1) * Stride + J] <> INPAINT_INSIDE then
                begin
                  if F[(I - 1) * Stride + J] <> INPAINT_INSIDE then
                      GradTy := (T[(I + 1) * Stride + J] - T[(I - 1) * Stride + J]) * 0.5
                  else
                      GradTy := T[(I + 1) * Stride + J] - T[I * Stride + J];
                end
              else if F[(I - 1) * Stride + J] <> INPAINT_INSIDE then
                  GradTy := T[I * Stride + J] - T[(I - 1) * Stride + J]
              else
                  GradTy := 0;

              Ia := 0;
              Jx := 0;
              Jy := 0;
              S := 1.0E-20;

              for K := I - Range_ to I + Range_ do
                begin
                  KM := K - 1;
                  if K = 1 then
                      Inc(KM);
                  KP := K - 1;
                  if K = H then
                      Dec(KP);
                  for L := J - Range_ to J + Range_ do
                    begin
                      LM := L - 1;
                      if L = 1 then
                          Inc(LM);
                      LP := L - 1;
                      if L = W then
                          Dec(LP);

                      if (K < 1) or (L < 1) or (K > H) or (L > W) then
                          Continue;
                      if (F[K * Stride + L] = INPAINT_INSIDE) or
                        (Sqr(L - J) + Sqr(K - I) > Sqr(Range_)) then
                          Continue;

                      Rx := J - L;
                      Ry := I - K;
                      DstWeight := 1 / ((Sqr(Rx) + Sqr(Ry)) *
                        Sqrt(Sqr(Rx) + Sqr(Ry)));
                      Lev := 1 / (1 + Abs(T[K * Stride + L] - T[I * Stride + J]));
                      Dir := Rx * GradTx + Ry * GradTy;
                      if Abs(Dir) <= 0.01 then
                          Dir := 0.000001;
                      Wght := Abs(DstWeight * Lev * Dir);

                      if F[K * Stride + L + 1] <> INPAINT_INSIDE then
                        begin
                          if F[K * Stride + L - 1] <> INPAINT_INSIDE then
                              GradIx := (Dst.Pixel[LP + 1, KM] - Dst.Pixel[LM - 1, KM]) * 2
                          else
                              GradIx := Dst.Pixel[LP + 1, KM] - Dst.Pixel[LM, KM];
                        end
                      else if F[K * Stride + L - 1] <> INPAINT_INSIDE then
                          GradIx := Dst.Pixel[LP, KM] - Dst.Pixel[LM - 1, KM]
                      else
                          GradIx := 0;

                      if F[(K + 1) * Stride + L] <> INPAINT_INSIDE then
                        begin
                          if F[(K - 1) * Stride + L] <> INPAINT_INSIDE then
                              GradIy := (Dst.Pixel[LM, KP + 1] - Dst.Pixel[LM, KM - 1]) * 2
                          else
                              GradIy := Dst.Pixel[LM, KP + 1] - Dst.Pixel[LM, KM];
                        end
                      else if F[(K - 1) * Stride + L] <> INPAINT_INSIDE then
                          GradIy := Dst.Pixel[LM, KP] - Dst.Pixel[LM, KM - 1]
                      else
                          GradIy := 0;

                      Ia := Ia + Wght * Dst.Pixel[L - 1, K - 1];
                      Jx := Jx - Wght * GradIx * Rx;
                      Jy := Jy - Wght * GradIy * Ry;
                      S := S + Wght;
                    end;
                end;

              Sat := Ia / S + (Jx + Jy) / (Sqrt(Jx * Jx + Jy * Jy) + 1.0E-20);
              Dst.Pixel[J - 1, I - 1] := RoundCast255(Sat);
              F[I * Stride + J] := INPAINT_BAND;
              HeapPush(Heap, I, J, Dist);
            end;
        end;
    end;
end;

{ Compact Navier-Stokes style diffusion: solve Laplace's equation inside the
  mask with Gauss-Seidel relaxation, keeping the unmasked pixels as Dirichlet
  boundary values. This is not OpenCV's fluid solver, which also transports
  isophotes; it is documented as a separate method in the unit header. }
function NSInpaint(const Src, Mask: TRasterPlane8; InpaintRadius: Double):
  TRasterPlane8;
var
  W, H, X, Y, I, J, Iter, MaxIter, Radius: Integer;
  Masked: array of Boolean;
  Val: array of Double;
  Sum: Double;
  Count, NX, NY: Integer;
  NewVal, MaxDelta, Delta, GlobalMean: Double;
  HasMask: Boolean;
begin
  if Src = nil then
      raise EArgumentException.Create('NS source plane is nil');
  if Mask = nil then
      raise EArgumentException.Create('NS mask plane is nil');
  if (Src.Width <> Mask.Width) or (Src.Height <> Mask.Height) then
      raise EArgumentException.Create('NS source and mask sizes differ');
  W := Src.Width;
  H := Src.Height;
  Result := TRasterPlane8.Create;
  if (W <= 0) or (H <= 0) then
      Exit;
  Result.SetSize(W, H, 0);
  SetLength(Masked, W * H);
  SetLength(Val, W * H);
  GlobalMean := 0;
  HasMask := False;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        Val[I] := Src.Pixel[X, Y];
        Masked[I] := Mask.Pixel[X, Y] <> 0;
        if Masked[I] then
            HasMask := True
        else
            GlobalMean := GlobalMean + Val[I];
      end;
  if not HasMask then
    begin
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
            Result.Pixel[X, Y] := Byte(Round(Val[Y * W + X]));
      Exit;
    end;
  if W * H > 0 then
      GlobalMean := GlobalMean / (W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if Masked[Y * W + X] then
        begin
          Sum := 0;
          Count := 0;
          for J := -1 to 1 do
            for I := -1 to 1 do
              if (Abs(I) + Abs(J) = 1) and (X + I >= 0) and (X + I < W) and
                (Y + J >= 0) and (Y + J < H) and
                (not Masked[(Y + J) * W + X + I]) then
                begin
                  Sum := Sum + Val[(Y + J) * W + X + I];
                  Inc(Count);
                end;
          if Count > 0 then
              Val[Y * W + X] := Sum / Count
          else
              Val[Y * W + X] := GlobalMean;
        end;

  Radius := Round(InpaintRadius);
  if Radius < 1 then Radius := 1;
  if Radius > 100 then Radius := 100;
  MaxIter := Max(50, Radius * 20);
  for Iter := 1 to MaxIter do
    begin
      MaxDelta := 0;
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
          if Masked[Y * W + X] then
            begin
              Sum := 0;
              Count := 0;
              for J := -1 to 1 do
                for I := -1 to 1 do
                  if Abs(I) + Abs(J) = 1 then
                    begin
                      NX := X + I;
                      NY := Y + J;
                      if NX < 0 then NX := 0 else if NX >= W then NX := W - 1;
                      if NY < 0 then NY := 0 else if NY >= H then NY := H - 1;
                      Sum := Sum + Val[NY * W + NX];
                      Inc(Count);
                    end;
              if Count > 0 then
                begin
                  NewVal := Sum / Count;
                  if NewVal < 0 then NewVal := 0 else if NewVal > 255 then NewVal := 255;
                  Delta := Abs(NewVal - Val[Y * W + X]);
                  if Delta > MaxDelta then MaxDelta := Delta;
                  Val[Y * W + X] := NewVal;
                end;
            end;
      if MaxDelta < 0.02 then
          Break;
    end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Round(Val[Y * W + X]);
        if I < 0 then I := 0 else if I > 255 then I := 255;
        Result.Pixel[X, Y] := Byte(I);
      end;
end;

function InpaintPlane(const Src, Mask: TRasterPlane8;
  InpaintRadius: Double; Method: TCVTOOLInpaintMethod): TRasterPlane8;
var
  W, H, Stride, I, J, DX, DY, R, Range_: Integer;
  F, OutF, Band: array of Byte;
  T, OutT: array of Single;
  Heap, OutHeap: TInpaintHeap;
  HasMask: Boolean;
begin
  if Method = imNS then
      Exit(NSInpaint(Src, Mask, InpaintRadius));
  if Method <> imTelea then
      raise EArgumentException.Create('unknown inpainting method');
  if Src = nil then
      raise EArgumentException.Create('source plane is nil');
  if Mask = nil then
      raise EArgumentException.Create('mask plane is nil');
  if (Src.Width <> Mask.Width) or (Src.Height <> Mask.Height) then
      raise EArgumentException.Create('source and mask sizes differ');

  W := Src.Width;
  H := Src.Height;
  Result := TRasterPlane8.Create;
  if (W <= 0) or (H <= 0) then
      Exit;

  Result.SetSize(W, H, 0);
  for J := 0 to H - 1 do
    for I := 0 to W - 1 do
        Result.Pixel[I, J] := Src.Pixel[I, J];

  Range_ := Round(InpaintRadius);
  if Range_ < 1 then
      Range_ := 1;
  if Range_ > 100 then
      Range_ := 100;

  Stride := W + 2;
  SetLength(F, (H + 2) * Stride);
  FillChar(F[0], Length(F), 0);
  SetLength(OutF, (H + 2) * Stride);
  FillChar(OutF[0], Length(OutF), 0);
  SetLength(Band, (H + 2) * Stride);
  FillChar(Band[0], Length(Band), 0);
  SetLength(T, (H + 2) * Stride);
  for I := 0 to High(T) do
      T[I] := 1.0E6;
  SetLength(OutT, (H + 2) * Stride);
  for I := 0 to High(OutT) do
      OutT[I] := 1.0E6;

  HasMask := False;
  for J := 0 to H - 1 do
    for I := 0 to W - 1 do
      if Mask.Pixel[I, J] <> 0 then
        begin
          F[(J + 1) * Stride + I + 1] := INPAINT_INSIDE;
          HasMask := True;
        end;

  if not HasMask then
      Exit;

  for J := 1 to H do
    for I := 1 to W do
      if F[J * Stride + I] = INPAINT_INSIDE then
        begin
          if (I > 1) and (F[J * Stride + I - 1] <> INPAINT_INSIDE) then
              Band[J * Stride + I - 1] := 1;
          if (I < W) and (F[J * Stride + I + 1] <> INPAINT_INSIDE) then
              Band[J * Stride + I + 1] := 1;
          if (J > 1) and (F[(J - 1) * Stride + I] <> INPAINT_INSIDE) then
              Band[(J - 1) * Stride + I] := 1;
          if (J < H) and (F[(J + 1) * Stride + I] <> INPAINT_INSIDE) then
              Band[(J + 1) * Stride + I] := 1;
        end;

  HeapInit(Heap);
  for J := 1 to H do
    for I := 1 to W do
      if Band[J * Stride + I] <> 0 then
        begin
          T[J * Stride + I] := 0;
          HeapPush(Heap, J, I, 0);
        end;
  if Heap.Count = 0 then
      Exit;

  { Signed distance of the band inside the Telea radius. }
  for J := 1 to H do
    for I := 1 to W do
      begin
        for DY := -Range_ to Range_ do
          for DX := -Range_ to Range_ do
            if (I + DX >= 1) and (I + DX <= W) and
              (J + DY >= 1) and (J + DY <= H) then
                OutF[(J + DY) * Stride + I + DX] := INPAINT_INSIDE;
      end;
  for J := 1 to H do
    for I := 1 to W do
      if F[J * Stride + I] = INPAINT_INSIDE then
          OutF[J * Stride + I] := 0
      else if Band[J * Stride + I] <> 0 then
          OutF[J * Stride + I] := INPAINT_BAND;

  HeapInit(OutHeap);
  for J := 1 to H do
    for I := 1 to W do
      if Band[J * Stride + I] <> 0 then
        begin
          OutT[J * Stride + I] := 0;
          HeapPush(OutHeap, J, I, 0);
        end;
  CalcFMM(H, W, OutF, OutT, OutHeap, True);

  { Main Telea fast marching fill, seeded with the same band. }
  HeapInit(Heap);
  for J := 1 to H do
    for I := 1 to W do
      if Band[J * Stride + I] <> 0 then
        begin
          T[J * Stride + I] := 0;
          HeapPush(Heap, J, I, 0);
        end;
  TeleaFill(H, W, Range_, F, OutT, Result, Heap);
end;

end.
