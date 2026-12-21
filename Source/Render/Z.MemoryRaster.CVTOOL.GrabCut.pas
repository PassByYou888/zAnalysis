{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : GrabCut foreground extraction.                       * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/grabcut.cpp and                         * }
{ * modules/imgproc/include/opencv2/imgproc/detail/gcgraph.hpp.                  * }
{ *                                                                              * }
{ * Reproduced semantics                                                         * }
{ *   - GMM with five RGB components per class; covariance is regularized with   * }
{ *     a 0.01 diagonal fix, exactly like GMM::endLearning.                      * }
{ *   - The graph uses the same four-neighbour topology (left, up-left, up,      * }
{ *     up-right), gamma=50, lambda=9*gamma, and beta from the average squared   * }
{ *     colour difference over those four directions.                            * }
{ *   - Max-flow is the Boykov-Kolmogorov implementation from gcgraph.hpp:       * }
{ *     grow S/T trees, augment, collect orphans, restore parents.               * }
{ *   - Mask values are the OpenCV constants: 0=GC_BGD, 1=GC_FGD,                * }
{ *     2=GC_PR_BGD, 3=GC_PR_FGD. Definite labels are never overwritten.         * }
{ *   - Rect mode fills the outside with GC_BGD and the inside with GC_PR_FGD;   * }
{ *     mask mode accepts a caller-drawn mask (foreground/background scribbles). * }
{ *                                                                              * }
{ * Deliberate boundaries                                                        * }
{ *   - Grayscale planes are not accepted as a substitute for RGB because the    * }
{ *     upstream algorithm is defined on 8UC3 and colour is what separates many  * }
{ *     foregrounds from backgrounds. Use a TMRaster.                            * }
{ *   - K-means uses deterministic farthest-first seeding, not OpenCV's random   * }
{ *     KMEANS_PP_CENTERS. The graph-cut structure is faithful; exact pixels can * }
{ *     differ from cv2 on low-contrast images.                                  * }
{ *   - GC_EVAL and GC_EVAL_FREEZE_MODEL are not exposed: this port has no model * }
{ *     object across calls. Rect and mask initialization are supported.         * }
{ *   - Images are capped at CVTOOLGrabCutMaxPixels because the generic graph    * }
{ *     stores two directed edges per undirected neighbour pair.                 * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.GrabCut;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

const
  CVTOOL_GC_BGD = 0;
  CVTOOL_GC_FGD = 1;
  CVTOOL_GC_PR_BGD = 2;
  CVTOOL_GC_PR_FGD = 3;
  CVTOOLGrabCutMaxPixels = 1000000;

type
  TCVTOOLGrabCutMode = (gcmRect, gcmMask);

{ Runs grabCut on an RGB raster. Mask must be non-nil. In gcmRect mode the mask
  is resized and initialised from Rect; in gcmMask mode it must already have the
  same size as Src and contain only 0..3 values. Returns True on success. }
function GrabCutRaster(const Src: TMRaster; const Mask: TCVTOOLLabelMap;
  const Rect: TRect; const IterCount: Integer;
  const Mode: TCVTOOLGrabCutMode = gcmRect): Boolean;

{ Convenience rect-mode wrapper that allocates the returned mask. }
function GrabCutRasterMask(const Src: TMRaster; const Rect: TRect;
  const IterCount: Integer): TCVTOOLLabelMap;

{ Copies foreground pixels into a transparent RGBA raster. IncludeProbable
  includes GC_PR_FGD as well as GC_FGD; definite background stays transparent. }
function GrabCutExtractRaster(const Src: TMRaster; const Mask: TCVTOOLLabelMap;
  const IncludeProbable: Boolean = True): TMRaster;

implementation

type
  TCVTOOLRGB8 = packed record
    R, G, B: Byte;
  end;
  TCVTOOLRGB8Array = array of TCVTOOLRGB8;

  TCVTOOLColorD = record
    R, G, B: Double;
  end;
  TCVTOOLColorDArray = array of TCVTOOLColorD;
  TCVTOOLIntArray = array of Integer;

  TCVTOOLMatrix3 = array[0..2, 0..2] of Double;

  TCVTOOLGMM = record
    Coefs: array[0..4] of Double;
    Mean: array[0..4] of TCVTOOLColorD;
    Cov: array[0..4] of TCVTOOLMatrix3;
    InvCov: array[0..4] of TCVTOOLMatrix3;
    CovDet: array[0..4] of Double;
    Sums: array[0..4] of TCVTOOLColorD;
    Prods: array[0..4] of TCVTOOLMatrix3;
    Counts: array[0..4] of Integer;
    Total: Integer;
  end;

  TCVTOOLGCVertex = record
    Next: Integer;      { active-queue link, -1 = not queued, -2 = queue tail }
    Parent: Integer;    { edge index, -1 = terminal, -2 = orphan, 0 = none }
    First: Integer;     { first outgoing edge index, 0 = none }
    Ts: Integer;
    Dist: Integer;
    Weight: Double;
    TFlag: Byte;        { 0 = source tree, 1 = sink tree }
  end;
  TCVTOOLGCVertexArray = array of TCVTOOLGCVertex;

  TCVTOOLGCEdge = record
    Dst: Integer;
    Next: Integer;
    Weight: Double;
  end;
  TCVTOOLGCEdgeArray = array of TCVTOOLGCEdge;

  TCVTOOLGCGraph = record
    Vtx: TCVTOOLGCVertexArray;
    Edge: TCVTOOLGCEdgeArray;
    VtxCount: Integer;
    EdgeCount: Integer;  { edges[0] and edges[1] are sentinels }
    Flow: Double;
  end;

function RGB8ToD(const C: TCVTOOLRGB8): TCVTOOLColorD; inline;
begin
  Result.R := C.R;
  Result.G := C.G;
  Result.B := C.B;
end;

procedure BuildPixelArray(const Src: TMRaster; out Pixels: TCVTOOLRGB8Array);
var
  x, y: Integer;
  Line: PRColorArray;
  C: TRColor;
  P: TCVTOOLRGB8;
begin
  SetLength(Pixels, Src.Width * Src.Height);
  for y := 0 to Src.Height - 1 do
    begin
      Line := Src.ScanLine[y];
      for x := 0 to Src.Width - 1 do
        begin
          C := Line^[x];
          P.R := TRColorEntry(C).R;
          P.G := TRColorEntry(C).G;
          P.B := TRColorEntry(C).B;
          Pixels[x + y * Src.Width] := P;
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ GMM                                                                        }
{ ------------------------------------------------------------------------- }

procedure GMMInitLearning(var G: TCVTOOLGMM);
begin
  FillChar(G, SizeOf(G), 0);
end;

procedure GMMAddSample(var G: TCVTOOLGMM; const Ci: Integer;
  const C: TCVTOOLColorD);
begin
  if (Ci < 0) or (Ci > 4) then
      Exit;
  G.Sums[Ci].R := G.Sums[Ci].R + C.R;
  G.Sums[Ci].G := G.Sums[Ci].G + C.G;
  G.Sums[Ci].B := G.Sums[Ci].B + C.B;
  G.Prods[Ci][0, 0] := G.Prods[Ci][0, 0] + C.R * C.R;
  G.Prods[Ci][0, 1] := G.Prods[Ci][0, 1] + C.R * C.G;
  G.Prods[Ci][0, 2] := G.Prods[Ci][0, 2] + C.R * C.B;
  G.Prods[Ci][1, 0] := G.Prods[Ci][1, 0] + C.G * C.R;
  G.Prods[Ci][1, 1] := G.Prods[Ci][1, 1] + C.G * C.G;
  G.Prods[Ci][1, 2] := G.Prods[Ci][1, 2] + C.G * C.B;
  G.Prods[Ci][2, 0] := G.Prods[Ci][2, 0] + C.B * C.R;
  G.Prods[Ci][2, 1] := G.Prods[Ci][2, 1] + C.B * C.G;
  G.Prods[Ci][2, 2] := G.Prods[Ci][2, 2] + C.B * C.B;
  Inc(G.Counts[Ci]);
  Inc(G.Total);
end;

function MatrixDet(const M: TCVTOOLMatrix3): Double; inline;
begin
  Result := M[0, 0] * (M[1, 1] * M[2, 2] - M[1, 2] * M[2, 1])
          - M[0, 1] * (M[1, 0] * M[2, 2] - M[1, 2] * M[2, 0])
          + M[0, 2] * (M[1, 0] * M[2, 1] - M[1, 1] * M[2, 0]);
end;

procedure GMMCalcInverse(var G: TCVTOOLGMM; const Ci: Integer;
  const SingularFix: Double);
var
  Dtrm, InvDtrm: Double;
  M: TCVTOOLMatrix3;

  procedure AddNoise(const V: Double);
  begin
    M[0, 0] := M[0, 0] + V;
    M[1, 1] := M[1, 1] + V;
    M[2, 2] := M[2, 2] + V;
  end;

begin
  if G.Coefs[Ci] <= 0 then
      Exit;
  M := G.Cov[Ci];
  Dtrm := MatrixDet(M);
  if (Dtrm <= 1e-6) and (SingularFix > 0) then
    begin
      AddNoise(SingularFix);
      Dtrm := MatrixDet(M);
    end;
  if Dtrm <= 1e-12 then
    begin
      { A zero covariance cannot be inverted. Drop the component from the
        mixture instead of raising inside the segmentation loop. }
      G.Coefs[Ci] := 0;
      G.CovDet[Ci] := 1;
      Exit;
    end;

  G.Cov[Ci] := M;
  G.CovDet[Ci] := Dtrm;
  InvDtrm := 1 / Dtrm;
  G.InvCov[Ci][0, 0] := (M[1, 1] * M[2, 2] - M[1, 2] * M[2, 1]) * InvDtrm;
  G.InvCov[Ci][1, 0] := -(M[1, 0] * M[2, 2] - M[1, 2] * M[2, 0]) * InvDtrm;
  G.InvCov[Ci][2, 0] := (M[1, 0] * M[2, 1] - M[1, 1] * M[2, 0]) * InvDtrm;
  G.InvCov[Ci][0, 1] := -(M[0, 1] * M[2, 2] - M[0, 2] * M[2, 1]) * InvDtrm;
  G.InvCov[Ci][1, 1] := (M[0, 0] * M[2, 2] - M[0, 2] * M[2, 0]) * InvDtrm;
  G.InvCov[Ci][2, 1] := -(M[0, 0] * M[2, 1] - M[0, 1] * M[2, 0]) * InvDtrm;
  G.InvCov[Ci][0, 2] := (M[0, 1] * M[1, 2] - M[0, 2] * M[1, 1]) * InvDtrm;
  G.InvCov[Ci][1, 2] := -(M[0, 0] * M[1, 2] - M[0, 2] * M[1, 0]) * InvDtrm;
  G.InvCov[Ci][2, 2] := (M[0, 0] * M[1, 1] - M[0, 1] * M[1, 0]) * InvDtrm;
end;

procedure GMMEndLearning(var G: TCVTOOLGMM);
var
  Ci, N: Integer;
  InvN: Double;
  C: TCVTOOLMatrix3;
begin
  if G.Total <= 0 then
      Exit;
  for Ci := 0 to 4 do
    begin
      N := G.Counts[Ci];
      if N = 0 then
          G.Coefs[Ci] := 0
      else
        begin
          InvN := 1 / N;
          G.Coefs[Ci] := N / G.Total;
          G.Mean[Ci].R := G.Sums[Ci].R * InvN;
          G.Mean[Ci].G := G.Sums[Ci].G * InvN;
          G.Mean[Ci].B := G.Sums[Ci].B * InvN;

          C[0, 0] := G.Prods[Ci][0, 0] * InvN - G.Mean[Ci].R * G.Mean[Ci].R;
          C[0, 1] := G.Prods[Ci][0, 1] * InvN - G.Mean[Ci].R * G.Mean[Ci].G;
          C[0, 2] := G.Prods[Ci][0, 2] * InvN - G.Mean[Ci].R * G.Mean[Ci].B;
          C[1, 0] := G.Prods[Ci][1, 0] * InvN - G.Mean[Ci].G * G.Mean[Ci].R;
          C[1, 1] := G.Prods[Ci][1, 1] * InvN - G.Mean[Ci].G * G.Mean[Ci].G;
          C[1, 2] := G.Prods[Ci][1, 2] * InvN - G.Mean[Ci].G * G.Mean[Ci].B;
          C[2, 0] := G.Prods[Ci][2, 0] * InvN - G.Mean[Ci].B * G.Mean[Ci].R;
          C[2, 1] := G.Prods[Ci][2, 1] * InvN - G.Mean[Ci].B * G.Mean[Ci].G;
          C[2, 2] := G.Prods[Ci][2, 2] * InvN - G.Mean[Ci].B * G.Mean[Ci].B;
          G.Cov[Ci] := C;
          GMMCalcInverse(G, Ci, 0.01);
        end;
    end;
end;

function GMMProbComponent(const G: TCVTOOLGMM; const Ci: Integer;
  const C: TCVTOOLColorD): Double;
var
  D: TCVTOOLColorD;
  Mult: Double;
begin
  Result := 0;
  if (G.Coefs[Ci] <= 0) or (G.CovDet[Ci] <= 0) then
      Exit;
  D.R := C.R - G.Mean[Ci].R;
  D.G := C.G - G.Mean[Ci].G;
  D.B := C.B - G.Mean[Ci].B;
  Mult := D.R * (D.R * G.InvCov[Ci][0, 0] + D.G * G.InvCov[Ci][1, 0]
              + D.B * G.InvCov[Ci][2, 0])
        + D.G * (D.R * G.InvCov[Ci][0, 1] + D.G * G.InvCov[Ci][1, 1]
              + D.B * G.InvCov[Ci][2, 1])
        + D.B * (D.R * G.InvCov[Ci][0, 2] + D.G * G.InvCov[Ci][1, 2]
              + D.B * G.InvCov[Ci][2, 2]);
  Result := Exp(-0.5 * Mult) / Sqrt(G.CovDet[Ci]);
end;

function GMMProb(const G: TCVTOOLGMM; const C: TCVTOOLColorD): Double;
var
  Ci: Integer;
begin
  Result := 0;
  for Ci := 0 to 4 do
      Result := Result + G.Coefs[Ci] * GMMProbComponent(G, Ci, C);
end;

function GMMWhichComponent(const G: TCVTOOLGMM;
  const C: TCVTOOLColorD): Integer;
var
  Ci: Integer;
  P, MaxP: Double;
begin
  Result := 0;
  MaxP := 0;
  for Ci := 0 to 4 do
    begin
      P := GMMProbComponent(G, Ci, C);
      if P > MaxP then
        begin
          MaxP := P;
          Result := Ci;
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ Deterministic k-means                                                     }
{ ------------------------------------------------------------------------- }

function SampleDist2(const A, B: TCVTOOLColorD): Double; inline;
var
  Dr, Dg, Db: Double;
begin
  Dr := A.R - B.R;
  Dg := A.G - B.G;
  Db := A.B - B.B;
  Result := Dr * Dr + Dg * Dg + Db * Db;
end;

function KMeansLabels(const Samples: TCVTOOLColorDArray;
  const K, MaxIters: Integer): TCVTOOLIntArray;
var
  Labels: TCVTOOLIntArray;
  Centers, Sums: TCVTOOLColorDArray;
  Counts: TCVTOOLIntArray;
  RealK, I, Ci, Cj, Best, Iter: Integer;
  MinD, BestD, CurDist: Double;
  Changed: Boolean;
begin
  RealK := K;
  if RealK > Length(Samples) then
      RealK := Length(Samples);
  if RealK <= 0 then
    begin
      SetLength(Result, 0);
      Exit;
    end;

  SetLength(Centers, RealK);
  Centers[0] := Samples[0];
  for Ci := 1 to RealK - 1 do
    begin
      Best := 0;
      BestD := -1;
      for I := 0 to Length(Samples) - 1 do
        begin
          MinD := 1.7e308;
          for Cj := 0 to Ci - 1 do
            begin
              CurDist := SampleDist2(Samples[I], Centers[Cj]);
              if CurDist < MinD then
                  MinD := CurDist;
            end;
          if MinD > BestD then
            begin
              BestD := MinD;
              Best := I;
            end;
        end;
      Centers[Ci] := Samples[Best];
    end;

  SetLength(Labels, Length(Samples));
  for I := 0 to Length(Labels) - 1 do
      Labels[I] := 0;

  for Iter := 0 to MaxIters - 1 do
    begin
      Changed := False;
      SetLength(Sums, RealK);
      SetLength(Counts, RealK);
      FillChar(Sums[0], RealK * SizeOf(TCVTOOLColorD), 0);
      FillChar(Counts[0], RealK * SizeOf(Integer), 0);

      for I := 0 to Length(Samples) - 1 do
        begin
          Best := 0;
          BestD := SampleDist2(Samples[I], Centers[0]);
          for Ci := 1 to RealK - 1 do
            begin
              MinD := SampleDist2(Samples[I], Centers[Ci]);
              if MinD < BestD then
                begin
                  BestD := MinD;
                  Best := Ci;
                end;
            end;
          if Labels[I] <> Best then
              Changed := True;
          Labels[I] := Best;
          Sums[Best].R := Sums[Best].R + Samples[I].R;
          Sums[Best].G := Sums[Best].G + Samples[I].G;
          Sums[Best].B := Sums[Best].B + Samples[I].B;
          Inc(Counts[Best]);
        end;

      if not Changed then
          Break;

      for Ci := 0 to RealK - 1 do
        begin
          if Counts[Ci] > 0 then
            begin
              Centers[Ci].R := Sums[Ci].R / Counts[Ci];
              Centers[Ci].G := Sums[Ci].G / Counts[Ci];
              Centers[Ci].B := Sums[Ci].B / Counts[Ci];
            end
          else
              Centers[Ci] := Samples[(Ci * Length(Samples)) div RealK];
        end;
    end;

  SetLength(Result, Length(Labels));
  for I := 0 to Length(Labels) - 1 do
      Result[I] := Labels[I];
end;

{ ------------------------------------------------------------------------- }
{ Max-flow graph                                                            }
{ ------------------------------------------------------------------------- }

procedure GCGraphInit(var G: TCVTOOLGCGraph; const VtxCount,
  EdgeHint: Integer);
var
  I: Integer;
begin
  SetLength(G.Vtx, VtxCount);
  for I := 0 to VtxCount - 1 do
    begin
      FillChar(G.Vtx[I], SizeOf(TCVTOOLGCVertex), 0);
      G.Vtx[I].Next := -1;
    end;
  SetLength(G.Edge, EdgeHint + 2);
  G.VtxCount := 0;
  G.EdgeCount := 2;
  G.Flow := 0;
end;

function GCGraphAddVtx(var G: TCVTOOLGCGraph): Integer;
begin
  Result := G.VtxCount;
  if Result >= Length(G.Vtx) then
      SetLength(G.Vtx, Result + 1);
  FillChar(G.Vtx[Result], SizeOf(TCVTOOLGCVertex), 0);
  G.Vtx[Result].Next := -1;
  Inc(G.VtxCount);
end;

procedure GCGraphAddEdges(var G: TCVTOOLGCGraph; const I, J: Integer;
  const W, RevW: Double);
var
  FromI, ToI: TCVTOOLGCEdge;
begin
  if (I < 0) or (I >= G.VtxCount) or (J < 0) or (J >= G.VtxCount) then
      Exit;
  if (W < 0) or (RevW < 0) or (I = J) then
      Exit;

  if G.EdgeCount + 2 > Length(G.Edge) then
      SetLength(G.Edge, Length(G.Edge) * 2 + 2);

  FromI.Dst := J;
  FromI.Next := G.Vtx[I].First;
  FromI.Weight := W;
  G.Vtx[I].First := G.EdgeCount;
  G.Edge[G.EdgeCount] := FromI;
  Inc(G.EdgeCount);

  ToI.Dst := I;
  ToI.Next := G.Vtx[J].First;
  ToI.Weight := RevW;
  G.Vtx[J].First := G.EdgeCount;
  G.Edge[G.EdgeCount] := ToI;
  Inc(G.EdgeCount);
end;

procedure GCGraphAddTermWeights(var G: TCVTOOLGCGraph; const I: Integer;
  const SourceW, SinkW: Double);
var
  DW, SW, TW: Double;
begin
  DW := G.Vtx[I].Weight;
  SW := SourceW;
  TW := SinkW;
  if DW > 0 then
      SW := SW + DW
  else
      TW := TW - DW;
  if SW < TW then
      G.Flow := G.Flow + SW
  else
      G.Flow := G.Flow + TW;
  G.Vtx[I].Weight := SW - TW;
end;

function GCGraphMaxFlow(var G: TCVTOOLGCGraph): Double;
const
  TERMINAL = -1;
  ORPHAN = -2;
  QUEUE_TAIL = -2;
var
  Head, Tail: Integer;
  Orphans: array of Integer;
  CurrTs: Integer;

  procedure AppendActive(const V: Integer);
  begin
    if Head < 0 then
        Head := V
    else
        G.Vtx[Tail].Next := V;
    Tail := V;
    G.Vtx[V].Next := QUEUE_TAIL;
  end;

  procedure PushOrphan(const V: Integer);
  begin
    SetLength(Orphans, Length(Orphans) + 1);
    Orphans[Length(Orphans) - 1] := V;
    G.Vtx[V].Parent := ORPHAN;
  end;

function PopOrphan: Integer;
  begin
    Result := Orphans[Length(Orphans) - 1];
    SetLength(Orphans, Length(Orphans) - 1);
  end;

var
  I, V, U, Ei, Ej, E0, K, D, MinDist: Integer;
  MinWeight, Weight: Double;
  Vt: Byte;
  V2: Integer;
begin
  if (G.VtxCount <= 0) or (G.EdgeCount <= 2) then
    begin
      Result := 0;
      Exit;
    end;

  Head := -1;
  Tail := -1;
  SetLength(Orphans, 0);
  for I := 0 to G.VtxCount - 1 do
    begin
      G.Vtx[I].Ts := 0;
      G.Vtx[I].Next := -1;
      if G.Vtx[I].Weight <> 0 then
        begin
          AppendActive(I);
          G.Vtx[I].Dist := 1;
          G.Vtx[I].Parent := TERMINAL;
          if G.Vtx[I].Weight < 0 then
              G.Vtx[I].TFlag := 1
          else
              G.Vtx[I].TFlag := 0;
        end
      else
          G.Vtx[I].Parent := 0;
    end;

  CurrTs := 0;
  while True do
    begin
      E0 := 0;

      { Grow the source and sink trees until they touch. }
      while Head >= 0 do
        begin
          V := Head;
          if G.Vtx[V].Parent <> 0 then
            begin
              Vt := G.Vtx[V].TFlag;
              Ei := G.Vtx[V].First;
              while Ei <> 0 do
                begin
                  if G.Edge[Ei xor Vt].Weight = 0 then
                    begin
                      Ei := G.Edge[Ei].Next;
                      Continue;
                    end;
                  U := G.Edge[Ei].Dst;
                  if G.Vtx[U].Parent = 0 then
                    begin
                      G.Vtx[U].TFlag := Vt;
                      G.Vtx[U].Parent := Ei xor 1;
                      G.Vtx[U].Ts := G.Vtx[V].Ts;
                      G.Vtx[U].Dist := G.Vtx[V].Dist + 1;
                      if G.Vtx[U].Next = -1 then
                          AppendActive(U);
                      Ei := G.Edge[Ei].Next;
                      Continue;
                    end;
                  if G.Vtx[U].TFlag <> Vt then
                    begin
                      E0 := Ei xor Vt;
                      Break;
                    end;
                  if (G.Vtx[U].Dist > G.Vtx[V].Dist + 1)
                     and (G.Vtx[U].Ts <= G.Vtx[V].Ts) then
                    begin
                      G.Vtx[U].Parent := Ei xor 1;
                      G.Vtx[U].Ts := G.Vtx[V].Ts;
                      G.Vtx[U].Dist := G.Vtx[V].Dist + 1;
                    end;
                  Ei := G.Edge[Ei].Next;
                end;
              if E0 > 0 then
                  Break;
            end;

          if G.Vtx[V].Next = QUEUE_TAIL then
            begin
              Head := -1;
              Tail := -1;
            end
          else
              Head := G.Vtx[V].Next;
          G.Vtx[V].Next := -1;
        end;

      if E0 <= 0 then
          Break;

      { Find the bottleneck along the two paths to the terminals. }
      MinWeight := G.Edge[E0].Weight;
      for K := 1 downto 0 do
        begin
          V := G.Edge[E0 xor K].Dst;
          while True do
            begin
              Ei := G.Vtx[V].Parent;
              if Ei < 0 then
                  Break;
              Weight := G.Edge[Ei xor K].Weight;
              if Weight < MinWeight then
                  MinWeight := Weight;
              V := G.Edge[Ei].Dst;
            end;
          Weight := Abs(G.Vtx[V].Weight);
          if Weight < MinWeight then
              MinWeight := Weight;
        end;

      { Push the flow and collect orphans. }
      G.Edge[E0].Weight := G.Edge[E0].Weight - MinWeight;
      G.Edge[E0 xor 1].Weight := G.Edge[E0 xor 1].Weight + MinWeight;
      G.Flow := G.Flow + MinWeight;

      for K := 1 downto 0 do
        begin
          V := G.Edge[E0 xor K].Dst;
          while True do
            begin
              Ei := G.Vtx[V].Parent;
              if Ei < 0 then
                  Break;
              G.Edge[Ei xor (K xor 1)].Weight :=
                G.Edge[Ei xor (K xor 1)].Weight + MinWeight;
              Weight := G.Edge[Ei xor K].Weight - MinWeight;
              G.Edge[Ei xor K].Weight := Weight;
              if Weight = 0 then
                  PushOrphan(V);
              V := G.Edge[Ei].Dst;
            end;

          if K = 0 then
              G.Vtx[V].Weight := G.Vtx[V].Weight + MinWeight
          else
              G.Vtx[V].Weight := G.Vtx[V].Weight - MinWeight;
          if G.Vtx[V].Weight = 0 then
              PushOrphan(V);
        end;

      { Restore the trees. }
      Inc(CurrTs);
      while Length(Orphans) > 0 do
        begin
          V2 := PopOrphan;
          MinDist := High(Integer);
          E0 := 0;
          Vt := G.Vtx[V2].TFlag;

          Ei := G.Vtx[V2].First;
          while Ei <> 0 do
            begin
              if G.Edge[Ei xor (Vt xor 1)].Weight <> 0 then
                begin
                  U := G.Edge[Ei].Dst;
                  if (G.Vtx[U].TFlag = Vt) and (G.Vtx[U].Parent <> 0) then
                    begin
                      D := 0;
                      while True do
                        begin
                          if G.Vtx[U].Ts = CurrTs then
                            begin
                              D := D + G.Vtx[U].Dist;
                              Break;
                            end;
                          Ej := G.Vtx[U].Parent;
                          Inc(D);
                          if Ej < 0 then
                            begin
                              if Ej = ORPHAN then
                                  D := High(Integer) - 1
                              else
                                begin
                                  G.Vtx[U].Ts := CurrTs;
                                  G.Vtx[U].Dist := 1;
                                end;
                              Break;
                            end;
                          U := G.Edge[Ej].Dst;
                        end;

                      Inc(D);
                      if D < High(Integer) then
                        begin
                          if D < MinDist then
                            begin
                              MinDist := D;
                              E0 := Ei;
                            end;
                          U := G.Edge[Ei].Dst;
                          while G.Vtx[U].Ts <> CurrTs do
                            begin
                              G.Vtx[U].Ts := CurrTs;
                              D := D - 1;
                              G.Vtx[U].Dist := D;
                              U := G.Edge[G.Vtx[U].Parent].Dst;
                            end;
                        end;
                    end;
                end;
              Ei := G.Edge[Ei].Next;
            end;

          G.Vtx[V2].Parent := E0;
          if E0 > 0 then
            begin
              G.Vtx[V2].Ts := CurrTs;
              G.Vtx[V2].Dist := MinDist;
              Continue;
            end;

          G.Vtx[V2].Ts := 0;
          Ei := G.Vtx[V2].First;
          while Ei <> 0 do
            begin
              U := G.Edge[Ei].Dst;
              Ej := G.Vtx[U].Parent;
              if (G.Vtx[U].TFlag = Vt) and (Ej <> 0) then
                begin
                  if (G.Edge[Ei xor (Vt xor 1)].Weight <> 0)
                     and (G.Vtx[U].Next = -1) then
                      AppendActive(U);
                  if (Ej > 0) and (G.Edge[Ej].Dst = V2) then
                      PushOrphan(U);
                end;
              Ei := G.Edge[Ei].Next;
            end;
        end;
    end;

  Result := G.Flow;
end;

function GCGraphInSource(const G: TCVTOOLGCGraph; const I: Integer): Boolean;
begin
  Result := (I >= 0) and (I < G.VtxCount) and (G.Vtx[I].TFlag = 0);
end;

{ ------------------------------------------------------------------------- }
{ GrabCut helpers                                                          }
{ ------------------------------------------------------------------------- }

function ComputeBeta(const Pixels: TCVTOOLRGB8Array;
  const W, H: Integer): Double;
var
  X, Y, Idx: Integer;
  Sum, D2, Denom: Double;
  C, N: TCVTOOLRGB8;

  procedure Accum(const A, B: TCVTOOLRGB8);
  var
    Dr, Dg, Db: Integer;
  begin
    Dr := Integer(A.R) - Integer(B.R);
    Dg := Integer(A.G) - Integer(B.G);
    Db := Integer(A.B) - Integer(B.B);
    Sum := Sum + Dr * Dr + Dg * Dg + Db * Db;
  end;

begin
  Sum := 0;
  for Y := 0 to H - 1 do
    begin
      for X := 0 to W - 1 do
        begin
          Idx := X + Y * W;
          C := Pixels[Idx];
          if X > 0 then
              Accum(C, Pixels[Idx - 1]);
          if (Y > 0) and (X > 0) then
              Accum(C, Pixels[Idx - W - 1]);
          if Y > 0 then
              Accum(C, Pixels[Idx - W]);
          if (Y > 0) and (X < W - 1) then
              Accum(C, Pixels[Idx - W + 1]);
        end;
    end;

  Denom := 4.0 * W * H - 3.0 * W - 3.0 * H + 2.0;
  if (Sum <= 1e-12) or (Denom <= 0) then
      Result := 0
  else
      Result := 1 / (2 * Sum / Denom);
end;

function SmoothWeight(const A, B: TCVTOOLRGB8; const Beta, Scale: Double): Double;
var
  Dr, Dg, Db: Integer;
  D2: Double;
begin
  Dr := Integer(A.R) - Integer(B.R);
  Dg := Integer(A.G) - Integer(B.G);
  Db := Integer(A.B) - Integer(B.B);
  D2 := Dr * Dr + Dg * Dg + Db * Db;
  Result := Scale * Exp(-Beta * D2);
end;

procedure InitMaskWithRect(const Mask: TCVTOOLLabelMap;
  const W, H: Integer; const R: TRect);
var
  X, Y, X1, Y1, X2, Y2: Integer;
begin
  X1 := Max(0, R.Left);
  Y1 := Max(0, R.Top);
  X2 := Min(W, R.Right);
  Y2 := Min(H, R.Bottom);
  if (X2 <= X1) or (Y2 <= Y1) then
      raise EArgumentException.Create('GrabCut: empty initialisation rect');
  Mask.SetSize(W, H, CVTOOL_GC_BGD);
  for Y := Y1 to Y2 - 1 do
    for X := X1 to X2 - 1 do
        Mask.Labels[X, Y] := CVTOOL_GC_PR_FGD;
end;

procedure CheckMask(const Mask: TCVTOOLLabelMap; const W, H: Integer);
var
  X, Y, V: Integer;
begin
  if (Mask = nil) or (Mask.Width <> W) or (Mask.Height <> H) then
      raise EArgumentException.Create(
        'GrabCut: mask must have the same size as the image');
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Mask.Labels[X, Y];
        if (V < 0) or (V > 3) then
            raise EArgumentException.Create(
              'GrabCut: mask values must be 0, 1, 2 or 3');
      end;
end;

procedure InitGMMs(const Pixels: TCVTOOLRGB8Array;
  const Mask: TCVTOOLLabelMap; const W, H: Integer;
  var BgGMM, FgGMM: TCVTOOLGMM);
var
  BG, FG: TCVTOOLColorDArray;
  BgLabels, FgLabels: TCVTOOLIntArray;
  BgCount, FgCount, I, Idx, X, Y, V: Integer;
  C: TCVTOOLColorD;
begin
  BgCount := 0;
  FgCount := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Mask.Labels[X, Y];
        if (V = CVTOOL_GC_BGD) or (V = CVTOOL_GC_PR_BGD) then
            Inc(BgCount)
        else
            Inc(FgCount);
      end;
  if (BgCount = 0) or (FgCount = 0) then
      raise EArgumentException.Create(
        'GrabCut: both foreground and background samples are required');

  SetLength(BG, BgCount);
  SetLength(FG, FgCount);
  BgCount := 0;
  FgCount := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Idx := X + Y * W;
        C := RGB8ToD(Pixels[Idx]);
        V := Mask.Labels[X, Y];
        if (V = CVTOOL_GC_BGD) or (V = CVTOOL_GC_PR_BGD) then
          begin
            BG[BgCount] := C;
            Inc(BgCount);
          end
        else
          begin
            FG[FgCount] := C;
            Inc(FgCount);
          end;
      end;

  BgLabels := KMeansLabels(BG, 5, 10);
  FgLabels := KMeansLabels(FG, 5, 10);

  GMMInitLearning(BgGMM);
  for I := 0 to Length(BG) - 1 do
      GMMAddSample(BgGMM, BgLabels[I], BG[I]);
  GMMEndLearning(BgGMM);

  GMMInitLearning(FgGMM);
  for I := 0 to Length(FG) - 1 do
      GMMAddSample(FgGMM, FgLabels[I], FG[I]);
  GMMEndLearning(FgGMM);
end;

procedure AssignComponents(const Pixels: TCVTOOLRGB8Array;
  const Mask: TCVTOOLLabelMap; const W, H: Integer;
  const BgGMM, FgGMM: TCVTOOLGMM; var Comps: TCVTOOLIntArray);
var
  X, Y, Idx, V: Integer;
  C: TCVTOOLColorD;
begin
  SetLength(Comps, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Idx := X + Y * W;
        C := RGB8ToD(Pixels[Idx]);
        V := Mask.Labels[X, Y];
        if (V = CVTOOL_GC_BGD) or (V = CVTOOL_GC_PR_BGD) then
            Comps[Idx] := GMMWhichComponent(BgGMM, C)
        else
            Comps[Idx] := GMMWhichComponent(FgGMM, C);
      end;
end;

procedure LearnGMMs(const Pixels: TCVTOOLRGB8Array;
  const Mask: TCVTOOLLabelMap; const W, H: Integer;
  const Comps: array of Integer; var BgGMM, FgGMM: TCVTOOLGMM);
var
  X, Y, Idx, V, Ci: Integer;
  C: TCVTOOLColorD;
begin
  GMMInitLearning(BgGMM);
  GMMInitLearning(FgGMM);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Idx := X + Y * W;
        Ci := Comps[Idx];
        C := RGB8ToD(Pixels[Idx]);
        V := Mask.Labels[X, Y];
        if (V = CVTOOL_GC_BGD) or (V = CVTOOL_GC_PR_BGD) then
            GMMAddSample(BgGMM, Ci, C)
        else
            GMMAddSample(FgGMM, Ci, C);
      end;
  GMMEndLearning(BgGMM);
  GMMEndLearning(FgGMM);
end;

function NegLogProb(const P: Double): Double; inline;
var
  Q: Double;
begin
  Q := P;
  if Q < 1e-300 then
      Q := 1e-300;
  Result := -Ln(Q);
  if Result < 0 then
      Result := 0;
end;

procedure ConstructGraph(const Pixels: TCVTOOLRGB8Array;
  const Mask: TCVTOOLLabelMap; const W, H: Integer;
  const BgGMM, FgGMM: TCVTOOLGMM; const Beta: Double;
  var Graph: TCVTOOLGCGraph);
var
  X, Y, Idx, Undirected, EdgeHint, V: Integer;
  C: TCVTOOLColorD;
  FromSource, ToSink, Gamma, GammaDiag: Double;
begin
  Undirected := 4 * W * H - 3 * (W + H) + 2;
  if Undirected < 0 then
      Undirected := 0;
  EdgeHint := 2 * Undirected;
  GCGraphInit(Graph, W * H, EdgeHint);

  Gamma := 50;
  GammaDiag := Gamma / Sqrt(2.0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Idx := X + Y * W;
        C := RGB8ToD(Pixels[Idx]);
        V := GCGraphAddVtx(Graph);
        case Mask.Labels[X, Y] of
          CVTOOL_GC_PR_BGD, CVTOOL_GC_PR_FGD:
            begin
              FromSource := NegLogProb(GMMProb(BgGMM, C));
              ToSink := NegLogProb(GMMProb(FgGMM, C));
            end;
          CVTOOL_GC_BGD:
            begin
              FromSource := 0;
              ToSink := 9 * Gamma;
            end;
        else
          begin
            FromSource := 9 * Gamma;
            ToSink := 0;
          end;
        end;
        GCGraphAddTermWeights(Graph, V, FromSource, ToSink);

        if X > 0 then
            GCGraphAddEdges(Graph, V, V - 1,
              SmoothWeight(Pixels[Idx], Pixels[Idx - 1], Beta, Gamma),
              SmoothWeight(Pixels[Idx], Pixels[Idx - 1], Beta, Gamma));
        if (X > 0) and (Y > 0) then
            GCGraphAddEdges(Graph, V, V - W - 1,
              SmoothWeight(Pixels[Idx], Pixels[Idx - W - 1], Beta, GammaDiag),
              SmoothWeight(Pixels[Idx], Pixels[Idx - W - 1], Beta, GammaDiag));
        if Y > 0 then
            GCGraphAddEdges(Graph, V, V - W,
              SmoothWeight(Pixels[Idx], Pixels[Idx - W], Beta, Gamma),
              SmoothWeight(Pixels[Idx], Pixels[Idx - W], Beta, Gamma));
        if (X < W - 1) and (Y > 0) then
            GCGraphAddEdges(Graph, V, V - W + 1,
              SmoothWeight(Pixels[Idx], Pixels[Idx - W + 1], Beta, GammaDiag),
              SmoothWeight(Pixels[Idx], Pixels[Idx - W + 1], Beta, GammaDiag));
      end;
end;

procedure EstimateSegmentation(var Graph: TCVTOOLGCGraph;
  const Mask: TCVTOOLLabelMap; const W, H: Integer);
var
  X, Y, Idx, V: Integer;
begin
  GCGraphMaxFlow(Graph);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Mask.Labels[X, Y];
        if (V = CVTOOL_GC_PR_BGD) or (V = CVTOOL_GC_PR_FGD) then
          begin
            Idx := X + Y * W;
            if GCGraphInSource(Graph, Idx) then
                Mask.Labels[X, Y] := CVTOOL_GC_PR_FGD
            else
                Mask.Labels[X, Y] := CVTOOL_GC_PR_BGD;
          end;
      end;
end;

function GrabCutRaster(const Src: TMRaster; const Mask: TCVTOOLLabelMap;
  const Rect: TRect; const IterCount: Integer;
  const Mode: TCVTOOLGrabCutMode): Boolean;
var
  W, H, I: Integer;
  Pixels: TCVTOOLRGB8Array;
  BgGMM, FgGMM: TCVTOOLGMM;
  Comps: TCVTOOLIntArray;
  Graph: TCVTOOLGCGraph;
  Beta: Double;
begin
  Result := False;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      raise EArgumentException.Create('GrabCut: image is empty');
  if Mask = nil then
      raise EArgumentException.Create('GrabCut: mask is nil');

  W := Src.Width;
  H := Src.Height;
  if Int64(W) * H > CVTOOLGrabCutMaxPixels then
      raise EArgumentException.Create(
        'GrabCut: image exceeds CVTOOLGrabCutMaxPixels');

  if Mode = gcmRect then
      InitMaskWithRect(Mask, W, H, Rect)
  else
      CheckMask(Mask, W, H);

  BuildPixelArray(Src, Pixels);
  InitGMMs(Pixels, Mask, W, H, BgGMM, FgGMM);

  if IterCount <= 0 then
      Exit(True);

  Beta := ComputeBeta(Pixels, W, H);
  for I := 0 to IterCount - 1 do
    begin
      AssignComponents(Pixels, Mask, W, H, BgGMM, FgGMM, Comps);
      LearnGMMs(Pixels, Mask, W, H, Comps, BgGMM, FgGMM);
      ConstructGraph(Pixels, Mask, W, H, BgGMM, FgGMM, Beta, Graph);
      EstimateSegmentation(Graph, Mask, W, H);
    end;

  Result := True;
end;

function GrabCutRasterMask(const Src: TMRaster; const Rect: TRect;
  const IterCount: Integer): TCVTOOLLabelMap;
begin
  Result := TCVTOOLLabelMap.Create;
  try
    if not GrabCutRaster(Src, Result, Rect, IterCount, gcmRect) then
      begin
        DisposeObject(Result);
        Result := nil;
      end;
  except
    DisposeObject(Result);
    raise;
  end;
end;

function GrabCutExtractRaster(const Src: TMRaster; const Mask: TCVTOOLLabelMap;
  const IncludeProbable: Boolean): TMRaster;
var
  X, Y, V: Integer;
  SrcLine, DstLine: PRColorArray;
begin
  if (Src = nil) or (Mask = nil) or (Mask.Width <> Src.Width)
     or (Mask.Height <> Src.Height) then
      raise EArgumentException.Create(
        'GrabCutExtractRaster: source and mask sizes must match');

  Result := TMRaster.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    begin
      SrcLine := Src.ScanLine[Y];
      DstLine := Result.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
        begin
          V := Mask.Labels[X, Y];
          if (V = CVTOOL_GC_FGD)
             or ((V = CVTOOL_GC_PR_FGD) and IncludeProbable) then
              DstLine^[X] := SrcLine^[X];
        end;
    end;
end;

end.
