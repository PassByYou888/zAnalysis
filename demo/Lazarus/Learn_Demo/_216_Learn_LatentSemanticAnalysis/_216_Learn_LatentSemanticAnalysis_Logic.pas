unit _216_Learn_LatentSemanticAnalysis_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 216: latent semantic analysis with RMatrixSVD.

  A 10-document / 12-term count matrix mixes space, food and sport vocabulary.
  The SVD exposes three dominant singular values.  The demo draws the document
  map from the first two left singular vectors, the cosine similarity matrix and
  the rank-3 reconstruction error.  This is text LSA, not image PCA.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TLSAModel = record
    A, LeftU, VT, Reconstructed: TLMatrix;
    W: TLVec;
    DocCount, TermCount, Rank: Integer;
    EnergyRatio, RelativeError: Double;
    IntraSimilarity, InterSimilarity: Double;
    ModelOK: Boolean;
  end;

function BuildLSAModel(out Model: TLSAModel): Boolean;
procedure RenderLatentSemanticAnalysis(const Model: TLSAModel;
  const C: TLearnCanvas; const Width, Height: Integer);
function BuildLSAReport(const Model: TLSAModel): string;

implementation

const
  { Three 292 px panels plus two 372 / 528 px bottom panels all end at x = 920,
    so nothing is clipped by the 940 px client area. }
  DOC_COUNT = 10;
  TERM_COUNT = 12;
  RANK_K = 3;
  TOP_X = 20;
  TOP_Y = 100;
  TOP_W = 292;
  TOP_H = 222;
  MAP_X = 324;
  MAP_Y = 100;
  MAP_W = 292;
  MAP_H = 222;
  INFO_X = 628;
  INFO_Y = 100;
  INFO_W = 292;
  INFO_H = 222;
  SIM_X = 20;
  SIM_Y = 336;
  SIM_W = 360;
  SIM_H = 184;
  TERM_X = 392;
  TERM_Y = 336;
  TERM_W = 528;
  TERM_H = 184;
  DOC_NAMES: array[0..9] of string = ('D1', 'D2', 'D3', 'D4', 'D5',
    'D6', 'D7', 'D8', 'D9', 'D10');
  TERM_NAMES: array[0..11] of string = ('orbit', 'rocket', 'planet', 'nasa',
    'recipe', 'flavor', 'oven', 'spice', 'match', 'goal', 'coach', 'league');
  TOPIC_OF: array[0..9] of Integer = (0, 0, 0, 1, 1, 1, 2, 2, 2, 3);

const
  DocTerms: array[0..9, 0..11] of Integer =
    ((3, 2, 2, 2, 0, 0, 0, 0, 0, 0, 0, 0),
     (2, 3, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0),
     (1, 2, 3, 1, 0, 0, 0, 0, 0, 0, 0, 0),
     (0, 0, 0, 0, 3, 2, 2, 1, 0, 0, 0, 0),
     (0, 0, 0, 0, 2, 3, 1, 2, 0, 0, 0, 0),
     (0, 0, 0, 0, 1, 2, 3, 2, 0, 0, 0, 0),
     (0, 0, 0, 0, 0, 0, 0, 0, 3, 2, 2, 1),
     (0, 0, 0, 0, 0, 0, 0, 0, 2, 3, 1, 2),
     (0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 3, 3),
     (1, 1, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1));

function Cosine3(const A: TLMatrix; const I, J, Dims: Integer): Double;
var
  K: Integer;
  DotV, Na, Nb: Double;
begin
  DotV := 0; Na := 0; Nb := 0;
  for K := 0 to Dims - 1 do
    begin
      DotV := DotV + A[I, K] * A[J, K];
      Na := Na + Sqr(A[I, K]);
      Nb := Nb + Sqr(A[J, K]);
    end;
  Result := DotV / Max(1e-12, Sqrt(Na) * Sqrt(Nb));
end;

function BuildLSAModel(out Model: TLSAModel): Boolean;
var
  I, J, K, D, InterPairs: Integer;
  TotalEnergy, RemainEnergy, NormA, NormR, V: Double;
begin
  Result := False;
  FillChar(Model, SizeOf(Model), 0);
  Model.DocCount := DOC_COUNT;
  Model.TermCount := TERM_COUNT;
  Model.Rank := RANK_K;
  Model.A := LMatrix(DOC_COUNT, TERM_COUNT);
  for I := 0 to DOC_COUNT - 1 do
    for J := 0 to TERM_COUNT - 1 do
        Model.A[I, J] := DocTerms[I, J];

  Model.W := LVec(Min(DOC_COUNT, TERM_COUNT));
  Model.LeftU := LMatrix(DOC_COUNT, DOC_COUNT);
  Model.VT := LMatrix(TERM_COUNT, TERM_COUNT);
  if not RMatrixSVD(Model.A, DOC_COUNT, TERM_COUNT, 2, 2, 2,
    Model.W, Model.LeftU, Model.VT) then
      Exit;

  Model.Reconstructed := LMatrix(DOC_COUNT, TERM_COUNT);
  TotalEnergy := 0;
  for K := 0 to Min(DOC_COUNT, TERM_COUNT) - 1 do
      TotalEnergy := TotalEnergy + Sqr(Model.W[K]);
  RemainEnergy := 0;
  for K := RANK_K to Min(DOC_COUNT, TERM_COUNT) - 1 do
      RemainEnergy := RemainEnergy + Sqr(Model.W[K]);
  Model.EnergyRatio := (TotalEnergy - RemainEnergy) / Max(1e-12, TotalEnergy);

  NormA := 0;
  NormR := 0;
  for I := 0 to DOC_COUNT - 1 do
    for J := 0 to TERM_COUNT - 1 do
      begin
        V := 0;
        for K := 0 to RANK_K - 1 do
            V := V + Model.LeftU[I, K] * Model.W[K] * Model.VT[K, J];
        Model.Reconstructed[I, J] := V;
        NormA := NormA + Sqr(Model.A[I, J]);
        NormR := NormR + Sqr(Model.A[I, J] - V);
      end;
  Model.RelativeError := Sqrt(NormR / Max(1e-12, NormA));

  { Similarity uses the rank-3 document embedding and excludes the mixed D10
    from the topic comparison; it is still drawn in the map. }
  Model.IntraSimilarity := 0;
  Model.InterSimilarity := 0;
  D := 0;
  InterPairs := 0;
  for I := 0 to DOC_COUNT - 2 do
    for J := I + 1 to DOC_COUNT - 1 do
      if (TOPIC_OF[I] < 3) and (TOPIC_OF[J] < 3) then
        begin
          V := Cosine3(Model.LeftU, I, J, RANK_K);
          if TOPIC_OF[I] = TOPIC_OF[J] then
            begin
              Model.IntraSimilarity := Model.IntraSimilarity + V;
              Inc(D);
            end
          else
            begin
              Model.InterSimilarity := Model.InterSimilarity + V;
              Inc(InterPairs);
            end;
        end;
  if D > 0 then
      Model.IntraSimilarity := Model.IntraSimilarity / D;
  if InterPairs > 0 then
      Model.InterSimilarity := Model.InterSimilarity / InterPairs;

  Model.ModelOK := (Model.W[0] > 0) and (Model.EnergyRatio > 0.8) and
    (Model.RelativeError < 0.40) and (Model.IntraSimilarity > Model.InterSimilarity);
  Result := Model.ModelOK;
end;

procedure Panel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Subtitle: string);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.DrawText(Title, X + 12, Y + 8, 10, VDemoText);
  C.DrawText(Subtitle, X + 12, Y + 24, 8, VDemoMuted);
end;

procedure TopicColor(const Topic: Integer; out Col: TRColor);
begin
  case Topic of
    0: Col := RasterColor(86, 158, 255, 255);
    1: Col := RasterColor(245, 170, 74, 255);
    2: Col := RasterColor(93, 210, 150, 255);
  else
    Col := RasterColor(198, 144, 255, 255);
  end;
end;

procedure RenderLatentSemanticAnalysis(const Model: TLSAModel;
  const C: TLearnCanvas; const Width, Height: Integer);
var
  I, J, K, CX, CY, CW, CH: Integer;
  MaxW, MinU, MaxU, MinV, MaxV, V, T, PX, PY: Double;
  Col: TRColor;
  X, Y: Integer;
  Scale: Double;
  SignV, ZeroX, BarLen: Double;
  LoadV: array[0..TERM_COUNT - 1] of Double;
  MaxLoad: Double;
  MapL, MapT, MapR, MapB, LX, LY, LabW: Integer;
  { One obstacle slot per marker plus one per label. }
  OccX, OccY, OccW: array[0..2 * DOC_COUNT - 1] of Integer;
  PXa, PYa: array[0..DOC_COUNT - 1] of Double;
  OccN, Attempt: Integer;
  Free: Boolean;
  SimMin, SimMax: Double;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Latent semantic analysis - documents find their topics',
    Format('docs=%d  terms=%d  rank=%d  energy=%.1f%%  rel.err=%.3f',
      [Model.DocCount, Model.TermCount, Model.Rank, Model.EnergyRatio * 100,
      Model.RelativeError]),
    'RMatrixSVD on a 10x12 term-document count matrix.',
    VDemoBlue);

  if not Model.ModelOK then
    begin
      C.DrawText('LSA model failed.', 24, 120, 14, VDemoRed);
      DrawVFooter(C, 'Latent semantic analysis: model failed.');
      Exit;
    end;

  Panel(C, TOP_X, TOP_Y, TOP_W, TOP_H, 'SINGULAR VALUE SPECTRUM',
    Format('s1=%.2f; amber = rank-3 cut; x = component index', [Model.W[0]]));
  DrawVPlotGrid(C, TOP_X + 30, TOP_Y + 48, TOP_W - 44, TOP_H - 68, 4, 4);
  MaxW := Max(1e-9, Model.W[0]);
  CW := Max(1, (TOP_W - 50) div Min(DOC_COUNT, TERM_COUNT));
  for K := 0 to Min(DOC_COUNT, TERM_COUNT) - 1 do
    begin
      V := Model.W[K] / MaxW;
      CX := TOP_X + 34 + K * CW;
      CY := TOP_Y + TOP_H - 20 - Round(V * (TOP_H - 74));
      if K < RANK_K then
          Col := VDemoAmber
      else
          Col := VDemoBlue;
      C.FillRect(CX, CY, CX + CW - 3, TOP_Y + TOP_H - 20, Col);
      { Centre each index under its own bar: the old left-aligned label plus two
        inline captions made the tick row read like garbage. }
      C.DrawText(Format('%d', [K + 1]), CX + CW div 2 - 3,
        TOP_Y + TOP_H - 14, 7, VDemoMuted);
    end;

  Panel(C, MAP_X, MAP_Y, MAP_W, MAP_H, 'DOCUMENT MAP',
    'U columns 1 and 2; colour = true topic, D10 is mixed');
  MinU := 1e30; MaxU := -1e30; MinV := 1e30; MaxV := -1e30;
  for I := 0 to DOC_COUNT - 1 do
    begin
      MinU := Min(MinU, Model.LeftU[I, 0]);
      MaxU := Max(MaxU, Model.LeftU[I, 0]);
      MinV := Min(MinV, Model.LeftU[I, 1]);
      MaxV := Max(MaxV, Model.LeftU[I, 1]);
    end;
  if MaxU - MinU < 1e-9 then MaxU := MinU + 1;
  if MaxV - MinV < 1e-9 then MaxV := MinV + 1;
  { Keep every marker and label inside the plot rectangle: the old formula put
    the top row above the frame, on top of the subtitle. }
  MapL := MAP_X + 44;
  MapT := MAP_Y + 58;
  MapR := MAP_X + MAP_W - 26;
  MapB := MAP_Y + MAP_H - 34;
  C.FillRect(MAP_X + 34, MAP_Y + 44, MAP_X + MAP_W - 16, MAP_Y + MAP_H - 24,
    RasterColor(8, 12, 20, 255));
  { Documents that land on nearly the same point (D1/D10, D6/D9) printed their
    labels on top of each other, and a label could still hide behind a later
    marker.  All markers are drawn first and registered as obstacles, then each
    label takes the first free slot around its own marker. }
  for I := 0 to DOC_COUNT - 1 do
    begin
      PXa[I] := MapL + (Model.LeftU[I, 0] - MinU) / (MaxU - MinU) * (MapR - MapL);
      PYa[I] := MapB - (Model.LeftU[I, 1] - MinV) / (MaxV - MinV) * (MapB - MapT);
      TopicColor(TOPIC_OF[I], Col);
      C.FillCircle(Vec2(PXa[I], PYa[I]), 5.0, Col);
    end;
  OccN := 0;
  for I := 0 to DOC_COUNT - 1 do
    begin
      OccX[OccN] := Round(PXa[I]) - 6;
      OccY[OccN] := Round(PYa[I]) - 6;
      OccW[OccN] := 12;
      Inc(OccN);
    end;
  for I := 0 to DOC_COUNT - 1 do
    begin
      { 5.4 px per glyph matches the 8 pt demo face better than 4.6 and keeps a
        visible gap to the neighbouring marker. }
      LabW := Round(5.4 * Length(DOC_NAMES[I]));
      LX := 0;
      LY := 0;
      for Attempt := 0 to 5 do
        begin
          case Attempt of
            0: begin
                 LX := Round(PXa[I]) + 8;
                 LY := Round(PYa[I]) - 8;
               end;
            1: begin
                 LX := Round(PXa[I]) + 8;
                 LY := Round(PYa[I]) + 3;
               end;
            2: begin
                 LX := Round(PXa[I]) - 8 - LabW;
                 LY := Round(PYa[I]) - 8;
               end;
            3: begin
                 LX := Round(PXa[I]) - 8 - LabW;
                 LY := Round(PYa[I]) + 3;
               end;
            4: begin
                 LX := Round(PXa[I]) - LabW div 2;
                 LY := Round(PYa[I]) - 20;
               end;
          else
            begin
              LX := Round(PXa[I]) - LabW div 2;
              LY := Round(PYa[I]) + 15;
            end;
          end;
          if LX < MapL - 8 then
              LX := MapL - 8;
          if LX + LabW > MapR + 8 then
              LX := MapR + 8 - LabW;
          { A slot that leaves the plot rectangle is not a candidate at all;
            clamping afterwards is what pushed D5 below the frame before. }
          if (LY < MapT - 12) or (LY > MapB - 2) then
              Continue;
          Free := True;
          for K := 0 to OccN - 1 do
            if (LX < OccX[K] + OccW[K] + 2) and (OccX[K] < LX + LabW + 2) and
               (LY < OccY[K] + 12) and (OccY[K] < LY + 12) then
                Free := False;
          if Free then
              Break;
        end;
      { Last resort: stay inside the frame even if every slot was taken, so a
        crowded corner can never print a label outside the panel. }
      if LY > MapB - 2 then
          LY := MapB - 2;
      if LY < MapT - 12 then
          LY := MapT - 12;
      if LX < MapL - 8 then
          LX := MapL - 8;
      if LX + LabW > MapR + 8 then
          LX := MapR + 8 - LabW;
      if OccN < 2 * DOC_COUNT then
        begin
          OccX[OccN] := LX;
          OccY[OccN] := LY;
          OccW[OccN] := LabW;
          Inc(OccN);
        end;
      C.DrawText(DOC_NAMES[I], LX, LY, 8, VDemoText);
    end;
  { The legend sits on its own strip below the plot rectangle: inside the plot
    it overlapped D7 / D8, which live in that corner. }
  C.DrawText('topic 1', MAP_X + 40, MAP_Y + MAP_H - 18, 7,
    RasterColor(86, 158, 255, 255));
  C.DrawText('topic 2', MAP_X + 88, MAP_Y + MAP_H - 18, 7,
    RasterColor(245, 170, 74, 255));
  C.DrawText('topic 3', MAP_X + 136, MAP_Y + MAP_H - 18, 7,
    RasterColor(93, 210, 150, 255));

  Panel(C, INFO_X, INFO_Y, INFO_W, INFO_H, 'RANK-3 APPROXIMATION',
    'keep three singular triplets');
  C.DrawText(Format('captured energy: %.1f%%', [Model.EnergyRatio * 100]),
    INFO_X + 14, INFO_Y + 52, 9, VDemoGreen);
  C.DrawText(Format('relative Frobenius error: %.3f', [Model.RelativeError]),
    INFO_X + 14, INFO_Y + 76, 9, VDemoAmber);
  C.DrawText(Format('intra-topic cosine: %.3f', [Model.IntraSimilarity]),
    INFO_X + 14, INFO_Y + 108, 9, VDemoBlue);
  C.DrawText(Format('inter-topic cosine: %.3f', [Model.InterSimilarity]),
    INFO_X + 14, INFO_Y + 132, 9, VDemoMuted);
  C.DrawText('A_k = U_k * diag(W_k) * VT_k', INFO_X + 14, INFO_Y + 162, 8, VDemoMuted);
  C.DrawText('The gap between intra and inter is the LSA win.', INFO_X + 14,
    INFO_Y + 180, 7, VDemoMuted);

  Panel(C, SIM_X, SIM_Y, SIM_W, SIM_H, 'DOCUMENT SIMILARITY',
    'cosine of the rank-3 embedding; blue = low, orange = high');
  { 14 px rows pushed row D10 past the panel frame, and a fixed (V+1)/2 map made
    almost every cell the same warm tone.  Rows are 13 px and the ramp is scaled
    to the observed range, so within-topic pairs separate from the rest. }
  CH := (SIM_H - 52) div DOC_COUNT;
  CW := 26;
  SimMin := 2;
  SimMax := -2;
  for I := 0 to DOC_COUNT - 1 do
    for J := 0 to DOC_COUNT - 1 do
      begin
        V := Cosine3(Model.LeftU, I, J, RANK_K);
        SimMin := Min(SimMin, V);
        SimMax := Max(SimMax, V);
      end;
  if SimMax - SimMin < 1e-6 then
      SimMax := SimMin + 1;
  for I := 0 to DOC_COUNT - 1 do
    for J := 0 to DOC_COUNT - 1 do
      begin
        V := Cosine3(Model.LeftU, I, J, RANK_K);
        T := (V - SimMin) / (SimMax - SimMin);
        C.FillRect(SIM_X + 38 + J * CW, SIM_Y + 46 + I * CH,
          SIM_X + 38 + (J + 1) * CW - 1, SIM_Y + 46 + (I + 1) * CH - 1,
          RasterColor(Round(40 + 200 * T), Round(48 + 110 * T),
            Round(120 - 70 * T), 255));
      end;
  for I := 0 to DOC_COUNT - 1 do
    begin
      C.DrawText(DOC_NAMES[I], SIM_X + 8, SIM_Y + 46 + I * CH + 3, 7, VDemoMuted);
      C.DrawText(DOC_NAMES[I], SIM_X + 42 + I * CW, SIM_Y + 34, 7, VDemoMuted);
    end;

  Panel(C, TERM_X, TERM_Y, TERM_W, TERM_H, 'TERM LOADINGS (CONCEPT 1)',
    'VT row 1; sign is arbitrary, so the anchor term is made positive');
  SignV := 1;
  if Model.VT[0, 0] < 0 then
      SignV := -1;
  for J := 0 to TERM_COUNT - 1 do
      LoadV[J] := SignV * Model.VT[0, J];
  MaxLoad := 1e-9;
  for J := 0 to TERM_COUNT - 1 do
      MaxLoad := Max(MaxLoad, Abs(LoadV[J]));
  ZeroX := TERM_X + 170;
  C.LineF(ZeroX, TERM_Y + 40, ZeroX, TERM_Y + TERM_H - 10, VDemoGrid, False);
  for J := 0 to TERM_COUNT - 1 do
    begin
      Y := TERM_Y + 44 + J * 11;
      C.DrawText(TERM_NAMES[J], TERM_X + 10, Y - 1, 6, VDemoMuted);
      BarLen := Abs(LoadV[J]) / MaxLoad * (TERM_W - 210);
      if LoadV[J] >= 0 then
          C.FillRect(ZeroX, Y, ZeroX + BarLen, Y + 7, VDemoBlue)
      else
          C.FillRect(Max(TERM_X + 120, ZeroX - BarLen), Y, ZeroX,
            Y + 7, VDemoAmber);
    end;
  { The lone '+' / '-' marks promised negative bars that this concept never has;
    they read as stray dots beside the bars, so the zero line alone marks sign. }
  DrawVKpiRow(C, 20, 540, 900, 80,
    ['DOCUMENTS', 'TERMS', 'RANK', 'CAPTURED ENERGY'],
    [IntToStr(Model.DocCount), IntToStr(Model.TermCount),
     IntToStr(Model.Rank), Format('%.1f%%', [Model.EnergyRatio * 100])],
    ['D1..D10', 'space/food/sport vocabulary', 'three singular triplets',
     Format('relative error %.3f', [Model.RelativeError])],
    VDemoBlue);
  DrawVFooter(C, 'LSA keeps co-occurrence, throws away exact word order; rank controls the compression.');
end;

function BuildLSAReport(const Model: TLSAModel): string;
var
  Lines: TStringList;
  FailCount, I: Integer;
begin
  Lines := TStringList.Create;
  try
    FailCount := 0;
    if Model.DocCount <> DOC_COUNT then
        Inc(FailCount);
    if Model.TermCount <> TERM_COUNT then
        Inc(FailCount);
    if Model.Rank <> RANK_K then
        Inc(FailCount);
    if Model.W[0] <= 0 then
        Inc(FailCount);
    if Model.EnergyRatio < 0.8 then
        Inc(FailCount);
    if Model.RelativeError > 0.40 then
        Inc(FailCount);
    if Model.IntraSimilarity <= Model.InterSimilarity then
        Inc(FailCount);

    Lines.Add('LATENT_SEMANTIC_ANALYSIS_SELFTEST');
    Lines.Add(Format('docs=%d', [Model.DocCount]));
    Lines.Add(Format('terms=%d', [Model.TermCount]));
    Lines.Add(Format('rank=%d', [Model.Rank]));
    for I := 0 to Min(DOC_COUNT, TERM_COUNT) - 1 do
        Lines.Add(Format('singular_%d=%.9f', [I + 1, Model.W[I]]));
    Lines.Add(Format('energy_ratio=%.9f', [Model.EnergyRatio]));
    Lines.Add(Format('relative_error=%.9f', [Model.RelativeError]));
    Lines.Add(Format('intra_similarity=%.9f', [Model.IntraSimilarity]));
    Lines.Add(Format('inter_similarity=%.9f', [Model.InterSimilarity]));
    Lines.Add(Format('TOTAL_FAIL=%d', [FailCount]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
