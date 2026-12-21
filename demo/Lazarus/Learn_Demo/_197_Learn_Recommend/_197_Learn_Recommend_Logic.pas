unit _197_Learn_Recommend_Logic;

{$MODE DELPHI}{$H+}

{ Retail recommendation demo.

  The catalogue has five categories.  Synthetic shoppers interact mainly with
  one category, so item-item co-visitation, user-user neighbours, latent factors
  and a content/popularity blend can be compared on one sparse matrix.  The
  report also shows a cold-start item and a cold-start user. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.Recommend, Z.MemoryRaster,
  LearnDemo.Compat;

const
  RETAIL_USERS = 120;
  RETAIL_ITEMS = 40;
  RETAIL_CATEGORIES = 5;
  RETAIL_ITEMS_PER_CATEGORY = 8;
  RETAIL_CHART_WIDTH = 940;
  RETAIL_CHART_HEIGHT = 680;
  RETAIL_NEW_ITEM = 900040;

type
  TRetailModel = record
    OK: Boolean;
    Message: string;
    UserCount: Integer;
    ItemCount: Integer;
    RatingCount: Integer;
    Modes: array[0..3] of TRecommendMetrics;
    ModeNames: array[0..3] of string;
    BestMode: Integer;
    BestHit: Double;
    TopRecs: TRecommendList;
    TopExplain: string;
    ColdRecs: TRecommendList;
    NewItemRank: Integer;
    NewItemScore: Double;
  end;

function GenerateRetailRatings(out Ratings: TRecommendRatingArray;
  const Seed: Integer): Boolean;
function BuildRetailModel(const Ratings: TRecommendRatingArray;
  out Model: TRetailModel): Boolean;
function BuildRetailChart(const Model: TRetailModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildRetailReport(const Model: TRetailModel): string;
function BuildRetailInputText: string;
function ExportRetailCSV(const Model: TRetailModel;
  const FileName: string): Boolean;
{ Generates the rating matrix, fits all four recommenders and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

const
  CATEGORY_NAMES: array[0..4] of string =
    ('Home', 'Beauty', 'Sports', 'Tech', 'Grocery');

function ItemLabel(const AItemID: Integer): string;
begin
  if AItemID >= RETAIL_NEW_ITEM then
      Result := 'NEW'
  else if (AItemID >= 0) and (AItemID < RETAIL_ITEMS) then
      Result := Format('%s-%02d', [CATEGORY_NAMES[AItemID div RETAIL_ITEMS_PER_CATEGORY],
        AItemID mod RETAIL_ITEMS_PER_CATEGORY + 1])
  else
      Result := 'item-' + IntToStr(AItemID);
end;

function ModeName(const AMode: TRecommendMode): string;
begin
  case AMode of
    rmItemCF: Result := 'itemCF';
    rmUserCF: Result := 'userCF';
    rmSVD: Result := 'SVD / BPR';
    rmHybrid: Result := 'hybrid';
  else
    Result := RecommendModeText(AMode);
  end;
end;

function ReasonColor(const AReason: TRecommendReason): TRColor;
begin
  case AReason of
    rrCollaborative: Result := DemoAccentBlue;
    rrSvd: Result := DemoAccentAmber;
    rrContent: Result := DemoAccentGreen;
    rrPopular: Result := DemoAccentRed;
  else
    Result := DemoMuted;
  end;
end;

function Num2(const V: Double): string;
begin
  Result := FormatFloat('0.000', V);
end;

function GenerateRetailRatings(out Ratings: TRecommendRatingArray;
  const Seed: Integer): Boolean;
var
  U, K, N, Cat, Item, Count, Attempt: Integer;
  Used: array of Byte;
  Value: Double;
begin
  Result := False;
  SetLength(Ratings, 0);
  if (RETAIL_USERS <= 0) or (RETAIL_ITEMS <= 0) then Exit;
  TMT19937.SetSeed(Seed);
  Count := 0;
  SetLength(Used, RETAIL_ITEMS);
  for U := 0 to RETAIL_USERS - 1 do
    begin
      Cat := U mod RETAIL_CATEGORIES;
      FillChar(Used[0], RETAIL_ITEMS, 0);
      N := 7 + TMT19937.RandomRange(0, 3);
      for K := 0 to N - 1 do
        begin
          Attempt := 0;
          if K < N - 1 then
            repeat
              Item := Cat * RETAIL_ITEMS_PER_CATEGORY +
                TMT19937.RandomRange(0, RETAIL_ITEMS_PER_CATEGORY);
              Inc(Attempt);
            until (Used[Item] = 0) or (Attempt > 24)
          else
              Item := TMT19937.RandomRange(0, RETAIL_ITEMS);
          if Used[Item] <> 0 then
              Continue;
          Used[Item] := 1;
          if Item div RETAIL_ITEMS_PER_CATEGORY = Cat then
              Value := 5.0
          else
              Value := 3.0;
          SetLength(Ratings, Count + 1);
          Ratings[Count].UserID := U;
          Ratings[Count].ItemID := Item;
          Ratings[Count].Value := Value;
          Inc(Count);
        end;
    end;
  Result := Count > 0;
end;

procedure AddRetailFeatures(E: TRecommendEngine);
var
  I, D, Cat: Integer;
  Feat: TLVec;
begin
  for I := 0 to RETAIL_ITEMS - 1 do
    begin
      Cat := I div RETAIL_ITEMS_PER_CATEGORY;
      SetLength(Feat, RETAIL_CATEGORIES);
      for D := 0 to RETAIL_CATEGORIES - 1 do
          Feat[D] := 0;
      if (Cat >= 0) and (Cat < RETAIL_CATEGORIES) then
          Feat[Cat] := 1.0;
      E.SetItemFeatures(I, Feat);
    end;
end;

function EvaluateMode(const Ratings: TRecommendRatingArray;
  const AMode: TRecommendMode; out Metrics: TRecommendMetrics): Boolean;
var
  E: TRecommendEngine;
  Cfg: TRecommendConfig;
begin
  Result := False;
  Metrics := Default(TRecommendMetrics);
  Cfg := DefaultRecommendConfig;
  Cfg.Mode := AMode;
  Cfg.TopN := 8;
  Cfg.Shrinkage := 5.0;
  Cfg.SvdFactors := 10;
  Cfg.SvdEpochs := 60;
  Cfg.SvdLearningRate := 0.045;
  Cfg.SvdRegularization := 0.010;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddRetailFeatures(E);
    E.Fit;
    Metrics := E.EvaluateHoldout(0.25, 8);
    Result := True;
  finally
    DisposeObject(E);
  end;
end;

function BuildRetailModel(const Ratings: TRecommendRatingArray;
  out Model: TRetailModel): Boolean;
var
  E: TRecommendEngine;
  Cfg: TRecommendConfig;
  Rec: TRecommendList;
  Feat: TLVec;
  I, Rank: Integer;
begin
  Result := False;
  Model := Default(TRetailModel);
  if Length(Ratings) = 0 then
    begin
      Model.Message := 'no ratings';
      Exit;
    end;
  Model.ModeNames[0] := ModeName(rmItemCF);
  Model.ModeNames[1] := ModeName(rmUserCF);
  Model.ModeNames[2] := ModeName(rmSVD);
  Model.ModeNames[3] := ModeName(rmHybrid);
  if not EvaluateMode(Ratings, rmItemCF, Model.Modes[0]) then Exit;
  if not EvaluateMode(Ratings, rmUserCF, Model.Modes[1]) then Exit;
  if not EvaluateMode(Ratings, rmSVD, Model.Modes[2]) then Exit;
  if not EvaluateMode(Ratings, rmHybrid, Model.Modes[3]) then Exit;

  Model.BestMode := 0;
  Model.BestHit := Model.Modes[0].HitRate;
  for I := 1 to 3 do
    if Model.Modes[I].HitRate > Model.BestHit then
      begin
        Model.BestHit := Model.Modes[I].HitRate;
        Model.BestMode := I;
      end;
  Model.UserCount := Model.Modes[0].Users;
  Model.ItemCount := Model.Modes[0].Items;
  Model.RatingCount := Model.Modes[0].Ratings;

  Cfg := DefaultRecommendConfig;
  Cfg.Mode := rmHybrid;
  Cfg.TopN := 8;
  Cfg.Shrinkage := 5.0;
  Cfg.SvdFactors := 10;
  Cfg.SvdEpochs := 60;
  Cfg.SvdLearningRate := 0.045;
  Cfg.SvdRegularization := 0.010;
  Cfg.ContentWeight := 0.45;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddRetailFeatures(E);
    SetLength(Feat, RETAIL_CATEGORIES);
    for I := 0 to RETAIL_CATEGORIES - 1 do
        Feat[I] := 0;
    Feat[0] := 1.0;
    E.SetItemFeatures(RETAIL_NEW_ITEM, Feat);
    E.Fit;
    Model.TopRecs := E.Recommend(0, 8);
    if Length(Model.TopRecs) > 0 then
        Model.TopExplain := E.Explain(0, Model.TopRecs[0].ItemID)
    else
        Model.TopExplain := 'no recommendation';
    Model.ColdRecs := E.RecommendCold(8);
    Rec := E.Recommend(0, RETAIL_ITEMS);
    Model.NewItemRank := 0;
    Model.NewItemScore := 0;
    for Rank := 0 to Length(Rec) - 1 do
      if Rec[Rank].ItemID = RETAIL_NEW_ITEM then
        begin
          Model.NewItemRank := Rank + 1;
          Model.NewItemScore := Rec[Rank].Score;
          Break;
        end;
  finally
    DisposeObject(E);
  end;
  Model.OK := True;
  Model.Message := 'ok';
  Result := True;
end;

function BuildRetailInputText: string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('RETAIL RECOMMENDATION INPUT');
    Lines.Add('--------------------------');
    Lines.Add(Format('users=%d items=%d categories=%d', [RETAIL_USERS, RETAIL_ITEMS,
      RETAIL_CATEGORIES]));
    Lines.Add(Format('sparsity=%.1f%%', [100.0 * (1.0 - (RETAIL_USERS * 8.0) /
      (RETAIL_USERS * RETAIL_ITEMS))]));
    Lines.Add('');
    Lines.Add('Each shopper has one dominant category, plus one exploratory item.');
    Lines.Add('Category blocks:');
    for I := 0 to RETAIL_CATEGORIES - 1 do
        Lines.Add(Format('  %-8s items %2d..%2d', [CATEGORY_NAMES[I],
          I * RETAIL_ITEMS_PER_CATEGORY + 1,
          (I + 1) * RETAIL_ITEMS_PER_CATEGORY]));
    Lines.Add('');
    Lines.Add('The engine sees only (user, item, value); names are UI decoration.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildRetailReport(const Model: TRetailModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('RECOMMENDATION ENGINE / RETAIL');
    Lines.Add('------------------------------');
    Lines.Add(Format('users=%d items=%d ratings=%d', [Model.UserCount, Model.ItemCount,
      Model.RatingCount]));
    Lines.Add('');
    Lines.Add('OFFLINE HOLDOUT (25%, K=8)');
    Lines.Add(Format('%-12s %8s %8s %8s %8s', ['mode', 'hit', 'ndcg', 'mrr', 'cover']));
    for I := 0 to 3 do
        Lines.Add(Format('%-12s %8.4f %8.4f %8.4f %8.4f',
          [Model.ModeNames[I], Model.Modes[I].HitRate, Model.Modes[I].NDCG,
           Model.Modes[I].MRR, Model.Modes[I].Coverage]));
    Lines.Add('');
    Lines.Add('TOP PICKS FOR USER 0 (hybrid)');
    for I := 0 to Length(Model.TopRecs) - 1 do
        Lines.Add(Format('%2d. %-10s score=%.4f reason=%s evidence=%d',
          [I + 1, ItemLabel(Model.TopRecs[I].ItemID), Model.TopRecs[I].Score,
           RecommendReasonText(Model.TopRecs[I].Reason),
           Model.TopRecs[I].Evidence]));
    Lines.Add('');
    Lines.Add('WHY THE FIRST PICK');
    Lines.Add(Model.TopExplain);
    Lines.Add('');
    Lines.Add('COLD-START CHECKS');
    Lines.Add(Format('cold user recommendations=%d', [Length(Model.ColdRecs)]));
    Lines.Add(Format('new item rank=%d score=%.4f', [Model.NewItemRank,
      Model.NewItemScore]));
    Lines.Add('The new item has a category feature only; collaborative evidence is zero.');
    Lines.Add('A content blend is what keeps it from being invisible.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildRetailChart(const Model: TRetailModel;
  const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 56;
  TOP_Y = 118;
  TOP_W = 540;
  TOP_H = 214;
  BOT_Y = 378;
  BOT_H = 150;
  PANEL_X = 620;
  PANEL_Y = 104;
  PANEL_W = 300;
  PANEL_H = 462;
  BAR_X = 170;
  BAR_W = 370;
var
  I, Row, Rank: Integer;
  X, Y, Len, MaxScore, Score: Double;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Recommendation engine - co-visitation, factors, and cold start',
    'A recommender is a ranking system, not a rating table.',
    'Sparse events -> itemCF / userCF / BPR-SVD -> blended top-N -> reason codes.',
    DemoAccentBlue);

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 28,
    DemoPanel);
  Result.DrawText('Offline quality by algorithm (HitRate / NDCG@8)',
    LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  for I := 0 to 3 do
    begin
      Row := TOP_Y + 12 + I * 46;
      Result.DrawText(Model.ModeNames[I], LEFT_X, Row, 9, DemoText);
      Len := Model.Modes[I].HitRate;
      if Len < 0 then Len := 0;
      if Len > 1 then Len := 1;
      Result.FillRect(Round(BAR_X), Row, Round(BAR_X + Len * BAR_W), Row + 8,
        DemoAccentBlue);
      Result.DrawText(Num2(Model.Modes[I].HitRate), Round(BAR_X + Len * BAR_W) + 6,
        Row - 2, 9, DemoMuted);
      Len := Model.Modes[I].NDCG;
      if Len < 0 then Len := 0;
      if Len > 1 then Len := 1;
      Result.FillRect(Round(BAR_X), Row + 16, Round(BAR_X + Len * BAR_W), Row + 24,
        DemoAccentAmber);
      Result.DrawText(Num2(Model.Modes[I].NDCG), Round(BAR_X + Len * BAR_W) + 6,
        Row + 14, 9, DemoMuted);
    end;
  Result.DrawText('blue = HitRate   amber = NDCG', BAR_X, TOP_Y + TOP_H - 10, 9, DemoMuted);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 28,
    DemoPanel);
  Result.DrawText('Blended top-8 for user 0', LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  MaxScore := 0.001;
  for I := 0 to Length(Model.TopRecs) - 1 do
    if Model.TopRecs[I].Score > MaxScore then
        MaxScore := Model.TopRecs[I].Score;
  for Rank := 0 to Min(7, Length(Model.TopRecs) - 1) do
    begin
      Y := BOT_Y + 10 + Rank * 17;
      Result.DrawText(ItemLabel(Model.TopRecs[Rank].ItemID), LEFT_X, Y - 1, 9, DemoText);
      Score := Model.TopRecs[Rank].Score;
      if Score < 0 then Score := 0;
      Len := Score / MaxScore;
      X := LEFT_X + 92;
      Result.FillRect(Round(X), Round(Y), Round(X + Len * 330), Round(Y) + 10,
        ReasonColor(Model.TopRecs[Rank].Reason));
      Result.DrawText(Num2(Score), Round(X + Len * 330) + 6, Y - 1, 9, DemoMuted);
    end;
  Result.DrawText('bar colour = reason (blue CF, amber SVD, green content, red popular)',
    LEFT_X, BOT_Y + BOT_H - 6, 8, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'The best offline score is not the product. The product question is which ' +
    'recommendation the shopper can understand and act on.',
    'Homepage carousel, basket cross-sell, category landing page, re-order list.',
    'Implicit events -> itemCF and BPR-SVD -> hybrid blend -> reason code and rank.',
    'Sparse users look deceptively easy to serve. Popularity can win offline while ' +
    'destroying discovery. Always report coverage and cold-start behaviour.',
    DemoAccentBlue);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['USERS', 'ITEMS', 'RATINGS', 'BEST HIT@8'],
    [FmtInt(Model.UserCount), FmtInt(Model.ItemCount), FmtInt(Model.RatingCount),
     FmtPct(Model.BestHit, 1)],
    ['synthetic shoppers', 'catalogue size', 'sparse events', Model.ModeNames[Model.BestMode]],
    DemoAccentBlue);

  DrawDemoFooter(Result,
    'Synthetic category-block interactions. Offline metrics are a screening tool, not a launch decision.');
end;

function ExportRetailCSV(const Model: TRetailModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('user,rank,item,label,score,reason,evidence');
    for I := 0 to Length(Model.TopRecs) - 1 do
        Lines.Add(Format('0,%d,%d,%s,%.6f,%s,%d',
          [I + 1, Model.TopRecs[I].ItemID, ItemLabel(Model.TopRecs[I].ItemID),
           Model.TopRecs[I].Score, RecommendReasonText(Model.TopRecs[I].Reason),
           Model.TopRecs[I].Evidence]));
    Lines.Add('');
    Lines.Add('mode,hitrate,ndcg,mrr,coverage');
    for I := 0 to 3 do
        Lines.Add(Format('%s,%.6f,%.6f,%.6f,%.6f',
          [Model.ModeNames[I], Model.Modes[I].HitRate, Model.Modes[I].NDCG,
           Model.Modes[I].MRR, Model.Modes[I].Coverage]));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Ratings: TRecommendRatingArray;
  Model: TRetailModel;
begin
  Result := nil;
  Model := Default(TRetailModel);
  if not GenerateRetailRatings(Ratings, 20261124) then
      Exit;
  if not BuildRetailModel(Ratings, Model) then
      Exit;
  Result := BuildRetailChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Ratings: TRecommendRatingArray;
  Model: TRetailModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Model := Default(TRetailModel);
  Lines := TStringList.Create;
  try
    Pass := GenerateRetailRatings(Ratings, 20261124) and Pass;
    Pass := BuildRetailModel(Ratings, Model) and Pass;
    Lines.Add('RECOMMENDATION / RETAIL SELFTEST');
    Lines.Add('--------------------------------');
    Lines.Add(Format('users=%d items=%d ratings=%d', [Model.UserCount, Model.ItemCount,
      Model.RatingCount]));
    Lines.Add(Format('itemcf_hit=%.4f ndcg=%.4f', [Model.Modes[0].HitRate,
      Model.Modes[0].NDCG]));
    Lines.Add(Format('usercf_hit=%.4f ndcg=%.4f', [Model.Modes[1].HitRate,
      Model.Modes[1].NDCG]));
    Lines.Add(Format('svd_hit=%.4f ndcg=%.4f', [Model.Modes[2].HitRate,
      Model.Modes[2].NDCG]));
    Lines.Add(Format('hybrid_hit=%.4f ndcg=%.4f', [Model.Modes[3].HitRate,
      Model.Modes[3].NDCG]));
    Lines.Add(Format('best_mode=%d best_hit=%.4f', [Model.BestMode, Model.BestHit]));
    Lines.Add(Format('top_recs=%d cold_recs=%d new_item_rank=%d',
      [Length(Model.TopRecs), Length(Model.ColdRecs), Model.NewItemRank]));
    if not Model.OK then Pass := False;
    if Model.Modes[0].HitRate < 0.60 then Pass := False;
    if Model.Modes[2].HitRate < 0.60 then Pass := False;
    if Model.Modes[3].HitRate < 0.60 then Pass := False;
    if Model.BestHit < 0.65 then Pass := False;
    if Length(Model.TopRecs) < 5 then Pass := False;
    if Model.NewItemRank = 0 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

