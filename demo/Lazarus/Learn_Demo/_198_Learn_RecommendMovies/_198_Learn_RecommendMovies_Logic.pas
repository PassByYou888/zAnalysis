unit _198_Learn_RecommendMovies_Logic;

{$MODE DELPHI}{$H+}

{ Movie recommendation demo.

  Users have two preferred genres.  The demo compares itemCF, userCF and a
  content-aware hybrid, then explains a pick through shared viewers and genre
  affinity.  A new title with genre metadata only is ranked through the content
  channel, which is the cold-start case a catalogue team actually faces. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.Recommend, Z.MemoryRaster,
  LearnDemo.Compat;

const
  MOVIE_USERS = 150;
  MOVIE_ITEMS = 60;
  MOVIE_GENRES = 6;
  MOVIE_PER_GENRE = 10;
  MOVIE_CHART_WIDTH = 940;
  MOVIE_CHART_HEIGHT = 680;
  MOVIE_NEW_ITEM = 900060;

type
  TMovieModel = record
    OK: Boolean;
    Message: string;
    UserCount: Integer;
    ItemCount: Integer;
    RatingCount: Integer;
    Modes: array[0..2] of TRecommendMetrics;
    ModeNames: array[0..2] of string;
    TopRecs: TRecommendList;
    SimilarRecs: TRecommendList;
    ColdRecs: TRecommendList;
    TopExplain: string;
    GenreProfile: array[0..MOVIE_GENRES - 1] of Double;
    NewItemRank: Integer;
    BestMode: Integer;
  end;

function GenerateMovieRatings(out Ratings: TRecommendRatingArray;
  const Seed: Integer): Boolean;
function BuildMovieModel(const Ratings: TRecommendRatingArray;
  out Model: TMovieModel): Boolean;
function BuildMovieChart(const Model: TMovieModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildMovieReport(const Model: TMovieModel): string;
function BuildMovieInputText: string;
function ExportMovieCSV(const Model: TMovieModel; const FileName: string): Boolean;
{ Generates the rating matrix, fits the three recommenders and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

const
  GENRE_NAMES: array[0..5] of string =
    ('Drama', 'Comedy', 'Action', 'SciFi', 'Romance', 'Doc');

function MovieLabel(const AItemID: Integer): string;
begin
  if AItemID >= MOVIE_NEW_ITEM then
      Result := 'NEW TITLE'
  else if (AItemID >= 0) and (AItemID < MOVIE_ITEMS) then
      Result := Format('%s-%02d', [GENRE_NAMES[AItemID div MOVIE_PER_GENRE],
        AItemID mod MOVIE_PER_GENRE + 1])
  else
      Result := 'movie-' + IntToStr(AItemID);
end;

function GenreOf(const AItemID: Integer): Integer;
begin
  if AItemID >= MOVIE_NEW_ITEM then
      Result := 0
  else
      Result := AItemID div MOVIE_PER_GENRE;
  if (Result < 0) or (Result >= MOVIE_GENRES) then
      Result := 0;
end;

function ModeName(const AMode: TRecommendMode): string;
begin
  case AMode of
    rmItemCF: Result := 'itemCF';
    rmUserCF: Result := 'userCF';
    rmHybrid: Result := 'hybrid';
  else
    Result := RecommendModeText(AMode);
  end;
end;

function ReasonColor(const AReason: TRecommendReason): TRColor;
begin
  case AReason of
    rrCollaborative: Result := DemoAccentBlue;
    rrContent: Result := DemoAccentGreen;
    rrPopular: Result := DemoAccentRed;
    rrSvd: Result := DemoAccentAmber;
  else
    Result := DemoMuted;
  end;
end;

function Num2(const V: Double): string;
begin
  Result := FormatFloat('0.000', V);
end;

function GenerateMovieRatings(out Ratings: TRecommendRatingArray;
  const Seed: Integer): Boolean;
var
  U, K, N, G1, G2, Item, Count, Attempt: Integer;
  Used: array of Byte;
  Value: Double;
begin
  Result := False;
  SetLength(Ratings, 0);
  TMT19937.SetSeed(Seed);
  Count := 0;
  SetLength(Used, MOVIE_ITEMS);
  for U := 0 to MOVIE_USERS - 1 do
    begin
      G1 := U mod MOVIE_GENRES;
      G2 := (U + 3) mod MOVIE_GENRES;
      FillChar(Used[0], MOVIE_ITEMS, 0);
      N := 9 + TMT19937.RandomRange(0, 3);
      for K := 0 to N - 1 do
        begin
          Attempt := 0;
          if K < 5 then
            repeat
              Item := G1 * MOVIE_PER_GENRE + TMT19937.RandomRange(0, MOVIE_PER_GENRE);
              Inc(Attempt);
            until (Used[Item] = 0) or (Attempt > 24)
          else if K < 9 then
            repeat
              Item := G2 * MOVIE_PER_GENRE + TMT19937.RandomRange(0, MOVIE_PER_GENRE);
              Inc(Attempt);
            until (Used[Item] = 0) or (Attempt > 24)
          else
              Item := TMT19937.RandomRange(0, MOVIE_ITEMS);
          if Used[Item] <> 0 then
              Continue;
          Used[Item] := 1;
          if GenreOf(Item) = G1 then Value := 5.0
          else if GenreOf(Item) = G2 then Value := 4.0
          else Value := 2.0;
          SetLength(Ratings, Count + 1);
          Ratings[Count].UserID := U;
          Ratings[Count].ItemID := Item;
          Ratings[Count].Value := Value;
          Inc(Count);
        end;
    end;
  Result := Count > 0;
end;

procedure AddMovieFeatures(E: TRecommendEngine);
var
  I, D, G: Integer;
  Feat: TLVec;
begin
  for I := 0 to MOVIE_ITEMS - 1 do
    begin
      G := GenreOf(I);
      SetLength(Feat, MOVIE_GENRES);
      for D := 0 to MOVIE_GENRES - 1 do
          Feat[D] := 0;
      Feat[G] := 1.0;
      E.SetItemFeatures(I, Feat);
    end;
end;

function EvaluateMode(const Ratings: TRecommendRatingArray;
  const AMode: TRecommendMode; const AContentWeight: Double;
  out Metrics: TRecommendMetrics): Boolean;
var
  E: TRecommendEngine;
  Cfg: TRecommendConfig;
begin
  Result := False;
  Metrics := Default(TRecommendMetrics);
  Cfg := DefaultRecommendConfig;
  Cfg.Mode := AMode;
  Cfg.TopN := 8;
  Cfg.Shrinkage := 6.0;
  Cfg.SvdFactors := 10;
  Cfg.SvdEpochs := 60;
  Cfg.SvdLearningRate := 0.045;
  Cfg.SvdRegularization := 0.010;
  Cfg.ContentWeight := AContentWeight;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddMovieFeatures(E);
    E.Fit;
    Metrics := E.EvaluateHoldout(0.25, 8);
    Result := True;
  finally
    DisposeObject(E);
  end;
end;

function BuildMovieModel(const Ratings: TRecommendRatingArray;
  out Model: TMovieModel): Boolean;
var
  E: TRecommendEngine;
  Cfg: TRecommendConfig;
  Feat: TLVec;
  I, G, Rank: Integer;
  AllRecs: TRecommendList;
begin
  Result := False;
  Model := Default(TMovieModel);
  if Length(Ratings) = 0 then
    begin
      Model.Message := 'no ratings';
      Exit;
    end;
  Model.ModeNames[0] := ModeName(rmItemCF);
  Model.ModeNames[1] := ModeName(rmUserCF);
  Model.ModeNames[2] := ModeName(rmHybrid);
  if not EvaluateMode(Ratings, rmItemCF, 0.25, Model.Modes[0]) then Exit;
  if not EvaluateMode(Ratings, rmUserCF, 0.25, Model.Modes[1]) then Exit;
  if not EvaluateMode(Ratings, rmHybrid, 0.45, Model.Modes[2]) then Exit;

  Model.BestMode := 0;
  for I := 1 to 2 do
    if Model.Modes[I].NDCG > Model.Modes[Model.BestMode].NDCG then
        Model.BestMode := I;
  Model.UserCount := Model.Modes[0].Users;
  Model.ItemCount := Model.Modes[0].Items;
  Model.RatingCount := Model.Modes[0].Ratings;

  Cfg := DefaultRecommendConfig;
  Cfg.Mode := rmHybrid;
  Cfg.TopN := 8;
  Cfg.Shrinkage := 6.0;
  Cfg.SvdFactors := 10;
  Cfg.SvdEpochs := 60;
  Cfg.SvdLearningRate := 0.045;
  Cfg.SvdRegularization := 0.010;
  Cfg.ContentWeight := 0.45;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddMovieFeatures(E);
    SetLength(Feat, MOVIE_GENRES);
    for G := 0 to MOVIE_GENRES - 1 do
        Feat[G] := 0;
    Feat[0] := 1.0;
    E.SetItemFeatures(MOVIE_NEW_ITEM, Feat);
    E.Fit;
    Model.TopRecs := E.Recommend(0, 8);
    if Length(Model.TopRecs) > 0 then
      begin
        Model.TopExplain := E.Explain(0, Model.TopRecs[0].ItemID);
        Model.SimilarRecs := E.SimilarItems(Model.TopRecs[0].ItemID, 5);
      end
    else
      begin
        Model.TopExplain := 'no recommendation';
        Model.SimilarRecs := nil;
      end;
    Model.ColdRecs := E.RecommendCold(6);
    for G := 0 to MOVIE_GENRES - 1 do
        Model.GenreProfile[G] := 0;
    for I := 0 to Length(Model.TopRecs) - 1 do
      begin
        G := GenreOf(Model.TopRecs[I].ItemID);
        Model.GenreProfile[G] := Model.GenreProfile[G] + 1.0;
      end;
    for G := 0 to MOVIE_GENRES - 1 do
        Model.GenreProfile[G] := Model.GenreProfile[G] /
          Max(1, Length(Model.TopRecs));
    AllRecs := E.Recommend(0, MOVIE_ITEMS);
    for Rank := 0 to Length(AllRecs) - 1 do
      begin
        if AllRecs[Rank].ItemID = MOVIE_NEW_ITEM then
          begin
            Model.NewItemRank := Rank + 1;
            Break;
          end;
      end;
  finally
    DisposeObject(E);
  end;
  Model.OK := True;
  Model.Message := 'ok';
  Result := True;
end;

function BuildMovieInputText: string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('MOVIE RECOMMENDATION INPUT');
    Lines.Add('--------------------------');
    Lines.Add(Format('users=%d titles=%d genres=%d', [MOVIE_USERS, MOVIE_ITEMS, MOVIE_GENRES]));
    Lines.Add('');
    Lines.Add('Every viewer has a primary and a secondary genre.');
    for I := 0 to MOVIE_GENRES - 1 do
        Lines.Add(Format('  %-8s titles %2d..%2d', [GENRE_NAMES[I], I * MOVIE_PER_GENRE + 1,
          (I + 1) * MOVIE_PER_GENRE]));
    Lines.Add('');
    Lines.Add('The new title carries only a genre vector; no co-visitation exists.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildMovieReport(const Model: TMovieModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('RECOMMENDATION ENGINE / MOVIES');
    Lines.Add('-------------------------------');
    Lines.Add(Format('users=%d titles=%d ratings=%d', [Model.UserCount, Model.ItemCount,
      Model.RatingCount]));
    Lines.Add('');
    Lines.Add('OFFLINE HOLDOUT (25%, K=8)');
    Lines.Add(Format('%-10s %7s %7s %7s', ['mode', 'hit', 'ndcg', 'mrr']));
    for I := 0 to 2 do
        Lines.Add(Format('%-10s %7.4f %7.4f %7.4f', [Model.ModeNames[I],
          Model.Modes[I].HitRate, Model.Modes[I].NDCG, Model.Modes[I].MRR]));
    Lines.Add('');
    Lines.Add('TOP PICKS FOR VIEWER 0 (hybrid)');
    for I := 0 to Length(Model.TopRecs) - 1 do
        Lines.Add(Format('%2d. %-12s %.4f %s', [I + 1, MovieLabel(Model.TopRecs[I].ItemID),
          Model.TopRecs[I].Score, RecommendReasonText(Model.TopRecs[I].Reason)]));
    Lines.Add('');
    Lines.Add('BECAUSE YOU WATCHED ' + MovieLabel(Model.TopRecs[0].ItemID));
    Lines.Add(Model.TopExplain);
    Lines.Add('');
    Lines.Add('SIMILAR TITLES');
    for I := 0 to Length(Model.SimilarRecs) - 1 do
        Lines.Add(Format('  %-12s %.4f', [MovieLabel(Model.SimilarRecs[I].ItemID),
          Model.SimilarRecs[I].Score]));
    Lines.Add('');
    Lines.Add(Format('new title rank=%d cold-user picks=%d', [Model.NewItemRank,
      Length(Model.ColdRecs)]));
    Lines.Add('A genre vector is not a plot, but it is enough to keep a new title');
    Lines.Add('in the candidate set instead of burying it under popularity.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildMovieChart(const Model: TMovieModel;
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
  BAR_W = 360;
var
  I, Row, G: Integer;
  Len, MaxGenre: Double;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Movie recommendation - neighbours, genres, and a new title',
    'Viewers do not rate genres; they rate titles. The genre vector is the bridge.',
    'Viewing events -> itemCF / userCF / hybrid -> genre profile -> cold-title rank.',
    DemoAccentAmber);

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 28,
    DemoPanel);
  Result.DrawText('Offline ranking quality (HitRate / NDCG@8)',
    LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  for I := 0 to 2 do
    begin
      Row := TOP_Y + 20 + I * 58;
      Result.DrawText(Model.ModeNames[I], LEFT_X, Row, 9, DemoText);
      Len := Model.Modes[I].HitRate;
      if Len < 0 then Len := 0;
      if Len > 1 then Len := 1;
      Result.FillRect(Round(BAR_X), Row, Round(BAR_X + Len * BAR_W), Row + 9,
        DemoAccentBlue);
      Result.DrawText(Num2(Model.Modes[I].HitRate), Round(BAR_X + Len * BAR_W) + 6,
        Row - 2, 9, DemoMuted);
      Len := Model.Modes[I].NDCG;
      if Len < 0 then Len := 0;
      if Len > 1 then Len := 1;
      Result.FillRect(Round(BAR_X), Row + 18, Round(BAR_X + Len * BAR_W), Row + 27,
        DemoAccentAmber);
      Result.DrawText(Num2(Model.Modes[I].NDCG), Round(BAR_X + Len * BAR_W) + 6,
        Row + 16, 9, DemoMuted);
    end;
  Result.DrawText('blue = HitRate   amber = NDCG', BAR_X, TOP_Y + TOP_H - 10, 9, DemoMuted);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 28,
    DemoPanel);
  Result.DrawText('Genre mix of the top-8 recommendations for viewer 0',
    LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  MaxGenre := 0.01;
  for G := 0 to MOVIE_GENRES - 1 do
    if Model.GenreProfile[G] > MaxGenre then
        MaxGenre := Model.GenreProfile[G];
  for G := 0 to MOVIE_GENRES - 1 do
    begin
      Row := BOT_Y + 14 + G * 19;
      Result.DrawText(GENRE_NAMES[G], LEFT_X, Row - 1, 9, DemoText);
      Len := Model.GenreProfile[G] / MaxGenre;
      Result.FillRect(LEFT_X + 80, Row, Round(LEFT_X + 80 + Len * 330), Row + 10,
        DemoAccentGreen);
      Result.DrawText(FmtPct(Model.GenreProfile[G], 0), Round(LEFT_X + 80 + Len * 330) + 6,
        Row - 1, 9, DemoMuted);
    end;
  Result.DrawText('genre share in the final slate, not in the whole catalogue',
    LEFT_X, BOT_Y + BOT_H - 6, 8, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'A movie slate needs novelty inside a familiar genre. Pure similarity turns ' +
    'the homepage into a sequel marathon.',
    'Streaming home rows, "because you watched", editorial cold-start slots.',
    'Viewing events -> itemCF and userCF -> genre content vector -> hybrid slate.',
    'UserCF is fragile when viewing history is short. Genre-only cold start can ' +
    'over-promote the same genre. Diversity and freshness need explicit constraints.',
    DemoAccentAmber);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['VIEWERS', 'TITLES', 'EVENTS', 'BEST NDCG@8'],
    [FmtInt(Model.UserCount), FmtInt(Model.ItemCount), FmtInt(Model.RatingCount),
     FmtNum(Model.Modes[Model.BestMode].NDCG)],
    ['synthetic profiles', 'six genres', 'implicit watches', Model.ModeNames[Model.BestMode]],
    DemoAccentAmber);

  DrawDemoFooter(Result,
    'Synthetic genre-block viewing. Genre labels are metadata, not a plot summary.');
end;

function ExportMovieCSV(const Model: TMovieModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('user,rank,title,genre,score,reason');
    for I := 0 to Length(Model.TopRecs) - 1 do
        Lines.Add(Format('0,%d,%s,%s,%.6f,%s', [I + 1, MovieLabel(Model.TopRecs[I].ItemID),
          GENRE_NAMES[GenreOf(Model.TopRecs[I].ItemID)], Model.TopRecs[I].Score,
          RecommendReasonText(Model.TopRecs[I].Reason)]));
    Lines.Add('');
    Lines.Add('mode,hitrate,ndcg,mrr');
    for I := 0 to 2 do
        Lines.Add(Format('%s,%.6f,%.6f,%.6f', [Model.ModeNames[I], Model.Modes[I].HitRate,
          Model.Modes[I].NDCG, Model.Modes[I].MRR]));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Ratings: TRecommendRatingArray;
  Model: TMovieModel;
begin
  Result := nil;
  Model := Default(TMovieModel);
  if not GenerateMovieRatings(Ratings, 20261125) then
      Exit;
  if not BuildMovieModel(Ratings, Model) then
      Exit;
  Result := BuildMovieChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Ratings: TRecommendRatingArray;
  Model: TMovieModel;
  Lines: TStringList;
  Pass: Boolean;
  I: Integer;
begin
  Pass := True;
  Model := Default(TMovieModel);
  Lines := TStringList.Create;
  try
    Pass := GenerateMovieRatings(Ratings, 20261125) and Pass;
    Pass := BuildMovieModel(Ratings, Model) and Pass;
    Lines.Add('RECOMMENDATION / MOVIES SELFTEST');
    Lines.Add('--------------------------------');
    Lines.Add(Format('users=%d titles=%d ratings=%d', [Model.UserCount, Model.ItemCount,
      Model.RatingCount]));
    for I := 0 to 2 do
        Lines.Add(Format('%s_hit=%.4f ndcg=%.4f', [Model.ModeNames[I],
          Model.Modes[I].HitRate, Model.Modes[I].NDCG]));
    Lines.Add(Format('best_mode=%d top_recs=%d similar=%d cold=%d new_rank=%d',
      [Model.BestMode, Length(Model.TopRecs), Length(Model.SimilarRecs),
       Length(Model.ColdRecs), Model.NewItemRank]));
    if not Model.OK then Pass := False;
    if Model.Modes[0].HitRate < 0.55 then Pass := False;
    if Model.Modes[1].HitRate < 0.45 then Pass := False;
    if Model.Modes[2].HitRate < 0.60 then Pass := False;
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

