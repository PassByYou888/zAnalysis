unit _199_Learn_RecommendNews_Logic;

{$MODE DELPHI}{$H+}

{ News/content recommendation demo.

  This scenario is intentionally cold-start heavy: some readers have no history,
  and every article is new.  A topic vector plus a popularity prior is the only
  signal available.  The demo compares content ranking with a popularity-only
  baseline and shows what a cold reader receives. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.Recommend, Z.MemoryRaster,
  LearnDemo.Compat;

const
  NEWS_USERS = 90;
  NEWS_ITEMS = 80;
  NEWS_TOPICS = 8;
  NEWS_PER_TOPIC = 10;
  NEWS_CHART_WIDTH = 940;
  NEWS_CHART_HEIGHT = 680;
  NEWS_NEW_ITEM = 900080;
  NEWS_NEW_TOPIC = 1;

type
  TNewsModel = record
    OK: Boolean;
    Message: string;
    UserCount: Integer;
    ItemCount: Integer;
    RatingCount: Integer;
    ContentMetrics: TRecommendMetrics;
    PopularMetrics: TRecommendMetrics;
    TopRecs: TRecommendList;
    ColdRecs: TRecommendList;
    TopExplain: string;
    TopicShare: array[0..NEWS_TOPICS - 1] of Double;
    NewItemRank: Integer;
    ColdUsers: Integer;
  end;

function GenerateNewsEvents(out Ratings: TRecommendRatingArray;
  const Seed: Integer): Boolean;
function BuildNewsModel(const Ratings: TRecommendRatingArray;
  out Model: TNewsModel): Boolean;
function BuildNewsChart(const Model: TNewsModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildNewsReport(const Model: TNewsModel): string;
function BuildNewsInputText: string;
function ExportNewsCSV(const Model: TNewsModel; const FileName: string): Boolean;
{ Generates the reading events, fits the content and popularity rankers, and
  renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

const
  TOPIC_NAMES: array[0..7] of string =
    ('Markets', 'AI', 'Climate', 'Health', 'Politics', 'Sports', 'Culture', 'Travel');

function ArticleLabel(const AItemID: Integer): string;
begin
  if AItemID >= NEWS_NEW_ITEM then
      Result := 'NEW ARTICLE'
  else if (AItemID >= 0) and (AItemID < NEWS_ITEMS) then
      Result := Format('%s-%02d', [TOPIC_NAMES[AItemID div NEWS_PER_TOPIC],
        AItemID mod NEWS_PER_TOPIC + 1])
  else
      Result := 'article-' + IntToStr(AItemID);
end;

function TopicOf(const AItemID: Integer): Integer;
begin
  if AItemID >= NEWS_NEW_ITEM then
      Result := NEWS_NEW_TOPIC
  else
      Result := AItemID div NEWS_PER_TOPIC;
  if (Result < 0) or (Result >= NEWS_TOPICS) then
      Result := 0;
end;

function ModeName(const AMode: TRecommendMode): string;
begin
  case AMode of
    rmContent: Result := 'content';
    rmPopular: Result := 'popular';
  else
    Result := RecommendModeText(AMode);
  end;
end;

function ReasonColor(const AReason: TRecommendReason): TRColor;
begin
  case AReason of
    rrContent: Result := DemoAccentGreen;
    rrPopular: Result := DemoAccentRed;
    rrCollaborative: Result := DemoAccentBlue;
    rrSvd: Result := DemoAccentAmber;
  else
    Result := DemoMuted;
  end;
end;

function Num2(const V: Double): string;
begin
  Result := FormatFloat('0.000', V);
end;

function GenerateNewsEvents(out Ratings: TRecommendRatingArray;
  const Seed: Integer): Boolean;
var
  U, K, N, Topic, Item, Count, Attempt, ColdUsers: Integer;
  Used: array of Byte;
begin
  Result := False;
  SetLength(Ratings, 0);
  TMT19937.SetSeed(Seed);
  Count := 0;
  ColdUsers := 0;
  SetLength(Used, NEWS_ITEMS);
  for U := 0 to NEWS_USERS - 1 do
    begin
      { One reader in ten has no click history at all. }
      if (U mod 10) = 0 then
        begin
          Inc(ColdUsers);
          Continue;
        end;
      Topic := U mod NEWS_TOPICS;
      FillChar(Used[0], NEWS_ITEMS, 0);
      N := 5 + TMT19937.RandomRange(0, 3);
      for K := 0 to N - 1 do
        begin
          Attempt := 0;
          if K < N - 1 then
            repeat
              Item := Topic * NEWS_PER_TOPIC + TMT19937.RandomRange(0, NEWS_PER_TOPIC);
              Inc(Attempt);
            until (Used[Item] = 0) or (Attempt > 24)
          else
              Item := TMT19937.RandomRange(0, NEWS_ITEMS);
          if Used[Item] <> 0 then
              Continue;
          Used[Item] := 1;
          SetLength(Ratings, Count + 1);
          Ratings[Count].UserID := U;
          Ratings[Count].ItemID := Item;
          Ratings[Count].Value := 1.0;
          Inc(Count);
        end;
    end;
  Result := Count > 0;
end;

procedure AddNewsFeatures(E: TRecommendEngine);
var
  I, D, T: Integer;
  Feat: TLVec;
begin
  for I := 0 to NEWS_ITEMS - 1 do
    begin
      T := TopicOf(I);
      SetLength(Feat, NEWS_TOPICS);
      for D := 0 to NEWS_TOPICS - 1 do
          Feat[D] := 0;
      Feat[T] := 1.0;
      E.SetItemFeatures(I, Feat);
    end;
end;

function BuildNewsModel(const Ratings: TRecommendRatingArray;
  out Model: TNewsModel): Boolean;
var
  E: TRecommendEngine;
  Cfg: TRecommendConfig;
  Feat: TLVec;
  AllRecs: TRecommendList;
  I, T, Rank, ColdCount: Integer;
  HasHistory: Boolean;
begin
  Result := False;
  Model := Default(TNewsModel);
  if Length(Ratings) = 0 then
    begin
      Model.Message := 'no events';
      Exit;
    end;

  Cfg := DefaultRecommendConfig;
  Cfg.Mode := rmContent;
  Cfg.TopN := 8;
  Cfg.ContentWeight := 1.0;
  Cfg.PopularityWeight := 0.20;
  Cfg.CollaborativeWeight := 0.0;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddNewsFeatures(E);
    E.Fit;
    Model.ContentMetrics := E.EvaluateHoldout(0.25, 8);
    Model.UserCount := Model.ContentMetrics.Users;
    Model.ItemCount := Model.ContentMetrics.Items;
    Model.RatingCount := Model.ContentMetrics.Ratings;
  finally
    DisposeObject(E);
  end;

  Cfg.Mode := rmPopular;
  Cfg.PopularityWeight := 1.0;
  Cfg.ContentWeight := 0.0;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddNewsFeatures(E);
    E.Fit;
    Model.PopularMetrics := E.EvaluateHoldout(0.25, 8);
  finally
    DisposeObject(E);
  end;

  Cfg := DefaultRecommendConfig;
  Cfg.Mode := rmContent;
  Cfg.TopN := 8;
  Cfg.ContentWeight := 1.0;
  Cfg.PopularityWeight := 0.20;
  Cfg.CollaborativeWeight := 0.0;
  E := TRecommendEngine.Create(Cfg);
  try
    E.SetImplicit(True);
    E.AddRatings(Ratings);
    AddNewsFeatures(E);
    SetLength(Feat, NEWS_TOPICS);
    for T := 0 to NEWS_TOPICS - 1 do
        Feat[T] := 0;
    Feat[NEWS_NEW_TOPIC] := 1.0;
    E.SetItemFeatures(NEWS_NEW_ITEM, Feat);
    E.Fit;
    { Reader 1 has history; reader 0 is cold by construction. }
    HasHistory := False;
    for I := 0 to Length(Ratings) - 1 do
      if Ratings[I].UserID = 1 then
        begin
          HasHistory := True;
          Break;
        end;
    if HasHistory then
        Model.TopRecs := E.Recommend(1, 8)
    else
        Model.TopRecs := E.RecommendCold(8);
    if Length(Model.TopRecs) > 0 then
        Model.TopExplain := E.Explain(1, Model.TopRecs[0].ItemID)
    else
        Model.TopExplain := 'no recommendation';
    Model.ColdRecs := E.RecommendCold(8);
    for T := 0 to NEWS_TOPICS - 1 do
        Model.TopicShare[T] := 0;
    for I := 0 to Length(Model.TopRecs) - 1 do
      begin
        T := TopicOf(Model.TopRecs[I].ItemID);
        Model.TopicShare[T] := Model.TopicShare[T] + 1.0;
      end;
    for T := 0 to NEWS_TOPICS - 1 do
        Model.TopicShare[T] := Model.TopicShare[T] / Max(1, Length(Model.TopRecs));
    AllRecs := E.Recommend(1, NEWS_ITEMS);
    Model.NewItemRank := 0;
    for Rank := 0 to Length(AllRecs) - 1 do
      if AllRecs[Rank].ItemID = NEWS_NEW_ITEM then
        begin
          Model.NewItemRank := Rank + 1;
          Break;
        end;
    ColdCount := 0;
    for I := 0 to NEWS_USERS - 1 do
      if (I mod 10) = 0 then
          Inc(ColdCount);
    Model.ColdUsers := ColdCount;
  finally
    DisposeObject(E);
  end;

  Model.OK := True;
  Model.Message := 'ok';
  Result := True;
end;

function BuildNewsInputText: string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('NEWS / CONTENT RECOMMENDATION INPUT');
    Lines.Add('----------------------------------');
    Lines.Add(Format('readers=%d articles=%d topics=%d', [NEWS_USERS, NEWS_ITEMS, NEWS_TOPICS]));
    Lines.Add(Format('cold readers=%d (one in ten)', [NEWS_USERS div 10]));
    Lines.Add('');
    for I := 0 to NEWS_TOPICS - 1 do
        Lines.Add(Format('  %-8s articles %2d..%2d', [TOPIC_NAMES[I], I * NEWS_PER_TOPIC + 1,
          (I + 1) * NEWS_PER_TOPIC]));
    Lines.Add('');
    Lines.Add('Every article is new. The only item signal is its topic vector.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildNewsReport(const Model: TNewsModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('RECOMMENDATION ENGINE / NEWS CONTENT');
    Lines.Add('------------------------------------');
    Lines.Add(Format('readers=%d articles=%d events=%d cold_readers=%d',
      [Model.UserCount, Model.ItemCount, Model.RatingCount, Model.ColdUsers]));
    Lines.Add('');
    Lines.Add('OFFLINE HOLDOUT (25%, K=8)');
    Lines.Add(Format('%-10s %7s %7s %7s %7s', ['mode', 'hit', 'ndcg', 'mrr', 'cover']));
    Lines.Add(Format('%-10s %7.4f %7.4f %7.4f %7.4f', [ModeName(rmContent),
      Model.ContentMetrics.HitRate, Model.ContentMetrics.NDCG, Model.ContentMetrics.MRR,
      Model.ContentMetrics.Coverage]));
    Lines.Add(Format('%-10s %7.4f %7.4f %7.4f %7.4f', [ModeName(rmPopular),
      Model.PopularMetrics.HitRate, Model.PopularMetrics.NDCG, Model.PopularMetrics.MRR,
      Model.PopularMetrics.Coverage]));
    Lines.Add('');
    Lines.Add('TOP PICKS FOR READER 1 (has topic history)');
    for I := 0 to Length(Model.TopRecs) - 1 do
        Lines.Add(Format('%2d. %-14s %.4f %s', [I + 1, ArticleLabel(Model.TopRecs[I].ItemID),
          Model.TopRecs[I].Score, RecommendReasonText(Model.TopRecs[I].Reason)]));
    Lines.Add('');
    Lines.Add('WHY');
    Lines.Add(Model.TopExplain);
    Lines.Add('');
    Lines.Add('COLD READER (no history)');
    for I := 0 to Length(Model.ColdRecs) - 1 do
        Lines.Add(Format('%2d. %-14s %.4f %s', [I + 1, ArticleLabel(Model.ColdRecs[I].ItemID),
          Model.ColdRecs[I].Score, RecommendReasonText(Model.ColdRecs[I].Reason)]));
    Lines.Add(Format('new article rank=%d', [Model.NewItemRank]));
    Lines.Add('Without content features a cold reader sees only popularity; with them');
    Lines.Add('the topic vector still gives the slate a coherent intent.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildNewsChart(const Model: TNewsModel;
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
  I, Row, T: Integer;
  Len, MaxShare: Double;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'News recommendation - the cold reader and the brand-new article',
    'No history, no co-visitation. The topic vector is the whole signal.',
    'Topic vectors -> content cosine -> popularity prior -> cold-start slate.',
    DemoAccentGreen);

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 28,
    DemoPanel);
  Result.DrawText('Content ranking vs popularity-only baseline',
    LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  for I := 0 to 1 do
    begin
      Row := TOP_Y + 30 + I * 74;
      if I = 0 then
        begin
          Result.DrawText(ModeName(rmContent), LEFT_X, Row, 9, DemoText);
          Len := Model.ContentMetrics.HitRate;
        end
      else
        begin
          Result.DrawText(ModeName(rmPopular), LEFT_X, Row, 9, DemoText);
          Len := Model.PopularMetrics.HitRate;
        end;
      if Len < 0 then Len := 0;
      if Len > 1 then Len := 1;
      Result.FillRect(Round(BAR_X), Row, Round(BAR_X + Len * BAR_W), Row + 11,
        DemoAccentGreen);
      Result.DrawText(Num2(Len), Round(BAR_X + Len * BAR_W) + 6, Row - 2, 9, DemoMuted);
      if I = 0 then
        begin
          Len := Model.ContentMetrics.NDCG;
          Result.DrawText('NDCG ' + Num2(Len), BAR_X, Row + 18, 9, DemoAccentAmber);
          Result.DrawText('coverage ' + FmtPct(Model.ContentMetrics.Coverage, 0),
            BAR_X + 130, Row + 18, 9, DemoMuted);
        end
      else
        begin
          Len := Model.PopularMetrics.NDCG;
          Result.DrawText('NDCG ' + Num2(Len), BAR_X, Row + 18, 9, DemoAccentAmber);
          Result.DrawText('coverage ' + FmtPct(Model.PopularMetrics.Coverage, 0),
            BAR_X + 130, Row + 18, 9, DemoMuted);
        end;
    end;
  Result.DrawText('HitRate@8: content uses topic affinity; popular ignores the reader.',
    LEFT_X, TOP_Y + TOP_H - 8, 8, DemoMuted);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 28,
    DemoPanel);
  Result.DrawText('Topic mix of the top-8 for reader 1', LEFT_X - 26, BOT_Y - 19,
    11, DemoText);
  MaxShare := 0.01;
  for T := 0 to NEWS_TOPICS - 1 do
    if Model.TopicShare[T] > MaxShare then
        MaxShare := Model.TopicShare[T];
  for T := 0 to NEWS_TOPICS - 1 do
    begin
      Row := BOT_Y + 8 + T * 16;
      Result.DrawText(TOPIC_NAMES[T], LEFT_X, Row - 1, 8, DemoText);
      Len := Model.TopicShare[T] / MaxShare;
      Result.FillRect(LEFT_X + 76, Row, Round(LEFT_X + 76 + Len * 320), Row + 9,
        DemoAccentGreen);
      Result.DrawText(FmtPct(Model.TopicShare[T], 0), Round(LEFT_X + 76 + Len * 320) + 6,
        Row - 1, 8, DemoMuted);
    end;
  Result.DrawText('length = share of final slate', LEFT_X, BOT_Y + BOT_H - 4, 8, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'A cold reader is not a smaller version of a warm reader. With no history, ' +
    'the system must choose an intent instead of pretending to know one.',
    'News home, push digest, onboarding interest picker, new-market launch.',
    'Topic vector -> content cosine -> popularity prior -> diversified cold slate.',
    'Popularity is a safe default and a discovery killer. Topic-only content ' +
    'can over-focus. Always expose the fallback and measure coverage.',
    DemoAccentGreen);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['READERS', 'ARTICLES', 'EVENTS', 'CONTENT HIT@8'],
    [FmtInt(Model.UserCount), FmtInt(Model.ItemCount), FmtInt(Model.RatingCount),
     FmtPct(Model.ContentMetrics.HitRate, 1)],
    [Format('%d cold', [Model.ColdUsers]), 'all new', 'implicit clicks', 'vs popularity'],
    DemoAccentGreen);

  DrawDemoFooter(Result,
    'Synthetic topic-block clicks. A topic label is not an editorial judgment.');
end;

function ExportNewsCSV(const Model: TNewsModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('reader,rank,article,topic,score,reason');
    for I := 0 to Length(Model.TopRecs) - 1 do
        Lines.Add(Format('1,%d,%s,%s,%.6f,%s', [I + 1,
          ArticleLabel(Model.TopRecs[I].ItemID), TOPIC_NAMES[TopicOf(Model.TopRecs[I].ItemID)],
          Model.TopRecs[I].Score, RecommendReasonText(Model.TopRecs[I].Reason)]));
    Lines.Add('');
    Lines.Add('cold_reader,rank,article,topic,score,reason');
    for I := 0 to Length(Model.ColdRecs) - 1 do
        Lines.Add(Format('0,%d,%s,%s,%.6f,%s', [I + 1,
          ArticleLabel(Model.ColdRecs[I].ItemID), TOPIC_NAMES[TopicOf(Model.ColdRecs[I].ItemID)],
          Model.ColdRecs[I].Score, RecommendReasonText(Model.ColdRecs[I].Reason)]));
    Lines.Add('');
    Lines.Add('content_hit,content_ndcg,popular_hit,popular_ndcg');
    Lines.Add(Format('%.6f,%.6f,%.6f,%.6f', [Model.ContentMetrics.HitRate,
      Model.ContentMetrics.NDCG, Model.PopularMetrics.HitRate, Model.PopularMetrics.NDCG]));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Ratings: TRecommendRatingArray;
  Model: TNewsModel;
begin
  Result := nil;
  Model := Default(TNewsModel);
  if not GenerateNewsEvents(Ratings, 20261126) then
      Exit;
  if not BuildNewsModel(Ratings, Model) then
      Exit;
  Result := BuildNewsChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Ratings: TRecommendRatingArray;
  Model: TNewsModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Model := Default(TNewsModel);
  Lines := TStringList.Create;
  try
    Pass := GenerateNewsEvents(Ratings, 20261126) and Pass;
    Pass := BuildNewsModel(Ratings, Model) and Pass;
    Lines.Add('RECOMMENDATION / NEWS SELFTEST');
    Lines.Add('------------------------------');
    Lines.Add(Format('readers=%d articles=%d events=%d cold=%d', [Model.UserCount,
      Model.ItemCount, Model.RatingCount, Model.ColdUsers]));
    Lines.Add(Format('content_hit=%.4f ndcg=%.4f cover=%.4f', [Model.ContentMetrics.HitRate,
      Model.ContentMetrics.NDCG, Model.ContentMetrics.Coverage]));
    Lines.Add(Format('popular_hit=%.4f ndcg=%.4f cover=%.4f', [Model.PopularMetrics.HitRate,
      Model.PopularMetrics.NDCG, Model.PopularMetrics.Coverage]));
    Lines.Add(Format('top_recs=%d cold_recs=%d new_rank=%d', [Length(Model.TopRecs),
      Length(Model.ColdRecs), Model.NewItemRank]));
    if not Model.OK then Pass := False;
    if Model.ContentMetrics.HitRate < 0.55 then Pass := False;
    if Model.ContentMetrics.NDCG < 0.30 then Pass := False;
    if Model.ContentMetrics.HitRate < Model.PopularMetrics.HitRate then Pass := False;
    if Length(Model.ColdRecs) < 6 then Pass := False;
    if Model.NewItemRank = 0 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

