{ ****************************************************************************** }
{ * Z.Learn.Recommend                                                          * }
{ * Collaborative filtering / content / SVD recommender for the Learn engine.  * }
{ ****************************************************************************** }

{
  Paper References:
  1. Sarwar, B., Karypis, G., Konstan, J., & Riedl, J. (2001). Item-based
     collaborative filtering recommendation algorithms. WWW 2001.
  2. Koren, Y., Bell, R., & Volinsky, C. (2009). Matrix factorization techniques
     for recommender systems. IEEE Computer, 42(8), 30-37.
  3. Rendle, S., Freudenthaler, C., Gantner, Z., & Schmidt-Thieme, L. (2009).
     BPR: Bayesian personalized ranking from implicit feedback. UAI 2009.
  4. Cremonesi, P., Koren, Y., & Turrin, R. (2010). Performance of recommender
     algorithms on top-n recommendation tasks. RecSys 2010.
  5. Herlocker, J. L., Konstan, J. A., Terveen, L. G., & Riedl, J. T. (2004).
     Evaluating collaborative filtering recommender systems. ACM TOIS, 22(1).

  Core Knowledge Points:
  - Item-item collaborative filtering with adjusted cosine and shrinkage
  - User-user collaborative filtering on the same sparse interaction matrix
  - Regularized matrix factorization (Funk SVD / biased SVD) trained by SGD
  - Content-based cosine similarity for cold-start items
  - Popularity prior and hybrid ranking for cold-start users
  - Deterministic holdout evaluation: HitRate@K, NDCG@K, MRR, coverage

  Main Functions:
  1. TRecommendEngine: sparse rating ingestion, Fit, Recommend, SimilarItems
  2. Four ranking modes: item-CF, user-CF, SVD, hybrid (plus popularity/content)
  3. Explain(): why an item was recommended, with supporting history
  4. EvaluateHoldout(): deterministic offline ranking evaluation
  5. Recommend_RunAllRobustTests(): synthetic large-sample regression suite
}

unit Z.Learn.Recommend;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.Learn.Type_LIB, Z.Status;

type
  TRecommendRating = record
    UserID: TLInt;
    ItemID: TLInt;
    Value: TLFloat;
  end;

  TRecommendRatingArray = array of TRecommendRating;

  TRecommendMode = (
    rmItemCF,   // item-item cosine, the standard baseline
    rmUserCF,   // user-user cosine
    rmSVD,      // biased matrix factorization
    rmHybrid,   // CF + content + popularity + SVD residual
    rmContent,  // content cosine + popularity, used for cold start
    rmPopular   // non-personalized fallback
  );

  TRecommendReason = (
    rrCollaborative,
    rrContent,
    rrPopular,
    rrSvd,
    rrFallback
  );

  TRecommendConfig = record
    Mode: TRecommendMode;
    TopN: TLInt;
    MinCommon: TLInt;
    Shrinkage: TLFloat;
    CollaborativeWeight: TLFloat;
    ContentWeight: TLFloat;
    PopularityWeight: TLFloat;
    SvdWeight: TLFloat;
    SvdFactors: TLInt;
    SvdEpochs: TLInt;
    SvdLearningRate: TLFloat;
    SvdRegularization: TLFloat;
    Seed: TLInt;
  end;

  TRecommendHit = record
    ItemID: TLInt;
    Score: TLFloat;
    Reason: TRecommendReason;
    Evidence: TLInt;
  end;

  TRecommendList = array of TRecommendHit;

  TRecommendMetrics = record
    Users: TLInt;
    Items: TLInt;
    Ratings: TLInt;
    TrainRatings: TLInt;
    TestRatings: TLInt;
    HitRate: TLFloat;
    NDCG: TLFloat;
    MRR: TLFloat;
    Precision: TLFloat;
    Coverage: TLFloat;
    CatalogCoverage: TLFloat;
  end;

  TRecommendTestResult = record
    TestModule: string;
    SampleCount: TLInt;
    TestCaseCount: TLInt;
    HitRate: TLFloat;
    NDCG: TLFloat;
    Coverage: TLFloat;
    IsPassed: Boolean;
    Message: string;
  end;

  TRecommendIdMap = class
  private
    FKeys: TLIVec;
    FValues: TLIVec;
    FUsed: array of Byte;
    FCount: TLInt;
    FCapacity: TLInt;
    procedure Rehash(const NewCapacity: TLInt);
    function HashKey(const AKey: TLInt): TLInt;
  public
    constructor Create(const ACapacity: TLInt);
    function Find(const AKey: TLInt; out AValue: TLInt): Boolean;
    function Add(const AKey: TLInt): TLInt;
    property Count: TLInt read FCount;
  end;

  TRecommendRandom = record
  private
    FState: UInt64;
  public
    procedure Init(const ASeed: TLInt);
    function NextUInt: Cardinal;
    function NextDouble: TLFloat;
    function NextInt(const AMax: TLInt): TLInt;
  end;

  TRecommendEngine = class
  private
    type
      TRatingRec = record
        U: TLInt;
        I: TLInt;
        V: TLFloat;
      end;
      TUserProfile = record
        Items: TLIVec;
        Values: TLVec;
        Mean: TLFloat;
        Norm: TLFloat;
        Count: TLInt;
      end;
      TItemProfile = record
        Users: TLIVec;
        Values: TLVec;
        Mean: TLFloat;
        Sum: TLFloat;
        Count: TLInt;
        Pop: TLFloat;
        Norm: TLFloat;
        Feature: TLVec;
        FeatureNorm: TLFloat;
      end;
    var
      FConfig: TRecommendConfig;
      FImplicit: Boolean;
      FUserMap: TRecommendIdMap;
      FItemMap: TRecommendIdMap;
      FUserKeys: TLIVec;
      FItemKeys: TLIVec;
      FUsers: array of TUserProfile;
      FItems: array of TItemProfile;
      FRatings: array of TRatingRec;
      FGlobalMean: TLFloat;
      FItemSim: TLMatrix;
      FSimReady: Boolean;
      FContentDim: TLInt;
      FUserFeature: TLMatrix;
      FUserFeatureNorm: TLVec;
      FSvdUser: TLMatrix;
      FSvdItem: TLMatrix;
      FSvdUserBias: TLVec;
      FSvdItemBias: TLVec;
      FSvdTrained: Boolean;
      FRandom: TRecommendRandom;
      FFitted: Boolean;
      FMaxSimItems: TLInt;

    procedure BuildBaselines;
    procedure BuildItemSimilarity;
    procedure BuildUserFeatures;
    procedure TrainSVD;
    procedure TrainSVDImplicit;
    function Baseline(const AUserIdx, AItemIdx: TLInt): TLFloat;
    function CFResidual(const AUserIdx, AItemIdx: TLInt;
      out AEvidence: TLInt): TLFloat;
    function UserCFResidual(const AUserIdx, AItemIdx: TLInt): TLFloat;
    function ContentAffinity(const AUserIdx, AItemIdx: TLInt): TLFloat;
    function ItemContentSimilarity(const AItemIdx, AOtherIdx: TLInt): TLFloat;
    function PopScore(const AItemIdx: TLInt): TLFloat;
    function PredictSVD(const AUserIdx, AItemIdx: TLInt): TLFloat;
    function ScoreItem(const AUserIdx, AItemIdx: TLInt;
      out AReason: TRecommendReason; out AEvidence: TLInt): TLFloat;
    function GetUserCount: TLInt;
    function GetItemCount: TLInt;
    function GetRatingCount: TLInt;
  public
    constructor Create; overload;
    constructor Create(const AConfig: TRecommendConfig); overload;
    destructor Destroy; override;

    procedure Clear;
    procedure SetImplicit(const AValue: Boolean);
    function AddRating(const AUserID, AItemID: TLInt; const AValue: TLFloat): Boolean;
    procedure AddRatings(const ARatings: TRecommendRatingArray);
    function SetItemFeatures(const AItemID: TLInt; const AFeatures: TLVec): Boolean;
    procedure Fit;

    function Recommend(const AUserID: TLInt; const AN: TLInt = 0): TRecommendList;
    function RecommendCold(const AN: TLInt = 0): TRecommendList;
    function SimilarItems(const AItemID: TLInt; const AN: TLInt = 0): TRecommendList;
    function PredictRating(const AUserID, AItemID: TLInt): TLFloat;
    function Explain(const AUserID, AItemID: TLInt): string;
    function EvaluateHoldout(const ATestRatio: TLFloat; const AK: TLInt = 0): TRecommendMetrics;
    procedure SaveRecommendations(const AFileName: string; const AList: TRecommendList);

    property Config: TRecommendConfig read FConfig write FConfig;
    property Implicit: Boolean read FImplicit;
    property UserCount: TLInt read GetUserCount;
    property ItemCount: TLInt read GetItemCount;
    property RatingCount: TLInt read GetRatingCount;
    property Fitted: Boolean read FFitted;
  end;

function DefaultRecommendConfig: TRecommendConfig;
function RecommendReasonText(const AReason: TRecommendReason): string;
function RecommendModeText(const AMode: TRecommendMode): string;

procedure GenerateClusterRatings(out ARatings: TRecommendRatingArray;
  const AUserCount, AItemCount, AClusters, ASeed: TLInt);

function Test_ItemCF_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
function Test_SVD_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
function Test_ColdStart_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
function Test_Evaluation_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
procedure Recommend_RunAllRobustTests;

implementation

uses
  SysUtils, Math, Classes;

const
  RECOMMEND_MAX_SIM_ITEMS = 2500;
  RECOMMEND_DEFAULT_SEED = 20261124;
  RECOMMEND_ITEM_MEAN_LAMBDA = 5.0;

{ ------------------------------------------------------------------------------ }
{ Utilities                                                                      }
{ ------------------------------------------------------------------------------ }

function DefaultRecommendConfig: TRecommendConfig;
begin
  Result.Mode := rmHybrid;
  Result.TopN := 10;
  Result.MinCommon := 1;
  Result.Shrinkage := 8.0;
  Result.CollaborativeWeight := 1.0;
  Result.ContentWeight := 0.25;
  Result.PopularityWeight := 0.15;
  Result.SvdWeight := 0.20;
  Result.SvdFactors := 20;
  Result.SvdEpochs := 40;
  Result.SvdLearningRate := 0.010;
  Result.SvdRegularization := 0.050;
  Result.Seed := RECOMMEND_DEFAULT_SEED;
end;

function RecommendReasonText(const AReason: TRecommendReason): string;
begin
  case AReason of
    rrCollaborative: Result := 'cf';
    rrContent: Result := 'content';
    rrPopular: Result := 'popular';
    rrSvd: Result := 'svd';
    rrFallback: Result := 'fallback';
  else
    Result := 'unknown';
  end;
end;

function RecommendModeText(const AMode: TRecommendMode): string;
begin
  case AMode of
    rmItemCF: Result := 'itemCF';
    rmUserCF: Result := 'userCF';
    rmSVD: Result := 'SVD';
    rmHybrid: Result := 'hybrid';
    rmContent: Result := 'content';
    rmPopular: Result := 'popular';
  else
    Result := 'unknown';
  end;
end;

function NumText(const V: TLFloat; const Digits: TLInt = 4): string;
var
  D: TLInt;
  S: string;
begin
  D := Digits;
  if (D < 0) or (D > 12) then
      D := 4;
  S := FormatFloat('0.' + StringOfChar('#', D), V);
  Result := StringReplace(S, ',', '.', [rfReplaceAll]);
end;

function IndexOfInt(const A: TLIVec; const V: TLInt): TLInt;
var
  I: TLInt;
begin
  Result := -1;
  for I := 0 to Length(A) - 1 do
    if A[I] = V then
      begin
        Result := I;
        Exit;
      end;
end;

function Mix32(const A: Cardinal): Cardinal;
begin
  Result := A;
  Result := Result xor (Result shr 16);
  Result := Result * Cardinal($7feb352d);
  Result := Result xor (Result shr 15);
  Result := Result * Cardinal($846ca68b);
  Result := Result xor (Result shr 16);
end;

function SplitHash(const AUserID, AItemID, ASeed: TLInt): Cardinal;
var
  H: Cardinal;
begin
  H := Cardinal(AUserID) xor (Cardinal(AItemID) * Cardinal(2654435761));
  H := H xor Cardinal(ASeed);
  Result := Mix32(H);
end;

function ClampRating(const V: TLFloat): TLFloat;
begin
  if V < 1.0 then
      Result := 1.0
  else if V > 5.0 then
      Result := 5.0
  else
      Result := V;
end;

{ ------------------------------------------------------------------------------ }
{ TRecommendIdMap                                                                }
{ ------------------------------------------------------------------------------ }

constructor TRecommendIdMap.Create(const ACapacity: TLInt);
var
  C: TLInt;
begin
  inherited Create;
  C := ACapacity;
  if C < 8 then
      C := 8;
  FCapacity := C;
  SetLength(FKeys, C);
  SetLength(FValues, C);
  SetLength(FUsed, C);
  FCount := 0;
end;

function TRecommendIdMap.HashKey(const AKey: TLInt): TLInt;
begin
  Result := TLInt((Int64(Cardinal(AKey)) * Int64(2654435761)) mod Int64(FCapacity));
end;

procedure TRecommendIdMap.Rehash(const NewCapacity: TLInt);
var
  I, P, C: TLInt;
  OldKeys, OldValues: TLIVec;
  OldUsed: array of Byte;
begin
  C := NewCapacity;
  if C < 8 then
      C := 8;
  OldKeys := Copy(FKeys);
  OldValues := Copy(FValues);
  SetLength(OldUsed, Length(FUsed));
  for I := 0 to Length(FUsed) - 1 do
      OldUsed[I] := FUsed[I];
  SetLength(FKeys, C);
  SetLength(FValues, C);
  SetLength(FUsed, C);
  if C > 0 then
      FillChar(FUsed[0], C, 0);
  FCapacity := C;
  FCount := 0;
  for I := 0 to Length(OldKeys) - 1 do
    if OldUsed[I] <> 0 then
      begin
        P := HashKey(OldKeys[I]);
        while FUsed[P] <> 0 do
            P := (P + 1) mod FCapacity;
        FKeys[P] := OldKeys[I];
        FValues[P] := OldValues[I];
        FUsed[P] := 1;
        Inc(FCount);
      end;
end;

function TRecommendIdMap.Find(const AKey: TLInt; out AValue: TLInt): Boolean;
var
  P, Start: TLInt;
begin
  Result := False;
  AValue := -1;
  if FCapacity <= 0 then
      Exit;
  P := HashKey(AKey);
  Start := P;
  while FUsed[P] <> 0 do
    begin
      if FKeys[P] = AKey then
        begin
          AValue := FValues[P];
          Result := True;
          Exit;
        end;
      P := (P + 1) mod FCapacity;
      if P = Start then
          Exit;
    end;
end;

function TRecommendIdMap.Add(const AKey: TLInt): TLInt;
var
  P: TLInt;
begin
  if Find(AKey, Result) then
      Exit;
  if (FCount + 1) * 10 >= FCapacity * 7 then
      Rehash(FCapacity * 2);
  P := HashKey(AKey);
  while FUsed[P] <> 0 do
      P := (P + 1) mod FCapacity;
  FKeys[P] := AKey;
  FValues[P] := FCount;
  FUsed[P] := 1;
  Result := FCount;
  Inc(FCount);
end;

{ ------------------------------------------------------------------------------ }
{ TRecommendRandom                                                               }
{ ------------------------------------------------------------------------------ }

procedure TRecommendRandom.Init(const ASeed: TLInt);
begin
  FState := UInt64(Cardinal(ASeed)) + UInt64($9E3779B97F4A7C15);
  if FState = 0 then
      FState := UInt64($9E3779B97F4A7C15);
end;

function TRecommendRandom.NextUInt: Cardinal;
var
  X: UInt64;
begin
  X := FState;
  X := X xor (X shr 12);
  X := X xor (X shl 25);
  X := X xor (X shr 27);
  FState := X;
  Result := Cardinal((X * UInt64(2685821657736338717)) shr 32);
end;

function TRecommendRandom.NextDouble: TLFloat;
begin
  Result := NextUInt / 4294967296.0;
end;

function TRecommendRandom.NextInt(const AMax: TLInt): TLInt;
begin
  if AMax <= 0 then
      Result := 0
  else
      Result := TLInt(NextUInt mod Cardinal(AMax));
end;

{ ------------------------------------------------------------------------------ }
{ TRecommendEngine lifecycle                                                     }
{ ------------------------------------------------------------------------------ }

constructor TRecommendEngine.Create;
begin
  inherited Create;
  FConfig := DefaultRecommendConfig;
  FUserMap := TRecommendIdMap.Create(64);
  FItemMap := TRecommendIdMap.Create(64);
  FRandom.Init(FConfig.Seed);
  FMaxSimItems := RECOMMEND_MAX_SIM_ITEMS;
  FFitted := False;
end;

constructor TRecommendEngine.Create(const AConfig: TRecommendConfig);
begin
  Create;
  FConfig := AConfig;
  FRandom.Init(FConfig.Seed);
end;

destructor TRecommendEngine.Destroy;
begin
  Clear;
  DisposeObject(FUserMap);
  DisposeObject(FItemMap);
  inherited Destroy;
end;

procedure TRecommendEngine.Clear;
begin
  FUsers := nil;
  FItems := nil;
  FRatings := nil;
  FItemKeys := nil;
  FUserKeys := nil;
  FItemSim := nil;
  FUserFeature := nil;
  FUserFeatureNorm := nil;
  FSvdUser := nil;
  FSvdItem := nil;
  FSvdUserBias := nil;
  FSvdItemBias := nil;
  FSimReady := False;
  FSvdTrained := False;
  FFitted := False;
  FGlobalMean := 0;
  FContentDim := 0;
  FreeAndNil(FUserMap);
  FreeAndNil(FItemMap);
  FUserMap := TRecommendIdMap.Create(64);
  FItemMap := TRecommendIdMap.Create(64);
end;

procedure TRecommendEngine.SetImplicit(const AValue: Boolean);
begin
  if FImplicit <> AValue then
    begin
      FImplicit := AValue;
      FFitted := False;
      FSimReady := False;
      FSvdTrained := False;
    end;
end;

function TRecommendEngine.GetUserCount: TLInt;
begin
  if FUserMap <> nil then
      Result := FUserMap.Count
  else
      Result := 0;
end;

function TRecommendEngine.GetItemCount: TLInt;
begin
  if FItemMap <> nil then
      Result := FItemMap.Count
  else
      Result := 0;
end;

function TRecommendEngine.GetRatingCount: TLInt;
begin
  Result := Length(FRatings);
end;

function TRecommendEngine.AddRating(const AUserID, AItemID: TLInt;
  const AValue: TLFloat): Boolean;
var
  U, I, K, P, OldCount: TLInt;
  Found: Boolean;
  OldValue: TLFloat;
begin
  Result := False;
  if IsNaN(AValue) or IsInfinite(AValue) or (AValue <= 0) then
      Exit;
  U := FUserMap.Add(AUserID);
  I := FItemMap.Add(AItemID);

  if U >= Length(FUsers) then
    begin
      OldCount := Length(FUsers);
      SetLength(FUsers, U + 1);
      for K := OldCount to U - 1 do
        begin
          FUsers[K].Items := nil;
          FUsers[K].Values := nil;
          FUsers[K].Mean := 0;
          FUsers[K].Norm := 0;
          FUsers[K].Count := 0;
        end;
    end;
  if I >= Length(FItems) then
    begin
      OldCount := Length(FItems);
      SetLength(FItems, I + 1);
      for K := OldCount to I - 1 do
        begin
          FItems[K].Users := nil;
          FItems[K].Values := nil;
          FItems[K].Mean := 0;
          FItems[K].Sum := 0;
          FItems[K].Count := 0;
          FItems[K].Pop := 0;
          FItems[K].Norm := 0;
          FItems[K].Feature := nil;
          FItems[K].FeatureNorm := 0;
        end;
    end;
  if U >= Length(FUserKeys) then
    begin
      OldCount := Length(FUserKeys);
      SetLength(FUserKeys, U + 1);
      FUserKeys[U] := AUserID;
    end;
  if I >= Length(FItemKeys) then
    begin
      OldCount := Length(FItemKeys);
      SetLength(FItemKeys, I + 1);
      FItemKeys[I] := AItemID;
    end;

  { Keep one rating per (user, item).  A repeated event updates the value
    instead of inflating the co-occurrence matrix. }
  P := IndexOfInt(FUsers[U].Items, I);
  if P >= 0 then
    begin
      OldValue := FUsers[U].Values[P];
      FUsers[U].Values[P] := AValue;
      FItems[I].Sum := FItems[I].Sum - OldValue + AValue;
      K := IndexOfInt(FItems[I].Users, U);
      if K >= 0 then
          FItems[I].Values[K] := AValue;
      for K := 0 to Length(FRatings) - 1 do
        if (FRatings[K].U = U) and (FRatings[K].I = I) then
          begin
            FRatings[K].V := AValue;
            Break;
          end;
      FFitted := False;
      FSimReady := False;
      FSvdTrained := False;
      Result := True;
      Exit;
    end;

  Found := False;
  SetLength(FUsers[U].Items, Length(FUsers[U].Items) + 1);
  SetLength(FUsers[U].Values, Length(FUsers[U].Values) + 1);
  FUsers[U].Items[High(FUsers[U].Items)] := I;
  FUsers[U].Values[High(FUsers[U].Values)] := AValue;

  SetLength(FItems[I].Users, Length(FItems[I].Users) + 1);
  SetLength(FItems[I].Values, Length(FItems[I].Values) + 1);
  FItems[I].Users[High(FItems[I].Users)] := U;
  FItems[I].Values[High(FItems[I].Values)] := AValue;
  FItems[I].Sum := FItems[I].Sum + AValue;
  Inc(FItems[I].Count);
  Inc(FUsers[U].Count);

  SetLength(FRatings, Length(FRatings) + 1);
  FRatings[High(FRatings)].U := U;
  FRatings[High(FRatings)].I := I;
  FRatings[High(FRatings)].V := AValue;

  FFitted := False;
  FSimReady := False;
  FSvdTrained := False;
  Result := True;
end;

procedure TRecommendEngine.AddRatings(const ARatings: TRecommendRatingArray);
var
  I: TLInt;
begin
  for I := 0 to Length(ARatings) - 1 do
      AddRating(ARatings[I].UserID, ARatings[I].ItemID, ARatings[I].Value);
end;

function TRecommendEngine.SetItemFeatures(const AItemID: TLInt;
  const AFeatures: TLVec): Boolean;
var
  I, D: TLInt;
  N: TLFloat;
begin
  Result := False;
  if Length(AFeatures) = 0 then
      Exit;
  I := FItemMap.Add(AItemID);
  if I >= Length(FItems) then
    begin
      SetLength(FItems, I + 1);
      FItems[I].Users := nil;
      FItems[I].Values := nil;
      FItems[I].Mean := 0;
      FItems[I].Sum := 0;
      FItems[I].Count := 0;
      FItems[I].Pop := 0;
      FItems[I].Norm := 0;
      FItems[I].Feature := nil;
      FItems[I].FeatureNorm := 0;
    end;
  if I >= Length(FItemKeys) then
    begin
      SetLength(FItemKeys, I + 1);
      FItemKeys[I] := AItemID;
    end;
  FItems[I].Feature := Copy(AFeatures);
  D := Length(FItems[I].Feature);
  if D > FContentDim then
      FContentDim := D;
  N := 0;
  for D := 0 to Length(FItems[I].Feature) - 1 do
      N := N + Sqr(FItems[I].Feature[D]);
  FItems[I].FeatureNorm := Sqrt(N);
  FFitted := False;
  Result := True;
end;

procedure TRecommendEngine.Fit;
var
  I: TLInt;
begin
  if Length(FRatings) = 0 then
      RaiseInfo('Recommend: cannot Fit an empty rating set');
  BuildBaselines;
  BuildItemSimilarity;
  BuildUserFeatures;
  if (FConfig.Mode = rmSVD) or
     ((FConfig.Mode = rmHybrid) and (FConfig.SvdWeight > 0)) then
      TrainSVD
  else
      FSvdTrained := False;
  FFitted := True;
  for I := 0 to 0 do
      ;
end;

procedure TRecommendEngine.BuildBaselines;
var
  U, I, K: TLInt;
  Sum: TLFloat;
begin
  Sum := 0;
  for K := 0 to Length(FRatings) - 1 do
      Sum := Sum + (FRatings[K].V - 0);
  if Length(FRatings) > 0 then
      FGlobalMean := Sum / Length(FRatings)
  else
      FGlobalMean := 0;
  if FImplicit then
      FGlobalMean := 1.0;

  for U := 0 to Length(FUsers) - 1 do
    begin
      Sum := 0;
      for K := 0 to Length(FUsers[U].Values) - 1 do
          Sum := Sum + FUsers[U].Values[K];
      if FUsers[U].Count > 0 then
          FUsers[U].Mean := Sum / FUsers[U].Count
      else
          FUsers[U].Mean := FGlobalMean;
      if FImplicit then
          FUsers[U].Mean := 0;
      Sum := 0;
      if not FImplicit then
        for K := 0 to Length(FUsers[U].Values) - 1 do
            Sum := Sum + Sqr(FUsers[U].Values[K] - FUsers[U].Mean)
      else
          Sum := FUsers[U].Count;
      FUsers[U].Norm := Sqrt(Sum);
    end;

  for I := 0 to Length(FItems) - 1 do
    begin
      if FItems[I].Count > 0 then
        begin
          if FImplicit then
              FItems[I].Mean := 0
          else
              FItems[I].Mean := (FItems[I].Sum + FGlobalMean * RECOMMEND_ITEM_MEAN_LAMBDA) /
                (FItems[I].Count + RECOMMEND_ITEM_MEAN_LAMBDA);
        end
      else
          FItems[I].Mean := FGlobalMean;
      FItems[I].Pop := FItems[I].Count;
      Sum := 0;
      if not FImplicit then
        for K := 0 to Length(FItems[I].Values) - 1 do
          begin
            U := FItems[I].Users[K];
            Sum := Sum + Sqr(FItems[I].Values[K] - FUsers[U].Mean);
          end
      else
          Sum := FItems[I].Count;
      FItems[I].Norm := Sqrt(Sum);
    end;

  for I := 0 to 0 do
      ;
end;

procedure TRecommendEngine.BuildItemSimilarity;
var
  I, J, U, K, P, N: TLInt;
  A, B, Dot: TLFloat;
begin
  N := Length(FItems);
  FSimReady := False;
  if N = 0 then
      Exit;
  if N > FMaxSimItems then
    begin
      { Full item-item matrices are quadratic in memory.  Beyond the documented
        limit the engine keeps content and popularity signals and marks the
        collaborative matrix unavailable instead of exhausting memory. }
      SetLength(FItemSim, 0, 0);
      Exit;
    end;

  SetLength(FItemSim, N, N);
  for I := 0 to N - 1 do
    for K := 0 to Length(FItems[I].Users) - 1 do
      begin
        U := FItems[I].Users[K];
        for P := 0 to Length(FUsers[U].Items) - 1 do
          begin
            J := FUsers[U].Items[P];
            if J <= I then
                Continue;
            if FImplicit then
              begin
                A := 1.0;
                B := 1.0;
              end
            else
              begin
                A := FItems[I].Values[K] - FUsers[U].Mean;
                B := FUsers[U].Values[P] - FUsers[U].Mean;
              end;
            Dot := FItemSim[I, J] + A * B;
            FItemSim[I, J] := Dot;
            FItemSim[J, I] := Dot;
          end;
      end;

  for I := 0 to N - 1 do
    for J := 0 to N - 1 do
      if I <> J then
        begin
          if (FItems[I].Norm > 1E-12) and (FItems[J].Norm > 1E-12) then
              FItemSim[I, J] := FItemSim[I, J] /
                (FItems[I].Norm * FItems[J].Norm + FConfig.Shrinkage)
          else
              FItemSim[I, J] := 0;
        end
      else
          FItemSim[I, J] := 0;
  FSimReady := True;
end;

procedure TRecommendEngine.BuildUserFeatures;
var
  U, K, I, D, Dim: TLInt;
  W, N: TLFloat;
begin
  Dim := FContentDim;
  if Dim <= 0 then
    begin
      SetLength(FUserFeature, 0, 0);
      SetLength(FUserFeatureNorm, 0);
      Exit;
    end;
  SetLength(FUserFeature, Length(FUsers), Dim);
  SetLength(FUserFeatureNorm, Length(FUsers));
  for U := 0 to Length(FUsers) - 1 do
    begin
      for K := 0 to Length(FUsers[U].Items) - 1 do
        begin
          I := FUsers[U].Items[K];
          if Length(FItems[I].Feature) = 0 then
              Continue;
          if FImplicit then
              W := 1.0
          else
              W := FUsers[U].Values[K] - Baseline(U, I);
          for D := 0 to Min(Dim, Length(FItems[I].Feature)) - 1 do
              FUserFeature[U, D] := FUserFeature[U, D] + W * FItems[I].Feature[D];
        end;
      N := 0;
      for D := 0 to Dim - 1 do
          N := N + Sqr(FUserFeature[U, D]);
      FUserFeatureNorm[U] := Sqrt(N);
    end;
end;

procedure TRecommendEngine.TrainSVD;
var
  U, I, F, K, R, Epoch, P, Tmp: TLInt;
  Err, Pred, Pu, Qi: TLFloat;
  Order: TLIVec;
  G: TLFloat;
begin
  SetLength(FSvdUser, Length(FUsers), FConfig.SvdFactors);
  SetLength(FSvdItem, Length(FItems), FConfig.SvdFactors);
  SetLength(FSvdUserBias, Length(FUsers));
  SetLength(FSvdItemBias, Length(FItems));
  for U := 0 to Length(FUsers) - 1 do
    begin
      FSvdUserBias[U] := 0;
      for F := 0 to FConfig.SvdFactors - 1 do
          FSvdUser[U, F] := (FRandom.NextDouble - 0.5) * 0.10;
    end;
  for I := 0 to Length(FItems) - 1 do
    begin
      FSvdItemBias[I] := 0;
      for F := 0 to FConfig.SvdFactors - 1 do
          FSvdItem[I, F] := (FRandom.NextDouble - 0.5) * 0.10;
    end;

  if FImplicit then
    begin
      TrainSVDImplicit;
      Exit;
    end;

  SetLength(Order, Length(FRatings));
  for R := 0 to Length(Order) - 1 do
      Order[R] := R;
  for Epoch := 0 to FConfig.SvdEpochs - 1 do
    begin
      for R := Length(Order) - 1 downto 1 do
        begin
          P := FRandom.NextInt(R + 1);
          Tmp := Order[R];
          Order[R] := Order[P];
          Order[P] := Tmp;
        end;
      for R := 0 to Length(Order) - 1 do
        begin
          K := Order[R];
          U := FRatings[K].U;
          I := FRatings[K].I;
          Pred := FGlobalMean + FSvdUserBias[U] + FSvdItemBias[I];
          for F := 0 to FConfig.SvdFactors - 1 do
              Pred := Pred + FSvdUser[U, F] * FSvdItem[I, F];
          Err := FRatings[K].V - Pred;
          if FImplicit then
              Err := 1.0 - Pred;
          FSvdUserBias[U] := FSvdUserBias[U] +
            FConfig.SvdLearningRate * (Err - FConfig.SvdRegularization * FSvdUserBias[U]);
          FSvdItemBias[I] := FSvdItemBias[I] +
            FConfig.SvdLearningRate * (Err - FConfig.SvdRegularization * FSvdItemBias[I]);
          for F := 0 to FConfig.SvdFactors - 1 do
            begin
              Pu := FSvdUser[U, F];
              Qi := FSvdItem[I, F];
              FSvdUser[U, F] := Pu + FConfig.SvdLearningRate *
                (Err * Qi - FConfig.SvdRegularization * Pu);
              FSvdItem[I, F] := Qi + FConfig.SvdLearningRate *
                (Err * Pu - FConfig.SvdRegularization * Qi);
            end;
        end;
    end;
  FSvdTrained := True;
end;

procedure TRecommendEngine.TrainSVDImplicit;
var
  Epoch, R, K, U, I, Neg, Tries, F: TLInt;
  X, G, Pu, Pi, Pn: TLFloat;
  Order: TLIVec;
  Tmp: TLInt;
begin
  SetLength(Order, Length(FRatings));
  for R := 0 to Length(Order) - 1 do
      Order[R] := R;
  for Epoch := 0 to FConfig.SvdEpochs - 1 do
    begin
      for R := Length(Order) - 1 downto 1 do
        begin
          K := FRandom.NextInt(R + 1);
          Tmp := Order[R];
          Order[R] := Order[K];
          Order[K] := Tmp;
        end;
      for R := 0 to Length(Order) - 1 do
        begin
          K := Order[R];
          U := FRatings[K].U;
          I := FRatings[K].I;
          Neg := FRandom.NextInt(Length(FItems));
          Tries := 0;
          while (Tries < 8) and ((Neg = I) or (IndexOfInt(FUsers[U].Items, Neg) >= 0)) do
            begin
              Neg := FRandom.NextInt(Length(FItems));
              Inc(Tries);
            end;
          if (Neg = I) or (IndexOfInt(FUsers[U].Items, Neg) >= 0) then
              Continue;
          X := 0;
          for F := 0 to FConfig.SvdFactors - 1 do
              X := X + FSvdUser[U, F] * (FSvdItem[I, F] - FSvdItem[Neg, F]);
          { BPR gradient: -ln(sigmoid(x)) has derivative -(1 - sigmoid(x)). }
          G := 1.0 / (1.0 + Exp(X));
          for F := 0 to FConfig.SvdFactors - 1 do
            begin
              Pu := FSvdUser[U, F];
              Pi := FSvdItem[I, F];
              Pn := FSvdItem[Neg, F];
              FSvdUser[U, F] := Pu + FConfig.SvdLearningRate *
                (G * (Pi - Pn) - FConfig.SvdRegularization * Pu);
              FSvdItem[I, F] := Pi + FConfig.SvdLearningRate *
                (G * Pu - FConfig.SvdRegularization * Pi);
              FSvdItem[Neg, F] := Pn + FConfig.SvdLearningRate *
                (-G * Pu - FConfig.SvdRegularization * Pn);
            end;
        end;
    end;
  FSvdTrained := True;
end;

function TRecommendEngine.Baseline(const AUserIdx, AItemIdx: TLInt): TLFloat;
begin
  if FImplicit then
      Result := 0
  else
      Result := FGlobalMean +
        (FUsers[AUserIdx].Mean - FGlobalMean) +
        (FItems[AItemIdx].Mean - FGlobalMean);
end;

function TRecommendEngine.CFResidual(const AUserIdx, AItemIdx: TLInt;
  out AEvidence: TLInt): TLFloat;
var
  K, J: TLInt;
  Sim, Num, Den, R: TLFloat;
begin
  Num := 0;
  Den := 0;
  AEvidence := 0;
  if not FSimReady then
    begin
      Result := 0;
      Exit;
    end;
  for K := 0 to Length(FUsers[AUserIdx].Items) - 1 do
    begin
      J := FUsers[AUserIdx].Items[K];
      if J = AItemIdx then
          Continue;
      Sim := FItemSim[J, AItemIdx];
      if Abs(Sim) < 1E-12 then
          Continue;
      if FImplicit then
          R := 1.0
      else
          R := FUsers[AUserIdx].Values[K] - Baseline(AUserIdx, J);
      Num := Num + Sim * R;
      Den := Den + Abs(Sim);
      Inc(AEvidence);
    end;
  if Den > 1E-12 then
    begin
      if FImplicit then
          Result := Num / Max(1, Length(FUsers[AUserIdx].Items))
      else
          Result := Num / Den;
    end
  else
      Result := 0;
end;

function TRecommendEngine.ContentAffinity(const AUserIdx, AItemIdx: TLInt): TLFloat;
var
  D, N: TLInt;
  Dot: TLFloat;
begin
  Result := 0;
  if (FContentDim <= 0) or (Length(FItems[AItemIdx].Feature) = 0) then
      Exit;
  if (FUserFeatureNorm[AUserIdx] <= 1E-12) or (FItems[AItemIdx].FeatureNorm <= 1E-12) then
      Exit;
  Dot := 0;
  N := Min(FContentDim, Length(FItems[AItemIdx].Feature));
  for D := 0 to N - 1 do
      Dot := Dot + FUserFeature[AUserIdx, D] * FItems[AItemIdx].Feature[D];
  Result := Dot / (FUserFeatureNorm[AUserIdx] * FItems[AItemIdx].FeatureNorm);
end;

function TRecommendEngine.PopScore(const AItemIdx: TLInt): TLFloat;
var
  MaxPop: TLFloat;
begin
  if Length(FItems) = 0 then
    begin
      Result := 0;
      Exit;
    end;
  MaxPop := 0;
  if Length(FItems) > 0 then
      MaxPop := FItems[0].Pop;
  if MaxPop <= 1.0 then
      MaxPop := 1.0;
  Result := Ln(1.0 + FItems[AItemIdx].Pop) / Ln(1.0 + MaxPop);
end;

function TRecommendEngine.PredictSVD(const AUserIdx, AItemIdx: TLInt): TLFloat;
var
  F: TLInt;
begin
  if not FSvdTrained then
      Result := Baseline(AUserIdx, AItemIdx)
  else
    begin
      if FImplicit then
          Result := 0
      else
          Result := FGlobalMean + FSvdUserBias[AUserIdx] + FSvdItemBias[AItemIdx];
      for F := 0 to FConfig.SvdFactors - 1 do
          Result := Result + FSvdUser[AUserIdx, F] * FSvdItem[AItemIdx, F];
    end;
end;

function TRecommendEngine.PredictRating(const AUserID, AItemID: TLInt): TLFloat;
var
  U, I, Ev: TLInt;
begin
  if not FFitted then
      Fit;
  if not FUserMap.Find(AUserID, U) or not FItemMap.Find(AItemID, I) then
    begin
      Result := FGlobalMean;
      Exit;
    end;
  if FConfig.Mode = rmSVD then
      Result := PredictSVD(U, I)
  else if FConfig.Mode = rmUserCF then
      Result := Baseline(U, I) + UserCFResidual(U, I)
  else
      Result := Baseline(U, I) + CFResidual(U, I, Ev);
  if Result < 1.0 then
      Result := 1.0
  else if Result > 5.0 then
      Result := 5.0;
end;

function TRecommendEngine.UserCFResidual(const AUserIdx, AItemIdx: TLInt): TLFloat;
var
  V, K, J, P: TLInt;
  Sim, Num, Den, A, B, Dot: TLFloat;
  UserSim: TLVec;
  Common: TLIVec;
begin
  SetLength(UserSim, Length(FUsers));
  SetLength(Common, Length(FUsers));
  for V := 0 to Length(FUsers) - 1 do
    begin
      UserSim[V] := 0;
      Common[V] := 0;
    end;
  for K := 0 to Length(FUsers[AUserIdx].Items) - 1 do
    begin
      J := FUsers[AUserIdx].Items[K];
      for P := 0 to Length(FItems[J].Users) - 1 do
        begin
          V := FItems[J].Users[P];
          if V = AUserIdx then
              Continue;
          if FImplicit then
            begin
              A := 1.0;
              B := 1.0;
            end
          else
            begin
              A := FUsers[AUserIdx].Values[K] - FUsers[AUserIdx].Mean;
              B := FItems[J].Values[P] - FUsers[V].Mean;
            end;
          UserSim[V] := UserSim[V] + A * B;
          Inc(Common[V]);
        end;
    end;
  Num := 0;
  Den := 0;
  for V := 0 to Length(FUsers) - 1 do
    begin
      if Common[V] < Max(1, FConfig.MinCommon) then
          Continue;
      if (FUsers[AUserIdx].Norm <= 1E-12) or (FUsers[V].Norm <= 1E-12) then
          Continue;
      Sim := UserSim[V] / (FUsers[AUserIdx].Norm * FUsers[V].Norm + FConfig.Shrinkage);
      if Abs(Sim) < 1E-12 then
          Continue;
      P := IndexOfInt(FUsers[V].Items, AItemIdx);
      if P < 0 then
          Continue;
      if FImplicit then
          B := 1.0
      else
          B := FUsers[V].Values[P] - Baseline(V, AItemIdx);
      Num := Num + Sim * B;
      Den := Den + Abs(Sim);
    end;
  if Den > 1E-12 then
    begin
      if FImplicit then
          Result := Num / Max(1, Length(FUsers[AUserIdx].Items))
      else
          Result := Num / Den;
    end
  else
      Result := 0;
end;

function TRecommendEngine.ScoreItem(const AUserIdx, AItemIdx: TLInt;
  out AReason: TRecommendReason; out AEvidence: TLInt): TLFloat;
var
  Base, Cf, Content, Pop, Svd, CfW, CtW, PpW, SvW, Best: TLFloat;
begin
  Base := Baseline(AUserIdx, AItemIdx);
  Cf := 0;
  Content := 0;
  Pop := PopScore(AItemIdx);
  Svd := 0;
  AEvidence := 0;
  if FConfig.Mode in [rmItemCF, rmHybrid, rmContent] then
    begin
      if FConfig.Mode <> rmContent then
          Cf := CFResidual(AUserIdx, AItemIdx, AEvidence);
      Content := ContentAffinity(AUserIdx, AItemIdx);
    end;
  if FConfig.Mode = rmUserCF then
      Cf := UserCFResidual(AUserIdx, AItemIdx);
  if (FConfig.Mode in [rmSVD, rmHybrid]) and FSvdTrained then
      Svd := PredictSVD(AUserIdx, AItemIdx) - Base;

  CfW := FConfig.CollaborativeWeight * Cf;
  CtW := FConfig.ContentWeight * Content;
  PpW := FConfig.PopularityWeight * Pop;
  SvW := FConfig.SvdWeight * Svd;

  case FConfig.Mode of
    rmPopular:
      begin
        Result := Pop;
        AReason := rrPopular;
      end;
    rmContent:
      begin
        Result := Base + CtW + PpW;
        if Abs(CtW) >= Abs(PpW) then
            AReason := rrContent
        else
            AReason := rrPopular;
      end;
    rmSVD:
      begin
        Result := PredictSVD(AUserIdx, AItemIdx);
        AReason := rrSvd;
      end;
    rmUserCF:
      begin
        Result := Base + CfW + PpW;
        if Abs(CfW) >= Abs(PpW) then
            AReason := rrCollaborative
        else
            AReason := rrPopular;
      end;
  else
    begin
      Result := Base + CfW + CtW + PpW + SvW;
      Best := Abs(CfW);
      AReason := rrCollaborative;
      if Abs(CtW) > Best then
        begin
          Best := Abs(CtW);
          AReason := rrContent;
        end;
      if Abs(PpW) > Best then
        begin
          Best := Abs(PpW);
          AReason := rrPopular;
        end;
      if Abs(SvW) > Best then
        begin
          Best := Abs(SvW);
          AReason := rrSvd;
        end;
      if (AEvidence = 0) and (AReason = rrCollaborative) then
          AReason := rrFallback;
    end;
  end;
end;

{ Sorting helper stays outside the class. }
procedure SortHits(var A: TRecommendList; const L, R: TLInt);
var
  I, J: TLInt;
  Pivot: TRecommendHit;
  Tmp: TRecommendHit;
begin
  I := L;
  J := R;
  Pivot := A[(L + R) div 2];
  repeat
    while (I <= R) and ((A[I].Score > Pivot.Score) or
      ((A[I].Score = Pivot.Score) and (A[I].ItemID < Pivot.ItemID))) do
        Inc(I);
    while (J >= L) and ((A[J].Score < Pivot.Score) or
      ((A[J].Score = Pivot.Score) and (A[J].ItemID > Pivot.ItemID))) do
        Dec(J);
    if I <= J then
      begin
        Tmp := A[I];
        A[I] := A[J];
        A[J] := Tmp;
        Inc(I);
        Dec(J);
      end;
  until I > J;
  if L < J then
      SortHits(A, L, J);
  if I < R then
      SortHits(A, I, R);
end;

function TRecommendEngine.Recommend(const AUserID: TLInt; const AN: TLInt): TRecommendList;
var
  U, I, K, N, Count, Ev: TLInt;
  Reason: TRecommendReason;
  Score, BestPop: TLFloat;
  Seen: array of Byte;
begin
  if not FFitted then
      Fit;
  N := AN;
  if N <= 0 then
      N := FConfig.TopN;
  if N <= 0 then
      N := 10;
  Result := nil;
  if not FUserMap.Find(AUserID, U) then
    begin
      Result := RecommendCold(N);
      for K := 0 to Length(Result) - 1 do
          Result[K].Reason := rrFallback;
      Exit;
    end;

  SetLength(Seen, Length(FItems));
  for K := 0 to Length(FUsers[U].Items) - 1 do
      Seen[FUsers[U].Items[K]] := 1;
  Count := 0;
  for I := 0 to Length(FItems) - 1 do
    if Seen[I] = 0 then
        Inc(Count);
  if Count = 0 then
    begin
      Result := RecommendCold(N);
      Exit;
    end;
  SetLength(Result, Count);
  K := 0;
  for I := 0 to Length(FItems) - 1 do
    if Seen[I] = 0 then
      begin
        Score := ScoreItem(U, I, Reason, Ev);
        Result[K].ItemID := FItemKeys[I];
        Result[K].Score := Score;
        Result[K].Reason := Reason;
        Result[K].Evidence := Ev;
        Inc(K);
      end;
  if Length(Result) > 1 then
      SortHits(Result, 0, Length(Result) - 1);
  if Length(Result) > N then
      SetLength(Result, N);
end;

function TRecommendEngine.RecommendCold(const AN: TLInt): TRecommendList;
var
  I, K, N, Count: TLInt;
  Pop: TLFloat;
  Tmp: TRecommendHit;
begin
  N := AN;
  if N <= 0 then
      N := FConfig.TopN;
  if N <= 0 then
      N := 10;
  SetLength(Result, Length(FItems));
  for I := 0 to Length(FItems) - 1 do
    begin
      Pop := PopScore(I);
      Result[I].ItemID := FItemKeys[I];
      Result[I].Score := Pop;
      Result[I].Reason := rrPopular;
      Result[I].Evidence := FItems[I].Count;
    end;
  if Length(Result) > 1 then
      SortHits(Result, 0, Length(Result) - 1);
  if Length(Result) > N then
      SetLength(Result, N);
  Count := Length(Result);
  for K := 0 to Count - 1 do
      ;
end;

function TRecommendEngine.ItemContentSimilarity(const AItemIdx,
  AOtherIdx: TLInt): TLFloat;
var
  D, N: TLInt;
  Dot: TLFloat;
begin
  Result := 0;
  if (Length(FItems[AItemIdx].Feature) = 0) or
     (Length(FItems[AOtherIdx].Feature) = 0) then
      Exit;
  if (FItems[AItemIdx].FeatureNorm <= 1E-12) or
     (FItems[AOtherIdx].FeatureNorm <= 1E-12) then
      Exit;
  Dot := 0;
  N := Min(Length(FItems[AItemIdx].Feature), Length(FItems[AOtherIdx].Feature));
  for D := 0 to N - 1 do
      Dot := Dot + FItems[AItemIdx].Feature[D] * FItems[AOtherIdx].Feature[D];
  Result := Dot / (FItems[AItemIdx].FeatureNorm * FItems[AOtherIdx].FeatureNorm);
end;

function TRecommendEngine.SimilarItems(const AItemID: TLInt; const AN: TLInt): TRecommendList;
var
  TargetIdx, TargetPos, I, N, Count: TLInt;
  Score, Sim, ContentSim: TLFloat;
begin
  if not FFitted then
      Fit;
  N := AN;
  if N <= 0 then
      N := FConfig.TopN;
  if N <= 0 then
      N := 10;
  Result := nil;
  if not FItemMap.Find(AItemID, TargetPos) then
      Exit;
  Count := Length(FItems) - 1;
  if Count <= 0 then
      Exit;
  SetLength(Result, Count);
  I := 0;
  for TargetIdx := 0 to Length(FItems) - 1 do
    begin
      if FItemKeys[TargetIdx] = AItemID then
          Continue;
      Sim := 0;
      if FSimReady then
          Sim := FItemSim[TargetPos, TargetIdx];
      ContentSim := ItemContentSimilarity(TargetPos, TargetIdx);
      Score := FConfig.CollaborativeWeight * Sim +
        FConfig.ContentWeight * ContentSim +
        FConfig.PopularityWeight * PopScore(TargetIdx);
      Result[I].ItemID := FItemKeys[TargetIdx];
      Result[I].Score := Score;
      if Abs(Sim) > 1E-12 then
          Result[I].Reason := rrCollaborative
      else if Abs(ContentSim) > 1E-12 then
          Result[I].Reason := rrContent
      else
          Result[I].Reason := rrPopular;
      Result[I].Evidence := FItems[TargetIdx].Count;
      Inc(I);
    end;
  if Length(Result) > 1 then
      SortHits(Result, 0, Length(Result) - 1);
  if Length(Result) > N then
      SetLength(Result, N);
end;

function TRecommendEngine.Explain(const AUserID, AItemID: TLInt): string;
var
  U, I, K, J, P, Rank: TLInt;
  Sim, Score: TLFloat;
  Rec: TRecommendList;
  Lines: TStringList;
  Reason: TRecommendReason;
  Ev: TLInt;
begin
  if not FFitted then
      Fit;
  if not FUserMap.Find(AUserID, U) then
    begin
      Result := 'user ' + IntToStr(AUserID) + ' is cold; popularity fallback';
      Exit;
    end;
  if not FItemMap.Find(AItemID, I) then
    begin
      Result := 'item ' + IntToStr(AItemID) + ' is unknown';
      Exit;
    end;
  Lines := TStringList.Create;
  try
    Score := ScoreItem(U, I, Reason, Ev);
    Lines.Add('item ' + IntToStr(AItemID) + ' score=' + NumText(Score, 4) +
      ' reason=' + RecommendReasonText(Reason));
    if FSimReady then
      for K := 0 to Length(FUsers[U].Items) - 1 do
        begin
          J := FUsers[U].Items[K];
          Sim := FItemSim[J, I];
          if Abs(Sim) > 1E-9 then
              Lines.Add('  because item ' + IntToStr(FItemKeys[J]) +
                ' (rating ' + NumText(FUsers[U].Values[K], 2) +
                ') similarity ' + NumText(Sim, 3));
        end;
    Lines.Add('  content=' + NumText(ContentAffinity(U, I), 3) +
      ' popularity=' + NumText(PopScore(I), 3));
    if Lines.Count = 1 then
        Lines.Add('  no collaborative evidence; fallback to content/popularity');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

procedure TRecommendEngine.SaveRecommendations(const AFileName: string;
  const AList: TRecommendList);
var
  Lines: TStringList;
  I: TLInt;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('rank,item_id,score,reason,evidence');
    for I := 0 to Length(AList) - 1 do
        Lines.Add(Format('%d,%d,%s,%s,%d', [I + 1, AList[I].ItemID,
          NumText(AList[I].Score, 6), RecommendReasonText(AList[I].Reason),
          AList[I].Evidence]));
    Lines.SaveToFile(AFileName);
  finally
    Lines.Free;
  end;
end;

function TRecommendEngine.EvaluateHoldout(const ATestRatio: TLFloat;
  const AK: TLInt): TRecommendMetrics;
var
  U, I, K, P, N, TestCount, Rank, Hits, UsersWithTest, HitUsers: TLInt;
  Order: TLIVec;
  Tmp: TLInt;
  Eval: TRecommendEngine;
  Rec: TRecommendList;
  TestItems: TLIVec;
  TestItem: TLInt;
  Dcg, Idcg, MrrSum, NdcgSum, PrecSum: TLFloat;
  RecMask: array of Byte;
  DistinctRec, ItemsWithRating: TLInt;
  K2: TLInt;
  FirstRank: TLInt;
  TestUsers: array of record
    UserID: TLInt;
    Items: TLIVec;
  end;
  TestUserCount: TLInt;
begin
  Result.Users := 0; Result.Items := 0; Result.Ratings := 0;
  Result.TrainRatings := 0; Result.TestRatings := 0;
  Result.HitRate := 0; Result.NDCG := 0; Result.MRR := 0;
  Result.Precision := 0; Result.Coverage := 0; Result.CatalogCoverage := 0;
  K2 := AK;
  if K2 <= 0 then
      K2 := FConfig.TopN;
  if K2 <= 0 then
      K2 := 10;

  Eval := TRecommendEngine.Create(FConfig);
  try
    Eval.SetImplicit(FImplicit);
    for I := 0 to Length(FItems) - 1 do
      if Length(FItems[I].Feature) > 0 then
          Eval.SetItemFeatures(FItemKeys[I], FItems[I].Feature);

    TestUserCount := 0;
    for U := 0 to Length(FUsers) - 1 do
      begin
        N := Length(FUsers[U].Items);
        if N < 2 then
            Continue;
        TestCount := Round(N * ATestRatio);
        if TestCount < 1 then
            TestCount := 1;
        if TestCount >= N then
            TestCount := N - 1;
        SetLength(Order, N);
        for K := 0 to N - 1 do
            Order[K] := K;
        for K := 0 to N - 2 do
          for P := K + 1 to N - 1 do
            if SplitHash(FUserKeys[U], FItemKeys[FUsers[U].Items[Order[P]]], FConfig.Seed) <
               SplitHash(FUserKeys[U], FItemKeys[FUsers[U].Items[Order[K]]], FConfig.Seed) then
              begin
                Tmp := Order[K];
                Order[K] := Order[P];
                Order[P] := Tmp;
              end;

        SetLength(TestItems, TestCount);
        for K := 0 to TestCount - 1 do
            TestItems[K] := FUsers[U].Items[Order[K]];
        for K := TestCount to N - 1 do
          begin
            I := FUsers[U].Items[Order[K]];
            Eval.AddRating(FUserKeys[U], FItemKeys[I], FUsers[U].Values[Order[K]]);
          end;
        SetLength(TestUsers, TestUserCount + 1);
        TestUsers[TestUserCount].UserID := FUserKeys[U];
        TestUsers[TestUserCount].Items := Copy(TestItems);
        Inc(TestUserCount);
      end;

    Eval.Fit;

    UsersWithTest := TestUserCount;
    HitUsers := 0;
    MrrSum := 0;
    NdcgSum := 0;
    PrecSum := 0;
    DistinctRec := 0;
    SetLength(RecMask, Length(FItems));
    if Length(RecMask) > 0 then
        FillChar(RecMask[0], Length(RecMask), 0);
    for U := 0 to TestUserCount - 1 do
      begin
        Rec := Eval.Recommend(TestUsers[U].UserID, K2);
        Hits := 0;
        Dcg := 0;
        Idcg := 0;
        FirstRank := 0;
        for K := 0 to Length(TestUsers[U].Items) - 1 do
          begin
            TestItem := TestUsers[U].Items[K];
            Rank := 0;
            for P := 0 to Length(Rec) - 1 do
              if Rec[P].ItemID = FItemKeys[TestItem] then
                begin
                  Rank := P + 1;
                  Break;
                end;
            if Rank > 0 then
              begin
                Inc(Hits);
                Dcg := Dcg + 1.0 / Ln(2.0 + Rank - 1.0) / Ln(2.0);
                if (FirstRank = 0) or (Rank < FirstRank) then
                    FirstRank := Rank;
              end;
          end;
        for K := 0 to Min(K2, Length(TestUsers[U].Items)) - 1 do
            Idcg := Idcg + 1.0 / Ln(2.0 + K) / Ln(2.0);
        if Hits > 0 then
          begin
            Inc(HitUsers);
            MrrSum := MrrSum + 1.0 / FirstRank;
            if Idcg > 1E-12 then
                NdcgSum := NdcgSum + Dcg / Idcg;
          end;
        PrecSum := PrecSum + Hits / Min(K2, Length(TestUsers[U].Items));
        for P := 0 to Length(Rec) - 1 do
          begin
            I := 0;
            if FItemMap.Find(Rec[P].ItemID, I) then
                RecMask[I] := 1;
          end;
      end;

    for K := 0 to Length(RecMask) - 1 do
      if RecMask[K] <> 0 then
          Inc(DistinctRec);

    ItemsWithRating := 0;
    for I := 0 to Length(FItems) - 1 do
      if FItems[I].Count > 0 then
          Inc(ItemsWithRating);

    Result.Users := UsersWithTest;
    Result.Items := Length(FItems);
    Result.Ratings := Length(FRatings);
    Result.TrainRatings := Eval.RatingCount;
    Result.TestRatings := Length(FRatings) - Eval.RatingCount;
    if UsersWithTest > 0 then
      begin
        Result.HitRate := HitUsers / UsersWithTest;
        Result.NDCG := NdcgSum / UsersWithTest;
        Result.MRR := MrrSum / UsersWithTest;
        Result.Precision := PrecSum / UsersWithTest;
      end;
    if Length(FItems) > 0 then
      begin
        Result.Coverage := DistinctRec / Length(FItems);
        Result.CatalogCoverage := ItemsWithRating / Length(FItems);
      end;
  finally
    Eval.Free;
  end;
end;

{ ------------------------------------------------------------------------------ }
{ Synthetic data and robustness tests                                            }
{ ------------------------------------------------------------------------------ }

procedure GenerateClusterRatings(out ARatings: TRecommendRatingArray;
  const AUserCount, AItemCount, AClusters, ASeed: TLInt);
var
  Rnd: TRecommendRandom;
  U, I, C, Cluster, Pick, N, K: TLInt;
  Count: TLInt;
  Used: array of Byte;
begin
  Rnd.Init(ASeed);
  Count := 0;
  for U := 0 to AUserCount - 1 do
    begin
      Cluster := U mod AClusters;
      SetLength(Used, AItemCount);
      if AItemCount > 0 then
          FillChar(Used[0], AItemCount, 0);
      N := Min(8, Max(2, AItemCount div Max(1, AClusters) + 1));
      for K := 0 to N - 1 do
        begin
          if K = N - 1 then
              Pick := Rnd.NextInt(AItemCount)
          else
            begin
              repeat
                Pick := (Cluster * (AItemCount div AClusters)) + Rnd.NextInt(AItemCount div AClusters);
              until (Pick >= 0) and (Pick < AItemCount) and (Used[Pick] = 0);
            end;
          if (Pick < 0) or (Pick >= AItemCount) or (Used[Pick] <> 0) then
              Continue;
          Used[Pick] := 1;
          SetLength(ARatings, Count + 1);
          ARatings[Count].UserID := U;
          ARatings[Count].ItemID := Pick;
          if Pick div Max(1, AItemCount div AClusters) = Cluster then
              ARatings[Count].Value := 5.0
          else
              ARatings[Count].Value := 2.0;
          Inc(Count);
        end;
    end;
end;

function Test_ItemCF_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
var
  Ratings: TRecommendRatingArray;
  E: TRecommendEngine;
  M: TRecommendMetrics;
  Cfg: TRecommendConfig;
begin
  Result.TestModule := 'Item-CF (clustered implicit interactions)';
  Result.SampleCount := AUserCount;
  Result.TestCaseCount := AItemCount;
  Result.HitRate := 0; Result.NDCG := 0; Result.Coverage := 0;
  Result.IsPassed := False;
  Result.Message := '';
  try
    GenerateClusterRatings(Ratings, AUserCount, AItemCount, AClusters, 20261124);
    Cfg := DefaultRecommendConfig;
    Cfg.Mode := rmItemCF;
    Cfg.TopN := 5;
    Cfg.Shrinkage := 3.0;
    E := TRecommendEngine.Create(Cfg);
    try
      E.SetImplicit(True);
      E.AddRatings(Ratings);
      E.Fit;
      M := E.EvaluateHoldout(0.25, 5);
      Result.HitRate := M.HitRate;
      Result.NDCG := M.NDCG;
      Result.Coverage := M.Coverage;
      Result.IsPassed := (M.HitRate >= 0.55) and (M.NDCG >= 0.35);
      Result.Message := Format('users=%d items=%d hit=%.4f ndcg=%.4f cov=%.4f',
        [M.Users, M.Items, M.HitRate, M.NDCG, M.Coverage]);
    finally
      DisposeObject(E);
    end;
  except
    Result.IsPassed := False;
    Result.Message := 'Exception in Item-CF test';
  end;
end;

function Test_SVD_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
var
  Ratings: TRecommendRatingArray;
  E: TRecommendEngine;
  M: TRecommendMetrics;
  Cfg: TRecommendConfig;
begin
  Result.TestModule := 'SVD (biased matrix factorization)';
  Result.SampleCount := AUserCount;
  Result.TestCaseCount := AItemCount;
  Result.HitRate := 0; Result.NDCG := 0; Result.Coverage := 0;
  Result.IsPassed := False;
  Result.Message := '';
  try
    GenerateClusterRatings(Ratings, AUserCount, AItemCount, AClusters, 20261125);
    Cfg := DefaultRecommendConfig;
    Cfg.Mode := rmSVD;
    Cfg.TopN := 5;
    Cfg.SvdFactors := 8;
    Cfg.SvdEpochs := 60;
    Cfg.SvdLearningRate := 0.050;
    Cfg.SvdRegularization := 0.010;
    E := TRecommendEngine.Create(Cfg);
    try
      E.SetImplicit(True);
      E.AddRatings(Ratings);
      E.Fit;
      M := E.EvaluateHoldout(0.25, 5);
      Result.HitRate := M.HitRate;
      Result.NDCG := M.NDCG;
      Result.Coverage := M.Coverage;
      Result.IsPassed := (M.HitRate >= 0.30) and (M.NDCG >= 0.20);
      Result.Message := Format('users=%d items=%d hit=%.4f ndcg=%.4f cov=%.4f',
        [M.Users, M.Items, M.HitRate, M.NDCG, M.Coverage]);
    finally
      DisposeObject(E);
    end;
  except
    Result.IsPassed := False;
    Result.Message := 'Exception in SVD test';
  end;
end;

function Test_ColdStart_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
var
  Ratings: TRecommendRatingArray;
  E: TRecommendEngine;
  Rec: TRecommendList;
  NewItemID, I, Cluster, D: TLInt;
  Cfg: TRecommendConfig;
  Feat: TLVec;
begin
  Result.TestModule := 'Cold start (popular fallback + content item)';
  Result.SampleCount := AUserCount;
  Result.TestCaseCount := AItemCount + 1;
  Result.HitRate := 0; Result.NDCG := 0; Result.Coverage := 0;
  Result.IsPassed := False;
  Result.Message := '';
  try
    GenerateClusterRatings(Ratings, AUserCount, AItemCount, AClusters, 20261126);
    Cfg := DefaultRecommendConfig;
    Cfg.Mode := rmContent;
    Cfg.TopN := 8;
    Cfg.ContentWeight := 1.0;
    Cfg.PopularityWeight := 0.10;
    Cfg.CollaborativeWeight := 0.0;
    E := TRecommendEngine.Create(Cfg);
    try
      E.AddRatings(Ratings);
      for I := 0 to AItemCount - 1 do
        begin
          Cluster := I div Max(1, AItemCount div AClusters);
          SetLength(Feat, AClusters);
          for D := 0 to AClusters - 1 do
              Feat[D] := 0;
          if (Cluster >= 0) and (Cluster < AClusters) then
              Feat[Cluster] := 1.0;
          E.SetItemFeatures(I, Feat);
        end;
      NewItemID := 900000 + AItemCount;
      SetLength(Feat, AClusters);
      for D := 0 to AClusters - 1 do
          Feat[D] := 0;
      Feat[0] := 1.0;
      E.SetItemFeatures(NewItemID, Feat);
      E.Fit;
      Rec := E.RecommendCold(3);
      Result.HitRate := Length(Rec) / Max(1, 3);
      Rec := E.Recommend(0, 8);
      Result.NDCG := 0;
      for I := 0 to Length(Rec) - 1 do
        if Rec[I].ItemID = NewItemID then
          begin
            Result.NDCG := 1.0 / (I + 1);
            Break;
          end;
      Result.Coverage := 1.0;
      Result.IsPassed := (Length(Rec) > 0) and (Result.NDCG > 0);
      Result.Message := Format('cold_recs=%d new_item_rank_score=%.4f',
        [Length(Rec), Result.NDCG]);
    finally
      DisposeObject(E);
    end;
  except
    Result.IsPassed := False;
    Result.Message := 'Exception in cold-start test';
  end;
end;

function Test_Evaluation_Robust(const AUserCount, AItemCount, AClusters: TLInt): TRecommendTestResult;
var
  Ratings: TRecommendRatingArray;
  E: TRecommendEngine;
  M1, M2: TRecommendMetrics;
  Cfg: TRecommendConfig;
begin
  Result.TestModule := 'Evaluation determinism and metric ranges';
  Result.SampleCount := AUserCount;
  Result.TestCaseCount := AItemCount;
  Result.HitRate := 0; Result.NDCG := 0; Result.Coverage := 0;
  Result.IsPassed := False;
  Result.Message := '';
  try
    GenerateClusterRatings(Ratings, AUserCount, AItemCount, AClusters, 20261127);
    Cfg := DefaultRecommendConfig;
    Cfg.Mode := rmHybrid;
    Cfg.TopN := 5;
    E := TRecommendEngine.Create(Cfg);
    try
      E.AddRatings(Ratings);
      E.Fit;
      M1 := E.EvaluateHoldout(0.20, 5);
      M2 := E.EvaluateHoldout(0.20, 5);
      Result.HitRate := M1.HitRate;
      Result.NDCG := M1.NDCG;
      Result.Coverage := M1.Coverage;
      Result.IsPassed := (Abs(M1.HitRate - M2.HitRate) < 1E-9) and
        (Abs(M1.NDCG - M2.NDCG) < 1E-9) and
        (M1.HitRate >= 0) and (M1.HitRate <= 1) and
        (M1.NDCG >= 0) and (M1.NDCG <= 1) and
        (M1.Coverage >= 0) and (M1.Coverage <= 1);
      Result.Message := Format('hit=%.4f ndcg=%.4f cov=%.4f deterministic=%s',
        [M1.HitRate, M1.NDCG, M1.Coverage, BoolToStr(Abs(M1.HitRate - M2.HitRate) < 1E-9, True)]);
    finally
      DisposeObject(E);
    end;
  except
    Result.IsPassed := False;
    Result.Message := 'Exception in evaluation test';
  end;
end;

procedure Recommend_RunAllRobustTests;
var
  Results: array of TRecommendTestResult;
  I, Passed, Failed: TLInt;
begin
  SetLength(Results, 4);
  Results[0] := Test_ItemCF_Robust(90, 36, 3);
  Results[1] := Test_SVD_Robust(90, 36, 3);
  Results[2] := Test_ColdStart_Robust(90, 36, 3);
  Results[3] := Test_Evaluation_Robust(90, 36, 3);
  Passed := 0;
  Failed := 0;
  DoStatus('Z.Learn.Recommend robustness test');
  DoStatus('--------------------------------');
  for I := 0 to Length(Results) - 1 do
    begin
      if Results[I].IsPassed then
          Inc(Passed)
      else
          Inc(Failed);
      if Results[I].IsPassed then
          DoStatus('[%s] PASS | %s', [Results[I].TestModule, Results[I].Message])
      else
          DoStatus('[%s] FAIL | %s', [Results[I].TestModule, Results[I].Message]);
    end;
  DoStatus('Total: %d | Passed: %d | Failed: %d',
    [Length(Results), Passed, Failed]);
end;

end.
