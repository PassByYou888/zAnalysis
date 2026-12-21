{
  Multinomial Naive Bayes for short text classification.

  The model counts tokens per class with Laplace smoothing, scores a document
  with log posteriors, and exposes the most discriminative tokens so the demo
  can explain why a message was flagged.
}

unit Z.Learn.TextBayes;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core;

type
  TTokenArray = array of string;
  TBayesCountArray = array of Integer;
  TWeightArray = array of Double;

  TTextBayesModel = record
    Vocab: TStringList;
    Counts: array[0..1] of TBayesCountArray;
    Docs: array[0..1] of Integer;
    Tokens: array[0..1] of Integer;
    Prior: array[0..1] of Double;
    Trained: Boolean;
  end;

function Tokenize(const Text: string): TTokenArray;
procedure InitTextBayes(out Model: TTextBayesModel);
procedure FreeTextBayes(var Model: TTextBayesModel);
procedure TrainTextBayes(var Model: TTextBayesModel;
  const Docs: TStringList; const Labels: TBayesCountArray);
function PredictTextBayes(const Model: TTextBayesModel;
  const Text: string; out SpamProbability: Double): Integer;
procedure TopDiscriminativeTokens(const Model: TTextBayesModel;
  const ForSpam: Boolean; const Count: Integer;
  out Tokens: TTokenArray; out Weights: TWeightArray);
function FindToken(const Model: TTextBayesModel; const Token: string): Integer;

implementation

procedure AddToken(var A: TTokenArray; const S: string);
var
  N: Integer;
begin
  N := Length(A);
  SetLength(A, N + 1);
  A[N] := S;
end;

function Tokenize(const Text: string): TTokenArray;
var
  I: Integer;
  Buf, Token: string;
begin
  SetLength(Result, 0);
  Buf := '';
  for I := 1 to Length(Text) do
    begin
      if CharInSet(Text[I], ['a'..'z', 'A'..'Z', '0'..'9']) then
        Buf := Buf + Text[I]
      else
        begin
          Token := LowerCase(Buf);
          if Length(Token) >= 2 then AddToken(Result, Token);
          Buf := '';
        end;
    end;
  Token := LowerCase(Buf);
  if Length(Token) >= 2 then AddToken(Result, Token);
end;

procedure InitTextBayes(out Model: TTextBayesModel);
begin
  Model.Vocab := TStringList.Create;
  Model.Vocab.Sorted := False;
  Model.Vocab.Duplicates := dupIgnore;
  SetLength(Model.Counts[0], 0);
  SetLength(Model.Counts[1], 0);
  Model.Docs[0] := 0;
  Model.Docs[1] := 0;
  Model.Tokens[0] := 0;
  Model.Tokens[1] := 0;
  Model.Prior[0] := 0.5;
  Model.Prior[1] := 0.5;
  Model.Trained := False;
end;

procedure FreeTextBayes(var Model: TTextBayesModel);
begin
  if Model.Vocab <> nil then Model.Vocab.Free;
  Model.Vocab := nil;
  SetLength(Model.Counts[0], 0);
  SetLength(Model.Counts[1], 0);
end;

function FindToken(const Model: TTextBayesModel; const Token: string): Integer;
var
  I: Integer;
begin
  if Model.Vocab = nil then Exit(-1);
  for I := 0 to Model.Vocab.Count - 1 do
    if Model.Vocab[I] = Token then Exit(I);
  Result := -1;
end;

procedure EnsureWord(var Model: TTextBayesModel; const Token: string;
  out Index: Integer);
var
  N: Integer;
begin
  Index := FindToken(Model, Token);
  if Index >= 0 then Exit;
  Index := Model.Vocab.Count;
  Model.Vocab.Add(Token);
  N := Model.Vocab.Count;
  SetLength(Model.Counts[0], N);
  SetLength(Model.Counts[1], N);
  Model.Counts[0][Index] := 0;
  Model.Counts[1][Index] := 0;
end;

procedure TrainTextBayes(var Model: TTextBayesModel;
  const Docs: TStringList; const Labels: TBayesCountArray);
var
  D, C, I, Idx: Integer;
  Toks: TTokenArray;
begin
  Model.Docs[0] := 0;
  Model.Docs[1] := 0;
  Model.Tokens[0] := 0;
  Model.Tokens[1] := 0;
  for D := 0 to Docs.Count - 1 do
    begin
      C := Labels[D];
      if (C < 0) or (C > 1) then Continue;
      Inc(Model.Docs[C]);
      Toks := Tokenize(Docs[D]);
      for I := 0 to High(Toks) do
        begin
          EnsureWord(Model, Toks[I], Idx);
          Inc(Model.Counts[C][Idx]);
          Inc(Model.Tokens[C]);
        end;
    end;
  Model.Prior[0] := (Model.Docs[0] + 1) / (Model.Docs[0] + Model.Docs[1] + 2);
  Model.Prior[1] := 1 - Model.Prior[0];
  Model.Trained := True;
end;

function PredictTextBayes(const Model: TTextBayesModel;
  const Text: string; out SpamProbability: Double): Integer;
var
  Score: array[0..1] of Double;
  Toks: TTokenArray;
  I, C, Idx: Integer;
  V: Integer;
begin
  SpamProbability := 0.5;
  if not Model.Trained then Exit(0);
  V := Max(1, Model.Vocab.Count);
  Score[0] := Ln(Model.Prior[0]);
  Score[1] := Ln(Model.Prior[1]);
  Toks := Tokenize(Text);
  for I := 0 to High(Toks) do
    begin
      Idx := FindToken(Model, Toks[I]);
      if Idx < 0 then Continue;
      for C := 0 to 1 do
        Score[C] := Score[C] +
          Ln((Model.Counts[C][Idx] + 1) / (Model.Tokens[C] + V));
    end;
  if Score[1] >= Score[0] then Result := 1 else Result := 0;
  if Score[1] >= Score[0] then
    SpamProbability := 1 / (1 + Exp(Score[0] - Score[1]))
  else
    SpamProbability := 1 / (1 + Exp(Score[1] - Score[0]));
end;

procedure TopDiscriminativeTokens(const Model: TTextBayesModel;
  const ForSpam: Boolean; const Count: Integer;
  out Tokens: TTokenArray; out Weights: TWeightArray);
var
  I, J, K, N, V: Integer;
  W: Double;
  TmpW: Double;
  TmpS: string;
  AllW: TWeightArray;
  AllS: TTokenArray;
begin
  SetLength(Tokens, 0);
  SetLength(Weights, 0);
  if not Model.Trained then Exit;
  V := Max(1, Model.Vocab.Count);
  N := Model.Vocab.Count;
  SetLength(AllW, N);
  SetLength(AllS, N);
  for I := 0 to N - 1 do
    begin
      W := Ln((Model.Counts[1][I] + 1) / (Model.Tokens[1] + V)) -
        Ln((Model.Counts[0][I] + 1) / (Model.Tokens[0] + V));
      AllW[I] := W;
      AllS[I] := Model.Vocab[I];
    end;
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      begin
        if ((ForSpam and (AllW[J] > AllW[I])) or
            ((not ForSpam) and (AllW[J] < AllW[I]))) then
          begin
            TmpW := AllW[I];
            AllW[I] := AllW[J];
            AllW[J] := TmpW;
            TmpS := AllS[I];
            AllS[I] := AllS[J];
            AllS[J] := TmpS;
          end;
      end;
  K := Min(Count, N);
  SetLength(Tokens, K);
  SetLength(Weights, K);
  for I := 0 to K - 1 do
    begin
      Tokens[I] := AllS[I];
      Weights[I] := AllW[I];
    end;
end;

end.