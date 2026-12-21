{
  PageRank by power iteration on a directed graph.

  Dangling nodes (no outgoing edges) redistribute their rank uniformly, which
  keeps the stochastic matrix well defined without adding a self-loop to every
  sink by hand.
}

unit Z.Learn.PageRank;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core;

type
  TPageRankEdge = record
    FromNode, ToNode: Integer;
  end;
  TPageRankEdges = array of TPageRankEdge;
  TPageRankScores = array of Double;
  TNodeList = array of Integer;
  TAdjList = array of TNodeList;

function ComputePageRank(const NodeCount: Integer;
  const Edges: TPageRankEdges; const Damping: Double;
  const MaxIterations: Integer; const Tolerance: Double;
  out Scores: TPageRankScores; out Iterations: Integer): Boolean;
function InDegreeArray(const NodeCount: Integer;
  const Edges: TPageRankEdges): TNodeList;

implementation

function InDegreeArray(const NodeCount: Integer;
  const Edges: TPageRankEdges): TNodeList;
var
  I: Integer;
begin
  SetLength(Result, NodeCount);
  for I := 0 to NodeCount - 1 do Result[I] := 0;
  for I := 0 to High(Edges) do
    if (Edges[I].ToNode >= 0) and (Edges[I].ToNode < NodeCount) then
      Inc(Result[Edges[I].ToNode]);
end;

function ComputePageRank(const NodeCount: Integer;
  const Edges: TPageRankEdges; const Damping: Double;
  const MaxIterations: Integer; const Tolerance: Double;
  out Scores: TPageRankScores; out Iterations: Integer): Boolean;
var
  Succ: TAdjList;
  OutDeg, InDeg: TNodeList;
  NewScores: TPageRankScores;
  I, J, K, N, It: Integer;
  D, Base, Dangling, Diff, Norm: Double;
begin
  Iterations := 0;
  Result := False;
  SetLength(Scores, 0);
  N := NodeCount;
  if N <= 0 then Exit;
  D := Damping;
  if (D < 0) or (D >= 1) then D := 0.85;

  SetLength(Succ, N);
  SetLength(OutDeg, N);
  SetLength(InDeg, N);
  for I := 0 to N - 1 do
    begin
      SetLength(Succ[I], 0);
      OutDeg[I] := 0;
      InDeg[I] := 0;
    end;
  for I := 0 to High(Edges) do
    if (Edges[I].FromNode >= 0) and (Edges[I].FromNode < N) and
       (Edges[I].ToNode >= 0) and (Edges[I].ToNode < N) and
       (Edges[I].FromNode <> Edges[I].ToNode) then
      begin
        J := Length(Succ[Edges[I].FromNode]);
        SetLength(Succ[Edges[I].FromNode], J + 1);
        Succ[Edges[I].FromNode][J] := Edges[I].ToNode;
        Inc(OutDeg[Edges[I].FromNode]);
        Inc(InDeg[Edges[I].ToNode]);
      end;

  SetLength(Scores, N);
  for I := 0 to N - 1 do Scores[I] := 1 / N;

  SetLength(NewScores, N);
  It := 0;
  while It < MaxIterations do
    begin
      Inc(It);
      Dangling := 0;
      for I := 0 to N - 1 do
        if OutDeg[I] = 0 then Dangling := Dangling + Scores[I];
      Base := (1 - D) / N + D * Dangling / N;
      for I := 0 to N - 1 do NewScores[I] := Base;
      for I := 0 to N - 1 do
        if OutDeg[I] > 0 then
          for K := 0 to High(Succ[I]) do
            NewScores[Succ[I][K]] := NewScores[Succ[I][K]] +
              D * Scores[I] / OutDeg[I];
      Diff := 0;
      for I := 0 to N - 1 do
        begin
          Diff := Diff + Abs(NewScores[I] - Scores[I]);
          Scores[I] := NewScores[I];
        end;
      if Diff < Tolerance then Break;
    end;
  Iterations := It;

  Norm := 0;
  for I := 0 to N - 1 do Norm := Norm + Scores[I];
  if Norm > 0 then
    for I := 0 to N - 1 do Scores[I] := Scores[I] / Norm;

  Result := True;
end;

end.