{
  Small travelling-salesman helpers: nearest-neighbour construction followed
  by a deterministic 2-opt local search.  All distances are Euclidean and the
  tour is a closed cycle that starts and ends at the depot (index 0).
}

unit Z.Learn.TSP;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core;

type
  TSPPoint = record
    X, Y: Double;
    Name: string;
  end;
  TSPPointArray = array of TSPPoint;
  TSPTour = array of Integer;
  TSPDoubleArray = array of Double;

function Dist(const A, B: TSPPoint): Double;
function TourLength(const P: TSPPointArray; const Tour: TSPTour): Double;
procedure NearestNeighborTour(const P: TSPPointArray; const Start: Integer;
  out Tour: TSPTour);
function TwoOptImprove(const P: TSPPointArray; var Tour: TSPTour;
  const MaxPasses: Integer; out Passes: Integer;
  out History: TSPDoubleArray): Double;
function ValidateTour(const Tour: TSPTour; const PointCount: Integer): Boolean;

implementation

function Dist(const A, B: TSPPoint): Double;
begin
  Result := Sqrt(Sqr(A.X - B.X) + Sqr(A.Y - B.Y));
end;

function TourLength(const P: TSPPointArray; const Tour: TSPTour): Double;
var
  I, J, K: Integer;
begin
  Result := 0;
  if Length(Tour) < 2 then Exit;
  for I := 0 to High(Tour) do
    begin
      J := Tour[I];
      K := Tour[(I + 1) mod Length(Tour)];
      if (J >= 0) and (J < Length(P)) and (K >= 0) and (K < Length(P)) then
        Result := Result + Dist(P[J], P[K]);
    end;
end;

procedure NearestNeighborTour(const P: TSPPointArray; const Start: Integer;
  out Tour: TSPTour);
var
  Used: array of Boolean;
  I, J, Best, N: Integer;
  BestD, D: Double;
begin
  N := Length(P);
  SetLength(Tour, 0);
  if N = 0 then Exit;
  SetLength(Tour, N);
  SetLength(Used, N);
  for I := 0 to N - 1 do Used[I] := False;
  Tour[0] := Start;
  Used[Start] := True;
  for I := 1 to N - 1 do
    begin
      Best := -1;
      BestD := 1.0E30;
      for J := 0 to N - 1 do
        if not Used[J] then
          begin
            D := Dist(P[Tour[I - 1]], P[J]);
            if D < BestD then
              begin
                BestD := D;
                Best := J;
              end;
          end;
      Tour[I] := Best;
      Used[Best] := True;
    end;
end;

function TwoOptImprove(const P: TSPPointArray; var Tour: TSPTour;
  const MaxPasses: Integer; out Passes: Integer;
  out History: TSPDoubleArray): Double;
var
  N, I, J, K, L, Pass, Tmp: Integer;
  A, B, C, D: Integer;
  Delta: Double;
  Improved: Boolean;
  Current: Double;
begin
  N := Length(Tour);
  Passes := 0;
  SetLength(History, 0);
  if N < 4 then
    begin
      Result := TourLength(P, Tour);
      SetLength(History, 1);
      History[0] := Result;
      Exit;
    end;
  Current := TourLength(P, Tour);
  SetLength(History, 1);
  History[0] := Current;
  for Pass := 1 to MaxPasses do
    begin
      Improved := False;
      for I := 1 to N - 2 do
        for J := I + 1 to N - 1 do
          begin
            A := Tour[I - 1];
            B := Tour[I];
            C := Tour[J];
            D := Tour[(J + 1) mod N];
            Delta := Dist(P[A], P[C]) + Dist(P[B], P[D]) -
              Dist(P[A], P[B]) - Dist(P[C], P[D]);
            if Delta < -1.0E-9 then
              begin
                K := I;
                L := J;
                while K < L do
                  begin
                    Tmp := Tour[K];
                    Tour[K] := Tour[L];
                    Tour[L] := Tmp;
                    Inc(K);
                    Dec(L);
                  end;
                Current := Current + Delta;
                Improved := True;
              end;
          end;
      Passes := Pass;
      SetLength(History, Length(History) + 1);
      History[High(History)] := Current;
      if not Improved then Break;
    end;
  Result := TourLength(P, Tour);
end;

function ValidateTour(const Tour: TSPTour; const PointCount: Integer): Boolean;
var
  I, J: Integer;
begin
  Result := Length(Tour) = PointCount;
  if not Result then Exit;
  for I := 0 to PointCount - 1 do
    for J := I + 1 to PointCount - 1 do
      if Tour[I] = Tour[J] then Exit(False);
  for I := 0 to High(Tour) do
    if (Tour[I] < 0) or (Tour[I] >= PointCount) then Exit(False);
  Result := True;
end;

end.