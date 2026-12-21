const
  cZero2D: TPoing2D_ = (X: 0; Y: 0);
  cDefaultMinimumAngle: Double = 30;
  cDefaultMinimumSegmentLength: Double = 0.5;
  cOneThird: Double = 1 / 3;
  cDefaultTriangulationPrecision = 1E-3;

  sAddingNonUniqueObject = 'Adding non-unique object to list is not allowed';
  sListMustBeSorted = 'List must be sorted';
  sInvalidTriangleForSegment = 'Invalid triangle for segment';
  sTriangleVertexHookupError = 'triangle-vertex hookup error';
  sNoTriangleForVertex = 'No triangle for vertex';
  sCrossSegmentIntersectionError = 'CrossSegment-Intersection Error';
  sQualityNotConverged = 'Quality mesh generation did not converge';
  sCollinearHull = 'Convex hull: first 3 vertices are collinear';

procedure TCustomObjectList.Append(AItem: TCore_Object);
begin
  Insert(Count, AItem);
end;

function TCustomSortedList.Add(AItem: TCore_Object): integer;
begin
  if Sorted then
    begin
      Find(AItem, Result);
      Insert(Result, AItem);
    end
  else
      Result := inherited Add(AItem);
end;

function TCustomSortedList.AddUnique(Item: TCore_Object; RaiseError: boolean): integer;
begin
  if Find(Item, Result) then
    begin
      if RaiseError then
          RaiseInfo(sAddingNonUniqueObject);
      Delete(Result);
    end;
  Insert(Result, Item);
end;

constructor TCustomSortedList.Create(AutoFreeObj_: boolean);
begin
  inherited Create(AutoFreeObj_);
  FSorted := true;
end;

function TCustomSortedList.Find(Item: TCore_Object; out Index: integer): boolean;
var
  AMin, AMax, C: integer;
begin
  Result := false;

  if Sorted then
    begin
      Index := 0;
      AMin := 0;
      AMax := Count;
      while AMin < AMax do
        begin
          Index := (AMin + AMax) div 2;
          C := DoCompare(Items[Index], Item);
          if C < 0 then
              AMin := Index + 1
          else if C = 0 then
            begin
              Result := true;
              exit;
            end
          else
              AMax := Index;
        end;
      Index := AMin;
    end
  else
    begin
      Index := IndexOf(Item);
      if Index >= 0 then
        begin
          Result := true;
          exit;
        end;
      Index := Count;
    end;
end;

procedure TCustomSortedList.FindMultiple(Item: TCore_Object; out AIndex, ACount: integer);
var
  IdxStart: integer;
  IdxClose: integer;
begin
  if not Sorted then
      RaiseInfo(sListMustBeSorted);

  ACount := 0;

  if not Find(Item, AIndex) then
      exit;

  IdxStart := AIndex;
  while (IdxStart > 0) and (DoCompare(Items[IdxStart - 1], Item) = 0) do
      dec(IdxStart);

  IdxClose := AIndex;
  while (IdxClose < Count - 1) and (DoCompare(Items[IdxClose + 1], Item) = 0) do
      inc(IdxClose);

  AIndex := IdxStart;
  ACount := IdxClose - IdxStart + 1;
end;

procedure TCustomSortedList.SetSorted(AValue: boolean);
begin
  if AValue <> FSorted then
    begin
      FSorted := AValue;
      if FSorted then
          Sort;
    end;
end;

procedure TCustomSortedList.Sort;

  procedure QuickSort(iLo, iHi: integer);
  var
    Lo, Hi, Mid: integer;
  begin
    Lo := iLo;
    Hi := iHi;
    Mid := (Lo + Hi) div 2;
    repeat
      while DoCompare(Items[Lo], Items[Mid]) < 0 do
          inc(Lo);
      while DoCompare(Items[Hi], Items[Mid]) > 0 do
          dec(Hi);
      if Lo <= Hi then
        begin
          Exchange(Lo, Hi);
          if Mid = Lo then
              Mid := Hi
          else
            if Mid = Hi then
              Mid := Lo;
          inc(Lo);
          dec(Hi);
        end;
    until Lo > Hi;

    if Hi > iLo then
        QuickSort(iLo, Hi);

    if Lo < iHi then
        QuickSort(Lo, iHi);
  end;

begin
  if Count > 1 then
    begin
      QuickSort(0, Count - 1);
    end;
  FSorted := true;
end;

function TSortedList.DoCompare(Item1, Item2: TCore_Object): integer;
var
  P1, P2: NativeUInt;
begin
  if assigned(FOnCompare_) then
      Result := FOnCompare_(Item1, Item2, FCompareInfo)
  else if assigned(FCompareMethod) then
      Result := FCompareMethod(Item1, Item2, FCompareInfo)
  else
    begin
      P1 := NativeUInt(Item1);
      P2 := NativeUInt(Item2);
      if P1 < P2 then
          Result := -1
      else if P1 > P2 then
          Result := 1
      else
          Result := 0;
    end;
end;

function MakePoint2D(const AX, AY: Double): TPoing2D_;
begin
  Result.X := AX;
  Result.Y := AY;
end;

procedure AddPoint2D(const A, B: TPoing2D_; var Result: TPoing2D_);
begin
  Result.X := A.X + B.X;
  Result.Y := A.Y + B.Y;
end;

function SquaredLength2D(const APoint: TPoing2D_): Double;
begin
  Result := Sqr(APoint.X) + Sqr(APoint.Y);
end;

function Length2D(const APoint: TPoing2D_): Double;
begin
  Result := Sqrt(SquaredLength2D(APoint));
end;

function PtsEqual2D(const A, B: TPoing2D_; const Eps: Double = 1E-12): boolean;
begin
  Result := (abs(A.X - B.X) + abs(A.Y - B.Y)) <= Eps;
end;

function SquaredDist2D(const A, B: TPoing2D_): Double;
begin
  Result := Sqr(A.X - B.X) + Sqr(A.Y - B.Y);
end;

function Dist2D(const A, B: TPoing2D_): Double;
begin
  Result := Sqrt(SquaredDist2D(A, B));
end;

function TaxicabDist2D(const A, B: TPoing2D_): Double;
begin
  Result := abs(A.X - B.X) + abs(A.Y - B.Y);
end;

function CrossProduct2D(const Vector1, Vector2: TPoing2D_): Double;
begin
  Result := Vector1.X * Vector2.Y - Vector1.Y * Vector2.X;
end;

function DotProduct2D(const Vector1, Vector2: TPoing2D_): Double;
begin
  Result := Vector1.X * Vector2.X + Vector1.Y * Vector2.Y;
end;

procedure NormalizeVector2D(var AVector: TPoing2D_);
var
  L: Double;
begin
  L := Length2D(AVector);
  if L > 0 then
    begin
      L := 1 / L;
      AVector.X := AVector.X * L;
      AVector.Y := AVector.Y * L;
    end
  else
    begin
      AVector.X := 1;
      AVector.Y := 0;
    end;
end;

procedure SubstractPoint2D(const A, B: TPoing2D_; var Result: TPoing2D_);
begin
  Result.X := A.X - B.X;
  Result.Y := A.Y - B.Y;
end;

function Delta2D(const A, B: TPoing2D_): TPoing2D_;
begin
  Result.X := B.X - A.X;
  Result.Y := B.Y - A.Y;
end;

function MidPoint2D(const A, B: TPoing2D_): TPoing2D_;
begin
  Result.X := (A.X + B.X) * 0.5;
  Result.Y := (A.Y + B.Y) * 0.5;
end;

procedure Interpolation2D(const P1, P2: TPoing2D_; const xf: Double; var Result: TPoing2D_);
var
  xf1: Double;
begin
  xf1 := 1 - xf;
  Result.X := P1.X * xf1 + P2.X * xf;
  Result.Y := P1.Y * xf1 + P2.Y * xf;
end;

function PointToLineDist2DSqr(const P, P1, P2: TPoing2D_): Double;
var
  q: Double;
  Pq: TPoing2D_;
begin
  if PtsEqual2D(P1, P2) then
    begin
      Result := SquaredDist2D(P, P1);
      exit;
    end;

  q := ((P.X - P1.X) * (P2.X - P1.X) + (P.Y - P1.Y) * (P2.Y - P1.Y)) / (Sqr(P2.X - P1.X) + Sqr(P2.Y - P1.Y));

  if q < 0 then
      q := 0;
  if q > 1 then
      q := 1;

  Interpolation2D(P1, P2, q, Pq);
  Result := SquaredDist2D(P, Pq);
end;

function IntersectLines2D(const P1, P2, Q1, Q2: TPoing2D_; var R: TPoing2D_; var PosP, PosQ: Double; const Eps: Double = 1E-12): boolean;
var
  DeltaP, DeltaQ: TPoing2D_;
  Num, Py, Px, DenP, DenQ: Double;
begin
  Result := false;

  DeltaP := Delta2D(P1, P2);
  DeltaQ := Delta2D(Q1, Q2);
  Num := DeltaQ.Y * DeltaP.X - DeltaQ.X * DeltaP.Y;
  if abs(Num) < Eps then
      exit;

  Result := true;
  Px := P1.X - Q1.X;
  Py := P1.Y - Q1.Y;
  DenP := DeltaQ.X * Py - DeltaQ.Y * Px;
  DenQ := DeltaP.X * Py - DeltaP.Y * Px;
  PosP := DenP / Num;
  PosQ := DenQ / Num;

  Interpolation2D(P1, P2, PosP, R);
end;

procedure MirrorPointInLine(const P, Base, Dir: TPoing2D_; out R: TPoing2D_);
var
  Pb, Pp: TPoing2D_;
  Frac: Double;
begin
  SubstractPoint2D(P, Base, Pb);
  Frac := DotProduct2D(Pb, Dir);
  Pp.X := Base.X + Dir.X * Frac;
  Pp.Y := Base.Y + Dir.Y * Frac;
  R.X := Pp.X * 2 - P.X;
  R.Y := Pp.Y * 2 - P.Y;
end;

function AngleBetweenVectors(A, B: TPoing2D_): Double;
var
  C, S: Double;
begin
  NormalizeVector2D(A);
  NormalizeVector2D(B);
  C := DotProduct2D(A, B);
  S := CrossProduct2D(A, B);
  Result := ArcTan2_(S, C);
end;

function CircleFrom3PointsR2(const A, B, C: TPoing2D_; var Center: TPoing2D_; var R2, Den: Double): boolean;
var
  A1, A2: Double;
begin
  Den := ((B.Y - C.Y) * (B.X - A.X) - (B.Y - A.Y) * (B.X - C.X)) * 2;
  A1 := (A.X + B.X) * (B.X - A.X) + (B.Y - A.Y) * (A.Y + B.Y);
  A2 := (B.X + C.X) * (B.X - C.X) + (B.Y - C.Y) * (B.Y + C.Y);

  if abs(Den) > 1E-20 then
    begin
      Result := true;
      Center.X := (A1 * (B.Y - C.Y) - A2 * (B.Y - A.Y)) / Den;
      Center.Y := (A2 * (B.X - A.X) - A1 * (B.X - C.X)) / Den;
      R2 := SquaredDist2D(Center, A);
    end
  else
      Result := false;
end;

function CircleFrom3Points(const A, B, C: TPoing2D_; var Center: TPoing2D_; var Radius: Double): boolean;
var
  R2, Den: Double;
begin
  Result := CircleFrom3PointsR2(A, B, C, Center, R2, Den);
  if Result then
      Radius := Sqrt(R2);
end;

function NormalFrom2Points_(const A, B: TPoing2D_): TPoing2D_;
var
  D: TPoing2D_;
begin
  D := Delta2D(A, B);
  Result.X := D.Y;
  Result.Y := -D.X;
  NormalizeVector2D(Result);
end;

function AboveBelowDist2D_(const Base, Normal, P: TPoing2D_): Double;
begin
  Result := DotProduct2D(Normal, Delta2D(Base, P));
end;

function BetweenPointsTest2D_(const A, B, Point: TPoing2D_): integer;
var
  AB, D: TPoing2D_;
begin
  AB := Delta2D(A, B);
  D := Delta2D(A, Point);
  if DotProduct2D(D, AB) < 0 then
    begin
      Result := -1;
      exit;
    end;
  D := Delta2D(B, Point);
  if DotProduct2D(D, AB) > 0 then
    begin
      Result := 1;
      exit;
    end;
  Result := 0;
end;

procedure TVertex2D_.Assign(Source: TCore_Persistent);
begin
  if Source is TVertex2D_ then
      FPoint := TVertex2D_(Source).FPoint
  else
      inherited Assign(Source);
end;

constructor TVertex2D_.Create;
begin
  inherited Create;
end;

constructor TVertex2D_.CreateWithCoords(const AX, AY: Double);
begin
  inherited Create;
  FPoint.X := AX;
  FPoint.Y := AY;
end;

function TVertex2D_.GetPoint: PPoing2D_;
begin
  Result := @FPoint;
end;

function TVertex2D_.GetX: Double;
begin
  Result := FPoint.X;
end;

function TVertex2D_.GetY: Double;
begin
  Result := FPoint.Y;
end;

procedure TVertex2D_.SetX(const Value: Double);
begin
  FPoint.X := Value;
end;

procedure TVertex2D_.SetY(const Value: Double);
begin
  FPoint.Y := Value;
end;

procedure TTriVertex2D_.Assign(Source: TCore_Persistent);
begin
  if Source is TTriVertex2D_ then
      FTriangle := TTriVertex2D_(Source).FTriangle;
  inherited Assign(Source);
end;

function TTriVertex2D_.GetTriangle: TTriangle2D_;
begin
  Result := FTriangle;
end;

procedure TTriVertex2D_.SetTriangle(const Value: TTriangle2D_);
begin
  FTriangle := Value;
end;

function TVertex2DList_.GetItems(Index: integer): TVertex2D_;
begin
  Result := inherited Items[index] as TVertex2D_;
end;

procedure TVertex2DList_.SetItems(Index: integer; const Value: TVertex2D_);
begin
  inherited Items[index] := Value;
end;

procedure TSegment2D_.Assign(Source: TCore_Persistent);
begin
  if Source is TSegment2D_ then
    begin
      FVertex1 := TSegment2D_(Source).FVertex1;
      FVertex2 := TSegment2D_(Source).FVertex2;
    end
  else
      inherited Assign(Source);
end;

procedure TSegment2D_.CalculateMetrics;
var
  R: Double;
begin
  if not assigned(FVertex1) or not assigned(FVertex2) then
    begin
      FCenter := cZero2D;
      FNormal := cZero2D;
      FSquaredEncroachRadius := 0;
    end
  else
    begin
      FCenter := MidPoint2D(FVertex1.FPoint, FVertex2.FPoint);
      R := Dist2D(FVertex1.FPoint, FCenter);
      FSquaredEncroachRadius := Sqr(R * 1.1);
      FNormal := NormalFrom2Points_(FVertex1.FPoint, FVertex2.FPoint);
    end;
  FValidMetrics := true;
end;

constructor TSegment2D_.CreateWithVertices(AVertex1, AVertex2: TVertex2D_);
begin
  inherited Create;
  FVertex1 := AVertex1;
  FVertex2 := AVertex2;
end;

function TSegment2D_.GetCenter: TPoing2D_;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FCenter;
end;

function TSegment2D_.GetNormal: TPoing2D_;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FNormal;
end;

function TSegment2D_.GetSquaredEncroachRadius: Double;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FSquaredEncroachRadius;
end;

function TSegment2D_.IntersectWith(ASegment: TSegment2D_): TVertex2D_;
var
  R: TPoing2D_;
  PosP, PosQ: Double;
begin
  Result := nil;
  if IntersectLines2D(
    FVertex1.FPoint, FVertex2.FPoint,
    ASegment.Vertex1.FPoint, ASegment.Vertex2.FPoint,
    R, PosP, PosQ) then
    begin
      if (PosP > 0) and (PosP < 1) and (PosQ > 0) and (PosQ < 1) then
          Result := TTriVertex2D_.CreateWithCoords(R.X, R.Y);
    end;
end;

procedure TSegment2D_.Invalidate;
begin
  FValidMetrics := false;
end;

function TSegment2D_.IsVertexOnSegment(AVertex: TVertex2D_; APrecisionSqr: Double): boolean;
begin
  Result := PointToLineDist2DSqr(AVertex.FPoint, FVertex1.FPoint, FVertex2.FPoint) <= APrecisionSqr;
end;

function TSegment2D_.PointEncroaches(const P: TPoing2D_): boolean;
var
  C: TPoing2D_;
begin
  C := GetCenter;
  Result := SquaredDist2D(C, P) < FSquaredEncroachRadius;
end;

procedure TSegment2D_.ReplaceVertex(OldVertex, NewVertex: TVertex2D_);
begin
  if FVertex1 = OldVertex then
      SetVertex1(NewVertex);
  if FVertex2 = OldVertex then
      SetVertex2(NewVertex);
end;

procedure TSegment2D_.SetVertex1(const Value: TVertex2D_);
begin
  FVertex1 := Value;
  FValidMetrics := false;
end;

procedure TSegment2D_.SetVertex2(const Value: TVertex2D_);
begin
  FVertex2 := Value;
  FValidMetrics := false;
end;

function TSegment2DList_.GetItems(Index: integer): TSegment2D_;
begin
  Result := inherited Items[index] as TSegment2D_;
end;

function TTriangle2D_.AngleCosine(Index: integer): Double;
var
  D1, D2: TPoing2D_;
begin
  Result := 0;
  if not(assigned(FVertices[0]) and assigned(FVertices[1]) and assigned(FVertices[2])) then
      exit;
  D1 := Delta2D(Vertices[Index].FPoint, Vertices[Index + 1].FPoint);
  D2 := Delta2D(Vertices[Index].FPoint, Vertices[Index + 2].FPoint);
  NormalizeVector2D(D1);
  NormalizeVector2D(D2);
  Result := DotProduct2D(D1, D2);
end;

function TTriangle2D_.Area: Double;
var
  Pa, Pb, Pc: PPoing2D_;
begin
  if assigned(FVertices[0]) and assigned(FVertices[1]) and assigned(FVertices[2]) then
    begin
      Pa := FVertices[0].Point;
      Pb := FVertices[1].Point;
      Pc := FVertices[2].Point;
      Result := CrossProduct2D(Delta2D(Pa^, Pb^), Delta2D(Pa^, Pc^)) * 0.5;
    end
  else
      Result := 0;
end;

procedure TTriangle2D_.CalculateMetrics;
var
  Pa, Pb, Pc: PPoing2D_;
begin
  if assigned(FVertices[0]) and assigned(FVertices[1]) and assigned(FVertices[2]) then
    begin
      Pa := FVertices[0].Point;
      Pb := FVertices[1].Point;
      Pc := FVertices[2].Point;
      FCenter.X := (Pa^.X + Pb^.X + Pc^.X) * cOneThird;
      FCenter.Y := (Pa^.Y + Pb^.Y + Pc^.Y) * cOneThird;
      FNormals[0] := NormalFrom2Points_(Pa^, Pb^);
      FNormals[1] := NormalFrom2Points_(Pb^, Pc^);
      FNormals[2] := NormalFrom2Points_(Pc^, Pa^);
    end;
  FValidMetrics := true;
end;

constructor TTriangle2D_.Create;
begin
  inherited Create;
  FRegionIndex := -1;
end;

function TTriangle2D_.EdgeFromCenterTowardsPoint(const APoint: TPoing2D_): integer;
var
  i: integer;
  C, Delta: TPoing2D_;
  CP1, CP2: Double;
begin
  Result := -1;
  if not(assigned(FVertices[0]) and assigned(FVertices[1]) and assigned(FVertices[2])) then
      exit;
  C := GetCenter;
  Delta := Delta2D(C, APoint);
  CP2 := CrossProduct2D(Delta2D(C, Vertices[0].FPoint), Delta);
  for i := 0 to 2 do
    begin
      CP1 := CP2;
      CP2 := CrossProduct2D(Delta2D(C, Vertices[i + 1].FPoint), Delta);
      if (CP1 >= 0) and (CP2 < 0) then
        begin
          Result := i;
          exit;
        end;
    end;
end;

function TTriangle2D_.GetCenter: TPoing2D_;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FCenter;
end;

function TTriangle2D_.GetNeighbours(Index: integer): TTriangle2D_;
begin
  Result := FNeighbours[Index mod 3];
end;

function TTriangle2D_.GetSegments(Index: integer): TSegment2D_;
begin
  Result := nil;
end;

function TTriangle2D_.GetVertices(Index: integer): TVertex2D_;
begin
  Result := FVertices[Index mod 3];
end;

function TTriangle2D_.HitTest(const APoint: TPoing2D_): THitTestTriangle_;
var
  i, Res: integer;
  P: array [0 .. 2] of PPoing2D_;
  Tol, TolSqr, TolOut, Dist: Double;
begin
  Result := httNone;

  if not assigned(FMesh) then
      exit;
  if not(assigned(FVertices[0]) and assigned(FVertices[1]) and assigned(FVertices[2])) then
      exit;

  if not FValidMetrics then
      CalculateMetrics;
  Tol := FMesh.FPrecision;
  TolSqr := FMesh.FPrecisionSqr;
  TolOut := Tol * 1E-3;

  P[0] := FVertices[0].Point;
  P[1] := FVertices[1].Point;
  P[2] := FVertices[2].Point;

  for i := 0 to 2 do
    begin
      Dist := AboveBelowDist2D_(P[i]^, FNormals[i], APoint);
      if Dist > TolOut then
          exit;

      if abs(Dist) <= Tol then
        begin
          if SquaredDist2D(P[i]^, APoint) < TolSqr then
            begin
              case i of
                0: Result := httVtx0;
                1: Result := httVtx1;
                2: Result := httVtx2;
              end;
              exit;
            end;
          if SquaredDist2D(P[(i + 1) mod 3]^, APoint) < TolSqr then
            begin
              case i of
                0: Result := httVtx1;
                1: Result := httVtx2;
                2: Result := httVtx0;
              end;
              exit;
            end;
          Res := BetweenPointsTest2D_(P[i]^, P[(i + 1) mod 3]^, APoint);
          if Res = 0 then
            begin
              if Dist <= 0 then
                begin
                  case i of
                    0: Result := httEdge0;
                    1: Result := httEdge1;
                    2: Result := httEdge2;
                  end;
                end
              else
                begin
                  case i of
                    0: Result := httClose0;
                    1: Result := httClose1;
                    2: Result := httClose2;
                  end;
                end;
              exit;
            end;
        end;
    end;

  Result := httBody;
end;

procedure TTriangle2D_.HookupNeighbours(TriangleA, TriangleB, TriangleC: TTriangle2D_);
begin
  FNeighbours[0] := TriangleA;
  FNeighbours[1] := TriangleB;
  FNeighbours[2] := TriangleC;
end;

procedure TTriangle2D_.HookupVertices(VertexA, VertexB, VertexC: TVertex2D_);
begin
  SetVertices(0, VertexA);
  SetVertices(1, VertexB);
  SetVertices(2, VertexC);
end;

procedure TTriangle2D_.Invalidate;
begin
  FValidMetrics := false;
end;

procedure TTriangle2D_.InvalidateSegments;
var
  i: integer;
  S: TSegment2D_;
begin
  for i := 0 to 2 do
    begin
      S := Segments[i];
      if assigned(S) then
          S.Invalidate;
    end;
end;

function TTriangle2D_.NeighbourIndex(ATriangle: TTriangle2D_): integer;
var
  i: integer;
begin
  Result := -1;
  for i := 0 to 2 do
    if FNeighbours[i] = ATriangle then
      begin
        Result := i;
        exit;
      end;
end;

procedure TTriangle2D_.ReplaceNeighbour(OldNeighbour, NewNeighbour: TTriangle2D_);
var
  Idx: integer;
begin
  Idx := NeighbourIndex(OldNeighbour);
  if Idx >= 0 then
      FNeighbours[Idx] := NewNeighbour;
end;

function TTriangle2D_.SegmentIndex(ASegment: TSegment2D_): integer;
var
  i: integer;
begin
  for i := 0 to 2 do
    if Segments[i] = ASegment then
      begin
        Result := i;
        exit;
      end;
  Result := -1;
end;

procedure TTriangle2D_.SetNeighbours(Index: integer; const Value: TTriangle2D_);
begin
  FNeighbours[Index mod 3] := Value;
end;

procedure TTriangle2D_.SetSegments(Index: integer; const Value: TSegment2D_);
begin
end;

procedure TTriangle2D_.SetVertices(Index: integer; const Value: TVertex2D_);
var
  Idx: integer;
begin
  Idx := Index mod 3;
  if FVertices[Idx] <> Value then
    begin
      if assigned(Value) then
          Value.Triangle := Self;
      FVertices[Idx] := Value;
      FValidMetrics := false;
      InvalidateSegments;
    end;
end;

function TTriangle2D_.SmallestAngleCosine: Double;
var
  i: integer;
  D: array [0 .. 2] of TPoing2D_;
  ACos: Double;
begin
  Result := 0;
  if not(assigned(FVertices[0]) and assigned(FVertices[1]) and assigned(FVertices[2])) then
      exit;
  for i := 0 to 2 do
    begin
      D[i] := Delta2D(Vertices[i].FPoint, Vertices[i + 1].FPoint);
      NormalizeVector2D(D[i]);
    end;
  for i := 0 to 2 do
    begin
      ACos := abs(DotProduct2D(D[i], D[(i + 1) mod 3]));
      if ACos > Result then
          Result := ACos;
    end;
  if Result > 1 then
      Result := 1;
end;

function TTriangle2D_.SquaredLongestEdgeLength: Double;
var
  i: integer;
  L: Double;
begin
  Result := 0;
  for i := 0 to 2 do
    begin
      L := SquaredDist2D(Vertices[i].FPoint, Vertices[i + 1].FPoint);
      if L > Result then
          Result := L;
    end;
end;

function TTriangle2D_.VertexIndex(AVertex: TVertex2D_): integer;
var
  i: integer;
begin
  for i := 0 to 2 do
    if FVertices[i] = AVertex then
      begin
        Result := i;
        exit;
      end;
  Result := -1;
end;

function TTriangle2DList_.GetItems(Index: integer): TTriangle2D_;
begin
  Result := inherited Items[index] as TTriangle2D_;
end;

procedure TTriangleGroup2D_.AddTriangleAndEdge(ATriangle: TTriangle2D_; AEdge: integer);
begin
  if FCount >= FCapacity then
    begin
      FCapacity := FCount * 3 div 2 + 4;
      SetLength(FTriangles, FCapacity);
      SetLength(FEdges, FCapacity);
    end;
  FTriangles[FCount] := ATriangle;
  FEdges[FCount] := AEdge mod 3;
  inc(FCount);
end;

procedure TTriangleGroup2D_.Clear;
begin
  FCount := 0;
end;

procedure TTriangleGroup2D_.Delete(AIndex: integer);
var
  i: integer;
begin
  if (AIndex < 0) or (AIndex >= FCount) then
      exit;
  for i := AIndex to FCount - 2 do
    begin
      FTriangles[i] := FTriangles[i + 1];
      FEdges[i] := FEdges[i + 1];
    end;
  dec(FCount);
end;

procedure TTriangleGroup2D_.Exchange(Index1, Index2: integer);
var
  T: TTriangle2D_;
  E: integer;
begin
  if (Index1 < 0) or (Index1 >= FCount) or (Index2 < 0) or (Index2 >= FCount) then
      exit;
  T := FTriangles[Index1];
  FTriangles[Index1] := FTriangles[Index2];
  FTriangles[Index2] := T;
  E := FEdges[Index1];
  FEdges[Index1] := FEdges[Index2];
  FEdges[Index2] := E;
end;

function TTriangleGroup2D_.GetEdges(Index: integer): integer;
begin
  if FCount = 0 then
      Result := 0
  else
      Result := FEdges[Index mod FCount];
end;

function TTriangleGroup2D_.GetTriangles(Index: integer): TTriangle2D_;
begin
  if FCount = 0 then
      Result := nil
  else
      Result := FTriangles[Index mod FCount];
end;

procedure TTriangleGroup2D_.InsertTriangleAndEdge(AIndex: integer; ATriangle: TTriangle2D_; AEdge: integer);
var
  i: integer;
begin
  if (AIndex < 0) or (AIndex > FCount) then
      exit;
  if FCount >= FCapacity then
    begin
      FCapacity := FCount * 3 div 2 + 4;
      SetLength(FTriangles, FCapacity);
      SetLength(FEdges, FCapacity);
    end;
  for i := FCount downto AIndex + 1 do
    begin
      FTriangles[i] := FTriangles[i - 1];
      FEdges[i] := FEdges[i - 1];
    end;
  FTriangles[AIndex] := ATriangle;
  FEdges[AIndex] := AEdge mod 3;
  inc(FCount);
end;

procedure TTriangleGroup2D_.SetEdges(Index: integer; const Value: integer);
begin
  if FCount = 0 then
      exit;
  FEdges[Index mod FCount] := Value;
end;

procedure TTriangleFan2D_.BuildTriangleFan(ABase: TTriangle2D_);
var
  Triangle: TTriangle2D_;
  Idx: integer;
begin
  FCount := 0;
  if not assigned(ABase) then
      exit;
  Triangle := ABase;
  repeat
    Idx := Triangle.VertexIndex(FCenter);
    if Idx < 0 then
        RaiseInfo(sTriangleVertexHookupError);
    AddTriangleAndEdge(Triangle, Idx);
    Triangle := Triangle.Neighbours[Idx + 2];
  until (Triangle = ABase) or (Triangle = nil);
  if Triangle = nil then
    begin
      Idx := ABase.VertexIndex(FCenter);
      Triangle := ABase.Neighbours[Idx];
      while Triangle <> nil do
        begin
          Idx := Triangle.VertexIndex(FCenter);
          if Idx < 0 then
              break;
          InsertTriangleAndEdge(0, Triangle, Idx);
          Triangle := Triangle.Neighbours[Idx];
        end;
    end;
end;

procedure TTriangleFan2D_.Clear;
begin
  inherited Clear;
  FCenter := nil;
end;

function TTriangleFan2D_.GetVertices(Index: integer): TVertex2D_;
var
  Idx: integer;
begin
  if FCount = 0 then
    begin
      Result := nil;
      exit;
    end;
  Idx := Index mod Count;
  Result := FTriangles[Idx].Vertices[FEdges[Idx] + 1];
end;

procedure TTriangleFan2D_.MoveToVertexAt(AIndex: integer);
var
  Vertex: TVertex2D_;
  Base: TTriangle2D_;
begin
  if FCount = 0 then
      exit;
  Vertex := Vertices[AIndex];
  Base := FTriangles[AIndex];
  FCenter := Vertex;
  BuildTriangleFan(Base);
end;

procedure TTriangleFan2D_.SetCenter(const Value: TVertex2D_);
var
  Base: TTriangle2D_;
begin
  FCenter := Value;
  if not assigned(Value) then
      exit;
  Base := Value.Triangle;
  if not assigned(Base) then
      RaiseInfo(sNoTriangleForVertex);
  BuildTriangleFan(Base);
end;

function TTriangleFan2D_.TriangleIdxInDirection(const APoint: TPoing2D_): integer;
var
  CP1, CP2: Double;
  DeltaVP: TPoing2D_;
begin
  Result := -1;
  if FCount = 0 then
      exit;
  Result := 0;
  DeltaVP := Delta2D(FCenter.FPoint, APoint);
  CP2 := CrossProduct2D(Delta2D(FCenter.FPoint, FTriangles[0].Vertices[FEdges[0] + 1].FPoint), DeltaVP);
  repeat
    CP1 := CP2;
    CP2 := CrossProduct2D(Delta2D(FCenter.FPoint, FTriangles[Result].Vertices[FEdges[Result] + 2].FPoint), DeltaVP);
    if (CP1 >= 0) and (CP2 < 0) then
        exit;
    inc(Result);
  until Result = FCount;
  Result := -1;
end;

function TTriangleFan2D_.TriangleInDirection(const APoint: TPoing2D_): TTriangle2D_;
var
  Idx: integer;
begin
  Idx := TriangleIdxInDirection(APoint);
  if Idx < 0 then
      Result := nil
  else
      Result := FTriangles[Idx];
end;

function TTriangleFan2D_.VertexIndex(AVertex: TVertex2D_): integer;
var
  i: integer;
begin
  for i := 0 to Count - 1 do
    if GetVertices(i) = AVertex then
      begin
        Result := i;
        exit;
      end;
  Result := -1;
end;

function TTriangleChain2D_.BuildChain(AVertex1, AVertex2: TVertex2D_; var ASearchFan: TTriangleFan2D_): boolean;
var
  Idx, Edge: integer;
  Fan: TTriangleFan2D_;
  Triangle, Previous: TTriangle2D_;
  Vertex: TVertex2D_;
  Delta12: TPoing2D_;
begin
  Result := false;
  FVertex1 := AVertex1;
  FVertex2 := AVertex2;
  Clear;
  if not assigned(FVertex1) or not assigned(FVertex2) then
      exit;
  if FVertex1 = FVertex2 then
    begin
      Result := true;
      exit;
    end;

  if assigned(ASearchFan) then
      Fan := ASearchFan
  else
      Fan := TTriangleFan2D_.Create;
  try
    Fan.Center := FVertex1;
    Idx := Fan.VertexIndex(FVertex2);
    if Idx >= 0 then
      begin
        AddTriangleAndEdge(Fan.Triangles[Idx], Fan.OutwardEdges[Idx] + 1);
        Result := true;
        exit;
      end;

    Idx := Fan.TriangleIdxInDirection(FVertex2.FPoint);
    if Idx < 0 then
        exit;

    Delta12 := Delta2D(FVertex1.FPoint, FVertex2.FPoint);

    Triangle := Fan.Triangles[Idx];
    Edge := (Fan.OutwardEdges[Idx] + 1) mod 3;
    AddTriangleAndEdge(Triangle, Edge);

    repeat
      Previous := Triangle;
      Triangle := Previous.Neighbours[Edge];
      if not assigned(Triangle) then
          exit;

      Edge := Triangle.NeighbourIndex(Previous);
      if Edge < 0 then
          exit;

      Vertex := Triangle.Vertices[Edge + 2];
      if Vertex = FVertex2 then
        begin
          AddTriangleAndEdge(Triangle, Edge + 2);
          Result := true;
          exit;
        end;

      if CrossProduct2D(Delta12, Delta2D(FVertex1.FPoint, Vertex.FPoint)) < 0 then
          Edge := Edge + 2
      else
          Edge := Edge + 1;

      AddTriangleAndEdge(Triangle, Edge);
    until false;
  finally
    if Fan <> ASearchFan then
        DisposeObject(Fan);
  end;
end;

function TTriMesh2D_.AbsoluteArea: Double;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to Triangles.Count - 1 do
      Result := Result + abs(Triangles[i].Area);
end;

function TTriMesh2D_.BoundingBox(var AMin, AMax: TPoing2D_): boolean;
var
  i: integer;
  P: PPoing2D_;
begin
  if FVertices.Count > 0 then
    begin
      AMin := FVertices[0].Point^;
      AMax := FVertices[0].Point^;
      for i := 1 to FVertices.Count - 1 do
        begin
          P := FVertices[i].Point;
          if P^.X < AMin.X then
              AMin.X := P^.X;
          if P^.X > AMax.X then
              AMax.X := P^.X;
          if P^.Y < AMin.Y then
              AMin.Y := P^.Y;
          if P^.Y > AMax.Y then
              AMax.Y := P^.Y;
        end;
      Result := true;
    end
  else
    begin
      AMin := cZero2D;
      AMax := cZero2D;
      Result := false;
    end;
end;

procedure TTriMesh2D_.Clear;
begin
  FVertices.Clear;
  FTriangles.Clear;
  FSegments.Clear;
  InitializeInfo;
end;

procedure TTriMesh2D_.ConvexHull;
var
  ch: TConvexHull_;
begin
  ch := TConvexHull_.Create;
  ch.MakeConvexHull(Self);
  DisposeObject(ch);
end;

constructor TTriMesh2D_.Create;
begin
  inherited Create;
  FVertices := TVertex2DList_.Create(true);
  FTriangles := TTriangle2DList_.Create(true);
  FSegments := TSegment2DList_.Create(true);
  SetPrecision(cDefaultTriangulationPrecision);
end;

destructor TTriMesh2D_.Destroy;
begin
  DisposeObject(FVertices);
  FVertices := nil;
  DisposeObject(FTriangles);
  FTriangles := nil;
  DisposeObject(FSegments);
  FSegments := nil;
  inherited Destroy;
end;

class function TTriMesh2D_.GetSegmentClass: TSegment2DClass_;
begin
  Result := TSegment2D_;
end;

class function TTriMesh2D_.GetTriangleClass: TTriangle2DClass_;
begin
  Result := TTriangle2D_;
end;

class function TTriMesh2D_.GetVertexClass: TVertex2DClass_;
begin
  Result := TTriVertex2D_;
end;

procedure TTriMesh2D_.InitializeInfo;
begin
  FSearchSteps := 0;
end;

function TTriMesh2D_.LocateClosestVertex(const APoint: TPoing2D_; AFan: TTriangleFan2D_): TVertex2D_;
var
  i, BestIndex: integer;
  Fan: TTriangleFan2D_;
  IsClosest: boolean;
  CenterDist, FanDist, BestDist: Double;
begin
  Result := nil;
  BestDist := 0;
  BestIndex := 0;
  if FTriangles.Count = 0 then
      exit;

  if assigned(AFan) then
      Fan := AFan
  else
      Fan := TTriangleFan2D_.Create;
  if Fan.Center = nil then
    begin
      if not assigned(FTriangles[0].Vertices[0]) then
        begin
          if Fan <> AFan then
              DisposeObject(Fan);
          exit;
        end;
      Fan.Center := FTriangles[0].Vertices[0];
    end;

  repeat
    IsClosest := true;
    inc(FSearchSteps);
    CenterDist := TaxicabDist2D(Fan.Center.Point^, APoint);
    for i := 0 to Fan.Count - 1 do
      begin
        FanDist := TaxicabDist2D(Fan.Vertices[i].Point^, APoint);
        if FanDist < CenterDist then
            IsClosest := false;
        if (i = 0) or (FanDist < BestDist) then
          begin
            BestDist := FanDist;
            BestIndex := i;
          end;
      end;
    if not IsClosest then
        Fan.MoveToVertexAt(BestIndex);
  until IsClosest;

  Result := Fan.Center;

  if Fan <> AFan then
      DisposeObject(Fan);
end;

function TTriMesh2D_.NewSegment: TSegment2D_;
begin
  Result := GetSegmentClass.Create;
end;

function TTriMesh2D_.NewTriangle: TTriangle2D_;
begin
  Result := GetTriangleClass.Create;
  Result.FMesh := Self;
end;

function TTriMesh2D_.NewVertex: TVertex2D_;
begin
  Result := GetVertexClass.Create;
end;

procedure TTriMesh2D_.OptimizeForFEM(AVertices: TVertex2DList_);
var
  i, Idx, IdxSeed, IdxLowest: integer;
  SL: TSortedList;
  Seed, Connected: TTriangle2D_;
  ConnectedIdx: array [0 .. 2] of integer;
  V: TVertex2D_;

  procedure MoveForward;
  var
    i: integer;
  begin
    IdxSeed := FTriangles.IndexOf(Seed);
    FTriangles.Exchange(Idx, IdxSeed);
    inc(Idx);
    for i := 0 to 2 do
      begin
        V := Seed.Vertices[i];
        if assigned(V) and (AVertices.IndexOf(V) < 0) then
            AVertices.Add(V);
      end;
  end;

begin
  AVertices.Clear;
  SL := TSortedList.Create(false);
  try
    SL.OnCompare := TriangleCompareLeft;
    for i := 0 to FTriangles.Count - 1 do
        SL.Add(FTriangles[i]);
    Idx := 0;
    Seed := nil;
    while SL.Count > 0 do
      begin
        if not assigned(Seed) then
          begin
            Seed := TTriangle2D_(SL[0]);
            SL.Delete(0);
            MoveForward;
          end;

        IdxLowest := FTriangles.Count;
        for i := 0 to 2 do
            ConnectedIdx[i] := SL.IndexOf(Seed.Neighbours[i]);
        for i := 0 to 2 do
          if (ConnectedIdx[i] >= 0) and (ConnectedIdx[i] < IdxLowest) then
              IdxLowest := ConnectedIdx[i];

        if IdxLowest < FTriangles.Count then
            Connected := TTriangle2D_(SL[IdxLowest])
        else
            Connected := nil;

        if assigned(Connected) then
          begin
            Seed := Connected;
            SL.Delete(IdxLowest);
            MoveForward;
          end
        else
            Seed := nil;
      end;
  finally
    DisposeObject(SL);
  end;
end;

procedure TTriMesh2D_.RemoveNonSegments;
var
  i: integer;
  S: TSegment2D_;
begin
  for i := FSegments.Count - 1 downto 0 do
    begin
      S := FSegments[i];
      if not assigned(S.Vertex1) or not assigned(S.Vertex2) or (S.Vertex1 = S.Vertex2) then
          FSegments.Delete(i);
    end;
end;

procedure TTriMesh2D_.SetPrecision(const Value: Double);
begin
  if FPrecision <> Value then
    begin
      FPrecision := Value;
      FPrecisionSqr := Sqr(FPrecision);
    end;
end;

function TTriMesh2D_.SignedArea: Double;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to Triangles.Count - 1 do
      Result := Result + Triangles[i].Area;
end;

function TTriMesh2D_.TriangleCompareLeft(Item1, Item2: TCore_Object; Info: pointer): integer;
var
  T1, T2: TTriangle2D_;
  D1, D2: Double;
begin
  T1 := TTriangle2D_(Item1);
  T2 := TTriangle2D_(Item2);
  D1 := T1.Center.X;
  D2 := T2.Center.X;
  if D1 < D2 then
      Result := -1
  else if D1 > D2 then
      Result := 1
  else
      Result := 0;
end;

type
  TMeshAccess = class(TTriMesh2D_)
  end;

procedure TConvexHull_.AddSegment(Idx1, Idx2: integer);
var
  S: TSegment2D_;
begin
  S := TMeshAccess(FMesh).NewSegment;
  S.Vertex1 := FMesh.Vertices[Idx1];
  S.Vertex2 := FMesh.Vertices[Idx2];
  FMesh.Segments.Add(S);
end;

procedure TConvexHull_.AddVertexToHull(AVertex: TVertex2D_);
var
  i, Idx, Count, Safety: integer;
  S, S1, S2: TSegment2D_;
  IdxFirst, IdxLast: integer;

  procedure DeleteSegmentRange(AStart, ACount: integer);
  begin
    while ACount > 0 do
      begin
        if AStart < FMesh.Segments.Count then
            FMesh.Segments.Delete(AStart)
        else
            FMesh.Segments.Delete(0);
        dec(ACount);
      end;
  end;

begin
  Count := FMesh.Segments.Count;
  IdxFirst := -1;
  IdxLast := -1;

  for i := 0 to Count - 1 do
    begin
      S := FMesh.Segments[i];
      if SegmentViolated(S, AVertex) then
        begin
          IdxFirst := i;
          if i = 0 then
            begin
              Idx := Count - 1;
              Safety := Count;
              S := FMesh.Segments[Idx];
              while SegmentViolated(S, AVertex) and (Safety > 0) do
                begin
                  dec(Safety);
                  dec(Idx);
                  if Idx < 0 then
                      Idx := Count - 1;
                  S := FMesh.Segments[Idx];
                end;
              IdxFirst := (Idx + 1) mod Count;
            end;
          Idx := i + 1;
          Safety := Count;
          S := FMesh.Segments[Idx mod Count];
          while SegmentViolated(S, AVertex) and (Safety > 0) do
            begin
              dec(Safety);
              inc(Idx);
              S := FMesh.Segments[Idx mod Count];
            end;
          IdxLast := Idx - 1;
          if IdxLast < IdxFirst then
              inc(IdxLast, Count);
          break;
        end;
    end;

  if IdxFirst = -1 then
      exit;

  if IdxFirst = IdxLast then
    begin
      S1 := FMesh.Segments[IdxFirst];
      S2 := TMeshAccess(FMesh).NewSegment;
      S2.Vertex1 := AVertex;
      S2.Vertex2 := S1.Vertex2;
      S1.Vertex2 := AVertex;
      FMesh.Segments.Insert(IdxFirst + 1, S2);
    end
  else
    begin
      S1 := FMesh.Segments[IdxFirst];
      S2 := FMesh.Segments[IdxLast mod Count];
      S1.Vertex2 := AVertex;
      S2.Vertex1 := AVertex;
      Count := IdxLast - IdxFirst - 1;
      if Count > 0 then
          DeleteSegmentRange(IdxFirst + 1, Count);
    end;
end;

function TConvexHull_.IsLeftOfLine(const V1, V2, AVertex: TVertex2D_): boolean;
begin
  Result := CrossProduct2D(Delta2D(V1.Point^, AVertex.Point^), Delta2D(V1.Point^, V2.Point^)) > 0;
end;

procedure TConvexHull_.MakeConvexHull(AMesh: TTriMesh2D_);
var
  i: integer;
  Cross: Double;
begin
  if not assigned(AMesh) then
      exit;
  FMesh := AMesh;

  FMesh.Segments.Clear;

  if FMesh.Vertices.Count < 3 then
      exit;

  Cross := CrossProduct2D(
    Delta2D(FMesh.Vertices[0].Point^, FMesh.Vertices[1].Point^),
    Delta2D(FMesh.Vertices[0].Point^, FMesh.Vertices[2].Point^));
  if Cross = 0 then
      RaiseInfo(sCollinearHull);

  if Cross > 0 then
    begin
      AddSegment(0, 1);
      AddSegment(1, 2);
      AddSegment(2, 0);
    end
  else
    begin
      AddSegment(0, 2);
      AddSegment(2, 1);
      AddSegment(1, 0);
    end;

  for i := 3 to FMesh.Vertices.Count - 1 do
      AddVertexToHull(FMesh.Vertices[i]);
end;

function TConvexHull_.SegmentViolated(ASegment: TSegment2D_; AVertex: TVertex2D_): boolean;
begin
  Result := not IsLeftOfLine(ASegment.Vertex1, ASegment.Vertex2, AVertex);
end;

procedure TGraph2D_.Clear;
begin
  FVertices.Clear;
  FSegments.Clear;
end;

constructor TGraph2D_.Create;
begin
  inherited Create;
  FVertices := TVertex2DList_.Create(true);
  FSegments := TSegment2DList_.Create(true);
end;

destructor TGraph2D_.Destroy;
begin
  DisposeObject(FSegments);
  FSegments := nil;
  DisposeObject(FVertices);
  FVertices := nil;
  inherited Destroy;
end;

procedure TGraph2D_.ReplaceVertex(OldVertex, NewVertex: TVertex2D_);
var
  i: integer;
begin
  for i := 0 to Segments.Count - 1 do
      Segments[i].ReplaceVertex(OldVertex, NewVertex);
end;

function TSegmentTriangle2D_.GetSegments(Index: integer): TSegment2D_;
begin
  Result := FSegments[Index mod 3];
end;

procedure TSegmentTriangle2D_.SetSegments(Index: integer; const Value: TSegment2D_);
var
  Idx: integer;
begin
  Idx := Index mod 3;
  if FSegments[Idx] <> Value then
    begin
      FSegments[Idx] := Value;
      Invalidate;
    end;
end;

function TMeshRegionList_.GetItems(Index: integer): TMeshRegion_;
begin
  Result := inherited Items[index] as TMeshRegion_;
end;

procedure TTriangulationMesh2D_.AddGraph(AGraph: TGraph2D_);
var
  i, Idx, FirstVtx: integer;
  V: TVertex2D_;
  S: TSegment2D_;
begin
  FirstVtx := Vertices.Count;

  for i := 0 to AGraph.Vertices.Count - 1 do
    begin
      V := NewVertex;
      V.Assign(AGraph.Vertices[i]);
      Vertices.Add(V);
    end;

  for i := 0 to AGraph.Segments.Count - 1 do
    begin
      S := NewSegment;
      S.Assign(AGraph.Segments[i]);
      Idx := AGraph.Vertices.IndexOf(S.Vertex1);
      if Idx >= 0 then
          S.Vertex1 := Vertices[FirstVtx + Idx];
      Idx := AGraph.Vertices.IndexOf(S.Vertex2);
      if Idx >= 0 then
          S.Vertex2 := Vertices[FirstVtx + Idx];
      Segments.Add(S);
    end;
end;

function TTriangulationMesh2D_.AddSegmentToTriangulation(ASegment: TSegment2D_): boolean;
var
  i, j, E1, E2: integer;
  Triangle, T1, T2: TTriangle2D_;
  CrossSegment: TSegment2D_;
  Vertex, V1, V2: TVertex2D_;

  procedure SplitAndAddSegment(AVertex: TVertex2D_);
  var
    NewS: TSegment2D_;
  begin
    NewS := TSegment2D_.Create;
    NewS.Vertex1 := AVertex;
    NewS.Vertex2 := ASegment.Vertex2;
    ASegment.Vertex2 := AVertex;
    Segments.Add(NewS);
  end;

begin
  Result := FSegmentChain.BuildChain(ASegment.Vertex1, ASegment.Vertex2, FSearchFan);
  if not Result then
      exit;

  for i := 0 to FSegmentChain.Count - 2 do
    begin
      Triangle := FSegmentChain.Triangles[i];
      V1 := Triangle.Vertices[FSegmentChain.Edges[i]];
      V2 := Triangle.Vertices[FSegmentChain.Edges[i] + 1];
      if ASegment.IsVertexOnSegment(V1, FPrecisionSqr) then
        begin
          SplitAndAddSegment(V1);
          Result := false;
          exit;
        end;
      if ASegment.IsVertexOnSegment(V2, FPrecisionSqr) then
        begin
          SplitAndAddSegment(V2);
          Result := false;
          exit;
        end;
    end;

  for i := 0 to FSegmentChain.Count - 2 do
    begin
      Triangle := FSegmentChain.Triangles[i];
      CrossSegment := Triangle.Segments[FSegmentChain.Edges[i]];
      if assigned(CrossSegment) then
        begin
          Vertex := ASegment.IntersectWith(CrossSegment);
          if not assigned(Vertex) then
              RaiseInfo(sCrossSegmentIntersectionError);
          Vertices.Add(Vertex);
          AddVertexToTriangulation(Vertex, nil);
          SplitAndAddSegment(Vertex);
          Result := false;
          exit;
        end;
    end;

  if FSegmentChain.Count > 1 then
      ReduceSegmentChain(FSegmentChain, FRemovals);

  if FSegmentChain.Count = 1 then
    begin
      T1 := FSegmentChain.Triangles[0];
      E1 := (FSegmentChain.Edges[0] + 2) mod 3;
      T2 := T1.Neighbours[E1];
      if assigned(T2) then
        begin
          E2 := T2.NeighbourIndex(T1);
          if E2 >= 0 then
            begin
              T1.Segments[E1] := ASegment;
              T2.Segments[E2] := ASegment;
              DoExecutionStep('Add Segment');
            end;
        end;
    end;

  for i := 0 to FRemovals.Count - 1 do
    for j := 0 to 2 do
        CheckTriangleWithEdge(FRemovals[i], j, nil);
  FRemovals.Clear;
end;

function TTriangulationMesh2D_.AddVertexToTriangulation(AVertex: TVertex2D_; Updates: TTriangle2DList_): boolean;
var
  Triangle: TTriangle2D_;
  OldVertex: TVertex2D_;
  Status: THitTestTriangle_;
begin
  Triangle := nil;
  Result := true;
  Status := HitTestTriangles(AVertex.Point^, Triangle, true);
  case Status of
    httNone:
      begin
        Result := false;
        exit;
      end;
    httBody: SplitTriangleBody(Triangle, AVertex, Updates);
    httVtx0 .. httVtx2:
      begin
        DoExecutionStep(PFormat('Vertex %d skipped (too close to another one)', [Vertices.IndexOf(AVertex)]));
        inc(FVertexSkipCount);
        case Status of
          httVtx0: OldVertex := Triangle.Vertices[0];
          httVtx1: OldVertex := Triangle.Vertices[1];
          httVtx2: OldVertex := Triangle.Vertices[2];
          else
              OldVertex := nil;
        end;
        if assigned(OldVertex) then
            ReplaceVertexInSegments(AVertex, OldVertex);
        Result := false;
      end;
    httEdge0: SplitTriangleEdge(Triangle, 0, AVertex, Updates);
    httEdge1: SplitTriangleEdge(Triangle, 1, AVertex, Updates);
    httEdge2: SplitTriangleEdge(Triangle, 2, AVertex, Updates);
  end;
end;

function TTriangulationMesh2D_.BruteForceHitTestTriangles(
  const APoint: TPoing2D_; var ATriangle: TTriangle2D_): THitTestTriangle_;
var
  i: integer;
begin
  Result := httNone;
  ATriangle := nil;
  for i := 0 to Triangles.Count - 1 do
    begin
      Result := Triangles[i].HitTest(APoint);
      if not(Result in [httNone, httClose0, httClose1, httClose2]) then
        begin
          ATriangle := Triangles[i];
          exit;
        end;
    end;
end;

function TTriangulationMesh2D_.BuildTriangleFan(AList: TTriangle2DList_; AVertex: TVertex2D_): boolean;

  procedure FindRecursive(ABase: TTriangle2D_);
  var
    i: integer;
    N: TTriangle2D_;
  begin
    for i := 0 to 2 do
      begin
        N := ABase.Neighbours[i];
        if not assigned(N) then
            continue;
        if N.VertexIndex(AVertex) = -1 then
            continue;
        if AList.IndexOf(N) >= 0 then
            continue;
        AList.Add(N);
        FindRecursive(N);
      end;
  end;

var
  i: integer;
  TriBase: TTriangle2D_;

begin
  AList.Clear;
  Result := false;
  if not assigned(AVertex) then
      exit;
  TriBase := AVertex.Triangle;
  if not assigned(TriBase) or (TriBase.VertexIndex(AVertex) = -1) then
    begin
      TriBase := nil;
      for i := 0 to Triangles.Count - 1 do
        if Triangles[i].VertexIndex(AVertex) >= 0 then
          begin
            TriBase := Triangles[i];
            break;
          end;
      if not assigned(TriBase) then
          exit;
    end;
  Result := true;
  AList.Add(TriBase);
  FindRecursive(TriBase);
end;

procedure TTriangulationMesh2D_.CheckTriangleWithEdge(ATriangle: TTriangle2D_; AEdge: integer; Updates: TTriangle2DList_);
begin
end;

procedure TTriangulationMesh2D_.Clear;
begin
  inherited Clear;
  FCornerPoints.Clear;
  FRemovals.Clear;
  FSearchFan.Clear;
  FSegmentChain.Clear;
end;

constructor TTriangulationMesh2D_.Create;
begin
  inherited Create;
  FCornerPoints := TVertex2DList_.Create(true);
  FRegions := TMeshRegionList_.Create(true);
  FRemovals := TTriangle2DList_.Create(false);
  FSearchFan := TTriangleFan2D_.Create;
  FSegmentChain := TTriangleChain2D_.Create;
end;

destructor TTriangulationMesh2D_.Destroy;
begin
  DisposeObject(FCornerPoints);
  FCornerPoints := nil;
  DisposeObject(FRegions);
  FRegions := nil;
  DisposeObject(FRemovals);
  FRemovals := nil;
  DisposeObject(FSearchFan);
  FSearchFan := nil;
  DisposeObject(FSegmentChain);
  FSegmentChain := nil;
  inherited Destroy;
end;

procedure TTriangulationMesh2D_.DetectRegions;
var
  i, RIdx, Idx: integer;
  T, N, Seed: TTriangle2D_;
  S: TSegment2D_;
  R: TMeshRegion_;
  Borders: TTriangle2DList_;

  procedure FloodRegion(ATriangle: TTriangle2D_; AIndex: integer);
  var
    i: integer;
    N: TTriangle2D_;
    S: TSegment2D_;
  begin
    Borders.Remove(ATriangle);
    ATriangle.RegionIndex := AIndex;
    for i := 0 to 2 do
      begin
        N := ATriangle.Neighbours[i];
        S := ATriangle.Segments[i];
        if assigned(N) then
          begin
            if N.RegionIndex >= 0 then
                continue;
            if assigned(S) then
              begin
                if Borders.IndexOf(N) < 0 then
                    Borders.Add(N);
              end
            else
                FloodRegion(N, AIndex);
          end;
      end;
  end;

begin
  Regions.Clear;
  for i := 0 to Triangles.Count - 1 do
      Triangles[i].RegionIndex := -1;

  R := TMeshRegion_.Create;
  Regions.Add(R);
  RIdx := 0;

  Seed := nil;
  for i := 0 to Triangles.Count - 1 do
    begin
      Idx := Triangles[i].NeighbourIndex(nil);
      if Idx >= 0 then
        begin
          Seed := Triangles[i];
          S := Seed.Segments[Idx];
          if assigned(S) then
            begin
              if S.Vertex1 = Seed.Vertices[Idx] then
                  R.WindingNumber := 1
              else
                  R.WindingNumber := -1;
            end
          else
            begin
              R.WindingNumber := 0;
              R.IsOuterRegion := true;
            end;
          break;
        end;
    end;
  if not assigned(Seed) then
      exit;

  Borders := TTriangle2DList_.Create(false);
  try
    T := Seed;
    repeat
      FloodRegion(T, RIdx);

      R := nil;
      if Borders.Count > 0 then
        begin
          T := Borders[0];
          for i := 0 to 2 do
            begin
              N := T.Neighbours[i];
              S := T.Segments[i];
              if assigned(N) and assigned(S) then
                begin
                  if N.RegionIndex >= 0 then
                    begin
                      R := TMeshRegion_.Create;
                      if S.Vertex1 = T.Vertices[i] then
                          R.WindingNumber := Regions[N.RegionIndex].WindingNumber + 1
                      else
                          R.WindingNumber := Regions[N.RegionIndex].WindingNumber - 1;
                      Regions.Add(R);
                      inc(RIdx);
                      break;
                    end;
                end;
            end;
        end;
    until (Borders.Count = 0) or (R = nil);
  finally
    DisposeObject(Borders);
  end;
end;

procedure TTriangulationMesh2D_.DoExecutionStep(const AMessage: SystemString);
begin
  if assigned(FOnExecutionStep) then
      FOnExecutionStep(Self, AMessage);
end;

procedure TTriangulationMesh2D_.DoPhaseComplete(const AMessage: SystemString);
begin
  if assigned(FOnPhaseComplete) then
      FOnPhaseComplete(Self, AMessage);
end;

procedure TTriangulationMesh2D_.DoStatus(const AMessage: SystemString);
begin
  if assigned(FOnStatus) then
      FOnStatus(Self, AMessage);
end;

procedure TTriangulationMesh2D_.FinalizeInfo;
begin
  FCalculationTime := (GetTimeTick - FTick) / 1000;
end;

class function TTriangulationMesh2D_.GetTriangleClass: TTriangle2DClass_;
begin
  Result := TSegmentTriangle2D_;
end;

function TTriangulationMesh2D_.HitTestTriangles(const APoint: TPoing2D_;
  var ATriangle: TTriangle2D_; UseQuick: boolean): THitTestTriangle_;
var
  Neighbour: TTriangle2D_;
  Closest: TVertex2D_;
  Edge: integer;
begin
  Result := httNone;
  if UseQuick then
    begin
      Closest := LocateClosestVertex(APoint, FSearchFan);
      ATriangle := FSearchFan.TriangleInDirection(APoint);
      if not assigned(ATriangle) and assigned(Closest) then
          ATriangle := Closest.Triangle;
      if not assigned(ATriangle) and (Triangles.Count > 0) then
          ATriangle := Triangles[0];
    end
  else
    begin
      if not assigned(ATriangle) then
          RaiseInfo('triangle must be assigned without quicksearch');
    end;

  if not assigned(ATriangle) then
    begin
      Result := httNone;
      exit;
    end;

  repeat
    Result := ATriangle.HitTest(APoint);
    inc(FHitTests);

    if Result in [httClose0 .. httClose2] then
      begin
        Neighbour := nil;
        case Result of
          httClose0: Neighbour := ATriangle.Neighbours[0];
          httClose1: Neighbour := ATriangle.Neighbours[1];
          httClose2: Neighbour := ATriangle.Neighbours[2];
        end;
        if assigned(Neighbour) then
          begin
            ATriangle := Neighbour;
            Result := ATriangle.HitTest(APoint);
            inc(FHitTests);
          end;
        case Result of
          httClose0: Result := httEdge0;
          httClose1: Result := httEdge1;
          httClose2: Result := httEdge2;
        end;
      end;
    if Result <> httNone then
        break;

    Edge := ATriangle.EdgeFromCenterTowardsPoint(APoint);
    if Edge = -1 then
      begin
        Result := httNone;
        exit;
      end;
    ATriangle := ATriangle.Neighbours[Edge];

    if not assigned(ATriangle) then
      begin
        Result := httNone;
        exit;
      end;
  until false;
end;

procedure TTriangulationMesh2D_.InitializeInfo;
begin
  inherited InitializeInfo;
  FVertexSkipCount := 0;
  FSplitEdgeCount := 0;
  FSplitBodyCount := 0;
  FHitTests := 0;
  FCalculationTime := 0;
  FTick := GetTimeTick;
end;

procedure TTriangulationMesh2D_.PostProcessMesh;
begin
end;

procedure TTriangulationMesh2D_.PrepareMeshConstruction;
const
  cGrowFactor = 0.2;
var
  Delta: TPoing2D_;
  Tri1, Tri2: TTriangle2D_;
begin
  if not BoundingBox(FBBMin, FBBMax) then
      exit;

  Delta := Delta2D(FBBMin, FBBMax);
  FMeshMin.X := FBBMin.X - Delta.X * cGrowFactor;
  FMeshMin.Y := FBBMin.Y - Delta.Y * cGrowFactor;
  FMeshMax.X := FBBMax.X + Delta.X * cGrowFactor;
  FMeshMax.Y := FBBMax.Y + Delta.Y * cGrowFactor;

  FCornerPoints.Clear;
  FCornerPoints.Add(GetVertexClass.CreateWithCoords(FMeshMin.X, FMeshMin.Y));
  FCornerPoints.Add(GetVertexClass.CreateWithCoords(FMeshMax.X, FMeshMin.Y));
  FCornerPoints.Add(GetVertexClass.CreateWithCoords(FMeshMax.X, FMeshMax.Y));
  FCornerPoints.Add(GetVertexClass.CreateWithCoords(FMeshMin.X, FMeshMax.Y));
  Tri1 := NewTriangle;
  Tri2 := NewTriangle;
  Tri1.HookupVertices(FCornerPoints[2], FCornerPoints[0], FCornerPoints[1]);
  Tri1.Neighbours[0] := Tri2;
  Tri2.HookupVertices(FCornerPoints[0], FCornerPoints[2], FCornerPoints[3]);
  Tri2.Neighbours[0] := Tri1;
  Triangles.Add(Tri1);
  Triangles.Add(Tri2);
  DoExecutionStep('prepare mesh');
  FAreaInitial := SignedArea;
end;

procedure TTriangulationMesh2D_.ReduceSegmentChain(AChain: TTriangleChain2D_; ARemovals: TTriangle2DList_);
begin
end;

procedure TTriangulationMesh2D_.RemoveMeshConstruction(ARemovalStyle: TRemovalStyle_);
var
  i: integer;
  T: TTriangle2D_;
  R: TMeshRegion_;
  MustRemove: boolean;
begin
  DetectRegions;
  if ARemovalStyle = rsNone then
      exit;

  for i := Triangles.Count - 1 downto 0 do
    begin
      T := Triangles[i];
      if T.RegionIndex < 0 then
          continue;
      R := Regions[T.RegionIndex];
      case ARemovalStyle of
        rsOutside: MustRemove := R.IsOuterRegion;
        rsEvenOdd: MustRemove := not odd(R.WindingNumber);
        rsNonZero: MustRemove := R.WindingNumber = 0;
        rsNegative: MustRemove := R.WindingNumber < 0;
        else
            MustRemove := false;
      end;
      if MustRemove then
          RemoveTriangleFromMesh(T);
    end;

  FCornerPoints.Clear;
  FSearchFan.Clear;
end;

procedure TTriangulationMesh2D_.RemoveTriangleFromMesh(ATriangle: TTriangle2D_);
var
  i, Idx: integer;
  N: TTriangle2D_;
  V: TVertex2D_;
begin
  for i := 0 to 2 do
    begin
      N := ATriangle.Neighbours[i];
      if not assigned(N) then
          continue;
      Idx := N.NeighbourIndex(ATriangle);
      if Idx = -1 then
          continue;
      N.Neighbours[Idx] := nil;
    end;

  for i := 0 to 2 do
    begin
      V := ATriangle.Vertices[i];
      if assigned(V) and (V.Triangle = ATriangle) then
        begin
          if assigned(ATriangle.Neighbours[i]) then
            begin
              V.Triangle := ATriangle.Neighbours[i];
              continue;
            end;
          if assigned(ATriangle.Neighbours[i + 2]) then
            begin
              V.Triangle := ATriangle.Neighbours[i + 2];
              continue;
            end;
          V.Triangle := nil;
        end;
    end;
  Triangles.Remove(ATriangle);
end;

procedure TTriangulationMesh2D_.ReplaceVertexInSegments(Old_, New_: TVertex2D_);
var
  i, Idx: integer;
begin
  for i := 0 to Segments.Count - 1 do
      Segments[i].ReplaceVertex(Old_, New_);
  Idx := Vertices.IndexOf(Old_);
  if Idx >= 0 then
      Vertices[Idx] := nil;
end;

procedure TTriangulationMesh2D_.SplitTriangleBody(ATriangle: TTriangle2D_;
  AVertex: TVertex2D_; Updates: TTriangle2DList_);
var
  Tri0, Tri1, Tri2, N1, N2: TTriangle2D_;
begin
  inc(FSplitBodyCount);

  Tri0 := ATriangle;
  Tri1 := NewTriangle;
  Tri2 := NewTriangle;

  N1 := Tri0.Neighbours[1];
  N2 := Tri0.Neighbours[2];
  if assigned(N1) then
      N1.ReplaceNeighbour(Tri0, Tri1);
  if assigned(N2) then
      N2.ReplaceNeighbour(Tri0, Tri2);

  Tri1.HookupNeighbours(N1, Tri2, Tri0);
  Tri2.HookupNeighbours(N2, Tri0, Tri1);
  Tri0.Neighbours[1] := Tri1;
  Tri0.Neighbours[2] := Tri2;

  Tri1.HookupVertices(Tri0.Vertices[1], Tri0.Vertices[2], AVertex);
  Tri2.HookupVertices(Tri0.Vertices[2], Tri0.Vertices[0], AVertex);
  Tri0.Vertices[2] := AVertex;

  Triangles.Add(Tri1);
  Triangles.Add(Tri2);
  DoExecutionStep('split body');

  Tri1.Segments[0] := Tri0.Segments[1];
  Tri2.Segments[0] := Tri0.Segments[2];
  Tri0.Segments[1] := nil;
  Tri0.Segments[2] := nil;

  if assigned(Updates) then
    begin
      Updates.Add(Tri0);
      Updates.Add(Tri1);
      Updates.Add(Tri2);
    end;

  CheckTriangleWithEdge(Tri0, 0, Updates);
  CheckTriangleWithEdge(Tri1, 0, Updates);
  CheckTriangleWithEdge(Tri2, 0, Updates);
end;

procedure TTriangulationMesh2D_.SplitTriangleEdge(ATriangle: TTriangle2D_; AEdge: integer; AVertex: TVertex2D_; Updates: TTriangle2DList_);
var
  Tri11, Tri12, Tri21, Tri22, N1, N2: TTriangle2D_;
  E1, E2: integer;
  Pv, Po, Pl, Pr: PPoing2D_;
  NegTest: boolean;
  S, NewS: TSegment2D_;
begin
  Tri11 := ATriangle;
  E1 := AEdge;
  E2 := -1;
  Tri21 := Tri11.Neighbours[E1];
  if assigned(Tri21) then
    begin
      E2 := Tri21.NeighbourIndex(Tri11);
      if E2 = -1 then
          RaiseInfo('edges do not match');

      Pv := AVertex.Point;
      Po := Tri21.Vertices[E2 + 2].Point;
      Pl := Tri11.Vertices[E1].Point;
      Pr := Tri11.Vertices[E1 + 1].Point;
      NegTest := false;
      if CrossProduct2D(Delta2D(Po^, Pv^), Delta2D(Po^, Pl^)) <= 0 then
          NegTest := true;
      if CrossProduct2D(Delta2D(Po^, Pr^), Delta2D(Po^, Pv^)) <= 0 then
          NegTest := true;
      if NegTest then
        begin
          SplitTriangleBody(ATriangle, AVertex, Updates);
          exit;
        end;

      inc(FSplitEdgeCount);

      Tri12 := NewTriangle;
      Tri22 := NewTriangle;

      N1 := Tri11.Neighbours[E1 + 1];
      if assigned(N1) then
          N1.ReplaceNeighbour(Tri11, Tri12);
      N2 := Tri21.Neighbours[E2 + 1];
      if assigned(N2) then
          N2.ReplaceNeighbour(Tri21, Tri22);

      Tri11.Neighbours[E1] := Tri22;
      Tri11.Neighbours[E1 + 1] := Tri12;
      Tri12.HookupNeighbours(Tri11, Tri21, N1);
      Tri21.Neighbours[E2] := Tri12;
      Tri21.Neighbours[E2 + 1] := Tri22;
      Tri22.HookupNeighbours(Tri21, Tri11, N2);

      Tri12.HookupVertices(Tri11.Vertices[E1 + 2], AVertex, Tri11.Vertices[E1 + 1]);
      Tri11.Vertices[E1 + 1] := AVertex;
      Tri22.HookupVertices(Tri21.Vertices[E2 + 2], AVertex, Tri21.Vertices[E2 + 1]);
      Tri21.Vertices[E2 + 1] := AVertex;

      Triangles.Add(Tri12);
      Triangles.Add(Tri22);

      if assigned(Updates) then
        begin
          Updates.Add(Tri11);
          Updates.Add(Tri12);
          Updates.Add(Tri21);
          Updates.Add(Tri22);
        end;
    end
  else
    begin
      Tri12 := NewTriangle;
      Tri22 := nil;

      N1 := Tri11.Neighbours[E1 + 1];
      if assigned(N1) then
          N1.ReplaceNeighbour(Tri11, Tri12);

      Tri11.Neighbours[E1 + 1] := Tri12;
      Tri12.HookupNeighbours(Tri11, nil, N1);

      Tri12.HookupVertices(Tri11.Vertices[E1 + 2], AVertex, Tri11.Vertices[E1 + 1]);
      Tri11.Vertices[E1 + 1] := AVertex;

      Triangles.Add(Tri12);

      if assigned(Updates) then
        begin
          Updates.Add(Tri11);
          Updates.Add(Tri12);
        end;
    end;

  S := Tri11.Segments[E1];
  if assigned(S) then
    begin
      NewS := NewSegment;
      if S.Vertex1 = Tri11.Vertices[E1] then
        begin
          NewS.Vertex1 := AVertex;
          NewS.Vertex2 := Tri12.Vertices[2];
          S.Vertex2 := AVertex;
        end
      else
        begin
          NewS.Vertex1 := Tri12.Vertices[2];
          NewS.Vertex2 := AVertex;
          S.Vertex1 := AVertex;
        end;
      Tri12.Segments[1] := NewS;
      if assigned(Tri21) then
        begin
          Tri21.Segments[E2] := NewS;
          Tri22.Segments[1] := S;
        end;
      Segments.Add(NewS);
    end;

  S := Tri11.Segments[E1 + 1];
  Tri11.Segments[E1 + 1] := nil;
  Tri12.Segments[2] := S;
  if assigned(Tri21) then
    begin
      S := Tri21.Segments[E2 + 1];
      Tri21.Segments[E2 + 1] := nil;
      Tri22.Segments[2] := S;
    end;

  DoExecutionStep('split edge');

  CheckTriangleWithEdge(Tri11, E1 + 2, Updates);
  CheckTriangleWithEdge(Tri12, 2, Updates);
  if assigned(Tri21) then
    begin
      CheckTriangleWithEdge(Tri21, E2 + 2, Updates);
      CheckTriangleWithEdge(Tri22, 2, Updates);
    end;
end;

procedure TTriangulationMesh2D_.Triangulate(ARemovalStyle: TRemovalStyle_);
var
  i, j: integer;
  S: TSegment2D_;
  T: TTriangle2D_;
begin
  InitializeInfo;
  PrepareMeshConstruction;
  DoPhaseComplete('Mesh Construction');
  FSearchFan.Clear;

  for i := 0 to Vertices.Count - 1 do
    if assigned(Vertices[i]) then
        AddVertexToTriangulation(Vertices[i], nil);
  DoPhaseComplete('Vertex addition');

  RemoveNonSegments;

  i := 0;
  while i < Segments.Count do
    begin
      if assigned(Segments[i]) then
          AddSegmentToTriangulation(Segments[i]);
      inc(i);
    end;
  DoPhaseComplete('Segment addition');

  if ARemovalStyle = rsNone then
    begin
      for i := 0 to Triangles.Count - 1 do
        begin
          T := Triangles[i];
          for j := 0 to 2 do
            begin
              if T.Neighbours[j] = nil then
                begin
                  S := NewSegment;
                  S.Vertex1 := T.Vertices[j];
                  S.Vertex2 := T.Vertices[j + 1];
                  Segments.Add(S);
                  T.Segments[j] := S;
                end;
            end;
        end;
    end
  else
      RemoveMeshConstruction(rsOutside);
  DoPhaseComplete('Perform removal');

  PostProcessMesh;

  if not(ARemovalStyle in [rsNone, rsOutside]) then
    begin
      RemoveMeshConstruction(ARemovalStyle);
      DoPhaseComplete('Remove fill-rule');
    end;

  FinalizeInfo;
end;

procedure TDelaunayTriangle2D_.CalculateMetrics;
var
  Pa, Pb, Pc: PPoing2D_;
  Den, A1, A2, R: Double;
begin
  inherited CalculateMetrics;
  Pa := Vertices[0].Point;
  Pb := Vertices[1].Point;
  Pc := Vertices[2].Point;
  Den := ((Pb^.Y - Pc^.Y) * (Pb^.X - Pa^.X) - (Pb^.Y - Pa^.Y) * (Pb^.X - Pc^.X)) * 2;
  A1 := (Pa^.X + Pb^.X) * (Pb^.X - Pa^.X) + (Pb^.Y - Pa^.Y) * (Pa^.Y + Pb^.Y);
  A2 := (Pb^.X + Pc^.X) * (Pb^.X - Pc^.X) + (Pb^.Y - Pc^.Y) * (Pb^.Y + Pc^.Y);

  if abs(Den) > 1E-20 then
    begin
      FCircleCenter.X := (A1 * (Pb^.Y - Pc^.Y) - A2 * (Pb^.Y - Pa^.Y)) / Den;
      FCircleCenter.Y := (A2 * (Pb^.X - Pa^.X) - A1 * (Pb^.X - Pc^.X)) / Den;
      R := Dist2D(FCircleCenter, Pa^) - TDelaunayMesh2D_(FMesh).FDelaunayPrecision;
      if R < 0 then
          R := 0;
      FSquaredRadius := Sqr(R);
    end
  else
    begin
      FCircleCenter := Center;
      FSquaredRadius := 0;
    end;
  inc(TDelaunayMesh2D_(FMesh).FCircleCalcCount);
end;

function TDelaunayTriangle2D_.GetCircleCenter: TPoing2D_;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FCircleCenter;
end;

function TDelaunayTriangle2D_.GetSquaredRadius: Double;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FSquaredRadius;
end;

function TDelaunayTriangle2D_.IsDelaunay: boolean;
var
  i, j: integer;
  N: TTriangle2D_;
  V: TVertex2D_;
  C: TPoing2D_;
  RSqr: Double;
begin
  Result := false;
  C := GetCircleCenter;
  RSqr := FSquaredRadius;

  for i := 0 to 2 do
    begin
      N := Neighbours[i];
      if not assigned(N) or assigned(Segments[i]) then
          continue;
      for j := 0 to 2 do
        begin
          V := N.Vertices[j];
          if (V = Vertices[i]) or (V = Vertices[i + 1]) then
              continue;
          if SquaredDist2D(V.Point^, C) < RSqr then
              exit;
        end;
    end;
  Result := true;
end;

function TDelaunayTriangle2D_.VertexInCircle(AVertex: TVertex2D_): boolean;
var
  C: TPoing2D_;
begin
  C := GetCircleCenter;
  Result := SquaredDist2D(C, AVertex.Point^) <= FSquaredRadius;
end;

procedure TQualityTriangle2D_.CalculateMetrics;
begin
  inherited CalculateMetrics;
  FQuality := SmallestAngleCosine;
end;

function TQualityTriangle2D_.EncroachedSegmentFromPoint(const APoint: TPoing2D_): TSegment2D_;
var
  i: integer;
  S: TSegment2D_;
  SqrR: Double;
begin
  Result := nil;
  SqrR := 0;
  for i := 0 to 2 do
    begin
      S := Segments[i];
      if assigned(S) then
        begin
          if S.PointEncroaches(APoint) then
            begin
              if S.SquaredEncroachRadius > SqrR then
                begin
                  Result := S;
                  SqrR := S.SquaredEncroachRadius;
                end;
            end;
        end;
    end;
end;

function TQualityTriangle2D_.GetOffCenter: TPoing2D_;
var
  SquaredBeta, L0Sqr, L1Sqr, L2Sqr, LMinSqr, HSqr, A: Double;
  EMin: integer;
  P, q, Delta, B: TPoing2D_;
begin
  if not FValidMetrics then
      CalculateMetrics;
  L0Sqr := SquaredDist2D(Vertices[0].Point^, Vertices[1].Point^);
  L1Sqr := SquaredDist2D(Vertices[1].Point^, Vertices[2].Point^);
  L2Sqr := SquaredDist2D(Vertices[2].Point^, Vertices[0].Point^);
  LMinSqr := L0Sqr;
  EMin := 0;
  if L1Sqr < LMinSqr then
    begin
      LMinSqr := L1Sqr;
      EMin := 1;
    end;
  if L2Sqr < LMinSqr then
    begin
      LMinSqr := L2Sqr;
      EMin := 2;
    end;
  SquaredBeta := FSquaredRadius / LMinSqr;
  if SquaredBeta > TQualityMesh2D_(FMesh).FSquaredBeta then
    begin
      P := Vertices[EMin].Point^;
      q := Vertices[EMin + 1].Point^;
      HSqr := SquaredDist2D(P, q) * 0.25;
      B := MidPoint2D(P, q);
      if FSquaredRadius <= HSqr then
        begin
          Result := FCircleCenter;
          exit;
        end;
      A := Sqrt(FSquaredRadius - HSqr);
      Delta := Delta2D(B, FCircleCenter);
      NormalizeVector2D(Delta);
      Result.X := B.X + A * Delta.X;
      Result.Y := B.Y + A * Delta.Y;
    end
  else
      Result := FCircleCenter;
end;

function TQualityTriangle2D_.GetQuality: Double;
begin
  if not FValidMetrics then
      CalculateMetrics;
  Result := FQuality;
end;

function TQualityTriangle2D_.HasEncroachedSegment: boolean;
var
  i: integer;
  S: TSegment2D_;
begin
  Result := false;
  for i := 0 to 2 do
    begin
      S := Segments[i];
      if assigned(S) then
        begin
          Result := S.PointEncroaches(Vertices[i + 2].Point^);
          if Result then
              exit;
        end;
    end;
end;

function TSortedTriangle2DList_.DoCompare(Item1, Item2: TCore_Object): integer;
var
  T1, T2: TQualityTriangle2D_;
  Q1, Q2: Double;
begin
  T1 := TQualityTriangle2D_(Item1);
  T2 := TQualityTriangle2D_(Item2);
  Q1 := T1.Quality;
  Q2 := T2.Quality;
  if Q1 > Q2 then
      Result := -1
  else if Q1 < Q2 then
      Result := 1
  else
      Result := 0;
end;

function TSortedTriangle2DList_.GetItems(Index: integer): TQualityTriangle2D_;
begin
  Result := inherited Items[index] as TQualityTriangle2D_;
end;

procedure TEncroachItemList_.AddItem(AEncroacher, ATriangle: TTriangle2D_; ASegment: TSegment2D_);
var
  i: integer;
  Item: TEncroachItem_;
begin
  for i := 0 to Count - 1 do
    begin
      Item := Items[i];
      if (Item.Encroacher = AEncroacher) and (Item.Triangle = ATriangle) and
        (Item.Segment = ASegment) then
          exit;
    end;
  Item := TEncroachItem_.Create;
  Item.Encroacher := AEncroacher;
  Item.Triangle := ATriangle;
  Item.Segment := ASegment;
  Add(Item);
end;

function TEncroachItemList_.DoCompare(Item1, Item2: TCore_Object): integer;
var
  E1, E2: TEncroachItem_;
  R1, R2: Double;
begin
  E1 := TEncroachItem_(Item1);
  E2 := TEncroachItem_(Item2);
  R1 := E1.Segment.SquaredEncroachRadius;
  R2 := E2.Segment.SquaredEncroachRadius;
  if R1 > R2 then
      Result := -1
  else if R1 < R2 then
      Result := 1
  else
      Result := 0;
end;

function TEncroachItemList_.GetItems(Index: integer): TEncroachItem_;
begin
  Result := inherited Items[index] as TEncroachItem_;
end;

function TEncroachItemList_.IndexByTriangle(ATriangle: TTriangle2D_): integer;
var
  i: integer;
begin
  for i := 0 to Count - 1 do
    if Items[i].Triangle = ATriangle then
      begin
        Result := i;
        exit;
      end;
  Result := -1;
end;

procedure TEncroachItemList_.RemoveAllItemsWithSegment(ASegment: TSegment2D_);
var
  i: integer;
  Item: TEncroachItem_;
begin
  for i := Count - 1 downto 0 do
    begin
      Item := Items[i];
      if Item.Segment = ASegment then
          Delete(i);
    end;
end;

procedure TEncroachItemList_.RemoveAllItemsWithTriangle(ATriangle: TTriangle2D_);
var
  i: integer;
  Item: TEncroachItem_;
begin
  for i := Count - 1 downto 0 do
    begin
      Item := Items[i];
      if (Item.Encroacher = ATriangle) or (Item.Triangle = ATriangle) then
          Delete(i);
    end;
end;

function TDelaunayMesh2D_.AllowSwapTriangles(T1, T2: TTriangle2D_; E1, E2: integer): boolean;
var
  P10, P12, P20, P22: PPoing2D_;
begin
  Result := false;

  if assigned(T1.Segments[E1]) then
      exit;

  P10 := T1.Vertices[E1].Point;
  P12 := T1.Vertices[E1 + 2].Point;
  P20 := T2.Vertices[E2].Point;
  P22 := T2.Vertices[E2 + 2].Point;

  if CrossProduct2D(Delta2D(P22^, P20^), Delta2D(P22^, P12^)) <= 0 then
      exit;
  if CrossProduct2D(Delta2D(P12^, P10^), Delta2D(P12^, P22^)) <= 0 then
      exit;

  if PointToLineDist2DSqr(P20^, P22^, P12^) < FPrecisionSqr then
      exit;
  if PointToLineDist2DSqr(P10^, P12^, P22^) < FPrecisionSqr then
      exit;

  Result := true;
end;

procedure TDelaunayMesh2D_.CheckTriangleWithEdge(ATriangle: TTriangle2D_; AEdge: integer; Updates: TTriangle2DList_);

  procedure CheckRecursive(ATriangle: TTriangle2D_; AEdge: integer);
  var
    T1, T2: TTriangle2D_;
    E1, E2: integer;
  begin
    T1 := ATriangle;
    T2 := ATriangle.Neighbours[AEdge];
    if not assigned(T2) then
        exit;
    E1 := AEdge;
    E2 := T2.NeighbourIndex(T1);
    if E2 = -1 then
        RaiseInfo('edges do not match');

    if TDelaunayTriangle2D_(T1).VertexInCircle(T2.Vertices[E2 + 2]) or
      TDelaunayTriangle2D_(T2).VertexInCircle(T1.Vertices[E1 + 2]) then
      begin
        if not AllowSwapTriangles(T1, T2, E1, E2) then
            exit;
        SwapTriangles(T1, T2, E1, E2, Updates);
        CheckRecursive(T1, E1);
        CheckRecursive(T2, E2);
        CheckRecursive(T1, (E1 + 2) mod 3);
        CheckRecursive(T2, (E2 + 2) mod 3);
      end;
  end;

begin
  CheckRecursive(ATriangle, AEdge);
end;

function TDelaunayMesh2D_.ForceDelaunay: integer;
var
  i, j, NewCount: integer;
  T: TDelaunayTriangle2D_;
begin
  Result := NonDelaunayTriangleCount;
  if Result = 0 then
      exit;
  repeat
    for i := 0 to Triangles.Count - 1 do
      begin
        T := TDelaunayTriangle2D_(Triangles[i]);
        if not T.IsDelaunay then
          begin
            for j := 0 to 2 do
                CheckTriangleWithEdge(T, j, nil);
          end;
      end;
    NewCount := NonDelaunayTriangleCount;
    DoExecutionStep('force delaunay cycle');
    if (NewCount >= Result) or (NewCount = 0) then
        break;
    Result := NewCount;
  until false;
  Result := NewCount;
end;

class function TDelaunayMesh2D_.GetTriangleClass: TTriangle2DClass_;
begin
  Result := TDelaunayTriangle2D_;
end;

procedure TDelaunayMesh2D_.InitializeInfo;
begin
  inherited InitializeInfo;
  FSwapCount := 0;
  FCircleCalcCount := 0;
end;

function TDelaunayMesh2D_.IsDelaunay: boolean;
var
  i: integer;
begin
  Result := false;
  for i := 0 to Triangles.Count - 1 do
    begin
      if not TDelaunayTriangle2D_(Triangles[i]).IsDelaunay then
          exit;
    end;
  Result := true;
end;

function TDelaunayMesh2D_.NonDelaunayTriangleCount: integer;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to Triangles.Count - 1 do
    begin
      if not TDelaunayTriangle2D_(Triangles[i]).IsDelaunay then
          inc(Result);
    end;
end;

procedure TDelaunayMesh2D_.ReduceSegmentChain(AChain: TTriangleChain2D_; ARemovals: TTriangle2DList_);
var
  i, Idx, BackupIdx, StartIdx, S1, S2: integer;
  T1, T2: TTriangle2D_;
  E1, E2: integer;
  V1, V2, P1, P2: TVertex2D_;
  Delta: TPoing2D_;
  MustExchange: boolean;

  procedure GetTrianglesAndEdges(AIndex: integer);
  begin
    T1 := AChain.Triangles[AIndex];
    T2 := AChain.Triangles[AIndex + 1];
    E1 := T1.NeighbourIndex(T2);
    E2 := T2.NeighbourIndex(T1);
    if (E1 < 0) or (E2 < 0) then
        RaiseInfo('Edges do not match');
    P1 := T1.Vertices[E1 + 2];
    P2 := T2.Vertices[E2 + 2];
    if P1 = V1 then
        S1 := 0
    else
      begin
        if CrossProduct2D(Delta, Delta2D(V1.Point^, P1.Point^)) < 0 then S1 := -1 else S1 := 1;
      end;
    if P2 = V2 then
        S2 := 0
    else
      begin
        if CrossProduct2D(Delta, Delta2D(V1.Point^, P2.Point^)) < 0 then S2 := -1 else S2 := 1;
      end;
  end;

begin
  if AChain.Count = 0 then
      exit;
  ARemovals.Clear;
  V1 := AChain.Triangles[0].Vertices[AChain.Edges[0] + 2];
  Idx := AChain.Count - 1;
  V2 := AChain.Triangles[Idx].Vertices[AChain.Edges[Idx]];
  Delta := Delta2D(V1.Point^, V2.Point^);

  StartIdx := 0;
  while AChain.Count > 1 do
    begin
      Idx := -1;
      BackupIdx := -1;
      for i := StartIdx to AChain.Count - 2 do
        begin
          GetTrianglesAndEdges(i);
          if (S1 * S2 < 0) and AllowSwapTriangles(T1, T2, E1, E2) then
            begin
              if BackupIdx < 0 then
                  BackupIdx := i;
              continue;
            end;
          if AllowSwapTriangles(T1, T2, E1, E2) then
            begin
              Idx := i;
              break;
            end;
        end;

      StartIdx := 0;

      if (Idx < 0) and (BackupIdx >= 0) then
        begin
          Idx := BackupIdx;
          GetTrianglesAndEdges(Idx);
        end;

      if Idx < 0 then
          RaiseInfo('Cannot reduce triangle chain');

      SwapTriangles(T1, T2, E1, E2, nil);

      if S1 * S2 < 0 then
        begin
          if (Idx > 0) then
              MustExchange := T1.NeighbourIndex(AChain.Triangles[Idx - 1]) < 0
          else
              MustExchange := T2.NeighbourIndex(AChain.Triangles[Idx + 2]) < 0;
          if MustExchange then
              AChain.Exchange(Idx, Idx + 1)
          else
              StartIdx := Idx + 1;
          continue;
        end;

      if (S1 > 0) or (S2 > 0) then
        begin
          AChain.Delete(Idx + 1);
          ARemovals.Add(T2);
        end
      else
        begin
          AChain.Delete(Idx);
          ARemovals.Add(T1);
        end;
    end;

  if AChain.Count = 1 then
      AChain.Edges[0] := AChain.Triangles[0].VertexIndex(V2);
end;

procedure TDelaunayMesh2D_.SetPrecision(const Value: Double);
begin
  inherited SetPrecision(Value);
  FDelaunayPrecision := Value * 0.01;
end;

procedure TDelaunayMesh2D_.SwapTriangles(T1, T2: TTriangle2D_; E1, E2: integer; Updates: TTriangle2DList_);
var
  N: TTriangle2D_;
begin
  inc(FSwapCount);
  if assigned(Updates) then
    begin
      Updates.Add(T1);
      Updates.Add(T2);
    end;

  T1.Vertices[E1 + 1].Triangle := T2;
  T2.Vertices[E2 + 1].Triangle := T1;

  T1.Vertices[E1 + 1] := T2.Vertices[E2 + 2];
  T2.Vertices[E2 + 1] := T1.Vertices[E1 + 2];

  N := T1.Neighbours[E1 + 1];
  if assigned(N) then
      N.ReplaceNeighbour(T1, T2);
  N := T2.Neighbours[E2 + 1];
  if assigned(N) then
      N.ReplaceNeighbour(T2, T1);

  T1.Neighbours[E1] := T2.Neighbours[E2 + 1];
  T2.Neighbours[E2] := T1.Neighbours[E1 + 1];
  T1.Neighbours[E1 + 1] := T2;
  T2.Neighbours[E2 + 1] := T1;

  T1.Segments[E1] := T2.Segments[E2 + 1];
  T2.Segments[E2] := T1.Segments[E1 + 1];
  T1.Segments[E1 + 1] := nil;
  T2.Segments[E2 + 1] := nil;

  DoExecutionStep('swap triangles');
end;

procedure TQualityMesh2D_.BuildBadTriangleList;
var
  i: integer;
  T: TQualityTriangle2D_;
begin
  DoStatus('Building bad triangle list');
  FBadTriangles.Clear;
  for i := 0 to Triangles.Count - 1 do
    begin
      T := TQualityTriangle2D_(Triangles[i]);
      if IsBadTriangle(T) then
          FBadTriangles.Add(T);
    end;
end;

procedure TQualityMesh2D_.Clear;
begin
  inherited Clear;
  FBadTriangles.Clear;
  FEncroached.Clear;
  FUpdates.Clear;
  FSteinerPoints.Clear;
end;

constructor TQualityMesh2D_.Create;
begin
  inherited Create;
  FBadTriangles := TSortedTriangle2DList_.Create(false);
  FEncroached := TEncroachItemList_.Create(true);
  FUpdates := TTriangle2DList_.Create(false);
  FSteinerPoints := TVertex2DList_.Create;
  SetMinimumAngle(cDefaultMinimumAngle);
  SetMinimumSegmentLength(cDefaultMinimumSegmentLength);
end;

function TQualityMesh2D_.DegenerateTriangleCount: integer;
var
  i, j: integer;
  S: TSegment2D_;
  T: TQualityTriangle2D_;
begin
  Result := 0;
  for i := 0 to Triangles.Count - 1 do
    begin
      T := TQualityTriangle2D_(Triangles[i]);
      for j := 0 to 2 do
        begin
          S := T.Segments[j];
          if not assigned(S) then
              continue;
          if IsDegenerate(S) then
            begin
              inc(Result);
              break;
            end;
        end;
    end;
end;

destructor TQualityMesh2D_.Destroy;
begin
  DisposeObject(FBadTriangles);
  FBadTriangles := nil;
  DisposeObject(FEncroached);
  FEncroached := nil;
  DisposeObject(FUpdates);
  FUpdates := nil;
  DisposeObject(FSteinerPoints);
  FSteinerPoints := nil;
  inherited Destroy;
end;

class function TQualityMesh2D_.GetTriangleClass: TTriangle2DClass_;
begin
  Result := TQualityTriangle2D_;
end;

function TQualityMesh2D_.IsBadTriangle(ATriangle: TQualityTriangle2D_): boolean;
begin
  Result := ATriangle.Quality > FMinimumAngleCos;
  if Result then
      exit;
  if FMaximumElementSize > 0 then
      Result := ATriangle.Area > FMaximumElementSize;
end;

function TQualityMesh2D_.IsDegenerate(ASegment: TSegment2D_): boolean;
begin
  Result := ASegment.SquaredEncroachRadius < FMinSegLengthSqr;
end;

procedure TQualityMesh2D_.LocalRefine(const X, Y, AMaximumElementSize: Double);
var
  P: TPoing2D_;
  T: TTriangle2D_;

  function MustRefine(const P: TPoing2D_): boolean;
  var
    Res: THitTestTriangle_;
    LocT: TTriangle2D_;
  begin
    Result := false;
    LocT := nil;
    Res := HitTestTriangles(P, LocT, true);
    if (Res = httNone) or not assigned(LocT) then
        exit;
    T := LocT;
    Result := T.Area > AMaximumElementSize;
  end;

begin
  P.X := X;
  P.Y := Y;
  while MustRefine(P) do
    begin
      FBadTriangles.Add(T);
      ProcessBadTriangleList;
    end;
end;

function TQualityMesh2D_.MinimumAngleInMesh: Double;
var
  i: integer;
  ACos: Double;
  T: TQualityTriangle2D_;
begin
  if Triangles.Count = 0 then
    begin
      Result := 0;
      exit;
    end;
  Result := 0;
  for i := 0 to Triangles.Count - 1 do
    begin
      T := TQualityTriangle2D_(Triangles[i]);
      ACos := T.SmallestAngleCosine;
      if ACos > Result then
          Result := ACos;
    end;
  Result := ArcCos_(Result) * 180 / pi;
end;

procedure TQualityMesh2D_.PostProcessMesh;
begin
  BuildBadTriangleList;
  ProcessBadTriangleList;
  DoStatus(PFormat('Current min. angle: %5.2f', [MinimumAngleInMesh]));
  DoPhaseComplete('Quality generation');
end;

procedure TQualityMesh2D_.ProcessBadTriangleList;
var
  i, Iteration: integer;
  T: TQualityTriangle2D_;
begin
  DoStatus('Processing bad triangle list');

  for i := FBadTriangles.Count - 1 downto 0 do
    begin
      T := TQualityTriangle2D_(FBadTriangles[i]);
      SplitBadTriangle(T, true);
    end;

  Iteration := 0;
  repeat
    inc(Iteration);
    if Iteration > 100000 then
        RaiseInfo(sQualityNotConverged);

    while FEncroached.Count > 0 do
      begin
        SplitEncroachedSegment(FEncroached[0]);
        UpdateLists;
        inc(Iteration);
        if Iteration > 100000 then
            RaiseInfo(sQualityNotConverged);
      end;

    if FBadTriangles.Count > 0 then
      begin
        T := TQualityTriangle2D_(FBadTriangles[0]);
        DoStatus(PFormat('Current min. angle %5.2f in bad triangles (%d)',
            [ArcCos_(T.Quality) * 180 / pi, FBadTriangles.Count]));
        SplitBadTriangle(T, false);
        UpdateLists;
      end;

  until (FEncroached.Count = 0) and (FBadTriangles.Count = 0);
end;

procedure TQualityMesh2D_.SetBeta(const Value: Double);
begin
  FBeta := Value;
  FSquaredBeta := Sqr(FBeta);
end;

procedure TQualityMesh2D_.SetMinimumAngle(const Value: Double);
var
  MinAngleRad: Double;
begin
  if Value > 41.4 then
      RaiseInfo('Minimum value too high');
  FMinimumAngleDeg := Value;
  MinAngleRad := Value * pi / 180;
  FMinimumAngleCos := cos(MinAngleRad);
  SetBeta(1 / (2 * sin(0.5 * MinAngleRad)) - 1E-5);
end;

procedure TQualityMesh2D_.SetMinimumSegmentLength(const Value: Double);
begin
  FMinimumSegmentLength := Value;
  FMinSegLengthSqr := Sqr(FMinimumSegmentLength);
end;

procedure TQualityMesh2D_.SplitBadTriangle(ATriangle: TQualityTriangle2D_; TestOnly: boolean);
var
  i, SafetyCount: integer;
  TriFound, N: TTriangle2D_;
  P: TPoing2D_;
  S: TSegment2D_;
  V: TVertex2D_;
  Res: boolean;
  HitRes: THitTestTriangle_;
begin
  if ATriangle.SquaredLongestEdgeLength < FMinSegLengthSqr then
    begin
      FBadTriangles.Remove(ATriangle);
      exit;
    end;

  P := ATriangle.OffCenter;

  SafetyCount := 3;
  repeat
    TriFound := ATriangle;
    HitRes := HitTestTriangles(P, TriFound, false);
    if (HitRes = httNone) or not assigned(TriFound) then
      begin
        dec(SafetyCount);
        if SafetyCount <= 0 then
          begin
            P := ATriangle.Center;
            TriFound := ATriangle;
            break;
          end;
        P := MidPoint2D(P, ATriangle.Center);
      end
    else
        break;
  until false;

  S := TQualityTriangle2D_(TriFound).EncroachedSegmentFromPoint(P);
  if not assigned(S) then
    begin
      for i := 0 to 2 do
        begin
          N := TriFound.Neighbours[i];
          if assigned(N) then
              S := TQualityTriangle2D_(N).EncroachedSegmentFromPoint(P);
          if assigned(S) then
            begin
              TriFound := N;
              break;
            end;
        end;
    end;

  if assigned(S) then
    begin
      if IsDegenerate(S) then
        begin
          FBadTriangles.Remove(ATriangle);
          exit;
        end
      else
        begin
          FEncroached.AddItem(ATriangle, TriFound, S);
          exit;
        end;
    end;

  if TestOnly or (FEncroached.Count > 0) then
      exit;

  V := GetVertexClass.CreateWithCoords(P.X, P.Y);
  FSteinerPoints.Add(V);
  Res := AddVertexToTriangulation(V, FUpdates);
  if not Res then
    begin
      FSteinerPoints.Delete(FSteinerPoints.Count - 1);
      FBadTriangles.Remove(ATriangle);
    end;
end;

procedure TQualityMesh2D_.SplitEncroachedSegment(AItem: TEncroachItem_);
var
  T: TQualityTriangle2D_;
  S: TSegment2D_;
  V: TVertex2D_;
  C: TPoing2D_;
  Idx: integer;
begin
  T := TQualityTriangle2D_(AItem.Triangle);
  S := AItem.Segment;

  if IsDegenerate(S) then
    begin
      FEncroached.RemoveAllItemsWithSegment(S);
      exit;
    end;

  C := S.Center;
  V := NewVertex;
  V.Point^ := C;
  FSteinerPoints.Add(V);

  Idx := T.SegmentIndex(S);
  if Idx < 0 then
    begin
      FEncroached.RemoveAllItemsWithSegment(S);
      exit;
    end;
  SplitTriangleEdge(T, Idx, V, FUpdates);
  FEncroached.RemoveAllItemsWithSegment(S);
end;

procedure TQualityMesh2D_.UpdateLists;
var
  i: integer;
  T: TQualityTriangle2D_;
begin
  for i := 0 to FUpdates.Count - 1 do
    begin
      T := TQualityTriangle2D_(FUpdates[i]);
      if not assigned(T) then
          continue;
      FEncroached.RemoveAllItemsWithTriangle(T);
      if IsBadTriangle(T) then
        begin
          FBadTriangles.Remove(T);
          FBadTriangles.Add(T);
          SplitBadTriangle(T, true);
        end
      else
          FBadTriangles.Remove(T);
    end;
  FUpdates.Clear;
end;

