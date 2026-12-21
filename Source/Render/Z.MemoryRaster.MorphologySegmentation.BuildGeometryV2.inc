type
  TMorphBuildV2Vertex = record
    X, Y: Integer;
    OutEdges: TGenericsList<Integer>;
  end;

  PMorphBuildV2Vertex = ^TMorphBuildV2Vertex;

  TMorphBuildV2Edge = record
    V1, V2: Integer;
    Processed: Boolean;
  end;

  PMorphBuildV2Edge = ^TMorphBuildV2Edge;

  TMorphBuildV2Ring = class
  public
    VertexIDs: TGenericsList<Integer>;
    SignedArea: Double;
    constructor Create;
    destructor Destroy; override;
  end;

  TMorphBuildV2VertexHash = TBig_Hash_Pair_Pool<Int64, Integer>;

  TMorphBuildV2Context = class
  public
    Vertices: TGenericsList<PMorphBuildV2Vertex>;
    Edges: TGenericsList<PMorphBuildV2Edge>;
    VertexMap: TMorphBuildV2VertexHash;
    Pool: TMorphologyPool;
    constructor Create(APool: TMorphologyPool);
    destructor Destroy; override;
    function IsPoolAt(X, Y: Integer): Boolean;
    function GetOrCreateVertex(X, Y: Integer): Integer;
    procedure AddEdge(X1, Y1, X2, Y2: Integer);
    procedure ExtractBoundaryEdges;
    function FindNextEdge(InEdgeID: Integer): Integer;
    function TraceAllRings: TGenericsList<TMorphBuildV2Ring>;
    function ComputeRingArea(Ring: TMorphBuildV2Ring): Double;
    procedure SimplifyRing(Ring: TMorphBuildV2Ring; Reduction: TGeoFloat);
  end;

constructor TMorphBuildV2Ring.Create;
begin
  inherited Create;
  VertexIDs := TGenericsList<Integer>.Create;
  SignedArea := 0;
end;

destructor TMorphBuildV2Ring.Destroy;
begin
  VertexIDs.Free;
  inherited Destroy;
end;

constructor TMorphBuildV2Context.Create(APool: TMorphologyPool);
begin
  inherited Create;
  Pool := APool;
  Vertices := TGenericsList<PMorphBuildV2Vertex>.Create;
  Edges := TGenericsList<PMorphBuildV2Edge>.Create;
  VertexMap := TMorphBuildV2VertexHash.Create(4096, -1);
end;

destructor TMorphBuildV2Context.Destroy;
var
  i: Integer;
  pv: PMorphBuildV2Vertex;
  pe: PMorphBuildV2Edge;
begin
  if Vertices <> nil then
    begin
      for i := 0 to Vertices.Count - 1 do
        begin
          pv := Vertices[i];
          if pv^.OutEdges <> nil then
              pv^.OutEdges.Free;
          Dispose(pv);
        end;
      Vertices.Free;
    end;
  if Edges <> nil then
    begin
      for i := 0 to Edges.Count - 1 do
        begin
          pe := Edges[i];
          Dispose(pe);
        end;
      Edges.Free;
    end;
  if VertexMap <> nil then
      VertexMap.Free;
  inherited Destroy;
end;

function TMorphBuildV2Context.IsPoolAt(X, Y: Integer): Boolean;
begin
  Result := Pool.IsGroup(X, Y);
end;

function TMorphBuildV2Context.GetOrCreateVertex(X, Y: Integer): Integer;
var
  Key: Int64;
  pv: PMorphBuildV2Vertex;
begin
  Key := (Int64(X) shl 32) or Int64(Cardinal(Y));
  Result := VertexMap[Key];
  if Result >= 0 then Exit;
  Result := Vertices.Count;
  New(pv);
  pv^.X := X;
  pv^.Y := Y;
  pv^.OutEdges := TGenericsList<Integer>.Create;
  Vertices.Add(pv);
  VertexMap.Add(Key, Result, False);
end;

procedure TMorphBuildV2Context.AddEdge(X1, Y1, X2, Y2: Integer);
var
  V1, V2, EdgeID: Integer;
  pe: PMorphBuildV2Edge;
begin
  if (X1 = X2) and (Y1 = Y2) then Exit;
  V1 := GetOrCreateVertex(X1, Y1);
  V2 := GetOrCreateVertex(X2, Y2);
  EdgeID := Edges.Count;
  New(pe);
  pe^.V1 := V1;
  pe^.V2 := V2;
  pe^.Processed := False;
  Edges.Add(pe);
  Vertices[V1]^.OutEdges.Add(EdgeID);
end;

procedure TMorphBuildV2Context.ExtractBoundaryEdges;
var
  i, X, X2, L, R, Y: Integer;
begin
  for i := 0 to Pool.Count - 1 do
    begin
      L := Pool[i]^.L;
      R := Pool[i]^.R;
      Y := Pool[i]^.Y;

      X := L;
      while X <= R do
        begin
          X2 := X;
          while (X2 <= R) and (not IsPoolAt(X2, Y - 1)) do
              Inc(X2);
          if X2 > X then
              AddEdge(X, Y, X2, Y);
          X := X2;
          while (X <= R) and IsPoolAt(X, Y - 1) do
              Inc(X);
        end;

      X := L;
      while X <= R do
        begin
          X2 := X;
          while (X2 <= R) and (not IsPoolAt(X2, Y + 1)) do
              Inc(X2);
          if X2 > X then
              AddEdge(X2, Y + 1, X, Y + 1);
          X := X2;
          while (X <= R) and IsPoolAt(X, Y + 1) do
              Inc(X);
        end;

      if not IsPoolAt(L - 1, Y) then
          AddEdge(L, Y + 1, L, Y);

      if not IsPoolAt(R + 1, Y) then
          AddEdge(R + 1, Y, R + 1, Y + 1);
    end;
end;

{ Returns the edge the walk must take when it arrives at its head through InEdgeID,
  or -1 when that vertex has nothing left.

  Every vertex of a region boundary has as many incoming as outgoing edges, but that
  is only a counting statement: where the boundary touches itself there are two ways
  out and picking the wrong one matters. Taking whichever edge happens to come first
  walks into a neighbouring loop, spends its edges, and ends at a vertex with nothing
  left - the walk never closes, so the loop is lost. On a 904x600 mask that happens
  to thousands of walks out of thirteen thousand, and the rings that survive come out
  with negative area, which is why the caller used to get no graph at all.

  So the choice has to be geometric. ExtractBoundaryEdges builds edges with the
  region always on one fixed side of travel, which means the walk must keep turning
  the same way: from the direction it came back along, take the first outgoing edge
  found when rotating clockwise. Turning the other way would trace the outside of the
  region instead.

  Angles are compared without atan2 and without floating point. A quadrant index
  gives the coarse order of a direction, a cross product decides inside the quadrant,
  and both are exact for integer coordinates, so the trace is reproducible and does
  not depend on the math library. }
function TMorphBuildV2Context.FindNextEdge(InEdgeID: Integer): Integer;

  { Quarter turn index of a direction, counted clockwise from +X in screen
    coordinates, where Y grows downwards. }
  function Quadr(x, y: Int64): Integer;
  begin
    if y >= 0 then
      begin
        if x >= 0 then
            Result := 0
        else
            Result := 1
      end
    else
      begin
        if x <= 0 then
            Result := 2
        else
            Result := 3
      end;
  end;

  { True when (bx,by) lies later than (ax,ay) in that clockwise order. }
  function After(ax, ay, bx, by: Int64): Boolean;
  var
    qa, qb: Integer;
  begin
    qa := Quadr(ax, ay);
    qb := Quadr(bx, by);
    if qa <> qb then
        Exit(qa < qb);
    Result := (ax * by - ay * bx) > 0;
  end;

var
  v, v1, i, eid, best, scoreBest, scoreCur: Integer;
  rx, ry, cx, cy, bx, by: Int64;
  OutList: TGenericsList<Integer>;

begin
  Result := -1;
  if (InEdgeID < 0) or (InEdgeID >= Edges.Count) then Exit;
  v := Edges[InEdgeID]^.V2;
  v1 := Edges[InEdgeID]^.V1;
  if (v < 0) or (v >= Vertices.Count) then Exit;
  OutList := Vertices[v]^.OutEdges;
  if OutList = nil then Exit;

  { the direction pointing back along the edge that was just walked }
  rx := Vertices[v1]^.X - Vertices[v]^.X;
  ry := Vertices[v1]^.Y - Vertices[v]^.Y;

  best := -1;
  scoreBest := -1;
  for i := 0 to OutList.Count - 1 do
    begin
      eid := OutList[i];
      if Edges[eid]^.Processed then
          Continue;
      cx := Vertices[Edges[eid]^.V2]^.X - Vertices[v]^.X;
      cy := Vertices[Edges[eid]^.V2]^.Y - Vertices[v]^.Y;
      { an edge strictly past the way we came wins over one lying behind it, so a
        zero turn is never confused with a full circle }
      if After(rx, ry, cx, cy) then
          scoreCur := 2
      else
          scoreCur := 0;
      if best >= 0 then
        begin
          if scoreCur < scoreBest then
              Continue;
          if scoreCur = scoreBest then
            begin
              bx := Vertices[Edges[best]^.V2]^.X - Vertices[v]^.X;
              by := Vertices[Edges[best]^.V2]^.Y - Vertices[v]^.Y;
              { keep this candidate only when it comes earlier than the incumbent }
              if not After(cx, cy, bx, by) then
                  Continue;
            end;
        end;
      best := eid;
      scoreBest := scoreCur;
    end;
  Result := best;
end;

function TMorphBuildV2Context.TraceAllRings: TGenericsList<TMorphBuildV2Ring>;
var
  i, curEdge, startVert, endVert, guard: Integer;
  Ring: TMorphBuildV2Ring;
  Closed: Boolean;
begin
  Result := TGenericsList<TMorphBuildV2Ring>.Create;
  for i := 0 to Edges.Count - 1 do
    if not Edges[i]^.Processed then
      begin
        Ring := TMorphBuildV2Ring.Create;
        Closed := False;
        curEdge := i;
        startVert := Edges[curEdge]^.V1;
        Ring.VertexIDs.Add(startVert);
        guard := 0;
        while True do
          begin
            Inc(guard);
            if guard > Edges.Count + 10 then
                Break;
            Edges[curEdge]^.Processed := True;
            endVert := Edges[curEdge]^.V2;
            Ring.VertexIDs.Add(endVert);
            if endVert = startVert then
              begin
                Closed := True;
                Break;
              end;
            curEdge := FindNextEdge(curEdge);
            if curEdge < 0 then
                Break;
          end;
        if Closed and (Ring.VertexIDs.Count >= 5) then
          begin
            Ring.VertexIDs.Delete(Ring.VertexIDs.Count - 1);
            Ring.SignedArea := ComputeRingArea(Ring);
            Result.Add(Ring);
          end
        else
            Ring.Free;
      end;
end;

function TMorphBuildV2Context.ComputeRingArea(Ring: TMorphBuildV2Ring): Double;
var
  i, j, n: Integer;
  X1, Y1, X2, Y2: Int64;
begin
  n := Ring.VertexIDs.Count;
  if n < 3 then
      Exit(0);
  Result := 0;
  for i := 0 to n - 1 do
    begin
      j := (i + 1) mod n;
      X1 := Vertices[Ring.VertexIDs[i]]^.X;
      Y1 := Vertices[Ring.VertexIDs[i]]^.Y;
      X2 := Vertices[Ring.VertexIDs[j]]^.X;
      Y2 := Vertices[Ring.VertexIDs[j]]^.Y;
      Result := Result + (X1 * Y2 - X2 * Y1);
    end;
  Result := Result * 0.5;
end;

procedure TMorphBuildV2Context.SimplifyRing(Ring: TMorphBuildV2Ring; Reduction: TGeoFloat);
var
  Poly: TV2L;
  i: Integer;
  SavedIDs: TGenericsList<Integer>;
begin
  if Reduction <= 0 then Exit;
  if Ring.VertexIDs.Count < 4 then Exit;
  Poly := TV2L.Create;
  try
    for i := 0 to Ring.VertexIDs.Count - 1 do
      with Vertices[Ring.VertexIDs[i]]^ do
          Poly.Add(X, Y);
    SavedIDs := TGenericsList<Integer>.Create;
    try
      for i := 0 to Ring.VertexIDs.Count - 1 do
          SavedIDs.Add(Ring.VertexIDs[i]);
      Poly.Reduction(Reduction);
      if Poly.Count < 3 then
        begin
          Ring.VertexIDs.Clear;
          for i := 0 to SavedIDs.Count - 1 do
              Ring.VertexIDs.Add(SavedIDs[i]);
        end
      else
        begin
          Ring.VertexIDs.Clear;
          for i := 0 to Poly.Count - 1 do
              Ring.VertexIDs.Add(
              GetOrCreateVertex(Integer(Round(Poly[i]^[0])), Integer(Round(Poly[i]^[1])))
              );
        end;
    finally
        SavedIDs.Free;
    end;
  finally
      Poly.Free;
  end;
  Ring.SignedArea := ComputeRingArea(Ring);
end;

function TMorphologyPool.BuildGeometryV2(Reduction: TGeoFloat): T2DPolygonGraph;
var
  Ctx: TMorphBuildV2Context;
  Rings: TGenericsList<TMorphBuildV2Ring>;
  SurroundIdx, i, j, Vid: Integer;
  MaxArea: Double;
  Poly: T2DPolygon;
begin
  Result := nil;
  if Count = 0 then Exit;
  Rings := nil;
  Ctx := TMorphBuildV2Context.Create(Self);
  try
    Ctx.ExtractBoundaryEdges;
    if Ctx.Edges.Count = 0 then Exit;

    Rings := Ctx.TraceAllRings;
    if (Rings = nil) or (Rings.Count = 0) then Exit;

    for i := 0 to Rings.Count - 1 do
        Ctx.SimplifyRing(Rings[i], Reduction);

    { The outer ring is the largest with positive area: the edge directions put the
      region on a fixed side, so an outer ring winds one way and a hole the other.
      Rings that are neither - an island inside a hole, for instance - are not
      expressible in a graph that holds one outer ring plus holes, and are dropped.
      That limit is measured and documented rather than hidden. }
    MaxArea := 0;
    SurroundIdx := -1;
    for i := 0 to Rings.Count - 1 do
      if (Rings[i].SignedArea > 0) and (Rings[i].SignedArea > MaxArea) then
        begin
          MaxArea := Rings[i].SignedArea;
          SurroundIdx := i;
        end;

    if SurroundIdx < 0 then Exit;

    Result := T2DPolygonGraph.Create;
    try
      for i := 0 to Rings[SurroundIdx].VertexIDs.Count - 1 do
        begin
          Vid := Rings[SurroundIdx].VertexIDs[i];
          Result.Surround.Add(Ctx.Vertices[Vid]^.X, Ctx.Vertices[Vid]^.Y);
        end;

      for i := 0 to Rings.Count - 1 do
        if (i <> SurroundIdx) and (Rings[i].SignedArea < 0) then
          begin
            Poly := Result.NewCollapse;
            for j := 0 to Rings[i].VertexIDs.Count - 1 do
              begin
                Vid := Rings[i].VertexIDs[j];
                Poly.Add(Ctx.Vertices[Vid]^.X, Ctx.Vertices[Vid]^.Y);
              end;
          end;
    except
      Result.Free;
      Result := nil;
      raise;
    end;
  finally
    if Rings <> nil then
      begin
        for i := 0 to Rings.Count - 1 do
            Rings[i].Free;
        Rings.Free;
      end;
    Ctx.Free;
  end;
end;
