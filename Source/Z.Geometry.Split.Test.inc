procedure Test_Z_Geometry2D_Split_Run;
var
  Poly, Hull, OuterPoly, InnerPoly: TV2L;
  BB: TRectV2;
  Cen: TVec2;
  V1, V2, V3, V4: TTriVertex2D_;
  Graph: TGraph2D_;
  DMesh: TDelaunayMesh2D_;
  QMesh: TQualityMesh2D_;
  TMesh: TTriangulationMesh2D_;
  TriList: TTriangleList;
  I: Integer;
  Area, MinAng: Double;

  procedure Log(const S: string);
  begin
    DoStatus(S);
  end;

  procedure PhaseHeader(const S: string);
  begin
    Log('[Test] ' + S);
  end;

  procedure PassPhase(const S: string);
  begin
    Log('[Test]   PASS (' + S + ')');
  end;

  procedure FailPhase(const S, Reason: string);
  begin
    Log('[Test]   FAIL (' + S + '): ' + Reason);
  end;

  function FmtF(V: Double): string;
  begin
    Result := PFormat('%.4f', [V]);
  end;

  function AlmostEq(A, B, Eps: Double): Boolean;
  begin
    Result := Abs(A - B) <= Eps;
  end;

begin
  Log('[Test] ========== Z.Geometry2D Self-Test ==========');

  PhaseHeader('Phase 1: TV2L basics');
  Poly := TV2L.Create;
  try
    Poly.Add(0, 0);
    Poly.Add(100, 0);
    Poly.Add(100, 100);
    Poly.Add(0, 100);

    Log('[Test]   Count=' + umlIntToStr(Poly.Count));
    BB := Poly.BoundBox;
    Log('[Test]   BoundingBox=(' + FmtF(BB[0][0]) + ',' + FmtF(BB[0][1]) +
        ')-(' + FmtF(BB[1][0]) + ',' + FmtF(BB[1][1]) + ')');
    Area := Poly.Area;
    Log('[Test]   Area=' + FmtF(Area) + ' (expected 10000.0000)');
    Cen := Poly.Centroid;
    Log('[Test]   Centroid=(' + FmtF(Cen[0]) + ',' + FmtF(Cen[1]) + ')');
    Log('[Test]   InHere(50,50)=' + if_(Poly.InHere(vec2(50, 50)), 'True', 'False'));
    Log('[Test]   InHere(150,50)=' + if_(Poly.InHere(vec2(150, 50)), 'True', 'False'));

    if AlmostEq(Area, 10000, 1E-2)
      and Poly.InHere(vec2(50, 50))
      and not Poly.InHere(vec2(150, 50)) then
        PassPhase('Phase 1')
    else
        FailPhase('Phase 1', 'Area/InHere mismatch');

    PhaseHeader('Phase 2: ConvexHull');
    Hull := TV2L.Create;
    try
      Poly.ConvexHull(Hull);
      Log('[Test]   HullCount=' + umlIntToStr(Hull.Count));
      if Hull.Count = 4 then
          PassPhase('Phase 2')
      else
          FailPhase('Phase 2', 'HullCount <> 4');
    finally
        Hull.Free;
    end;
  finally
      Poly.Free;
  end;

  PhaseHeader('Phase 3: Delaunay mesh on square');
  Graph := TGraph2D_.Create;
  try
    V1 := TTriVertex2D_.CreateWithCoords(0, 0);
    V2 := TTriVertex2D_.CreateWithCoords(100, 0);
    V3 := TTriVertex2D_.CreateWithCoords(100, 100);
    V4 := TTriVertex2D_.CreateWithCoords(0, 100);
    Graph.Vertices.Add(V1);
    Graph.Vertices.Add(V2);
    Graph.Vertices.Add(V3);
    Graph.Vertices.Add(V4);
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V1, V2));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V2, V3));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V3, V4));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V4, V1));

    DMesh := TDelaunayMesh2D_.Create;
    try
      DMesh.Precision := 1E-3;
      DMesh.AddGraph(Graph);
      DMesh.Triangulate(rsOutside);

      Log('[Test]   Vertices=' + umlIntToStr(DMesh.Vertices.Count));
      Log('[Test]   Triangles=' + umlIntToStr(DMesh.Triangles.Count));
      Log('[Test]   SignedArea=' + FmtF(DMesh.SignedArea));
      Log('[Test]   AbsoluteArea=' + FmtF(DMesh.AbsoluteArea));
      Log('[Test]   IsDelaunay=' + if_(DMesh.IsDelaunay, 'True', 'False'));
      Log('[Test]   SwapCount=' + umlIntToStr(DMesh.SwapCount));
      Log('[Test]   CircleCalcCount=' + umlIntToStr(DMesh.CircleCalcCount));

      if (DMesh.Triangles.Count = 2)
        and AlmostEq(DMesh.AbsoluteArea, 10000, 1E-2)
        and DMesh.IsDelaunay then
          PassPhase('Phase 3')
      else
          FailPhase('Phase 3', 'Triangle/Area/Delaunay mismatch');
    finally
        DMesh.Free;
    end;
  finally
      Graph.Free;
  end;

  PhaseHeader('Phase 4: Quality mesh on square');
  Graph := TGraph2D_.Create;
  try
    V1 := TTriVertex2D_.CreateWithCoords(0, 0);
    V2 := TTriVertex2D_.CreateWithCoords(100, 0);
    V3 := TTriVertex2D_.CreateWithCoords(100, 100);
    V4 := TTriVertex2D_.CreateWithCoords(0, 100);
    Graph.Vertices.Add(V1);
    Graph.Vertices.Add(V2);
    Graph.Vertices.Add(V3);
    Graph.Vertices.Add(V4);
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V1, V2));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V2, V3));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V3, V4));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V4, V1));

    QMesh := TQualityMesh2D_.Create;
    try
      QMesh.Precision := 1E-3;
      QMesh.MinimumAngle := 30;
      QMesh.MinimumSegmentLength := 1;
      QMesh.MaximumElementSize := 0;
      QMesh.AddGraph(Graph);
      QMesh.Triangulate(rsOutside);

      MinAng := QMesh.MinimumAngleInMesh;
      Log('[Test]   Triangles=' + umlIntToStr(QMesh.Triangles.Count));
      Log('[Test]   MinAngle=' + FmtF(MinAng) + ' (>= 29.5000 expected)');
      Log('[Test]   SteinerPoints=' + umlIntToStr(QMesh.SteinerPoints.Count));
      Log('[Test]   IsDelaunay=' + if_(QMesh.IsDelaunay, 'True', 'False'));
      Log('[Test]   DegenerateTriangles=' + umlIntToStr(QMesh.DegenerateTriangleCount));

      if (MinAng >= 29.5) and QMesh.IsDelaunay then
          PassPhase('Phase 4')
      else
          FailPhase('Phase 4', 'MinAngle/Delaunay mismatch');
    finally
        QMesh.Free;
    end;
  finally
      Graph.Free;
  end;

  PhaseHeader('Phase 5: TTriangleList.BuildTriangle (square)');
  Poly := TV2L.Create;
  try
    Poly.Add(0, 0);
    Poly.Add(100, 0);
    Poly.Add(100, 100);
    Poly.Add(0, 100);
    TriList := TTriangleList.Create;
    try
      TriList.BuildTriangle(Poly);
      Log('[Test]   TriCount=' + umlIntToStr(TriList.Count));
      if TriList.Count = 2 then
          PassPhase('Phase 5')
      else
          FailPhase('Phase 5', 'TriCount <> 2');
    finally
        TriList.Free;
    end;
  finally
      Poly.Free;
  end;

  PhaseHeader('Phase 6: DetectRegions with hole (EvenOdd)');
  OuterPoly := TV2L.Create;
  InnerPoly := TV2L.Create;
  try
    OuterPoly.Add(0, 0);
    OuterPoly.Add(100, 0);
    OuterPoly.Add(100, 100);
    OuterPoly.Add(0, 100);

    InnerPoly.Add(30, 30);
    InnerPoly.Add(30, 70);
    InnerPoly.Add(70, 70);
    InnerPoly.Add(70, 30);

    Graph := TGraph2D_.Create;
    try
      for I := 0 to OuterPoly.Count - 1 do
          Graph.Vertices.Add(TTriVertex2D_.CreateWithCoords(OuterPoly[I]^[0], OuterPoly[I]^[1]));
      for I := 0 to OuterPoly.Count - 1 do
          Graph.Segments.Add(TSegment2D_.CreateWithVertices(
            Graph.Vertices[I],
            Graph.Vertices[(I + 1) mod OuterPoly.Count]));

      for I := 0 to InnerPoly.Count - 1 do
          Graph.Vertices.Add(TTriVertex2D_.CreateWithCoords(InnerPoly[I]^[0], InnerPoly[I]^[1]));
      for I := 0 to InnerPoly.Count - 1 do
          Graph.Segments.Add(TSegment2D_.CreateWithVertices(
            Graph.Vertices[OuterPoly.Count + I],
            Graph.Vertices[OuterPoly.Count + ((I + 1) mod InnerPoly.Count)]));

      TMesh := TTriangulationMesh2D_.Create;
      try
        TMesh.Precision := 1E-3;
        TMesh.AddGraph(Graph);
        TMesh.Triangulate(rsEvenOdd);

        Log('[Test]   Regions=' + umlIntToStr(TMesh.Regions.Count));
        for I := 0 to TMesh.Regions.Count - 1 do
            Log('[Test]   Region[' + umlIntToStr(I) + ']: Winding=' +
              umlIntToStr(TMesh.Regions[I].WindingNumber) +
              ' Outer=' + if_(TMesh.Regions[I].IsOuterRegion, 'True', 'False'));
        Log('[Test]   Triangles=' + umlIntToStr(TMesh.Triangles.Count));
        Area := TMesh.AbsoluteArea;
        Log('[Test]   AbsoluteArea=' + FmtF(Area) + ' (expected 8400.0000)');

        if AlmostEq(Area, 8400, 1.0) and (TMesh.Regions.Count >= 2) then
            PassPhase('Phase 6')
        else
            FailPhase('Phase 6', 'Area/Regions mismatch');
      finally
          TMesh.Free;
      end;
    finally
        Graph.Free;
    end;
  finally
    OuterPoly.Free;
    InnerPoly.Free;
  end;

  Log('[Test] ========== All phases completed ==========');
end;

procedure Test_Z_Geometry2D_Stplit_Extended;
var
  Graph: TGraph2D_;
  DMesh: TDelaunayMesh2D_;
  QMesh: TQualityMesh2D_;
  TMesh: TTriangulationMesh2D_;
  Mesh: TTriMesh2D_;
  V1, V2, V3, V5: TTriVertex2D_;
  I: Integer;
  AreaA, AreaB, AreaC, AreaD, MinAng: Double;
  BeforeND, ForcedND, AfterND, SkipCount: Integer;
  Caught: Boolean;
  ErrMsg: string;
  Results: array [1 .. 6] of Boolean;

  procedure Log(const S: string);
  begin
    DoStatus(S);
  end;

  procedure PhaseHeader(const S: string);
  begin
    Log('[ExtTest] ' + S);
  end;

  function FmtF(V: Double): string;
  begin
    Result := PFormat('%.4f', [V]);
  end;

  function AlmostEq(A, B, Eps: Double): Boolean;
  begin
    Result := Abs(A - B) <= Eps;
  end;

  procedure BuildSquareGraph(G: TGraph2D_; Size: Double);
  var
    A, B, C, D: TTriVertex2D_;
  begin
    A := TTriVertex2D_.CreateWithCoords(0, 0);
    B := TTriVertex2D_.CreateWithCoords(Size, 0);
    C := TTriVertex2D_.CreateWithCoords(Size, Size);
    D := TTriVertex2D_.CreateWithCoords(0, Size);
    G.Vertices.Add(A);
    G.Vertices.Add(B);
    G.Vertices.Add(C);
    G.Vertices.Add(D);
    G.Segments.Add(TSegment2D_.CreateWithVertices(A, B));
    G.Segments.Add(TSegment2D_.CreateWithVertices(B, C));
    G.Segments.Add(TSegment2D_.CreateWithVertices(C, D));
    G.Segments.Add(TSegment2D_.CreateWithVertices(D, A));
  end;

  procedure BuildHoleGraph(G: TGraph2D_; HoleCCW: Boolean);
  var
    A, B, C, D, E, F, H, J: TTriVertex2D_;
  begin
    A := TTriVertex2D_.CreateWithCoords(0, 0);
    B := TTriVertex2D_.CreateWithCoords(100, 0);
    C := TTriVertex2D_.CreateWithCoords(100, 100);
    D := TTriVertex2D_.CreateWithCoords(0, 100);
    G.Vertices.Add(A);
    G.Vertices.Add(B);
    G.Vertices.Add(C);
    G.Vertices.Add(D);
    G.Segments.Add(TSegment2D_.CreateWithVertices(A, B));
    G.Segments.Add(TSegment2D_.CreateWithVertices(B, C));
    G.Segments.Add(TSegment2D_.CreateWithVertices(C, D));
    G.Segments.Add(TSegment2D_.CreateWithVertices(D, A));

    if HoleCCW then
      begin
        E := TTriVertex2D_.CreateWithCoords(30, 30);
        F := TTriVertex2D_.CreateWithCoords(70, 30);
        H := TTriVertex2D_.CreateWithCoords(70, 70);
        J := TTriVertex2D_.CreateWithCoords(30, 70);
      end
    else
      begin
        E := TTriVertex2D_.CreateWithCoords(30, 30);
        F := TTriVertex2D_.CreateWithCoords(30, 70);
        H := TTriVertex2D_.CreateWithCoords(70, 70);
        J := TTriVertex2D_.CreateWithCoords(70, 30);
      end;
    G.Vertices.Add(E);
    G.Vertices.Add(F);
    G.Vertices.Add(H);
    G.Vertices.Add(J);
    G.Segments.Add(TSegment2D_.CreateWithVertices(E, F));
    G.Segments.Add(TSegment2D_.CreateWithVertices(F, H));
    G.Segments.Add(TSegment2D_.CreateWithVertices(H, J));
    G.Segments.Add(TSegment2D_.CreateWithVertices(J, E));
  end;

begin
  Log('[ExtTest] ========== Z.Geometry2D Extended Self-Test ==========');
  for I := 1 to 6 do
      Results[I] := False;

  PhaseHeader('Ext-Phase 1: Quality mesh Steiner points (rectangle 100x10)');
  Graph := TGraph2D_.Create;
  try
    V1 := TTriVertex2D_.CreateWithCoords(0, 0);
    V2 := TTriVertex2D_.CreateWithCoords(100, 0);
    V3 := TTriVertex2D_.CreateWithCoords(100, 10);
    V5 := TTriVertex2D_.CreateWithCoords(0, 10);
    Graph.Vertices.Add(V1);
    Graph.Vertices.Add(V2);
    Graph.Vertices.Add(V3);
    Graph.Vertices.Add(V5);
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V1, V2));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V2, V3));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V3, V5));
    Graph.Segments.Add(TSegment2D_.CreateWithVertices(V5, V1));

    QMesh := TQualityMesh2D_.Create;
    try
      QMesh.Precision := 1E-3;
      QMesh.MinimumAngle := 30;
      QMesh.MinimumSegmentLength := 0.1;
      QMesh.MaximumElementSize := 0;
      QMesh.AddGraph(Graph);
      Caught := False;
      ErrMsg := '';
      QMesh.Triangulate(rsOutside);

      if Caught then
        begin
          Log('[ExtTest]   Triangulate raised: ' + ErrMsg);
          Log('[ExtTest]   FAIL (Ext-Phase 1): unexpected exception');
        end
      else
        begin
          MinAng := QMesh.MinimumAngleInMesh;
          Log('[ExtTest]   Triangles=' + umlIntToStr(QMesh.Triangles.Count));
          Log('[ExtTest]   SteinerPoints=' + umlIntToStr(QMesh.SteinerPoints.Count) + ' (>=1 expected)');
          Log('[ExtTest]   MinAngle=' + FmtF(MinAng) + ' (>=29.5 expected)');
          Log('[ExtTest]   IsDelaunay=' + if_(QMesh.IsDelaunay, 'True', 'False'));
          if (QMesh.SteinerPoints.Count > 0) and (MinAng >= 29.5) then
            begin
              Results[1] := True;
              Log('[ExtTest]   PASS (Ext-Phase 1)');
            end
          else
              Log('[ExtTest]   FAIL (Ext-Phase 1): Steiner or MinAngle mismatch');
        end;
    finally
      QMesh.Free;
    end;
  finally
    Graph.Free;
  end;

  PhaseHeader('Ext-Phase 2: ForceDelaunay on rsNone mesh');
  Graph := TGraph2D_.Create;
  try
    BuildSquareGraph(Graph, 100);
    DMesh := TDelaunayMesh2D_.Create;
    try
      DMesh.Precision := 1E-3;
      DMesh.AddGraph(Graph);
      DMesh.Triangulate(rsNone);
      BeforeND := DMesh.NonDelaunayTriangleCount;
      ForcedND := DMesh.ForceDelaunay;
      AfterND := DMesh.NonDelaunayTriangleCount;
      Log('[ExtTest]   BeforeND=' + umlIntToStr(BeforeND));
      Log('[ExtTest]   ForcedND=' + umlIntToStr(ForcedND));
      Log('[ExtTest]   AfterND=' + umlIntToStr(AfterND) + ' (0 expected)');
      if AfterND = 0 then
        begin
          Results[2] := True;
          Log('[ExtTest]   PASS (Ext-Phase 2)');
        end
      else
          Log('[ExtTest]   FAIL (Ext-Phase 2): ForceDelaunay not converged');
    finally
      DMesh.Free;
    end;
  finally
    Graph.Free;
  end;

  PhaseHeader('Ext-Phase 3: rsEvenOdd vs rsNonZero vs rsNegative vs rsNone (hole CCW)');
  Graph := TGraph2D_.Create;
  try
    BuildHoleGraph(Graph, True);

    TMesh := TTriangulationMesh2D_.Create;
    try
      TMesh.Precision := 1E-3;
      TMesh.AddGraph(Graph);
      TMesh.Triangulate(rsEvenOdd);
      AreaA := TMesh.AbsoluteArea;
    finally
      TMesh.Free;
    end;

    TMesh := TTriangulationMesh2D_.Create;
    try
      TMesh.Precision := 1E-3;
      TMesh.AddGraph(Graph);
      TMesh.Triangulate(rsNonZero);
      AreaB := TMesh.AbsoluteArea;
    finally
      TMesh.Free;
    end;

    TMesh := TTriangulationMesh2D_.Create;
    try
      TMesh.Precision := 1E-3;
      TMesh.AddGraph(Graph);
      TMesh.Triangulate(rsNegative);
      AreaC := TMesh.AbsoluteArea;
    finally
      TMesh.Free;
    end;

    TMesh := TTriangulationMesh2D_.Create;
    try
      TMesh.Precision := 1E-3;
      TMesh.AddGraph(Graph);
      TMesh.Triangulate(rsNone);
      AreaD := TMesh.AbsoluteArea;
    finally
      TMesh.Free;
    end;

    Log('[ExtTest]   rsEvenOdd  Area=' + FmtF(AreaA) + ' (hole W=2, odd(2)=False -> hole removed, ~8400)');
    Log('[ExtTest]   rsNonZero  Area=' + FmtF(AreaB) + ' (hole W=2 kept, ~10000)');
    Log('[ExtTest]   rsNegative Area=' + FmtF(AreaC) + ' (hole W=2 not negative, ~10000)');
    Log('[ExtTest]   rsNone     Area=' + FmtF(AreaD) + ' (construction frame kept, >10000)');

    if AlmostEq(AreaA, 8400, 1.0)
      and AlmostEq(AreaB, 10000, 1.0)
      and AlmostEq(AreaC, 10000, 1.0)
      and (AreaD >= 10000) then
      begin
        Results[3] := True;
        Log('[ExtTest]   PASS (Ext-Phase 3)');
      end
    else
        Log('[ExtTest]   FAIL (Ext-Phase 3): fill-rule result mismatch');
  finally
    Graph.Free;
  end;

  PhaseHeader('Ext-Phase 4: Duplicate vertex handling');
  Graph := TGraph2D_.Create;
  try
    BuildSquareGraph(Graph, 100);
    V5 := TTriVertex2D_.CreateWithCoords(0, 0);
    Graph.Vertices.Add(V5);
    DMesh := TDelaunayMesh2D_.Create;
    try
      DMesh.Precision := 1E-3;
      DMesh.AddGraph(Graph);
      DMesh.Triangulate(rsOutside);
      SkipCount := DMesh.VertexSkipCount;
      Log('[ExtTest]   VertexSkipCount=' + umlIntToStr(SkipCount) + ' (>=1 expected)');
      Log('[ExtTest]   Triangles=' + umlIntToStr(DMesh.Triangles.Count));
      if SkipCount >= 1 then
        begin
          Results[4] := True;
          Log('[ExtTest]   PASS (Ext-Phase 4)');
        end
      else
          Log('[ExtTest]   FAIL (Ext-Phase 4): duplicate vertex not skipped');
    finally
      DMesh.Free;
    end;
  finally
    Graph.Free;
  end;

  PhaseHeader('Ext-Phase 5: ConvexHull collinear detection');
  Mesh := TTriMesh2D_.Create;
  try
    Mesh.Vertices.Add(TTriVertex2D_.CreateWithCoords(0, 0));
    Mesh.Vertices.Add(TTriVertex2D_.CreateWithCoords(5, 5));
    Mesh.Vertices.Add(TTriVertex2D_.CreateWithCoords(10, 10));
    Caught := False;
    ErrMsg := '';
    Mesh.ConvexHull;
    if Caught then
      begin
        Log('[ExtTest]   Caught expected exception: ' + ErrMsg);
        Results[5] := True;
        Log('[ExtTest]   PASS (Ext-Phase 5)');
      end
    else
        Log('[ExtTest]   FAIL (Ext-Phase 5): collinear points not detected');
  finally
    Mesh.Free;
  end;

  PhaseHeader('Ext-Phase 6: Large coordinates NaN check');
  Graph := TGraph2D_.Create;
  try
    BuildSquareGraph(Graph, 1E6);
    DMesh := TDelaunayMesh2D_.Create;
    try
      DMesh.Precision := 1E-3;
      DMesh.AddGraph(Graph);
      DMesh.Triangulate(rsOutside);
      AreaA := DMesh.AbsoluteArea;
      Log('[ExtTest]   Triangles=' + umlIntToStr(DMesh.Triangles.Count));
      Log('[ExtTest]   AbsoluteArea=' + FmtF(AreaA) + ' (expected ~1.0E12)');
      Log('[ExtTest]   IsDelaunay=' + if_(DMesh.IsDelaunay, 'True', 'False'));
      Caught := False;
      for I := 0 to DMesh.Vertices.Count - 1 do
        if Assigned(DMesh.Vertices[I]) and IsNan(vec2(DMesh.Vertices[I].X, DMesh.Vertices[I].Y)) then
            Caught := True;
      if Caught then
          Log('[ExtTest]   FAIL (Ext-Phase 6): NaN detected in vertices')
      else if (AreaA < 1E12 * 0.99) or (AreaA > 1E12 * 1.01) then
          Log('[ExtTest]   FAIL (Ext-Phase 6): area out of range')
      else
        begin
          Results[6] := True;
          Log('[ExtTest]   PASS (Ext-Phase 6)');
        end;
    finally
      DMesh.Free;
    end;
  finally
    Graph.Free;
  end;

  Log('[ExtTest] ========== Summary ==========');
  for I := 1 to 6 do
      Log('[ExtTest]   Phase ' + umlIntToStr(I) + ' : ' + if_(Results[I], 'PASS', 'FAIL'));
  Log('[ExtTest] ========== Extended Self-Test completed ==========');
end;
