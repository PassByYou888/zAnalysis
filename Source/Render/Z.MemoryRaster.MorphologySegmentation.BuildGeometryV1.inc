function TMorphologyPool.BuildGeometryV1(Reduction: TGeoFloat): T2DPolygonGraph;

  function CombineDecision(output_geo: TSegmentationGeometry; p: PMorphologySegData; var destGeo: TSegmentationGeometry; var destSeg: PMorphologySegData): Boolean;
  var
    X: Integer;
    PrevS, NextS: Byte;
  begin
    Result := False;
    if output_geo.Last^.segPtr = p then
        X := output_geo.Last^.X
    else if output_geo.First^.segPtr = p then
        X := output_geo.First^.X
    else
        raiseInfo('error');

    if (p^.LGeometry <> nil) and (p^.LGeometry <> output_geo) and
      ((p^.LGeometry.First^.segPtr = p) or (p^.LGeometry.Last^.segPtr = p)) and (ScanEdge(p^.Y, X, p^.L)) then
      begin
        destGeo := p^.LGeometry;
        destSeg := p;
        Result := True;
        exit;
      end;

    if (p^.RGeometry <> nil) and (p^.RGeometry <> output_geo) and
      ((p^.RGeometry.First^.segPtr = p) or (p^.RGeometry.Last^.segPtr = p)) and (ScanEdge(p^.Y, X, p^.R)) then
      begin
        destGeo := p^.RGeometry;
        destSeg := p;
        Result := True;
        exit;
      end;

    PrevS := 0;
    NextS := 0;
    if (p^.Left <> nil) and (p^.Left^.GroupID = FGroupID) and (p^.Left^.Classify = FClassify) and
      (p^.Left^.RGeometry <> nil) and (p^.Left^.RGeometry <> output_geo) and (ScanEdge(p^.Y, X, p^.Left^.R)) and
      ((p^.Left^.RGeometry.First^.segPtr = p^.Left) or (p^.Left^.RGeometry.Last^.segPtr = p^.Left)) then
      begin
        inc(PrevS);
        if (p^.Left^.LGeometry <> nil) and (p^.Left^.LGeometry <> output_geo) then
            inc(PrevS);
      end;

    if (p^.Right <> nil) and (p^.Right^.GroupID = FGroupID) and (p^.Right^.Classify = FClassify) and
      (p^.Right^.LGeometry <> nil) and (p^.Right^.LGeometry <> output_geo) and (ScanEdge(p^.Y, X, p^.Right^.L)) and
      ((p^.Right^.LGeometry.First^.segPtr = p^.Right) or (p^.Right^.LGeometry.Last^.segPtr = p^.Right)) then
      begin
        inc(NextS);
        if (p^.Right^.RGeometry <> nil) and (p^.Right^.RGeometry <> output_geo) then
            inc(NextS);
      end;

    if (NextS > 0) and (NextS > PrevS) then
      begin
        destGeo := p^.Right^.LGeometry;
        destSeg := p^.Right;
        Result := True;
        exit;
      end;
    if (PrevS > 0) then
      begin
        destGeo := p^.Left^.RGeometry;
        destSeg := p^.Left;
        Result := True;
        exit;
      end;
  end;

  procedure RemoveGeoInfo(OldGeo, NewGeo: TSegmentationGeometry);
  var
    i: Integer;
    p: PMorphologySegData;
  begin
    for i := 0 to Count - 1 do
      begin
        p := Items[i];
        if p^.LGeometry = OldGeo then
            p^.LGeometry := NewGeo;
        if p^.RGeometry = OldGeo then
            p^.RGeometry := NewGeo;
      end;
  end;

  procedure CombineGeometryToSour(sourGeo: TSegmentationGeometry; sourSeg: PMorphologySegData; destGeo: TSegmentationGeometry; destSeg: PMorphologySegData);
  var
    i: Integer;
  begin
    if (sourGeo.First^.segPtr = sourSeg) and (destGeo.First^.segPtr = destSeg) then
      begin
        for i := destGeo.Count - 1 downto 0 do
          with destGeo[i]^ do
              sourGeo.InsertGeo(0, X, Y, segPtr);
        RemoveGeoInfo(destGeo, sourGeo);
      end
    else if (sourGeo.Last^.segPtr = sourSeg) and (destGeo.First^.segPtr = destSeg) then
      begin
        for i := 0 to destGeo.Count - 1 do
          with destGeo[i]^ do
              sourGeo.AddGeo(X, Y, segPtr);
        RemoveGeoInfo(destGeo, sourGeo);
      end
    else if (sourGeo.First^.segPtr = sourSeg) and (destGeo.Last^.segPtr = destSeg) then
      begin
        for i := 0 to destGeo.Count - 1 do
          with destGeo[i]^ do
              sourGeo.InsertGeo(0, X, Y, segPtr);
        RemoveGeoInfo(destGeo, sourGeo);
      end
    else if (sourGeo.Last^.segPtr = sourSeg) and (destGeo.Last^.segPtr = destSeg) then
      begin
        for i := destGeo.Count - 1 downto 0 do
          with destGeo[i]^ do
              sourGeo.AddGeo(X, Y, segPtr);
        RemoveGeoInfo(destGeo, sourGeo);
      end
    else
      begin
        raiseInfo('error');
      end;
  end;

  procedure CombineGeometry(sour_geo, geo_output: TSegmentationGeometry);
  var
    i: Integer;
    destGeo: TSegmentationGeometry;
    destSeg: PMorphologySegData;
  begin
    for i := 0 to sour_geo.Count - 1 do
      with sour_geo[i]^ do
          geo_output.AddGeo(X, Y, segPtr);
    RemoveGeoInfo(sour_geo, geo_output);

    while CombineDecision(geo_output, geo_output.Last^.segPtr, destGeo, destSeg) do
        CombineGeometryToSour(geo_output, geo_output.Last^.segPtr, destGeo, destSeg);

    while CombineDecision(geo_output, geo_output.First^.segPtr, destGeo, destSeg) do
        CombineGeometryToSour(geo_output, geo_output.First^.segPtr, destGeo, destSeg);
  end;

var
  FragObjs, combineObjs: TCore_ObjectList;
  cID: TMorphologyClassify;
  i, j, K: Integer;
  segPtr: PMorphologySegData;
  geo, tmp: TSegmentationGeometry;
  Polygon: T2DPolygon;
  IsCollapse: Boolean;
begin
  Result := nil;
  if Count = 0 then
      exit;

  FragObjs := TCore_ObjectList.Create(True);
  combineObjs := TCore_ObjectList.Create(True);
  cID := FClassify;

  for i := 0 to Count - 1 do
    begin
      segPtr := Items[i];
      segPtr^.LGeometry := nil;
      segPtr^.RGeometry := nil;
    end;

  // left fragment
  for i := 0 to Count - 1 do
    begin
      segPtr := Items[i];
      if segPtr^.LGeometry = nil then
        begin
          geo := TSegmentationGeometry.Create;
          FragObjs.Add(geo);
          segPtr^.LGeometry := geo;
          segPtr^.LGeometry.AddGeo(segPtr^.L, segPtr^.Y, segPtr);
          while (segPtr^.LBot <> nil) and (segPtr^.LBot^.Classify = cID) and (segPtr^.LBot^.GroupID = FGroupID) and
            (segPtr^.LBot^.LGeometry = nil) and (segPtr^.LBot^.LTop = segPtr) do
            begin
              segPtr^.LBot^.LGeometry := segPtr^.LGeometry;
              segPtr := segPtr^.LBot;
              segPtr^.LGeometry.AddGeo(segPtr^.L, segPtr^.Y, segPtr);
            end;
        end;
    end;

  // right fragment
  for i := 0 to Count - 1 do
    begin
      segPtr := Items[i];
      if segPtr^.RGeometry = nil then
        begin
          geo := TSegmentationGeometry.Create;
          FragObjs.Add(geo);
          segPtr^.RGeometry := geo;
          segPtr^.RGeometry.AddGeo(segPtr^.R, segPtr^.Y, segPtr);
          while (segPtr^.RBot <> nil) and (segPtr^.RBot^.Classify = cID) and (segPtr^.RBot^.GroupID = FGroupID) and
            (segPtr^.RBot^.RGeometry = nil) and (segPtr^.RBot^.RTop = segPtr) do
            begin
              segPtr^.RBot^.RGeometry := segPtr^.RGeometry;
              segPtr := segPtr^.RBot;
              segPtr^.RGeometry.AddGeo(segPtr^.R, segPtr^.Y, segPtr);
            end;
        end;
    end;

  // combine fragment
  Result := T2DPolygonGraph.Create;
  if FragObjs.Count > 0 then
    begin
      // build Surround
      geo := FragObjs.First as TSegmentationGeometry;
      tmp := TSegmentationGeometry.Create;
      combineObjs.Add(tmp);
      CombineGeometry(geo, tmp);
      Polygon := Result.Surround;

      // fill surround polygon
      for i := 0 to tmp.Count - 1 do
        with tmp[i]^ do
            Polygon.Add(X, Y);

      // Douglas¨CPeucker optimization
      if Reduction > 0 then
          Polygon.Reduction(Reduction)
      else
          Polygon.RemoveSame;

      // build Collapses
      for j := 1 to FragObjs.Count - 1 do
        begin
          geo := FragObjs[j] as TSegmentationGeometry;
          if ((geo.First^.segPtr^.LGeometry = geo) or (geo.First^.segPtr^.RGeometry = geo)) and
            ((geo.Last^.segPtr^.LGeometry = geo) or (geo.Last^.segPtr^.RGeometry = geo)) then
            begin
              tmp := TSegmentationGeometry.Create;
              combineObjs.Add(tmp);
              CombineGeometry(geo, tmp);

              // check collapse
              IsCollapse := True;
              for i := 0 to tmp.Count - 1 do
                with tmp[i]^ do
                  if not Result.Surround.InHere(Vec2(X, Y)) then
                    begin
                      IsCollapse := False;
                      break;
                    end;

              if IsCollapse then
                begin
                  Polygon := Result.NewCollapse();

                  // fill Collapses polygon
                  for i := 0 to tmp.Count - 1 do
                    with tmp[i]^ do
                        Polygon.Add(X, Y);

                  // Douglas¨CPeucker optimization
                  if Reduction > 0 then
                      Polygon.Reduction(Reduction)
                  else
                      Polygon.RemoveSame;
                end;
            end;
        end;
    end;

  // reset geometry link
  for i := 0 to Count - 1 do
    begin
      segPtr := Items[i];
      segPtr^.LGeometry := nil;
      segPtr^.RGeometry := nil;
    end;

  disposeObject(FragObjs);
  disposeObject(combineObjs);
end;
