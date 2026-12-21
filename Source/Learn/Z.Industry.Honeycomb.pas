{ Honeycomb paperboard: cell edge, wall thickness and open area from one
  cross-section photograph.

  The cells are dark wells behind a light wall, so a single threshold gives the
  holes. Each hole is measured as a regular hexagon: area = 2.598 * edge^2, so
  the edge comes from the area alone, which is why an oblique photograph still
  gives a usable number - the area is the area.

  What the trade argues about: the cell edge decides both the compressive
  strength and the paper weight, and it is the one number nobody measures at
  the goods-in door. A board with the wrong edge passes the eye and fails the
  pallet.

  All numbers are pixels. Millimetres need a scale in the frame; the demo
  states its assumption once and uses it only for the price model. }

unit Z.Industry.Honeycomb;


{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Inspect, Z.Industry.RebarEnds;

type
  THcVec = array of Double;

  THcCell = record
    AreaPx: Double;
    Cx, Cy: Double;
    EdgePx: Double;        { equivalent regular hexagon edge }
    Fill: Double;          { area over bounding box }
    OnBorder: Boolean;
  end;

  THcGrid = record
    Width, Height: Integer;
    Threshold: Double;
    Cells: Integer;          { holes that passed the area gate }
    BorderCells: Integer;    { holes touched by the crop edge: measured, flagged }
    EdgePx: Double;          { median edge }
    EdgeMeanPx: Double;
    EdgeCv: Double;          { standard deviation over mean }
    WallPx: Double;          { median light run between two holes, pixels }
    DarkShare: Double;       { share of the frame that is hole }
    PitchPx: Double;         { edge * sqrt(3): centre distance across flats }
    CellAreaPx: Double;      { median hole area }
    Cells2D: array of THcCell;   { per cell, for the picture }
    Valid: Boolean;
    Message: string;
  end;

const
  { a hole in this photograph is darker than this; the walls are paper bright }
  HcThrDefault = 0.38;
  { holes smaller than this are grit in the wall, not a cell }
  HcMinAreaPx = 400.0;
  { a regular hexagon: area = 2.598 * edge^2 }
  HcHexFactor = 2.5980762;
  { the board the price model compares against: this share of the frame was
    open on the reference board }
  HcNominalOpen = 0.55;
  { declared model: paper weight grows as the wall becomes thicker relative to
    the edge, i.e. as (1 - open area) }
  HcBoardGramPerM2 = 850.0;
  HcBoxM2 = 0.80;
  HcPaperYuanPerKg = 4.5;
  { verdict gates }
  HcMaxCv = 0.35;
  HcMinOpen = 0.40;

{ one byte per pixel, header "G8 <w> <h>" then the samples }
function HcLoad(const FileName: string; out W, H: Integer): TInImage;
{ dark holes on a light wall }
function HcMaskOf(const Img: TInImage; const Thr: Double): TInImage;
function HcGridOf(const Img: TInImage; const Thr: Double): THcGrid;
{ area of a regular hexagon to its edge }
function HcEdgeOfArea(const AreaPx: Double): Double;
function HcVerdict(const Grid: THcGrid): string;
function HcMedian(const V: array of Double): Double;
function HcPercentile(const V: array of Double; const P: Double): Double;
{ paper weight per square metre implied by the measured open area, grams }
function HcWeightPerM2(const Grid: THcGrid): Double;
{ yuan of paper a thousand boxes carry when the wall is thicker than nominal }
function HcPaperCostPer1000(const Grid: THcGrid; const NominalOpen: Double): Double;

implementation

function HcLoad(const FileName: string; out W, H: Integer): TInImage;
begin
  Result := ReLoadGray8(FileName, W, H);
end;

function HcMaskOf(const Img: TInImage; const Thr: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not Img.Valid then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] < Thr then
        Result.Data[Y * Img.Width + X] := 1
      else
        Result.Data[Y * Img.Width + X] := 0;
end;

function HcEdgeOfArea(const AreaPx: Double): Double;
begin
  if AreaPx <= 0 then
    Result := 0
  else
    Result := Sqrt(AreaPx / HcHexFactor);
end;

function HcMedian(const V: array of Double): Double;
begin
  Result := HcPercentile(V, 0.5);
end;

function HcPercentile(const V: array of Double; const P: Double): Double;
var
  Buf: THcVec;
  I, J: Integer;
  T, PP: Double;
begin
  Result := 0;
  if Length(V) = 0 then
    Exit;
  SetLength(Buf, Length(V));
  for I := 0 to High(V) do
    Buf[I] := V[I];
  for I := 0 to High(Buf) - 1 do
    for J := I + 1 to High(Buf) do
      if Buf[J] < Buf[I] then
        begin
          T := Buf[I];
          Buf[I] := Buf[J];
          Buf[J] := T;
        end;
  PP := P;
  if PP < 0 then
    PP := 0;
  if PP > 1 then
    PP := 1;
  Result := Buf[Round((Length(Buf) - 1) * PP)];
end;

function HcGridOf(const Img: TInImage; const Thr: Double): THcGrid;
var
  M: TInImage;
  Blobs: TEndBlobs;
  I, Run, X, Y: Integer;
  Edges, Walls: THcVec;
  Sum, SumSq, Dark: Double;
begin
  Result := Default(THcGrid);
  if Thr <= 0 then
    Result.Threshold := ReOtsu(Img)
  else
    Result.Threshold := Thr;
  Result.Width := Img.Width;
  Result.Height := Img.Height;
  Result.Valid := False;
  if not Img.Valid then
    begin
      Result.Message := 'empty frame';
      Exit;
    end;

  M := HcMaskOf(Img, Result.Threshold);
  try
    Blobs := ReBlobsOf(M);
    SetLength(Edges, 0);
    Sum := 0;
    SumSq := 0;
    Dark := 0;
    for Y := 0 to Img.Height - 1 do
      for X := 0 to Img.Width - 1 do
        if M.Data[Y * Img.Width + X] = 1 then
          Dark := Dark + 1;
    Result.DarkShare := Dark / (Img.Width * Img.Height);

    for I := 0 to High(Blobs) do
      if Blobs[I].AreaPx >= HcMinAreaPx then
        begin
          SetLength(Edges, Length(Edges) + 1);
          Edges[High(Edges)] := HcEdgeOfArea(Blobs[I].AreaPx);
          SetLength(Result.Cells2D, Length(Result.Cells2D) + 1);
          Result.Cells2D[High(Result.Cells2D)].AreaPx := Blobs[I].AreaPx;
          Result.Cells2D[High(Result.Cells2D)].Cx := Blobs[I].CX;
          Result.Cells2D[High(Result.Cells2D)].Cy := Blobs[I].CY;
          Result.Cells2D[High(Result.Cells2D)].EdgePx := HcEdgeOfArea(Blobs[I].AreaPx);
          if (Blobs[I].MinX <= 0) or (Blobs[I].MinY <= 0) or
            (Blobs[I].MaxX >= Img.Width - 1) or (Blobs[I].MaxY >= Img.Height - 1) then
            Result.BorderCells := Result.BorderCells + 1;
          Sum := Sum + Edges[High(Edges)];
          SumSq := SumSq + Sqr(Edges[High(Edges)]);
        end;
    Result.Cells := Length(Edges);
    if Result.Cells < 6 then
      begin
        Result.Message := 'too few cells closed by the crop';
        Exit;
      end;

    Result.EdgePx := HcMedian(Edges);
    Result.EdgeMeanPx := Sum / Result.Cells;
    if Result.EdgeMeanPx > 0 then
      Result.EdgeCv := Sqrt(Max(0, SumSq / Result.Cells - Sqr(Result.EdgeMeanPx)))
        / Result.EdgeMeanPx;
    Result.PitchPx := Result.EdgePx * 1.7320508;
    Result.CellAreaPx := HcHexFactor * Sqr(Result.EdgePx);

    { wall thickness: light runs between two dark runs, row by row and column by
      column; the median over both directions is the wall the buyer can see }
    SetLength(Walls, 0);
    for Y := 0 to Img.Height - 1 do
      begin
        Run := 0;
        for X := 0 to Img.Width - 1 do
          begin
            if M.Data[Y * Img.Width + X] = 0 then
              Inc(Run)
            else
              begin
                if (Run > 0) and (Run < 40) then
                  begin
                    SetLength(Walls, Length(Walls) + 1);
                    Walls[High(Walls)] := Run;
                  end;
                Run := 0;
              end;
          end;
      end;
    for X := 0 to Img.Width - 1 do
      begin
        Run := 0;
        for Y := 0 to Img.Height - 1 do
          begin
            if M.Data[Y * Img.Width + X] = 0 then
              Inc(Run)
            else
              begin
                if (Run > 0) and (Run < 40) then
                  begin
                    SetLength(Walls, Length(Walls) + 1);
                    Walls[High(Walls)] := Run;
                  end;
                Run := 0;
              end;
          end;
      end;
    if Length(Walls) > 0 then
      Result.WallPx := HcMedian(Walls);

    Result.Valid := True;
    Result.Message := 'ok';
  finally
    M := Default(TInImage);
  end;
end;

function HcVerdict(const Grid: THcGrid): string;
begin
  if not Grid.Valid then
    begin
      Result := '格型没读到：裁片不是正对的截面';
      Exit;
    end;
  if Grid.EdgeCv > HcMaxCv then
    Result := '格型不匀（边长大起大落，压溃先从稀格开始）'
  else if Grid.DarkShare < HcNominalOpen - 0.04 then
    Result := '开孔率偏低（壁厚偏厚，克重高、成本高）'
  else if Grid.DarkShare > HcNominalOpen + 0.10 then
    Result := '开孔率偏高（壁薄，堆码抗压不足）'
  else
    Result := '格型规整';
end;

function HcWeightPerM2(const Grid: THcGrid): Double;
begin
  { declared model: the paper in a board is the part that is not open, scaled to
    the reference board, so a board at the nominal open area reports 850 }
  Result := HcBoardGramPerM2 * (1 - Grid.DarkShare) / (1 - HcNominalOpen);
end;

function HcPaperCostPer1000(const Grid: THcGrid; const NominalOpen: Double): Double;
var
  NowKg, NomKg: Double;
begin
  Result := 0;
  if (Grid.DarkShare <= 0) or (NominalOpen <= 0) then
    Exit;
  NowKg := HcWeightPerM2(Grid) / 1000 * HcBoxM2;
  NomKg := HcBoardGramPerM2 * (1 - NominalOpen) / (1 - HcNominalOpen) / 1000 * HcBoxM2;
  Result := (NowKg - NomKg) * 1000 * HcPaperYuanPerKg;
end;

end.








