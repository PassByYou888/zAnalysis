unit Z.Industry.Holes;

{
  Holes in a real photograph of knitted fabric.

  A hole in a knit is simply the darkest thing in the frame: the yarn is lit,
  the hole goes through to shadow.  So the chain is a dark threshold, a close
  to repair the seams that a single dark stitch breaks, connected components,
  area to equivalent diameter, and a diameter gate that separates a moth hole
  from the little gaps the knit itself leaves between stitches.

  Two numbers matter to the mill: how many holes are big enough to be a defect,
  and where they are, because a cut piece is cheaper than a whole garment.

  English only in code and comments, as everywhere in this library.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Inspect;

type
  THole = record
    CX, CY: Double;
    AreaPx: Double;
    { diameter of the disc with the same area, pixels }
    EqDiaPx: Double;
    { 4*pi*area / perimeter^2: 1.0 is a disc, small means ragged }
    Circ: Double;
    MinX, MinY, MaxX, MaxY: Integer;
    { big enough to be a defect rather than a gap between stitches }
    Moth: Boolean;
  end;

  THoleSet = record
    Width, Height: Integer;
    Count: Integer;
    MothCount: Integer;
    KnitCount: Integer;
    DarkFrac: Double;
    { the biggest hole, and the mean diameter of the moth holes }
    BigEqDiaPx: Double;
    MeanMothDiaPx: Double;
    Holes: array of THole;
  end;

const
  { a hole is darker than this share of full scale }
  HoDark = 0.24;
  { one close repairs the dark stitch seams that split one hole into three }
  HoCloseSteps = 1;
  { anything smaller than this is noise, not a hole }
  HoMinArea = 90.0;
  { a hole wider than this in pixels is a moth hole, not a knit gap }
  HoMothDiaPx = 20.0;
  { the yarn in this crop sits around this grey level }
  HoYarnLo = 0.05;
  HoYarnSpan = 0.90;

{ 1 where the pixel is darker than HoDark }
function HoMaskOf(const Img: TInImage; const Dark: Double = HoDark): TInImage;
{ holes with area and shape, graded into moth holes and knit gaps }
function HoHolesOf(const Img: TInImage; const Dark: Double = HoDark): THoleSet;
{ what one cut piece costs when it carries a moth hole }
function HoPieceLoss(const Holes: THoleSet; const YuanPerPiece: Double): Double;

implementation

uses
  Z.Industry.RebarEnds;

function HoMaskOf(const Img: TInImage; const Dark: Double): TInImage;
var
  X, Y: Integer;
  M: TInImage;
begin
  FillChar(Result, SizeOf(Result), 0);
  if not InImageValid(Img) then
    Exit;
  M := InImageMake(Img.Width, Img.Height);
  if not InImageValid(M) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] < Dark then
        M.Data[Y * Img.Width + X] := 1.0
      else
        M.Data[Y * Img.Width + X] := 0.0;
  Result := ReClose(M, HoCloseSteps);
end;

function HoHolesOf(const Img: TInImage; const Dark: Double): THoleSet;
var
  Mask: TInImage;
  Label_: array of Integer;
  X, Y, K, L, N, Cols, Rows, On, Perim: Integer;
  Stack: array of Integer;
  Q, Idx, PX, PY: Integer;
  SumX, SumY, MinX, MinY, MaxX, MaxY: Integer;
  Area, Dia, Cc: Double;
  Dx, Dy: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Holes := nil;
  if not InImageValid(Img) then
    Exit;
  Result.Width := Img.Width;
  Result.Height := Img.Height;
  Mask := HoMaskOf(Img, Dark);
  if not InImageValid(Mask) then
    Exit;
  Cols := Mask.Width;
  Rows := Mask.Height;

  On := 0;
  for K := 0 to Cols * Rows - 1 do
    if Mask.Data[K] > 0.5 then
      Inc(On);
  Result.DarkFrac := On / (Cols * Rows);

  SetLength(Label_, Cols * Rows);
  for K := 0 to Cols * Rows - 1 do
    Label_[K] := 0;

  N := 0;
  SetLength(Stack, Cols * Rows);
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        K := Y * Cols + X;
        if (Mask.Data[K] <= 0.5) or (Label_[K] <> 0) then
          Continue;
        Inc(N);
        L := 0;
        Stack[0] := K;
        Label_[K] := N;
        Q := 1;
        SumX := 0;
        SumY := 0;
        MinX := X;
        MaxX := X;
        MinY := Y;
        MaxY := Y;
        while Q > 0 do
          begin
            Dec(Q);
            Idx := Stack[Q];
            Inc(L);
            PX := Idx mod Cols;
            PY := Idx div Cols;
            Inc(SumX, PX);
            Inc(SumY, PY);
            if PX < MinX then
              MinX := PX;
            if PX > MaxX then
              MaxX := PX;
            if PY < MinY then
              MinY := PY;
            if PY > MaxY then
              MaxY := PY;
            for Dy := -1 to 1 do
              for Dx := -1 to 1 do
                if (Dx <> 0) or (Dy <> 0) then
                  if (PX + Dx >= 0) and (PX + Dx < Cols) and (PY + Dy >= 0)
                    and (PY + Dy < Rows) then
                    if (Mask.Data[(PY + Dy) * Cols + PX + Dx] > 0.5)
                      and (Label_[(PY + Dy) * Cols + PX + Dx] = 0) then
                      begin
                        Label_[(PY + Dy) * Cols + PX + Dx] := N;
                        Stack[Q] := (PY + Dy) * Cols + PX + Dx;
                        Inc(Q);
                      end;
          end;

        Area := L;
        { perimeter: a pixel on the border of the component counts as border }
        Perim := 0;
        for PY := MinY to MaxY do
          for PX := MinX to MaxX do
            if Label_[PY * Cols + PX] = N then
              if (PX = 0) or (PX = Cols - 1) or (PY = 0) or (PY = Rows - 1)
                or (Label_[PY * Cols + PX - 1] <> N)
                or (Label_[PY * Cols + PX + 1] <> N)
                or (Label_[(PY - 1) * Cols + PX] <> N)
                or (Label_[(PY + 1) * Cols + PX] <> N) then
                Inc(Perim);

        if Area < HoMinArea then
          Continue;

        Dia := 2 * Sqrt(Area / Pi);
        if Perim > 0 then
          Cc := 4 * Pi * Area / (Perim * Perim)
        else
          Cc := 0;

        SetLength(Result.Holes, Length(Result.Holes) + 1);
        with Result.Holes[High(Result.Holes)] do
          begin
            CX := SumX / Area;
            CY := SumY / Area;
            AreaPx := Area;
            EqDiaPx := Dia;
            Circ := Cc;
            MinX := MinX;
            MinY := MinY;
            MaxX := MaxX;
            MaxY := MaxY;
            Moth := Dia >= HoMothDiaPx;
          end;
      end;

  Result.Count := Length(Result.Holes);
  Result.MothCount := 0;
  Result.KnitCount := 0;
  Result.BigEqDiaPx := 0;
  Result.MeanMothDiaPx := 0;
  for K := 0 to Result.Count - 1 do
    begin
      if Result.Holes[K].Moth then
        begin
          Inc(Result.MothCount);
          Result.MeanMothDiaPx := Result.MeanMothDiaPx
            + Result.Holes[K].EqDiaPx;
        end
      else
        Inc(Result.KnitCount);
      if Result.Holes[K].EqDiaPx > Result.BigEqDiaPx then
        Result.BigEqDiaPx := Result.Holes[K].EqDiaPx;
    end;
  if Result.MothCount > 0 then
    Result.MeanMothDiaPx := Result.MeanMothDiaPx / Result.MothCount;
end;

function HoPieceLoss(const Holes: THoleSet; const YuanPerPiece: Double): Double;
begin
  { a moth hole in a cut piece means the piece is demoted, one piece per hole }
  Result := Holes.MothCount * YuanPerPiece;
end;

end.
