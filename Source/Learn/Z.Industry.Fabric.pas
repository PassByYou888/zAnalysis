unit Z.Industry.Fabric;

{
  Industry value 321 - grading a woven piece the way a mill does.

  The pain: every metre of cloth that leaves a mill is inspected on a
  back-lit frame by a human eye.  The rule that decides its grade is
  arithmetic, not taste - a defect is scored one to four points by its
  length, the points of a piece are added up, and the piece is first grade,
  second grade, or a cut piece.  Yet the scoring is done from memory, two
  inspectors on the same roll disagree, and the argument with the buyer is
  settled by whoever is louder.

  What this unit does:
    1. one threshold on the difference from the cloth base finds defects -
       both dark ones (slubs, oil, knots) and bright ones (holes);
    2. labelling gives each defect its own component;
    3. the principal axis of each component gives its length, and area over
       length gives its width - that is the measurement the rule needs;
    4. the four-point rule turns length in millimetres into points, the
       points of the piece into a grade;
    5. what the grade costs is the same arithmetic the mill uses on the
       cutting table.

  One pixel is one millimetre: an 800x500 frame is an 800x500 mm piece of
  cloth, which is what one camera sees in one pass.  All comments in
  English; the demo speaks Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Inspect;

type
  TFbKind = (fbClean, fbLight, fbHeavy);

  TFbDefectKind = (fkSlub, fkWeft, fkHole, fkStain, fkKnot);

  TFbGrade = (fgFirst, fgReview, fgCut);

  TFbDefect = record
    CX, CY: Double;
    AreaPx: Double;
    { length along the principal axis, millimetres }
    LengthMm: Double;
    { area over length, millimetres }
    WidthMm: Double;
    Points: Integer;
    Kind: TFbDefectKind;
    Dark: Boolean;
  end;

  TFbDefects = array of TFbDefect;

  TFbResult = record
    Defects: TFbDefects;
    Count: Integer;
    Points: Integer;
    LongestMm: Double;
    WidestMm: Double;
    ByKind: array[TFbDefectKind] of Integer;
    Grade: TFbGrade;
  end;

  TFbAccount = record
    Metres: Double;
    ManualCost: Double;
    VisionCost: Double;
    CutLoss: Double;
    TotalManual: Double;
    TotalVision: Double;
  end;

const
  FbW = 800;
  FbH = 500;
  { one pixel is one millimetre of cloth }
  FbMmPerPx = 1.0;
  { the undyed cloth sits here; a defect is anything that leaves this band }
  FbBase = 0.62;
  FbDelta = 0.14;
  { components smaller than this are loom vibration, not a defect }
  FbMinArea = 12;
  { four-point rule: length limits in millimetres }
  FbBin2 = 75.0;
  FbBin3 = 150.0;
  FbBin4 = 225.0;
  { points a piece may carry before it is downgraded }
  FbFirstMax = 4;
  FbReviewMax = 8;

  { money, per metre of cloth }
  FbManualPerM = 0.90;
  FbVisionPerM = 0.05;
  { cutting a downgraded piece, per metre }
  FbCutPerM = 2.40;

function FbKindName(const Kind: TFbKind): string;
function FbDefectName(const Kind: TFbDefectKind): string;
function FbGradeName(const Grade: TFbGrade): string;

function FbPointsOf(const LengthMm: Double): Integer;
function FbPlanCount(const Kind: TFbKind): Integer;
function FbPlanKind(const Kind: TFbKind; const Index: Integer): TFbDefectKind;
function FbPlanLength(const Kind: TFbKind; const Index: Integer): Double;
function FbMakePiece(const Kind: TFbKind; const Seed: Cardinal;
  out Placed: Integer): TInImage;
function FbMakeTwin(out Placed: Integer): TInImage;
function FbMaskOf(const Img: TInImage; const Base, Delta: Double): TInImage;
function FbDetect(const Img: TInImage): TFbDefects;
function FbResultOf(const Img: TInImage): TFbResult;
function FbAccount(const Metres: Double; const Cut: Boolean): TFbAccount;

implementation

{ a deterministic generator, so the same seed rebuilds the same piece }
function RndNext(var S: Cardinal): Double;
begin
  S := S * 1103515245 + 12345;
  Result := ((S shr 16) and $7FFF) / 32768.0;
end;

function FbKindName(const Kind: TFbKind): string;
begin
  case Kind of
    fbClean: Result := 'clean';
    fbLight: Result := 'light';
    fbHeavy: Result := 'heavy';
  else
    Result := '?';
  end;
end;

function FbDefectName(const Kind: TFbDefectKind): string;
begin
  case Kind of
    fkSlub: Result := 'slub';
    fkWeft: Result := 'weft';
    fkHole: Result := 'hole';
    fkStain: Result := 'stain';
    fkKnot: Result := 'knot';
  else
    Result := '?';
  end;
end;

function FbGradeName(const Grade: TFbGrade): string;
begin
  case Grade of
    fgFirst: Result := 'first';
    fgReview: Result := 'review';
    fgCut: Result := 'cut';
  else
    Result := '?';
  end;
end;

function FbPointsOf(const LengthMm: Double): Integer;
begin
  if LengthMm <= FbBin2 then
    Result := 1
  else if LengthMm <= FbBin3 then
    Result := 2
  else if LengthMm <= FbBin4 then
    Result := 3
  else
    Result := 4;
end;

{ how many defects of each kind on a piece, and how long they are }
function FbPlanCount(const Kind: TFbKind): Integer;
begin
  case Kind of
    fbClean: Result := 2;
    fbLight: Result := 5;
  else
    Result := 9;
  end;
end;

function FbPlanKind(const Kind: TFbKind; const Index: Integer): TFbDefectKind;
begin
  case Kind of
    fbClean:
      if Index mod 2 = 0 then
        Result := fkKnot
      else
        Result := fkStain;
    fbLight:
      case Index mod 5 of
        0: Result := fkSlub;
        1: Result := fkWeft;
        2: Result := fkHole;
        3: Result := fkStain;
      else
        Result := fkKnot;
      end;
  else
    case Index mod 5 of
      0: Result := fkSlub;
      1: Result := fkWeft;
      2: Result := fkHole;
      3: Result := fkStain;
    else
      Result := fkSlub;
    end;
  end;
end;

function FbPlanLength(const Kind: TFbKind; const Index: Integer): Double;
begin
  case Kind of
    fbClean:
      if Index mod 2 = 0 then
        Result := 18.0
      else
        Result := 32.0;
    fbLight:
      case Index mod 5 of
        0: Result := 60.0;
        1: Result := 88.0;
        2: Result := 26.0;
        3: Result := 40.0;
      else
        Result := 20.0;
      end;
  else
    case Index mod 5 of
      0: Result := 240.0;
      1: Result := 190.0;
      2: Result := 60.0;
      3: Result := 96.0;
    else
      Result := 150.0;
    end;
  end;
end;

{ --- piece synthesis ----------------------------------------------------- }
function FbMakePiece(const Kind: TFbKind; const Seed: Cardinal;
  out Placed: Integer): TInImage;
type
  TBox = record
    X1, Y1, X2, Y2: Double;
  end;
var
  Grid: array of Double;
  Boxes: array of TBox;
  S: Cardinal;
  N, I, P, X, Y, Tries: Integer;
  Kd: TFbDefectKind;
  Len, Wid, CX, CY, V, Half, H2, Ang, T, EX, EY: Double;
  X1, Y1, X2, Y2: Double;
  Ok: Boolean;
begin
  SetLength(Grid, FbW * FbH);
  S := Seed;
  { the cloth: a light base with a fine weave, so the pixels are not flat }
  for Y := 0 to FbH - 1 do
    for X := 0 to FbW - 1 do
      begin
        T := 0.012 * Sin(X * 1.7) + 0.010 * Sin(Y * 1.3);
        Grid[Y * FbW + X] := FbBase + T + 0.008 * (RndNext(S) - 0.5);
      end;

  N := FbPlanCount(Kind);
  for I := 0 to N - 1 do
    begin
      Kd := FbPlanKind(Kind, I);
      Len := FbPlanLength(Kind, I);
      { a slub runs along the warp (vertical), a weft along the weft }
      case Kd of
        fkSlub: Ang := Pi / 2;
        fkWeft: Ang := 0.0;
      else
        Ang := 0.0;
      end;
      Wid := 3.0 + 2.0 * RndNext(S);
      { a knot is a small round lump, a hole is a round hole, a stain spreads }
      if Kd = fkKnot then
        Wid := Len * 0.6
      else if Kd = fkHole then
        Wid := Len
      else if Kd = fkStain then
        Wid := Len * 0.8;

      Half := Len / 2;
      H2 := Wid / 2;
      { keep the whole defect inside the frame: a clipped slub would read
        short and therefore score low }
      if Half > (FbH - 12) / 2 then
        Half := (FbH - 12) / 2;

      { the axis rotation spreads the defect over both coordinates, so every
        defect reserves a rectangle nobody else may use: two defects that touch
        merge into one blob and the four-point rule would then score them once
        instead of twice.  FbMakeTwin measures that limit on purpose. }
      EX := Abs(Cos(Ang)) * Half + Abs(Sin(Ang)) * H2;
      EY := Abs(Sin(Ang)) * Half + Abs(Cos(Ang)) * H2;
      Ok := False;
      X1 := 0;
      X2 := 0;
      Y1 := 0;
      Y2 := 0;
      CX := FbW / 2;
      CY := FbH / 2;
      Tries := 0;
      while (not Ok) and (Tries < 400) do
        begin
          Inc(Tries);
          CX := EX + 6 + RndNext(S) * (FbW - 2 * EX - 12);
          CY := EY + 6 + RndNext(S) * (FbH - 2 * EY - 12);
          X1 := CX - EX - 10;
          X2 := CX + EX + 10;
          Y1 := CY - EY - 10;
          Y2 := CY + EY + 10;
          Ok := True;
          for P := 0 to Length(Boxes) - 1 do
            if (X1 < Boxes[P].X2) and (X2 > Boxes[P].X1) and (Y1 < Boxes[P].Y2)
              and (Y2 > Boxes[P].Y1) then
              Ok := False;
        end;
      SetLength(Boxes, Length(Boxes) + 1);
      Boxes[High(Boxes)].X1 := X1;
      Boxes[High(Boxes)].Y1 := Y1;
      Boxes[High(Boxes)].X2 := X2;
      Boxes[High(Boxes)].Y2 := Y2;

      for Y := Max(0, Floor(CY - Half - H2 - 2)) to
        Min(FbH - 1, Ceil(CY + Half + H2 + 2)) do
        for X := Max(0, Floor(CX - Half - H2 - 2)) to
          Min(FbW - 1, Ceil(CX + Half + H2 + 2)) do
          begin
            V := (X - CX) * Cos(Ang) + (Y - CY) * Sin(Ang);
            T := -(X - CX) * Sin(Ang) + (Y - CY) * Cos(Ang);
            if (Abs(V) <= Half) and (Abs(T) <= H2) then
              begin
                case Kd of
                  fkSlub, fkWeft: Grid[Y * FbW + X] := 0.36
                    + 0.04 * (RndNext(S) - 0.5);
                  fkStain: Grid[Y * FbW + X] := 0.44
                    + 0.05 * (RndNext(S) - 0.5);
                  fkHole: Grid[Y * FbW + X] := 0.88;
                  fkKnot: Grid[Y * FbW + X] := 0.34
                    + 0.03 * (RndNext(S) - 0.5);
                else
                  Grid[Y * FbW + X] := 0.36;
                end;
              end;
          end;
    end;

  Result := InImageMake(FbW, FbH);
  if InImageValid(Result) then
    for X := 0 to FbW * FbH - 1 do
      Result.Data[X] := Grid[X];
  Placed := N;
end;

{ two holes placed edge to edge, nothing between them: the labeller can only
  see one component, so the four-point rule scores 120 mm (two points) where a
  human eye would score two defects.  The fixture exists so this limit is
  measured every run instead of being claimed in prose. }
function FbMakeTwin(out Placed: Integer): TInImage;
var
  Grid: array of Double;
  X, Y: Integer;
  T: Double;
begin
  SetLength(Grid, FbW * FbH);
  for Y := 0 to FbH - 1 do
    for X := 0 to FbW - 1 do
      begin
        T := 0.012 * Sin(X * 1.7) + 0.010 * Sin(Y * 1.3);
        Grid[Y * FbW + X] := FbBase + T;
      end;
  { first hole: 60 x 60, centre (300, 250) - so it spans x 270..329 }
  for Y := 220 to 279 do
    for X := 270 to 329 do
      Grid[Y * FbW + X] := 0.88;
  { second hole: 60 x 60, centre (360, 250) - spans x 330..389, touches the
    first one at the column boundary }
  for Y := 220 to 279 do
    for X := 330 to 389 do
      Grid[Y * FbW + X] := 0.88;

  Result := InImageMake(FbW, FbH);
  if InImageValid(Result) then
    for X := 0 to FbW * FbH - 1 do
      Result.Data[X] := Grid[X];
  Placed := 2;
end;


function FbMaskOf(const Img: TInImage; const Base, Delta: Double): TInImage;
var
  X, Y: Integer;
  D: Double;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        D := Abs(Img.Data[Y * Img.Width + X] - Base);
        if D > Delta then
          Result.Data[Y * Img.Width + X] := 1.0
        else
          Result.Data[Y * Img.Width + X] := 0.0;
      end;
end;

function FbDetect(const Img: TInImage): TFbDefects;
var
  Mask: TInImage;
  Labels: array of Integer;
  Stack, Pix: array of Integer;
  W, H, X, Y, Id, Top, Cur, Area, Cx, Cy, P, L: Integer;
  MX, MY, Mxx, Myy, Mxy, Ang, CA, SA, Proj, Lo, Hi, Ac, LenPx, WidPx: Double;
  Dk: Boolean;
begin
  Result := nil;
  Mask := FbMaskOf(Img, FbBase, FbDelta);
  if not InImageValid(Mask) then
    Exit;
  W := Mask.Width;
  H := Mask.Height;
  SetLength(Labels, W * H);
  SetLength(Stack, W * H);
  SetLength(Pix, W * H);
  for X := 0 to W * H - 1 do
    Labels[X] := 0;
  Id := 0;

  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if (Mask.Data[Y * W + X] <= 0.5) or (Labels[Y * W + X] <> 0) then
          Continue;
        Inc(Id);
        Top := 0;
        Stack[0] := Y * W + X;
        Labels[Y * W + X] := Id;
        Area := 0;
        while Top >= 0 do
          begin
            Cur := Stack[Top];
            Dec(Top);
            Pix[Area] := Cur;
            Inc(Area);
            Cx := Cur mod W;
            Cy := Cur div W;
            if (Cx > 0) and (Mask.Data[Cur - 1] > 0.5) and (Labels[Cur - 1] = 0)
              then
              begin
                Labels[Cur - 1] := Id;
                Inc(Top);
                Stack[Top] := Cur - 1;
              end;
            if (Cx < W - 1) and (Mask.Data[Cur + 1] > 0.5)
              and (Labels[Cur + 1] = 0) then
              begin
                Labels[Cur + 1] := Id;
                Inc(Top);
                Stack[Top] := Cur + 1;
              end;
            if (Cy > 0) and (Mask.Data[Cur - W] > 0.5) and (Labels[Cur - W] = 0)
              then
              begin
                Labels[Cur - W] := Id;
                Inc(Top);
                Stack[Top] := Cur - W;
              end;
            if (Cy < H - 1) and (Mask.Data[Cur + W] > 0.5)
              and (Labels[Cur + W] = 0) then
              begin
                Labels[Cur + W] := Id;
                Inc(Top);
                Stack[Top] := Cur + W;
              end;
          end;

        if Area < FbMinArea then
          Continue;

        { centroid and second moments, then the principal axis }
        MX := 0;
        MY := 0;
        for P := 0 to Area - 1 do
          begin
            Cur := Pix[P];
            MX := MX + (Cur mod W);
            MY := MY + (Cur div W);
          end;
        MX := MX / Area;
        MY := MY / Area;
        Mxx := 0;
        Myy := 0;
        Mxy := 0;
        for P := 0 to Area - 1 do
          begin
            Cur := Pix[P];
            Cx := Cur mod W;
            Cy := Cur div W;
            Mxx := Mxx + Sqr(Cx - MX);
            Myy := Myy + Sqr(Cy - MY);
            Mxy := Mxy + (Cx - MX) * (Cy - MY);
          end;
        Mxx := Mxx / Area;
        Myy := Myy / Area;
        Mxy := Mxy / Area;
        Ang := 0.5 * ArcTan2(2 * Mxy, Mxx - Myy);
        CA := Cos(Ang);
        SA := Sin(Ang);

        { project every pixel on that axis: the span is the defect length }
        Lo := 1e9;
        Hi := -1e9;
        for P := 0 to Area - 1 do
          begin
            Cur := Pix[P];
            Cx := Cur mod W;
            Cy := Cur div W;
            Proj := (Cx - MX) * CA + (Cy - MY) * SA;
            if Proj < Lo then
              Lo := Proj;
            if Proj > Hi then
              Hi := Proj;
          end;
        LenPx := Hi - Lo + 1;
        WidPx := Area / LenPx;

        L := Length(Result);
        SetLength(Result, L + 1);
        Result[L].CX := MX;
        Result[L].CY := MY;
        Result[L].AreaPx := Area;
        Result[L].LengthMm := LenPx * FbMmPerPx;
        Result[L].WidthMm := WidPx * FbMmPerPx;
        Result[L].Points := FbPointsOf(Result[L].LengthMm);
        Dk := Img.Data[Trunc(MY) * W + Trunc(MX)] < FbBase;
        Result[L].Dark := Dk;
        { the family follows from shape, tone and direction: bright is a hole,
          round-and-small is a knot, round-and-large is a stain, a thin line is
          a yarn fault named by whether it runs down the warp }
        if not Dk then
          Result[L].Kind := fkHole
        else if Result[L].WidthMm > 0.55 * Result[L].LengthMm then
          begin
            if Result[L].LengthMm < 60.0 then
              Result[L].Kind := fkKnot
            else
              Result[L].Kind := fkStain;
          end
        else if Result[L].WidthMm < 14.0 then
          begin
            { the axis is vertical when the sine of its angle dominates }
            if Abs(SA) > 0.70 then
              Result[L].Kind := fkSlub
            else
              Result[L].Kind := fkWeft;
          end
        else
          Result[L].Kind := fkStain;
      end;
end;

function FbResultOf(const Img: TInImage): TFbResult;
var
  I: Integer;
begin
  Result := Default(TFbResult);
  Result.Defects := FbDetect(Img);
  Result.Count := Length(Result.Defects);
  for I := 0 to Result.Count - 1 do
    begin
      Inc(Result.Points, Result.Defects[I].Points);
      if Result.Defects[I].LengthMm > Result.LongestMm then
        Result.LongestMm := Result.Defects[I].LengthMm;
      if Result.Defects[I].WidthMm > Result.WidestMm then
        Result.WidestMm := Result.Defects[I].WidthMm;
      Inc(Result.ByKind[Result.Defects[I].Kind]);
    end;
  if Result.Points <= FbFirstMax then
    Result.Grade := fgFirst
  else if Result.Points <= FbReviewMax then
    Result.Grade := fgReview
  else
    Result.Grade := fgCut;
end;

function FbAccount(const Metres: Double; const Cut: Boolean): TFbAccount;
begin
  Result := Default(TFbAccount);
  Result.Metres := Metres;
  Result.ManualCost := Metres * FbManualPerM;
  Result.VisionCost := Metres * FbVisionPerM;
  if Cut then
    Result.CutLoss := Metres * FbCutPerM;
  Result.TotalManual := Result.ManualCost + Result.CutLoss;
  Result.TotalVision := Result.VisionCost + Result.CutLoss;
end;

end.
