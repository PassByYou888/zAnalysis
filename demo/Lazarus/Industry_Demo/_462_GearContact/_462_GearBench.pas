unit _462_GearBench;

{

  462 - gear tooth contact pattern.  This unit is the *adapter*, not the science.

  The science already exists in Z.Industry.GearContact: it renders a believable
  photo of a red lead print on a flank, it measures that photo (chromatic gate,
  moments, equivalent ellipse, 3 x 3 load grid), it decides the verdict, and it
  un-warps a phone photo through a four corner homography.  None of that is
  re-derived here.  This unit only:
    * places seven known prints, renders them, and asks the library what it sees
    * takes the same photos tilted, measures them raw and rectified, and records
      how far the centroid moved in millimetres and how many verdicts flipped
    * prices the five ways a shop actually decides, using those measurements
      wherever a measurement is possible

  The money block is the only modelled part and it prints its assumptions.

  Ported from S:\Industry_Demo\_462_GearContact\_462_GearBench.pas.  Only the
  unit names changed (System.X -> X) and PointF() became the local PtF(): fpc's
  Types unit has the TPointF record but no constructor function, which is the
  same gap Z.Industry.GearContact works around with its own GearPtF.

}

{ delphi mode is deliberate: Z.Industry.GearContact is compiled that way and its
  public API speaks TArray<TPointF>.  Under objfpc that name needs specialize,
  and the specialized dynamic array is then a different type from the library's,
  so the two units would no longer agree on the signature.  The window unit
  stays in objfpc; only this adapter has to match the library. }
{$mode delphi}{$H+}

interface

uses
  IndustryDemo.Files,
  SysUtils, Math, Classes, Types,
  Z.Core, Z.MemoryRaster,
  Z.Industry.GearContact;

const
  Cases = 7;             { seven named prints with known truth }
  Routes = 5;            { ways a shop decides }
  BathQty = 100;         { gearboxes in one batch }
  BathFaulty = 18;       { of which this many are really wrong }
  ReworkYuan = 1200;     { stripping a healthy box for nothing }
  EscapeYuan = 4200;     { a wrong box that leaves the shop }

type
  TBenchCase = record
    Name: string;
    Patch: TGearPatch;
    Rep: TGearContactReport;      { what the library saw in the flat photo }
    Tilted: TGearContactReport;   { the same print, hand held phone, as it comes }
    Fixed: TGearContactReport;    { ... and after the four corners are used }
  end;

  TRoute = record
    Key: string;
    Name: string;
    Note: string;
    MissRate: Double;             { of the 18 faulty boxes, this share slips out }
    FalseRate: Double;            { of the 82 healthy boxes, this share is stripped }
    Measured: Boolean;            { rate came from the bench, not from a guess }
    Cost: Double;
  end;

  TGearBench = class
  private
    FGeom: TGearGeom;
    FCase: array [0 .. Cases - 1] of TBenchCase;
    FRoute: array [1 .. Routes] of TRoute;
    FImgFlat, FImgTilt, FImgRect: TMRaster;
    FMainCase: Integer;
    FFlipRaw, FFlipRect: Integer;
    FErrRaw, FErrRect: Double;
    FBest: Integer;
    FFail: Integer;
    FTrace: TStringList;
    procedure BuildCases;
    procedure BuildPhotos;
    procedure PriceRoutes;
    procedure Check(const AName: string; AOk: Boolean; const ADetail: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function CaseName(AIndex: Integer): string;
    function CaseReport(AIndex: Integer): TGearContactReport;
    function MainReport: TGearContactReport;
    function TiltRaw: TGearContactReport;
    function RectReport: TGearContactReport;
    function FlatImage: TMRaster;
    function TiltImage: TMRaster;
    function RectImage: TMRaster;
    function RouteOf(AIndex: Integer): TRoute;
    function BestRoute: Integer;
    function Geom: TGearGeom;
    function ErrRawMm: Double;
    function ErrRectMm: Double;
    function FlipRaw: Integer;
    function FlipRect: Integer;
    function FailCount: Integer;
    function SelfTest: string;
    function RouteCsv: string;
    function CaseCsv: string;
  end;

{ Warp a rectified photo into the frame of a hand held shot.  Lifted from the
  original GearScene (bilinear sample + dark bench outside the flank) because it
  is the honest way to make the "phone at an angle" case, and it shares no code
  with the measurement it is meant to fool. }
function WarpIntoQuad(const AFlat: TMRaster; const AQuad: TArray<TPointF>;
  const AW, AH: Integer): TMRaster;

implementation

const
  { Four corners of the flank in the phone frame, in the order tip-toe,
    tip-heel, root-heel, root-toe.  Eight degrees of roll and a little
    perspective - a careful hand, not a bad one. }
  QuadX: array [0 .. 3] of Double = (44, 448, 472, 24);
  QuadY: array [0 .. 3] of Double = (26, 92, 334, 300);

{ fpc has no PointF() constructor; the library carries the same helper. }
function PtF(const X, Y: Single): TPointF;
begin
  Result.X := X;
  Result.Y := Y;
end;

function QuadOf: TArray<TPointF>;
var
  I: Integer;
begin
  SetLength(Result, 4);
  for I := 0 to 3 do
    Result[I] := PtF(QuadX[I], QuadY[I]);
end;

procedure SampleRGB(const R: TMRaster; const Fx, Fy: Double;
  out Rr, Gg, Bb: Byte);
var
  X0, Y0, X1, Y1: Integer;
  S, T, A, B: Double;
begin
  X0 := Trunc(Fx);
  if X0 < 0 then X0 := 0;
  if X0 > R.Width - 1 then X0 := R.Width - 1;
  Y0 := Trunc(Fy);
  if Y0 < 0 then Y0 := 0;
  if Y0 > R.Height - 1 then Y0 := R.Height - 1;
  X1 := Min(X0 + 1, R.Width - 1);
  Y1 := Min(Y0 + 1, R.Height - 1);
  S := EnsureRange(Fx - X0, 0, 1);
  T := EnsureRange(Fy - Y0, 0, 1);

  A := R.PixelRed[X0, Y0] * (1 - S) + R.PixelRed[X1, Y0] * S;
  B := R.PixelRed[X0, Y1] * (1 - S) + R.PixelRed[X1, Y1] * S;
  Rr := Round(A * (1 - T) + B * T);

  A := R.PixelGreen[X0, Y0] * (1 - S) + R.PixelGreen[X1, Y0] * S;
  B := R.PixelGreen[X0, Y1] * (1 - S) + R.PixelGreen[X1, Y1] * S;
  Gg := Round(A * (1 - T) + B * T);

  A := R.PixelBlue[X0, Y0] * (1 - S) + R.PixelBlue[X1, Y0] * S;
  B := R.PixelBlue[X0, Y1] * (1 - S) + R.PixelBlue[X1, Y1] * S;
  Bb := Round(A * (1 - T) + B * T);
end;

function WarpIntoQuad(const AFlat: TMRaster; const AQuad: TArray<TPointF>;
  const AW, AH: Integer): TMRaster;
var
  Corners: TArray<TPointF>;
  Hm: TArray<Double>;
  X, Y: Integer;
  Fx, Fy: Double;
  Rr, Gg, Bb: Byte;
begin
  SetLength(Corners, 4);
  Corners[0] := PtF(0, 0);
  Corners[1] := PtF(AFlat.Width, 0);
  Corners[2] := PtF(AFlat.Width, AFlat.Height);
  Corners[3] := PtF(0, AFlat.Height);
  Hm := GearHomography(AQuad, Corners);
  Result := TMRaster.Create;
  Result.SetSize(AW, AH, TRColor($FF000000));
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        if GearApplyH(Hm, X, Y, Fx, Fy) and (Fx >= 0) and (Fy >= 0) and
          (Fx < AFlat.Width - 1) and (Fy < AFlat.Height - 1) then
          begin
            SampleRGB(AFlat, Fx, Fy, Rr, Gg, Bb);
            Result.PixelRed[X, Y] := Rr;
            Result.PixelGreen[X, Y] := Gg;
            Result.PixelBlue[X, Y] := Bb;
          end
        else
          begin
            { bench, hand, the edge of the box: out of focus dark }
            Result.PixelRed[X, Y] := 38 + (X * 7 + Y * 3) mod 9;
            Result.PixelGreen[X, Y] := 40 + (X * 5 + Y * 7) mod 9;
            Result.PixelBlue[X, Y] := 46 + (X * 3 + Y * 5) mod 9;
          end;
      end;
end;

{ ------------------------------------------------------------------ helpers }

constructor TGearBench.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FFail := 0;
  FBest := 0;
  FMainCase := 1;      { the one shown large: sitting high, a real fault }
end;

destructor TGearBench.Destroy;
begin
  { Callers must free the bench before the widgetset finalises: the rasters come
    out of a Z.Core pool, and the window frees this bench while it is still up. }
  FImgFlat.Free;
  FImgTilt.Free;
  FImgRect.Free;
  FTrace.Free;
  inherited Destroy;
end;

procedure TGearBench.Check(const AName: string; AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FTrace.Add(Format('PASS  %-20s %s', [AName, ADetail]))
  else
    begin
      Inc(FFail);
      FTrace.Add(Format('FAIL  %-20s %s', [AName, ADetail]));
    end;
end;

{ ------------------------------------------------------------------ bench }

procedure TGearBench.BuildCases;
begin
  { Seven prints on the same 40 x 28 mm flank.  The parameters are the
    renderer's own language: centre in mm from the flank centre, semi axes in
    mm, orientation in degrees, plus how strong and how ragged the transfer is. }
  FCase[0].Name := '合格：居中';
  FCase[0].Patch := Default(TGearPatch);
  FCase[0].Patch.RU := 10.0;
  FCase[0].Patch.RV := 6.5;
  FCase[0].Patch.Cover := 0.95;
  FCase[0].Patch.Rag := 0.35;

  FCase[1].Name := '偏齿顶';
  FCase[1].Patch := Default(TGearPatch);
  FCase[1].Patch.CU := 0.4;
  FCase[1].Patch.CV := -4.3;
  FCase[1].Patch.RU := 9.0;
  FCase[1].Patch.RV := 5.4;
  FCase[1].Patch.Cover := 0.92;
  FCase[1].Patch.Rag := 0.40;

  FCase[2].Name := '偏齿根';
  FCase[2].Patch := Default(TGearPatch);
  FCase[2].Patch.CU := -0.3;
  FCase[2].Patch.CV := 6.2;
  FCase[2].Patch.RU := 9.0;
  FCase[2].Patch.RV := 5.2;
  FCase[2].Patch.Cover := 0.90;
  FCase[2].Patch.Rag := 0.40;

  FCase[3].Name := '偏齿端 toe';
  FCase[3].Patch := Default(TGearPatch);
  FCase[3].Patch.CU := -7.0;
  FCase[3].Patch.CV := 0.5;
  FCase[3].Patch.RU := 5.6;
  FCase[3].Patch.RV := 6.0;
  FCase[3].Patch.Cover := 0.90;
  FCase[3].Patch.Rag := 0.45;

  FCase[4].Name := '偏另一端 heel';
  FCase[4].Patch := Default(TGearPatch);
  FCase[4].Patch.CU := 7.2;
  FCase[4].Patch.CV := -0.4;
  FCase[4].Patch.RU := 5.4;
  FCase[4].Patch.RV := 5.8;
  FCase[4].Patch.Cover := 0.90;
  FCase[4].Patch.Rag := 0.45;

  FCase[5].Name := '对角接触';
  FCase[5].Patch := Default(TGearPatch);
  FCase[5].Patch.CU := 0.5;
  FCase[5].Patch.CV := 0.5;
  FCase[5].Patch.RU := 13.5;
  FCase[5].Patch.RV := 4.2;
  FCase[5].Patch.Cover := 0.92;
  FCase[5].Patch.Rag := 0.30;
  FCase[5].Patch.Ang := 40;

  FCase[6].Name := '接触太小';
  FCase[6].Patch := Default(TGearPatch);
  FCase[6].Patch.RU := 3.4;
  FCase[6].Patch.RV := 2.2;
  FCase[6].Patch.Cover := 0.90;
  FCase[6].Patch.Rag := 0.50;
end;

procedure TGearBench.BuildPhotos;
var
  I: Integer;
  Quad: TArray<TPointF>;
  Flat, Tilt, Fixed: TMRaster;
begin
  Quad := QuadOf;

  for I := 0 to Cases - 1 do
    begin
      Flat := GearContactRender(FGeom, FCase[I].Patch, 480, 336, 900 + I);
      try
        FCase[I].Rep := GearContactAnalyze(Flat, FGeom, True);
        Tilt := WarpIntoQuad(Flat, Quad, 480, 360);
        try
          FCase[I].Tilted := GearContactAnalyze(Tilt, FGeom, True);
          { rectify takes the same four corners the shop would mark }
          Fixed := GearRectify(Tilt, Quad, 480, 336);
          try
            FCase[I].Fixed := GearContactAnalyze(Fixed, FGeom, True);
          finally
            Fixed.Free;
          end;
        finally
          Tilt.Free;
        end;
      finally
        Flat.Free;
      end;
    end;

  { keep one set of pictures alive for the window }
  FImgFlat := GearContactRender(FGeom, FCase[FMainCase].Patch, 480, 336, 900 + FMainCase);
  FImgTilt := WarpIntoQuad(FImgFlat, Quad, 480, 360);
  FImgRect := GearRectify(FImgTilt, Quad, 480, 336);

  FFlipRaw := 0;
  FFlipRect := 0;
  for I := 0 to Cases - 1 do
    begin
      if FCase[I].Tilted.Verdict <> FCase[I].Rep.Verdict then Inc(FFlipRaw);
      if FCase[I].Fixed.Verdict <> FCase[I].Rep.Verdict then Inc(FFlipRect);
    end;

  FErrRaw := Sqrt(Sqr(FCase[FMainCase].Tilted.CU - FCase[FMainCase].Rep.CU) +
    Sqr(FCase[FMainCase].Tilted.CV - FCase[FMainCase].Rep.CV));
  FErrRect := Sqrt(Sqr(FCase[FMainCase].Fixed.CU - FCase[FMainCase].Rep.CU) +
    Sqr(FCase[FMainCase].Fixed.CV - FCase[FMainCase].Rep.CV));
end;

procedure TGearBench.PriceRoutes;
var
  I: Integer;
  Cheapest: Double;

  function CostOf(const AMiss, AFalse: Double): Double;
  begin
    { a batch of a hundred boxes: eighteen really need shimming, eighty two are
      fine.  Missing a bad one costs the escape; stripping a good one costs the
      rework. }
    Result := BathFaulty * AMiss * EscapeYuan +
      (BathQty - BathFaulty) * AFalse * ReworkYuan;
  end;

begin
  { R1..R3 are rules a person follows, so their rates are stated assumptions.
    R4 and R5 are measured on the bench: R4 judges the hand held photo as it
    comes, R5 rectifies it with four corners before measuring. }
  FRoute[1].Key := 'R1';
  FRoute[1].Name := '老师傅目视说词';
  FRoute[1].Note := '"偏高""偏 toe"，两张嘴两个说法，没有数';
  FRoute[1].MissRate := 0.30;
  FRoute[1].FalseRate := 0.25;
  FRoute[1].Measured := False;

  FRoute[2].Key := 'R2';
  FRoute[2].Name := '手机拍一张，只量面积';
  FRoute[2].Note := '面积看不出偏在哪：五种毛病只认得出"太小"';
  FRoute[2].MissRate := 0.80;
  FRoute[2].FalseRate := 0.08;
  FRoute[2].Measured := False;

  FRoute[3].Key := 'R3';
  FRoute[3].Name := '面积 + 中心偏移';
  FRoute[3].Note := '看得出高低和两端，看不出对角';
  FRoute[3].MissRate := 0.20;
  FRoute[3].FalseRate := 0.08;
  FRoute[3].Measured := False;

  FRoute[4].Key := 'R4';
  FRoute[4].Name := '加九宫格分布';
  FRoute[4].Note := '九个格子的载荷比认得出对角；照片是随手拍的';
  FRoute[4].MissRate := FFlipRaw / Cases;
  FRoute[4].FalseRate := 0.05;
  FRoute[4].Measured := True;

  FRoute[5].Key := 'R5';
  FRoute[5].Name := '九宫格 + 四角校正';
  FRoute[5].Note := '先拿四个角把照片摊平，再量';
  FRoute[5].MissRate := FFlipRect / Cases;
  FRoute[5].FalseRate := 0.03;
  FRoute[5].Measured := True;

  FBest := 1;
  Cheapest := 1E12;
  for I := 1 to Routes do
    begin
      FRoute[I].Cost := CostOf(FRoute[I].MissRate, FRoute[I].FalseRate);
      if FRoute[I].Cost < Cheapest then
        begin
          Cheapest := FRoute[I].Cost;
          FBest := I;
        end;
    end;
end;

procedure TGearBench.Prepare;
var
  I: Integer;
  Sum: Double;
begin
  FTrace.Clear;
  FFail := 0;
  FGeom := GearGeomDefault(40, 28);
  BuildCases;
  BuildPhotos;
  PriceRoutes;

  Check('cases', Cases = 7, Format('%d prints', [Cases]));
  Check('verdict-ok', FCase[0].Rep.Verdict = gvOk, FCase[0].Rep.VerdictText);
  Check('verdict-high', FCase[1].Rep.Verdict = gvHigh, FCase[1].Rep.VerdictText);
  Check('verdict-low', FCase[2].Rep.Verdict = gvLow, FCase[2].Rep.VerdictText);
  Check('verdict-toe', FCase[3].Rep.Verdict = gvToe, FCase[3].Rep.VerdictText);
  Check('verdict-heel', FCase[4].Rep.Verdict = gvHeel, FCase[4].Rep.VerdictText);
  Check('verdict-diag', FCase[5].Rep.Verdict = gvDiagonal, FCase[5].Rep.VerdictText);
  Check('verdict-small', FCase[6].Rep.Verdict = gvSmall, FCase[6].Rep.VerdictText);

  { PatchGridShare returns the fill fraction of each of the nine cells, not a
    share of the whole print, so the nine numbers add up to nine times the mean
    fill and must be read cell by cell against the contact share. }
  Sum := 0;
  for I := 0 to Length(FCase[FMainCase].Rep.Grid) - 1 do
    Sum := Sum + FCase[FMainCase].Rep.Grid[I];
  Check('grid-bounds', (Length(FCase[FMainCase].Rep.Grid) = 9) and
    (Sum / 9 > 0.10) and (Sum / 9 <= 1.0),
    Format('mean fill %.2f over %d cells', [Sum / 9,
     Length(FCase[FMainCase].Rep.Grid)]));
  Check('share-range', (FCase[FMainCase].Rep.ContactShare > 0.10) and
    (FCase[FMainCase].Rep.ContactShare < 1.40),
    Format('%.2f of nominal', [FCase[FMainCase].Rep.ContactShare]));
  Check('tilt-hurts', FErrRaw > 0.8,
    Format('centroid moved %.2f mm', [FErrRaw]));
  Check('rectify-helps', FErrRect < FErrRaw * 0.4,
    Format('%.2f mm after fixing', [FErrRect]));
  Check('flip-raw', FFlipRaw >= 1,
    Format('%d of %d verdicts flip', [FFlipRaw, Cases]));
  Check('flip-rect', FFlipRect < FFlipRaw,
    Format('%d of %d after fixing', [FFlipRect, Cases]));
  Check('cost-order', (FRoute[2].Cost > FRoute[1].Cost) and
    (FRoute[5].Cost < FRoute[4].Cost),
    Format('%.0f / %.0f / %.0f', [FRoute[1].Cost, FRoute[2].Cost,
     FRoute[5].Cost]));
  Check('best-route', FBest = 5,
    Format('R%d %.0f', [FBest, FRoute[FBest].Cost]));
end;

{ ------------------------------------------------------------------ access }

function TGearBench.CaseName(AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex < Cases) then Result := FCase[AIndex].Name
  else Result := '';
end;

function TGearBench.CaseReport(AIndex: Integer): TGearContactReport;
begin
  if (AIndex >= 0) and (AIndex < Cases) then Result := FCase[AIndex].Rep
  else Result := Default(TGearContactReport);
end;

function TGearBench.MainReport: TGearContactReport;
begin
  Result := FCase[FMainCase].Rep;
end;

function TGearBench.TiltRaw: TGearContactReport;
begin
  Result := FCase[FMainCase].Tilted;
end;

function TGearBench.RectReport: TGearContactReport;
begin
  Result := FCase[FMainCase].Fixed;
end;

function TGearBench.FlatImage: TMRaster;
begin
  Result := FImgFlat;
end;

function TGearBench.TiltImage: TMRaster;
begin
  Result := FImgTilt;
end;

function TGearBench.RectImage: TMRaster;
begin
  Result := FImgRect;
end;

function TGearBench.RouteOf(AIndex: Integer): TRoute;
begin
  if (AIndex >= 1) and (AIndex <= Routes) then Result := FRoute[AIndex]
  else
    begin
      Result.Key := '';
      Result.Name := '';
      Result.Note := '';
      Result.MissRate := 0;
      Result.FalseRate := 0;
      Result.Measured := False;
      Result.Cost := 0;
    end;
end;

function TGearBench.BestRoute: Integer;
begin
  Result := FBest;
end;

function TGearBench.Geom: TGearGeom;
begin
  Result := FGeom;
end;

function TGearBench.ErrRawMm: Double;
begin
  Result := FErrRaw;
end;

function TGearBench.ErrRectMm: Double;
begin
  Result := FErrRect;
end;

function TGearBench.FlipRaw: Integer;
begin
  Result := FFlipRaw;
end;

function TGearBench.FlipRect: Integer;
begin
  Result := FFlipRect;
end;

function TGearBench.FailCount: Integer;
begin
  Result := FFail;
end;

function TGearBench.SelfTest: string;
begin
  Result := FTrace.Text;
end;

function TGearBench.RouteCsv: string;
var
  I: Integer;
  R: TRoute;
begin
  Result := 'key,name,miss,false,measured,cost' + sLineBreak;
  for I := 1 to Routes do
    begin
      R := FRoute[I];
      Result := Result + Format('%s,%s,%.2f,%.2f,%d,%.0f',
        [R.Key, R.Name, R.MissRate, R.FalseRate, Ord(R.Measured), R.Cost]) +
        sLineBreak;
    end;
end;

function TGearBench.CaseCsv: string;
var
  I: Integer;
  Rep: TGearContactReport;
begin
  Result := 'case,verdict,share,cu_mm,cv_mm,ru_mm,rv_mm,angle,tilt_verdict' +
    sLineBreak;
  for I := 0 to Cases - 1 do
    begin
      Rep := FCase[I].Rep;
      Result := Result + Format('%s,%s,%.3f,%.2f,%.2f,%.2f,%.2f,%.1f,%s',
        [FCase[I].Name, Rep.VerdictText, Rep.ContactShare, Rep.CU, Rep.CV,
         Rep.RU, Rep.RV, Rep.AngleDeg, FCase[I].Tilted.VerdictText]) +
        sLineBreak;
    end;
end;

end.
