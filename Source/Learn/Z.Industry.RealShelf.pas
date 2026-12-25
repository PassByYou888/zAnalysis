unit Z.Industry.RealShelf;

{

  370 domain unit: shelf gaps read from real photographs.

  Six photographs of real store shelves are the only input: two well stocked
  beverage bays, one angled beverage aisle, one stripped water shelf after a
  panic buy, one partly empty cooking-oil bay, one bare hypermarket aisle.

  Nothing is synthesised.  The unit loads the JPEG, finds the horizontal shelf
  boards, cuts the bay into rows, and measures how much of each row is covered
  by product.  The reading is a per-column profile of four cues:
    colour distance to the row's own median colour  (the row's empty reference)
    colour saturation                                (packaging colour)
    horizontal texture                               (print on packs, panel holes)
    brightness

  Five routes turn that profile into a gap ratio (1 - fill):
    R1  saturation coverage, one fixed threshold
    R2  fixed texture threshold
    R3  Otsu on the colour-distance profile
    R4  robust local cut: median + 2 MAD on colour distance
    R5  majority vote of R1, R3 and R4

  Ground truth is a coarse human audit of the six photographs: a gap grade from
  0 (full) to 4 (bare), which is what one walk down the aisle would record.

}

{$DEFINE FPC_DELPHI_MODE}
{ The define alone does nothing: Z.Define.inc maps it to the Delphi compiler
  mode and the library-wide switches. Avoid writing a directive-shaped token
  inside this comment because Delphi closes plain brace comments at its
  closing brace. Without this line the unit was built in the default fpc
  mode, where 'out' parameters do not exist and the unit could not compile
  on fpc. }
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.MemoryRaster, Z.DrawEngine;

const
  RsPhotos = 6;
  RsMaxBands = 10;
  RsAnalysisWidth = 448;
  RsDilate = 3;            { a facing spans a few columns, not one }

type
  TRsPhotoInfo = record
    Key: string;
    FileName: string;
    Title: string;
    GapGrade: Integer;      { human audit, 0 full .. 4 bare }
  end;

  TGapSpan = record
    A, B: Integer;          { analysis columns, inclusive }
  end;

  TRsPhoto = record
    Key: string;
    Title: string;
    Width, Height: Integer;
    AnaW, AnaStep: Integer; { analysis columns and the pixel step used }
    Ok: Boolean;
    GapGrade: Integer;
    Bands: Integer;
    BandTop: array [0 .. RsMaxBands - 1] of Integer;
    BandBot: array [0 .. RsMaxBands - 1] of Integer;
    Fill: array [1 .. 5] of array [0 .. RsMaxBands - 1] of Double;
    ChrMed: array [0 .. RsMaxBands - 1] of Double;  { row chroma median }
    TexMed: array [0 .. RsMaxBands - 1] of Double;  { row texture median }
    GapN: array [0 .. RsMaxBands - 1] of Integer;   { longest empty stretches }
    GapSeg: array [0 .. RsMaxBands - 1, 0 .. 2] of TGapSpan;
    RowMargin: Double;      { gross margin of one row for one day, CNY }
  end;

  TRsData = record
    Photos: array [0 .. RsPhotos - 1] of TRsPhoto;
    Rasters: array [0 .. RsPhotos - 1] of TMRaster;
    Summary: string;
  end;

  TRsFit = record
    Score: Double;
    GapMae: Double;          { mean |gap - audited gap|, percentage points }
    GradeMae: Double;        { same, in audit grades }
    WorstHit: Double;        { emptiest photograph found }
    CostRel: Double;
    ReviewPhotos: Integer;   { photographs whose R3/R4 readings differ > 25 pts }
    Photos: Integer;
    Rows: Integer;
    FillMean: Double;
    LostTrue: Double;
    LostPred: Double;
    OverCalls: Integer;      { rows called empty that are not }
    UnderCalls: Integer;     { rows called full that are empty }
    Ms: Integer;
  end;

function RsPhotoInfoAt(const Index: Integer): TRsPhotoInfo;
procedure RsMakeData(out D: TRsData; const BaseDir: string);
procedure RsFreeData(var D: TRsData);
function RsMakeFit(const D: TRsData; const Route: Integer): TRsFit;
function RsRouteName(const Route: Integer): string;
function RsRouteTag(const Route: Integer): string;
function RsGapOf(const P: TRsPhoto; const Route: Integer): Double;
function RsWorstBand(const D: TRsData; const Route, Photo: Integer): Integer;
function RsGrade(gap: Double): Integer;
function RsAnchor(grade: Integer): Double;

implementation
function RsOtsu(const V: array of Double): Double; forward;
function RsMedian(const V: array of Double): Double; forward;
function RsPct(const V: array of Double; const Q: Double): Double; forward;
function RsMad(const V: array of Double): Double; forward;

const
  PhotoTable: array [0 .. RsPhotos - 1] of TRsPhotoInfo = (
    (Key: 'full_cn'; FileName: 'full_cn.jpg';
     Title: '中国连锁超市 · 饮品排面（基本满架）'; GapGrade: 0),
    (Key: 'full_cans'; FileName: 'full_cans.jpg';
     Title: '罐装饮料端架 · 分品牌密集陈列'; GapGrade: 0),
    (Key: 'full_drinks'; FileName: 'full_drinks.jpg';
     Title: '果汁与气泡水 · 斜拍长排'; GapGrade: 1),
    (Key: 'empty_water'; FileName: 'empty_water.jpg';
     Title: '布里斯班 · 抢购后的矿泉水货架'; GapGrade: 4),
    (Key: 'part_oil'; FileName: 'part_oil.jpg';
     Title: '北京 · 粮油排面（中间大片空位）'; GapGrade: 3),
    (Key: 'empty_aisle'; FileName: 'empty_aisle.jpg';
     Title: '大卖场 · 整排几乎清空'; GapGrade: 4));

function RsPhotoInfoAt(const Index: Integer): TRsPhotoInfo;
begin
  Result := PhotoTable[Index];
end;

function RsGrade(gap: Double): Integer;
begin
  if gap < 0.12 then
    Result := 0
  else if gap < 0.32 then
    Result := 1
  else if gap < 0.52 then
    Result := 2
  else if gap < 0.72 then
    Result := 3
  else
    Result := 4;
end;

function RsAnchor(grade: Integer): Double;
begin
  case Grade of
    0: Result := 0.06;
    1: Result := 0.22;
    2: Result := 0.42;
    3: Result := 0.62;
  else
    Result := 0.88;
  end;
end;

function RsRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 固定色度';
    2: Result := 'R2 固定纹理';
    3: Result := 'R3 逐排 Otsu';
    4: Result := 'R4 稳健局部切分';
  else
    Result := 'R5 三路表决';
  end;
end;

function RsRouteTag(const Route: Integer): string;
begin
  case Route of
    1: Result := 'fixed sat';
    2: Result := 'fixed tex';
    3: Result := 'otsu';
    4: Result := 'robust';
  else
    Result := 'vote';
  end;
end;

function JpegPath(const BaseDir, FileName: string): string;
begin
  Result := IncludeTrailingPathDelimiter(BaseDir) + 'photos\' + FileName;
end;

{ Loads one JPEG, builds the analysis planes, finds the shelf boards and reads
  every row.  The raster stays for the page-one photograph: the picture the
  operator sees is the picture that was read. }
procedure LoadPhoto(var P: TRsPhoto; const Raster: TMRaster);
var
  Step, W, H, X, Y, I, K: Integer;
  Col: TRColor;
  Rc, Gc, Bc, MX, MN: Integer;
  Gr, Cr, Sr, Ch: array of Double;  { grey, rgb, saturation, chroma }
  Lines: array of Integer;
  LineStr: array of Double;
  MedGap: Integer;
  T, Bm, Hgt: Integer;

  { Declared in the var block rather than at first use: fpc 3.2.2 has no inline
    variable declarations, and this procedure used them in twenty-two places.
    Every initialisation stays exactly where the declaration stood, so the order
    of the function calls (RsOtsu, RsMedian, RsMad) is untouched. }
  Ys, Sm: array of Double;
  Chr, Tex, Sco, ColCh: array of Double;
  M1, M2, M3, M4, M5: array of Boolean;
  RunL, RunR: array of Integer;
  Best: array [0 .. 2] of Integer;
  Acc, A, MaxS, TAcc, Lo, Hi, OtsuT, MdS, MadS, MinS, MaxS2: Double;
  Uni, AllOn: Boolean;
  Cnt, N, MinGap, KeepN, MinRow, XL, XR, RunA, Bd, Sx, Slot, Mv: Integer;

  { Fraction of columns that carry a filled flag within +-RsDilate columns.
    A facing is a few columns wide, so a single dark seam between two packs
    must not be read as a hole. }
  function CoverFrac(const M: array of Boolean; const N: Integer): Double;
  var
    X, K: Integer;
    Hit: Boolean;
    Cnt: Integer;
  begin
    Result := 0;
    if N <= 0 then
      Exit;
    Cnt := 0;
    for X := 0 to N - 1 do
    begin
      Hit := False;
      for K := -RsDilate to RsDilate do
        if (X + K >= 0) and (X + K < N) and M[X + K] then
        begin
          Hit := True;
          Break;
        end;
      if Hit then
        Inc(Cnt);
    end;
    Result := Cnt / N;
  end;
begin
  P := Default(TRsPhoto);
  if (Raster = nil) or (Raster.Width = 0) or (Raster.Height = 0) then
    Exit;
  P.Width := Raster.Width;
  P.Height := Raster.Height;
  Step := Max(1, Raster.Width div RsAnalysisWidth);
  W := Raster.Width div Step;
  H := Raster.Height div Step;
  if (W < 64) or (H < 64) then
    Exit;
  P.Ok := True;
  P.AnaW := W;
  P.AnaStep := Step;

  SetLength(Gr, W * H);
  SetLength(Sr, W * H);
  SetLength(Ch, W * H);
  SetLength(Cr, W * H * 3);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
    begin
      Col := Raster.Pixel[X * Step, Y * Step];
      Rc := (Col shr 16) and $FF;
      Gc := (Col shr 8) and $FF;
      Bc := Col and $FF;
      Gr[Y * W + X] := 0.299 * Rc + 0.587 * Gc + 0.114 * Bc;
      MX := Max(Rc, Max(Gc, Bc));
      MN := Min(Rc, Min(Gc, Bc));
      if MX > 8 then
        Sr[Y * W + X] := (MX - MN) / MX
      else
        Sr[Y * W + X] := 0;
      { chroma as a plain spread: a white or grey board sits near zero no
        matter how dim the aisle is, a printed pack does not }
      Ch[Y * W + X] := (MX - MN) / 255.0;
      Cr[(Y * W + X) * 3 + 0] := Rc;
      Cr[(Y * W + X) * 3 + 1] := Gc;
      Cr[(Y * W + X) * 3 + 2] := Bc;
    end;

  { --- shelf boards: horizontal gradient ridges --------------------------- }
  SetLength(Ys, H);
  for Y := 2 to H - 3 do
  begin
    Acc := 0;
    Cnt := 0;
    for X := W div 10 to W - W div 10 - 1 do
    begin
      Acc := Acc + Abs(Gr[(Y + 2) * W + X] - Gr[(Y - 2) * W + X]);
      Inc(Cnt);
    end;
    if Cnt > 0 then
      Ys[Y] := Acc / Cnt
    else
      Ys[Y] := 0;
  end;
  SetLength(Sm, H);
  for Y := 0 to H - 1 do
  begin
    A := 0;
    N := 0;
    for K := -2 to 2 do
      if (Y + K >= 0) and (Y + K < H) then
      begin
        A := A + Ys[Y + K];
        Inc(N);
      end;
    Sm[Y] := A / Max(1, N);
  end;
  MaxS := 0.0001;
  for Y := 0 to H - 1 do
    if Sm[Y] > MaxS then
      MaxS := Sm[Y];

  SetLength(Lines, 0);
  SetLength(LineStr, 0);
  MinGap := Max(8, H div 16);
  for Y := 1 to H - 2 do
    if (Sm[Y] >= Sm[Y - 1]) and (Sm[Y] > Sm[Y + 1]) and (Sm[Y] > 0.28 * MaxS) then
    begin
      if (Length(Lines) = 0) or (Y - Lines[High(Lines)] >= MinGap) then
      begin
        SetLength(Lines, Length(Lines) + 1);
        SetLength(LineStr, Length(LineStr) + 1);
        Lines[High(Lines)] := Y;
        LineStr[High(LineStr)] := Sm[Y];
      end
      else if Sm[Y] > LineStr[High(LineStr)] then
      begin
        Lines[High(Lines)] := Y;
        LineStr[High(LineStr)] := Sm[Y];
      end;
    end;

  { A product row can carry a strong specular line inside it, which splits one
    shelf into two.  Merge whatever sits closer than 0.62 of the typical row. }
  if Length(Lines) > 2 then
  begin
    MedGap := 0;
    for I := 1 to High(Lines) do
      MedGap := MedGap + (Lines[I] - Lines[I - 1]);
    MedGap := Max(10, MedGap div High(Lines));
    KeepN := 1;
    Lines[0] := Lines[0];
    LineStr[0] := LineStr[0];
    for I := 1 to High(Lines) do
    begin
      if Lines[I] - Lines[KeepN - 1] >= Round(0.62 * MedGap) then
      begin
        Lines[KeepN] := Lines[I];
        LineStr[KeepN] := LineStr[I];
        Inc(KeepN);
      end
      else if LineStr[I] > LineStr[KeepN - 1] then
      begin
        Lines[KeepN - 1] := Lines[I];
        LineStr[KeepN - 1] := LineStr[I];
      end;
    end;
    SetLength(Lines, KeepN);
  end;

  { --- rows ------------------------------------------------------------- }
  P.Bands := 0;
  { the bay runs to the picture edge, so the head and tail strips are rows
    too; without them a photo whose lower boards are faint would report only
    its top half }
  MinRow := Max(10, H div 34);
  if (Length(Lines) > 0) and (Lines[0] >= MinRow) then
  begin
    P.BandTop[P.Bands] := 2;
    P.BandBot[P.Bands] := Lines[0];
    Inc(P.Bands);
  end;
  for I := 0 to High(Lines) - 1 do
  begin
    T := Lines[I];
    Bm := Lines[I + 1];
    if (Bm - T >= MinRow) and (P.Bands < RsMaxBands) then
    begin
      P.BandTop[P.Bands] := T;
      P.BandBot[P.Bands] := Bm;
      Inc(P.Bands);
    end;
  end;
  if (Length(Lines) > 0) and (P.Bands < RsMaxBands) and
     (H - 2 - Lines[High(Lines)] >= MinRow) then
  begin
    P.BandTop[P.Bands] := Lines[High(Lines)];
    P.BandBot[P.Bands] := H - 2;
    Inc(P.Bands);
  end;

  { --- per-row reading -------------------------------------------------- }
  for Bd := 0 to P.Bands - 1 do
  begin
    Hgt := P.BandBot[Bd] - P.BandTop[Bd];
    { skip the board itself and the price rail at the bottom front }
    T := P.BandTop[Bd] + Max(2, Round(0.14 * Hgt));
    Bm := P.BandBot[Bd] - Max(2, Round(0.30 * Hgt));
    if Bm <= T + 3 then
    begin
      T := P.BandTop[Bd] + 2;
      Bm := P.BandBot[Bd] - 2;
    end;
    if Bm <= T + 1 then
      Continue;

    SetLength(Chr, W);
    SetLength(Tex, W);
    SetLength(Sco, W);
    SetLength(ColCh, Bm - T);
    for X := 0 to W - 1 do
    begin
      TAcc := 0; Lo := 1e9; Hi := -1e9;
      XL := Max(0, X - 1);
      XR := Min(W - 1, X + 1);
      for Y := T to Bm - 1 do
      begin
        ColCh[Y - T] := Ch[Y * W + X];
        TAcc := TAcc + Abs(Gr[Y * W + XR] - Gr[Y * W + XL]);
        if Gr[Y * W + X] < Lo then
          Lo := Gr[Y * W + X];
        if Gr[Y * W + X] > Hi then
          Hi := Gr[Y * W + X];
      end;
      N := Bm - T;
      { the label band of a pack is 15-40% of a row, so the column is read at
        its coloured part, not at its average: an average drowns a short pack
        in the air above it }
      Chr[X] := RsPct(ColCh, 0.80);
      { texture: edge energy across the column plus the shading swing down it;
        a perforated back panel is busy as well, so this cue never decides
        anything on its own }
      Tex[X] := Min(1.0, (TAcc / N) * 255.0 / 55.0 + (Hi - Lo) * 0.55);
      Sco[X] := 0.62 * Chr[X] + 0.38 * Tex[X];
    end;
    P.ChrMed[Bd] := RsMedian(Chr);
    P.TexMed[Bd] := RsMedian(Tex);

    OtsuT := RsOtsu(Sco);
    MdS := RsMedian(Sco);
    MadS := Max(0.004, RsMad(Sco));
    MinS := Sco[0];
    MaxS2 := Sco[0];
    for X := 1 to W - 1 do
    begin
      if Sco[X] < MinS then MinS := Sco[X];
      if Sco[X] > MaxS2 then MaxS2 := Sco[X];
    end;
    { a row of one repeated pack is flat: no cut can be adaptive on it, the
      level decides. }
    Uni := (MaxS2 - MinS) < 0.05;
    AllOn := MdS > 0.18;

    SetLength(M1, W);
    SetLength(M2, W);
    SetLength(M3, W);
    SetLength(M4, W);
    SetLength(M5, W);
    for X := 0 to W - 1 do
    begin
      M1[X] := Chr[X] > 0.13;
      M2[X] := Tex[X] > 0.34;
      if Uni then
      begin
        M3[X] := AllOn;
        M4[X] := AllOn;
      end
      else
      begin
        M3[X] := Sco[X] > OtsuT;
        M4[X] := Sco[X] > MdS + 0.6 * MadS;
      end;
      { the ensemble keeps a column unless both adaptive cuts reject it, and
        trusts a clearly coloured column even when the two cuts disagree }
      M5[X] := M1[X] or (M3[X] and M4[X]);
    end;
    { the picture edge is a wall or a bay divider, never a facing: pad it so a
      dark margin does not read as a permanent gap on every row }
    if W > 2 * RsDilate + 4 then
      for X := 0 to RsDilate - 1 do
      begin
        M1[X] := True; M2[X] := True; M3[X] := True; M4[X] := True; M5[X] := True;
        M1[W - 1 - X] := True; M2[W - 1 - X] := True; M3[W - 1 - X] := True;
        M4[W - 1 - X] := True; M5[W - 1 - X] := True;
      end;
    P.Fill[1][Bd] := CoverFrac(M1, W);
    P.Fill[2][Bd] := CoverFrac(M2, W);
    P.Fill[3][Bd] := CoverFrac(M3, W);
    P.Fill[4][Bd] := CoverFrac(M4, W);
    P.Fill[5][Bd] := CoverFrac(M5, W);

    { keep the widest empty stretches of the voting route, so the page can
      outline them on the photograph itself instead of quoting an average }
    P.GapN[Bd] := 0;
    RunA := -1;
    SetLength(RunL, 0);
    SetLength(RunR, 0);
    for X := 0 to W - 1 do
    begin
      if not M5[X] then
      begin
        if RunA < 0 then
          RunA := X;
      end
      else if RunA >= 0 then
      begin
        SetLength(RunL, Length(RunL) + 1);
        SetLength(RunR, Length(RunR) + 1);
        RunL[High(RunL)] := RunA + RsDilate;
        RunR[High(RunR)] := X - 1 - RsDilate;
        RunA := -1;
      end;
    end;
    if RunA >= 0 then
    begin
      SetLength(RunL, Length(RunL) + 1);
      SetLength(RunR, Length(RunR) + 1);
      RunL[High(RunL)] := RunA + RsDilate;
      RunR[High(RunR)] := W - 1 - RsDilate;
    end;
    Best[0] := -1;
    Best[1] := -1;
    Best[2] := -1;
    for Sx := 0 to High(RunL) do
    begin
      if RunR[Sx] - RunL[Sx] + 1 < 6 then
        Continue;
      for Slot := 0 to 2 do
        if (Best[Slot] < 0) or (RunR[Sx] - RunL[Sx] >
          RunR[Best[Slot]] - RunL[Best[Slot]]) then
        begin
          for Mv := 2 downto Slot + 1 do
            Best[Mv] := Best[Mv - 1];
          Best[Slot] := Sx;
          Break;
        end;
    end;
    for Slot := 0 to 2 do
      if Best[Slot] >= 0 then
      begin
        P.GapSeg[Bd, P.GapN[Bd]].A := RunL[Best[Slot]];
        P.GapSeg[Bd, P.GapN[Bd]].B := RunR[Best[Slot]];
        Inc(P.GapN[Bd]);
      end;
  end;
end;

function RsGapOf(const P: TRsPhoto; const Route: Integer): Double;
var
  Bd: Integer;
  Sum: Double;
begin
  Result := 0;
  if P.Bands = 0 then
    Exit;
  Sum := 0;
  for Bd := 0 to P.Bands - 1 do
    Sum := Sum + P.Fill[Route][Bd];
  Result := 1.0 - Sum / P.Bands;
end;

function RsWorstBand(const D: TRsData; const Route, Photo: Integer): Integer;
var
  Bd, Best: Integer;
  V, BestV: Double;
begin
  Best := 0;
  if Route = 0 then
    BestV := 1 - D.Photos[Photo].Fill[5][0]
  else
    BestV := D.Photos[Photo].Fill[Route][0];
  for Bd := 1 to D.Photos[Photo].Bands - 1 do
  begin
    if Route = 0 then
      V := D.Photos[Photo].Fill[5][Bd]
    else
      V := D.Photos[Photo].Fill[Route][Bd];
    if V < BestV then
    begin
      BestV := V;
      Best := Bd;
    end;
  end;
  Result := Best;
end;

procedure RsMakeData(out D: TRsData; const BaseDir: string);
var
  I, N: Integer;
  S: string;
  T0: TTimeTick;
  GapSum: Double;
begin
  T0 := GetTimeTick;
  D := Default(TRsData);
  N := 0;
  for I := 0 to RsPhotos - 1 do
  begin
    D.Rasters[I] := NewRaster;
    S := JpegPath(BaseDir, PhotoTable[I].FileName);
    if FileExists(S) then
      D.Rasters[I].LoadFromFile(S);
    LoadPhoto(D.Photos[I], D.Rasters[I]);
    { LoadPhoto starts from a blank record, so the audit metadata goes in
      afterwards }
    D.Photos[I].Key := PhotoTable[I].Key;
    D.Photos[I].Title := PhotoTable[I].Title;
    D.Photos[I].GapGrade := PhotoTable[I].GapGrade;
    case I of
      3: D.Photos[I].RowMargin := 520;
      4: D.Photos[I].RowMargin := 680;
    else
      D.Photos[I].RowMargin := 540;
    end;
    Inc(N, D.Photos[I].Bands);
  end;
  GapSum := 0;
  for I := 0 to RsPhotos - 1 do
    GapSum := GapSum + RsGapOf(D.Photos[I], 5);
  D.Summary := Format('%d photos, %d rows, mean gap %.0f%%, read in %d ms',
    [RsPhotos, N, GapSum / RsPhotos * 100, GetTimeTick - T0]);
end;

procedure RsFreeData(var D: TRsData);
var
  I: Integer;
begin
  for I := 0 to RsPhotos - 1 do
    if D.Rasters[I] <> nil then
    begin
      DisposeObject(D.Rasters[I]);
      D.Rasters[I] := nil;
    end;
end;

function RsMakeFit(const D: TRsData; const Route: Integer): TRsFit;
var
  I, Bd: Integer;
  { Gap and Anchor were inline declarations in the Delphi build; fpc 3.2.2 has
    none, so they live here and are assigned where they were declared. }
  Gap, Anchor: Double;
  GapMaeSum, GradeMaeSum, FillSum, LostT, LostP: Double;
  WorstPred, WorstTrue: Integer;
  Hit, HitN, Disagree, Rows: Integer;
  T0: TTimeTick;
begin
  T0 := GetTimeTick;
  Result := Default(TRsFit);
  GapMaeSum := 0; GradeMaeSum := 0; FillSum := 0; LostT := 0; LostP := 0;
  Hit := 0; HitN := 0; Disagree := 0; Rows := 0;

  for I := 0 to RsPhotos - 1 do
    for Bd := 0 to D.Photos[I].Bands - 1 do
    begin
      Inc(Rows);
      FillSum := FillSum + D.Photos[I].Fill[Route][Bd];
      LostP := LostP + (1.0 - D.Photos[I].Fill[Route][Bd]) * D.Photos[I].RowMargin;
      LostT := LostT + (1.0 - RsAnchor(D.Photos[I].GapGrade)) *
        D.Photos[I].RowMargin;
      if (D.Photos[I].Fill[Route][Bd] < 0.45) and (D.Photos[I].GapGrade <= 1) then
        Inc(Result.OverCalls);
      if (D.Photos[I].Fill[Route][Bd] > 0.75) and (D.Photos[I].GapGrade >= 3) then
        Inc(Result.UnderCalls);
    end;

  for I := 0 to RsPhotos - 1 do
  begin
    Gap := RsGapOf(D.Photos[I], Route);
    Anchor := RsAnchor(D.Photos[I].GapGrade);
    GapMaeSum := GapMaeSum + Abs(Gap - Anchor);
    GradeMaeSum := GradeMaeSum + Abs(RsGrade(Gap) - D.Photos[I].GapGrade);
    if Abs(Gap - RsGapOf(D.Photos[I], 4)) > 0.25 then
      Inc(Disagree);
  end;

  { which photograph is the emptiest.  The audit has a tie (two bare bays),
    so the call counts only when the photograph picked is one of the audited
    driest. }
  WorstTrue := 0;
  for I := 1 to RsPhotos - 1 do
    if RsAnchor(D.Photos[I].GapGrade) > RsAnchor(D.Photos[WorstTrue].GapGrade) then
      WorstTrue := I;
  WorstPred := 0;
  for I := 1 to RsPhotos - 1 do
    if RsGapOf(D.Photos[I], Route) > RsGapOf(D.Photos[WorstPred], Route) then
      WorstPred := I;
  Inc(HitN);
  if D.Photos[WorstPred].GapGrade >= D.Photos[WorstTrue].GapGrade then
    Inc(Hit);

  Result.Photos := RsPhotos;
  Result.Rows := Rows;
  Result.FillMean := FillSum / Max(1, Rows);
  Result.GapMae := GapMaeSum / RsPhotos * 100;
  Result.GradeMae := GradeMaeSum / RsPhotos;
  Result.WorstHit := Hit / Max(1, HitN);
  Result.CostRel := Abs(LostP - LostT) / Max(1.0, LostT);
  Result.ReviewPhotos := Disagree;
  Result.LostTrue := LostT;
  Result.LostPred := LostP;
  Result.Score := 0.40 * (1.0 - Min(1.0, Result.GapMae / 100)) +
    0.30 * (1.0 - Result.GradeMae / 4) +
    0.15 * Result.WorstHit +
    0.15 * (1.0 - Min(1.0, Result.CostRel));
  Result.Ms := Integer(GetTimeTick - T0);
end;

function RsOtsu(const V: array of Double): Double;
var
  Bins: array [0 .. 31] of Integer;
  I, K, Total, Wb, Wf: Integer;
  MX, Sum, SumB, Mu0, Mu1, Best, Between, BinW: Double;
begin
  Result := 0;
  if Length(V) = 0 then
    Exit;
  MX := 0;
  for I := 0 to High(V) do
    if V[I] > MX then
      MX := V[I];
  if MX <= 1e-9 then
    Exit;
  BinW := MX / 32;
  for I := 0 to 31 do
    Bins[I] := 0;
  for I := 0 to High(V) do
  begin
    K := Trunc(V[I] / BinW);
    if K > 31 then
      K := 31;
    Inc(Bins[K]);
  end;
  Total := Length(V);
  Sum := 0;
  for I := 0 to 31 do
    Sum := Sum + Bins[I] * (I + 0.5) * BinW;
  Wb := 0;
  SumB := 0;
  Best := -1;
  for I := 0 to 31 do
  begin
    Wb := Wb + Bins[I];
    if Wb = 0 then
      Continue;
    Wf := Total - Wb;
    if Wf <= 0 then
      Break;
    SumB := SumB + Bins[I] * (I + 0.5) * BinW;
    Mu0 := SumB / Wb;
    Mu1 := (Sum - SumB) / Wf;
    Between := Wb * Wf * Sqr(Mu0 - Mu1);
    if Between > Best then
    begin
      Best := Between;
      Result := (I + 1) * BinW;
    end;
  end;
end;

function RsPct(const V: array of Double; const Q: Double): Double;
var
  Tmp: array of Double;
  I, J, N: Integer;
  V0: Double;
begin
  Result := 0;
  N := Length(V);
  if N = 0 then
    Exit;
  SetLength(Tmp, N);
  for I := 0 to N - 1 do
    Tmp[I] := V[I];
  for I := 1 to N - 1 do
  begin
    V0 := Tmp[I];
    J := I - 1;
    while (J >= 0) and (Tmp[J] > V0) do
    begin
      Tmp[J + 1] := Tmp[J];
      Dec(J);
    end;
    Tmp[J + 1] := V0;
  end;
  I := Round(Q * (N - 1));
  if I < 0 then
    I := 0;
  if I > N - 1 then
    I := N - 1;
  Result := Tmp[I];
end;

function RsMedian(const V: array of Double): Double;
var
  Tmp: array of Double;
  I, J, N: Integer;
  V0: Double;
begin
  Result := 0;
  N := Length(V);
  if N = 0 then
    Exit;
  SetLength(Tmp, N);
  for I := 0 to N - 1 do
    Tmp[I] := V[I];
  { insertion sort is fine for the few hundred columns of one row }
  for I := 1 to N - 1 do
  begin
    V0 := Tmp[I];
    J := I - 1;
    while (J >= 0) and (Tmp[J] > V0) do
    begin
      Tmp[J + 1] := Tmp[J];
      Dec(J);
    end;
    Tmp[J + 1] := V0;
  end;
  Result := Tmp[N div 2];
end;

function RsMad(const V: array of Double): Double;var
  Dev: array of Double;
  I, N: Integer;
  M: Double;
begin
  Result := 0;
  N := Length(V);
  if N = 0 then
    Exit;
  M := RsMedian(V);
  SetLength(Dev, N);
  for I := 0 to N - 1 do
    Dev[I] := Abs(V[I] - M);
  Result := RsMedian(Dev);
end;

end.
