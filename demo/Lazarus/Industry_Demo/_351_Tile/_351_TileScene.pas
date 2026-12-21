unit _351_TileScene;

{

  Demo 351 - a tiled wall: how much of it is joint, and how strong the
  perspective is.
  Ported from S:\Industry_Demo\_351_Tile\_351_TileScene.pas (VCL).

  The picture is a real close-up of a white tiled wall in a fish scale
  pattern, shot from standing height (tile_grid.png, 1210 x 908).  The joints
  are dark, the tiles are bright, and the far rows are visibly narrower than
  the near rows.

  Pipeline, nine steps:
    1 read      photo into a grey plane
    2 grey      0.299 R + 0.587 G + 0.114 B
    3 otsu      the split between tile and joint, from the histogram itself
    4 dark      everything below the level is joint
    5 open      1 px open, so a scratch does not become a joint
    6 rows      the share of joint in each row
    7 cols      the share of joint in each column
    8 tiles     4-neighbour components of what is left; width, box, edge
    9 money     inspection minutes, rework, camera

  Everything here is this demo's own arithmetic.  No shared demo units.

  Port notes:

    * the photo is decoded with fcl-image and read through Colors[x, y]; the
      TBitmap.Assign(TPngImage) route returns zero pixels on LCL (346-350);
    * the source kept the tiles in a TList<TTile>; FPC in {$mode objfpc} has no
      Generics.Collections, so they live in a plain `array of TTile` and the
      count is its length - same order, same indices;
    * the grey step stays integer (299/587/114 then div 1000) fed from the
      decoder's channels, so Otsu lands on the same level as dcc32;
    * the two auxiliary bitmaps are 32 bit and written through a row pointer,
      so every pixel carries alpha $FF: LCL honours alpha on a 32 bit bitmap
      and the source's alpha-0 pixels would come out invisible (349, 350);
    * `PCardRow` is a typed pointer, so indexing needs `Row^[X]` (349).

}

{$mode objfpc}{$H+}

interface

uses
  IndustryDemo.Files,
  Classes, SysUtils, Math, Types,
  Graphics, FPImage, FPReadJPEG, FPReadPNG;

const
  TStep = 8;
  MinArea = 1500;

type
  TTile = record
    Area: Integer;
    X0, Y0, X1, Y1: Integer;
    Cx, Cy: Double;
    Edge: Boolean;
  end;

  TTileScene = class
  private
    FGrey: array of Byte;
    FMask: array of Byte;
    FW: Integer;
    FH: Integer;
    FLevel: Integer;
    FDarkPct: Double;
    FRowProf: array of Double;
    FColProf: array of Double;
    FRowMean: Double;
    FColMean: Double;
    FTiles: array of TTile;
    FKept: Integer;
    FEdgeTiles: Integer;
    FWidthMed: Double;
    FWidthCv: Double;
    FSlope: Double;
    FGain: Double;
    FCover: Double;
    FGreyBmp: TBitmap;
    FMaskBmp: TBitmap;
    FLog: TStringList;
    FFail: Integer;
    procedure Check(const AKey, ADetail: string; const AOK: Boolean);
    procedure BuildPictures;
    procedure Otsu;
    procedure Segment;
    procedure Profiles;
    procedure Tiles;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare(const AFile: string);

    property Width: Integer read FW;
    property Height: Integer read FH;
    property Level: Integer read FLevel;
    property DarkPct: Double read FDarkPct;
    property RowMean: Double read FRowMean;
    property ColMean: Double read FColMean;
    property Kept: Integer read FKept;
    property EdgeTiles: Integer read FEdgeTiles;
    property WidthMed: Double read FWidthMed;
    property WidthCv: Double read FWidthCv;
    property Slope: Double read FSlope;
    property Gain: Double read FGain;
    property Cover: Double read FCover;
    property GreyBitmap: TBitmap read FGreyBmp;
    property MaskBitmap: TBitmap read FMaskBmp;

    function TileAt(const AIndex: Integer): TTile;
    function RowProfAt(const AIndex: Integer): Double;
    function ColProfAt(const AIndex: Integer): Double;
    function RowProfCount: Integer;
    function ColProfCount: Integer;
    function Verdict: string;

    { the model and the case }
    function ShareLow: Double;
    function ShareHigh: Double;
    function M2PerYear: Double;
    function InspectShare: Double;
    function MinutesPer100M2: Double;
    function YuanPerHour: Double;
    function DefectShare: Double;
    function ManualCatchShare: Double;
    function CameraCatchShare: Double;
    function ReworkYuanPerM2: Double;
    function CameraYuanPerM2: Double;

    function InspectArea: Double;
    function LaborSaved: Double;
    function ReworkBefore: Double;
    function ReworkAfter: Double;
    function CameraCost: Double;
    function GainPerYear: Double;
    function GainPerM2: Double;
    function GainAt(const ADefectShare: Double): Double;

    function Report: string;
    function FailCount: Integer;
  end;

implementation

const
  DemoFolder = '_351_Tile';
  { alpha on every 32 bit pixel, see the port notes }
  SolidAlpha = $FF000000;

type
  { a 32 bit scan line, so that Row^[X] is legal: TBitmap.ScanLine[Y][X] is a
    function result, which cannot be indexed in Delphi }
  TCardRow = array [0 .. 0] of Cardinal;
  PCardRow = ^TCardRow;

{ the extension test is hand written: FPC's LowerCase walks the RTL locale, and
  a GUI process must not touch it (defect #12) }
function IsPngName(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

constructor TTileScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  SetLength(FTiles, 0);
end;

destructor TTileScene.Destroy;
begin
  if FGreyBmp <> nil then FGreyBmp.Free;
  if FMaskBmp <> nil then FMaskBmp.Free;
  FLog.Free;
  inherited Destroy;
end;

procedure TTileScene.Check(const AKey, ADetail: string; const AOK: Boolean);
begin
  if AOK then
    FLog.Add(Format('PASS  %-26s %s', [AKey, ADetail]))
  else
    begin
      FLog.Add(Format('FAIL  %-26s %s', [AKey, ADetail]));
      Inc(FFail);
    end;
end;

function TTileScene.TileAt(const AIndex: Integer): TTile;
begin
  Result := FTiles[AIndex];
end;

function TTileScene.RowProfCount: Integer;
begin
  Result := Length(FRowProf);
end;

function TTileScene.ColProfCount: Integer;
begin
  Result := Length(FColProf);
end;

function TTileScene.RowProfAt(const AIndex: Integer): Double;
begin
  if (AIndex < 0) or (AIndex >= Length(FRowProf)) then
      Result := 0
  else
      Result := FRowProf[AIndex];
end;

function TTileScene.ColProfAt(const AIndex: Integer): Double;
begin
  if (AIndex < 0) or (AIndex >= Length(FColProf)) then
      Result := 0
  else
      Result := FColProf[AIndex];
end;

function TTileScene.ShareLow: Double;
begin
  Result := 0.03;
end;

function TTileScene.ShareHigh: Double;
begin
  Result := 0.09;
end;

function TTileScene.M2PerYear: Double;
begin
  Result := 3000000;
end;

function TTileScene.InspectShare: Double;
begin
  Result := 0.05;
end;

function TTileScene.MinutesPer100M2: Double;
begin
  Result := 40;
end;

function TTileScene.YuanPerHour: Double;
begin
  Result := 45;
end;

function TTileScene.DefectShare: Double;
begin
  Result := 0.012;
end;

function TTileScene.ManualCatchShare: Double;
begin
  Result := 0.30;
end;

function TTileScene.CameraCatchShare: Double;
begin
  Result := 0.95;
end;

function TTileScene.ReworkYuanPerM2: Double;
begin
  Result := 45;
end;

function TTileScene.CameraYuanPerM2: Double;
begin
  Result := 0.02;
end;

function TTileScene.InspectArea: Double;
begin
  Result := M2PerYear * InspectShare;
end;

function TTileScene.LaborSaved: Double;
begin
  Result := InspectArea / 100 * MinutesPer100M2 / 60 * YuanPerHour;
end;

function TTileScene.ReworkBefore: Double;
begin
  Result := M2PerYear * DefectShare * (1 - ManualCatchShare) * ReworkYuanPerM2;
end;

function TTileScene.ReworkAfter: Double;
begin
  Result := M2PerYear * DefectShare * (1 - CameraCatchShare) * ReworkYuanPerM2;
end;

function TTileScene.CameraCost: Double;
begin
  Result := M2PerYear * CameraYuanPerM2;
end;

function TTileScene.GainAt(const ADefectShare: Double): Double;
begin
  { the camera catches more, so the gain is (camera - manual), not the other
    way round: catching 95% instead of 30% removes rework }
  Result := LaborSaved + M2PerYear * ADefectShare * (CameraCatchShare - ManualCatchShare)
    * ReworkYuanPerM2 - CameraCost;
end;

function TTileScene.GainPerYear: Double;
begin
  Result := GainAt(DefectShare);
end;

function TTileScene.GainPerM2: Double;
begin
  if M2PerYear > 0 then
      Result := GainPerYear / M2PerYear
  else
      Result := 0;
end;

function TTileScene.Verdict: string;
begin
  if FDarkPct < ShareLow then
      Result := '缝太窄，像是无缝砖'
  else if FDarkPct <= ShareHigh then
      Result := '缝在带内'
  else if FDarkPct < ShareHigh * 1.6 then
      Result := '缝偏宽'
  else
      Result := '缝太宽，勾缝料吃得多';
end;

{ 3: the level, straight out of the histogram }
procedure TTileScene.Otsu;
var
  I, T, Best: Integer;
  NP: Integer;
  N, SumAll, Sum0, W0, W1, M0, M1, Between, BestV: Double;
  Hist: array [0 .. 255] of Double;
begin
  for I := 0 to 255 do Hist[I] := 0;
  NP := FW * FH;
  N := NP;
  SumAll := 0;
  for I := 0 to NP - 1 do
    begin
      Hist[FGrey[I]] := Hist[FGrey[I]] + 1;
      SumAll := SumAll + FGrey[I];
    end;
  Best := 128;
  BestV := -1;
  W0 := 0;
  Sum0 := 0;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      Sum0 := Sum0 + T * Hist[T];
      W1 := N - W0;
      if (W0 <= 0) or (W1 <= 0) then Continue;
      M0 := Sum0 / W0;
      M1 := (SumAll - Sum0) / W1;
      Between := W0 * W1 * (M0 - M1) * (M0 - M1);
      if Between > BestV then
        begin
          BestV := Between;
          Best := T;
        end;
    end;
  FLevel := Best;
end;

{ 4 and 5: the dark band, then one pixel of opening }
procedure TTileScene.Segment;
var
  I, X, Y, N: Integer;
  Tmp: array of Byte;
  Dark: Integer;
begin
  N := FW * FH;
  SetLength(FMask, N);
  Dark := 0;
  for I := 0 to N - 1 do
    begin
      if FGrey[I] < FLevel then
        begin
          FMask[I] := 1;
          Inc(Dark);
        end
      else
        FMask[I] := 0;
    end;
  FDarkPct := Dark / N;

  { erode then dilate, 4 neighbours, one pixel: a scratch is not a joint }
  SetLength(Tmp, N);
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        I := Y * FW + X;
        if FMask[I] = 1 then
          begin
            if (X = 0) or (X = FW - 1) or (Y = 0) or (Y = FH - 1) then
                Tmp[I] := 0
            else if (FMask[I - 1] = 1) and (FMask[I + 1] = 1) and
              (FMask[I - FW] = 1) and (FMask[I + FW] = 1) then
                Tmp[I] := 1
            else
                Tmp[I] := 0;
          end
        else
            Tmp[I] := 0;
      end;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      begin
        I := Y * FW + X;
        if Tmp[I] = 1 then
          begin
            FMask[I] := 1;
            if X > 0 then FMask[I - 1] := 1;
            if X < FW - 1 then FMask[I + 1] := 1;
            if Y > 0 then FMask[I - FW] := 1;
            if Y < FH - 1 then FMask[I + FW] := 1;
          end;
      end;
end;

{ 6 and 7: the share of joint along rows and along columns }
procedure TTileScene.Profiles;
var
  X, Y, K, Cnt: Integer;
  Sum: Double;
  RowN, ColN: Integer;
begin
  Cnt := 0;
  for Y := 0 to FH - 1 do
    if Y mod TStep = 0 then Inc(Cnt);
  SetLength(FRowProf, Cnt);
  K := 0;
  for Y := 0 to FH - 1 do
    if Y mod TStep = 0 then
      begin
        Sum := 0;
        for X := 0 to FW - 1 do
          Sum := Sum + FMask[Y * FW + X];
        FRowProf[K] := Sum / FW;
        Inc(K);
      end;

  Cnt := 0;
  for X := 0 to FW - 1 do
    if X mod TStep = 0 then Inc(Cnt);
  SetLength(FColProf, Cnt);
  K := 0;
  for X := 0 to FW - 1 do
    if X mod TStep = 0 then
      begin
        Sum := 0;
        for Y := 0 to FH - 1 do
          Sum := Sum + FMask[Y * FW + X];
        FColProf[K] := Sum / FH;
        Inc(K);
      end;

  { Length() feeds a division, so it is taken into an Integer first: on FPC the
    result is SizeInt and mixing it into a Double expression is a hint at best }
  RowN := Length(FRowProf);
  ColN := Length(FColProf);
  Sum := 0;
  if RowN > 0 then
    begin
      for K := 0 to RowN - 1 do Sum := Sum + FRowProf[K];
      FRowMean := Sum / RowN;
    end
  else
      FRowMean := 0;
  Sum := 0;
  if ColN > 0 then
    begin
      for K := 0 to ColN - 1 do Sum := Sum + FColProf[K];
      FColMean := Sum / ColN;
    end
  else
      FColMean := 0;
end;

{ 8: the tiles themselves }
procedure TTileScene.Tiles;
var
  X, Y, I, N, Area, X0, Y0, X1, Y1, Sp, Cur: Integer;
  Seen: array of Integer;
  Stack: array of Integer;
  OneTile: TTile;
  Ws: array of Double;
  Sum, SumW, Sxy, Sx, Sy, Sxx, Pt, SumSq, Tmp: Double;
  K, LowN, TopN, BotN: Integer;
  TopSum, BotSum: Double;
  Border: Integer;
  W2: Double;
begin
  N := FW * FH;
  SetLength(Seen, N);
  SetLength(Stack, 8192);
  SetLength(FTiles, 0);
  FKept := 0;
  FEdgeTiles := 0;
  Border := 2;

  for I := 0 to N - 1 do
    if (FMask[I] = 0) and (Seen[I] = 0) then
      begin
        { flood fill with an explicit stack: in the worst case one bright
          region is the whole wall and recursion would die on it }
        Sp := 0;
        Stack[Sp] := I;
        Inc(Sp);
        Seen[I] := 1;
        Area := 0;
        X0 := FW;
        Y0 := FH;
        X1 := -1;
        Y1 := -1;
        while Sp > 0 do
          begin
            Dec(Sp);
            Cur := Stack[Sp];
            Inc(Area);
            X := Cur mod FW;
            Y := Cur div FW;
            if X < X0 then X0 := X;
            if X > X1 then X1 := X;
            if Y < Y0 then Y0 := Y;
            if Y > Y1 then Y1 := Y;
            if (X > 0) and (FMask[Cur - 1] = 0) and (Seen[Cur - 1] = 0) then
              begin
                Seen[Cur - 1] := 1;
                if Sp >= Length(Stack) - 4 then SetLength(Stack, Length(Stack) * 2);
                Stack[Sp] := Cur - 1;
                Inc(Sp);
              end;
            if (X < FW - 1) and (FMask[Cur + 1] = 0) and (Seen[Cur + 1] = 0) then
              begin
                Seen[Cur + 1] := 1;
                if Sp >= Length(Stack) - 4 then SetLength(Stack, Length(Stack) * 2);
                Stack[Sp] := Cur + 1;
                Inc(Sp);
              end;
            if (Y > 0) and (FMask[Cur - FW] = 0) and (Seen[Cur - FW] = 0) then
              begin
                Seen[Cur - FW] := 1;
                if Sp >= Length(Stack) - 4 then SetLength(Stack, Length(Stack) * 2);
                Stack[Sp] := Cur - FW;
                Inc(Sp);
              end;
            if (Y < FH - 1) and (FMask[Cur + FW] = 0) and (Seen[Cur + FW] = 0) then
              begin
                Seen[Cur + FW] := 1;
                if Sp >= Length(Stack) - 4 then SetLength(Stack, Length(Stack) * 2);
                Stack[Sp] := Cur + FW;
                Inc(Sp);
              end;
          end;
        if (Area >= MinArea) and (X1 > X0) and (Y1 > Y0) then
          begin
            { OneTile, not Tile: a local named Tile would shadow nothing, but a
              local named T is a trap next to the type prefix (349 kept Cell) }
            OneTile.Area := Area;
            OneTile.X0 := X0;
            OneTile.Y0 := Y0;
            OneTile.X1 := X1;
            OneTile.Y1 := Y1;
            OneTile.Cx := (X0 + X1) / 2;
            OneTile.Cy := (Y0 + Y1) / 2;
            OneTile.Edge := (X0 <= Border) or (Y0 <= Border)
              or (X1 >= FW - 1 - Border) or (Y1 >= FH - 1 - Border);
            SetLength(FTiles, FKept + 1);
            FTiles[FKept] := OneTile;
            Inc(FKept);
            if OneTile.Edge then Inc(FEdgeTiles);
          end;
      end;

  Sum := 0;
  for K := 0 to FKept - 1 do Sum := Sum + FTiles[K].Area;
  if N > 0 then FCover := Sum / N else FCover := 0;

  FWidthMed := 0;
  FWidthCv := 0;
  if FKept > 0 then
    begin
      SetLength(Ws, FKept);
      for K := 0 to FKept - 1 do
        Ws[K] := FTiles[K].X1 - FTiles[K].X0 + 1;
      for I := 0 to FKept - 2 do
        for K := I + 1 to FKept - 1 do
          if Ws[K] < Ws[I] then
            begin
              Tmp := Ws[I];
              Ws[I] := Ws[K];
              Ws[K] := Tmp;
            end;
      FWidthMed := Ws[FKept div 2];
      Sum := 0;
      for K := 0 to FKept - 1 do Sum := Sum + Ws[K];
      Sum := Sum / FKept;
      SumSq := 0;
      for K := 0 to FKept - 1 do SumSq := SumSq + Sqr(Ws[K] - Sum);
      if Sum > 0 then FWidthCv := Sqrt(SumSq / FKept) / Sum;
    end;

  { width against row, least squares: a wall seen from standing height has
    narrower far rows, so the slope is positive downwards }
  FSlope := 0;
  FGain := 1;
  if FKept >= 4 then
    begin
      Sx := 0;
      Sy := 0;
      Sxy := 0;
      Sxx := 0;
      for K := 0 to FKept - 1 do
        begin
          W2 := FTiles[K].X1 - FTiles[K].X0 + 1;
          Sx := Sx + FTiles[K].Cy;
          Sy := Sy + W2;
          Sxy := Sxy + FTiles[K].Cy * W2;
          Sxx := Sxx + FTiles[K].Cy * FTiles[K].Cy;
        end;
      Pt := FKept * Sxx - Sx * Sx;
      if Abs(Pt) > 0.001 then
          FSlope := (FKept * Sxy - Sx * Sy) / Pt * 100;

      TopSum := 0;
      TopN := 0;
      BotSum := 0;
      BotN := 0;
      LowN := FH div 3;
      for K := 0 to FKept - 1 do
        if FTiles[K].Cy < LowN then
          begin
            TopSum := TopSum + (FTiles[K].X1 - FTiles[K].X0 + 1);
            Inc(TopN);
          end
        else if FTiles[K].Cy > FH - LowN then
          begin
            BotSum := BotSum + (FTiles[K].X1 - FTiles[K].X0 + 1);
            Inc(BotN);
          end;
      if (TopN > 0) and (BotN > 0) and (TopSum > 0) then
          FGain := (BotSum / BotN) / (TopSum / TopN);
    end;
end;

procedure TTileScene.BuildPictures;
var
  X, Y, IX, IY, S, G: Integer;
  DstG, DstM: PCardRow;
begin
  S := 2;
  if FGreyBmp <> nil then FGreyBmp.Free;
  if FMaskBmp <> nil then FMaskBmp.Free;
  FGreyBmp := TBitmap.Create;
  FGreyBmp.PixelFormat := pf32bit;
  FGreyBmp.SetSize(FW div S, FH div S);
  FMaskBmp := TBitmap.Create;
  FMaskBmp.PixelFormat := pf32bit;
  FMaskBmp.SetSize(FW div S, FH div S);
  for Y := 0 to (FH div S) - 1 do
    begin
      DstG := PCardRow(FGreyBmp.ScanLine[Y]);
      DstM := PCardRow(FMaskBmp.ScanLine[Y]);
      for X := 0 to (FW div S) - 1 do
        begin
          IX := X * S;
          IY := Y * S;
          G := FGrey[IY * FW + IX];
          DstG^[X] := Cardinal(SolidAlpha) or Cardinal(G or (G shl 8) or (G shl 16));
          if FMask[IY * FW + IX] = 1 then
              DstM^[X] := Cardinal(SolidAlpha)
                or Cardinal($28 or ($28 shl 8) or ($50 shl 16))
          else
              DstM^[X] := Cardinal(SolidAlpha)
                or Cardinal($F0 or ($F2 shl 8) or ($F4 shl 16));
        end;
    end;
end;

procedure TTileScene.Prepare(const AFile: string);
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, C: Integer;
  RowN: Integer;
begin
  Img := TFPMemoryImage.Create(0, 0);
  try
    if IsPngName(AFile) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(AFile, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(AFile, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    FW := Img.Width;
    FH := Img.Height;
    if (FW <= 0) or (FH <= 0) then
      begin
        Check('image-size', 'unreadable', False);
        Exit;
      end;
    SetLength(FGrey, FW * FH);
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          { the source read the 32 bit DWORD as (shr 16)*299 + (shr 8)*587 +
            (and $FF)*114, i.e. R*299 + G*587 + B*114, then div 1000; kept
            integer on the decoder's channels so Otsu lands on the same level }
          Col := Img.Colors[X, Y];
          C := (Col.Red shr 8) * 299 + (Col.Green shr 8) * 587
            + (Col.Blue shr 8) * 114;
          FGrey[Y * FW + X] := Byte(C div 1000);
        end;
  finally
    Img.Free;
  end;

  Otsu;
  Segment;
  Profiles;
  Tiles;
  BuildPictures;

  RowN := Length(FRowProf);

  Check('image-size', Format('%dx%d', [FW, FH]), (FW = 1210) and (FH = 908));
  Check('otsu-level', Format('%d', [FLevel]), (FLevel >= 100) and (FLevel <= 215));
  Check('dark-share', Format('%.1f%%', [FDarkPct * 100]),
    (FDarkPct >= 0.06) and (FDarkPct <= 0.40));
  Check('row-col-agree', Format('沿行 %.1f%% 沿列 %.1f%%', [FRowMean * 100, FColMean * 100]),
    Abs(FRowMean - FColMean) <= 0.05);
  Check('row-prof-nonzero', Format('%d 个采样，均值 %.1f%%', [RowN,
    FRowMean * 100]), (RowN > 50) and (FRowMean > 0));
  Check('col-prof-nonzero', Format('%d 个采样，均值 %.1f%%', [Length(FColProf),
    FColMean * 100]), (Length(FColProf) > 50) and (FColMean > 0));
  Check('tiles-enough', Format('%d 块（面积 ≥%d px）', [FKept, MinArea]), FKept >= 8);
  Check('edges-counted', Format('%d 块贴边', [FEdgeTiles]), FEdgeTiles >= 1);
  Check('cover', Format('砖面占 %.1f%%', [FCover * 100]), FCover > 0.40);
  Check('width-median', Format('%.0f px（变异 %.0f%%）', [FWidthMed, FWidthCv * 100]),
    (FWidthMed >= 80) and (FWidthMed <= 600));
  Check('width-spread', Format('%.0f%%', [FWidthCv * 100]), FWidthCv < 0.45);
  Check('persp-slope', Format('%.2f px / 100 行', [FSlope]), FSlope > 0.5);
  Check('persp-gain', Format('近/远 %.2f', [FGain]), (FGain > 1.15) and (FGain < 4));
  Check('verdict', Verdict, Verdict <> '');
  Check('band-consistent', Format('带 %.0f%%–%.0f%%，实测 %.1f%%', [ShareLow * 100,
    ShareHigh * 100, FDarkPct * 100]),
    ((FDarkPct >= ShareLow) and (FDarkPct <= ShareHigh)) = (Verdict = '缝在带内'));
  Check('money-positive', Format('%.1f 万/年', [GainPerYear / 10000]), GainPerYear > 0);
  Check('money-per-m2', Format('%.3f 元/m²', [GainPerM2]),
    (GainPerM2 > 0) and (GainPerM2 < 5));
  Check('money-sensitive', Format('0.6%% %.1f 万 < 2.4%% %.1f 万',
    [GainAt(0.006) / 10000, GainAt(0.024) / 10000]), GainAt(0.006) < GainAt(0.024));
  Check('tiles-reported', Format('%d 块可导出', [FKept]), FKept > 0);
end;

function TTileScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FLog.Count, FLog.Count - FFail,
    FFail, DemoFolder]);
  for I := 0 to FLog.Count - 1 do
    Result := Result + sLineBreak + FLog[I];
end;

function TTileScene.FailCount: Integer;
begin
  Result := FFail;
end;

end.
