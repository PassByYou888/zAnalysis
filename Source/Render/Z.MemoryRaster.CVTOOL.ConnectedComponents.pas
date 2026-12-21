{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : connected components with statistics.                * }
{ *                                                                              * }
{ * Ported from modules/imgproc/src/connectedcomponents.cpp, keeping the         * }
{ * externally visible semantics of cv::connectedComponentsWithStats:            * }
{ *   - label 0 is the background, components start at 1                         * }
{ *   - stats are (left, top, width, height, area), index 0 describes the        * }
{ *     background as well                                                       * }
{ *   - centroids are the arithmetic mean of the pixel coordinates               * }
{ *                                                                              * }
{ * Deliberate differences                                                       * }
{ *   - upstream does not document the numbering order of components; this port  * }
{ *     guarantees a stable, raster scan order: the component whose first        * }
{ *     pixel is met first while scanning top to bottom, left to right is        * }
{ *     numbered 1. Tests rely on that guarantee, upstream users cannot.         * }
{ *   - For an empty label upstream leaves CC_STAT_TOP at INT_MAX (an artefact); * }
{ *     this port reports left/top = -1 and area/size = 0 instead.               * }
{ *   - Centroids of empty labels are 0 rather than NaN, because NaN cannot be   * }
{ *     represented portably in a Pascal constant without FPU traps.             * }
{ *                                                                              * }
{ * The implementation is the classic two pass union find: pass one assigns      * }
{ * provisional labels and merges neighbours, pass two compacts the roots and    * }
{ * accumulates the statistics in a single sweep.                                * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.ConnectedComponents;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  { One row of the upstream statistics matrix. }
  TCVTOOLComponentStat = record
    Left: Integer;
    Top: Integer;
    Width: Integer;
    Height: Integer;
    Area: Integer;
    CentroidX: Double;
    CentroidY: Double;
  end;

  { Named dynamic array types. Delphi refuses to assign an open array
    parameter (or a local declared as 'array of X') straight into a field
    declared as 'array of X': the two types are not identical there, while FPC
    accepts it. Naming the types keeps both compilers happy (probe_delphi_types
    reproduces the original E2008 error). }
  TCVTOOLIntArray = array of Integer;
  TCVTOOLInt64Array = array of Int64;
  TCVTOOLComponentStatArray = array of TCVTOOLComponentStat;

  TCVTOOLConnectedComponents = class(TCore_Object_Intermediate)
  private
    FWidth: Integer;
    FHeight: Integer;
    FCount: Integer;
    FLabels: TCVTOOLIntArray;
    FStats: TCVTOOLComponentStatArray;
    function GetLabel(const X, Y: Integer): Integer;
  public
    constructor Create;
    destructor Destroy; override;

    { Frees all storage but keeps the object usable. }
    procedure Clear;
    { Number of components, excluding the background. }
    property Count: Integer read FCount;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    { Label of a pixel; 0 for background. Out of range coordinates clamp. }
    property Labels[const X, Y: Integer]: Integer read GetLabel; default;
    { Index 0 is the background, 1..Count are components. }
    function Stat(const Index: Integer): TCVTOOLComponentStat;
    function IsValidLabel(const Index: Integer): Boolean;
  end;

{ connectivity8 selects 8 connected labelling, otherwise 4 connected. }
function ConnectedComponentsPlane(const Src: TRasterPlane8;
  const Connectivity8: Boolean = True): TCVTOOLConnectedComponents;

function ConnectedComponentsBinary(const Src: TMorphologyBinaryzation;
  const Connectivity8: Boolean = True): TCVTOOLConnectedComponents;

{ Grey raster entry point: a pixel is foreground when its grey value is at
  least Threshold (Threshold is clamped to >= 1). }
function ConnectedComponentsRaster(const Src: TMRaster;
  const Threshold: Byte = 1;
  const Connectivity8: Boolean = True;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLConnectedComponents;

{ Writes True for every pixel whose label equals Index. }
procedure ComponentMask(const CC: TCVTOOLConnectedComponents; const Index: Integer;
  const Dst: TMorphologyBinaryzation);

{ Debug helper: paints every component with a deterministic pseudo colour. }
procedure DrawComponentLabels(const CC: TCVTOOLConnectedComponents; const Dst: TMRaster);

implementation

constructor TCVTOOLConnectedComponents.Create;
begin
  inherited Create;
  FWidth := 0;
  FHeight := 0;
  FCount := 0;
end;

destructor TCVTOOLConnectedComponents.Destroy;
begin
  SetLength(FLabels, 0);
  SetLength(FStats, 0);
  inherited Destroy;
end;

procedure TCVTOOLConnectedComponents.Clear;
begin
  FWidth := 0;
  FHeight := 0;
  FCount := 0;
  SetLength(FLabels, 0);
  SetLength(FStats, 0);
end;

function TCVTOOLConnectedComponents.GetLabel(const X, Y: Integer): Integer;
begin
  if (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := FLabels[CVTOOLClampInt(X, 0, FWidth - 1) + CVTOOLClampInt(Y, 0, FHeight - 1) * FWidth];
end;

function TCVTOOLConnectedComponents.IsValidLabel(const Index: Integer): Boolean;
begin
  Result := (Index >= 0) and (Index <= FCount);
end;

function TCVTOOLConnectedComponents.Stat(const Index: Integer): TCVTOOLComponentStat;
begin
  FillChar(Result, SizeOf(Result), 0);
  if not IsValidLabel(Index) then
    begin
      Result.Left := -1;
      Result.Top := -1;
      Exit;
    end;
  Result := FStats[Index];
end;

procedure BuildComponents(const Src: TRasterPlane8; const Connectivity8: Boolean;
  const CC: TCVTOOLConnectedComponents);
var
  W, H, x, y, Index: Integer;
  LabelsArr: TCVTOOLIntArray;
  Parent, Rank: TCVTOOLIntArray;
  LabelCount: Integer;
  a, b, c, d, MinLabel, i: Integer;
  Root: Integer;
  Compact: TCVTOOLIntArray;
  NextCompact: Integer;
  Line: PByte;
  RowIdx, PrevRowIdx: Integer;
  Stats: TCVTOOLComponentStatArray;
  SumX, SumY: TCVTOOLInt64Array;
  ID: Integer;

  function NewLabel: Integer;
  begin
    Inc(LabelCount);
    if LabelCount >= Length(Parent) then
      begin
        if Length(Parent) = 0 then
            SetLength(Parent, 4096)
        else
            SetLength(Parent, Length(Parent) * 2);
        SetLength(Rank, Length(Parent));
      end;
    Parent[LabelCount] := LabelCount;
    Rank[LabelCount] := 0;
    Result := LabelCount;
  end;

  function FindRoot(L: Integer): Integer;
  var
    Temp: Integer;
  begin
    Result := L;
    while Parent[Result] <> Result do
        Result := Parent[Result];
    { Path halving keeps the trees flat without recursion. }
    while Parent[L] <> Result do
      begin
        Temp := Parent[L];
        Parent[L] := Result;
        L := Temp;
      end;
  end;

  procedure Union(const A_, B_: Integer);
  var
    ra, rb: Integer;
  begin
    ra := FindRoot(A_);
    rb := FindRoot(B_);
    if ra = rb then
        Exit;
    if Rank[ra] < Rank[rb] then
        Parent[ra] := rb
    else if Rank[ra] > Rank[rb] then
        Parent[rb] := ra
    else
      begin
        Parent[rb] := ra;
        Inc(Rank[ra]);
      end;
  end;

begin
  CC.Clear;
  if (Src = nil) or Src.IsEmpty then
      Exit;

  W := Src.Width;
  H := Src.Height;
  CC.FWidth := W;
  CC.FHeight := H;

  SetLength(LabelsArr, W * H);
  FillChar(LabelsArr[0], Length(LabelsArr) * SizeOf(Integer), 0);
  SetLength(Parent, 0);
  SetLength(Rank, 0);
  LabelCount := 0;

  { Pass 1: provisional labels and unions. }
  for y := 0 to H - 1 do
    begin
      Line := Src.ScanLine[y];
      RowIdx := y * W;
      if y > 0 then
          PrevRowIdx := (y - 1) * W
      else
          PrevRowIdx := -1;

      for x := 0 to W - 1 do
        begin
          if PByteBuffer(Line)^[x] = 0 then
              Continue;

          MinLabel := 0;
          a := 0;
          b := 0;
          c := 0;
          d := 0;

          if x > 0 then
              a := LabelsArr[RowIdx + x - 1];
          if y > 0 then
              b := LabelsArr[PrevRowIdx + x];
          if Connectivity8 then
            begin
              if (x > 0) and (y > 0) then
                  c := LabelsArr[PrevRowIdx + x - 1];
              if (x + 1 < W) and (y > 0) then
                  d := LabelsArr[PrevRowIdx + x + 1];
            end;

          if a > 0 then
              MinLabel := a;
          if (b > 0) and ((MinLabel = 0) or (b < MinLabel)) then
              MinLabel := b;
          if (c > 0) and ((MinLabel = 0) or (c < MinLabel)) then
              MinLabel := c;
          if (d > 0) and ((MinLabel = 0) or (d < MinLabel)) then
              MinLabel := d;

          if MinLabel = 0 then
            begin
              MinLabel := NewLabel;
            end
          else
            begin
              if (a > 0) and (a <> MinLabel) then
                  Union(MinLabel, a);
              if (b > 0) and (b <> MinLabel) then
                  Union(MinLabel, b);
              if (c > 0) and (c <> MinLabel) then
                  Union(MinLabel, c);
              if (d > 0) and (d <> MinLabel) then
                  Union(MinLabel, d);
            end;

          LabelsArr[RowIdx + x] := MinLabel;
        end;
    end;

  { Pass 2: compact the roots into 1..N in raster scan order. }
  SetLength(Compact, LabelCount + 1);
  FillChar(Compact[0], Length(Compact) * SizeOf(Integer), 0);
  NextCompact := 0;
  for i := 0 to W * H - 1 do
    begin
      if LabelsArr[i] = 0 then
          Continue;
      Root := FindRoot(LabelsArr[i]);
      if Compact[Root] = 0 then
        begin
          Inc(NextCompact);
          Compact[Root] := NextCompact;
        end;
      LabelsArr[i] := Compact[Root];
    end;

  CC.FCount := NextCompact;
  SetLength(Stats, NextCompact + 1);
  FillChar(Stats[0], Length(Stats) * SizeOf(TCVTOOLComponentStat), 0);
  for i := 0 to NextCompact do
    begin
      Stats[i].Left := MaxInt;
      Stats[i].Top := MaxInt;
      Stats[i].Width := 0;
      Stats[i].Height := 0;
      Stats[i].Area := 0;
      Stats[i].CentroidX := 0;
      Stats[i].CentroidY := 0;
    end;
  SetLength(SumX, NextCompact + 1);
  SetLength(SumY, NextCompact + 1);

  for y := 0 to H - 1 do
    begin
      RowIdx := y * W;
      for x := 0 to W - 1 do
        begin
          ID := LabelsArr[RowIdx + x];
          if Stats[ID].Left > x then
              Stats[ID].Left := x;
          if Stats[ID].Top > y then
              Stats[ID].Top := y;
          if Stats[ID].Width < x then
              Stats[ID].Width := x; { temporarily the right edge }
          if Stats[ID].Height < y then
              Stats[ID].Height := y; { temporarily the bottom edge }
          Inc(Stats[ID].Area);
          Inc(SumX[ID], x);
          Inc(SumY[ID], y);
        end;
    end;

  { Convert right/bottom edges into width/height and finish centroids. }
  for i := 0 to NextCompact do
    begin
      if Stats[i].Area > 0 then
        begin
          Stats[i].Width := Stats[i].Width - Stats[i].Left + 1;
          Stats[i].Height := Stats[i].Height - Stats[i].Top + 1;
          Stats[i].CentroidX := SumX[i] / Stats[i].Area;
          Stats[i].CentroidY := SumY[i] / Stats[i].Area;
        end
      else
        begin
          Stats[i].Left := -1;
          Stats[i].Top := -1;
          Stats[i].Width := 0;
          Stats[i].Height := 0;
        end;
    end;

  CC.FLabels := LabelsArr;
  CC.FStats := Stats;
end;

function ConnectedComponentsPlane(const Src: TRasterPlane8;
  const Connectivity8: Boolean): TCVTOOLConnectedComponents;
begin
  Result := TCVTOOLConnectedComponents.Create;
  BuildComponents(Src, Connectivity8, Result);
end;

function ConnectedComponentsBinary(const Src: TMorphologyBinaryzation;
  const Connectivity8: Boolean): TCVTOOLConnectedComponents;
var
  Plane: TRasterPlane8;
  x, y: Integer;
begin
  Result := TCVTOOLConnectedComponents.Create;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;

  Plane := TRasterPlane8.Create;
  try
    Plane.SetSize(Src.Width, Src.Height);
    for y := 0 to Src.Height - 1 do
      for x := 0 to Src.Width - 1 do
        if Src.Pixel[x, y] then
            Plane.Pixel[x, y] := 255;
    BuildComponents(Plane, Connectivity8, Result);
  finally
    DisposeObject(Plane);
  end;
end;

function ConnectedComponentsRaster(const Src: TMRaster;
  const Threshold: Byte; const Connectivity8: Boolean;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLConnectedComponents;
var
  Plane: TRasterPlane8;
  x, y: Integer;
  T: Byte;
begin
  Result := TCVTOOLConnectedComponents.Create;
  if Src = nil then
      Exit;

  T := Threshold;
  if T = 0 then
      T := 1;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    for y := 0 to Plane.Height - 1 do
      for x := 0 to Plane.Width - 1 do
        if Plane.Pixel[x, y] >= T then
            Plane.Pixel[x, y] := 255
        else
            Plane.Pixel[x, y] := 0;
    BuildComponents(Plane, Connectivity8, Result);
  finally
    DisposeObject(Plane);
  end;
end;

procedure ComponentMask(const CC: TCVTOOLConnectedComponents; const Index: Integer;
  const Dst: TMorphologyBinaryzation);
var
  x, y: Integer;
begin
  if Dst = nil then
      Exit;
  if CC = nil then
    begin
      Dst.SetSize(0, 0, False);
      Exit;
    end;

  Dst.SetSize(CC.Width, CC.Height, False);
  for y := 0 to CC.Height - 1 do
    for x := 0 to CC.Width - 1 do
        Dst.Pixel[x, y] := CC.Labels[x, y] = Index;
end;

procedure DrawComponentLabels(const CC: TCVTOOLConnectedComponents; const Dst: TMRaster);
var
  x, y, ID: Integer;
begin
  if (CC = nil) or (Dst = nil) then
      Exit;

  Dst.SetSize(CC.Width, CC.Height, RColor(0, 0, 0, $FF));
  for y := 0 to CC.Height - 1 do
    for x := 0 to CC.Width - 1 do
      begin
        ID := CC.Labels[x, y];
        if ID = 0 then
            Dst.Pixel[x, y] := RColor(0, 0, 0, $FF)
        else
            Dst.Pixel[x, y] := RColor(32 + (ID * 37) and $DF, 32 + (ID * 91) and $DF,
          32 + (ID * 151) and $DF, $FF);
      end;
  Dst.DoChange;
end;

end.
