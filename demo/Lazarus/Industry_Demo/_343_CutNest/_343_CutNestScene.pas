unit _343_CutNestScene;

{

  Demo 343 - garment lay nesting.

  A 150 cm roll, 61 pieces in 12 styles.  Two readings of the same cut: sort by
  width and you get 36 rows / 21.05 m / 73.7%; sort by length and you get 37
  rows / 20.55 m / 75.5%.  More rows, shorter cloth - the row count is the
  number people quote, the metres are the number you pay for.

  The what-if is the roll width: 160 / 170 / 180 cm does not fix anything,
  because the 140 cm body panel already owns a whole row.

  Ported from S:\Industry_Demo\_343_CutNest\_343_CutNestScene.pas.

  Port notes:
    * `TArray<T>` is a Delphi-mode alias that FPC's objfpc mode does not define,
      so the records use hand-written dynamic array aliases.  The alias has to be
      declared before the record that contains it, which is why the array types
      sit between `TCutPiece` and `TCutRow`;
    * `ClothPriceM2` is a typed Double - an untyped real constant would be a
      Single on FPC and the waste money is compared to two decimals;
    * the source's unused `FItems` field is dropped: it is created empty and
      never read.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math;

type
  TCutPiece = record
    Item: Integer;
    W: Double;
    L: Double;
  end;

  TCutPieceArray = array of TCutPiece;

  TCutRow = record
    Height: Double;
    Used: Double;
    Pieces: TCutPieceArray;
  end;

  TCutRowArray = array of TCutRow;

  TCutPlan = record
    Rows: TCutRowArray;
    LengthCm: Double;
    UtilPct: Double;
    WasteCm2: Double;
    WasteYuan: Double;
  end;

  TCutNestScene = class
  private
    FNames: array of string;
    FWid: array of Double;
    FLen: array of Double;
    FQty: array of Integer;
    FTotalPieces: Integer;
    FAreaCm2: Double;
    FIdealCm: Double;
    FRoll: Double;
    FPlanW: TCutPlan;
    FPlanL: TCutPlan;
    FChecks: Integer;
    FFails: Integer;
    FTrace: TStringList;
    procedure Add(const AName: string; const AW, AL: Double; const AQty: Integer);
    function Pack(const ARoll: Double; const AByLength: Boolean): TCutPlan;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure Repack(const ARoll: Double);
    function ItemCount: Integer;
    function ItemName(const I: Integer): string;
    function ItemWidth(const I: Integer): Double;
    function ItemLength(const I: Integer): Double;
    function ItemQty(const I: Integer): Integer;
    function PlanWidth: TCutPlan;
    function PlanLength: TCutPlan;
    function Roll: Double;
    function TotalPieces: Integer;
    function AreaCm2: Double;
    function IdealCm: Double;
    function IdealMeters: Double;
    function PlanFor(const AByLength: Boolean): TCutPlan;
    function MaxItemWidth: Double;
    function DeadMargin: Double;
    function RollRows(const ARoll: Double): Integer;
    function RollMeters(const ARoll: Double): Double;
    function RollUtil(const ARoll: Double): Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_343_CutNest';
  { typed on purpose - see the unit header }
  ClothPriceM2: Double = 28.0;

constructor TCutNestScene.Create;
begin
  inherited Create;
  FChecks := 0;
  FFails := 0;
  FTrace := TStringList.Create;
  Add('大身', 140, 70, 3);
  Add('袖子', 120, 55, 4);
  Add('下摆', 110, 45, 5);
  Add('裙片', 100, 60, 4);
  Add('衬里', 90, 80, 3);
  Add('内袋', 80, 50, 5);
  Add('腰带', 70, 100, 4);
  Add('口袋', 60, 40, 6);
  Add('领片', 50, 30, 8);
  Add('袖口', 45, 90, 3);
  Add('包边', 35, 60, 6);
  Add('样板', 30, 25, 10);
  FRoll := 150;
end;

destructor TCutNestScene.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

procedure TCutNestScene.Add(const AName: string; const AW, AL: Double;
  const AQty: Integer);
var
  N: Integer;
begin
  N := Length(FNames) + 1;
  SetLength(FNames, N);
  SetLength(FWid, N);
  SetLength(FLen, N);
  SetLength(FQty, N);
  FNames[N - 1] := AName;
  FWid[N - 1] := AW;
  FLen[N - 1] := AL;
  FQty[N - 1] := AQty;
  Inc(FTotalPieces, AQty);
  FAreaCm2 := FAreaCm2 + AW * AL * AQty;
end;

function TCutNestScene.Pack(const ARoll: Double; const AByLength: Boolean): TCutPlan;
var
  P: TCutPieceArray;
  I, J, K, Rows: Integer;
  Tmp: TCutPiece;
  Cur: TCutRow;
  Sum: Double;

  function KeyOf(const AP: TCutPiece): Double;
  begin
    if AByLength then Result := AP.L else Result := AP.W;
  end;

  function SecondOf(const AP: TCutPiece): Double;
  begin
    if AByLength then Result := AP.W else Result := AP.L;
  end;

begin
  Result.Rows := nil;
  Result.LengthCm := 0;
  Result.UtilPct := 0;
  Result.WasteCm2 := 0;
  Result.WasteYuan := 0;

  SetLength(P, FTotalPieces);
  K := 0;
  for I := 0 to High(FNames) do
    for J := 1 to FQty[I] do
      begin
        P[K].Item := I;
        P[K].W := FWid[I];
        P[K].L := FLen[I];
        Inc(K);
      end;

  { stable insertion sort, primary key descending, secondary descending, and
    the original order last so two runs agree to the piece - a shell sort with
    the wrong stability would still fit, but the row edges would move }
  for I := 1 to High(P) do
    begin
      Tmp := P[I];
      J := I;
      while J > 0 do
        begin
          if (KeyOf(P[J - 1]) < KeyOf(Tmp) - 1e-9)
            or ((Abs(KeyOf(P[J - 1]) - KeyOf(Tmp)) <= 1e-9)
              and (SecondOf(P[J - 1]) < SecondOf(Tmp) - 1e-9)) then
            begin
              P[J] := P[J - 1];
              Dec(J);
            end
          else
            Break;
        end;
      P[J] := Tmp;
    end;

  Rows := 0;
  SetLength(Result.Rows, 8);
  Cur.Height := 0;
  Cur.Used := 0;
  Cur.Pieces := nil;
  Sum := 0;

  for I := 0 to High(P) do
    begin
      { a piece joins the open row only if it still fits across the roll }
      if (Rows > 0) and (Cur.Used + P[I].W <= ARoll + 1e-9) then
        begin
          K := Length(Cur.Pieces);
          SetLength(Cur.Pieces, K + 1);
          Cur.Pieces[K] := P[I];
          Cur.Used := Cur.Used + P[I].W;
          if P[I].L > Cur.Height then Cur.Height := P[I].L;
        end
      else
        begin
          if Rows > 0 then
            begin
              Result.Rows[Rows - 1] := Cur;
              Sum := Sum + Cur.Height;
              { drop our handle before the next row reuses `Cur`: the stored
                row keeps the array, and SetLength then works on a fresh one
                instead of relying on copy-on-write }
              Cur.Pieces := nil;
            end;
          if Rows >= Length(Result.Rows) then
            SetLength(Result.Rows, Rows + 8);
          Cur.Height := P[I].L;
          Cur.Used := P[I].W;
          SetLength(Cur.Pieces, 1);
          Cur.Pieces[0] := P[I];
          Inc(Rows);
        end;
    end;
  if Rows > 0 then
    begin
      Result.Rows[Rows - 1] := Cur;
      Sum := Sum + Cur.Height;
    end;
  SetLength(Result.Rows, Rows);

  Result.LengthCm := Sum;
  Result.WasteCm2 := ARoll * Sum - FAreaCm2;
  Result.WasteYuan := Result.WasteCm2 / 10000 * ClothPriceM2;
  if (ARoll > 0) and (Sum > 0) then
    Result.UtilPct := FAreaCm2 / (ARoll * Sum) * 100
  else
    Result.UtilPct := 0;
end;

procedure TCutNestScene.Prepare;
begin
  FIdealCm := FAreaCm2 / FRoll;
  FPlanW := Pack(FRoll, False);
  FPlanL := Pack(FRoll, True);
  RunChecks;
end;

procedure TCutNestScene.Repack(const ARoll: Double);
begin
  FRoll := ARoll;
  FIdealCm := FAreaCm2 / FRoll;
  FPlanW := Pack(FRoll, False);
  FPlanL := Pack(FRoll, True);
end;

procedure TCutNestScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  Inc(FChecks);
  if AOk then
    FTrace.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FTrace.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure TCutNestScene.RunChecks;
var
  I, J, K, MaxInRow, FiveRows: Integer;
  Ok: Boolean;
  Wide: TCutPlan;
  Wide150: Double;
  Body: Double;
begin
  Check('pieces', FTotalPieces = 61, Format('%d 片', [FTotalPieces]));
  Check('area', Abs(FAreaCm2 - 232800) < 0.5, FormatFloat('0', FAreaCm2) + ' cm2');
  Check('ideal-length', Abs(FIdealCm - 1552) < 0.5, FormatFloat('0.0', FIdealCm));

  Check('width-rows', Length(FPlanW.Rows) = 36, IntToStr(Length(FPlanW.Rows)) + ' 行');
  Check('width-len', Abs(FPlanW.LengthCm - 2105) < 0.5, FormatFloat('0.0', FPlanW.LengthCm));
  Check('len-rows', Length(FPlanL.Rows) = 37, IntToStr(Length(FPlanL.Rows)) + ' 行');
  Check('len-len', Abs(FPlanL.LengthCm - 2055) < 0.5, FormatFloat('0.0', FPlanL.LengthCm));

  Check('rows-lie', (Length(FPlanL.Rows) > Length(FPlanW.Rows))
    and (FPlanL.LengthCm < FPlanW.LengthCm - 1e-6),
    Format('多 %d 行，少 %.0f cm', [Length(FPlanL.Rows) - Length(FPlanW.Rows),
      FPlanW.LengthCm - FPlanL.LengthCm]));
  Check('len-util', Abs(FPlanL.UtilPct - 75.523) < 0.01, FormatFloat('0.00', FPlanL.UtilPct) + '%');
  Check('width-util', Abs(FPlanW.UtilPct - 73.729) < 0.01, FormatFloat('0.00', FPlanW.UtilPct) + '%');
  Check('waste-yuan', Abs(FPlanL.WasteYuan - 211.26) < 0.02, FormatFloat('0.00', FPlanL.WasteYuan));

  Ok := True;
  for I := 0 to High(FPlanL.Rows) do
    if FPlanL.Rows[I].Used > FRoll + 1e-9 then Ok := False;
  for I := 0 to High(FPlanW.Rows) do
    if FPlanW.Rows[I].Used > FRoll + 1e-9 then Ok := False;
  Check('fits-roll', Ok, FormatFloat('0', FRoll) + ' cm');

  K := 0;
  for I := 0 to High(FPlanL.Rows) do
    Inc(K, Length(FPlanL.Rows[I].Pieces));
  Check('all-placed', K = 61, IntToStr(K) + ' 片');

  Ok := True;
  for I := 0 to High(FPlanL.Rows) do
    begin
      MaxInRow := 0;
      for J := 0 to High(FPlanL.Rows[I].Pieces) do
        if FPlanL.Rows[I].Pieces[J].L > MaxInRow then
          MaxInRow := Trunc(FPlanL.Rows[I].Pieces[J].L + 0.5);
      if MaxInRow <> Trunc(FPlanL.Rows[I].Height + 0.5) then Ok := False;
    end;
  Check('row-height', Ok, '行高＝该行最长片');

  { the body panel owns a whole row at 150 }
  Body := 0;
  for I := 0 to High(FNames) do
    if FNames[I] = '大身' then Body := FWid[I];
  Check('body-alone', Body + 30 > FRoll, FormatFloat('0', Body) + ' + 30 > 150');

  FiveRows := 0;
  for I := 0 to High(FPlanL.Rows) do
    if Length(FPlanL.Rows[I].Pieces) = 5 then Inc(FiveRows);
  Check('sample-five', FiveRows >= 1, IntToStr(FiveRows) + ' 行装 5 片样板');

  Wide := Pack(170, True);
  Check('wide-rows', Length(Wide.Rows) = 33, IntToStr(Length(Wide.Rows)) + ' 行 @170');
  Check('wide-len', Abs(Wide.LengthCm - 1865) < 0.5, FormatFloat('0', Wide.LengthCm));
  Wide150 := FPlanL.WasteYuan;
  Check('wide-worse', Wide.WasteYuan > Wide150,
    FormatFloat('0.00', Wide.WasteYuan) + ' > ' + FormatFloat('0.00', Wide150));

  Check('same-again', Abs(Pack(150, True).LengthCm - FPlanL.LengthCm) < 1e-9, '两次同长');
end;

function TCutNestScene.ItemCount: Integer;
begin
  Result := Length(FNames);
end;

function TCutNestScene.ItemName(const I: Integer): string;
begin
  if (I >= 0) and (I < Length(FNames)) then Result := FNames[I] else Result := '';
end;

function TCutNestScene.ItemWidth(const I: Integer): Double;
begin
  if (I >= 0) and (I < Length(FWid)) then Result := FWid[I] else Result := 0;
end;

function TCutNestScene.ItemLength(const I: Integer): Double;
begin
  if (I >= 0) and (I < Length(FLen)) then Result := FLen[I] else Result := 0;
end;

function TCutNestScene.ItemQty(const I: Integer): Integer;
begin
  if (I >= 0) and (I < Length(FQty)) then Result := FQty[I] else Result := 0;
end;

function TCutNestScene.PlanWidth: TCutPlan;
begin
  Result := FPlanW;
end;

function TCutNestScene.PlanLength: TCutPlan;
begin
  Result := FPlanL;
end;

function TCutNestScene.Roll: Double;
begin
  Result := FRoll;
end;

function TCutNestScene.TotalPieces: Integer;
begin
  Result := FTotalPieces;
end;

function TCutNestScene.AreaCm2: Double;
begin
  Result := FAreaCm2;
end;

function TCutNestScene.IdealCm: Double;
begin
  Result := FIdealCm;
end;

function TCutNestScene.IdealMeters: Double;
begin
  Result := FIdealCm / 100;
end;

function TCutNestScene.PlanFor(const AByLength: Boolean): TCutPlan;
begin
  if AByLength then Result := FPlanL else Result := FPlanW;
end;

function TCutNestScene.MaxItemWidth: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FWid) do
    if FWid[I] > Result then Result := FWid[I];
end;

function TCutNestScene.DeadMargin: Double;
begin
  Result := FRoll - MaxItemWidth;
end;

function TCutNestScene.RollRows(const ARoll: Double): Integer;
begin
  Result := Length(Pack(ARoll, True).Rows);
end;

function TCutNestScene.RollMeters(const ARoll: Double): Double;
begin
  Result := Pack(ARoll, True).LengthCm / 100;
end;

function TCutNestScene.RollUtil(const ARoll: Double): Double;
begin
  Result := Pack(ARoll, True).UtilPct;
end;

function TCutNestScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TCutNestScene.Summary: string;
begin
  Result := Format('%.2f m2 / %d 片 / 理论 %.2f m / 宽排 %.2f m %.1f%% / 长排 %.2f m %.1f%%',
    [FAreaCm2 / 10000, FTotalPieces, FIdealCm / 100, FPlanW.LengthCm / 100,
     FPlanW.UtilPct, FPlanL.LengthCm / 100, FPlanL.UtilPct]);
end;

function TCutNestScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
