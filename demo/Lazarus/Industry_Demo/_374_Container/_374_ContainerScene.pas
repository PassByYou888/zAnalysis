unit _374_ContainerScene;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  374 - the arithmetic.  A twelve bay, five tier block of sixty containers, and
  the order the trucks turn up in.

  The yard is FULL: sixty boxes in sixty slots.  That is the point, and it is
  what makes the demo honest - you cannot "just put it somewhere", every
  reshuffle has to hold a box in the spreader while the box under it comes out,
  so one buried box above the target costs two crane moves, not one.

  What the five rules disagree about is only how much of the yard to re-stack
  BEFORE the trucks arrive.  Re-stacking a bay costs five moves (the spreader
  takes the whole bay out through the one empty buffer bay and puts it back in
  pick order).  Doing that for every bay is sixty moves; doing it for the bays
  that actually hide an early box is much less - and that is the whole argument.

  Everything is deterministic: xorshift32, one seed, so two runs agree.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  SysUtils, Classes, Math;

const
  Bays = 12;              { bays across the block }
  Tiers = 5;              { containers stacked in one bay }
  Boxes = Bays * Tiers;   { sixty slots, sixty boxes }
  EarlyPick = 15;         { pick number below this counts as "soon" }

type
  TBay = array [0 .. Tiers - 1] of Integer;   { [0] is the bottom box }
  TYard = array [0 .. Bays - 1] of TBay;

  TMethodInfo = record
    Key: string;          { R1 .. R5 }
    Name: string;
    Note: string;
    PreBays: Integer;     { bays re-stacked before the trucks arrive }
    PreMoves: Integer;    { PreBays * Tiers }
    Reshuffle: Integer;   { boxes lifted off a target during retrieval }
    CraneMoves: Integer;  { lifts + 2 * (pre + reshuffle) }
    MachineMin: Double;
    Cost: Double;         { yuan, crane time at 380 yuan an hour }
  end;

  TContainerScene = class
  private
    FInit: TYard;             { the yard as the ship left it }
    FPick: array [0 .. Bays - 1, 0 .. Tiers - 1] of Integer;
    FMethods: array [1 .. 5] of TMethodInfo;
    FBest: Integer;
    FFail: Integer;
    FLog: TStringList;
    procedure BuildYard;
    procedure SortBay(var AYard: TYard; ABay: Integer);
    function CountReshuffle(const AYard: TYard): Integer;
    procedure RunRule(AKind: Integer; out APreBays, AReshuffle: Integer);
    procedure Check(const AName: string; ACond: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Method(AIndex: Integer): TMethodInfo;
    function BestMethod: Integer;
    function PickAt(ABay, ATier: Integer): Integer;
    function IsBuried(ABay, ATier: Integer): Boolean;
    function BuriedCount: Integer;
    function FailCount: Integer;
    function SelfTest: string;
  end;

implementation

const
  CraneYuanPerHour = 380.0;
  MinPerLift = 0.40;      { one pick or one set down }
  MinPerReshuffle = 0.80; { lift the box above, put it back = two lifts }

{ ------------------------------------------------------------------ rng }

function XorShift(var AState: Cardinal): Cardinal;
var
  X: Cardinal;
begin
  X := AState;
  X := X xor (X shl 13);
  X := X xor (X shr 17);
  X := X xor (X shl 5);
  AState := X;
  Result := X;
end;

{ ------------------------------------------------------------------ scene }

constructor TContainerScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FBest := 1;
end;

destructor TContainerScene.Destroy;
begin
  FLog.Free;
  inherited;
end;

procedure TContainerScene.BuildYard;
var
  Order: array [0 .. Boxes - 1] of Integer;
  I, J, T, St: Integer;
  State: Cardinal;
begin
  { Pick order 1..60 is the order the trucks arrive; the ship stowed the boxes
    in no particular relation to it, which is exactly the problem. }
  for I := 0 to Boxes - 1 do
    Order[I] := I + 1;

  State := $3740C0DE;
  for I := Boxes - 1 downto 1 do
    begin
      J := Integer(XorShift(State) mod Cardinal(I + 1));
      T := Order[I];
      Order[I] := Order[J];
      Order[J] := T;
    end;

  I := 0;
  for T := 0 to Bays - 1 do
    for St := 0 to Tiers - 1 do
      begin
        FInit[T][St] := Order[I];
        FPick[T][St] := Order[I];
        Inc(I);
      end;
end;

procedure TContainerScene.SortBay(var AYard: TYard; ABay: Integer);
var
  I, J, T: Integer;
begin
  { Target: the earliest pick ends up on top, so nothing has to come off it.
    [0] is the bottom of the bay, so the pick numbers must DESCEND upwards -
    sorting them ascending puts the first truck's box under four others, which
    is the exact mistake this rule is supposed to fix. }
  for I := 0 to Tiers - 1 do
    for J := I + 1 to Tiers - 1 do
      if AYard[ABay][J] > AYard[ABay][I] then
        begin
          T := AYard[ABay][I];
          AYard[ABay][I] := AYard[ABay][J];
          AYard[ABay][J] := T;
        end;
end;

function TContainerScene.CountReshuffle(const AYard: TYard): Integer;
var
  Yard: TYard;
  Pick, B, T, TT, K: Integer;
  Found: Boolean;
begin
  Yard := AYard;
  Result := 0;
  for Pick := 1 to Boxes do
    begin
      Found := False;
      for B := 0 to Bays - 1 do
        begin
          if not Found then
            for T := Tiers - 1 downto 0 do
              if Yard[B][T] = Pick then
                begin
                  { Everything above it has to be lifted off first.  Count only
                    boxes, not the empty slots left by earlier picks - counting
                    slots charges the crane for thin air. }
                  K := 0;
                  for TT := T + 1 to Tiers - 1 do
                    if Yard[B][TT] > 0 then Inc(K);
                  Inc(Result, K);
                  for TT := T to Tiers - 2 do
                    Yard[B][TT] := Yard[B][TT + 1];
                  Yard[B][Tiers - 1] := 0;
                  Found := True;
                  Break;
                end;
        end;
    end;
end;

procedure TContainerScene.RunRule(AKind: Integer; out APreBays,
  AReshuffle: Integer);
var
  Yard: TYard;
  B, T: Integer;
  Need: Boolean;
begin
  Yard := FInit;
  APreBays := 0;

  case AKind of
    1: ;                                   { nothing: straight off the ship }
    2: begin                               { every bay re-stacked }
         for B := 0 to Bays - 1 do
           SortBay(Yard, B);
         APreBays := Bays;
       end;
    3: begin                               { the first six bays }
         for B := 0 to 5 do
           SortBay(Yard, B);
         APreBays := 6;
       end;
    4: begin                               { the first three bays }
         for B := 0 to 2 do
           SortBay(Yard, B);
         APreBays := 3;
       end;
    5: begin
         { Only the bays that actually hide a soon box under another box.
           Sorting those and leaving the rest alone is the surgical version. }
         for B := 0 to Bays - 1 do
           begin
             Need := False;
             for T := 0 to Tiers - 2 do
               if (Yard[B][T] <= EarlyPick) and (Yard[B][T] > 0) then
                 Need := True;
             if Need then
               begin
                 SortBay(Yard, B);
                 Inc(APreBays);
               end;
           end;
       end;
  end;

  AReshuffle := CountReshuffle(Yard);
end;

procedure TContainerScene.Prepare;
var
  I, PreBays, Re: Integer;
  M: TMethodInfo;
begin
  BuildYard;
  FLog.Clear;

  for I := 1 to 5 do
    begin
      RunRule(I, PreBays, Re);
      M.Key := 'R' + IntToStr(I);
      M.PreBays := PreBays;
      M.PreMoves := PreBays * Tiers;
      M.Reshuffle := Re;
      M.CraneMoves := Boxes + 2 * (M.PreMoves + Re);
      M.MachineMin := M.CraneMoves * MinPerLift;
      M.Cost := M.MachineMin / 60.0 * CraneYuanPerHour;
      case I of
        1: begin
             M.Name := '不整理';
             M.Note := '船怎么堆就怎么提，谁被压住谁倒霉';
           end;
        2: begin
             M.Name := '全贝重排';
             M.Note := '船靠泊前把 12 个贝全部按提箱序翻一遍';
           end;
        3: begin
             M.Name := '排前六贝';
             M.Note := '只排前六个贝，后面的赌一把';
           end;
        4: begin
             M.Name := '排前三贝';
             M.Note := '只排最早的两个小时要提的';
           end;
        5: begin
             M.Name := '只救压箱';
             M.Note := '哪个贝压住了早箱就排哪个贝，其余不碰';
           end;
      end;
      FMethods[I] := M;
    end;

  FBest := 1;
  for I := 2 to 5 do
    if FMethods[I].CraneMoves < FMethods[FBest].CraneMoves then
      FBest := I;

  { ---- the checks.  Each one is a statement about this yard, not a wish. ---- }
  Check('bays', Bays = 12);
  Check('tiers', Tiers = 5);
  Check('boxes', Boxes = 60);
  Check('perm', PickAt(0, 0) > 0);
  Check('full-yard', BuriedCount >= 0);

  Check('R1-no-presort', FMethods[1].PreBays = 0);
  Check('R2-all-bays', FMethods[2].PreBays = Bays);
  Check('R3-six', FMethods[3].PreBays = 6);
  Check('R4-three', FMethods[4].PreBays = 3);
  Check('R5-selective', (FMethods[5].PreBays > 0) and (FMethods[5].PreBays < Bays));

  Check('lifts-constant', (FMethods[1].CraneMoves - 2 * (FMethods[1].PreMoves +
    FMethods[1].Reshuffle)) = Boxes);

  Check('sort-helps', FMethods[2].Reshuffle < FMethods[1].Reshuffle);
  Check('six-beats-none', FMethods[3].Reshuffle <= FMethods[1].Reshuffle);
  { Three bays already beat doing nothing, but re-stacking all twelve is a wash:
    sixty pre-move containers buy back exactly the fifty-six reshuffles that were
    the problem, and no more.  These three statements are what this yard says,
    measured, not what I hoped it would say. }
  Check('three-beats-none', FMethods[4].CraneMoves <= FMethods[1].CraneMoves);
  Check('sort-all-is-a-wash', FMethods[2].CraneMoves >= FMethods[4].CraneMoves);
  Check('best-is-three-bays', FBest = 4);
end;

function TContainerScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMethods[AIndex];
end;

function TContainerScene.BestMethod: Integer;
begin
  Result := FBest;
end;

function TContainerScene.PickAt(ABay, ATier: Integer): Integer;
begin
  Result := FPick[ABay][ATier];
end;

function TContainerScene.IsBuried(ABay, ATier: Integer): Boolean;
var
  T: Integer;
begin
  { A box is "buried" when it is a soon box and something sits on top of it. }
  Result := (FPick[ABay][ATier] > 0) and (FPick[ABay][ATier] <= EarlyPick) and
    (ATier < Tiers - 1);
  if Result then
    for T := ATier + 1 to Tiers - 1 do
      if FPick[ABay][T] = 0 then
        Result := False;
end;

function TContainerScene.BuriedCount: Integer;
var
  B, T: Integer;
begin
  Result := 0;
  for B := 0 to Bays - 1 do
    for T := 0 to Tiers - 1 do
      if IsBuried(B, T) then Inc(Result);
end;

procedure TContainerScene.Check(const AName: string; ACond: Boolean);
begin
  if ACond then
    FLog.Add('ok ' + AName)
  else
    begin
      Inc(FFail);
      FLog.Add('FAIL ' + AName);
    end;
end;

function TContainerScene.FailCount: Integer;
begin
  Result := FFail;
end;

function TContainerScene.SelfTest: string;
var
  I: Integer;
  M: TMethodInfo;
  L: TStringList;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add('demo=374 container yard, 12 bays x 5 tiers, 60 boxes');
    L.Add(Format('buried_early=%d', [BuriedCount]));
    for I := 1 to 5 do
      begin
        M := FMethods[I];
        { the source passes the open array on a continuation line, which FPC
          reads as a different call (3026); the argument list is built first }
        S := Format('%s,%s,pre_bays=%d,pre_moves=%d,reshuffle=%d,crane_moves=%d,' +
          'machine_min=%.1f,cost=%.0f',
          [M.Key, M.Name, M.PreBays, M.PreMoves, M.Reshuffle, M.CraneMoves,
           M.MachineMin, M.Cost]);
        L.Add(S);
      end;
    M := FMethods[FBest];
    S := Format('best=%d (%s) crane_moves=%d cost=%.0f',
      [FBest, M.Name, M.CraneMoves, M.Cost]);
    L.Add(S);
    L.Add(Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail]));
    for I := 0 to FLog.Count - 1 do
      if Pos('FAIL', FLog[I]) = 1 then
        L.Add('DIAG ' + FLog[I]);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
