unit RenderDemo.Motion;

{
  Shared motion scaffolding for the Render_Demo ports that drive actors with
  Z.MovementEngine.TMovementEngine (_250, _251, _253, _254, _255 ...).

  The source duplicated this block in every demo file.  It is one unit here for
  the same reason the rest of Common exists: a defect fixed in one place is
  fixed in all of them.

  Three things are worth knowing before using it:

  1. The proxy is a plain TObject, NOT TInterfacedObject.  TMovementEngine holds
     IMovementEngineInterface for the actor's whole life, so a refcounted proxy
     is released to zero when the engine drops its reference and then freed a
     second time by the actor.  Measured as an access violation inside the proxy
     destructor (Q:\Render_Demo\Temp\probe250).  _AddRef/_Release are no-ops by
     design, exactly as in the source's TMotionProxy.

  2. StartPath places the actor on the first waypoint before starting the engine.
     The engine moves from wherever the object currently is, so without this the
     first seconds of every trail run from the page origin to the path.

  3. TMovementEngine.Start(Paths_) calls Paths_.RemoveSame, i.e. it MUTATES the
     path it is given (it drops the duplicated closing point).  Each actor must
     own its own TV2L; sharing one path between actors silently shortens it.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.DrawEngine, Z.MovementEngine,
  RenderDemo.Scene;

type
  PMotionState = ^TMotionState;
  TMotionState = record
    Position: TVec2;
    RollAngle: TGeoFloat;
    StartCount: Integer;
    DoneCount: Integer;
    RollCount: Integer;
    LoopCount: Integer;
    StepCount: Integer;
  end;

  { The engine's callback: thin pointer holder, no reference counting. }
  TMotionProxy = class(TObject, IMovementEngineInterface)
  private
    FState: PMotionState;
  public
    constructor Create(AState: PMotionState);
    function QueryInterface(constref IID: TGuid; out Obj): HResult; stdcall;
    function _AddRef: Integer; stdcall;
    function _Release: Integer; stdcall;
    function GetPosition: TVec2;
    procedure SetPosition(const Value: TVec2);
    function GetRollAngle: TGeoFloat;
    procedure SetRollAngle(const Value: TGeoFloat);
    procedure DoStartMovement;
    procedure DoMovementDone;
    procedure DoRollMovementStart;
    procedure DoRollMovementOver;
    procedure DoLoop;
    procedure DoStop;
    procedure DoPause;
    procedure DoResume;
    procedure DoMovementStepChange(OldStep, NewStep: TMovementStepData);
  end;

  TMotionActor = class
  private
    FName: string;
    FColor: TDEColor;
    FState: TMotionState;
    FProxy: TMotionProxy;
    FEngine: TMovementEngine;
  public
    constructor Create(const AName: string; const AColor: TDEColor);
    destructor Destroy; override;
    procedure StartPath(APath: TV2L; MoveSpeed, RollSpeed, RollThreshold: TGeoFloat);
    procedure Step(const DeltaTime: Double);
    function Position: TVec2;
    function RollAngle: TGeoFloat;
    function LoopCount: Integer;
    function StepCount: Integer;
    property Name: string read FName;
    property Color: TDEColor read FColor;
    { Exposed for demos that tune engine properties after StartPath. }
    property Engine: TMovementEngine read FEngine;
  end;

{ Rose: a ring pinched by |sin(petals * angle)|, closed by repeating point 0. }
function MakeRosePath(CX, CY, RX, RY: Single; Petals, Samples: Integer;
  Phase: Single): TV2L;

{ Elliptical arc from StartAngle to EndAngle, Samples points, open. }
function MakeArcPath(CX, CY, RX, RY, StartAngle, EndAngle: Single;
  Samples: Integer): TV2L;

{ Spiral from R0 to R1 over Sweep radians, Y squashed by YSquash. }
function MakeSpiralPath(CX, CY: Single; R0, R1, StartAngle, Sweep: Single;
  Samples: Integer; YSquash: Single): TV2L;

{ Trail with alpha and width ramping from tail to head. }
procedure DrawMotionTrail(D: TDrawEngine; const Points: TArray<TVec2>;
  Count: Integer; const Color: TDEColor; BaseWidth: Single);

implementation

constructor TMotionProxy.Create(AState: PMotionState);
begin
  inherited Create;
  FState := AState;
end;

function TMotionProxy.QueryInterface(constref IID: TGuid; out Obj): HResult; stdcall;
begin
  if GetInterface(IID, Obj) then
      Result := 0
  else
      Result := E_NOINTERFACE;
end;

function TMotionProxy._AddRef: Integer; stdcall;
begin
  Result := -1;
end;

function TMotionProxy._Release: Integer; stdcall;
begin
  Result := -1;
end;

function TMotionProxy.GetPosition: TVec2;
begin
  Result := FState^.Position;
end;

procedure TMotionProxy.SetPosition(const Value: TVec2);
begin
  FState^.Position := Value;
end;

function TMotionProxy.GetRollAngle: TGeoFloat;
begin
  Result := FState^.RollAngle;
end;

procedure TMotionProxy.SetRollAngle(const Value: TGeoFloat);
begin
  FState^.RollAngle := Value;
end;

procedure TMotionProxy.DoStartMovement;
begin
  Inc(FState^.StartCount);
end;

procedure TMotionProxy.DoMovementDone;
begin
  Inc(FState^.DoneCount);
end;

procedure TMotionProxy.DoRollMovementStart;
begin
  Inc(FState^.RollCount);
end;

procedure TMotionProxy.DoRollMovementOver;
begin
  Inc(FState^.RollCount);
end;

procedure TMotionProxy.DoLoop;
begin
  Inc(FState^.LoopCount);
end;

procedure TMotionProxy.DoStop;
begin
end;

procedure TMotionProxy.DoPause;
begin
end;

procedure TMotionProxy.DoResume;
begin
end;

procedure TMotionProxy.DoMovementStepChange(OldStep, NewStep: TMovementStepData);
begin
  Inc(FState^.StepCount);
end;

constructor TMotionActor.Create(const AName: string; const AColor: TDEColor);
begin
  inherited Create;
  FName := AName;
  FColor := AColor;
  FillChar(FState, SizeOf(FState), 0);
  FState.Position := NULLPoint;
  FState.RollAngle := 0;
  FProxy := TMotionProxy.Create(@FState);
  FEngine := TMovementEngine.Create;
  FEngine.OnInterface := FProxy;
end;

destructor TMotionActor.Destroy;
begin
  if FEngine <> nil then
    begin
      FEngine.OnInterface := nil;
      FEngine.Free;
      FEngine := nil;
    end;
  FProxy.Free;
  inherited Destroy;
end;

procedure TMotionActor.StartPath(APath: TV2L; MoveSpeed, RollSpeed,
  RollThreshold: TGeoFloat);
begin
  if (APath = nil) or (APath.Count = 0) then
      Exit;
  { See note 2 in the unit header. }
  FState.Position := APath[0]^;
  FState.RollAngle := 0;
  FEngine.Looped := True;
  FEngine.MoveSpeed := MoveSpeed;
  FEngine.RollSpeed := RollSpeed;
  FEngine.RollMoveThreshold := RollThreshold;
  FEngine.Start(APath);
end;

procedure TMotionActor.Step(const DeltaTime: Double);
begin
  FEngine.Progress(DeltaTime);
end;

function TMotionActor.Position: TVec2;
begin
  Result := FState.Position;
end;

function TMotionActor.RollAngle: TGeoFloat;
begin
  Result := FState.RollAngle;
end;

function TMotionActor.LoopCount: Integer;
begin
  Result := FState.LoopCount;
end;

function TMotionActor.StepCount: Integer;
begin
  Result := FState.StepCount;
end;

function MakeRosePath(CX, CY, RX, RY: Single; Petals, Samples: Integer;
  Phase: Single): TV2L;
var
  I: Integer;
  A, RR: Single;
begin
  Result := TV2L.Create;
  for I := 0 to Samples - 1 do
    begin
      A := Phase + 2 * Pi * I / Samples;
      RR := 0.56 + 0.44 * Abs(Sin(Petals * A));
      Result.Add(CX + Cos(A) * RX * RR, CY + Sin(A) * RY * RR);
    end;
  if Samples > 0 then
      Result.Add(Result[0]^);
end;

function MakeArcPath(CX, CY, RX, RY, StartAngle, EndAngle: Single;
  Samples: Integer): TV2L;
var
  I: Integer;
  A: Single;
begin
  Result := TV2L.Create;
  if Samples < 2 then
      Exit;
  for I := 0 to Samples - 1 do
    begin
      A := StartAngle + (EndAngle - StartAngle) * I / (Samples - 1);
      Result.Add(CX + Cos(A) * RX, CY + Sin(A) * RY);
    end;
end;

function MakeSpiralPath(CX, CY: Single; R0, R1, StartAngle, Sweep: Single;
  Samples: Integer; YSquash: Single): TV2L;
var
  I: Integer;
  T, A, R: Single;
begin
  Result := TV2L.Create;
  if Samples < 2 then
      Exit;
  for I := 0 to Samples - 1 do
    begin
      T := I / (Samples - 1);
      A := StartAngle + Sweep * T;
      R := R0 + (R1 - R0) * T;
      Result.Add(CX + Cos(A) * R, CY + Sin(A) * R * YSquash);
    end;
end;

procedure DrawMotionTrail(D: TDrawEngine; const Points: TArray<TVec2>;
  Count: Integer; const Color: TDEColor; BaseWidth: Single);
var
  I: Integer;
  Col: TDEColor;
  T: Single;
begin
  if Count < 2 then
      Exit;
  for I := 1 to Count - 1 do
    begin
      T := I / (Count - 1);
      Col := Color;
      Col[3] := Color[3] * (0.05 + 0.95 * T * T);
      D.DrawLine(Points[I - 1], Points[I], Col, BaseWidth * (0.35 + 0.65 * T));
    end;
end;

end.
