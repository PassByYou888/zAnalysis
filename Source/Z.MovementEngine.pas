{
  * Z.MovementEngine – 2D Path Following and Smooth Rotation Engine.
  *
  * This unit provides a movement engine that drives an object along a
  * predefined path (a sequence of waypoints) while smoothly rotating its
  * orientation toward the next waypoint. It supports two modes:
  * path‑following and simple angle‑stopping (rotate in place without moving).
  *
  * The engine communicates with the controlled object via the
  * IMovementEngineInterface callback interface. This design decouples the
  * movement logic from the specific object type (sprite, vehicle, camera,
  * etc.). The host object implements the interface to provide position/angle
  * access and to receive event notifications.
  *
  * ===========================================================================
  * Core features
  * ===========================================================================
  *   – Path following – moves through a list of 2D waypoints in order.
  *   – Smooth rotation – gradually turns toward the heading of the next segment.
  *   – Configurable speeds – separate movement speed and rotation speed.
  *   – Roll‑while‑moving – can begin rotating before reaching a waypoint,
  *     controlled by the RollMoveThreshold property for smoother turns.
  *   – Loop mode – automatically restarts the path when the end is reached.
  *   – Pause/Resume – pause and resume movement at any time.
  *   – Two operation modes:
  *       * momMovementPath – follow a sequence of waypoints.
  *       * momStopRollAngle – rotate to a target angle without moving.
  *
  * ===========================================================================
  * Typical usage
  * ===========================================================================
  *   // 1. Define a class that implements IMovementEngineInterface.
  *   // 2. Create a TMovementEngine instance and assign the interface.
  *   // 3. Call Start(Paths_) to begin following a path.
  *   // 4. In the main loop, call Progress(deltaTime) each frame.
  *
  *   @Example:
  *     var
  *       Engine: TMovementEngine;
  *       Path: TV2L;
  *     begin
  *       Engine := TMovementEngine.Create;
  *       Engine.OnInterface := MySprite;   // MySprite implements the interface
  *       Engine.MoveSpeed := 150;          // 150 units per second
  *       Engine.RollSpeed := 90;           // 90 degrees per second
  *       Engine.RollMoveThreshold := 0.3;  // Move at 30% speed while turning
  *       Engine.Looped := True;            // Loop the path indefinitely
  *
  *       Path := TV2L.Create;
  *       Path.Add(0, 0);    // Waypoint 1
  *       Path.Add(100, 0);  // Waypoint 2
  *       Path.Add(100, 100);// Waypoint 3
  *       Path.Add(0, 100);  // Waypoint 4
  *       Engine.Start(Path);
  *
  *       // In the main loop:
  *       while Running do
  *       begin
  *         Engine.Progress(DeltaTime);
  *         // The sprite's position and angle are updated automatically
  *         // via the interface callbacks.
  *       end;
  *     end;
  *
  * ===========================================================================
  * Event sequence during movement
  * ===========================================================================
  *   When Start() is called:
  *     1. DoStartMovement() is fired.
  *     2. The engine calculates the angle toward the first waypoint.
  *     3. Progress() updates position and rotation each frame.
  *     4. When a waypoint is reached, DoMovementStepChange() fires.
  *     5. If the engine finishes rotating toward the next step, DoRollMovementOver() fires.
  *     6. When the last waypoint is reached, DoMovementDone() fires.
  *     7. If Looped is True, DoLoop() fires and the path restarts.
  *
  * ===========================================================================
  * Dependencies
  * ===========================================================================
  *   – Z.Core            – for TCore_Object_Intermediate and base types.
  *   – Z.Geometry2D      – for TVec2, TGeoFloat, and geometric helpers.
  *   – Z.Geometry3D      – for SmoothAngle, AngleDistance, AngleEqual.
}
unit Z.MovementEngine;

{$DEFINE FPC_DELPHI_MODE}
{$I Z.Define.inc}

interface

uses Z.Core, Z.Geometry2D;

type
  { ----------------------------------------------------------------------------
    TMovementStepData – a single waypoint in a movement path.

    This record stores the target position, the desired heading angle when
    moving toward this step, and its sequential index in the path. The angle
    is typically computed as the direction from the previous step to this step,
    or from the current position to the first step.
  }
  TMovementStepData = record
    Position: TVec2; // Target 2D position of this waypoint.
    Angle: TGeoFloat; // Desired heading angle in degrees at this waypoint.
    Index: Integer; // Sequential index in the path (0‑based).
  end;

  { ----------------------------------------------------------------------------
    IMovementEngineInterface – callback interface for movement engine events.

    The host object (e.g., a sprite, vehicle, or character) must implement
    this interface to provide position/angle access and to receive event
    notifications. This design allows the engine to be reused with any
    object type without inheritance.

    All methods are called by the TMovementEngine during its Progress()
    update loop.
  }
  IMovementEngineInterface = interface
    { * Returns the current 2D position of the controlled object. }
    function GetPosition: TVec2;

    { * Sets the current 2D position of the controlled object. }
    procedure SetPosition(const Value: TVec2);

    { * Returns the current heading (roll) angle of the controlled object
      * in degrees. }
    function GetRollAngle: TGeoFloat;

    { * Sets the current heading (roll) angle in degrees. }
    procedure SetRollAngle(const Value: TGeoFloat);

    { * Called when the engine begins a new movement session. }
    procedure DoStartMovement;

    { * Called when the movement session completes (all steps reached). }
    procedure DoMovementDone;

    { * Called when the engine starts rotating toward the next step's angle. }
    procedure DoRollMovementStart;

    { * Called when the engine finishes rotating to the target angle. }
    procedure DoRollMovementOver;

    { * Called when the path loops back to the start (if Looped is True). }
    procedure DoLoop;

    { * Called when the engine is stopped via the Stop method. }
    procedure DoStop;

    { * Called when the engine is paused. }
    procedure DoPause;

    { * Called when the engine resumes from a paused state. }
    procedure DoResume;

    { * Called when the engine moves from one step to the next in the path.
      * @param OldStep the previous waypoint data.
      * @param NewStep the new waypoint data.
    }
    procedure DoMovementStepChange(OldStep, NewStep: TMovementStepData);
  end;

  { ----------------------------------------------------------------------------
    TMovementOperationMode – the engine's operating mode.

    - momMovementPath : follow a sequence of waypoints, moving and rotating.
    - momStopRollAngle : stay in place and rotate toward a target angle.
  }
  TMovementOperationMode = (momMovementPath, momStopRollAngle);

  { ----------------------------------------------------------------------------
    TMovementEngine – main movement engine class.

    Drives an object along a path defined by waypoints, or rotates it to a
    target angle. It uses the callback interface to read/write position and
    angle, and to notify the host of events. The engine is time‑driven via
    the Progress() method, which should be called each frame with the elapsed
    delta time.

    The engine handles the following logic per frame:
    – Moves the object along the current segment at MoveSpeed units/second.
    – Rotates the object toward the next waypoint's angle at RollSpeed degrees/second.
    – If the object is rotating, movement speed is attenuated by RollMoveThreshold.
    – Detects waypoint arrivals and fires step-change events.
    – Handles loop mode and completion detection.
  }
  TMovementEngine = class(TCore_Object_Intermediate)
  private
    FOnInterface: IMovementEngineInterface; // Callback interface to the host object.
    FSteps: array of TMovementStepData; // Array of waypoints defining the path.
    FActive: Boolean; // True if the engine is currently running.
    FPause: Boolean; // True if movement is paused.
    FMoveSpeed: TGeoFloat; // Movement speed (units per second).
    FRollSpeed: TGeoFloat; // Rotation speed (degrees per second).
    FRollMoveThreshold: TGeoFloat; // Fraction of speed used during rotation.
    { When set, the speed while rotating follows cos(crab) instead of a flat
      threshold: a body that has to turn 90 degrees nearly stops and turns on the
      spot, a body that is almost aligned keeps almost full speed.  Default off so
      every existing caller keeps the old constant attenuation. }
    FCrabSpeedFalloff: Boolean;
    FLookAhead: TGeoFloat; // Heading look ahead distance along the path, 0 = off.
    FOperationMode: TMovementOperationMode; // Current operating mode.
    FLooped: Boolean; // If True, restart path when complete.
    FStopRollAngle: TGeoFloat; // Target angle for stop‑and‑rotate mode.
    FLastProgressNewTime: Double; // Timestamp of last progress call (unused).
    FLastProgressDeltaTime: Double; // Last delta time passed to Progress.
    FCurrentPathStepTo: Integer; // Index of the next waypoint to reach.
    FFromPosition: TVec2; // Position at start of current segment.
    FToPosition: TVec2; // Destination of current segment.
    FMovementDone, FRollDone: Boolean; // Flags for segment completion.

  protected
    { * Returns the current position via the interface. }
    function GetPosition: TVec2;

    { * Sets the current position via the interface. }
    procedure SetPosition(const Value: TVec2);

    { * Returns the current roll angle via the interface. }
    function GetRollAngle: TGeoFloat;

    { * Sets the current roll angle via the interface. }
    procedure SetRollAngle(const Value: TGeoFloat);

    { * Returns the first waypoint in the path. Assumes FSteps is not empty. }
    function FirstStep: TMovementStepData;

    { * Returns the last waypoint in the path. Assumes FSteps is not empty. }
    function LastStep: TMovementStepData;

    { * Number of path steps currently loaded in the engine. }
    function GetStepCount: Integer;

    { * Angle from FromPos to the point that lies LookAhead units further along
      * the remaining path, starting at step StepIndex. Used by look ahead mode
      * to steer the nose along the path instead of at the next vertex. }
    function CarrotAngle(const FromPos: TVec2; StepIndex: Integer): TGeoFloat;

  public
    constructor Create;
    destructor Destroy; override;

    { * Starts movement toward a single target position.
      * The engine will rotate in place to face the target without moving
      * (momStopRollAngle mode). This is useful for orienting an object
      * toward a point.
      * @param To_ The target position to face.
      * @Example:
      *   Engine.Start(Vec2(100, 50)); // Rotate to face (100, 50)
    }
    procedure Start(To_: TVec2); overload;

    { * Starts movement along a path defined by a list of waypoints.
      * The engine moves through the points in order, rotating to face
      * each segment's direction. The path is copied internally; the caller
      * can free the TV2L after calling Start.
      * @param Paths_ A TV2L list of waypoints (must not be nil or empty).
      * @Example:
      *   var Path: TV2L;
      *   begin
      *     Path := TV2L.Create;
      *     Path.Add(0, 0);
      *     Path.Add(100, 0);
      *     Path.Add(100, 100);
      *     Engine.Start(Path);   // Moves through these three points
      *   end;
    }
    procedure Start(Paths_: TV2L); overload;

    { * Resumes a paused movement session.
      * If the engine is active and paused, it will resume. This has no
      * effect if the engine is not paused.
      * @Example:
      *   Engine.Pause;   // Pause movement
      *   // ... later ...
      *   Engine.Start;   // Resume from where it left off
    }
    procedure Start; overload;

    { * Stops the current movement session immediately.
      * The engine resets all internal state (active flag, step counter,
      * and completion flags) and fires DoStop. After stopping, the engine
      * must be restarted with a new Start() call.
      * @Example:
      *   Engine.Stop;   // Immediately stop all movement
    }
    procedure stop;

    { * Pauses the current movement session.
      * The engine retains its state (position, current step, etc.) but
      * stops updating. Use Start() without parameters to resume.
      * @Example:
      *   Engine.Pause;   // Freeze the object in place
    }
    procedure Pause;

    { * Advances the engine by the given delta time.
      * This method should be called every frame with the elapsed time since
      * the last call. It updates position and angle, and fires events as
      * waypoints are reached or when the session completes.
      * @param deltaTime Time elapsed since the last update (in seconds).
      * @Example:
      *   // In the game loop:
      *   Engine.Progress(DeltaTime);
    }
    procedure Progress(const deltaTime: Double);

    { * Rate limited pose turn: the one place that knows how fast a body may
      * swing its nose.  Rotates the heading toward TargetAngle by at most
      * RollSpeed * DeltaTime degrees, along the shortest direction, and stops
      * exactly on the target when the step is long enough, so it can never
      * overshoot and never takes the long way round 179 to -179.
      *
      * This exists for callers that own the translation themselves - a group
      * planner that computes its own legal step, a scripted camera, a timeline
      * animation.  Such a caller must call this instead of assigning RollAngle:
      * a direct assignment is a pose teleport and is what makes a corner look
      * like a flick of the head instead of a turn.  Writing RollAngle stays
      * legal for spawning a body in a known facing (RollSpeed = 0 documents
      * that intent), never for steering a moving one.
      *
      * DeltaTime <= 0 does nothing: a zero length frame cannot turn, and
      * guessing a frame length here would make the rate depend on the caller.
      * @param TargetAngle desired heading, in degrees, same convention as
      *        RollAngle (0 = up / -Y, +90 = left / -X, 180 = down / +Y).
      * @param DeltaTime seconds elapsed since the previous update.
    }
    procedure SteerTowards(TargetAngle: TGeoFloat; DeltaTime: Double);

    { * The callback interface used by the engine to communicate with the host.
      * This must be assigned before calling Start().
    }
    property OnInterface: IMovementEngineInterface read FOnInterface write FOnInterface;

    { * Current 2D position (read/write via the interface). }
    property Position: TVec2 read GetPosition write SetPosition;

    { * Current heading angle in degrees (read/write via the interface). }
    property RollAngle: TGeoFloat read GetRollAngle write SetRollAngle;

    { * True if the engine is paused. }
    property IsPause: Boolean read FPause;

    { * True if the engine is currently active (running). }
    property Active: Boolean read FActive;

    { * Number of waypoints loaded for the current movement. }
    property StepCount: Integer read GetStepCount;

    { * Zero-based index of the next waypoint the engine is moving toward. }
    property CurrentStepIndex: Integer read FCurrentPathStepTo;

    { * True once all path translation has been consumed. }
    property MovementDone: Boolean read FMovementDone;

    { * True once the final facing angle has been reached. }
    property RollDone: Boolean read FRollDone;

    { * Movement speed in units per second.
      * Default is 100 units/second.
    }
    property MoveSpeed: TGeoFloat read FMoveSpeed write FMoveSpeed;

    { * Rotation speed in degrees per second.
      * Default is 180 degrees/second.
    }
    property RollSpeed: TGeoFloat read FRollSpeed write FRollSpeed;

    { * Threshold multiplier for movement speed during rotation.
      * When the engine is rotating toward the next waypoint's angle, it
      * can still move forward at a reduced speed. This property controls
      * that reduction: actual speed = MoveSpeed * RollMoveThreshold.
      * A value of 0.5 means the object moves at half speed while turning.
      * Default is 0.5.
    }
    property RollMoveThreshold: TGeoFloat read FRollMoveThreshold write FRollMoveThreshold;
    { Speed falls off with the crab angle while the nose is still turning. }
    property CrabSpeedFalloff: Boolean read FCrabSpeedFalloff write FCrabSpeedFalloff;

    { * Heading look ahead distance in world units. 0 (default) keeps the classic
      * behaviour: face the incoming direction of the next waypoint, slow down
      * while rotating and pivot on every corner.  Any positive value switches
      * the engine to carrot steering: the body travels the exact polyline at
      * full speed while the nose chases a point LookAhead units down the path.
      * Because that point is continuous in arc position, the heading turns once
      * across a corner instead of pivoting and swinging back, which is the
      * left right wobble this property exists to remove.  The path itself is
      * never modified, so obstacle clearance is unchanged.
      * A value around 2-3 times MoveSpeed / 10 behaves well for ground units. }
    property LookAhead: TGeoFloat read FLookAhead write FLookAhead;

    { * The current operation mode (path following or angle stopping).
      * This is set automatically by Start() overloads.
    }
    property OperationMode: TMovementOperationMode read FOperationMode write FOperationMode;

    { * If True, the path will loop when the end is reached.
      * When looping, the engine restarts from the first waypoint and fires
      * DoLoop. Default is False.
    }
    property Looped: Boolean read FLooped write FLooped;

    { * Position at the start of the current path segment. }
    property FromPosition: TVec2 read FFromPosition;

    { * Destination position of the current path segment. }
    property ToPosition: TVec2 read FToPosition;
  end;

implementation

uses Z.Geometry3D;

const
  // Carrot steering only runs at full speed once the nose is this close to the
  // look ahead point, in degrees.  Wider than a normal corner so a cornering
  // body never gets throttled, narrow enough that a fresh spawn swings round
  // before it starts moving.
  CCarrotAlignGate = 60.0;
  // Floor of the crab speed falloff: a body turning a full 180 degrees still
  // creeps forward a little instead of freezing, which keeps it from stalling
  // against a wall while it turns.
  CCrabSpeedFloor = 0.05;
  // Crab angle past which a turning body plants its feet instead of walking.
  // Only used when CrabSpeedFalloff is on.  A cosine falloff keeps a shallow
  // corner arcing, but past about 50 degrees it is still creeping fast enough
  // to slide a body across the corner pointing a long way off its own path, so
  // beyond this the body pivots in place for a frame instead.
  CCornerPivotGate = 50.0;

function TMovementEngine.GetPosition: TVec2;
begin
  Result := FOnInterface.GetPosition;
end;

procedure TMovementEngine.SetPosition(const Value: TVec2);
begin
  FOnInterface.SetPosition(Value);
end;

function TMovementEngine.GetRollAngle: TGeoFloat;
begin
  Result := FOnInterface.GetRollAngle;
end;

procedure TMovementEngine.SetRollAngle(const Value: TGeoFloat);
begin
  FOnInterface.SetRollAngle(Value);
end;

function TMovementEngine.GetStepCount: Integer;
begin
  Result := length(FSteps);
end;

function TMovementEngine.CarrotAngle(const FromPos: TVec2; StepIndex: Integer): TGeoFloat;
var
  i: Integer;
  Cur, Nxt: TVec2;
  Left, SegLen, T: TGeoFloat;
begin
  // Walk the remaining path from the current position, consuming arc length
  // until the carrot distance is spent, then aim at that point.
  Cur := FromPos;
  Left := FLookAhead;
  i := StepIndex;
  while i < length(FSteps) do
    begin
      Nxt := FSteps[i].Position;
      SegLen := Distance(Cur, Nxt);
      if SegLen <= 1.0E-6 then
        begin
          Cur := Nxt;
          inc(i);
          Continue;
        end;
      if SegLen >= Left then
        begin
          T := Left / SegLen;
          Result := CalcAngle(FromPos, Vec2(Cur[0] + (Nxt[0] - Cur[0]) * T,
            Cur[1] + (Nxt[1] - Cur[1]) * T));
          Exit;
        end;
      Left := Left - SegLen;
      Cur := Nxt;
      inc(i);
    end;

  // Less path left than the look ahead distance: aim at the final point.
  if Distance(FromPos, LastStep.Position) > 1.0E-6 then
      Result := CalcAngle(FromPos, LastStep.Position)
  else
      Result := GetRollAngle;
end;

function TMovementEngine.FirstStep: TMovementStepData;
begin
  Result := FSteps[0];
end;

function TMovementEngine.LastStep: TMovementStepData;
begin
  Result := FSteps[length(FSteps) - 1];
end;

constructor TMovementEngine.Create;
begin
  inherited Create;
  SetLength(FSteps, 0);
  FOnInterface := nil;

  FActive := False;
  FPause := False;
  FMoveSpeed := 100;
  FRollSpeed := 180;
  FRollMoveThreshold := 0.5;
  FCrabSpeedFalloff := False;
  FLookAhead := 0;
  FOperationMode := momMovementPath;

  FLooped := False;
  FStopRollAngle := 0;

  FLastProgressDeltaTime := 0;

  FCurrentPathStepTo := -1;

  FFromPosition := NULLPoint;
  FToPosition := NULLPoint;

  FMovementDone := False;
  FRollDone := False;
end;

destructor TMovementEngine.Destroy;
begin
  SetLength(FSteps, 0);
  FOnInterface := nil;
  inherited Destroy;
end;

procedure TMovementEngine.Start(To_: TVec2);
begin
  if not FActive then
    begin
      SetLength(FSteps, 0);
      FStopRollAngle := CalcAngle(Position, To_);
      FOperationMode := momStopRollAngle;
      FActive := True;
      FPause := False;
      FToPosition := To_;
      FOnInterface.DoStartMovement;
    end;
end;

procedure TMovementEngine.Start(Paths_: TV2L);
var
  i: Integer;
begin
  Paths_.RemoveSame;

  if not FActive then
    begin
      FCurrentPathStepTo := 0;
      FFromPosition := NULLPoint;
      FMovementDone := False;
      FRollDone := False;
      FOperationMode := momMovementPath;

      FActive := (Paths_ <> nil) and (Paths_.Count > 0) and (FOnInterface <> nil);
      if FActive then
        begin
          SetLength(FSteps, Paths_.Count);
          for i := 0 to Paths_.Count - 1 do
            with FSteps[i] do
              begin
                Position := Paths_[i]^;
                if i > 0 then
                    Angle := CalcAngle(Paths_[i - 1]^, Paths_[i]^)
                else if Paths_.Count > 1 then
                    // Step 0 is the origin of the path and usually sits on the
                    // body itself, so its own segment has zero length and
                    // CalcAngle returns 0.  Steering toward that 0 degree value
                    // for one frame is exactly the "nose twitch" seen when a new
                    // target is given to a body that is already walking.  Give
                    // step 0 the direction of the first real segment instead.
                    Angle := CalcAngle(Paths_[0]^, Paths_[1]^)
                else
                    Angle := CalcAngle(Position, Paths_[i]^);
                index := i;
              end;

          FPause := False;
          FFromPosition := Position;

          FStopRollAngle := 0;

          FToPosition := Paths_.Last^;
          FOnInterface.DoStartMovement;
        end;
    end;
end;

procedure TMovementEngine.Start;
begin
  if (FActive) and (FPause) then
    begin
      FPause := False;
      FOnInterface.DoResume;
    end;
end;

procedure TMovementEngine.stop;
begin
  if FActive then
    begin
      SetLength(FSteps, 0);
      FCurrentPathStepTo := 0;
      FFromPosition := NULLPoint;
      FMovementDone := False;
      FRollDone := True;
      FPause := False;
      FActive := False;
      FOperationMode := momMovementPath;
      FOnInterface.DoStop;
    end;
end;

procedure TMovementEngine.Pause;
begin
  if not FPause then
    begin
      FPause := True;
      if FActive then
          FOnInterface.DoPause;
    end;
end;

procedure TMovementEngine.SteerTowards(TargetAngle: TGeoFloat; DeltaTime: Double);
begin
  { A zero length frame has no time in it, so it cannot turn.  This guard is
    load bearing: the inline code it replaced passed a zero budget straight into
    SmoothAngle(), which treats a non positive budget as "land on the target" -
    so any frame whose remaining time had been eaten by a segment boundary
    teleported the nose onto the next leg.  That snap is what made every corner
    look like a flick of the head, and it also hid the real crab angle from the
    telemetry of every demo that followed the engine. }
  if DeltaTime <= 0 then
      Exit;
  { A non positive RollSpeed is the documented "teleport the pose" case, which
    Progress() also honours by virtue of SmoothAngle's zero budget rule.  Keep
    one rule for both paths so a caller cannot get a different answer depending
    on who moved the body. }
  if FRollSpeed <= 0 then
    begin
      RollAngle := NormalizeDegAngle(TargetAngle);
      Exit;
    end;
  RollAngle := SmoothAngle(RollAngle, TargetAngle, FRollSpeed * DeltaTime);
end;

procedure TMovementEngine.Progress(const deltaTime: Double);
var
  CurrentDeltaTime: Double;
  toStep: TMovementStepData;
  FromV, ToV, v: TVec2;
  dt, RT: Double;
  d: TGeoFloat;
  CrabAngle: TGeoFloat;
  EffSpeed: TGeoFloat;
begin
  FLastProgressDeltaTime := deltaTime;
  if FActive then
    begin
      CurrentDeltaTime := deltaTime;
      FActive := (length(FSteps) > 0) or (FOperationMode = momStopRollAngle);
      if (not FPause) and (FActive) then
        begin
          case FOperationMode of
            momStopRollAngle:
              begin
                SteerTowards(FStopRollAngle, deltaTime);
                FActive := not AngleEqual(RollAngle, FStopRollAngle);
              end;
            momMovementPath:
              begin
                FromV := Position;

                while True do
                  begin
                    if FMovementDone and FRollDone then
                      begin
                        // Both translation and facing are complete.  Snap to
                        // the final waypoint so an external separation pass
                        // cannot leave the body a fraction short of its target.
                        Position := LastStep.Position;
                        FActive := False;
                        Break;
                      end;

                    if FMovementDone and not FRollDone then
                      begin
                        // Path translation is complete; only the final facing
                        // angle remains.  FRollDone used to be assigned the
                        // negation of the comparison, which kept the engine
                        // Active forever whenever the facing was already
                        // correct.  That leaked a permanent "moving" state into
                        // the navigation group and blocked arrival checks.
                        SteerTowards(LastStep.Angle, deltaTime);
                        FRollDone := AngleEqual(RollAngle, LastStep.Angle);
                        if FRollDone then
                          begin
                            // Snap to the exact endpoint.  Local separation may
                            // have displaced the body during the final frame.
                            Position := LastStep.Position;
                            FActive := False;
                          end;
                        Break;
                      end;

                    if FCurrentPathStepTo >= length(FSteps) then
                      begin
                        v := LastStep.Position;
                        Position := v;
                        if not AngleEqual(RollAngle, LastStep.Angle) then
                          begin
                            FOperationMode := momStopRollAngle;
                            FStopRollAngle := LastStep.Angle;
                          end
                        else
                            FActive := False;
                        Break;
                      end;

                    toStep := FSteps[FCurrentPathStepTo];
                    ToV := toStep.Position;
                    FMovementDone := FCurrentPathStepTo >= length(FSteps);

                    if FLookAhead > 0 then
                      begin
                        // Carrot steering.  Translation is no longer gated on
                        // facing the next vertex: the body keeps full speed on
                        // the exact polyline while the nose rolls toward a point
                        // ahead.  One monotone turn per corner, no pivot, no
                        // crab slide, no left right correction.
                        SteerTowards(CarrotAngle(FromV, FCurrentPathStepTo),
                          CurrentDeltaTime);
                        // A spawn heading that is still far from the path is not
                        // a corner: keep the old speed attenuation there, or the
                        // body would cover the whole first leg sideways while it
                        // swings round.  Once the nose is on the carrot the full
                        // speed applies, so a real corner is taken at pace.
                        if AngleDistance(RollAngle,
                          CarrotAngle(FromV, FCurrentPathStepTo)) >
                          CCarrotAlignGate then
                            dt := MovementDistanceDeltaTime(FromV, ToV,
                              FMoveSpeed * FRollMoveThreshold)
                        else
                            dt := MovementDistanceDeltaTime(FromV, ToV, FMoveSpeed);
                        if dt > CurrentDeltaTime then
                          begin
                            Position := MovementDistance(FromV, ToV,
                              CurrentDeltaTime * FMoveSpeed);
                            Break;
                          end
                        else
                          begin
                            CurrentDeltaTime := CurrentDeltaTime - dt;
                            FromV := ToV;
                            inc(FCurrentPathStepTo);
                            FMovementDone := FCurrentPathStepTo >= length(FSteps);
                            if FCurrentPathStepTo < length(FSteps) then
                                FOnInterface.DoMovementStepChange(toStep,
                                  FSteps[FCurrentPathStepTo]);
                            // Let the terminal branches below settle the final
                            // position and facing once the last step is eaten.
                            Continue;
                          end;
                      end;

                    if (FRollDone) and (not AngleEqual(RollAngle, toStep.Angle)) then
                        FOnInterface.DoRollMovementStart;

                    if (not FRollDone) and (AngleEqual(RollAngle, toStep.Angle)) then
                        FOnInterface.DoRollMovementOver;

                    FRollDone := AngleEqual(RollAngle, toStep.Angle);

                    { Speed while the nose is still turning.  With falloff on it
                      follows the cosine of the crab angle, so an order that needs
                      a 180 degree turn turns almost on the spot instead of
                      sliding sideways at a flat 45 percent.  The threshold stays
                      an upper bound: a caller that asked for slow turning must
                      not get faster just because the nose is nearly aligned. }
                    if FCrabSpeedFalloff then
                      begin
                        CrabAngle := AngleDistance(RollAngle, toStep.Angle);
                        if CrabAngle > CCornerPivotGate then
                          begin
                            { Too far off to walk: pivot on the spot for this
                              frame and keep the feet planted.  Without this the
                              cosine would still let the body creep, and a slow
                              TurnSpeed turns that creep into a visible slide
                              across the corner - the body reaches the next leg
                              pointing a long way off its own path.  Rotation
                              never depends on EffSpeed, so holding translation
                              here cannot stall the turn. }
                            SteerTowards(toStep.Angle, CurrentDeltaTime);
                            Break;
                          end;
                        EffSpeed := Cos(CrabAngle * Pi / 180.0);
                        if EffSpeed < CCrabSpeedFloor then
                            EffSpeed := CCrabSpeedFloor;
                        if EffSpeed > FRollMoveThreshold then
                            EffSpeed := FRollMoveThreshold;
                      end
                    else
                        EffSpeed := FRollMoveThreshold;

                    if FRollDone then
                      begin
                        dt := MovementDistanceDeltaTime(FromV, ToV, FMoveSpeed);
                        if dt > CurrentDeltaTime then
                          begin
                            // direct compute
                            v := MovementDistance(FromV, ToV, CurrentDeltaTime * FMoveSpeed);
                            Position := v;
                            Break;
                          end
                        else
                          begin
                            CurrentDeltaTime := CurrentDeltaTime - dt;
                            FromV := ToV;
                            inc(FCurrentPathStepTo);

                            // trigger event
                            if (FCurrentPathStepTo < length(FSteps)) then
                                FOnInterface.DoMovementStepChange(toStep, FSteps[FCurrentPathStepTo]);
                          end;
                      end
                    else
                      begin
                        // uses roll attenuation

                        RT := AngleRollDistanceDeltaTime(RollAngle, toStep.Angle, FRollSpeed);
                        d := Distance(FromV, ToV);

                        if RT >= CurrentDeltaTime then
                          begin
                            if d > CurrentDeltaTime * FMoveSpeed * EffSpeed then
                              begin
                                // position vector dont cross endge
                                v := MovementDistance(FromV, ToV, CurrentDeltaTime * FMoveSpeed * EffSpeed);
                                Position := v;
                                SteerTowards(toStep.Angle, CurrentDeltaTime);
                                Break;
                              end
                            else
                              begin
                                // position vector cross endge
                                dt := MovementDistanceDeltaTime(FromV, ToV, FMoveSpeed * EffSpeed);
                                v := ToV;
                                Position := v;
                                SteerTowards(toStep.Angle, dt);
                                CurrentDeltaTime := CurrentDeltaTime - dt;
                                FromV := ToV;
                                inc(FCurrentPathStepTo);

                                // trigger event
                                if (FCurrentPathStepTo < length(FSteps)) then
                                    FOnInterface.DoMovementStepChange(toStep, FSteps[FCurrentPathStepTo]);
                              end;
                          end
                        else
                          begin
                            // preprocess roll movement speed attenuation
                            if RT * FMoveSpeed * EffSpeed > d then
                              begin
                                // position vector cross endge
                                dt := MovementDistanceDeltaTime(FromV, ToV, FMoveSpeed * EffSpeed);
                                v := ToV;
                                Position := v;
                                SteerTowards(toStep.Angle, dt);
                                CurrentDeltaTime := CurrentDeltaTime - dt;
                                FromV := ToV;
                                inc(FCurrentPathStepTo);

                                // trigger event
                                if (FCurrentPathStepTo < length(FSteps)) then
                                    FOnInterface.DoMovementStepChange(toStep, FSteps[FCurrentPathStepTo]);
                              end
                            else
                              begin
                                // position vector dont cross endge
                                v := MovementDistance(FromV, ToV, RT * FMoveSpeed * EffSpeed);
                                Position := v;
                                { 2026-12-14 fix: FromV has to follow the body.  RT is subtracted from
                                  CurrentDeltaTime right below, so the next loop iteration starts with a
                                  fresh budget but the OLD segment origin; it then walks the piece we just
                                  covered all over again and the consumed time produces no movement.
                                  Same defect as Z.BulletMovementEngine :557-564. }
                                FromV := v;
                                // Not a snap: RT is exactly the time this turn
                                // needs, and it is subtracted from the frame
                                // below, so the heading lands on the target at
                                // the same instant the rotation budget runs out.
                                // Writing the endpoint avoids a float residue
                                // that would keep AngleEqual false for ever.
                                RollAngle := toStep.Angle;
                                CurrentDeltaTime := CurrentDeltaTime - RT;
                              end;
                          end;
                      end;
                  end;
              end;
          end;

          if (not FActive) then
            begin
              if (FLooped) and (length(FSteps) > 0) then
                begin
                  FCurrentPathStepTo := 0;
                  FActive := True;
                  FMovementDone := False;
                  FRollDone := False;
                  FOperationMode := momMovementPath;
                  // Same rule as Start(): the first step is the origin of the
                  // loop, so its facing must come from the first real segment.
                  if length(FSteps) > 1 then
                      FSteps[0].Angle := CalcAngle(FSteps[0].Position,
                        FSteps[1].Position)
                  else
                      FSteps[0].Angle := CalcAngle(Position, FSteps[0].Position);
                  FOnInterface.DoLoop;
                end
              else
                begin
                  FCurrentPathStepTo := 0;
                  FFromPosition := NULLPoint;
                  FMovementDone := False;
                  FRollDone := False;
                  FOperationMode := momMovementPath;
                  FOnInterface.DoMovementDone;
                end;
            end;
        end;
    end;
end;

end.
