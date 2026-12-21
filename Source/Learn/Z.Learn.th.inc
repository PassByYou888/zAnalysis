{ ****************************************************************************** }
{ * learn thread                                                               * }
{ ****************************************************************************** }
type
  TLearn_thread = class(TCore_Object_Intermediate)
  public
    Source: TLearn;
    TrainDepth: TLInt;
    OnStateC: TLearnState_C;
    OnStateM: TLearnState_M;
    OnStateP: TLearnState_P;
    Successed: Boolean;
    constructor Create;
    destructor Destroy; override;
    procedure SyncResultState;
    procedure Do_Execute;
    procedure Run;
  end;

constructor TLearn_thread.Create;
begin
  inherited Create;
  Source := nil;
  TrainDepth := 1;
  OnStateC := nil;
  OnStateM := nil;
  OnStateP := nil;
  Successed := False;
end;

destructor TLearn_thread.Destroy;
begin
  inherited Destroy;
end;

procedure TLearn_thread.SyncResultState;
begin
  // FTrainingThreadRuning has already been cleared by the worker thread before
  // this callback was queued. Clearing it here instead (the old behaviour)
  // deadlocked every WaitTraining caller: the main thread polls the flag and
  // cannot pump the sync queue, so the callback could never run.
  if Assigned(OnStateC) then
      OnStateC(Source, Successed)
  else if Assigned(OnStateM) then
      OnStateM(Source, Successed)
  else if Assigned(OnStateP) then
      OnStateP(Source, Successed);
end;

procedure TLearn_thread.Do_Execute;
begin
  try
    if Source <> nil then
        Successed := Source.Training(TrainDepth)
    else
        Successed := False;
  finally
    // Publish completion from the worker thread, and on every exit path
    // (including an exception raised inside Training) so that WaitTraining
    // can never spin forever. The callback is queued afterwards; DelayFreeObj
    // is protected by its own try..finally in case SyncM itself fails.
    try
      if Source <> nil then
        begin
          Source.FTrainingThreadRuning := False;
          TCompute.SyncM(SyncResultState);
        end;
    finally
      DelayFreeObj(1.0, Self);
    end;
  end;
end;

procedure TLearn_thread.Run;
begin
  TCompute.RunM_NP(Do_Execute);
end;
