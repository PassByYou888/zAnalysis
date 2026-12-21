unit _463_Z.Learn.Par;

{ Row bands over a persistent worker set.

  Every stage of the 464 measurement is a sequence of whole-plane passes, and a
  pass is nothing but "for each row, for each column, one arithmetic step".  On
  a 224 x 224 tier-two crop the plane is 200 KB, it lives in L2, and the only
  reason the measurement costs 80 ms is that one core does all of it.

  This is the smallest thing that fixes that: a caller starts a pool for its own
  thread with ParStartHere, and every pass calls ParRows, which hands each
  worker a contiguous band of rows.  No locks in the band bodies, one event per
  worker per pass, and the caller takes the last band itself so a two core
  machine still does useful work.

  Two rules the call sites must keep:

    - A band body may only write the rows/columns it was given, and may only
      read planes that are already complete.
    - A band body must not call ParRows again.  A worker has no pool of its own
      (the pool is a threadvar), so a nested call simply runs serially in that
      worker - it does not deadlock, it just does not help.

  Why not Z.Core's DelphiParallelFor: measured on this machine, sixteen empty
  tasks cost 23-27 ms per call.  A crop makes a hundred and thirty passes, so
  the dispatcher alone would cost three seconds.  The events here cost about
  twenty microseconds a pass because the threads never leave the pool. }

{$IFDEF FPC}
{$MODE DELPHI}
{$H+}
{$ENDIF}

interface

type
  { the body of one band.  Band is 0..N-1 so a body can keep per-band scratch in
    one allocation; Lo/Hi are rows (or columns) [Lo, Hi). }
  TRowRun = procedure(const Ctx: Pointer; const Band, Lo, Hi: Integer);

procedure ParStartHere(const Workers: Integer);
procedure ParStopHere;
function ParWorkers: Integer;
function ParRunning: Boolean;
procedure ParRows(const Count: Integer; const Ctx: Pointer; const Run: TRowRun);

implementation

uses
  SysUtils, Classes, SyncObjs;

type
  TParPool = class;

  TParWorker = class(TThread)
  private
    FPool: TParPool;
    FIdx: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(const APool: TParPool; const AIdx: Integer);
  end;

  TParPool = class
  private
    FWake: array of TEvent;
    FDone: array of TEvent;
    FThr: array of TParWorker;
    FLo, FHi: array of Integer;
    FCtx: Pointer;
    FRun: TRowRun;
    FStop: Boolean;
    function GetWorkers: Integer;
  public
    constructor Create(const AWorkers: Integer);
    destructor Destroy; override;
    procedure DoBand(const Idx: Integer);
    procedure Split(const Count: Integer; const Ctx: Pointer; const Run: TRowRun);
    property Workers: Integer read GetWorkers;
  end;

threadvar
  { the pool owned by this thread; nil in a worker, which is what makes a
    nested ParRows fall back to serial instead of deadlocking }
  GPool: TParPool;

constructor TParWorker.Create(const APool: TParPool; const AIdx: Integer);
begin
  inherited Create(True);
  FPool := APool;
  FIdx := AIdx;
  FreeOnTerminate := False;
end;

procedure TParWorker.Execute;
begin
  while True do
    begin
      FPool.FWake[FIdx].WaitFor(INFINITE);
      if FPool.FStop then
          Break;
      FPool.DoBand(FIdx);
      FPool.FDone[FIdx].SetEvent;
    end;
end;

constructor TParPool.Create(const AWorkers: Integer);
var
  I: Integer;
begin
  inherited Create;
  if AWorkers < 1 then
      Exit;
  SetLength(FWake, AWorkers);
  SetLength(FDone, AWorkers);
  SetLength(FThr, AWorkers);
  SetLength(FLo, AWorkers);
  SetLength(FHi, AWorkers);
  for I := 0 to AWorkers - 1 do
    begin
      FWake[I] := TEvent.Create(nil, False, False, '');
      FDone[I] := TEvent.Create(nil, False, False, '');
      FThr[I] := TParWorker.Create(Self, I);
      FThr[I].Start;
    end;
end;

destructor TParPool.Destroy;
var
  I: Integer;
begin
  if Length(FThr) > 0 then
    begin
      FStop := True;
      for I := 0 to High(FThr) do
          FWake[I].SetEvent;
      for I := 0 to High(FThr) do
        begin
          FThr[I].WaitFor;
          FThr[I].Free;
        end;
    end;
  for I := 0 to High(FWake) do
      FWake[I].Free;
  for I := 0 to High(FDone) do
      FDone[I].Free;
  inherited Destroy;
end;

function TParPool.GetWorkers: Integer;
begin
  Result := Length(FThr);
end;

procedure TParPool.DoBand(const Idx: Integer);
begin
  if Assigned(FRun) then
      FRun(FCtx, Idx, FLo[Idx], FHi[Idx]);
end;

procedure TParPool.Split(const Count: Integer; const Ctx: Pointer; const Run: TRowRun);
var
  I, N: Integer;
begin
  N := Length(FThr) + 1;
  { under four rows a worker spends more time on the event than on the band }
  if (N < 2) or (Count < N * 4) then
    begin
      Run(Ctx, 0, 0, Count);
      Exit;
    end;
  FCtx := Ctx;
  FRun := Run;
  for I := 0 to High(FThr) do
    begin
      FLo[I] := Count * I div N;
      FHi[I] := Count * (I + 1) div N;
      FWake[I].SetEvent;
    end;
  Run(Ctx, High(FThr) + 1, Count * (N - 1) div N, Count);
  for I := 0 to High(FThr) do
      FDone[I].WaitFor(INFINITE);
  FRun := nil;
  FCtx := nil;
end;

procedure ParStartHere(const Workers: Integer);
begin
  if GPool <> nil then
      FreeAndNil(GPool);
  if Workers > 0 then
      GPool := TParPool.Create(Workers);
end;

procedure ParStopHere;
begin
  if GPool <> nil then
      FreeAndNil(GPool);
end;

function ParWorkers: Integer;
begin
  if GPool = nil then
      Result := 0
  else
      Result := GPool.Workers;
end;

function ParRunning: Boolean;
begin
  Result := GPool <> nil;
end;

procedure ParRows(const Count: Integer; const Ctx: Pointer; const Run: TRowRun);
begin
  if (Count <= 0) or (GPool = nil) then
    begin
      if Count > 0 then
          Run(Ctx, 0, 0, Count);
      Exit;
    end;
  GPool.Split(Count, Ctx, Run);
end;

end.
