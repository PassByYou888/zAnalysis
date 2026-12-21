unit Z.Diagnostics;

{ Cross compiler home of the stopwatch type.

  Delphi ships System.Diagnostics.TStopwatch, so for a Delphi build this unit
  imports it and aliases the type: identical behaviour, no extra cost.
  fpc 3.2.2 has no System.Diagnostics at all, so the same surface is built here
  on Z.Core's monotonic millisecond tick - the clock every Z benchmark already
  trusts.

  The public name is TZStopwatch, not TStopwatch, on purpose: a reader of a
  caller always sees that the type comes from the Z layer, and the two
  compilers never disagree about which declaration is in scope.

  Only the members the library calls are provided (StartNew, Start, Stop,
  Reset, IsRunning, ElapsedMilliseconds and Elapsed.TotalMilliseconds /
  TotalSeconds / TotalMinutes).  Do not widen the shim to look like the real
  TStopwatch: anything else a caller needs should be asked for explicitly, so
  nobody silently gets a millisecond value where Delphi hands out 100ns ticks. }

{$DEFINE FPC_DELPHI_MODE}
{$I Z.Define.inc}

interface

uses
{$IFDEF FPC}
  Z.Core;
{$ELSE FPC}
  System.Diagnostics;
{$ENDIF FPC}

type
{$IFDEF FPC}
  { Elapsed duration, the fpc counterpart of Delphi's TTimeSpan.  The members
    are functions rather than a bare field so a caller can never mistake one
    unit for another. }
  TZElapsed = record
  public
    { Milliseconds elapsed; the stopwatch fills this field directly. }
    Milliseconds: Double;
    function TotalMilliseconds: Double;
    function TotalSeconds: Double;
    function TotalMinutes: Double;
  end;

  { Monotonic stopwatch with the TStopwatch surface the library uses.
    Resolution is one Z.Core millisecond tick, so a Stop/Start pair shorter
    than a tick reads as 0; callers that care already clamp it with Max(1, ...). }
  TZStopwatch = record
  private
    FStartTick: TTimeTick;
    FEndTick: TTimeTick;
    FRunning: Boolean;
    function GetElapsedMilliseconds: Int64;
    function GetElapsed: TZElapsed;
  public
    class function StartNew: TZStopwatch; static;
    procedure Start;
    procedure Stop;
    procedure Reset;
    function IsRunning: Boolean;
    property ElapsedMilliseconds: Int64 read GetElapsedMilliseconds;
    property Elapsed: TZElapsed read GetElapsed;
  end;
{$ELSE FPC}
  { One spelling for both compilers; the RTL implementation stays untouched. }
  TZStopwatch = TStopwatch;
{$ENDIF FPC}

implementation

{$IFDEF FPC}
function TZElapsed.TotalMilliseconds: Double;
begin
  Result := Milliseconds;
end;

function TZElapsed.TotalSeconds: Double;
begin
  Result := Milliseconds / 1000.0;
end;

function TZElapsed.TotalMinutes: Double;
begin
  Result := Milliseconds / 60000.0;
end;

class function TZStopwatch.StartNew: TZStopwatch;
begin
  Result.Reset;
  Result.Start;
end;

procedure TZStopwatch.Start;
begin
  FStartTick := GetTimeTick();
  FEndTick := FStartTick;
  FRunning := True;
end;

procedure TZStopwatch.Stop;
begin
  { Stopping a stopped watch must not move the end mark, otherwise the elapsed
    time would grow on every repeated Stop. }
  if FRunning then
  begin
    FEndTick := GetTimeTick();
    FRunning := False;
  end;
end;

procedure TZStopwatch.Reset;
begin
  FRunning := False;
  FStartTick := 0;
  FEndTick := 0;
end;

function TZStopwatch.IsRunning: Boolean;
begin
  Result := FRunning;
end;

function TZStopwatch.GetElapsedMilliseconds: Int64;
begin
  if FRunning then
    Result := Int64(GetTimeTick() - FStartTick)
  else
    Result := Int64(FEndTick - FStartTick);
end;

function TZStopwatch.GetElapsed: TZElapsed;
begin
  Result.Milliseconds := GetElapsedMilliseconds;
end;
{$ENDIF FPC}

end.
