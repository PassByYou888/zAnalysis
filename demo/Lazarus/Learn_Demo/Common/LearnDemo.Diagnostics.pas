unit LearnDemo.Diagnostics;

{
  Small port shim: FPC has no System.Diagnostics.TStopwatch and the demos only
  need a monotonic counter to report elapsed time on a KPI card.

  Precision matters for the demos that print microseconds, so Windows uses
  QueryPerformanceCounter (sub-microsecond ticks) and other platforms fall back
  to the wall clock in microseconds.  GetTickCount64 alone would only give
  10-16 ms steps, which is too coarse for a build-time readout.

  Stop() freezes the reading, like the Delphi class: demos that call
  Watch.Stop right after training must keep reporting that value even though
  the chart is drawn a few milliseconds later.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils
{$IFDEF MSWINDOWS}
  , Windows
{$ENDIF}
  ;

type
  TStopwatch = record
  private
    FStart: Int64;
    FElapsed: Int64;
    FRunning: Boolean;
    function ReadMicros: Int64;
  public
    { Same call shape as the Delphi class, so demo code keeps its wording. }
    class function StartNew: TStopwatch; static;
    { Freezes the elapsed time; further reads return the frozen value. }
    procedure Stop;
    { Restarts the watch from zero. }
    procedure Reset;
    function ElapsedMilliseconds: Int64;
    function ElapsedMicroseconds: Int64;
    function ElapsedSeconds: Double;
  end;

implementation

var
  { Cached performance-counter frequency; 0 means "not probed yet". }
  QpcFrequency: Int64 = 0;

function NowMicros: Int64;
{$IFDEF MSWINDOWS}
var
  Counter: Int64;
{$ENDIF}
begin
{$IFDEF MSWINDOWS}
  if QpcFrequency = 0 then
    begin
      if (not QueryPerformanceFrequency(QpcFrequency)) or (QpcFrequency <= 0) then
          QpcFrequency := 1;
    end;
  if QueryPerformanceCounter(Counter) then
      Result := Int64((Counter * 1000000) div QpcFrequency)
  else
      Result := Int64(GetTickCount64) * 1000;
{$ELSE}
  Result := Trunc(Now * MSecsPerDay) * 1000;
{$ENDIF}
end;

function TStopwatch.ReadMicros: Int64;
begin
  if FRunning then
    begin
      Result := NowMicros - FStart;
      if Result < 0 then
          Result := 0;
    end
  else
      Result := FElapsed;
end;

class function TStopwatch.StartNew: TStopwatch;
begin
  Result.FStart := NowMicros;
  Result.FElapsed := 0;
  Result.FRunning := True;
end;

procedure TStopwatch.Stop;
begin
  if FRunning then
    begin
      FElapsed := ReadMicros;
      FRunning := False;
    end;
end;

procedure TStopwatch.Reset;
begin
  FStart := NowMicros;
  FElapsed := 0;
  FRunning := True;
end;

function TStopwatch.ElapsedMilliseconds: Int64;
begin
  Result := ReadMicros div 1000;
end;

function TStopwatch.ElapsedMicroseconds: Int64;
begin
  Result := ReadMicros;
end;

function TStopwatch.ElapsedSeconds: Double;
begin
  Result := ReadMicros / 1000000.0;
end;

end.
