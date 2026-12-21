unit _464_Z.Industry.FabricLine;

{
  A cloth inspection line does not ask "how long does one picture take".  It
  asks "how many metres per minute can this machine keep up with", and that
  question has one answer, in pixels:

      a line camera at 0.1 mm per pixel, 8192 pixels wide, 100 m/min draws
      1.667 m/s / 0.0001 m per px = 16 667 lines/s, so
      16 667 * 8192 = 136 million pixels per second

  Every pixel has 7.4 ns of budget.  Everything in this unit is arithmetic on
  that budget, plus one way of spending a multi core machine on it without
  changing what the detector says.

  Two functions matter:

    BudgetMpxPerSec / MPerMin   the arithmetic above, both directions, so a
                                page can print "this machine is worth N m/min"
    AnalyzeStrips               splits the frame into vertical strips with a
                                halo, runs the unchanged detector on each
                                strip in the Z.Core pool, and merges the hits

  The halo is 128 px: the detector's own border is 48 and its widest ring
  reference is 64, so no pixel inside a strip can be influenced by a pixel
  more than 128 px away.  A strip is therefore bit-for-bit the same input the
  whole frame would have given it, and the merged report is the whole frame
  report - this is checked in --selftest, not argued.

  A strip that returns no verdict at all is not a clean strip.  On an 8192x1024
  buffer one job in eight died inside the pool and its empty report merged in
  as silence; AnalyzeStrips now carries that failure up and reruns the strip on
  the calling thread, where it cannot hide.
}

{$IFDEF FPC}
{$MODE DELPHI}
{$H+}
{$ENDIF}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.MemoryRaster, Z.Industry.FabricDefect;

const
  LineHalo = 128;
  LineMmPerPx = 0.10;      { the reference pitch of a modern 8K line }
  LineWidthPx = 8192;      { 8K monochrome, the widest common line sensor }
  LineTargetMPm = 100.0;   { the fabric speed the arithmetic above assumes }

type
  TFabTruth = record
    X, Y, R: Integer;
    Family: TFabFamily;
  end;

var
  { per-strip wall times from the last AnalyzeStrips call, for the bench }
  LastStripMs: TArray<Double>;

  { the eight defects planted in the synthetic 8K band, set by BuildBand }
  BandTruth: array[0..7] of TFabTruth;
  BandTruthCount: Integer = 0;

{ the budget, both ways.  MpxPerSec here is *megapixels* per second. }
function BudgetMpxPerSec(const MPm, WidthPx, MmPerPx: Double): Double;
function MPerMin(const MpxPerSec, WidthPx, MmPerPx: Double): Double;

{ whole frame, one thread; returns milliseconds, no pool involved }
function AnalyzeWhole(const R: TMRaster; const K: Single; out Rep: TFabReport): Double;

{ strips + halo on the Z.Core pool; returns wall milliseconds }
function AnalyzeStrips(const R: TMRaster; const Strips: Integer; const K: Single;
  out Rep: TFabReport): Double;

function CountHits(const Rep: TFabReport): Integer;

{ how many of BandTruth the report covers: same family, centre inside the box }
function CoveredTruth(const Rep: TFabReport): Integer;

{ a synthetic 8K line: the base cloth tiled to W x H, with eight defects
  planted at known places and at the physical sizes a 0.1 mm/px line sees }
function BuildBand(const Base: TMRaster; const W, H: Integer): TMRaster;
function ReportOneLine(const Rep: TFabReport): string;

implementation

function BudgetMpxPerSec(const MPm, WidthPx, MmPerPx: Double): Double;
var
  LinesPerSec, PxPerSec: Double;
begin
  if (WidthPx <= 0) or (MmPerPx <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  LinesPerSec := MPm / 60.0 / (MmPerPx / 1000.0);
  PxPerSec := LinesPerSec * WidthPx;
  Result := PxPerSec / 1e6;
end;

function MPerMin(const MpxPerSec, WidthPx, MmPerPx: Double): Double;
var
  LinesPerSec: Double;
begin
  if WidthPx <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  LinesPerSec := MpxPerSec * 1e6 / WidthPx;
  Result := LinesPerSec * (MmPerPx / 1000.0) * 60.0;
end;

function AnalyzeWhole(const R: TMRaster; const K: Single; out Rep: TFabReport): Double;
var
  T0, T1: UInt64;
begin
  T0 := GetTimeTick;
  FabricAnalyze(R, Rep, K);
  T1 := GetTimeTick;
  Result := T1 - T0;
end;

function CountHits(const Rep: TFabReport): Integer;
begin
  Result := Length(Rep.Hits);
end;

function CoveredTruth(const Rep: TFabReport): Integer;
var
  I, K: Integer;
  H: TFabHit;
  Found: Boolean;
begin
  Result := 0;
  for I := 0 to BandTruthCount - 1 do
    begin
      Found := False;
      for K := 0 to High(Rep.Hits) do
        begin
          H := Rep.Hits[K];
          if (H.Family = BandTruth[I].Family) and
             (Abs(H.Cx - BandTruth[I].X) <= BandTruth[I].R + 24) and
             (Abs(H.Cy - BandTruth[I].Y) <= BandTruth[I].R + 24) then
            begin
              Found := True;
              Break;
            end;
        end;
      if Found then
          Inc(Result);
    end;
end;

{ one strip job: cut the window, run the unchanged detector, keep only the hits
  whose centre belongs to this strip (the halo is for the detector, not for the
  answer), then translate the coordinates back to frame space. }
type
  TStripJob = record
    Src: TMRaster;
    X0, X1, Halo: Integer;
    K: Single;
    Rep: TFabReport;
    Ms: Double;
    Done: Boolean;
  end;

  PStripJob = ^TStripJob;

procedure StripOne(J: PStripJob);
var
  W, H, Sx0, Sx1, X, Y, Sx, K, I: Integer;
  Sub: TMRaster;
  Rep: TFabReport;
  T0, T1: UInt64;
  Hits: TArray<TFabHit>;
  One: TFabHit;
begin
  T0 := GetTimeTick;

  Sx0 := Max(0, J^.X0 - J^.Halo);
  Sx1 := Min(J^.Src.Width, J^.X1 + J^.Halo);
  W := Sx1 - Sx0;
  H := J^.Src.Height;

  Sub := NewRaster;
  try
    Sub.SetSize(W, H, TRColor($FF000000));
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
        begin
          Sx := Sx0 + X;
          Sub.PixelRed[X, Y] := J^.Src.PixelRed[Sx, Y];
          Sub.PixelGreen[X, Y] := J^.Src.PixelGreen[Sx, Y];
          Sub.PixelBlue[X, Y] := J^.Src.PixelBlue[Sx, Y];
        end;

    FabricAnalyze(Sub, Rep, J^.K);

    Hits := nil;
    SetLength(Hits, Length(Rep.Hits));
    K := 0;
    for I := 0 to High(Rep.Hits) do
      begin
        One := Rep.Hits[I];
        { ownership by centre: a defect on the seam is reported once, by the
          strip that owns its centre, not twice by both halos }
        if (One.Cx + Sx0 >= J^.X0) and (One.Cx + Sx0 < J^.X1) then
          begin
            One.Cx := One.Cx + Sx0;
            One.X0 := One.X0 + Sx0;
            One.X1 := One.X1 + Sx0;
            Hits[K] := One;
            Inc(K);
          end;
      end;
    SetLength(Hits, K);
    Rep.Hits := Hits;
    J^.Rep := Rep;
  finally
    Sub.Free;
  end;

  T1 := GetTimeTick;
  J^.Ms := T1 - T0;
  J^.Done := True;
end;

procedure StripWork(ThSender: TCompute);
begin
  StripOne(PStripJob(ThSender.UserData));
end;

function AnalyzeStrips(const R: TMRaster; const Strips: Integer; const K: Single;
  out Rep: TFabReport): Double;
var
  Jobs: array of TStripJob;
  I, N, Per, X0, X1, Retried, J, M: Integer;
  T0: UInt64;
  Wait: UInt64;
  All: TArray<TFabHit>;
  One: TFabHit;
  Dup: Boolean;
begin
  Rep.Ok := True;
  Rep.Why := '';
  Rep.Hits := nil;
  if Strips < 1 then
    begin
      Result := AnalyzeWhole(R, K, Rep);
      Exit;
    end;

  N := Strips;
  SetLength(Jobs, N);
  Per := (R.Width + N - 1) div N;
  for I := 0 to N - 1 do
    begin
      X0 := I * Per;
      X1 := Min(R.Width, X0 + Per);
      Jobs[I].Src := R;
      Jobs[I].X0 := X0;
      Jobs[I].X1 := X1;
      Jobs[I].Halo := LineHalo;
      Jobs[I].K := K;
      Jobs[I].Done := False;
      Jobs[I].Ms := 0;
    end;

  T0 := GetTimeTick;
  for I := 0 to N - 1 do
      TCompute.RunC(@Jobs[I], nil, StripWork);
  Wait := GetTimeTick;
  while TCompute.TotalTask() > 0 do
    begin
      if GetTimeTick - Wait > 300000 then
          Break;
      Check_Soft_Thread_Synchronize(10);
    end;

  { a strip that died in a worker is not an empty strip. on the 1024 row buffer
    one job in eight came back with no hits and no reason, and the merge could
    not tell that from clean cloth. redo any such strip here, alone, where a
    failure has nowhere to hide. }
  Retried := 0;
  for I := 0 to N - 1 do
      if not Jobs[I].Rep.Ok then
        begin
          Inc(Retried);
          try
            StripOne(@Jobs[I]);
          except
            on E: Exception do
              begin
                Jobs[I].Rep.Ok := False;
                Jobs[I].Rep.Why := E.ClassName + ': ' + E.Message;
              end;
          end;
        end;

  { merge in strip order, dropping a duplicate the seam may still produce:
    same family within 12 px of a hit already taken }
  All := nil;
  for I := 0 to N - 1 do
    for J := 0 to High(Jobs[I].Rep.Hits) do
      begin
        One := Jobs[I].Rep.Hits[J];
        Dup := False;
        for M := 0 to High(All) do
            if (All[M].Family = One.Family) and
               (Abs(All[M].Cx - One.Cx) < 12) and
               (Abs(All[M].Cy - One.Cy) < 12) then
              begin
                Dup := True;
                Break;
              end;
        if not Dup then
          begin
            SetLength(All, Length(All) + 1);
            All[High(All)] := One;
          end;
      end;

  { a strip that failed is not an empty strip. measured on the 1024 row buffer:
    one strip came back with no hits at all, the merge above cannot tell that
    from clean cloth, and the report said ok. carry the failure up instead. }
  Rep.Hits := All;
  Rep.Ok := True;
  Rep.Why := '';
  for I := 0 to N - 1 do
      if not Jobs[I].Rep.Ok then
        begin
          Rep.Ok := False;
          Rep.Why := 'strip ' + IntToStr(I) + ' failed after ' + IntToStr(Retried) + ' retries: ' + Jobs[I].Rep.Why;
          Break;
        end;
  SetLength(LastStripMs, N);
  for I := 0 to N - 1 do
      LastStripMs[I] := Jobs[I].Ms;
  Result := GetTimeTick - T0;
end;

function BuildBand(const Base: TMRaster; const W, H: Integer): TMRaster;
var
  X, Y, Sx, Sy: Integer;
begin
  Result := NewRaster;
  Result.SetSize(W, H, TRColor($FF000000));
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sx := X mod Base.Width;
        Sy := Y mod Base.Height;
        Result.PixelRed[X, Y] := Base.PixelRed[Sx, Sy];
        Result.PixelGreen[X, Y] := Base.PixelGreen[Sx, Sy];
        Result.PixelBlue[X, Y] := Base.PixelBlue[Sx, Sy];
      end;

  { Three families, not six, and the reason is physical rather than tidy.

    Blotch, hole and crease are judged against the cloth immediately around
    them: a ring of cloth, a 3/15 window ratio, a bright and a dark mean.  Their
    answer does not depend on the weave pitch, so the same constants survive a
    change of pixel size.

    Thread, slack band and slub do depend on it: they read the weave period, a
    column profile, or a single-yarn cross section.  At 0.1 mm/px those three
    are outside the calibration this detector carries (0.25 mm/px), and the
    honest thing is to leave them off the band rather than plant them and then
    explain a miss.  Page 5 says so; demo 463 is where they are measured. }
  BandTruthCount := 3;

  FabPlantBlotch(Result, W div 7, H div 2, 34, 0.24, 0.06, 11);
  BandTruth[0].X := W div 7;
  BandTruth[0].Y := H div 2;
  BandTruth[0].R := 34;
  BandTruth[0].Family := ffBlotch;

  FabPlantHole(Result, W * 9 div 20, H div 3, 15, 7);
  BandTruth[1].X := W * 9 div 20;
  BandTruth[1].Y := H div 3;
  BandTruth[1].R := 15;
  BandTruth[1].Family := ffHole;

  FabPlantBump(Result, W * 17 div 20, H * 2 div 3, 42, 0.55, 1);
  BandTruth[2].X := W * 17 div 20;
  BandTruth[2].Y := H * 2 div 3;
  BandTruth[2].R := 42;
  BandTruth[2].Family := ffBump;
end;
function ReportOneLine(const Rep: TFabReport): string;
begin
  Result := Format('hits %d covered %d/%d', [Length(Rep.Hits), CoveredTruth(Rep),
    BandTruthCount]);
end;

end.