{ 340 - a week of freezer temperature, read as a grid instead of a weekly
  average.

  The week averages minus 17.1 C against a spec of minus 18, which a report
  calls "a slight deviation". Meanwhile thirteen of the fifty-six three-hour
  slots sat above the line - thirty-nine hours of broken chain, peaking at
  minus 4.2 C. An arithmetic mean spreads those hours over a week and hides
  them; the mean kinetic temperature (Arrhenius weighting) does not.
}

unit Z.Industry.ColdChain;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  CcDayCount = 7;
  CcSlotCount = 8;
  CcSlotHours = 3;
  CcLimitC = -18.0;             { readings must stay at or below this }
  CcDh = 83144.0;               { activation energy, J/mol }
  CcR = 8.314;                  { gas constant }
  CcHourlyLossPct = 0.8;        { per hour above the limit }
  CcPeakC = -8.0;               { above this, goods are structurally gone }
  CcPeakPenaltyPct = 20.0;
  CcGoodsValueYuan = 42000.0;
  CcDayName: array[0..CcDayCount - 1] of string = ('周一', '周二', '周三', '周四', '周五', '周六', '周日');

type
  TCcDay = record
    Name: string;
    MeanC: Double;
    MinC: Double;
    MaxC: Double;
    ExceedSlots: Integer;
    ExceedHours: Double;
  end;

  TCcResult = record
    Days: array[0..CcDayCount - 1] of TCcDay;
    MeanC: Double;
    MinC: Double;
    MaxC: Double;
    MktC: Double;
    ExceedSlots: Integer;
    ExceedHours: Double;
    PeakC: Double;
    PeakDay: Integer;
    PeakSlot: Integer;
    WorstDay: Integer;
    LossPct: Double;
    LossYuan: Double;
    Valid: Boolean;
    Message: string;
  end;

function CcTemp(Day, Slot: Integer): Double;
function CcSlotHour(Slot: Integer): Integer;
function CcAnalyze: TCcResult;
function CcLevelOf(const T: Double): Integer;   { 0 ok, 1 light, 2 heavy }

implementation

const
  CcTempData: array[0..CcDayCount - 1, 0..CcSlotCount - 1] of Double = (
    (-18.6, -18.4, -18.9, -18.7, -18.5, -18.8, -19.0, -18.7),
    (-18.5, -18.3, -18.7, -18.9, -18.6, -18.4, -18.8, -19.1),
    (-4.2, -5.6, -7.1, -11.8, -14.6, -17.6, -18.3, -18.6),
    (-18.7, -18.5, -18.2, -18.6, -18.9, -18.4, -18.8, -18.3),
    (-18.4, -18.6, -18.1, -18.5, -18.7, -19.2, -18.9, -18.3),
    (-17.9, -17.4, -12.4, -11.6, -13.2, -16.1, -17.6, -18.2),
    (-18.5, -18.7, -18.3, -18.6, -18.4, -18.8, -18.2, -18.9));

function CcTemp(Day, Slot: Integer): Double;
begin
  if (Day < 0) or (Day > CcDayCount - 1) or (Slot < 0) or (Slot > CcSlotCount - 1) then
    Result := 0
  else
    Result := CcTempData[Day, Slot];
end;

function CcSlotHour(Slot: Integer): Integer;
begin
  if (Slot < 0) or (Slot > CcSlotCount - 1) then
    Result := 0
  else
    Result := Slot * CcSlotHours;
end;

function CcLevelOf(const T: Double): Integer;
begin
  if T > CcPeakC then
    Result := 2
  else if T > CcLimitC then
    Result := 1
  else
    Result := 0;
end;

{ mean kinetic temperature: exponential weighting of every reading, so that one
  warm hour outvotes many cold ones - which is exactly what the goods do }
function CcMkt: Double;
var
  I, J: Integer;
  Sum, Tk: Double;
begin
  Sum := 0;
  for I := 0 to CcDayCount - 1 do
    for J := 0 to CcSlotCount - 1 do
      begin
        Tk := CcTemp(I, J) + 273.15;
        Sum := Sum + Exp(-CcDh / (CcR * Tk));
      end;
  Sum := Sum / (CcDayCount * CcSlotCount);
  Result := (CcDh / CcR) / (-Ln(Sum)) - 273.15;
end;

function CcAnalyze: TCcResult;
var
  I, J: Integer;
  Sum, DaySum, DayMin, DayMax: Double;
begin
  Result.Valid := True;
  Result.Message := 'ok';
  Result.MeanC := 0;
  Result.MinC := 999;
  Result.MaxC := -999;
  Result.ExceedSlots := 0;
  Result.PeakC := -999;
  Result.PeakDay := -1;
  Result.PeakSlot := -1;
  Result.WorstDay := -1;

  for I := 0 to CcDayCount - 1 do
    begin
      DaySum := 0;
      DayMin := 999;
      DayMax := -999;
      Result.Days[I].Name := CcDayName[I];
      Result.Days[I].ExceedSlots := 0;

      for J := 0 to CcSlotCount - 1 do
        begin
          DaySum := DaySum + CcTemp(I, J);
          if CcTemp(I, J) < DayMin then
            DayMin := CcTemp(I, J);
          if CcTemp(I, J) > DayMax then
            DayMax := CcTemp(I, J);
          if CcTemp(I, J) > CcLimitC then
            Inc(Result.Days[I].ExceedSlots);
          if CcTemp(I, J) > Result.PeakC then
            begin
              Result.PeakC := CcTemp(I, J);
              Result.PeakDay := I;
              Result.PeakSlot := J;
            end;
        end;

      Result.Days[I].MeanC := DaySum / CcSlotCount;
      Result.Days[I].MinC := DayMin;
      Result.Days[I].MaxC := DayMax;
      Result.Days[I].ExceedHours := Result.Days[I].ExceedSlots * CcSlotHours;

      if Result.Days[I].ExceedSlots > 0 then
        if (Result.WorstDay < 0) or
           (Result.Days[I].ExceedSlots > Result.Days[Result.WorstDay].ExceedSlots) then
          Result.WorstDay := I;
    end;

  Sum := 0;
  for I := 0 to CcDayCount - 1 do
    begin
      Sum := Sum + Result.Days[I].MeanC;
      if Result.Days[I].MinC < Result.MinC then
        Result.MinC := Result.Days[I].MinC;
      if Result.Days[I].MaxC > Result.MaxC then
        Result.MaxC := Result.Days[I].MaxC;
      Result.ExceedSlots := Result.ExceedSlots + Result.Days[I].ExceedSlots;
    end;
  Result.MeanC := Sum / CcDayCount;
  Result.ExceedHours := Result.ExceedSlots * CcSlotHours;
  Result.MktC := CcMkt;

  Result.LossPct := Result.ExceedHours * CcHourlyLossPct;
  if Result.PeakC > CcPeakC then
    Result.LossPct := Result.LossPct + CcPeakPenaltyPct;
  if Result.LossPct > 100 then
    Result.LossPct := 100;
  Result.LossYuan := CcGoodsValueYuan * Result.LossPct / 100.0;
end;

end.
