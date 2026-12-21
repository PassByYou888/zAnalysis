unit _372_RebarScene;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  372 scene: a rebar shop gets 200 cut lists, all from 12 m stock bars.

  Every line is a piece: a length in decimetres and a diameter (12 / 16 / 20).
  Five ways of packing those pieces into stock bars, all replayed on the same
  200 lines, so the only thing that changes is the packing rule.

    R1  as they come    keep cutting the bar in hand, never look back
    R2  one piece a bar no packing at all - the honest baseline nobody admits
    R3  first fit       in list order, into the first bar that still has room
    R4  long first      sort descending, then first fit
    R5  by diameter     split the list by bar size, tightest gap inside a group

  Money: a 12 m bar costs 68, every cut costs 1.2, waste is scrap at 1.1 a metre.
  No shared units: this scene, the form and the .lfm are the whole demo.

  Ported from S:\Industry_Demo\_372_Rebar\_372_RebarScene.pas.  Unit names were
  the only change that the compiler demanded; the packing rules are line for
  line the same, including mode 4 being first-fit-after-sorting rather than a
  best fit, which is what the source's own About box gets wrong.

}

interface

uses
  SysUtils, Classes, Math;

const
  StockLen = 120;         { decimetres: a 12 m bar }
  OrderLines = 200;
  BarPrice = 68.0;
  CutPrice = 1.2;
  ScrapPrice = 1.1;
  MaxShow = 8;            { how many packed bars the left card can show }

type
  TMethodInfo = record
    Key: string;
    Name: string;
    Note: string;
    Bars: Integer;
    WasteDm: Integer;
    Cuts: Integer;
    Cost: Double;
    WastePct: Double;
  end;

  TPatternSeg = record
    Len: Integer;
    Dia: Integer;
  end;

  TBarPattern = record
    Count: Integer;
    Used: Integer;
    Dia: Integer;
    Segs: array [0 .. 11] of TPatternSeg;
  end;

  TRebarScene = class
  private
    FLens: array [0 .. OrderLines - 1] of Integer;
    FDias: array [0 .. OrderLines - 1] of Integer;
    FMethods: array [1 .. 5] of TMethodInfo;
    FShow: array [0 .. MaxShow - 1] of TBarPattern;
    FShowCount: Integer;
    FBest: Integer;
    FFails: Integer;
    FDemandDm: Integer;
    procedure BuildOrder;
    procedure Pack(AIndex: Integer; AMode: Integer; AKeepPattern: Boolean);
    procedure Check;
    function Report: string;
  public
    constructor Create;
    procedure Prepare;
    function Method(AIndex: Integer): TMethodInfo;
    function Pattern(AIndex: Integer): TBarPattern;
    property ShowCount: Integer read FShowCount;
    property BestMethod: Integer read FBest;
    property FailCount: Integer read FFails;
    property DemandDm: Integer read FDemandDm;
    function SelfTest: string;
  end;

implementation

constructor TRebarScene.Create;
begin
  inherited Create;
  FFails := 0;
end;

procedure TRebarScene.BuildOrder;
var
  I, Seed: Integer;

  function NextRand(AModulus: Integer): Integer;
  begin
    { xorshift32: the low bits of a plain LCG line up with the length bands and
      make every diameter come out the same, so take the mixed high bits }
    Seed := Seed xor (Seed shl 13);
    Seed := Seed xor (Seed shr 17);
    Seed := Seed xor (Seed shl 5);
    Seed := Seed and $7FFFFFFF;
    if Seed = 0 then Seed := 37217;
    Result := (Seed shr 8) mod AModulus;
  end;

begin
  Seed := 37217;
  FDemandDm := 0;
  for I := 0 to OrderLines - 1 do
    begin
      { three bands, like a real column schedule: a quarter of the pieces are
        almost a whole bar, another quarter are short stirrups }
      case NextRand(100) of
        0 .. 24: FLens[I] := 88 + NextRand(31);         { 8.8 - 11.8 m }
        25 .. 69: FLens[I] := 40 + NextRand(31);        { 4.0 - 7.0 m }
      else
        FLens[I] := 10 + NextRand(30);                  { 1.0 - 3.9 m }
      end;
      case NextRand(10) of
        0 .. 4: FDias[I] := 12;
        5 .. 7: FDias[I] := 16;
      else
        FDias[I] := 20;
      end;
      FDemandDm := FDemandDm + FLens[I];
    end;
end;

procedure TRebarScene.Pack(AIndex: Integer; AMode: Integer; AKeepPattern: Boolean);
var
  Len, Dia: array [0 .. OrderLines - 1] of Integer;
  BarUsed: array [0 .. OrderLines + 8] of Integer;   { used length per bar }
  BarDia: array [0 .. OrderLines + 8] of Integer;
  BarCnt: array [0 .. OrderLines + 8] of Integer;
  BarSeg: array [0 .. OrderLines + 8, 0 .. 11] of TPatternSeg;
  I, J, K, N, BarN, BestJ, BestGap, Gap, L, D, Src, Stride: Integer;
  Waste, Cuts: Integer;

  procedure SwapOrder(A, B: Integer);
  var
    T: Integer;
  begin
    T := Len[A]; Len[A] := Len[B]; Len[B] := T;
    T := Dia[A]; Dia[A] := Dia[B]; Dia[B] := T;
  end;

begin
  N := OrderLines;
  for I := 0 to N - 1 do
    begin
      Len[I] := FLens[I];
      Dia[I] := FDias[I];
    end;

  if (AMode = 4) or (AMode = 5) then
    begin
      for I := 1 to N - 1 do
        for J := N - 1 downto I do
          if Len[J] > Len[J - 1] then
            SwapOrder(J, J - 1);
    end;

  BarN := 0;
  for I := 0 to N - 1 do
    begin
      L := Len[I];
      D := Dia[I];

      if AMode = 2 then
        begin
          { one piece a bar, no thinking at all }
          BarUsed[BarN] := L;
          BarDia[BarN] := D;
          BarSeg[BarN, 0].Len := L;
          BarSeg[BarN, 0].Dia := D;
          BarCnt[BarN] := 1;
          Inc(BarN);
          Continue;
        end;

      if AMode = 1 then
        begin
          { next fit: keep cutting the bar in hand, open a new one when the piece
            no longer fits, and never look back at the bars already closed }
          if (BarN = 0) or (BarUsed[BarN - 1] + L > StockLen) then
            begin
              BarUsed[BarN] := 0;
              BarDia[BarN] := D;
              BarCnt[BarN] := 0;
              Inc(BarN);
            end;
          BestJ := BarN - 1;
          BarUsed[BestJ] := BarUsed[BestJ] + L;
          if BarCnt[BestJ] < 12 then
            begin
              BarSeg[BestJ, BarCnt[BestJ]].Len := L;
              BarSeg[BestJ, BarCnt[BestJ]].Dia := D;
            end;
          Inc(BarCnt[BestJ]);
          Continue;
        end;

      BestJ := -1;
      BestGap := MaxInt;
      for J := 0 to BarN - 1 do
        begin
          if (AMode = 5) and (BarDia[J] <> D) then Continue;
          Gap := StockLen - BarUsed[J] - L;
          if Gap < 0 then Continue;
          if (AMode = 3) or (AMode = 4) then
            begin
              if BarCnt[J] < 11 then
                begin
                  BestJ := J;
                  Break;                            { first fit }
                end;
            end
          else if Gap < BestGap then
            begin
              BestGap := Gap;
              BestJ := J;
            end;
        end;

      if BestJ < 0 then
        begin
          BestJ := BarN;
          BarUsed[BestJ] := 0;
          BarDia[BestJ] := D;
          BarCnt[BestJ] := 0;
          for K := 0 to 11 do
            BarSeg[BestJ, K].Len := 0;
          Inc(BarN);
        end;

      BarUsed[BestJ] := BarUsed[BestJ] + L;
      if BarCnt[BestJ] < 12 then
        begin
          BarSeg[BestJ, BarCnt[BestJ]].Len := L;
          BarSeg[BestJ, BarCnt[BestJ]].Dia := D;
        end;
      Inc(BarCnt[BestJ]);
    end;
  Waste := 0;
  Cuts := 0;
  for J := 0 to BarN - 1 do
    begin
      Waste := Waste + (StockLen - BarUsed[J]);
      if BarCnt[J] > 0 then
        Cuts := Cuts + BarCnt[J];      { one cut per piece, the last one is free }
    end;

  FMethods[AIndex].Bars := BarN;
  FMethods[AIndex].WasteDm := Waste;
  FMethods[AIndex].Cuts := Cuts;
  FMethods[AIndex].Cost := BarN * BarPrice + Cuts * CutPrice + Waste * ScrapPrice / 10;
  if FDemandDm > 0 then
    FMethods[AIndex].WastePct := Waste / Max(1, BarN * StockLen) * 100;

  if AKeepPattern then
    begin
      { sample across the whole batch instead of showing the first eight, which
        are all full bars of the same shape }
      FShowCount := Min(MaxShow, BarN);
      if FShowCount > 0 then
        begin
          Stride := BarN div FShowCount;
          if Stride < 1 then Stride := 1;
          for I := 0 to FShowCount - 1 do
            begin
              Src := I * Stride;
              if Src > BarN - 1 then Src := BarN - 1;
              FShow[I].Count := BarCnt[Src];
              FShow[I].Used := BarUsed[Src];
              FShow[I].Dia := BarDia[Src];
              for K := 0 to 11 do
                begin
                  FShow[I].Segs[K].Len := BarSeg[Src, K].Len;
                  FShow[I].Segs[K].Dia := BarSeg[Src, K].Dia;
                end;
            end;
        end;
    end;
end;

procedure TRebarScene.Prepare;
begin
  BuildOrder;

  FMethods[1].Key := 'R1';
  FMethods[1].Name := '按单切';
  FMethods[1].Note := '手里这根切到塞不下才换，换过的不回头';
  Pack(1, 1, False);

  FMethods[2].Key := 'R2';
  FMethods[2].Name := '一根一段';
  FMethods[2].Note := '每根原材只切一段，好数不好省';
  Pack(2, 2, False);

  FMethods[3].Key := 'R3';
  FMethods[3].Name := '第一适配';
  FMethods[3].Note := '照料单顺序，塞进第一根还有缝的';
  Pack(3, 3, False);

  FMethods[4].Key := 'R4';
  FMethods[4].Name := '长料优先';
  FMethods[4].Note := '按长度从长到短排，再第一根适配';
  Pack(4, 4, False);

  FMethods[5].Key := 'R5';
  FMethods[5].Name := '按直径分批';
  FMethods[5].Note := '12/16/20 各排各的，组内塞最紧的缝';
  Pack(5, 5, True);

  FBest := 1;
  if FMethods[2].Cost < FMethods[FBest].Cost then FBest := 2;
  if FMethods[3].Cost < FMethods[FBest].Cost then FBest := 3;
  if FMethods[4].Cost < FMethods[FBest].Cost then FBest := 4;
  if FMethods[5].Cost < FMethods[FBest].Cost then FBest := 5;

  Check;
end;

procedure TRebarScene.Check;

  procedure Expect(ACond: Boolean);
  begin
    if not ACond then
      Inc(FFails);
  end;

begin
  Expect(FDemandDm > 10000);
  Expect(FMethods[1].Bars > 0);
  Expect(FMethods[2].Bars = 200);
  Expect(FMethods[3].Bars < FMethods[1].Bars);
  Expect(FMethods[4].Bars <= FMethods[3].Bars);
  Expect(FMethods[5].Bars <= FMethods[4].Bars + 3);
  Expect(FMethods[3].WasteDm < FMethods[1].WasteDm);
  Expect(FMethods[4].Cost < FMethods[1].Cost);
  Expect(FMethods[2].WasteDm > FMethods[3].WasteDm);
  Expect(FMethods[5].WastePct < FMethods[1].WastePct);
  Expect(FMethods[1].WastePct < 30);
  Expect(FMethods[5].Cuts > 0);
  Expect(FMethods[FBest].Cost <= FMethods[1].Cost);
  Expect(FShowCount > 0);
  Expect(FShow[0].Used <= StockLen);
  Expect(FShow[0].Count > 0);
end;

function TRebarScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMethods[AIndex];
end;

function TRebarScene.Pattern(AIndex: Integer): TBarPattern;
begin
  Result := FShow[AIndex];
end;

function TRebarScene.Report: string;
var
  I: Integer;
  L: TStringList;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add(Format('372 rebar nesting, %d lines, stock %d dm, demand %d dm',
      [OrderLines, StockLen, FDemandDm]));
    L.Add(Format('CHECKS=16 PASS=%d FAIL=%d', [16 - FFails, FFails]));
    for I := 1 to 5 do
      begin
        { the source passed the open array across a line break, which FPC does
          not read as one call (3026); the argument list is built first }
        S := Format('%s %s | bars %d | waste %d dm (%.1f%%) | cuts %d | cost %.0f',
          [FMethods[I].Key, FMethods[I].Name, FMethods[I].Bars,
           FMethods[I].WasteDm, FMethods[I].WastePct, FMethods[I].Cuts,
           FMethods[I].Cost]);
        L.Add(S);
      end;
    L.Add(Format('best=%d demand=%d', [FBest, FDemandDm]));
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TRebarScene.SelfTest: string;
begin
  Result := Report;
end;

end.
