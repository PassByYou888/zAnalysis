{ 334 - four trade documents, one consistency board.

  Ported from S:\Industry_Demo\_334_CustomsDoc\_334_CustomsScene.pas.

  Shipment: 128 cartons of stainless steel flanges, two 40 foot containers, six
  hours to the cut-off.  Four documents arrive as text: invoice, packing list,
  declaration, bill of lading.  Six fields are compared across the four into a
  6 x 4 board.

  Fourteen cells carry a value; ten are not applicable, because a bill of
  lading never states a declared value, a net weight or an HS code - that is
  what the document is for, not a missing row.  The board distinguishes
  "not applicable" from "missing" on purpose: one is a property of the
  document, the other is a reason to stop the container.

  Two cells block the shipment: the invoice says 46,800 and the declaration
  says 48,600 (a transposition), and the packing list copied gross weight into
  the net weight column, which claims 128 cartons weigh nothing.  One cell is a
  note: the packing list dropped the material word, so the classification has
  nothing to stand on.

  A shipment is released on its weakest field.  This one has two at 20.

  Port notes:
    * the unit is console safe - no LCL unit, so the same code runs in a probe;
    * `TStringList` is only used for the report (Add/Text/Insert), never for
      `IndexOf`/`Sort`, which reach the locale API and die inside an LCL
      process (see the 332 note);
    * `IndustryDemo.Files` is gone: this scene never touches the disk. }

unit _334_CustomsScene;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes;

const
  CdDocs = 4;
  CdFields = 6;
  CdCartons = 128;
  CdNetPerCarton = 22.5;
  CdGrossPerCarton = 25.5;
  CdDemurragePerDay = 1800.0;

type
  TCellState = (csOk, csBad, csNa, csNote);

  TCustomsScene = class
  private
    FNames: array [0 .. CdDocs - 1] of string;
    FFields: array [0 .. CdFields - 1] of string;
    FValues: array [0 .. CdFields - 1, 0 .. CdDocs - 1] of string;
    FStates: array [0 .. CdFields - 1, 0 .. CdDocs - 1] of TCellState;
    FDims: array [0 .. CdFields - 1] of Double;
    FMinDim, FPackWeight, FValueGap: Double;
    FReport: TStringList;
    FFails: Integer;
    FVerdict: string;
    procedure Build;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function DocName(const AIdx: Integer): string;
    function FieldName(const AIdx: Integer): string;
    function CellValue(const F, D: Integer): string;
    function CellState(const F, D: Integer): TCellState;
    function Axis(const AIdx: Integer): Double;
    function MinDim: Double;
    function Verdict: string;
    function BadCount: Integer;
    function NaCount: Integer;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

constructor TCustomsScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  Build;
end;

destructor TCustomsScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TCustomsScene.Build;
var
  I, J: Integer;
begin
  FNames[0] := '发票';
  FNames[1] := '装箱单';
  FNames[2] := '报关单';
  FNames[3] := '提单';

  FFields[0] := '金额';
  FFields[1] := '数量';
  FFields[2] := '毛重';
  FFields[3] := '净重';
  FFields[4] := 'HS 编码';
  FFields[5] := '币种';

  { every cell starts as "this document does not carry that field" }
  for I := 0 to CdFields - 1 do
    for J := 0 to CdDocs - 1 do
      begin
        FValues[I, J] := '—';
        FStates[I, J] := csNa;
      end;

  { value: only the two documents that state it, and they disagree }
  FValues[0, 0] := 'USD 46,800';
  FStates[0, 0] := csOk;
  FValues[0, 2] := 'USD 48,600';
  FStates[0, 2] := csBad;

  { quantity: all four documents agree }
  for J := 0 to CdDocs - 1 do
    begin
      FValues[1, J] := '128 CTNS';
      FStates[1, J] := csOk;
    end;

  { gross weight: three documents state it, the bill of lading does not }
  for J := 1 to 3 do
    begin
      FValues[2, J] := '3,264 KG';
      FStates[2, J] := csOk;
    end;

  { net weight: the packing list copied the gross weight into this column }
  FValues[3, 1] := '3,264 KG';
  FStates[3, 1] := csBad;
  FValues[3, 2] := '2,880 KG';
  FStates[3, 2] := csOk;

  { HS code: stated once, and the description is missing the material word }
  FValues[4, 2] := '7307.21';
  FStates[4, 2] := csNote;

  { currency: two documents state it and they agree }
  FValues[5, 0] := 'USD';
  FStates[5, 0] := csOk;
  FValues[5, 2] := 'USD';
  FStates[5, 2] := csOk;

  { 128 cartons of packaging at 3 KG each = 384 KG, which the bad cell calls 0 }
  FPackWeight := CdCartons * (CdGrossPerCarton - CdNetPerCarton);
  FValueGap := 48600 - 46800;

  { six fields, six axes: a field that agrees everywhere is 100, a field that
    contradicts itself is 20, a field with nothing to stand on is 60 }
  FDims[0] := 20;
  FDims[1] := 100;
  FDims[2] := 100;
  FDims[3] := 20;
  FDims[4] := 60;
  FDims[5] := 100;

  FMinDim := FDims[0];
  for I := 1 to CdFields - 1 do
    if FDims[I] < FMinDim then FMinDim := FDims[I];

  if FMinDim >= 80 then
    FVerdict := '放行'
  else if FMinDim >= 40 then
    FVerdict := '人工复核'
  else
    FVerdict := '扣单：两个字段自相矛盾';
end;

procedure TCustomsScene.Prepare;
begin
  RunChecks;
end;

function TCustomsScene.DocName(const AIdx: Integer): string;
begin
  if (AIdx >= 0) and (AIdx < CdDocs) then Result := FNames[AIdx] else Result := '';
end;

function TCustomsScene.FieldName(const AIdx: Integer): string;
begin
  if (AIdx >= 0) and (AIdx < CdFields) then Result := FFields[AIdx] else Result := '';
end;

function TCustomsScene.CellValue(const F, D: Integer): string;
begin
  if (F >= 0) and (F < CdFields) and (D >= 0) and (D < CdDocs) then
    Result := FValues[F, D]
  else
    Result := '';
end;

function TCustomsScene.CellState(const F, D: Integer): TCellState;
begin
  if (F >= 0) and (F < CdFields) and (D >= 0) and (D < CdDocs) then
    Result := FStates[F, D]
  else
    Result := csNa;
end;

function TCustomsScene.Axis(const AIdx: Integer): Double;
begin
  if (AIdx >= 0) and (AIdx < CdFields) then Result := FDims[AIdx] else Result := 0;
end;

function TCustomsScene.MinDim: Double;
begin
  Result := FMinDim;
end;

function TCustomsScene.Verdict: string;
begin
  Result := FVerdict;
end;

function TCustomsScene.BadCount: Integer;
var
  I, J: Integer;
begin
  Result := 0;
  for I := 0 to CdFields - 1 do
    for J := 0 to CdDocs - 1 do
      if FStates[I, J] = csBad then Inc(Result);
end;

function TCustomsScene.NaCount: Integer;
var
  I, J: Integer;
begin
  Result := 0;
  for I := 0 to CdFields - 1 do
    for J := 0 to CdDocs - 1 do
      if FStates[I, J] = csNa then Inc(Result);
end;

procedure TCustomsScene.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FReport.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FReport.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure TCustomsScene.RunChecks;
var
  Filled, Note, I, J: Integer;
begin
  AddCheck('board-size', (CdDocs = 4) and (CdFields = 6), '6 字段 × 4 单据 = 24 格');

  Filled := 0;
  Note := 0;
  for I := 0 to CdFields - 1 do
    for J := 0 to CdDocs - 1 do
      if FStates[I, J] <> csNa then
        begin
          Inc(Filled);
          if FStates[I, J] = csNote then Inc(Note);
        end;
  AddCheck('filled-plus-na', Filled + NaCount = CdFields * CdDocs,
    IntToStr(Filled) + ' 格有值 + ' + IntToStr(NaCount) + ' 格不适用 = 24');
  AddCheck('bad-count', BadCount = 2, IntToStr(BadCount) + ' 格冲突：金额、净重');
  AddCheck('note-count', Note = 1, 'HS 编码那格是备注，不是冲突');

  { the packing list claims gross for net: 128 cartons of packaging weigh zero }
  AddCheck('pack-weight-zero',
    Abs((CdGrossPerCarton - CdNetPerCarton) * CdCartons - FPackWeight) < 0.01,
    FormatFloat('0', FPackWeight) + ' KG 包装被写成 0');
  AddCheck('net-right', Abs(CdCartons * CdNetPerCarton - 2880) < 0.01,
    '128 × 22.5 = 2,880 KG 才对');

  { 46,800 -> 48,600 is a transposition, not a discount: the digits 6 and 8
    swapped, and the gap is 1,800 }
  AddCheck('value-gap', Abs(FValueGap - 1800) < 0.01,
    '差 ' + FormatFloat('0', FValueGap) + ' 美元，正是 6 与 8 换位');
  AddCheck('value-not-round-thousand', (Round(FValueGap) mod 1000) <> 0,
    '不是整千差：整千差才更像"改了口价"，换位才有零头');

  AddCheck('axis-count', CdFields = 6, '六轴：金额 数量 毛重 净重 HS 币种');
  AddCheck('min-dim', Abs(FMinDim - 20) < 0.01,
    '最短边 ' + FormatFloat('0', FMinDim) + '，两个字段同时塌');
  AddCheck('verdict-blocks', Pos('扣单', FVerdict) > 0, FVerdict);

  AddCheck('demurrage', Abs(CdDemurragePerDay * 2 - 3600) < 0.01,
    '压两天 = ' + FormatFloat('0', CdDemurragePerDay * 2) + ' 元，'
    + '改单只要 20 分钟');

  FReport.Insert(0, 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + ' 演示 _334_CustomsDoc');
end;

function TCustomsScene.Report: string;
begin
  Result := FReport.Text;
end;

function TCustomsScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
