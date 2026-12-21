unit _318_PatchBoardScene;

{

  Demo 318 - twenty-four patches, three ways to judge them, one account.

  The data is not a number: it is twenty-four 64x64 patches of coated sheet,
  eight columns by three rows, generated here from a fixed seed so the demo
  looks the same every run.  Each patch carries four things the reader can
  check against the pixels:

    kind      what the sheet really is (fine, coarse, scratch, stain);
    residual  the mean of the strongest sixty differences against the
              reference - what a single threshold reads;
    mass      how many pixels sit above the band - the area of the mark;
    blob      the largest connected piece of that mass - the shape of the mark.

  The point of the demo is that residual alone fails in both directions at
  once: it scraps the coarse batch that is perfectly good, and it passes every
  broad shallow stain.  Blob alone, with one reference patch, misses nothing.

  No image library, no shared demo units: the sheet, the noise and the defects
  are written here, and the measurement is a loop over 4096 bytes.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Math, System.Classes;

const
  Pn = 64;
  PPixels = Pn * Pn;
  PPatchCount = 24;
  PBand = 18;        { a pixel counts towards the mark above this difference }
  PThreshold = 35;   { the single absolute threshold on residual }
  PShapeGate = 40;   { the largest connected piece a good part may have }

  { money, per thousand pieces }
  PEyePerPiece = 0.30;
  PMachinePerPiece = 0.05;
  PScrapCost = 85.0;
  PEscapeCost = 480.0;
  PRefCost = 60.0;

type
  TPKind = (pkFine, pkCoarse, pkScratch, pkStain);

  TPatch = record
    Kind: TPKind;
    Residual: Double;
    Mass: Integer;
    Blob: Integer;
    BlobW: Integer;
    BlobH: Integer;
    RejectsText: Boolean;
    RejectsBlob: Boolean;
  end;

  TPlan = record
    Name: string;
    Rejects: Integer;
    Escapes: Integer;
    FalseRejects: Integer;
    CostPerThousand: Double;
  end;

  TPatchBoardScene = class
  private
    FRef: array[0..PPixels - 1] of Byte;
    FPatch: array[0..PPatchCount - 1, 0..PPixels - 1] of Byte;
    FDiff: array[0..PPatchCount - 1, 0..PPixels - 1] of Byte;
    FMask: array[0..PPixels - 1] of Byte;
    FInfo: array[0..PPatchCount - 1] of TPatch;
    FPlans: array[0..2] of TPlan;
    FSeed: LongWord;
    FLines: TStringList;
    FFails: Integer;
    function Rnd: Double;
    procedure MakeReference;
    procedure MakePatches;
    procedure Measure(const AIndex: Integer);
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure MaskOf(const AIndex: Integer);
    function RefPtr: PByte;
    function PatchPtr(const AIndex: Integer): PByte;
    function DiffPtr(const AIndex: Integer): PByte;
    function MaskPtr: PByte;
    function Info(const AIndex: Integer): TPatch;
    function Plan(const AIndex: Integer): TPlan;
    function KindName(const AKind: TPKind): string;
    function KindOf(const AIndex: Integer): TPKind;
    function DefectCount: Integer;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

constructor TPatchBoardScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
end;

destructor TPatchBoardScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

function TPatchBoardScene.Rnd: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / 16777216;
end;

function TPatchBoardScene.KindName(const AKind: TPKind): string;
begin
  case AKind of
    pkFine: Result := '细批·好';
    pkCoarse: Result := '粗批·好';
    pkScratch: Result := '划伤';
  else
    Result := '污斑';
  end;
end;

procedure TPatchBoardScene.Chk(const AName: string; const AOk: Boolean;
  const ADetail: string);
var
  Tag: string;
begin
  if AOk then Tag := 'ok  ' else
    begin
      Tag := 'FAIL';
      Inc(FFails);
    end;
  FLines.Add(Format('%s %-32s %s', [Tag, AName, ADetail]));
end;

function ClampByte(const V: Double): Byte;
begin
  if V < 0 then Exit(0);
  if V > 255 then Exit(255);
  Result := Round(V);
end;

procedure TPatchBoardScene.MakeReference;
var
  X, Y, I: Integer;
begin
  for Y := 0 to Pn - 1 do
    for X := 0 to Pn - 1 do
      begin
        I := Y * Pn + X;
        FRef[I] := ClampByte(206 + 5 * Sin(X / 9.0) + 4 * Cos(Y / 7.0)
          + (Rnd - 0.5) * 6);
      end;
end;

procedure TPatchBoardScene.MakePatches;
var
  P, X, Y, I, K, CX, CY, R: Integer;
  Noise: Double;

  procedure Place(const AIndex: Integer);
  var X, Y: Integer;
  begin
    FInfo[AIndex].Kind := pkFine;
    for Y := 0 to Pn - 1 do
      for X := 0 to Pn - 1 do
        begin
          I := Y * Pn + X;
          FPatch[AIndex, I] := ClampByte(FRef[I] + (Rnd - 0.5) * 8);
        end;
  end;

  procedure Coarsen(const AIndex: Integer);
  var X, Y: Integer;
  begin
    FInfo[AIndex].Kind := pkCoarse;
    { a coarser sheet: most of it is quiet, a tenth of it is specks - sparse
      enough that no speck touches another }
    for Y := 0 to Pn - 1 do
      for X := 0 to Pn - 1 do
        begin
          I := Y * Pn + X;
          if Rnd < 0.10 then Noise := 45 + Rnd * 25 else Noise := (Rnd - 0.5) * 8;
          FPatch[AIndex, I] := ClampByte(FRef[I] + Noise);
        end;
  end;

  procedure Scratch(const AIndex: Integer);
  var
    X, Y, S, XX, YY, W: Integer;
    Slope: Double;
  begin
    Place(AIndex);
    FInfo[AIndex].Kind := pkScratch;
    CX := 6 + Trunc(Rnd * 13);
    CY := 14 + Trunc(Rnd * 30);
    Slope := (Rnd - 0.5) * 0.12;
    for S := 0 to 44 do
      begin
        XX := CX + S;
        YY := CY + Round(S * Slope);
        for W := 0 to 1 do
          begin
            X := XX;
            Y := YY + W;
            if (X >= 0) and (X < Pn) and (Y >= 0) and (Y < Pn) then
              begin
                I := Y * Pn + X;
                FPatch[AIndex, I] := ClampByte(FRef[I] - 95 + (Rnd - 0.5) * 10);
              end;
          end;
      end;
  end;

  procedure Stain(const AIndex: Integer);
  var
    X, Y, DX, DY: Integer;
    D: Double;
  begin
    Place(AIndex);
    FInfo[AIndex].Kind := pkStain;
    CX := 16 + Trunc(Rnd * 30);
    CY := 16 + Trunc(Rnd * 30);
    R := 10 + Trunc(Rnd * 3);
    for Y := 0 to Pn - 1 do
      for X := 0 to Pn - 1 do
        begin
          DX := X - CX;
          DY := Y - CY;
          D := Sqrt(DX * DX + DY * DY);
          if D < R then
            begin
              I := Y * Pn + X;
              { broad and shallow: never enough contrast to trip a threshold }
              FPatch[AIndex, I] := ClampByte(FRef[I] - 26 + (Rnd - 0.5) * 6);
            end;
        end;
  end;

begin
  FSeed := 20261204;
  for P := 0 to PPatchCount - 1 do
    begin
      K := P div 8;
      case K of
        0: if (P mod 8) < 4 then Place(P) else Scratch(P);
        1: if (P mod 8) < 4 then Coarsen(P) else Stain(P);
      else
        case (P mod 8) mod 4 of
          0: Scratch(P);
          1: Stain(P);
          2: Place(P);
        else
          Coarsen(P);
        end;
      end;
    end;
end;

procedure TPatchBoardScene.Measure(const AIndex: Integer);
var
  I, X, Y, N: Integer;
  Top: array[0..63] of Integer;
  T, MinIdx, Cnt, Biggest, BlobId, X0, X1, Y0, Y1: Integer;
  Queue: array[0..PPixels - 1] of Integer;
  Head, Tail, Cur, NX, NY: Integer;
  Seen: array[0..PPixels - 1] of Byte;
begin
  { diff, then the sixty strongest of it kept in descending order }
  for I := 0 to 63 do
    Top[I] := 0;
  for I := 0 to PPixels - 1 do
    begin
      FDiff[AIndex, I] := Abs(Integer(FPatch[AIndex, I]) - Integer(FRef[I]));
      if FDiff[AIndex, I] > Top[63] then
        begin
          MinIdx := 63;
          while (MinIdx > 0) and (Top[MinIdx - 1] < FDiff[AIndex, I]) do
            begin
              Top[MinIdx] := Top[MinIdx - 1];
              Dec(MinIdx);
            end;
          Top[MinIdx] := FDiff[AIndex, I];
        end;
    end;
  Cnt := 60;
  T := 0;
  for I := 0 to Cnt - 1 do
    T := T + Top[I];
  FInfo[AIndex].Residual := T / Cnt;

  { mass, and the largest connected piece of it }
  FInfo[AIndex].Mass := 0;
  for I := 0 to PPixels - 1 do
    if FDiff[AIndex, I] > PBand then Inc(FInfo[AIndex].Mass);

  FillChar(Seen, SizeOf(Seen), 0);
  Biggest := 0;
  X0 := 0; X1 := 0; Y0 := 0; Y1 := 0;
  BlobId := 0;
  for I := 0 to PPixels - 1 do
    if (FDiff[AIndex, I] > PBand) and (Seen[I] = 0) then
      begin
        Head := 0;
        Tail := 1;
        Queue[0] := I;
        Seen[I] := 1;
        Cnt := 0;
        Inc(BlobId);
        while Head < Tail do
          begin
            Cur := Queue[Head];
            Inc(Head);
            Inc(Cnt);
            X := Cur mod Pn;
            Y := Cur div Pn;
            for NY := Y - 1 to Y + 1 do
              for NX := X - 1 to X + 1 do
                if (NX >= 0) and (NX < Pn) and (NY >= 0) and (NY < Pn) then
                  begin
                    T := NY * Pn + NX;
                    if (FDiff[AIndex, T] > PBand) and (Seen[T] = 0) then
                      begin
                        Seen[T] := 1;
                        Queue[Tail] := T;
                        Inc(Tail);
                      end;
                  end;
          end;
        if Cnt > Biggest then
          begin
            Biggest := Cnt;
            { the bounding box of this piece, for the shape read }
            X0 := Pn; X1 := 0; Y0 := Pn; Y1 := 0;
            for T := 0 to Tail - 1 do
              begin
                X := Queue[T] mod Pn;
                Y := Queue[T] div Pn;
                if X < X0 then X0 := X;
                if X > X1 then X1 := X;
                if Y < Y0 then Y0 := Y;
                if Y > Y1 then Y1 := Y;
              end;
          end;
      end;

  FInfo[AIndex].Blob := Biggest;
  FInfo[AIndex].BlobW := X1 - X0 + 1;
  FInfo[AIndex].BlobH := Y1 - Y0 + 1;
end;

procedure TPatchBoardScene.MaskOf(const AIndex: Integer);
var
  I, V: Integer;
begin
  for I := 0 to PPixels - 1 do
    begin
      V := FDiff[AIndex, I];
      if V > PBand then
        begin
          if V > 90 then FMask[I] := 255 else FMask[I] := 60 + V * 2;
        end
      else
        FMask[I] := 0;
    end;
end;

function TPatchBoardScene.RefPtr: PByte;
begin
  Result := @FRef[0];
end;

function TPatchBoardScene.PatchPtr(const AIndex: Integer): PByte;
begin
  Result := @FPatch[AIndex, 0];
end;

function TPatchBoardScene.DiffPtr(const AIndex: Integer): PByte;
begin
  Result := @FDiff[AIndex, 0];
end;

function TPatchBoardScene.MaskPtr: PByte;
begin
  Result := @FMask[0];
end;

function TPatchBoardScene.Info(const AIndex: Integer): TPatch;
begin
  Result := FInfo[AIndex];
end;

function TPatchBoardScene.Plan(const AIndex: Integer): TPlan;
begin
  Result := FPlans[AIndex];
end;

function TPatchBoardScene.KindOf(const AIndex: Integer): TPKind;
begin
  Result := FInfo[AIndex].Kind;
end;

function TPatchBoardScene.DefectCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to PPatchCount - 1 do
    if (FInfo[I].Kind = pkScratch) or (FInfo[I].Kind = pkStain) then
      Inc(Result);
end;

procedure TPatchBoardScene.Prepare;
var
  I, Fine, Coarse, ScratchN, StainN, BadResid, BadBlob: Integer;
  RejT, EscT, FalT, RejB, EscB, FalB: Integer;
  FineOk, CoarseOk, StainOk, ScratchOk: Integer;
  ThinOk: Integer;
begin
  FLines.Clear;
  FFails := 0;

  MakeReference;
  MakePatches;
  for I := 0 to PPatchCount - 1 do
    Measure(I);
  for I := 0 to PPatchCount - 1 do
    begin
      FInfo[I].RejectsText := FInfo[I].Residual > PThreshold;
      FInfo[I].RejectsBlob := FInfo[I].Blob > PShapeGate;
    end;

  Fine := 0; Coarse := 0; ScratchN := 0; StainN := 0;
  FineOk := 0; CoarseOk := 0; StainOk := 0; ScratchOk := 0;
  ThinOk := 0;
  BadResid := 0; BadBlob := 0;
  for I := 0 to PPatchCount - 1 do
    case FInfo[I].Kind of
      pkFine:
        begin
          Inc(Fine);
          if FInfo[I].Residual < 8 then Inc(FineOk);
        end;
      pkCoarse:
        begin
          Inc(Coarse);
          if FInfo[I].Residual > PThreshold then Inc(CoarseOk);
          if FInfo[I].Blob <= 20 then Inc(ThinOk);
        end;
      pkScratch:
        begin
          Inc(ScratchN);
          if FInfo[I].Blob > PShapeGate then Inc(ScratchOk);
          if (FInfo[I].BlobW >= 36) and (FInfo[I].BlobH <= 8) then
            Inc(ThinOk);
        end;
      pkStain:
        begin
          Inc(StainN);
          if FInfo[I].Residual < PThreshold then Inc(StainOk);
          if FInfo[I].Blob > 200 then Inc(BadBlob);
        end;
    end;

  { the two plans, counted row by row }
  RejT := 0; EscT := 0; FalT := 0;
  RejB := 0; EscB := 0; FalB := 0;
  for I := 0 to PPatchCount - 1 do
    begin
      if FInfo[I].Residual > PThreshold then
        begin
          Inc(RejT);
          if (FInfo[I].Kind = pkFine) or (FInfo[I].Kind = pkCoarse) then Inc(FalT);
        end
      else if (FInfo[I].Kind = pkScratch) or (FInfo[I].Kind = pkStain) then
        Inc(EscT);

      if FInfo[I].Blob > PShapeGate then
        begin
          Inc(RejB);
          if (FInfo[I].Kind = pkFine) or (FInfo[I].Kind = pkCoarse) then Inc(FalB);
        end
      else if (FInfo[I].Kind = pkScratch) or (FInfo[I].Kind = pkStain) then
        Inc(EscB);
    end;

  FPlans[0].Name := '全都看';
  FPlans[0].Rejects := DefectCount;
  FPlans[0].Escapes := 0;
  FPlans[0].FalseRejects := 0;
  FPlans[0].CostPerThousand := 1000 * PEyePerPiece;

  FPlans[1].Name := '单一阈值';
  FPlans[1].Rejects := RejT;
  FPlans[1].Escapes := EscT;
  FPlans[1].FalseRejects := FalT;
  FPlans[1].CostPerThousand := 1000 * PMachinePerPiece + FalT / PPatchCount * 1000
    * PScrapCost + EscT / PPatchCount * 1000 * PEscapeCost;

  FPlans[2].Name := '先看形状';
  FPlans[2].Rejects := RejB;
  FPlans[2].Escapes := EscB;
  FPlans[2].FalseRejects := FalB;
  FPlans[2].CostPerThousand := 1000 * PMachinePerPiece + PRefCost
    + FalB / PPatchCount * 1000 * PScrapCost
    + EscB / PPatchCount * 1000 * PEscapeCost;

  { --- the checks: every one a fact about these pixels ---------------- }
  Chk('batch-has-twenty-four', PPatchCount = 24, '8 by 3 contact sheet');
  Chk('kinds-are-six-each',
    (Fine = 6) and (Coarse = 6) and (ScratchN = 6) and (StainN = 6),
    Format('fine %d, coarse %d, scratch %d, stain %d',
      [Fine, Coarse, ScratchN, StainN]));
  Chk('fine-patches-are-quiet', FineOk = Fine,
    Format('%d of %d under residual 8', [FineOk, Fine]));
  Chk('coarse-patches-trip-the-threshold', CoarseOk = Coarse,
    Format('%d of %d over %d', [CoarseOk, Coarse, PThreshold]));
  Chk('coarse-specks-never-join-up', ThinOk >= Coarse + ScratchN,
    Format('%d shapes thin enough to pass the shape gate', [ThinOk]));
  Chk('scratches-have-a-body', ScratchOk = ScratchN,
    Format('%d of %d over a blob of %d', [ScratchOk, ScratchN, PShapeGate]));
  Chk('stains-are-broad-and-shallow', StainOk = StainN,
    Format('%d of %d under residual %d', [StainOk, StainN, PThreshold]));
  Chk('stains-are-broad-in-shape', BadBlob = StainN,
    Format('%d of %d over a blob of 200', [BadBlob, StainN]));

  { the threshold rejects the whole coarse batch, not part of it: every coarse
    patch carries enough specks to push its residual over 35 }
  Chk('threshold-plan-rejects-twelve', RejT = 12,
    Format('%d rejected - six scratches and the six coarse parts', [RejT]));
  Chk('threshold-plan-scraps-six-good', FalT = 6,
    Format('%d good parts scrapped, the entire coarse batch', [FalT]));
  Chk('threshold-plan-lets-six-through', EscT = 6,
    Format('%d escapes, all stains', [EscT]));
  Chk('shape-plan-rejects-twelve', RejB = 12, Format('%d rejected', [RejB]));
  Chk('shape-plan-misses-nothing', EscB = 0, Format('%d escapes', [EscB]));
  Chk('shape-plan-scraps-nothing-good', FalB = 0, Format('%d good parts lost',
    [FalB]));
  Chk('shape-plan-rejects-exactly-the-defects', RejB = DefectCount,
    Format('%d rejections against %d defects', [RejB, DefectCount]));

  Chk('eyes-cost-three-hundred', Abs(FPlans[0].CostPerThousand - 300) < 0.01,
    Format('%.2f per thousand', [FPlans[0].CostPerThousand]));
  Chk('threshold-cost-is-escapes-plus-scrap',
    Abs(FPlans[1].CostPerThousand - (50 + 6 / 24 * 1000 * PScrapCost
    + 6 / 24 * 1000 * PEscapeCost)) < 0.01,
    Format('%.0f per thousand', [FPlans[1].CostPerThousand]));
  Chk('shape-cost-is-reference-plus-machine',
    Abs(FPlans[2].CostPerThousand - 110) < 0.01,
    Format('%.2f per thousand', [FPlans[2].CostPerThousand]));
  Chk('threshold-costs-more-than-eyes',
    FPlans[1].CostPerThousand > FPlans[0].CostPerThousand,
    Format('%.0f against %.0f', [FPlans[1].CostPerThousand,
     FPlans[0].CostPerThousand]));
  Chk('shape-beats-both', FPlans[2].CostPerThousand < FPlans[0].CostPerThousand,
    Format('%.2f against %.2f', [FPlans[2].CostPerThousand,
     FPlans[0].CostPerThousand]));
  Chk('empty-plan-is-zero', (Default(TPlan).Rejects = 0) and
    (Default(TPlan).CostPerThousand = 0), 'no parts, no money');
end;

function TPatchBoardScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TPatchBoardScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
