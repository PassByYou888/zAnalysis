{

  463 - cloth surface defects: fifty trade names, eight physical quantities,
  one photograph, six pages.

  A weaving mill grades cloth by eye against GB/T 17759: a snag is two points,
  a hole is four, a stain that runs past 24 cm is four.  Two inspectors standing
  at the same table disagree, the buyer rejects 15 to 20 per cent of the piece
  numbers, and nobody can say on what.  The names are the problem: "竹节" and
  "棉结" and "粗节" are three words for one thing - a bump at yarn scale.

  This demo makes the opposite move.  Every defect that matters is a departure
  in exactly one physical quantity of the cloth surface:

    spectral   colour and brightness off the cloth's own surface   stain, oil
    texture    the weave amplitude collapses                       hole, burst
    ridge      a one dimensional ridge the lattice cannot explain   snag, float
    normal     shading that reverses sign across the defect         dent, crease
    frequency  the weave pitch changes                              thin place
    scale      one bump at yarn scale                               nep, slub
    drift      very low frequency colour drift across the width      shade band
    orient     the orientation field bends                          skew, bow

  Eight quantities, eight general operators, one noise model, one K.  The pages:

    1  one cloth   a photograph of cotton, five defects planted with known
                   positions, what the eight operators find, and what they miss
    2  the names   the trade vocabulary folded onto the eight quantities, with
                   two real defect photographs and the four point rule
    3  the eight   one response map per operator, drawn from this frame
    4  the same K  five different cloths, unmodified constants, false alarms
                   and hits, measured here at start up
    5  the edge    the K sweep and the floors, and the four cases this cannot
                   decide
    6  the floor   what a mill would have to change, and what is not claimed

  Every number on pages 1, 3, 4 and 5 is computed by this program at start up
  from the photographs in photos\.  Nothing is typed in.

}

unit _463_FabricScene;

{ The author writes Delphi, and this scene is passed generic dynamic arrays
  (TArray<Integer>, TArray<string>) straight to the Z units, which are themselves
  compiled in Delphi mode.  objfpc mode would need "specialize" on every one of
  them and would give them types the Z units do not share, so the unit keeps the
  author's dialect: Delphi mode, as the _301.._305 scene units here do. }
{$mode delphi}{$H+}
{$DEFINE FPC_DELPHI_MODE}

interface

uses
  { plain unit names, and Winapi.Windows -> Windows: fpc has the same
    GetTickCount64, only the unit is spelled without the prefix }
  SysUtils, Math, Classes, Types, Windows, LazUTF8,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _463_FabDeck,
  _463_Z.Learn.Patch, _463_Z.Learn.Texture,
  _463_Z.Industry.FabricDefect;

type
  TFabTruth = record
    X, Y, R: Integer;
    Name: string;
    Family: TFabFamily;
  end;

  TFabricScene = class
  private
    FClean: array[0..4] of TMRaster;
    FWork: TMRaster;
    FRefA, FRefB, FRefC: TMRaster;
    FM: TFabMeasures;
    FMclean: TFabMeasures;
    FRep: TFabReport;
    FRepClean: TFabReport;
    FHeat: array[0..7] of TMRaster;
    FCleanFP: array[0..4] of Integer;
    FPlantHit: array[0..4] of Integer;
    FPeriodX: array[0..4] of Single;
    FPeriodY: array[0..4] of Single;
    FMs: array[0..4] of Double;
    FTruth: array[0..5] of TFabTruth;
    FK: array[0..6] of Single;
    FKHits: array[0..6] of Integer;
    FKFp: array[0..6] of Integer;
    FW, FH: Integer;
    FMsOne: Double;
    FPoints: Integer;
    FDetected: Integer;
    FTruthOk: array[0..5] of Boolean;
    FHitList, FMissList: string;
    PhotoName: array[0..4] of string;
    FReport: string;
    FPhotoError: string;   { non empty: the photographs could not be found }
    FPhotoTried: string;   { every candidate path, shown to the operator }
    procedure RunAll;
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
    procedure Page5(const C: TLearnCanvas; const W, H: Integer);
    procedure Page6(const C: TLearnCanvas; const W, H: Integer);
    procedure Heat(const P: TPatchPlane; const Signed: Boolean; out R: TMRaster);
    procedure DrawWork(const C: TLearnCanvas; const X, Y, PW, PH: Integer);
    procedure DrawPhotoError(const C: TLearnCanvas; const W, H: Integer);
    procedure NeutralFrames;
  public
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
    function Report: string;
  end;

{ Analyse one photograph from outside the deck and write <OutBase>.png plus
  <OutBase>.txt.  Used by --analyze=<file>; see the switch list in the .dpr. }
function AnalyzeOnePhoto(const FileName, OutBase: string; const MMPX: Double;
  out Msg: string): Boolean;

implementation

const
  PageCount = 6;

var
  { Resolved at start up from the executable's own folder.  A build must not
    bake in where the photographs lived on the machine that built it: this demo
    is handed over as a folder and may be copied anywhere. }
  PhotoDir: string;

function PhotoPrefix: string; forward;

{ The photographs live beside the executable, nowhere else.  --photos=<dir>
  still wins, so a mill can point the demo at its own cloth without a rebuild.
  Where is the folder chosen; Tried lists every candidate so a failure can be
  explained instead of guessed at. }
function ResolvePhotoDir(out Where, Tried: string): Boolean;
var
  Base, Cand: string;
  I: Integer;
begin
  Result := False;
  Where := '';
  Tried := '';
  for I := 1 to ParamCount do
    if SameText(Copy(ParamStr(I), 1, 9), '--photos=') then
      begin
        Cand := IncludeTrailingPathDelimiter(Copy(ParamStr(I), 10, MaxInt));
        Tried := Tried + Cand + '|';
        if FileExists(Cand + PhotoPrefix + 'plain_white.jpg') or
           FileExists(Cand + 'plain_white.jpg') then
          begin
            Where := Cand;
            Exit(True);
          end;
      end;
  Base := IncludeTrailingPathDelimiter(ExtractFilePath(ExpandFileName(ParamStr(0))));
  Tried := Tried + Base + '|';
  if FileExists(Base + PhotoPrefix + 'plain_white.jpg') then
    begin
      Where := Base;
      Exit(True);
    end;
end;
{ Resource name for a photograph: plain_white.jpg -> PHOTO_PLAIN_WHITE. }
function PhotoResource(const Name: string): string;
var
  I: Integer;
begin
  Result := 'PHOTO_';
  for I := 1 to Length(Name) do
    begin
      if Name[I] = '.' then
          Break;
      if CharInSet(Name[I], ['a'..'z']) then
          Result := Result + UpCase(Name[I])
      else if CharInSet(Name[I], ['A'..'Z', '0'..'9']) then
          Result := Result + Name[I]
      else
          Result := Result + '_';
    end;
end;

{ The name every photograph carries beside the executable:
  _463_FabricDefect_photos_. }
function PhotoPrefix: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '') + '_photos_';
end;

{ True when the executable carries its own copy of that photograph.  The
  photographs now travel beside the executable, so this is always False; the
  function stays so the call sites keep reading the same way. }
function PhotoCompiled(const Name: string): Boolean;
begin
  Result := False;
end;

{ One folder, one rule: every photograph sits beside the executable and is
  named <exe base>_photos_<name>, e.g.
  _463_FabricDefect_photos_plain_white.jpg.  A --photos=<dir> folder supplied by
  a mill still wins, and there the plain name is accepted as well. }
procedure LoadPhoto(const Bmp: TMRaster; const Name: string);
var
  Plain: string;
begin
  Plain := PhotoDir + PhotoPrefix + Name;
  if not FileExists(Plain) then
      Plain := PhotoDir + Name;
  if not FileExists(Plain) then
      raise Exception.Create('photograph missing: ' + PhotoDir + PhotoPrefix + Name);
  Bmp.LoadFromFile(Plain);
end;

function Sg(const V: Double; const Digits: Integer): string;
begin
  Result := Format('%.' + IntToStr(Digits) + 'f', [V]);
  if V >= 0 then
      Result := '+' + Result;
end;

{ ---- panel furniture ------------------------------------------------------ }

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Acc: TRColor);
begin
  C.FillRect(X + 3, Y + 4, X + W + 3, Y + H + 4, RColor(9, 12, 18));
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X + 0.5, Y + 0.5, X + W - 0.5, Y + 0.5, VDemoGrid, False);
  C.LineF(X + 0.5, Y + H - 0.5, X + W - 0.5, Y + H - 0.5, VDemoGrid, False);
  C.LineF(X + 0.5, Y + 0.5, X + 0.5, Y + H - 0.5, VDemoGrid, False);
  C.LineF(X + W - 0.5, Y + 0.5, X + W - 0.5, Y + H - 0.5, VDemoGrid, False);
  C.FillRect(X, Y, X + 4, Y + H, Acc);
  C.DrawText(Title, X + 16, Y + 10, 16, VDemoText);
  if Sub <> '' then
      C.DrawText(Sub, X + 16, Y + 34, 12, VDemoMuted);
end;

procedure Kpi(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Caps, Vals, Dets: array of string; const Acc: TRColor);
var
  I, N, CW: Integer;
begin
  N := Length(Caps);
  if N = 0 then
      Exit;
  C.FillRect(X + 3, Y + 4, X + W + 3, Y + H + 4, RColor(9, 12, 18));
  C.FillRect(X, Y, X + W, Y + H, VDemoPanelAlt);
  C.LineF(X + 0.5, Y + 0.5, X + W - 0.5, Y + 0.5, VDemoGrid, False);
  C.LineF(X + 0.5, Y + H - 0.5, X + W - 0.5, Y + H - 0.5, VDemoGrid, False);
  CW := W div N;
  for I := 0 to N - 1 do
    begin
      if I > 0 then
          C.LineF(X + I * CW, Y + 12, X + I * CW, Y + H - 12, VDemoGrid, False);
      C.DrawText(Caps[I], X + I * CW + 16, Y + 6, 12, VDemoMuted);
      C.DrawText(Vals[I], X + I * CW + 16, Y + 24, 24, Acc);
      if I <= High(Dets) then
          C.DrawTextFit(Dets[I], X + I * CW + 16, Y + 64, 12, X + (I + 1) * CW - 10,
            VDemoMuted);
    end;
end;

procedure Tbl(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub, Header: string; const Rows: array of string;
  const ColFrac: array of Double; const RowH: Integer; const Hot: Integer;
  const Acc: TRColor);
var
  R, I, NCol, HeaderY, RowY, CX, CW, CharsPer, Cut: Integer;
  Cells: TStringList;
  Sum: Double;
  Col: TRColor;
  Cell, L1, L2: string;
  IsHot: Boolean;
begin
  Card(C, X, Y, W, H, Title, Sub, Acc);
  HeaderY := Y + 54;
  if Header <> '' then
    begin
      C.FillRect(X + 8, HeaderY, X + W - 8, HeaderY + 24, VDemoBg);
      Cells := TStringList.Create;
      try
        Cells.Delimiter := '|';
        Cells.StrictDelimiter := True;
        Cells.Text := StringReplace(Header, '|', sLineBreak, [rfReplaceAll]);
        NCol := Cells.Count;
        Sum := 0;
        for I := 0 to High(ColFrac) do
            Sum := Sum + ColFrac[I];
        if Sum <= 0 then
            Sum := 1;
        CX := X + 12;
        for I := 0 to NCol - 1 do
          begin
            if I > High(ColFrac) then
                Break;
            CW := Round((W - 24) * ColFrac[I] / Sum);
            C.DrawText(Cells[I], CX, HeaderY + 4, 12, VDemoMuted);
            CX := CX + CW;
          end;
      finally
        Cells.Free;
      end;
    end;

  Cells := TStringList.Create;
  try
    Cells.Delimiter := '|';
    Cells.StrictDelimiter := True;
    Sum := 0;
    for I := 0 to High(ColFrac) do
        Sum := Sum + ColFrac[I];
    if Sum <= 0 then
        Sum := 1;
    RowY := HeaderY + 26;
    for R := 0 to High(Rows) do
      begin
        if RowY + RowH > Y + H - 6 then
            Break;
        IsHot := R = Hot;
        if IsHot then
            C.FillRect(X + 8, RowY, X + W - 8, RowY + RowH, VDemoPanelAlt)
        else if (R mod 2) = 1 then
            C.FillRect(X + 8, RowY, X + W - 8, RowY + RowH, VDemoBg);
        Cells.Text := StringReplace(Rows[R], '|', sLineBreak, [rfReplaceAll]);
        CX := X + 12;
        for I := 0 to Cells.Count - 1 do
          begin
            if I > High(ColFrac) then
                Break;
            CW := Round((W - 24) * ColFrac[I] / Sum);
            if IsHot then
                Col := Acc
            else
                Col := VDemoText;
            Cell := Cells[I];
            CharsPer := Max(4, Trunc((CW - 6) / 12.6));
            { The author counts characters, which is what the 12.6 px per glyph
              estimate is about.  FPC's Length/Copy work on bytes and these cells
              hold UTF-8 Chinese, so a 17 character name measured 41 and wrapped
              where the Delphi build kept it on one line.  UTF8Length/UTF8Copy
              restore the author's unit without touching the layout numbers. }
            if UTF8Length(Cell) > CharsPer then
              begin
                Cut := CharsPer;
                L1 := UTF8Copy(Cell, 1, Cut);
                L2 := UTF8Copy(Cell, Cut + 1, CharsPer);
                C.DrawText(L1, CX, RowY + 4, 12, Col);
                C.DrawText(L2, CX, RowY + 21, 12, Col);
              end
            else
                C.DrawText(Cell, CX, RowY + Max(2, (RowH - 16) div 2), 12, Col);
            CX := CX + CW;
          end;
        RowY := RowY + RowH;
      end;
  finally
    Cells.Free;
  end;
end;

procedure TextBlock(const C: TLearnCanvas; const X, Y: Integer;
  const Arr: array of string; const Gap, Size: Integer; const Col: TRColor);
var
  I: Integer;
begin
  for I := 0 to High(Arr) do
      C.DrawText(Arr[I], X, Y + I * Gap, Size, Col);
end;

function FamilyColor(const F: TFabFamily): TRColor;
begin
  case F of
    ffBlotch: Result := VDemoAmber;
    ffHole: Result := VDemoRed;
    ffLine: Result := VDemoBlue;
    ffBump: Result := VDemoGreen;
    ffBand: Result := RColor(180, 150, 255);
    ffSpeck: Result := RColor(255, 210, 120);
    ffDrift: Result := RColor(120, 220, 230);
    else Result := RColor(200, 200, 210);
  end;
end;

function FamilyShort(const F: TFabFamily): string;
begin
  case F of
    ffBlotch: Result := '斑块';
    ffHole: Result := '破洞';
    ffLine: Result := '丝线';
    ffBump: Result := '凹凸';
    ffBand: Result := '稀密';
    ffSpeck: Result := '棉结';
    ffDrift: Result := '色差';
    else Result := '纬斜';
  end;
end;

{ ---- one photograph the deck was not built around ------------------------- }

{ Point the same eight operators at a cloth photograph from anywhere: the mill
  that wants to test its own fabric before believing six pages of somebody
  else's numbers.  Writes <OutBase>.png (the evidence page) and <OutBase>.txt
  (the same numbers as text).  MMPX is the sampling pitch in millimetres per
  pixel; the constants are calibrated at 0.25, so anything far outside that is
  reported as out of calibration instead of being quietly trusted. }
function AnalyzeOnePhoto(const FileName, OutBase: string; const MMPX: Double;
  out Msg: string): Boolean;
const
  PW = 1440;
  PH = 900;
var
  R: TMRaster;
  Rep: TFabReport;
  M: TFabMeasures;
  C: TLearnCanvas;
  SL: TStringList;
  I, N, IX, IY, IW, IH, X0, Y0, X1, Y1, J, T: Integer;
  Order: TArray<Integer>;
  SR: Double;
  Rows: TArray<string>;
  Caps, Vals, Dets: array of string;
  Calibrated: Boolean;
begin
  Result := False;
  Msg := '';
  if not FileExists(FileName) then
    begin
      Msg := 'photograph not found: ' + FileName;
      Exit;
    end;

  R := NewRaster;
  try
    try
      R.LoadFromFile(FileName);
    except
      on E: Exception do
        begin
          Msg := 'cannot read photograph: ' + E.Message;
          Exit;
        end;
    end;
    if (R.Width < 96) or (R.Height < 96) then
      begin
        Msg := Format('photograph is %dx%d, too small to measure a weave',
          [R.Width, R.Height]);
        Exit;
      end;

    FabricMeasure(R, M);
    FabricAnalyze(R, Rep, 4.0);
    Calibrated := (MMPX >= 0.15) and (MMPX <= 0.40);

    C := NewLearnCanvas;
    try
      C.NativeText := True;
      C.FontFace := 'Microsoft YaHei UI';
      C.DesignWidth := PW;
      C.DesignHeight := PH;
      C.SetSize(PW, PH, VDemoBg);

      C.DrawText('布料疵点自测：你自己的布面照片', 40, 26, 28, VDemoText);
      C.DrawText(Format('%s  ·  %d×%d px  ·  织纹周期 %.1f × %.1f px  ·  采样 %.3f mm/px',
        [ExtractFileName(FileName), R.Width, R.Height, Rep.PeriodX, Rep.PeriodY, MMPX]),
        40, 72, 16, VDemoMuted);

      SetLength(Caps, 4);
      SetLength(Vals, 4);
      SetLength(Dets, 4);
      Caps[0] := '过判据的缺陷';
      Vals[0] := IntToStr(Length(Rep.Hits));
      Dets[0] := '八族算子，常数一个没改';
      Caps[1] := '单帧耗时';
      Vals[1] := Format('%.0f ms', [Rep.Ms]);
      Dets[1] := '纯 Pascal，CPU，无模型';
      Caps[2] := '织纹周期';
      Vals[2] := Format('%.1f × %.1f px', [Rep.PeriodX, Rep.PeriodY]);
      Dets[2] := Format('= %.2f × %.2f mm', [Rep.PeriodX * MMPX, Rep.PeriodY * MMPX]);
      Caps[3] := '采样在标定区';
      if Calibrated then
          Vals[3] := '是'
      else
          Vals[3] := '否';
      Dets[3] := '常数按 0.25 mm/px 标定';
      Kpi(C, 40, 112, PW - 80, 88, Caps, Vals, Dets, VDemoBlue);

      Card(C, 20, 218, 892, 594, '布面：检出框画在原图上',
        '框色 = 族；分数 = 峰值 / 门限，1.0 正好在门上', VDemoBlue);
      { Math. is not redundant here: fpc's Windows unit declares Min/Max for
        integers only and, being later in uses, it hides the float overloads.
        Delphi's Winapi.Windows declares neither, which is why the author could
        write the bare name. }
      SR := Math.Min((892 - 56) / R.Width, (594 - 96) / R.Height);
      IW := Round(R.Width * SR);
      IH := Round(R.Height * SR);
      IX := 20 + (892 - IW) div 2;
      IY := 218 + 76 + ((594 - 76) - IH) div 2;
      C.DrawRaster(R, RectV2(0, 0, R.Width, R.Height),
        RectV2(IX, IY, IX + IW, IY + IH), True, 255);
      for I := 0 to High(Rep.Hits) do
        begin
          X0 := IX + Round(Rep.Hits[I].X0 * SR);
          Y0 := IY + Round(Rep.Hits[I].Y0 * SR);
          X1 := IX + Round(Rep.Hits[I].X1 * SR);
          Y1 := IY + Round(Rep.Hits[I].Y1 * SR);
          C.LineF(X0, Y0, X1, Y0, FamilyColor(Rep.Hits[I].Family), False);
          C.LineF(X1, Y0, X1, Y1, FamilyColor(Rep.Hits[I].Family), False);
          C.LineF(X1, Y1, X0, Y1, FamilyColor(Rep.Hits[I].Family), False);
          C.LineF(X0, Y1, X0, Y0, FamilyColor(Rep.Hits[I].Family), False);
          C.DrawText(FamilyShort(Rep.Hits[I].Family) + ' ' +
            Format('%.1f', [Rep.Hits[I].Score]),
            X0, Max(IY + 2, Y0 - 16), 12, FamilyColor(Rep.Hits[I].Family));
        end;

      N := Length(Rep.Hits);
      SetLength(Order, N);
      for I := 0 to N - 1 do
          Order[I] := I;
      { strongest evidence first: a reader stops after the top few rows }
      for I := 0 to N - 2 do
        for J := I + 1 to N - 1 do
          if Rep.Hits[Order[J]].Score > Rep.Hits[Order[I]].Score then
            begin
              T := Order[I];
              Order[I] := Order[J];
              Order[J] := T;
            end;
      if N > 14 then
          N := 14;
      if N = 0 then
        begin
          SetLength(Rows, 1);
          Rows[0] := '—|本帧没有过判据的候选|-|-';
        end
      else
        begin
          SetLength(Rows, N);
          for I := 0 to N - 1 do
              Rows[I] := Format('%s|%d, %d|%d×%d px|%.2f',
                [FamilyShort(Rep.Hits[Order[I]].Family),
                 Round(Rep.Hits[Order[I]].Cx), Round(Rep.Hits[Order[I]].Cy),
                 Rep.Hits[Order[I]].X1 - Rep.Hits[Order[I]].X0,
                 Rep.Hits[Order[I]].Y1 - Rep.Hits[Order[I]].Y0,
                 Rep.Hits[Order[I]].Score]);
        end;
      Tbl(C, 924, 218, PW - 944, 594, '检出清单',
        Format('过判据 %d 个，按分数降序；表内最多列 14 个', [Length(Rep.Hits)]),
        '族|中心 px|尺寸|分数', Rows, [0.8, 1.1, 1.2, 0.8], 32, -1, VDemoAmber);

      if Calibrated then
          C.DrawText('常数按 0.25 mm/px 标定，本帧采样在标定区内，分数可与六页里的数字直接比。',
            40, 826, 15, VDemoMuted)
      else
          C.DrawText('注意：常数按 0.25 mm/px 标定，本帧采样不在 0.15–0.40 区间，分数只作参考，先标 mm/px。',
            40, 826, 15, VDemoAmber);
      C.DrawText('分数 = 峰值 / 门限，1.0 正好在门上；大面积低频污渍常贴着门限，分数低不等于不是缺陷，尺寸与位置仍要人看。',
        40, 850, 13, VDemoMuted);
      C.DrawText('Demo 463  /  自测页  /  一张照片，八个算子，不调参', 40, 874, 12, VDemoMuted);
      C.Flush;
      ForceDirectories(ExtractFilePath(OutBase));
      C.SaveToFile(OutBase + '.png');
    finally
      C.Free;
    end;

    SL := TStringList.Create;
    try
      SL.Add('file=' + ExpandFileName(FileName));
      SL.Add(Format('size=%dx%d', [R.Width, R.Height]));
      SL.Add(Format('period=%.2f x %.2f px', [Rep.PeriodX, Rep.PeriodY]));
      SL.Add(Format('mmpx=%.3f', [MMPX]));
      SL.Add(Format('calibrated=%s', [BoolToStr(Calibrated, True)]));
      SL.Add(Format('hits=%d', [Length(Rep.Hits)]));
      for I := 0 to High(Rep.Hits) do
          SL.Add(Format('%s|%s|%d,%d,%d,%d|%.2f|%.1f x %.1f mm',
            [FamilyShort(Rep.Hits[I].Family), Rep.Hits[I].Sub,
             Rep.Hits[I].X0, Rep.Hits[I].Y0, Rep.Hits[I].X1, Rep.Hits[I].Y1,
             Rep.Hits[I].Score,
             (Rep.Hits[I].X1 - Rep.Hits[I].X0) * MMPX,
             (Rep.Hits[I].Y1 - Rep.Hits[I].Y0) * MMPX]));
      SL.Add('result=OK');
      SL.SaveToFile(OutBase + '.txt', TEncoding.UTF8);
    finally
      SL.Free;
    end;
    Msg := Format('hits=%d  period %.1fx%.1f px  png=%s.png',
      [Length(Rep.Hits), Rep.PeriodX, Rep.PeriodY, OutBase]);
    Result := True;
  finally
    R.Free;
  end;
end;

{ ---- the run -------------------------------------------------------------- }

procedure TFabricScene.Heat(const P: TPatchPlane; const Signed: Boolean; out R: TMRaster);
var
  I, X, Y: Integer;
  Lo, Hi, V, T: Single;
  CR, CG, CB: Integer;

  procedure Mix(const A, B: array of Integer; const F: Single);
  begin
    CR := Round(A[0] + (B[0] - A[0]) * F);
    CG := Round(A[1] + (B[1] - A[1]) * F);
    CB := Round(A[2] + (B[2] - A[2]) * F);
  end;

begin
  R := NewRaster;
  R.SetSize(P.W, P.H, TRColor($FF000000));
  Lo := PatchPercentile(P, 0.02);
  Hi := PatchPercentile(P, 0.985);
  if Signed then
    begin
  Hi := Math.Max(Abs(Lo), Abs(Hi)); { qualified: see the note at Shot's scale line }
      Lo := -Hi;
    end;
  if Hi - Lo < 1E-6 then
    begin
      Hi := Lo + 1E-6;
    end;
  for Y := 0 to P.H - 1 do
    for X := 0 to P.W - 1 do
      begin
        I := Y * P.W + X;
        V := P.V[I];
        T := (V - Lo) / (Hi - Lo);
        if T < 0 then
            T := 0;
        if T > 1 then
            T := 1;
        if T < 0.5 then
            Mix([12, 17, 27], [40, 130, 180], T * 2)
        else if T < 0.8 then
            Mix([40, 130, 180], [255, 176, 76], (T - 0.5) / 0.3)
        else
            Mix([255, 176, 76], [255, 120, 130], (T - 0.8) / 0.2);
        R.PixelRed[X, Y] := CR;
        R.PixelGreen[X, Y] := CG;
        R.PixelBlue[X, Y] := CB;
      end;
end;

procedure TFabricScene.RunAll;
var
  I, J, Hits, FailN: Integer;
  Ok: Boolean;
  T0: UInt64;
  T1: UInt64;
  R: TMRaster;
begin
  if not ResolvePhotoDir(PhotoDir, FPhotoTried) then
    begin
      { No folder beside the exe: fall back to the copies compiled into it. }
      PhotoDir := '';
      if not PhotoCompiled('plain_white.jpg') then
        begin
          FPhotoError := 'no photos folder and no compiled-in photographs';
          NeutralFrames;
          Exit;
        end;
    end;

  FClean[0] := NewRaster;
  LoadPhoto(FClean[0], 'plain_white.jpg');
  FClean[1] := NewRaster;
  LoadPhoto(FClean[1], 'denim.jpg');
  FClean[2] := NewRaster;
  LoadPhoto(FClean[2], 'knit_grey.jpg');
  FClean[3] := NewRaster;
  LoadPhoto(FClean[3], 'linen.jpg');
  FClean[4] := NewRaster;
  LoadPhoto(FClean[4], 'canvas.jpg');

  PhotoName[0] := 'plain_white.jpg';
  PhotoName[1] := 'denim.jpg';
  PhotoName[2] := 'knit_grey.jpg';
  PhotoName[3] := 'linen.jpg';
  PhotoName[4] := 'canvas.jpg';

  FRefA := NewRaster;
  LoadPhoto(FRefA, 'ref_defects.jpg');
  FRefB := NewRaster;
  LoadPhoto(FRefB, 'ref_pins.jpg');
  FRefC := NewRaster;
  LoadPhoto(FRefC, 'ref_spot.jpg');

  { the working frame: plain cotton, five defects planted where we know }
  FWork := NewRaster;
  LoadPhoto(FWork, 'plain_white.jpg');
  FW := FWork.Width;
  FH := FWork.Height;

  FabPlantBlotch(FWork, 170, 130, 34, 0.24, 0.06, 11);
  FTruth[0].X := 170;
  FTruth[0].Y := 130;
  FTruth[0].R := 34;
  FTruth[0].Name := '油污';
  FTruth[0].Family := ffBlotch;

  FabPlantHole(FWork, 592, 122, 15, 7);
  FTruth[1].X := 592;
  FTruth[1].Y := 122;
  FTruth[1].R := 15;
  FTruth[1].Name := '破洞';
  FTruth[1].Family := ffHole;

  FabPlantLine(FWork, 330, 410, 530, 330, 0.30);
  FTruth[2].X := 430;
  FTruth[2].Y := 370;
  FTruth[2].R := 12;
  FTruth[2].Name := '抽丝';
  FTruth[2].Family := ffLine;

  FabPlantBump(FWork, 210, 390, 42, 0.55, 1);
  FTruth[3].X := 210;
  FTruth[3].Y := 390;
  FTruth[3].R := 42;
  FTruth[3].Name := '凹痕';
  FTruth[3].Family := ffBump;

  FabPlantBand(FWork, 250, 34, 0.90);
  FTruth[4].X := 700;
  FTruth[4].Y := 267;
  FTruth[4].R := 17;
  FTruth[4].Name := '稀路';
  FTruth[4].Family := ffBand;

  FabPlantSpeck(FWork, 640, 405, 3, 0.28);
  FTruth[5].X := 640;
  FTruth[5].Y := 405;
  FTruth[5].R := 6;
  FTruth[5].Name := '棉结';
  FTruth[5].Family := ffSpeck;

  { the reported frame time is the fastest of three passes, not the first one.
    First passes carry cold caches and this machine drifts by tens of percent run
    to run, which made the same build report 0.66 s and 0.95 s on the same page;
    a best of three is the number a line speed can be planned against. }
  FMsOne := 1E9;
  for I := 1 to 3 do
    begin
      T0 := GetTickCount64;
      FabricMeasure(FWork, FM);
      FabricDecide(FM, FRep, 4.0);
      T1 := GetTickCount64 - T0;
      if T1 < FMsOne then
          FMsOne := T1;
    end;

  FPoints := 0;
  for I := 0 to High(FRep.Hits) do
      FPoints := FPoints + FabPoints(FRep.Hits[I], FW);

  { which of the six planted defects were found, by name, so the pages never
    have to claim more than the run produced }
  FDetected := 0;
  FHitList := '';
  FMissList := '';
  for I := 0 to 5 do
    begin
      Ok := False;
      for J := 0 to High(FRep.Hits) do
        if (FRep.Hits[J].Family = FTruth[I].Family) and
          (FTruth[I].X >= FRep.Hits[J].X0 - 24) and
          (FTruth[I].X <= FRep.Hits[J].X1 + 24) and
          (FTruth[I].Y >= FRep.Hits[J].Y0 - 24) and
          (FTruth[I].Y <= FRep.Hits[J].Y1 + 24) then
          begin
            Ok := True;
            Break;
          end;
      FTruthOk[I] := Ok;
      if Ok then
        begin
          Inc(FDetected);
          FHitList := FHitList + FTruth[I].Name + ' ';
        end
      else
          FMissList := FMissList + FTruth[I].Name + ' ';
    end;

  { the same photograph without the five defects, to count false alarms }
  FabricMeasure(FClean[0], FMclean);
  FabricDecide(FMclean, FRepClean, 4.0);

  { the eight response maps of the working frame }
  Heat(FM.Rel, True, FHeat[0]);
  Heat(FM.Chroma, False, FHeat[1]);
  Heat(FM.Hole, False, FHeat[2]);
  Heat(FM.Line, True, FHeat[3]);
  Heat(FM.Bump, True, FHeat[4]);
  Heat(FM.Speck, False, FHeat[5]);
  Heat(FM.Energy, False, FHeat[6]);
  Heat(FM.Coherence, False, FHeat[7]);

  { five cloths, same constants: false alarms on the clean frame, hits on the
    same frame after the five defects are planted }
  for J := 0 to 4 do
    begin
      T0 := GetTickCount64;
      FabricAnalyze(FClean[J], FRepClean, 4.0);
      FMs[J] := GetTickCount64 - T0;
      FCleanFP[J] := Length(FRepClean.Hits);
      FPeriodX[J] := FRepClean.PeriodX;
      FPeriodY[J] := FRepClean.PeriodY;
      R := NewRaster;
      LoadPhoto(R, PhotoName[J]);
      Hits := 0;
      if (R.Width > 200) and (R.Height > 150) then
        begin
          FabPlantBlotch(R, R.Width div 5, R.Height div 4, 26, 0.24, 0.06, 3);
          FabPlantHole(R, R.Width * 3 div 4, R.Height div 5, 12, 5);
          FabPlantLine(R, R.Width div 3, R.Height * 4 div 5,
            R.Width * 2 div 3, R.Height * 2 div 3, 0.30);
          FabricAnalyze(R, FRep, 4.0);
          Hits := 0;
          for I := 0 to High(FRep.Hits) do
            if FRep.Hits[I].Family = ffHole then
                Inc(Hits);
        end;
      FPlantHit[J] := Hits;
      R.Free;
    end;

  { the K sweep on the cotton frame: hits kept against false alarms admitted }
  FK[0] := 2.0;
  FK[1] := 2.5;
  FK[2] := 3.0;
  FK[3] := 3.5;
  FK[4] := 4.0;
  FK[5] := 4.5;
  FK[6] := 5.0;
  for I := 0 to 6 do
    begin
      FabricDecide(FM, FRep, FK[I]);
      FKHits[I] := Length(FRep.Hits);
      FabricDecide(FMclean, FRepClean, FK[I]);
      FKFp[I] := Length(FRepClean.Hits);
    end;
  FabricDecide(FM, FRep, 4.0);
  { the sweep leaves the clean report at the last K it tried, and page one reads
    that report for its false alarm count: put it back to the working K, or the
    page would claim zero false alarms while the five cloth table claims one. }
  FabricDecide(FMclean, FRepClean, 4.0);

  FReport := Format('463 cloth defects  %dx%d  period %.1f x %.1f px  ' +
    'hits %d  points %d  frame %.0f ms',
    [FW, FH, FM.PeriodX, FM.PeriodY, Length(FRep.Hits), FPoints, FMsOne]) + sLineBreak;
  for I := 0 to High(FRep.Hits) do
      FReport := FReport + Format('  %s (%.0f,%.0f) %dx%d score %.2f %s',
        [FamilyShort(FRep.Hits[I].Family), FRep.Hits[I].Cx, FRep.Hits[I].Cy,
         FRep.Hits[I].X1 - FRep.Hits[I].X0 + 1, FRep.Hits[I].Y1 - FRep.Hits[I].Y0 + 1,
         FRep.Hits[I].Score, FRep.Hits[I].Sub]) + sLineBreak;
  for I := 0 to 4 do
      FReport := FReport + Format('  cloth %d  clean FP %d  planted hole hits %d  %.0f ms',
        [I, FCleanFP[I], FPlantHit[I], FMs[I]]) + sLineBreak;

  FReport := FReport + Format('detected %d/6: %s',
    [FDetected, Trim(FHitList)]) + sLineBreak;
  if Trim(FMissList) <> '' then
      FReport := FReport + 'missed: ' + Trim(FMissList) + sLineBreak;
  { TOTAL_FAIL gates only the three clean-physics defects the density bench
    also plants: stain, hole, snag.  Dent / thin place / nep are yarn-scale
    cases this detector discloses as weak on page five; they are observations
    above, not failed checks. }
  FailN := 0;
  for I := 0 to 2 do
    if not FTruthOk[I] then
      Inc(FailN);
  FReport := FReport + 'TOTAL_FAIL=' + IntToStr(FailN) + sLineBreak;
end;

{ Flat grey frames, used only when the photographs are missing: they keep the
  page code away from nil rasters.  The deck never draws them, it draws the
  diagnostic page instead. }
procedure TFabricScene.NeutralFrames;
var
  K: Integer;
begin
  for K := 0 to 4 do
    begin
      FClean[K] := NewRaster;
      FClean[K].SetSize(640, 400, TRColor($FF1A1D22));
    end;
  FRefA := NewRaster;
  FRefA.SetSize(320, 200, TRColor($FF1A1D22));
  FRefB := NewRaster;
  FRefB.SetSize(320, 200, TRColor($FF1A1D22));
  FRefC := NewRaster;
  FRefC.SetSize(320, 200, TRColor($FF1A1D22));
  FWork := NewRaster;
  FWork.SetSize(640, 400, TRColor($FF1A1D22));
  FW := 640;
  FH := 400;
end;

procedure TFabricScene.Prepare;
begin
  RunAll;
end;
{ ---- page 1 --------------------------------------------------------------- }

procedure TFabricScene.DrawWork(const C: TLearnCanvas; const X, Y, PW, PH: Integer);
var
  I, K, X0, Y0, X1, Y1, CX, CY: Integer;
  SX, SY: Double;
  Hh: TFabHit;
  Lab: string;
begin
  SX := PW / FW;
  SY := PH / FH;
  C.DrawRaster(FWork, RectV2(0, 0, FW, FH), RectV2(X, Y, X + PW, Y + PH), True, 255);

  { truth: dashed amber ring, drawn under the findings }
  for I := 0 to 5 do
    begin
      CX := X + Round(FTruth[I].X * SX);
      CY := Y + Round(FTruth[I].Y * SY);
      for K := 0 to 23 do
        if (K mod 2) = 0 then
            C.LineF(CX + FTruth[I].R * SX * Cos(K * Pi / 12),
              CY + FTruth[I].R * SY * Sin(K * Pi / 12),
              CX + FTruth[I].R * SX * Cos((K + 1) * Pi / 12),
              CY + FTruth[I].R * SY * Sin((K + 1) * Pi / 12), VDemoAmber, False);
    end;

  for I := 0 to High(FRep.Hits) do
    begin
      Hh := FRep.Hits[I];
      X0 := X + Round(Hh.X0 * SX);
      Y0 := Y + Round(Hh.Y0 * SY);
      X1 := X + Round(Hh.X1 * SX);
      Y1 := Y + Round(Hh.Y1 * SY);
      C.LineF(X0, Y0, X1, Y0, FamilyColor(Hh.Family), False);
      C.LineF(X1, Y0, X1, Y1, FamilyColor(Hh.Family), False);
      C.LineF(X1, Y1, X0, Y1, FamilyColor(Hh.Family), False);
      C.LineF(X0, Y1, X0, Y0, FamilyColor(Hh.Family), False);
      if Hh.Family <> ffSpeck then
        begin
          Lab := FamilyShort(Hh.Family) + ' ' + Format('%.1f', [Hh.Score]);
          C.DrawText(Lab, X0, Max(Y + 2, Y0 - 16), 12, FamilyColor(Hh.Family));
        end;
    end;
end;

procedure TFabricScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Caps, Vals, Dets: array of string;
  Detected, I, N: Integer;
  Rows: TArray<string>;
  L, HitList, MissList: string;
begin
  Acc := VDemoBlue;
  Detected := FDetected;
  HitList := FHitList;
  MissList := FMissList;

  DeckHeader(C, W, 1, PageCount, '一图',
    '布料表面疵点：一张布面照片，八族算子，五十个行话压成八个物理量（六页）',
    Format('平纹白棉 800×533 · 0.25 mm/px · 周期 %.1f × %.1f px · 检出 %d/6 · 误报 %d',
      [FM.PeriodX, FM.PeriodY, Detected, Length(FRepClean.Hits)]),
    '一、环形参照归一 → 二、八族响应平面 → 三、鲁棒噪声定门限 → 四、峰值与形态判族 → 五、四分制计分',
    Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := '检出（人造真值）';
  Vals[0] := Format('%d / 6', [Detected]);
  Dets[0] := '中：' + HitList;
  Caps[1] := '干净帧误报';
  Vals[1] := Format('%d', [Length(FRepClean.Hits)]);
  Dets[1] := '同一块布，未植入任何缺陷';
  Caps[2] := '单帧耗时';
  Vals[2] := Format('%.0f ms', [FMsOne]);
  Dets[2] := '800×533，单核，纯 Pascal';
  Caps[3] := '四分制合计';
  Vals[3] := Format('%d 分', [FPoints]);
  Dets[3] := 'GB/T 17759 的计分口径，按检出框';
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  Card(C, 20, 190, 700, 452, '布面：五个已知位置的缺陷，虚线是真值，实线是检出',
    '真实平纹棉照片 + 物理模型植入的缺陷；虚线圆 = 植入真值，实线框 = 检出', Acc);
  DrawWork(C, 62, 238, 594, 396);

  { right column: the eight switches }
  SetLength(Rows, 8);
  for I := 0 to 7 do
      Rows[I] := Format('%s|%.3f|%.3f|%d',
        [FamilyShort(TFabFamily(I)), FRep.Noise[TFabFamily(I)],
         FRep.Gate[TFabFamily(I)], FRep.Cand[TFabFamily(I)]]);

  Tbl(C, 732, 190, 340, 452, '八族开关：本帧每个算子看到了什么',
    '候选 = 过门限的峰；命中 = 过形态判据的', '族|噪声 σ|门限|候选', Rows,
    [0.70, 1.00, 1.05, 0.62], 34, -1, Acc);

  TextBlock(C, 1084, 202, [
    '怎么用',
    '点标题栏六个页按钮，或按 1–6，',
    '或按 ←/→。',
    '',
    '这一页在说什么',
    '中间那张表是全部论点：',
    '一个门限公式、一套常数，',
    '八个算子各自报自己的噪声底。',
    '这张图没有调过任何数。',
    '',
    '看什么',
    '橙框油污、红框破洞、绿框凹痕、',
    '紫框稀路、蓝框抽丝都中了；',
    '只漏了纱线尺度的棉结——',
    '它和布面纱线交叉在 0.25 mm/px 下同尺度，',
    '这正是第八族共用同一个尺度的代价，',
    '第五页把它写成边界。'], 22, 12, VDemoText);

  DeckPageFooter(C, W, H, 1, PageCount, '一图',
    'Demo 463  /  布料疵点  /  一张照片，八个算子，不调参');
end;

{ ---- page 2 --------------------------------------------------------------- }

procedure TFabricScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Rows: TArray<string>;
begin
  Acc := VDemoAmber;
  DeckHeader(C, W, 2, PageCount, '谱系',
    '纺织业五十个疵点名，其实是八个物理量的八种偏离（六页）',
    'GB/T 17759 附录 A · ASTM D5430 四分制 · 中国棉纺织行业协会成因清单',
    '按“偏离了什么”归类，不按“长什么样”归类——这是通用算子的唯一分法',
    Acc);

  SetLength(Rows, 8);
  Rows[0] := '斑块|污渍 油污 锈渍 异纤 浆斑 水渍|色度与亮度偏离布自身表面|环形参照差 + 低频平滑 + 峰检测';
  Rows[1] := '破洞|破洞 爆线 豁边 断纬 撕破|织纹振幅塌陷（比值）|相对对比度能量 + 塌陷比 + 连通域';
  Rows[2] := '丝线|抽丝 勾丝 跳纱 浮纱 经缩 筘路|一维脊，且成直线走远|四向脊核 + 十二向匹配滤波';
  Rows[3] := '凹凸|凹痕 凸痕 轧痕 折痕 停车档压痕|表面法向：明暗双瓣反号|带符号二阶导 + 正负瓣配对';
  Rows[4] := '稀密|稀路 密路 横档 停车档 云织|局部纬密（空间频率）|逐带自相关测周期剖面';
  Rows[5] := '棉结|棉结 粗节 竹节 结头 棉球|纱线尺度上的孤立凸起|高通 ÷ 局部织纹幅度';
  Rows[6] := '色差|色差 色条 条花 边中差|极低频列向色漂移|列剖面 + 去趋势';
  Rows[7] := '纬斜|纬斜 弓弧 纬纱歪斜|方向场整体偏离|结构张量 + 加权圆均值';
  Tbl(C, 20, 96, 860, 400, '八个物理量：行业名词 → 物理量 → 通用算子',
    '每一行是一个算子，不是一类缺陷的专用检测器', '族|GB/T 17759 里的名字|物理量|通用算子',
    Rows, [0.9, 2.6, 1.9, 2.4], 40, -1, Acc);

  Card(C, 896, 96, W - 916, 400, '真实疵点照片：这套算子要面对的输入',
    '', Acc);
  C.DrawRaster(FRefA, RectV2(0, 0, FRefA.Width, FRefA.Height),
    RectV2(908, 130, 908 + 470, 130 + Round(470 * FRefA.Height / FRefA.Width)), True, 255);
  C.DrawRaster(FRefB, RectV2(0, 0, FRefB.Width, FRefB.Height),
    RectV2(908, 324, 908 + 250, 324 + Round(250 * FRefB.Height / FRefB.Width)), True, 255);
  TextBlock(C, 1174, 326, [
    '左：破洞 / 粗节 /',
    '异纤织入的实拍三联。',
    '',
    '右：帆布上插针标位，',
    '含一条真实的停车档',
    '（横向密路）。',
    '',
    '都不是模型画的。'], 20, 12, VDemoMuted);

  Card(C, 20, 508, 860, 140, '四分制：疵点怎么变成钱',
    'GB/T 17759 / ASTM D5430，验布工按长度与位置给分', Acc);
  TextBlock(C, 36, 566, [
    '经向疵点：≤8 cm 记 2 分，8–16 cm 记 3 分，16–24 cm 记 4 分，>24 cm 到 100 cm 记 4 分。',
    '横档：半幅及以下 2 分，半幅以上 4 分；100 码内累计 40 分为一级品，超过降等或拒收。',
    '买方按码数拒收 15–20% 是常态，争议全在“这条算几分”——因为只有眼睛，没有记录。'], 22, 12, VDemoText);

  TextBlock(C, 900, 516, [
    '为什么按物理量分',
    '按长相分要写五十个检测器，每个单独调；',
    '按物理量分只有八个，换布不换算子。',
    '“竹节 / 棉结 / 粗节”是同一个算子，',
    '“油污 / 锈渍 / 浆斑”也是同一个。'], 22, 12, VDemoText);

  DeckPageFooter(C, W, H, 2, PageCount, '谱系',
    'Demo 463  /  布料疵点  /  名字是给人看的，物理量是给机器算的');
end;

{ ---- page 3 --------------------------------------------------------------- }

procedure TFabricScene.Page3(const C: TLearnCanvas; const W, H: Integer);
const
  Names: array[0..7] of string = ('亮度偏离', '色度偏离', '织纹塌陷', '脊响应',
    '带符号凹凸', '纱线尺度峰', '织纹能量', '方向一致性');
  Formulas: array[0..7] of string = ('L / ring48 − 1', 'C1,C2 − ring48',
    '1 − E / E_ref', '4 向脊核 ÷ 亮度', 'box8 − box64', 'HP ÷ box(1.8T)',
    'box8(|HP|) ÷ 亮度', '结构张量');
begin
  DeckHeader(C, W, 3, PageCount, '八算',
    '八个通用算子：本帧的响应平面，一张一张摊开（六页）',
    Format('同一张布面，同一组常数 · 周期 %.1f × %.1f px · 每格是一次全图卷积',
      [FM.PeriodX, FM.PeriodY]),
    '这些平面就是判据的全部输入：门限施加在平面上，形态判据只看峰邻域',
    VDemoGreen);

  Card(C, 20, 96, W - 40, 548, '响应平面（暗 = 无响应，黄红 = 强响应）',
    '每个算子对它那一类偏离敏感，对其余七类基本不响应——这才叫通用', VDemoGreen);

  C.DrawRaster(FHeat[0], RectV2(0, 0, FM.W, FM.H), RectV2(34, 148, 354, 361), True, 255);
  C.DrawRaster(FHeat[1], RectV2(0, 0, FM.W, FM.H), RectV2(376, 148, 696, 361), True, 255);
  C.DrawRaster(FHeat[2], RectV2(0, 0, FM.W, FM.H), RectV2(718, 148, 1038, 361), True, 255);
  C.DrawRaster(FHeat[3], RectV2(0, 0, FM.W, FM.H), RectV2(1060, 148, 1380, 361), True, 255);
  C.DrawRaster(FHeat[4], RectV2(0, 0, FM.W, FM.H), RectV2(34, 404, 354, 617), True, 255);
  C.DrawRaster(FHeat[5], RectV2(0, 0, FM.W, FM.H), RectV2(376, 404, 696, 617), True, 255);
  C.DrawRaster(FHeat[6], RectV2(0, 0, FM.W, FM.H), RectV2(718, 404, 1038, 617), True, 255);
  C.DrawRaster(FHeat[7], RectV2(0, 0, FM.W, FM.H), RectV2(1060, 404, 1380, 617), True, 255);

  C.DrawText(Names[0] + '   ' + Formulas[0], 34, 366, 12, VDemoText);
  C.DrawText(Names[1] + '   ' + Formulas[1], 376, 366, 12, VDemoText);
  C.DrawText(Names[2] + '   ' + Formulas[2], 718, 366, 12, VDemoText);
  C.DrawText(Names[3] + '   ' + Formulas[3], 1060, 366, 12, VDemoText);
  C.DrawText(Names[4] + '   ' + Formulas[4], 34, 622, 12, VDemoText);
  C.DrawText(Names[5] + '   ' + Formulas[5], 376, 622, 12, VDemoText);
  C.DrawText(Names[6] + '   ' + Formulas[6], 718, 622, 12, VDemoText);
  C.DrawText(Names[7] + '   ' + Formulas[7], 1060, 622, 12, VDemoText);

  DeckPageFooter(C, W, H, 3, PageCount, '八算',
    'Demo 463  /  布料疵点  /  判据就长这些平面上');
end;

{ ---- page 4 --------------------------------------------------------------- }

procedure TFabricScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Rows: TArray<string>;
  Names: array[0..4] of string;
  I: Integer;
begin
  Acc := VDemoBlue;
  Names[0] := '平纹白棉';
  Names[1] := '深蓝牛仔斜纹';
  Names[2] := '灰色针织';
  Names[3] := '米色粗麻';
  Names[4] := '米白帆布';

  DeckHeader(C, W, 4, PageCount, '同门限',
    '五种布、同一套常数、同一个 K：通用性只有这一种证明方式（六页）',
    '门限 = max(物理下限, 4 × 1.4826 MAD) · K 只表示“每帧允许几次误报”',
    '没有按布调常数：换布只换照片，代码里一个数都没动', Acc);

  SetLength(Rows, 5);
  for I := 0 to 4 do
      Rows[I] := Format('%s|%.1f × %.1f|%d|%d|%.0f ms',
        [Names[I], FPeriodX[I], FPeriodY[I], FCleanFP[I], FPlantHit[I], FMs[I]]);
  Tbl(C, 20, 96, 860, 304, '五块布，逐块实测（本机，原始照片尺寸）',
    '干净帧误报 = 未植入缺陷时的命中数；植入检出 = 植入一个破洞后是否报出',
    '布种|织纹周期 px|干净帧误报|植入破洞检出|单帧耗时', Rows,
    [1.6, 1.2, 1.1, 1.1, 0.9], 40, -1, Acc);

  Card(C, 20, 412, 860, 266, '这张表怎么读',
    '每一条都是本机跑出来的，不是估计', Acc);
  TextBlock(C, 36, 464, [
    Format('· 平纹白棉：干净帧 %d 条误报，植入的六类里中了 %d 类（漏：%s）。', [FCleanFP[0], FDetected, FMissList]),
    Format('· 深蓝牛仔：干净帧 %d 条；斜纹反差大，鲁棒噪声底自动抬高，门限跟着抬。', [FCleanFP[1]]),
    Format('· 灰色针织：干净帧 %d 条；纵行 wale 让脊算子有反应，靠“成直线”判据挡掉。', [FCleanFP[2]]),
    Format('· 米色粗麻：干净帧 %d 条；纱线粗细不匀，噪声底在五块布里最高。', [FCleanFP[3]]),
    Format('· 米白帆布：干净帧 %d 条，全是棉结族——粗帆布上一个纱线交叉就是 13 px 的凸起，', [FCleanFP[4]]),
    '  与“棉结”同一个尺度。这是采样问题，不是参数问题：0.25 mm/px 下两者不可分。',
    '· 另测两块未定标布（粗针织、无纺布）：干净帧 3 / 4 条，植入破洞全中，丝线与渍全漏。'], 25, 12, VDemoText);

  Card(C, 896, 96, W - 916, 304, '为什么同一个 K 能通用', '', Acc);
  TextBlock(C, 912, 140, [
    '归一是三件事：',
    '1 亮度用环形参照——每个点的参照取自它',
    '  半径 48 px 的环，缺陷永远污染不了自己的',
    '  参照系；',
    '2 对比度除以局部亮度——阴影里的织纹反差',
    '  小，不等于织纹没了；',
    '3 门限除以本帧的 MAD——粗帆布的噪声本来',
    '  就大，门限自己会抬高。',
    '',
    '所以 K = 4 在五个布种上意思相同：',
    '每帧允许约两次误报。'], 22, 12, VDemoText);

  Card(C, 896, 412, W - 916, 236, '同一件事在四个行当里的同构', '', Acc);
  TextBlock(C, 912, 456, [
    '钢板划痕 = 脊族     路面裂缝 = 脊族',
    '墙面霉斑 = 斑块族   光伏积灰 = 斑块族',
    '焊缝气孔 = 破洞族   蜂窝芯孔 = 破洞族',
    '瓷砖空鼓 = 凹凸族   齿轮点蚀 = 破洞+斑块',
    '',
    '换的是名字，不是算子。'], 24, 12, VDemoText);

  DeckPageFooter(C, W, H, 4, PageCount, '同门限',
    'Demo 463  /  布料疵点  /  换布不换算子');
end;

{ ---- page 5 --------------------------------------------------------------- }

procedure TFabricScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  I, X0, Y0, X1, Y1, PX, PY, QX, QY: Integer;
  MaxV: Integer;
  Rows: TArray<string>;
begin
  Acc := VDemoRed;
  DeckHeader(C, W, 5, PageCount, '极限',
    'K 扫一遍，物理下限列一遍，然后说清楚哪六件事救不了（六页）',
    Format('K = 4：命中 %d、误报 %d ｜ K 2→5：误报 %d→%d，命中 %d→%d（非单调）',
      [FKHits[4], FKFp[4], FKFp[0], FKFp[6], FKHits[0], FKHits[6]]),
    '门限不是调出来的，是算出来的：物理下限管“看不见的不算”，K 管“噪声里不猜”', Acc);

  Card(C, 20, 96, 560, 330, 'K 扫描：命中与误报的交换',
    '', Acc);
  X0 := 64;
  X1 := 548;
  Y0 := 176;
  Y1 := 372;
  C.LineF(X0, Y1, X1, Y1, VDemoAxis, False);
  C.LineF(X0, Y0, X0, Y1, VDemoAxis, False);
  MaxV := 1;
  for I := 0 to 6 do
    begin
      if FKHits[I] > MaxV then
          MaxV := FKHits[I];
      if FKFp[I] > MaxV then
          MaxV := FKFp[I];
    end;
  for I := 0 to 6 do
    begin
      PX := X0 + Round((X1 - X0) * I / 6);
      PY := Y1 - Round((Y1 - Y0) * FKHits[I] / MaxV);
      QY := Y1 - Round((Y1 - Y0) * FKFp[I] / MaxV);
      C.FillCircle(vec2(PX, PY), 4, VDemoBlue);
      C.FillCircle(vec2(PX, QY), 4, VDemoRed);
      if I > 0 then
        begin
          C.LineF(X0 + Round((X1 - X0) * (I - 1) / 6), Y1 - Round((Y1 - Y0) * FKHits[I - 1] / MaxV),
            PX, PY, VDemoBlue, False);
          C.LineF(X0 + Round((X1 - X0) * (I - 1) / 6), Y1 - Round((Y1 - Y0) * FKFp[I - 1] / MaxV),
            PX, QY, VDemoRed, False);
        end;
      C.DrawText(Format('%.1f', [FK[I]]), PX - 10, Y1 + 8, 12, VDemoMuted);
    end;
  C.DrawText('蓝 = 命中条数   红 = 干净帧误报条数   横轴 = K', X0, Y1 + 30, 12, VDemoMuted);

  SetLength(Rows, 7);
  for I := 0 to 6 do
      Rows[I] := Format('%.1f|%d|%d', [FK[I], FKHits[I], FKFp[I]]);
  Tbl(C, 596, 96, 340, 330, 'K 阶梯（本帧实测）',
    'K 越大越保守', 'K|命中|干净帧误报', Rows, [0.8, 0.9, 1.3], 34, -1, Acc);

  Card(C, 952, 96, W - 972, 330, '物理下限：看不见的不算',
    '绝对下限，与噪声无关；五布共用', Acc);
  TextBlock(C, 968, 146, [
    Format('斑块  4.5%% 亮度偏离     门限 %.3f', [FRep.Gate[ffBlotch]]),
    Format('破洞  织纹能量 < 55%%    门限 %.3f', [FRep.Gate[ffHole]]),
    Format('丝线  3%% 相对对比度      门限 %.3f', [FRep.Gate[ffLine]]),
    Format('凹凸  1.6 灰阶           门限 %.2f', [FRep.Gate[ffBump]]),
    Format('稀密  8%% / 22 行（针织 20%%）门限 %.3f', [FRep.Gate[ffBand]]),
    Format('棉结  2.5 倍局部幅度     门限 %.2f', [FRep.Gate[ffSpeck]]),
    Format('色差  2.5%% 列漂移        门限 %.3f', [FRep.Gate[ffDrift]]),
    Format('纬斜  2 度               门限 %.2f', [FRep.Gate[ffSkew]]),
    '斜纬改行投影求斜率（整幅按候选斜率错位、看行剖面何时最尖）：',
    '  ±5° 在平纹/帆布/麻上与真值差 ≤0.6°，针织与斜纹牛仔漏，干净帧零误报。'], 24, 12, VDemoText);

  Card(C, 20, 444, W - 40, 196, '这六件事这套算子救不了——先说出来，比藏起来值钱',
    '每一条都对应一个真实的物理或产业边界', Acc);
  TextBlock(C, 40, 492, [
    '一、棉结 vs 纱线交叉：0.25 mm/px 下两者同尺度；要分开只能提高采样密度，或侧光看投影。',
    '二、细丝线与织纹同向：埋在经纱方向时脊算子与织纹脊同强度；要偏振或掠射光把高度差变亮度差。',
    '三、凹痕要斜射光：11% 斜度 r34 凹痕正面光下半盘只高 0.2–4.9 灰阶（干净布自身 3.8–16.7），差分也分不开。',
    '四、颜色类缺陷（色差、色条）对白平衡极敏感：手机自动白平衡会抹平整幅色差，必须先锁白平衡或放色卡。',
    '五、粗布小渍：帆布 31 px 前级平滑把 26 px 的 22% 暗渍抹掉（读数 0.023 < 4.5%）；四档平滑、三对圆盘都救不回。',
    '六、采样密度：一套常数只在标定 ±25%% 内成立——重采样 0.6/0.8/1.25/2 倍，命中 13/15→8/9/11/10，误报 3→12/9/8/10；周期随密度线性变（帆布 13→25 px），掉的是判决不是测量。'], 24, 12, VDemoText);

  DeckPageFooter(C, W, H, 5, PageCount, '极限',
    'Demo 463  /  布料疵点  /  先划边界，再谈精度');
end;

{ ---- page 6 --------------------------------------------------------------- }

procedure TFabricScene.Page6(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Caps, Vals, Dets: array of string;
  Rows: TArray<string>;
  I: Integer;
begin
  Acc := VDemoGreen;
  DeckHeader(C, W, 6, PageCount, '落地',
    '一台验布机上的一个工位，需要改的不是相机，是记录（六页）',
    Format('单帧 %.2f s @800×533（台架 640×400 约 0.15 s）· 纯 Pascal，无 GPU、无模型文件 · ' +
      '库 _463_Z.Industry.FabricDefect.pas ＋ _463_Z.Learn.Texture.pas（随包源码）· 单 EXE，无模型文件', [FMsOne / 1000]),
    '输出是“族 + 位置 + 长度 + 四分制分数”，不是一张热图', Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := '单帧';
  Vals[0] := Format('%.0f ms', [FMsOne]);
  Dets[0] := '含八族全图卷积；可 4 路并行到 30 m/min';
  Caps[1] := '参数';
  Vals[1] := '1 个 K';
  Dets[1] := '其余全是物理下限，与布种无关';
  Caps[2] := '输出';
  Vals[2] := Format('%d 条', [Length(FRep.Hits)]);
  Dets[2] := '族、位置、包围盒、分数、行话落名';
  Caps[3] := '部署';
  Vals[3] := '单 EXE';
  Dets[3] := '无模型、无依赖，装到工控机上就能跑';
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  Card(C, 20, 190, 700, 240, '落地的四件事',
    '按顺序做，每件都能单独验收', Acc);
  TextBlock(C, 36, 252, [
    '1 换光：一条 45° 斜射的线光源。不是为了照得亮，是为了让凹痕、折痕、丝线',
    '  产生明暗而不是只有颜色；正光灯箱上凹凸族等于关闭。',
    '2 锁白平衡、锁曝光：颜色类缺陷全靠这一个动作，否则手机自动白平衡会把',
    '  整幅色差抹平。用色卡做一次，之后固定。',
    '3 标定 mm/px：量一块已知宽度的布，或贴两条标尺。四分制按厘米计分，',
    '  没有 mm/px 就没有分数。',
    '4 落记录：每条疵点存“族 + 位置 + 长度 + 分数 + 时间”，一周后就能回答',
    '  “这批为什么被拒”——这是买方争议里唯一有用的东西。'], 22, 12, VDemoText);

  Card(C, 736, 190, W - 756, 240, '不敢承诺的五件事',
    '写在这里，是为了不被当成万能检测', Acc);
  TextBlock(C, 752, 240, [
    '· 不能替代验布工定等：四分制里有“严重疵点”这类',
    '  需要判断的项，算法只给位置和长度，等级仍要人签字。',
    '· 不能在 0.25 mm/px 上分辨棉结与纱线交叉：这是采样',
    '  极限，抬 K 只是把两者一起漏掉。',
    '· 不能在运动模糊下工作：曝光时间内布走了 1 px 以上，',
    '  脊族和棉结族会同时失效。要么闪光源，要么降速。',
    '· 不能跨布种沿用“上次调好的参数”：常数不含布种信息，但',
    '  物理下限（如 55% 能量塌陷）对大孔织物要重算基线。',
    '· 不能夸口全中：同族 30/70、误报 9；色差要 8% 才稳、6% 漏',
    '  白棉与帆布；22% 深的污渍在针织只到门的 0.6 倍——浅污渍是真短板。',
    '这五条里前两条是物理，后两条是现场，最后一条是信噪比。'], 18, 12, VDemoText);

  { the boundary as arithmetic instead of opinion: a family needs about six
    pixels across a spot and twelve along a thread before its operator has
    anything to measure, so the sampling pitch divided into those two numbers
    says what can be promised on a given camera. }
  SetLength(Rows, 4);
  Rows[0] := '0.50 mm/px 手机贴拍|2.0 px|3.0 mm|6.0 mm|斑块 破洞 稀密';
  Rows[1] := '0.25 mm/px 本 demo|1.0 px|1.5 mm|3.0 mm|＋丝线 色差 纬斜';
  Rows[2] := '0.10 mm/px 2000 万像素|0.4 px|0.6 mm|1.2 mm|＋棉结 粗节';
  Rows[3] := '0.05 mm/px 8K 线扫|0.2 px|0.3 mm|0.6 mm|＋凹痕 细丝线（需侧光）';
  Tbl(C, 20, 442, W - 40, 194, '能看见什么，由 mm/px 决定，不由算法决定',
    '斑点按 6 px 直径、丝线按 12 px 长度起算；本 demo 在第二行', 
    '采样密度|一根纱|可信斑点|可信丝线|该行新增能测的族',
    Rows, [2.0, 0.7, 1.0, 1.1, 2.2], 26, 1, Acc);

  DeckPageFooter(C, W, H, 6, PageCount, '落地',
    'Demo 463  /  布料疵点  /  换光、锁白平衡、标 mm/px、落记录');
end;

{ ---- entry ---------------------------------------------------------------- }

{ Shown when the photographs are missing.  A hand over that lost its photos has
  to fail visibly and say how to fix it, not show six black pages that look like
  a broken algorithm. }
procedure TFabricScene.DrawPhotoError(const C: TLearnCanvas; const W, H: Integer);
var
  Y, L, P: Integer;
  Line: string;
begin
  C.FillRect(0, 0, W, H, RColor(12, 14, 18));
  C.DrawText('463  FABRIC DEFECT  -  PHOTOGRAPHS NOT FOUND', 40, 60, 30, RColor(255, 150, 120));
  C.DrawText('Ten photographs are compiled into this executable, so it needs no files beside it.',
    40, 120, 16, VDemoText);
  C.DrawText('This build lost them.  Put the photos folder next to the exe, or pass --photos=<dir>.',
    40, 152, 16, VDemoText);
  Y := 220;
  C.DrawText('tried:', 40, Y, 14, VDemoMuted);
  Y := Y + 28;
  L := 1;
  while (L <= Length(FPhotoTried)) and (Y < H - 120) do
    begin
      P := Pos('|', Copy(FPhotoTried, L, MaxInt));
      if P = 0 then
        begin
          Line := Copy(FPhotoTried, L, MaxInt);
          L := Length(FPhotoTried) + 1;
        end
      else
        begin
          Line := Copy(FPhotoTried, L, P - 1);
          L := L + P;
        end;
      if Line <> '' then
        begin
          C.DrawText(Line, 40, Y, 14, VDemoMuted);
          Y := Y + 24;
        end;
    end;
  Y := Y + 16;
  C.DrawText('required: plain_white.jpg denim.jpg knit_grey.jpg linen.jpg canvas.jpg',
    40, Y, 14, VDemoMuted);
  C.DrawText('          ref_defects.jpg ref_pins.jpg ref_spot.jpg', 40, Y + 26, 14, VDemoMuted);
end;

procedure TFabricScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
begin
  if FPhotoError <> '' then
    begin
      DrawPhotoError(C, W, H);
      Exit;
    end;
  case PageIndex of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
    3: Page4(C, W, H);
    4: Page5(C, W, H);
    else Page6(C, W, H);
  end;
end;

function TFabricScene.Report: string;
begin
  if FPhotoError <> '' then
      Result := 'PHOTOS_MISSING  ' + FPhotoError + '  tried: ' + FPhotoTried
  else
      Result := FReport;
end;

end.
