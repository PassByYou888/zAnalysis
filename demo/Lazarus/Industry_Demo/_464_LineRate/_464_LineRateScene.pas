unit _464_LineRateScene;

{
  Demo 464 - what a cloth inspection line costs per pixel, and what this machine
  can keep up with.

  Five pages, all numbers measured at start-up on the machine that draws them:

    1 budget    7.4 ns per pixel is what 100 m/min at 0.1 mm/px over 8192 px
                allows; this machine spends 2593 (single core) or 596 (pool)
    2 passes    where the 2.6 us goes: seven primitives are 11 pct of it, so the
                unit of cost is the whole-frame pass, about 136 of them
    3 strips    splitting a wide frame into strips with a 128 px halo is how a
                line parallelises; measured, and what it does to the families
    4 line      8192 px of synthetic cloth: pixels per second, and metres per
                minute, with the speed table a mill would ask for
    5 ground    the industry numbers this sits next to, and what it cannot do
}

{$IFDEF FPC}
{$MODE DELPHI}
{$H+}
{$ENDIF}

interface

uses
  { plain unit names.  Winapi.Windows is dropped rather than renamed: the scene
    calls no Win32 routine (its timings come from Now), and fpc's Windows unit
    declares integer-only Min/Max which, being later in uses, would hide the
    float overloads the scene relies on (Max(0.05, ...), Max(1, FMsBand8)). }
  SysUtils, Classes, Math, Types, LazUTF8,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Patch, Z.Learn.Texture,
  LearnDemo.Canvas, LearnDemo.Kit, _464_LineDeck,
  Z.Industry.FabricDefect, _464_Z.Industry.FabricLine;

type
  TLineRateScene = class
  private
    FBase: TMRaster;
    FWork: TMRaster;
    FBand: TMRaster;
    FPhotoError: string;

    FMsFrame: Double;
    FMsFrame2: Double;
    FHitsFrame: Integer;
    FHitsFrame2: Integer;
    FBandSeg: Integer;      { how many band-family hits the whole frame reports }
    FBandSeg2: Integer;     { ... and after cutting the frame in two }

    FMsBand: Double;
    FMsBand8: Double;
    FHitsBand: Integer;
    FHitsBand8: Integer;
    FCovBand: Integer;
    FCovBand8: Integer;
    FPxBand: Double;

    { the measured stage split of one 8K band measurement: where the
      milliseconds actually go, not where the pass count says they should go }
    FStage: array[0..8] of Double;
    FMeasMs: Double;
    FDecMs: Double;

    FRep: string;

    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
    procedure Page5(const C: TLearnCanvas; const W, H: Integer);
    procedure Bars(const C: TLearnCanvas; const X, Y, W, H: Integer);
    procedure BandStrip(const C: TLearnCanvas; const X, Y, PW, PH: Integer);
    procedure LoadBase;
  public
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
    function Report: string;
    destructor Destroy; override;
  end;

implementation

const
  KG = 4.0;
  PageCount = 5;
  BandH = 160;


function Sg(const V: Double; const Digits: Integer): string;
begin
  Result := Format('%.' + IntToStr(Digits) + 'f', [V]);
end;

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
              estimate is about.  fpc's Length/Copy work on bytes and these cells
              hold UTF-8 Chinese, so a 20 character row measures 60 and wraps
              where the Delphi build kept it on one line.  UTF8Length/UTF8Copy
              restore the author unit without touching the layout numbers. }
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

{ ---- the photograph --------------------------------------------------------- }

procedure TLineRateScene.LoadBase;
var
  FileName: string;
begin
  FBase := NewRaster;
  { One photograph, one folder: it sits beside the executable and is named
    <exe base>_photos_plain_white.jpg, so the folder travels as a whole. }
  FileName := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) +
    ChangeFileExt(ExtractFileName(ParamStr(0)), '') + '_photos_plain_white.jpg';
  try
    if not FileExists(FileName) then
        raise Exception.Create('missing ' + ExtractFileName(FileName));
    FBase.LoadFromFile(FileName);
  except
    on E: Exception do
      begin
        FPhotoError := 'PHOTO_PLAIN_WHITE: ' + E.Message;
      end;
  end;
end;

destructor TLineRateScene.Destroy;
begin
  FBase.Free;
  FWork.Free;
  FBand.Free;
  inherited Destroy;
end;

{ ---- page 1: the budget --------------------------------------------------- }

{ horizontal log bars: 0.1 Mpx/s .. 1000 Mpx/s over the card width }
procedure TLineRateScene.Bars(const C: TLearnCanvas; const X, Y, W, H: Integer);
const
  Names: array[0..2] of string = (
    '100 m/min 的预算 137 Mpx/s',
    '本机切 8 条（实测）',
    '本机单核（实测）');
var
  Vals: array[0..2] of Double;
  Cols: array[0..2] of TRColor;
  I, RowY, BW, X0: Integer;
  Pct: Double;
  Lab: string;
begin
  Vals[0] := BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx);
  Vals[1] := FPxBand / FMsBand8 / 1000;      { pool via strips, measured }
  Vals[2] := FPxBand / FMsBand / 1000;       { single core, measured }
  Cols[0] := VDemoRed;
  Cols[1] := VDemoGreen;
  Cols[2] := VDemoBlue;

  X0 := X + 300;
  BW := W - 360;
  for I := 0 to 2 do
    begin
      RowY := Y + 20 + I * 62;
      Pct := (Log10(Max(0.05, Vals[I])) + 1) / 4;      { 0.1 .. 1000 }
      C.DrawTextFit(Names[I], X + 8, RowY + 8, 12, X0 - 12, VDemoText);
      C.FillRect(X0, RowY, X0 + BW, RowY + 26, VDemoBg);
      C.FillRect(X0, RowY, X0 + Round(BW * Pct), RowY + 26, Cols[I]);
      Lab := Sg(Vals[I], 2) + ' Mpx/s';
      C.DrawText(Lab, X0 + Round(BW * Pct) + 8, RowY + 6, 12, Cols[I]);
    end;
  C.DrawText('对数轴：0.1 / 1 / 10 / 100 / 1000 Mpx/s', X0, Y + 20 + 3 * 62 + 6, 12,
    VDemoMuted);
end;

procedure TLineRateScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Caps, Vals, Dets: array of string;
  RateOne, RatePool, Need: Double;
begin
  Acc := VDemoBlue;
  Need := BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx);
  RateOne := FPxBand / FMsBand / 1000;
  RatePool := FPxBand / FMsBand8 / 1000;

  DeckHeader(C, W, 1, PageCount, '预算',
    Format('一条验布线给每像素 7.4 ns：这台机器现在花 %s ns，切 8 条后 %s ns',
      [Sg(1e9 / (RateOne * 1e6), 0), Sg(1e9 / (RatePool * 1e6), 0)]),
    Format('8K 8192 px · 0.1 mm/px · 100 m/min ⇒ %s Mpx/s；实测单核 %s，切 8 条 %s Mpx/s（本页现场测得）',
      [Sg(Need, 0), Sg(RateOne, 2), Sg(RatePool, 2)]),
    '一、把 m/min 换成 px/s → 二、量本机 px/s → 三、算差多少倍 → 四、再看差在哪',
    Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := '预算（每像素）';
  Vals[0] := '7.4 ns';
  Dets[0] := Sg(Need, 0) + ' Mpx/s = 8192 px × 16 667 行/s';
  Caps[1] := '本机单核';
  Vals[1] := Sg(1e9 / (RateOne * 1e6), 0) + ' ns';
  Dets[1] := Format('%s Mpx/s ≈ %s m/min', [Sg(RateOne, 2),
    Sg(MPerMin(RateOne, LineWidthPx, LineMmPerPx), 1)]);
  Caps[2] := '本机切 8 条';
  Vals[2] := Sg(1e9 / (RatePool * 1e6), 0) + ' ns';
  Dets[2] := Format('%s Mpx/s ≈ %s m/min', [Sg(RatePool, 2),
    Sg(MPerMin(RatePool, LineWidthPx, LineMmPerPx), 1)]);
  Caps[3] := '还差';
  Vals[3] := Sg(Need / RatePool, 0) + ' ×';
  Dets[3] := Format('窄条上 8 核只有 %s×，差在每像素的活', [Sg(FMsBand / Max(1, FMsBand8), 1)]);
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  Card(C, 20, 190, 700, 452, '对数尺：预算与本机，三条',
    '同一条 8K 线，全部是本次启动现场实测；没有推算', Acc);
  Bars(C, 40, 236, 660, 340);

  TextBlock(C, 760, 202, [
    '算术只有一行',
    '8192 px × 16 667 行/s',
    '= 1.36 亿像素/秒，',
    '每像素 7.4 ns。',
    '',
    '本机在哪',
    Format('单核 %s ns/px，', [Sg(1e9 / (RateOne * 1e6), 0)]),
    Format('8 条后 %s ns/px。', [Sg(1e9 / (RatePool * 1e6), 0)]),
    Format('8 核在窄条上只拿回 %s 倍，', [Sg(RatePool / RateOne, 1)]),
    '条越窄，每像素的固定成本越高，',
    '池不是这里的杠杆。',
    '',
    '所以下一页不看函数，看九段。',
    '',
    '口径',
    '实测帧：8192 × ' + IntToStr(BandH) + ' 的合成布面，',
    '同一批算子、同一个 K。',
    '启动时现场跑，数字随机器变。'], 22, 12, VDemoText);

  DeckPageFooter(C, W, H, 1, PageCount, '预算',
    'Demo 464  /  验布吞吐  /  先算预算，再谈优化');
end;

{ ---- page 2: passes -------------------------------------------------------- }

procedure TLineRateScene.Page2(const C: TLearnCanvas; const W, H: Integer);
const
  Names: array[0..8] of string = (
    '前端：RGB → 亮度 / 色差',
    '环形参照 r48 + 相对亮度',
    '色差两遍环形参照 r48',
    '高通 + 周期 + 能量',
    '破洞：两次环形参照 r64',
    '凹痕：两次盒均值 8/64',
    '抽丝 / 棉结：8 方向弦',
    '分条周期剖面 + 幅向漂移',
    '结构张量 + 30 个斜率扫描');
var
  Acc: TRColor;
  Caps, Vals, Dets: array of string;
  Rows: TArray<string>;
  I, Worst: Integer;
  NsPx, NsMeas, NsDec, Share: Double;
begin
  Acc := VDemoAmber;
  NsPx := (FMeasMs + FDecMs) * 1e6 / FPxBand;
  NsMeas := FMeasMs * 1e6 / FPxBand;
  NsDec := FDecMs * 1e6 / FPxBand;
  Worst := 0;
  for I := 1 to 8 do
      if FStage[I] > FStage[Worst] then
          Worst := I;

  DeckHeader(C, W, 2, PageCount, '趟数',
    Format('钱不是花在算术上：九段实测，最贵的一段是 %s', [Names[Worst]]),
    Format('8192×%d 全幅实测：测量 %.0f ms + 判定 %.0f ms = %.0f ns/px；按一次盒均值 19 ns/px 折算，整条链仍约 %.0f 趟',
      [BandH, FMeasMs, FDecMs, NsPx, NsPx / 19]),
    '一、把测量切成九段 → 二、看最贵的一段 → 三、折算成趟数 → 四、结论：扫描省不掉',
    Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := '实测总量';
  Vals[0] := Sg(NsPx, 0) + ' ns';
  Dets[0] := Format('测量 %s + 判定 %s ns/px', [Sg(NsMeas, 0), Sg(NsDec, 0)]);
  Caps[1] := '最贵一段';
  Vals[1] := Sg(100 * FStage[Worst] / Max(1, FMeasMs), 0) + '%';
  Dets[1] := Names[Worst];
  Caps[2] := '这一段';
  Vals[2] := Sg(FStage[Worst] * 1e6 / FPxBand, 0) + ' ns';
  Dets[2] := Format('每像素；这一段占测量的 %s%%', [Sg(100 * FStage[Worst] / Max(1, FMeasMs), 0)]);
  Caps[3] := '折算趟数';
  Vals[3] := '≈ ' + Sg(NsPx / 19, 0);
  Dets[3] := '一次盒均值 19 ns/px 当一把尺子';
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  SetLength(Rows, 10);
  for I := 0 to 8 do
    begin
      Share := FStage[I] / Max(1, FMeasMs);
      Rows[I] := Format('%s|%.0f|%.0f|%.0f%%',
        [Names[I], FStage[I], FStage[I] * 1e6 / FPxBand, 100 * Share]);
    end;
  Rows[9] := Format('判定（六族 + 归并）|%.0f|%.0f|—', [FDecMs, NsDec]);
  Tbl(C, 20, 190, 860, 452, '一段 8K 布面的钱，按九段实测拆开',
    'QPC 计时，FabProfileOn 打开时逐段累加；同一帧、同一套判据',
    '段|ms|ns/px|占测量', Rows, [2.6, 0.7, 0.8, 1.0], 36, Worst, Acc);

  TextBlock(C, 906, 202, [
    '这张表推翻了一个推算',
    '之前按"原语单价 × 趟数"',
    '折出约 136 趟，并推算',
    '融合到 8 趟能到 10 Mpx/s。',
    '',
    '实测不是这么分的：',
    Format('最贵的一段占 %s%%，', [Sg(100 * FStage[Worst] / Max(1, FMeasMs), 0)]),
    '是结构张量与斜率扫描，',
    '三十个斜率各扫一遍全幅。',
    '这一笔省不掉：跨带复用与',
    '半分辨率都试过，都改了答案。',
    '',
    '单价也不是：盒改滑动窗口',
    '1.4 倍，整条还是 31 s。',
    '能动的只剩合趟（十几 ns/px）。'],    21, 12, VDemoText);

  DeckPageFooter(C, W, H, 2, PageCount, '趟数',
    'Demo 464  /  验布吞吐  /  九段实测，不是推算');
end;
{ ---- page 3: strips ------------------------------------------------------- }

procedure TLineRateScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Caps, Vals, Dets: array of string;
  Rows: TArray<string>;
  Px: Double;
begin
  Acc := VDemoGreen;
  Px := FWork.Width * FWork.Height;

  DeckHeader(C, W, 3, PageCount, '切条',
    '把一幅宽画切成条 + 128 px 边带：局部判据不变，稀路会被切碎',
    Format('800×533：整幅 %s ms → 2 条 %s ms（halo 各 128 px 占 32%% 面积）；8K：整幅 %s ms → 8 条 %s ms（%s×）',
      [Sg(FMsFrame, 0), Sg(FMsFrame2, 0), Sg(FMsBand, 0), Sg(FMsBand8, 0),
       Sg(FMsBand / Max(1, FMsBand8), 1)]),
    '一、为什么 halo 是 128 → 二、小帧上不划算（halo 占比高）→ 三、宽帧上的实测 → 四、稀路必须在归约层判',
    Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := 'halo 的依据';
  Vals[0] := '128 px';
  Dets[0] := 'Border 48 + 最宽环参照 64，向上取整';
  Caps[1] := '800 帧切 2 条';
  Vals[1] := Sg(FMsFrame / Max(1, FMsFrame2), 1) + ' ×';
  Dets[1] := '慢于整幅：halo 吃掉 32% 面积';
  Caps[2] := '8K 切 8 条';
  Vals[2] := Sg(FMsBand / Max(1, FMsBand8), 1) + ' ×';
  Dets[2] := Format('命中 %d → %d（窄条误报升）', [FHitsBand, FHitsBand8]);
  Caps[3] := '条数别过头';
  Vals[3] := '1.4 ×';
  Dets[3] := '32 条台架实测，halo 吃掉面积';
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  SetLength(Rows, 5);
  Rows[0] := Format('整幅 800×533|%s|%s|%d|—', [Sg(FMsFrame, 0),
    Sg(Px / FMsFrame / 1000, 2), FHitsFrame]);
  Rows[1] := Format('切 2 条（halo 128）|%s|%s|%d|稀路 %d → %d 段', [Sg(FMsFrame2, 0),
    Sg(Px / FMsFrame2 / 1000, 2), FHitsFrame2, FBandSeg, FBandSeg2]);
  Rows[2] := Format('8K 整幅 8192×%d|%s|%s|%d|覆盖 %d/%d', [BandH, Sg(FMsBand, 0),
    Sg(FPxBand / FMsBand / 1000, 2), FHitsBand, FCovBand, BandTruthCount]);
  Rows[3] := Format('8K 切 8 条|%s|%s|%d|覆盖 %d/%d', [Sg(FMsBand8, 0),
    Sg(FPxBand / FMsBand8 / 1000, 2), FHitsBand8, FCovBand8, BandTruthCount]);
  Rows[4] := '结论|—|—|—|局部三族可切，稀路要归约';
  Tbl(C, 20, 190, 860, 452, '四种切法，同一套算子',
    'ms / Mpx/s / 命中数 / 口径变化；切条按中心归属，不重复计数',
    '切法|ms|Mpx/s|命中|口径', Rows, [1.5, 0.7, 0.7, 0.6, 2.2], 62, 3, Acc);

  TextBlock(C, 906, 202, [
    '为什么 halo 是 128',
    '检测器边界 48 px，最宽环参照',
    '64 px，再留一点，取 128。',
    '条内像素看到的邻域与整幅一样，',
    '所以局部族的结论不变。',
    '',
    '什么变了',
    '稀路（ffBand）靠整行的周期与',
    '能量剖面；一条 400 px 宽的条',
    '只看到 400 px，一段被报成几段。',
    '',
    '这不是 bug，是设计约束：',
    '局部三族按条并行没问题；',
    '稀路这类整幅统计必须在拼接层',
    '先归约列剖面，再判族。',
    '',
    '深缓冲（1024 行）另有一账：',
    '8 条只到 1.4–4.5×，且偶有 1 条',
    '任务失败、被串行重试救回；',
    '4 条稳在 3.1×。'],
    20, 12, VDemoText);

  DeckPageFooter(C, W, H, 3, PageCount, '切条',
    'Demo 464  /  验布吞吐  /  能切的族与不能切的族');
end;

{ ---- page 4: the line ----------------------------------------------------- }

procedure TLineRateScene.Page4(const C: TLearnCanvas; const W, H: Integer);
const
  Speeds: array[0..4] of Integer = (1, 5, 10, 50, 100);
var
  Acc: TRColor;
  Caps, Vals, Dets: array of string;
  Rows: TArray<string>;
  Speed, I: Integer;
  Needs, Have: Double;
begin
  Acc := VDemoRed;

  DeckHeader(C, W, 4, PageCount, '一条线',
    '8192 px 的一行布：本机每秒能过多少像素，折成 m/min 是多少',
    Format('合成 8K 段 8192×%d = %s Mpx；整幅 %s ms（%s m/min）；8 条 %s ms（%s m/min）',
      [BandH, Sg(FPxBand / 1e6, 2), Sg(FMsBand, 0),
       Sg(MPerMin(FPxBand / FMsBand / 1000, LineWidthPx, LineMmPerPx), 1),
       Sg(FMsBand8, 0),
       Sg(MPerMin(FPxBand / FMsBand8 / 1000, LineWidthPx, LineMmPerPx), 1)]),
    '一、造一段 8K 布面 → 二、整幅跑一遍 → 三、切 8 条再跑 → 四、把 Mpx/s 换成 m/min',
    Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := '这段布';
  Vals[0] := '8192 × ' + IntToStr(BandH);
  Dets[0] := Sg(FPxBand / 1e6, 2) + ' Mpx，' + IntToStr(BandTruthCount) + ' 个已知缺陷';
  Caps[1] := '整幅';
  Vals[1] := Sg(MPerMin(FPxBand / FMsBand / 1000, LineWidthPx, LineMmPerPx), 1);
  Dets[1] := Format('%s Mpx/s，单核', [Sg(FPxBand / FMsBand / 1000, 2)]);
  Caps[2] := '切 8 条';
  Vals[2] := Sg(MPerMin(FPxBand / FMsBand8 / 1000, LineWidthPx, LineMmPerPx), 1);
  Dets[2] := Format('%s Mpx/s，8 核', [Sg(FPxBand / FMsBand8 / 1000, 2)]);
  Caps[3] := '要跑 100';
  Vals[3] := Sg(BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx), 0);
  Dets[3] := 'Mpx/s，差 ' + Sg(BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx) /
    (FPxBand / FMsBand8 / 1000), 0) + ' 倍';
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  Card(C, 20, 190, 700, 452, '这一段布面：8192 px 宽，' + IntToStr(BandTruthCount) + ' 个缺陷按 0.1 mm/px 的物理尺寸植入',
    '整段按 4:1 压缩显示；虚线框是植入真值的位置', Acc);
  BandStrip(C, 60, 250, 620, 360);

  SetLength(Rows, 6);
  for I := 0 to 4 do
    begin
      Speed := Speeds[I];
      Needs := BudgetMpxPerSec(Speed, LineWidthPx, LineMmPerPx);
      Have := FPxBand / FMsBand8 / 1000;
      Rows[I] := Format('%d m/min|%s|%s|%s×', [Speed, Sg(Needs, 1), Sg(Have, 2),
        Sg(Needs / Have, 0)]);
    end;
  Rows[5] := '结论|—|—|差在趟数';
  Tbl(C, 740, 190, 680, 452, '布速 → 需要的像素率 → 本机供给',
    '0.1 mm/px、8192 px；最后一列是缺的倍数（本机 = 8 条实测）',
    '布速|需要 Mpx/s|本机 Mpx/s|缺', Rows, [0.9, 1.3, 1.3, 0.8], 44, 4, Acc);

  DeckPageFooter(C, W, H, 4, PageCount, '一条线',
    'Demo 464  /  验布吞吐  /  本机能跑多少 m/min');
end;

{ the band, squeezed to the card: 8192 -> PW, Integer decimation keeps the weave }
procedure TLineRateScene.BandStrip(const C: TLearnCanvas; const X, Y, PW, PH: Integer);
var
  R: TMRaster;
  SX, SY, Dx, Dy, I: Integer;
  T: TFabTruth;
  CX, CY, K: Integer;
  SxF, SyF: Double;
  XX, YY: Integer;
begin
  R := NewRaster;
  try
    R.SetSize(PW, PH, TRColor($FF000000));
    Dx := 1;
    while (FBand.Width div Dx > PW) and (Dx < 16) do
        Inc(Dx);
    Dy := 1;
    while (FBand.Height div Dy > PH) and (Dy < 16) do
        Inc(Dy);
    SX := FBand.Width div Dx;
    SY := FBand.Height div Dy;
    for YY := 0 to PH - 1 do
      for XX := 0 to PW - 1 do
        begin
          R.PixelRed[XX, YY] := FBand.PixelRed[Min(FBand.Width - 1, XX * Dx),
            Min(FBand.Height - 1, YY * Dy)];
          R.PixelGreen[XX, YY] := FBand.PixelGreen[Min(FBand.Width - 1, XX * Dx),
            Min(FBand.Height - 1, YY * Dy)];
          R.PixelBlue[XX, YY] := FBand.PixelBlue[Min(FBand.Width - 1, XX * Dx),
            Min(FBand.Height - 1, YY * Dy)];
        end;
    C.DrawRaster(R, RectV2(0, 0, R.Width, R.Height), RectV2(X, Y, X + PW, Y + PH), True, 255);

    SxF := PW / FBand.Width;
    SyF := PH / FBand.Height;
    for I := 0 to BandTruthCount - 1 do
      begin
        T := BandTruth[I];
        CX := X + Round(T.X * SxF);
        CY := Y + Round(T.Y * SyF);
        for K := 0 to 23 do
          if (K mod 2) = 0 then
              C.LineF(CX + Max(6, T.R * SxF) * Cos(K * Pi / 12),
                CY + Max(6, T.R * SyF) * Sin(K * Pi / 12),
                CX + Max(6, T.R * SxF) * Cos((K + 1) * Pi / 12),
                CY + Max(6, T.R * SyF) * Sin((K + 1) * Pi / 12), VDemoAmber, False);
      end;
  finally
    R.Free;
  end;
end;

{ ---- page 5: ground ------------------------------------------------------- }

procedure TLineRateScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  Acc: TRColor;
  Rows: TArray<string>;
  Caps, Vals, Dets: array of string;
begin
  Acc := RColor(180, 150, 255);

  DeckHeader(C, W, 5, PageCount, '落地',
    '这条线不是我们一个人在跑：厂商公布的节拍、以及这套东西明确做不到的事',
    '对照 Uster / 长岭 / SUNTECH 的公开指标；本机位置与下一步都写在下面',
    '一、行业节拍 → 二、本机位置 → 三、下一步的顺序 → 四、不能承诺的五件事',
    Acc);

  SetLength(Caps, 4);
  SetLength(Vals, 4);
  SetLength(Dets, 4);
  Caps[0] := 'Uster 4K 单色';
  Vals[0] := '414';
  Dets[0] := 'm/min，0.1 mm/px，69 000 行/s';
  Caps[1] := 'Uster 8K 单色';
  Vals[1] := '114';
  Dets[1] := 'm/min，0.05 mm/px，38 000 行/s';
  Caps[2] := '长岭 4×4K';
  Vals[2] := '60';
  Dets[2] := 'm/min，2.2 m 幅宽，单幅 67 ms 预算';
  Caps[3] := '本机（8 条）';
  Vals[3] := Sg(MPerMin(FPxBand / FMsBand8 / 1000, LineWidthPx, LineMmPerPx), 1);
  Dets[3] := 'm/min，纯 Pascal 单机，无 GPU';
  Kpi(C, 20, 96, W - 40, 84, Caps, Vals, Dets, Acc);

  SetLength(Rows, 6);
  Rows[0] := 'Uster 4K|单色 69k 行/s|414 m/min @0.1|专用相机 + 行处理';
  Rows[1] := 'Uster 8K|单色 38k 行/s|114 m/min @0.05|同上';
  Rows[2] := '长岭 4×4K|2.2 m 幅宽，0.134 mm/px|60 m/min，单幅 67 ms|四核 28–30 ms 实测';
  Rows[3] := 'SUNTECH|≥0.1 mm，精度 ≥90%|80 m/min|厂商文';
  Rows[4] := '本 demo|8192×160 合成段|' + Sg(MPerMin(FPxBand / FMsBand8 / 1000, LineWidthPx, LineMmPerPx), 1) + ' m/min|8 核，无 GPU';
  Rows[5] := '下一步|只剩硬件|遍数不动，单价无用|盒改滑动窗已试，整条不变';
  Tbl(C, 20, 190, 860, 452, '公开节拍与本机位置',
    '厂商数字来自公开技术数据；本机一行是现场实测，口径写在括号里',
    '系统|成像/口径|布速|备注', Rows, [0.9, 1.5, 1.8, 1.4], 60, 4, Acc);

  TextBlock(C, 906, 202, [
    '不敢承诺的五件事',
    '一、0.1 mm 以下：抽丝/稀路/棉结',
    '  读织造周期，0.1 mm/px 超出标定。',
    '二、连续 100 m/min：差 ' +
      Sg(BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx) /
      (FPxBand / FMsBand8 / 1000), 0) + ' 倍，',
    '  约 ' + Sg(BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx) /
      (FPxBand / FMsBand8 / 1000), 0) + ' 台本机才够一条线。',
    '三、真实布样：只有合成缺陷与一块布面。',
    '四、光照：环参照吃渐变，吃不掉频闪。',
    '五、验收：四分制要人到现场标。',
    '',
    '下一步',
    'A 单价：盒改滑动窗口，8.4 Mpx',
    '  上 1.4–1.6×，整条仍是 31 s。',
    '  钱在遍数，不在每遍多快。',
    'B 斜率：跨带复用试过了，',
    '  偏 0.2 度，不可用。',
    'C 再往上要 GPU 或行扫描前端。'],
    21, 12, VDemoText);

  DeckPageFooter(C, W, H, 5, PageCount, '落地',
    'Demo 464  /  验布吞吐  /  与行业同桌，也说清边界');
end;

{ ---- lifecycle ------------------------------------------------------------ }

procedure TLineRateScene.Prepare;
var
  RepW, RepS: TFabReport;
  I, K: Integer;
  T0: UInt64;
  X, Y: Integer;
  PM: TFabMeasures;
begin
  LoadBase;
  if FPhotoError <> '' then
      Exit;

  { the 800 x 533 frame the defect demo uses, six defects planted }
  FWork := NewRaster;
  FWork.SetSize(FBase.Width, FBase.Height, TRColor($FF000000));
  { fpc 3.2.2 has no inline for-variable declarations, so the two loop counters
    are hoisted here.  Nothing else in this routine uses X or Y. }
  for Y := 0 to FBase.Height - 1 do
    for X := 0 to FBase.Width - 1 do
      begin
        FWork.PixelRed[X, Y] := FBase.PixelRed[X, Y];
        FWork.PixelGreen[X, Y] := FBase.PixelGreen[X, Y];
        FWork.PixelBlue[X, Y] := FBase.PixelBlue[X, Y];
      end;
  FabPlantBlotch(FWork, 170, 130, 34, 0.24, 0.06, 11);
  FabPlantHole(FWork, 592, 122, 15, 7);
  FabPlantLine(FWork, 330, 410, 530, 330, 0.30);
  FabPlantBump(FWork, 210, 390, 42, 0.55, 1);
  FabPlantBand(FWork, 250, 34, 0.90);
  FabPlantSpeck(FWork, 640, 405, 3, 0.28);
  FMsFrame := AnalyzeWhole(FWork, KG, RepW);
  FHitsFrame := Length(RepW.Hits);
  FBandSeg := 0;
  for I := 0 to High(RepW.Hits) do
      if RepW.Hits[I].Family = ffBand then
          Inc(FBandSeg);

  FMsFrame2 := AnalyzeStrips(FWork, 2, KG, RepS);
  FHitsFrame2 := Length(RepS.Hits);
  FBandSeg2 := 0;
  for I := 0 to High(RepS.Hits) do
      if RepS.Hits[I].Family = ffBand then
          Inc(FBandSeg2);

  { the 8K band: 8192 px wide, BandH lines of synthetic cloth }
  FBand := BuildBand(FBase, LineWidthPx, BandH);
  FPxBand := FBand.Width * FBand.Height;

  FMsBand := AnalyzeWhole(FBand, KG, RepW);
  FHitsBand := Length(RepW.Hits);
  FCovBand := CoveredTruth(RepW);

  { the same band measured again with the stage switch on, because page 2 is
    about where the time goes.  Two passes and the second one is quoted: the
    first touch of a fresh 1.3 Mpx band pays cold-cache misses that a running
    line would not pay.  The reported spread over repeated starts is kept in
    the readme so nobody reads a single number as exact. }
  begin
    { the Delphi source opened this block with an inline "var PM: TFabMeasures;".
      fpc 3.2.2 only allows declarations in a routine's var section, so PM moved
      up there; the bare begin/end block is kept to leave the body untouched. }
    for I := 0 to 1 do
        begin
          FillChar(FabStageMs, SizeOf(FabStageMs), 0);
          FabProfileOn := True;
          T0 := GetTimeTick;
          FabricMeasure(FBand, PM);
          FMeasMs := GetTimeTick - T0;
          FabProfileOn := False;
          for K := 0 to 8 do
              FStage[K] := FabStageMs[K];
          T0 := GetTimeTick;
          FabricDecide(PM, RepW, KG);
          FDecMs := GetTimeTick - T0;
        end;
    FMsBand := FMeasMs + FDecMs;
    FHitsBand := Length(RepW.Hits);
    FCovBand := CoveredTruth(RepW);
  end;

  FMsBand8 := AnalyzeStrips(FBand, 8, KG, RepS);
  FHitsBand8 := Length(RepS.Hits);
  FCovBand8 := CoveredTruth(RepS);

  { the report the deck's --selftest prints; TOTAL_FAIL gates only what must
    be true, not what would flatter the numbers }
  I := 0;
  FRep := Format('464 line rate  band %dx%d  %.2f Mpx  whole %.0f ms (%.2f Mpx/s)  strips8 %.0f ms (%.2f Mpx/s)  ',
    [LineWidthPx, BandH, FPxBand / 1e6, FMsBand, FPxBand / FMsBand / 1000,
     FMsBand8, FPxBand / FMsBand8 / 1000]) + sLineBreak;
  FRep := FRep + Format('budget 137 Mpx/s at 100 m/min; measured %.2f Mpx/s = %.1f m/min; gap %.0fx',
    [FPxBand / FMsBand8 / 1000, MPerMin(FPxBand / FMsBand8 / 1000, LineWidthPx, LineMmPerPx),
     BudgetMpxPerSec(LineTargetMPm, LineWidthPx, LineMmPerPx) / (FPxBand / FMsBand8 / 1000)]) + sLineBreak;
  FRep := FRep + Format('band covered %d/%d whole, %d/%d strips; frame hits %d -> %d; band segments %d -> %d',
    [FCovBand, BandTruthCount, FCovBand8, BandTruthCount, FHitsFrame, FHitsFrame2,
     FBandSeg, FBandSeg2]) + sLineBreak;

  if FMsBand <= 0 then
      Inc(I);
  if FMsBand8 <= 0 then
      Inc(I);
  if FHitsBand = 0 then
      Inc(I);
  if FCovBand < 3 then
      Inc(I);
  if FMsBand8 >= FMsBand then
      Inc(I);   { strips must be faster on the band, or the claim is empty }

  if I = 0 then
      FRep := FRep + 'TOTAL_FAIL=0' + sLineBreak + 'result=PASS'
  else
      FRep := FRep + 'TOTAL_FAIL=' + IntToStr(I) + sLineBreak + 'result=FAIL';
end;

procedure TLineRateScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
begin
  if FPhotoError <> '' then
    begin
      C.FillRect(0, 0, W, H, VDemoBg);
      C.DrawText('内置照片缺失：' + FPhotoError, 40, 40, 18, VDemoRed);
      Exit;
    end;
  case PageIndex of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
    3: Page4(C, W, H);
    else Page5(C, W, H);
  end;
end;

function TLineRateScene.Report: string;
begin
  if FPhotoError <> '' then
      Result := 'PHOTO_MISSING  ' + FPhotoError
  else
      Result := FRep;
end;

end.
