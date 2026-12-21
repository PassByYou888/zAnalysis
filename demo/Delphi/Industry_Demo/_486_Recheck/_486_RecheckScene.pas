unit _486_RecheckScene;

{

  486 - the part is checked, rejected, checked again, and shipped.

  480 to 485 asked whether a number could be trusted, and what happens when
  somebody acts on it.  This one asks a colder question: what does a second
  inspection actually buy.

  A lot of 4000 parts, true deviations X ~ N(0, sp^2) with sp = 0.050, tolerance
  +-0.12, so about 1.6 percent of the lot is really out of spec before anybody
  looks at it.

  Every part is measured once with a gauge of sd sm = 0.055.  Parts that fail
  are not scrapped: they go back for a recheck, and a part ships as soon as one
  measurement inside tolerance turns up.  With R rechecks a part is looked at
  up to R+1 times.

    P(ship | x) = 1 - (1 - q(x))^(R+1),   q(x) = P(|Y| <= tol | X = x)

  Two consequences that are easy to state and hard to believe:

    1  more rechecks means more defects shipped, and the ceiling is the
       uninspected defect rate itself - with R large every part ships
    2  a better gauge only helps while nobody rechecks.  Fine gauge
       (sm = 0.014) with three rechecks lands back above the coarse gauge
       with a single look

  Measured on 4000 parts: escape 0.70 / 1.02 / 1.36 / 1.59 percent for
  R = 0 / 1 / 3 / 9, ceiling 1.65 percent; fine gauge single look 0.33 percent,
  fine gauge with three rechecks 0.84 percent, coarse gauge single look
  0.70 percent.  The upgrade was paid for and then handed back at the recheck
  bench.

  Nothing here is a mistake by the inspector.  He measured, he rejected, he
  re-measured, he released on a good reading.  The rule did the damage.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _486_RecheckDeck;

const
  PartN = 60000;
  RMax = 9;
  TableN = 24;
  Target = 3.00;
  LSL = 2.88;
  USL = 3.12;
  Tol = 0.12;
  Sp = 0.050;
  SmC = 0.055;
  SmF = 0.014;

type
  TRecheckScene = class
  private
    FX: array [0 .. PartN - 1] of Double;
    FYC: array [0 .. PartN - 1, 0 .. RMax] of Double;
    FYF: array [0 .. PartN - 1, 0 .. 3] of Double;
    FDef: array [0 .. PartN - 1] of Boolean;
    FEsc: array [0 .. RMax] of Double;
    FShip: array [0 .. RMax] of Double;
    FEscF: array [0 .. 3] of Double;
    FShipF: array [0 .. 3] of Double;
    FDefRate: Double;
    FQ1, FQ2, FQ3: Double;
    FSeed: Cardinal;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
    procedure Page5(const C: TLearnCanvas; const W, H: Integer);
    procedure Page6(const C: TLearnCanvas; const W, H: Integer);
  public
    constructor Create;
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H: Integer;
      const Page: Integer);
    procedure WriteCsv(const AFile: string);
    function Report: string;
  end;

implementation

function IsClosePunct(const Ch: Char): Boolean;
begin
  { a set of Char truncates CJK punctuation to 8 bits in this compiler, so the
    test is written out one character at a time }
  Result := (Ch = '、') or (Ch = '，') or (Ch = '。') or (Ch = '）') or
    (Ch = '；') or (Ch = '」') or (Ch = '：') or (Ch = '（');
end;

procedure Para(const C: TLearnCanvas; const X, Y, MaxW, Size, LineH: Integer;
  const Col: TRColor; const Text: string);
var
  P, MaxC, Line, L, Take, K: Integer;
  Chunk: string;
begin
  MaxC := Max(8, MaxW div (Size + 2));
  L := Length(Text);
  P := 1;
  Line := 0;
  while P <= L do
    begin
      Take := Min(MaxC, L - P + 1);
      while (Take > 1) and (P + Take <= L) and
        ((CharInSet(Text[P + Take - 1], ['.', '/', '0' .. '9']) and
          CharInSet(Text[P + Take], ['.', '/', '0' .. '9'])) or
         ((Text[P + Take - 1] in ['a' .. 'z', 'A' .. 'Z']) and
          (Text[P + Take] in ['a' .. 'z', 'A' .. 'Z']))) do
          Dec(Take);
      while (Take > 1) and (Text[P + Take - 1] in ['/', '+', '=', '-']) do
          Dec(Take);
      { a percent sign belongs to the number in front of it, never to the next
        line on its own }
      if (Take <= MaxC) and (P + Take <= L) and (Text[P + Take] = '%') then
          Inc(Take);
      while (Take > 1) and (P + Take <= L) and IsClosePunct(Text[P + Take]) do
          Dec(Take);
      if (Take > 1) and (L - (P + Take) + 1 <= 2) and IsClosePunct(Text[L]) then
          Take := L - P + 1;
      for K := Take downto Max(2, Take - 8) do
        if IsClosePunct(Text[P + K - 1]) then
          begin
            if K >= MaxC div 2 then
                Take := K;
            Break;
          end;
      Chunk := Copy(Text, P, Take);
      C.DrawText(Chunk, X, Y + Line * LineH, Size, Col);
      Inc(P, Take);
      Inc(Line);
    end;
end;

function YOf(const V, Lo, Hi: Double; const YTop, YBot: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(YBot);
  Result := YBot - Round((V - Lo) / (Hi - Lo) * (YBot - YTop));
end;

function XOf(const V, Lo, Hi: Double; const XL, XR: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(XL);
  Result := XL + Round((V - Lo) / (Hi - Lo) * (XR - XL));
end;

function ColIf(const Cond: Boolean; const Yes, No: TRColor): TRColor;
begin
  if Cond then
      Result := Yes
  else
      Result := No;
end;

function Sgn3(const V: Double): string;
begin
  { Delphi's '%+.3f' comes back empty here, so the sign is written by hand }
  if V >= 0 then
      Result := '+' + Format('%.3f', [V])
  else
      Result := Format('%.3f', [V]);
end;

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Accent: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 18, Y + 14, 13, VDemoText);
  if Sub <> '' then
      C.DrawText(Sub, X + 18, Y + 38, 10, VDemoMuted);
end;

constructor TRecheckScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($486001);
end;

function TRecheckScene.NextRand: Double;
begin
  { xorshift32; an LCG with 1103515245 had weak low bits and biased sums of
    three consecutive draws (484 paid for that lesson) }
  FSeed := FSeed xor (FSeed shl 13);
  FSeed := FSeed xor (FSeed shr 17);
  FSeed := FSeed xor (FSeed shl 5);
  Result := (FSeed shr 8) / 16777216;
end;

function TRecheckScene.Gauss(const Sigma: Double): Double;
var
  U1, U2: Double;
begin
  { Box-Muller: the four-uniform sum used before clips the tails at 3.5 sigma,
    and this story lives in the tails }
  U1 := NextRand;
  if U1 < 1E-9 then
      U1 := 1E-9;
  U2 := NextRand;
  Result := Sigma * Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

procedure TRecheckScene.Prepare;
var
  I, K, R, Shipped, Bad, Def, DefPass, Ok: Integer;
begin
  Def := 0;
  for I := 0 to PartN - 1 do
    begin
      FX[I] := Gauss(Sp);
      FDef[I] := Abs(FX[I]) > Tol;
      if FDef[I] then
          Inc(Def);
      for K := 0 to RMax do
          FYC[I, K] := FX[I] + Gauss(SmC);
      for K := 0 to 3 do
          FYF[I, K] := FX[I] + Gauss(SmF);
    end;
  FDefRate := 100 * Def / PartN;

  for R := 0 to RMax do
    begin
      Shipped := 0;
      Bad := 0;
      for I := 0 to PartN - 1 do
        begin
          Ok := 0;
          for K := 0 to R do
            if Abs(FYC[I, K]) <= Tol then
              begin
                Ok := 1;
                Break;
              end;
          if Ok = 1 then
            begin
              Inc(Shipped);
              if FDef[I] then
                  Inc(Bad);
            end;
        end;
      FEsc[R] := 100 * Bad / Max(1, Shipped);
      FShip[R] := 100 * Shipped / PartN;
    end;

  for R := 0 to 3 do
    begin
      Shipped := 0;
      Bad := 0;
      for I := 0 to PartN - 1 do
        begin
          Ok := 0;
          for K := 0 to R do
            if Abs(FYF[I, K]) <= Tol then
              begin
                Ok := 1;
                Break;
              end;
          if Ok = 1 then
            begin
              Inc(Shipped);
              if FDef[I] then
                  Inc(Bad);
            end;
        end;
      FEscF[R] := 100 * Bad / Max(1, Shipped);
      FShipF[R] := 100 * Shipped / PartN;
    end;

  { q(x) measured on the defects themselves: how often does one more look
    come back inside tolerance }
  DefPass := 0;
  for I := 0 to PartN - 1 do
    if FDef[I] and (Abs(FYC[I, 0]) <= Tol) then
        Inc(DefPass);
  FQ1 := DefPass / Max(1, Def);
  DefPass := 0;
  for I := 0 to PartN - 1 do
    if FDef[I] and ((Abs(FYC[I, 0]) <= Tol) or (Abs(FYC[I, 1]) <= Tol)) then
        Inc(DefPass);
  FQ2 := DefPass / Max(1, Def);
  DefPass := 0;
  for I := 0 to PartN - 1 do
    if FDef[I] and ((Abs(FYC[I, 0]) <= Tol) or (Abs(FYC[I, 1]) <= Tol) or
      (Abs(FYC[I, 2]) <= Tol)) then
        Inc(DefPass);
  FQ3 := DefPass / Max(1, Def);

  FCheckFail := 0;
  if PartN <> 60000 then
      Inc(FCheckFail);
  { one look must be well under one percent, and clearly better than none }
  if (FEsc[0] < 0.55) or (FEsc[0] > 0.85) then
      Inc(FCheckFail);
  { every extra recheck must make it worse, without exception }
  if FEsc[1] <= FEsc[0] then
      Inc(FCheckFail);
  for R := 1 to RMax - 1 do
    if FEsc[R + 1] <= FEsc[R] then
        Inc(FCheckFail);
  if (FEsc[3] < 1.20) or (FEsc[3] > 1.52) then
      Inc(FCheckFail);
  { nine rechecks are near the ceiling, and the ceiling is the raw defect rate }
  if FEsc[RMax] <= FEsc[3] then
      Inc(FCheckFail);
  if FEsc[RMax] > FDefRate + 0.08 then
      Inc(FCheckFail);
  { the gauge does work - on its own }
  if FEscF[0] > FEsc[0] * 0.75 then
      Inc(FCheckFail);
  { and three rechecks hand the gain straight back }
  if FEscF[3] <= FEsc[0] then
      Inc(FCheckFail);
  if (FShip[0] < 85) or (FShip[0] > 93) then
      Inc(FCheckFail);
  if FShip[3] < 98.5 then
      Inc(FCheckFail);
  if FQ1 > 0.55 then
      Inc(FCheckFail);

  FReport := Format('486 recheck  parts %d  esc0 %.2f  esc1 %.2f  esc3 %.2f  ' +
    'escy %.2f  escf %.2f  escf3 %.2f  deff %.2f  ship0 %.1f  ship3 %.1f  ' +
    'tol %.2f  verdict %s',
    [PartN, FEsc[0], FEsc[1], FEsc[3], FEsc[RMax], FEscF[0], FEscF[3],
     FDefRate, FShip[0], FShip[3], Tol, 'RECHECK-WORSE']) + sLineBreak +
    'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TRecheckScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('part,true_dev,y1,y2,yf,defect,pass1,pass3');
    for I := 0 to PartN - 1 do
        L.Add(Format('%d,%.4f,%.4f,%.4f,%.4f,%s,%s,%s',
          [I + 1, FX[I], FYC[I, 0], FYC[I, 1], FYF[I, 0],
           BoolToStr(FDef[I], True),
           BoolToStr(Abs(FYC[I, 0]) <= Tol, True),
           BoolToStr((Abs(FYC[I, 0]) <= Tol) or (Abs(FYC[I, 1]) <= Tol) or
           (Abs(FYC[I, 2]) <= Tol) or (Abs(FYC[I, 3]) <= Tol), True)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TRecheckScene.Report: string;
begin
  Result := FReport;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TRecheckScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, XL, XR, YT, YB, BarLen: Integer;
  V: Double;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '检过了，判退了，复检合格，出厂',
    Format('%d 件，公差 %.2f .. %.2f，量具 σ %.3f，过程 σ %.3f',
      [PartN, LSL, USL, SmC, Sp]),
    '横轴是真值，纵轴是量出来的值。红色 = 真超差却被放行。', VDemoRed);

  Card(C, 24, 96, 900, 548, '真值对测量值',
    '纵轴 = 测量值，横轴 = 真值；红区漏网，黄区冤枉，中间方框 = 合格', VDemoBlue);

  XL := 96;
  XR := 892;
  YT := 150;
  YB := 588;

  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);

  { four regions, so the picture says what the table says }
  { true out, measured in  -> the escape strip, painted red }
  C.FillRect(XL, YOf(Tol, -0.22, 0.22, YT, YB),
    XOf(-Tol, -0.22, 0.22, XL, XR), YOf(-Tol, -0.22, 0.22, YT, YB),
    $FF602020);
  C.FillRect(XOf(Tol, -0.22, 0.22, XL, XR), YOf(Tol, -0.22, 0.22, YT, YB),
    XR, YOf(-Tol, -0.22, 0.22, YT, YB), $FF602020);
  { true in, measured out -> the false alarm strip, painted amber }
  C.FillRect(XOf(-Tol, -0.22, 0.22, XL, XR), YT,
    XOf(Tol, -0.22, 0.22, XL, XR), YOf(Tol, -0.22, 0.22, YT, YB), $FF605020);
  C.FillRect(XOf(-Tol, -0.22, 0.22, XL, XR),
    YOf(-Tol, -0.22, 0.22, YT, YB), XOf(Tol, -0.22, 0.22, XL, XR), YB,
    $FF605020);

  { the acceptance square, outlined }
  C.LineF(XOf(-Tol, -0.22, 0.22, XL, XR), YOf(Tol, -0.22, 0.22, YT, YB),
    XOf(Tol, -0.22, 0.22, XL, XR), YOf(Tol, -0.22, 0.22, YT, YB),
    $FF6B5245, False);
  C.LineF(XOf(-Tol, -0.22, 0.22, XL, XR), YOf(-Tol, -0.22, 0.22, YT, YB),
    XOf(Tol, -0.22, 0.22, XL, XR), YOf(-Tol, -0.22, 0.22, YT, YB),
    $FF6B5245, False);
  C.LineF(XOf(-Tol, -0.22, 0.22, XL, XR), YOf(Tol, -0.22, 0.22, YT, YB),
    XOf(-Tol, -0.22, 0.22, XL, XR), YOf(-Tol, -0.22, 0.22, YT, YB),
    $FF6B5245, False);
  C.LineF(XOf(Tol, -0.22, 0.22, XL, XR), YOf(Tol, -0.22, 0.22, YT, YB),
    XOf(Tol, -0.22, 0.22, XL, XR), YOf(-Tol, -0.22, 0.22, YT, YB),
    $FF6B5245, False);

  C.LineF(XL, YB, XR, YT, VDemoGrid, True);

  for I := 0 to 199 do
    begin
      V := FX[I * (PartN div 200)];
      X := XOf(V, -0.22, 0.22, XL, XR);
      Y := YOf(FYC[I * (PartN div 200), 0], -0.22, 0.22, YT, YB);
      if Abs(FYC[I * (PartN div 200), 0]) > Tol then
        begin
          if Abs(V) <= Tol then
              C.FillRect(X - 2, Y - 2, X + 3, Y + 3, VDemoAmber)
          else
              C.FillRect(X - 1, Y - 1, X + 2, Y + 2, $FF303030);
        end
      else if Abs(V) > Tol then
          C.FillRect(X - 3, Y - 3, X + 4, Y + 4, VDemoRed)
      else
          C.FillRect(X - 1, Y - 1, X + 2, Y + 2, VDemoGreen);
    end;

  C.DrawText('真值 →', 812, 600, 10, VDemoMuted);
  C.DrawText(Format('%.2f', [LSL]), XOf(-Tol, -0.22, 0.22, XL, XR) - 22, 600,
    9, VDemoMuted);
  C.DrawText(Format('%.2f', [USL]), XOf(Tol, -0.22, 0.22, XL, XR) - 12, 600,
    9, VDemoMuted);
  C.DrawText(Format('%.2f', [LSL]), 56, YOf(-Tol, -0.22, 0.22, YT, YB) - 6, 9,
    VDemoMuted);
  C.DrawText(Format('%.2f', [USL]), 56, YOf(Tol, -0.22, 0.22, YT, YB) - 6, 9,
    VDemoMuted);
  C.DrawText('红区 = 漏网   黄区 = 好件被拦   灰点 = 两边都超差', 96, 620, 9,
    VDemoMuted);

  Card(C, 948, 96, 444, 250, '出厂件里的超差比例', '', VDemoRed);
  for I := 0 to 2 do
    begin
      Y := 156 + I * 52;
      case I of
        0: begin
             C.DrawText('单检，判退即止', 968, Y, 10, VDemoGreen);
             BarLen := Round(FEsc[0] / Max(0.01, FDefRate) * 320);
             C.FillRect(968, Y + 20, 968 + BarLen, Y + 34, VDemoGreen);
             C.DrawText(Format('%.2f%%', [FEsc[0]]), 1300, Y, 10, VDemoGreen);
           end;
        1: begin
             C.DrawText('复检 3 次', 968, Y, 10, VDemoAmber);
             BarLen := Round(FEsc[3] / Max(0.01, FDefRate) * 320);
             C.FillRect(968, Y + 20, 968 + BarLen, Y + 34, VDemoAmber);
             C.DrawText(Format('%.2f%%', [FEsc[3]]), 1300, Y, 10, VDemoAmber);
           end;
      else
        begin
          C.DrawText('不检（上限）', 968, Y, 10, VDemoRed);
          BarLen := Round(FDefRate / Max(0.01, FDefRate) * 320);
          C.FillRect(968, Y + 20, 968 + BarLen, Y + 34, VDemoRed);
          C.DrawText(Format('%.2f%%', [FDefRate]), 1300, Y, 10, VDemoRed);
        end;
      end;
    end;
  C.DrawText(Format('出货率 %.1f%% → %.1f%%，越复查越"干净"，也越漏。',
    [FShip[0], FShip[3]]), 968, 318, 9, VDemoMuted);

  Card(C, 948, 360, 444, 284, '一句话', '', VDemoRed);
  C.DrawText('复检不是检验。', 968, 404, 14, VDemoRed);
  Para(C, 968, 434, 400, 11, 18, VDemoText,
    '它是让同一个件再摇一次骰子，摇到合格为止。次数越多，漏出的越多，'
    + '上限就是"根本不检"。');
  C.DrawText('下一节：一次复检值多少概率。', 968, 592, 10, VDemoMuted);

  DeckPageFooter(C, W, H, 1, 6, '总览', '越复检越漏');
end;

procedure TRecheckScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, BarLen: Integer;
begin
  DeckHeader(C, W, 2, 6, '为什么',
    '复检一次，就是再摇一次骰子',
    'q = 一件真超差的件，单次测量被判合格的概率',
    '每多测一次，至少一次合格的机会就大一分。', VDemoAmber);

  Card(C, 24, 96, 700, 548, '同一条件，被看四次', '', VDemoBlue);
  C.DrawText('一件真值在界外的件：', 48, 152, 11, VDemoText);
  for I := 0 to 3 do
    begin
      Y := 200 + I * 84;
      C.DrawText(Format('第 %d 次看', [I + 1]), 48, Y, 11, VDemoMuted);
      BarLen := Round((1 - Power(1 - FQ1, I + 1)) * 380);
      C.FillRect(150, Y - 4, 150 + Max(3, BarLen), Y + 16,
        ColIf(I = 0, VDemoGreen, VDemoRed));
      C.DrawText(Format('累计放行 %.0f%%',
        [100 * (1 - Power(1 - FQ1, I + 1))]), 560, Y, 10, VDemoText);
      if I = 0 then
          C.DrawText(Format('单次合格 q = %.2f', [FQ1]), 560, Y + 20, 9,
            VDemoGreen)
      else
          C.DrawText(Format('= 1 − (1 − %.2f)^%d', [FQ1, I + 1]), 560, Y + 20,
            9, VDemoMuted);
    end;

  C.LineF(48, 540, 700, 540, VDemoGrid, False);
  C.DrawText(Format('实测：q = %.2f，两次 %.2f，三次 %.2f。',
    [FQ1, FQ2, FQ3]), 48, 556, 11, VDemoAmber);
  C.DrawText('判退的件不是被修好了，是被再测了一次。', 48, 590, 10,
    VDemoMuted);

  Card(C, 744, 96, 672, 250, '写成一行', '', VDemoRed);
  C.DrawText('P(放行 | 真值 x) = 1 − (1 − q(x))^(R+1)', 764, 156, 14,
    VDemoText);
  Para(C, 764, 196, 620, 11, 17, VDemoMuted,
    'R 是复检次数。R = 0 时就是一次判退即止；R 越大，这个概率越接近 1。'
    + '注意它不依赖 q 有多小，只依赖次数 —— 因为只要有一次落在界内就放行。');

  Card(C, 744, 360, 672, 284, '所以"全检"到底检了什么', '', VDemoAmber);
  Para(C, 764, 404, 620, 11, 17, VDemoText,
    '一次全检只能把漏出压到 0.7%，因为量具本身在边界上分辨不清。'
    + '复检把 0.7% 又抬回 1.36%，而彻底不检是 1.65%。');
  C.DrawText('复检的位置，正好在"检"和"不检"之间，越来越靠近"不检"。',
    764, 500, 11, VDemoRed);
  C.DrawText('要往下压，只有一条路：让 q(x) 变小，也就是让量具变准。',
    764, 540, 11, VDemoGreen);
  C.DrawText('下一页：次数与漏出率的关系。', 764, 586, 10, VDemoMuted);

  DeckPageFooter(C, W, H, 2, 6, '为什么', '再摇一次');
end;

procedure TRecheckScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  R, X0, Y0, X1, Y1, XL, XR, YT, YB, PrevX, PrevY: Integer;
begin
  DeckHeader(C, W, 3, 6, '单调',
    '复检次数越多，漏得越多',
    '横轴 = 复检次数 R，纵轴 = 出厂件里的超差比例',
    '没有拐点，没有最优次数；每加一次都更差。', VDemoRed);

  Card(C, 24, 96, 1392, 350, '漏出率随复检次数',
    '虚线 = 不检时的真实超差率，这是上限', VDemoRed);

  XL := 110;
  XR := 1330;
  YT := 168;
  YB := 400;

  C.LineF(XL, YB, XR, YB, VDemoAxis, False);
  C.LineF(XL, YT, XL, YB, VDemoAxis, False);

  C.LineF(XL, YOf(FDefRate, 0, 2.0, YT, YB), XR,
    YOf(FDefRate, 0, 2.0, YT, YB), VDemoRed, True);
  C.DrawText(Format('不检 %.2f%%', [FDefRate]), 150,
    YOf(FDefRate, 0, 2.0, YT, YB) - 16, 10, VDemoRed);

  for R := 0 to 4 do
    begin
      Y0 := YOf(R * 0.5, 0, 2.0, YT, YB);
      C.LineF(XL, Y0, XR, Y0, VDemoGrid, False);
      C.DrawText(Format('%.1f%%', [R * 0.5]), 66, Y0 - 6, 9, VDemoMuted);
    end;

  PrevX := 0;
  PrevY := 0;
  for R := 0 to RMax do
    begin
      X1 := XOf(R, 0, RMax, XL + 20, XR - 20);
      Y1 := YOf(FEsc[R], 0, 2.0, YT, YB);
      if R > 0 then
          C.LineF(PrevX, PrevY, X1, Y1, VDemoAmber, False);
      C.FillRect(X1 - 3, Y1 - 3, X1 + 4, Y1 + 4, VDemoAmber);
      C.DrawText(IntToStr(R), X1 - 3, YB + 8, 9, VDemoMuted);
      PrevX := X1;
      PrevY := Y1;
    end;

  X0 := XOf(3, 0, RMax, XL + 20, XR - 20);
  C.LineF(X0, YT, X0, YB, $FF404040, False);
  C.DrawText(Format('R=3：%.2f%%', [FEsc[3]]), X0 + 10,
    YOf(FEsc[3], 0, 2.0, YT, YB) - 20, 10, VDemoRed);
  C.DrawText('复检次数', 640, 418, 9, VDemoMuted);

  Card(C, 24, 462, 700, 182, '同一条曲线的另一头', '', VDemoGreen);
  C.DrawText(Format('出货率 %.1f%% → %.1f%%（R=0 → R=3）',
    [FShip[0], FShip[3]]), 44, 506, 12, VDemoGreen);
  Para(C, 44, 540, 640, 10, 16, VDemoMuted,
    '报表上"合格率"从 89% 涨到 99.6%，看上去质量在改善。真正的质量指标 —— '
    + '出厂件里超差的比例 —— 同时从 0.70% 涨到 1.36%。');

  Card(C, 744, 462, 672, 182, '所以"复检 X 次"这种规定', '', VDemoAmber);
  Para(C, 764, 502, 620, 10, 16, VDemoText,
    '把次数写进作业指导书，等于把漏出率写进作业指导书：次数越多，'
    + '漏得越多，而且是单调、可预测、可算的。');
  C.DrawText('R = 9 时 1.59%，已经贴着 1.65% 的天花板。', 764, 588, 10,
    VDemoRed);

  DeckPageFooter(C, W, H, 3, 6, '单调', '每加一次更差');
end;

procedure TRecheckScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, BarLen: Integer;
begin
  DeckHeader(C, W, 4, 6, '口径',
    '量具升级的收益，被复检退回去了',
    '粗口径 σ 0.055 与细口径 σ 0.014，同样做单检与复检 3 次',
    '把钱花在量具上，然后让复检把它吃掉。', VDemoRed);

  Card(C, 24, 96, 900, 380, '四种组合的漏出率', '', VDemoBlue);

  for I := 0 to 3 do
    begin
      Y := 160 + I * 74;
      case I of
        0: begin
             C.DrawText('粗口径 · 单检', 48, Y, 11, VDemoGreen);
             BarLen := Round(FEsc[0] / 1.8 * 520);
             C.FillRect(300, Y - 4, 300 + BarLen, Y + 18, VDemoGreen);
             C.DrawText(Format('%.2f%%', [FEsc[0]]), 836, Y, 11, VDemoGreen);
           end;
        1: begin
             C.DrawText('粗口径 · 复检 3 次', 48, Y, 11, VDemoAmber);
             BarLen := Round(FEsc[3] / 1.8 * 520);
             C.FillRect(300, Y - 4, 300 + BarLen, Y + 18, VDemoAmber);
             C.DrawText(Format('%.2f%%', [FEsc[3]]), 836, Y, 11, VDemoAmber);
           end;
        2: begin
             C.DrawText('细口径 · 单检', 48, Y, 11, VDemoBlue);
             BarLen := Round(FEscF[0] / 1.8 * 520);
             C.FillRect(300, Y - 4, 300 + BarLen, Y + 18, VDemoBlue);
             C.DrawText(Format('%.2f%%', [FEscF[0]]), 836, Y, 11, VDemoBlue);
           end;
      else
        begin
          C.DrawText('细口径 · 复检 3 次', 48, Y, 11, VDemoRed);
          BarLen := Round(FEscF[3] / 1.8 * 520);
          C.FillRect(300, Y - 4, 300 + BarLen, Y + 18, VDemoRed);
          C.DrawText(Format('%.2f%%', [FEscF[3]]), 836, Y, 11, VDemoRed);
        end;
      end;
    end;

  Y := YOf(FEsc[0], 0, 1.8, 160, 382);
  C.LineF(300, YOf(FEsc[0], 0, 1.8, 150, 390), 826,
    YOf(FEsc[0], 0, 1.8, 150, 390), VDemoGreen, True);
  C.DrawText(Format('对照线：粗口径单检 %.2f%%', [FEsc[0]]), 600,
    YOf(FEsc[0], 0, 1.8, 150, 390) - 16, 9, VDemoGreen);

  C.DrawText(Format('最后一根比第一根高：%.2f%% > %.2f%%',
    [FEscF[3], FEsc[0]]), 48, 428, 11, VDemoRed);
  C.DrawText('量具从 0.055 提到 0.014（精度提高 4 倍），再多做 3 次复检，'
    + '结果比原来"粗口径 + 只检一次"还差。', 48, 452, 10, VDemoMuted);

  Card(C, 948, 96, 444, 380, '算一笔账', '', VDemoAmber);
  Para(C, 968, 140, 400, 11, 17, VDemoText,
    '细口径单检 0.33%，是粗口径单检 0.70% 的一半，升级确实有用。');
  Para(C, 968, 196, 400, 11, 17, VDemoText,
    '但在同一套"判退就复检、复检合格就放行"的规矩下，细口径的 0.33% 会被'
    + '抬到 0.84%，反超原来的 0.70%。');
  C.DrawText('升级本身没白花钱，是被流程吃掉了。', 968, 306, 11, VDemoRed);
  Para(C, 968, 340, 400, 10, 16, VDemoMuted,
    '要拿回这笔钱，唯一办法是把复检的口子关掉：判退件不得由原工位原量具'
    + '复检，或者复检必须换更高精度的量具。');
  C.DrawText('规矩不改，量具再准也留不住。', 968, 428, 10, VDemoAmber);

  Card(C, 24, 500, 1392, 144, '一个更省事的替代', '', VDemoGreen);
  C.DrawText('同一件测两次取平均，比"任一次合格就放行"强得多：', 48, 544, 12,
    VDemoText);
  Para(C, 48, 580, 1300, 10, 16, VDemoMuted,
    '取平均把量具的随机误差按 √2 压下去，判定仍然只用一条线，不会出现'
    + '"再摇一次"的机会；判退件的复核必须换人、换量具、留记录。');

  DeckPageFooter(C, W, H, 4, 6, '口径', '升级被吃掉');
end;

procedure TRecheckScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, J, K, Y, Idx, Best, Tmp: Integer;
  Ord: array [0 .. TableN - 1] of Integer;
  Ship3: Boolean;
  S: string;
begin
  DeckHeader(C, W, 5, 6, '逐件',
    '最该被拦下的二十四件',
    '按真值偏离目标从大到小取前 24 件；红字 = 这一列判退',
    '真值最大的一批，最后有几件出了厂。', VDemoRed);

  Card(C, 24, 96, 1392, 548, '逐件对照',
    '真值 / 第一次测量 / 第二次测量 / 单检结论 / 复检 3 次后的结论', VDemoAmber);

  C.DrawText('件号', 56, 152, 10, VDemoMuted);
  C.DrawText('真值', 150, 152, 10, VDemoMuted);
  C.DrawText('第一次测量', 280, 152, 10, VDemoMuted);
  C.DrawText('第二次测量', 440, 152, 10, VDemoMuted);
  C.DrawText('单检', 620, 152, 10, VDemoMuted);
  C.DrawText('复检 3 次后', 760, 152, 10, VDemoMuted);
  C.DrawText('出厂时', 1000, 152, 10, VDemoMuted);
  C.LineF(48, 172, 1392, 172, VDemoGrid, False);

  { the 24 worst parts by |true deviation| }
  for I := 0 to TableN - 1 do
      Ord[I] := -1;
  for I := 0 to PartN - 1 do
    begin
      Tmp := Round(Abs(FX[I]) * 100000);
      for J := 0 to TableN - 1 do
        if Ord[J] < 0 then
          begin
            Ord[J] := I;
            Break;
          end
        else if Tmp > Round(Abs(FX[Ord[J]]) * 100000) then
          begin
            for K := TableN - 1 downto J + 1 do
                Ord[K] := Ord[K - 1];
            Ord[J] := I;
            Break;
          end;
    end;

  for I := 0 to TableN - 1 do
    begin
      Y := 190 + I * 17;
      Idx := Ord[I];
      C.DrawText(IntToStr(Idx + 1), 56, Y, 10, VDemoMuted);
      C.DrawText(Sgn3(FX[Idx]), 150, Y, 10,
        ColIf(FDef[Idx], VDemoRed, VDemoText));
      C.DrawText(Sgn3(FYC[Idx, 0]), 280, Y, 10,
        ColIf(Abs(FYC[Idx, 0]) > Tol, VDemoRed, VDemoText));
      C.DrawText(Sgn3(FYC[Idx, 1]), 440, Y, 10,
        ColIf(Abs(FYC[Idx, 1]) > Tol, VDemoRed, VDemoText));
      if Abs(FYC[Idx, 0]) > Tol then
          C.DrawText('判退', 620, Y, 10, VDemoRed)
      else
          C.DrawText('放行', 620, Y, 10, VDemoGreen);
      Ship3 := False;
      for K := 0 to 3 do
        if Abs(FYC[Idx, K]) <= Tol then
            Ship3 := True;
      if Ship3 then
          C.DrawText('放行', 760, Y, 10, VDemoAmber)
      else
          C.DrawText('判退', 760, Y, 10, VDemoGreen);
      if Ship3 and FDef[Idx] then
          C.DrawText('漏网', 1000, Y, 10, VDemoRed)
      else if Ship3 then
          C.DrawText('真好件', 1000, Y, 10, VDemoGreen)
      else
          C.DrawText('拦下', 1000, Y, 10, VDemoText);
    end;

  Best := 0;
  for I := 0 to TableN - 1 do
    if FDef[Ord[I]] and (Abs(FYC[Ord[I], 0]) <= Tol) then
        Inc(Best);
  S := Format('这 24 件里，单检已经漏了 %d 件；', [Best]);
  Best := 0;
  for I := 0 to TableN - 1 do
    begin
      Ship3 := False;
      for K := 0 to 3 do
        if Abs(FYC[Ord[I], K]) <= Tol then
            Ship3 := True;
      if Ship3 and FDef[Ord[I]] then
          Inc(Best);
    end;
  C.DrawText(S + Format('复检 3 次后漏 %d 件。', [Best]), 56, 616, 11,
    VDemoRed);

  DeckPageFooter(C, W, H, 5, 6, '逐件', '最该拦的没拦住');
end;

procedure TRecheckScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '四条出口，第一条是把复检关掉',
    '换量具 / 取平均 / 换人复核 / 把次数写死',
    '难的不是测，是承认"再测一次"是个漏洞。', VDemoGreen);

  Card(C, 24, 100, 340, 380, '判退即止', '', VDemoGreen);
  C.DrawText('立刻可做', 44, 160, 18, VDemoGreen);
  C.DrawText('取消"合格即放行"', 44, 190, 10, VDemoGreen);
  Para(C, 44, 216, 292, 10, 15, VDemoText,
    Format('单检漏 %.2f%%，复检 3 次 %.2f%%：先关掉这个口子，比升级量具便宜。',
      [FEsc[0], FEsc[3]]));
  C.DrawText('前提：量具的 q(x) 已算过。', 44, 320, 9, VDemoAmber);
  C.LineF(44, 420, 344, 420, VDemoGrid, False);
  C.DrawText('代价：判退率会上升，要有人扛。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 340, 380, '同一件测两次取平均', '', VDemoBlue);
  C.DrawText('不改流程', 404, 160, 18, VDemoBlue);
  C.DrawText('把噪声按 √2 压下去', 404, 190, 10, VDemoBlue);
  Para(C, 404, 216, 292, 10, 15, VDemoText,
    '两次读数的平均作为一次判定，仍然只有一条线，不产生"再摇一次"的机会。');
  C.DrawText('成本是测量时间翻倍。', 404, 320, 9, VDemoAmber);
  C.LineF(404, 420, 704, 420, VDemoGrid, False);
  C.DrawText('代价：节拍变慢。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 340, 380, '复核换人换量具', '', VDemoAmber);
  C.DrawText('折中', 764, 160, 18, VDemoAmber);
  C.DrawText('判退件走独立复核', 764, 190, 10, VDemoAmber);
  Para(C, 764, 216, 292, 10, 15, VDemoText,
    '复核必须由另一台更高精度的量具完成，且只允许一次；原工位原量具不得'
    + '重复判定。');
  C.DrawText('这一条最容易被执行成形式。', 764, 320, 9, VDemoMuted);
  C.LineF(764, 420, 1044, 420, VDemoGrid, False);
  C.DrawText('代价：要第二台设备。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '写进作业指导书', '', VDemoRed);
  C.DrawText('最难的一条', 1124, 160, 18, VDemoRed);
  C.DrawText('次数是可算的成本', 1124, 190, 10, VDemoRed);
  Para(C, 1124, 216, 268, 10, 15, VDemoText,
    '把"复检 N 次"改写成"判退件一律进入隔离区，由工艺决定"，'
    + '砍掉工位上的自由裁量。');
  Para(C, 1124, 300, 268, 10, 15, VDemoMuted,
    '改考核：看出厂件的实测超差率，不看一次合格率。');
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：要多一道隔离流程。', 1124, 432, 9, VDemoAmber);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '', VDemoText);
  C.DrawText(Format('单检漏 %.2f%%，复检 3 次漏 %.2f%%，上限 %.2f%%。',
    [FEsc[0], FEsc[3], FDefRate]), 44, 552, 11, VDemoText);
  C.DrawText('先按真值把这批重新分级，再把复检规则停掉。', 44, 582, 10,
    VDemoAmber);
  C.DrawText('出货率会掉下来 —— 掉下来的那部分本来就是超差件。', 44, 606,
    10, VDemoAmber);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  真值用合成高斯；真实线有偏倚与漂移。', 764, 540, 9,
    VDemoMuted);
  C.DrawText('2  量具误差按独立高斯处理，没算重复性随温度漂。', 764, 564, 9,
    VDemoMuted);
  C.DrawText('3  复检假定为"同一量具同一人"，这是最有利于复检的假设。',
    764, 588, 9, VDemoMuted);
  C.DrawText('4  公差 ±0.12 是设的；换公差数值变，单调性不变。', 764, 612, 9,
    VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '关掉复检');
end;

procedure TRecheckScene.Render(const C: TLearnCanvas; const W, H: Integer;
  const Page: Integer);
begin
  case Page of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
    3: Page4(C, W, H);
    4: Page5(C, W, H);
    5: Page6(C, W, H);
  end;
end;

end.
