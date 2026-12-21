unit _483_ArchiveScene;

{

  483 - one part, three numbers, and a record that kept one of them.

  480 judged one part twice and asked whether it was the same place.  481 asked
  whether the line had moved.  482 asked whether two stations were answering
  the same question.  This one is not about measuring at all.  It is about what
  got written down.

  The rule, in the MES, reads: three stations measure each part; keep the
  lowest.  Everyone in the room reads that as careful - you are keeping the
  worst result, so nobody can accuse you of flattering yourself.  It is the
  opposite.  The lowest of three draws is not the worst truth, it is the
  smallest noise, and its expectation sits below the truth by about 0.85
  sigma.  A rule meant to be conservative moves the release line down.

  Three consequences, one page each:

    bias      the minimum of three is biased low.  Nothing was miscalibrated -
              every station is inside its own tolerance - and yet the number
              the archive keeps sits below the part.
    rules     min / mean / max over the same 24 parts.  Minimum releases too
              many, maximum rejects good parts, mean is the only one whose
              answer is the part's answer rather than the noisiest draw's.
    record    only the minimum is written down.  For 23 of the 24 parts the
              other two numbers are gone, so the decision cannot be redone.
              The one part that came back still has its raw log - and that log
              alone proves the rule is wrong.

  Everything is synthetic and says so.  What is not synthetic is the shape of
  the mistake: a conservative-sounding rule that is not conservative.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _483_ArchiveDeck;

const
  PartN = 24;
  { release line: at or under it, ship }
  Lim = 3.20;
  { the three stations, each inside its own tolerance }
  StationBias: array [0 .. 2] of Double = (0.03, -0.02, 0.05);
  StationSd: array [0 .. 2] of Double = (0.12, 0.18, 0.24);
  { the lot is a boundary lot on purpose: this is the batch quality cares about }
  LevLo = 2.80;
  LevHi = 3.42;
  { the part the customer sent back, and its one surviving raw log }
  RetIdx = 16;
  RetLev = 3.28;
  RetM0 = 2.98;
  RetM1 = 3.31;
  RetM2 = 3.42;
  RetCust = 3.55;

type
  TPart = record
    Lev: Double;
    M: array [0 .. 2] of Double;
    Arc, Mean, Hi: Double;
    PassArc, PassMean, PassMax: Boolean;
    Escaped: Boolean;
  end;

  TArchiveScene = class
  private
    FPart: array [0 .. PartN - 1] of TPart;
    FSeed: Cardinal;
    FInstBias: array [0 .. 2] of Double;
    FInstSd: array [0 .. 2] of Double;
    FBiasArc, FBiasMean: Double;
    FArcOk, FMeanOk, FMaxOk, FEscape, FKill: Integer;
    FRetLev, FRetArc, FRetMean, FRetCust: Double;
    FVerdict: string;
    FReport: string;
    FCheckFail: Integer;
    function NextRand: Double;
    function Gauss(const Sigma: Double): Double;
    function SliceOf(const V: TArray<Double>): Double;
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
  { a set of Char cannot carry CJK punctuation here - the compiler truncates
    the literal to 8 bits, so these are written out one by one }
  Result := (Ch = '、') or (Ch = '，') or (Ch = '。') or (Ch = '）') or
    (Ch = '；') or (Ch = '」') or (Ch = '：');
end;

procedure Para(const C: TLearnCanvas; const X, Y, MaxW, Size, LineH: Integer;
  const Col: TRColor; const Text: string);
var
  P, MaxC, Line, L, Take, K: Integer;
  Chunk: string;
begin
  { CJK has no spaces, so a paragraph wraps by character count; a number that
    straddles the break is pulled to the next line rather than cut in half }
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
      { a separator left dangling at the end of a line reads as a typo, and a
        line starting with a Chinese comma reads worse }
      while (Take > 1) and (Text[P + Take - 1] in ['/', '+', '=']) do
          Dec(Take);
      while (Take > 1) and (P + Take <= L) and IsClosePunct(Text[P + Take]) do
          Dec(Take);
      { never leave a line holding nothing but a closing mark }
      if (Take > 1) and (L - (P + Take) + 1 <= 2) and IsClosePunct(Text[L]) then
          Take := L - P + 1;
      { prefer to end a line on a comma rather than in the middle of a word }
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

function XOf(const V, Lo, Hi: Double; const XLeft, XRight: Integer): Integer;
begin
  if Hi <= Lo then
      Exit(XLeft);
  Result := XLeft + Round((V - Lo) / (Hi - Lo) * (XRight - XLeft));
end;

{ Delphi's Format has no '+' flag; write the sign out }
function Sgn(const V: Double): string;
begin
  if V >= 0 then
      Result := '+' + Format('%.2f', [V])
  else
      Result := Format('%.2f', [V]);
end;

function ColIf(const Cond: Boolean; const Yes, No: TRColor): TRColor;
begin
  if Cond then
      Result := Yes
  else
      Result := No;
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

procedure Ring(const C: TLearnCanvas; const X, Y: Integer; const Col: TRColor);
begin
  C.FillRect(X - 4, Y - 4, X + 4, Y - 2, Col);
  C.FillRect(X - 4, Y + 2, X + 4, Y + 4, Col);
  C.FillRect(X - 4, Y - 4, X - 2, Y + 4, Col);
  C.FillRect(X + 2, Y - 4, X + 4, Y + 4, Col);
end;

constructor TArchiveScene.Create;
begin
  inherited Create;
  FSeed := Cardinal($483021);
end;

function TArchiveScene.NextRand: Double;
begin
  FSeed := Cardinal(Int64(FSeed) * 1103515245 + 12345);
  Result := ((FSeed shr 8) and $FFFFFF) / $1000000;
end;

function TArchiveScene.Gauss(const Sigma: Double): Double;
begin
  Result := (NextRand + NextRand + NextRand - 1.5) * 2 * Sigma;
end;

function TArchiveScene.SliceOf(const V: TArray<Double>): Double;
var
  I: Integer;
  M, S: Double;
begin
  Result := 0;
  if Length(V) < 2 then
      Exit;
  M := 0;
  for I := 0 to High(V) do
      M := M + V[I];
  M := M / Length(V);
  S := 0;
  for I := 0 to High(V) do
      S := S + Sqr(V[I] - M);
  Result := Sqrt(S / (Length(V) - 1));
end;

procedure TArchiveScene.Prepare;
var
  I, K: Integer;
  D: TArray<Double>;
  S: Double;
begin
  FSeed := Cardinal($483021);

  for I := 0 to PartN - 1 do
    begin
      with FPart[I] do
        begin
          Lev := LevLo + (LevHi - LevLo) * I / (PartN - 1);
          for K := 0 to 2 do
              M[K] := Lev + StationBias[K] + Gauss(StationSd[K]);
          Arc := Min(M[0], Min(M[1], M[2]));
          Hi := M[0];
          if M[1] > Hi then
              Hi := M[1];
          if M[2] > Hi then
              Hi := M[2];
          Mean := (M[0] + M[1] + M[2]) / 3;
          PassArc := Arc <= Lim;
          PassMean := Mean <= Lim;
          PassMax := Hi <= Lim;
          Escaped := PassArc and not PassMean;
        end;
    end;

  { the returned part: its one surviving log, kept by the complaint, is the
    reason this demo exists - so it is written in, not drawn }
  with FPart[RetIdx] do
    begin
      Lev := RetLev;
      M[0] := RetM0;
      M[1] := RetM1;
      M[2] := RetM2;
      Arc := RetM0;
      Hi := RetM2;
      Mean := (RetM0 + RetM1 + RetM2) / 3;
      PassArc := Arc <= Lim;
      PassMean := Mean <= Lim;
      PassMax := Hi <= Lim;
      Escaped := PassArc and not PassMean;
    end;

  { ---- the three counts ---- }
  FArcOk := 0;
  FMeanOk := 0;
  FMaxOk := 0;
  FEscape := 0;
  FKill := 0;
  for I := 0 to PartN - 1 do
    begin
      if FPart[I].PassArc then
          Inc(FArcOk);
      if FPart[I].PassMean then
          Inc(FMeanOk);
      if FPart[I].PassMax then
          Inc(FMaxOk);
      if FPart[I].Escaped then
          Inc(FEscape);
      { a good part the maximum rule throws away }
      if FPart[I].PassMean and not FPart[I].PassMax then
          Inc(FKill);
    end;

  { ---- the rule's bias, and each station's own ---- }
  FBiasArc := 0;
  FBiasMean := 0;
  for I := 0 to PartN - 1 do
    begin
      FBiasArc := FBiasArc + (FPart[I].Arc - FPart[I].Lev);
      FBiasMean := FBiasMean + (FPart[I].Mean - FPart[I].Lev);
    end;
  FBiasArc := FBiasArc / PartN;
  FBiasMean := FBiasMean / PartN;

  for K := 0 to 2 do
    begin
      SetLength(D, PartN);
      for I := 0 to PartN - 1 do
          D[I] := FPart[I].M[K] - FPart[I].Lev;
      S := 0;
      for I := 0 to PartN - 1 do
          S := S + D[I];
      FInstBias[K] := S / PartN;
      FInstSd[K] := SliceOf(D);
    end;

  with FPart[RetIdx] do
    begin
      FRetLev := Lev;
      FRetArc := Arc;
      FRetMean := Mean;
    end;
  FRetCust := RetCust;

  if FEscape > 0 then
      FVerdict := 'ARCHIVE-OPENS'
  else
      FVerdict := 'ARCHIVE-HOLDS';

  { ---- the scene's own arithmetic ---- }
  FCheckFail := 0;
  if Abs(FRetArc - RetM0) > 0.001 then
      Inc(FCheckFail);
  if Abs(FRetMean - (RetM0 + RetM1 + RetM2) / 3) > 0.001 then
      Inc(FCheckFail);
  if FEscape < 3 then
      Inc(FCheckFail);
  if FBiasArc > -0.05 then
      Inc(FCheckFail);
  if FBiasMean < -0.08 then
      Inc(FCheckFail);
  for K := 0 to 2 do
    if (Abs(FInstBias[K]) > 0.12) or (FInstSd[K] > 0.30) then
        Inc(FCheckFail);

  FReport := Format('483 archive pick  parts %d  arc_ok %d  mean_ok %d  ' +
    'max_ok %d  escape %d  kill %d  bias_arc %.2f  bias_mean %.2f  ' +
    'inst_b %.2f  inst_s %.2f  ret_arc %.2f  ret_mean %.2f  ret_cust %.2f  ' +
    'verdict %s',
    [PartN, FArcOk, FMeanOk, FMaxOk, FEscape, FKill, FBiasArc, FBiasMean,
     Max(Abs(FInstBias[0]), Max(Abs(FInstBias[1]), Abs(FInstBias[2]))),
     Max(FInstSd[0], Max(FInstSd[1], FInstSd[2])),
     FRetArc, FRetMean, FRetCust, FVerdict]) + sLineBreak +
    'TOTAL_FAIL=' + IntToStr(FCheckFail);
end;

procedure TArchiveScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('part,level_true,m1,m2,m3,archive_min,mean,max,' +
      'pass_arc,pass_mean,escaped');
    for I := 0 to PartN - 1 do
      with FPart[I] do
        L.Add(Format('%d,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f,%s,%s,%s',
          [I + 1, Lev, M[0], M[1], M[2], Arc, Mean, Hi,
           BoolToStr(PassArc, True), BoolToStr(PassMean, True),
           BoolToStr(Escaped, True)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TArchiveScene.Report: string;
begin
  Result := FReport;
end;

{ ---- pages --------------------------------------------------------------- }

procedure TArchiveScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, YT, YB2, YL, YG, Y1, Y2, XL, XR: Integer;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '一片三个数，档案只留了一个',
    Format('%d 片边界批，三台站各测一次；档案取最小值，%d 片因此放行',
      [PartN, FEscape]),
    '每台站都合格，规则不合格。', VDemoRed);

  Card(C, 24, 96, 900, 548, '逐片：三次读数与存档值',
    '竖线是三次读数的全距，实心方块 = 档案值（最小），空心圈 = 均值', VDemoBlue);

  XL := 100;
  XR := 884;
  YT := 200;
  YB2 := 486;

  for I := 1 to 4 do
    begin
      YG := YOf(2.6 + I * 0.20, 2.65, 3.55, YT, YB2);
      C.LineF(XL, YG, XR, YG, VDemoGrid, False);
      C.DrawText(Format('%.2f', [2.6 + I * 0.20]), 58, YG - 6, 9, VDemoMuted);
    end;
  C.LineF(XL, YB2, XR, YB2, VDemoGrid, False);
  C.LineF(XL, YT, XL, YB2, VDemoGrid, False);

  YL := YOf(Lim, 2.65, 3.55, YT, YB2);
  C.LineF(XL, YL, XR, YL, VDemoRed, True);
  C.DrawText(Format('判退线 %.2f', [Lim]), XL + 8, YL - 18, 9, VDemoRed);

  for I := 0 to PartN - 1 do
    begin
      X := XL + Round((I + 0.5) * (XR - XL) / PartN);
      Y1 := YOf(FPart[I].Arc, 2.65, 3.55, YT, YB2);
      Y2 := YOf(FPart[I].Hi, 2.65, 3.55, YT, YB2);
      C.LineF(X, Y1, X, Y2, ColIf(FPart[I].Escaped, VDemoRed, VDemoGrid), False);
      C.FillRect(X - 4, Y1 - 4, X + 5, Y1 + 5,
        ColIf(FPart[I].Escaped, VDemoRed, VDemoAmber));
      Ring(C, X, YOf(FPart[I].Mean, 2.65, 3.55, YT, YB2), VDemoBlue);
      if (I mod 4 = 3) or (I = 0) then
          C.DrawText(IntToStr(I + 1), X - 5, YB2 + 10, 9, VDemoMuted);
    end;
  C.DrawText('片号', XR - 4, YB2 + 30, 9, VDemoMuted);

  Card(C, 948, 96, 444, 250, '档案写下了什么', '只有最小值和站号', VDemoAmber);
  C.DrawText(Format('%d / %d 片放行', [FArcOk, PartN]), 968, 146, 20, VDemoAmber);
  C.DrawText(Format('档案比真值低 %.2f 级', [Abs(FBiasArc)]), 968, 186, 11,
    VDemoText);
  C.DrawText(Format('同一批按均值判，只放 %d 片', [FMeanOk]), 968, 208, 11,
    VDemoMuted);
  Para(C, 968, 238, 400, 10, 15, VDemoMuted,
    '取最小值听起来是「留最坏的那次」，实际是「留噪声最小的那次」。'
    + '三台站各自都在自己的公差里，合起来就偏了。');
  C.DrawText('取最小不是保守，是把线往下挪。', 968, 306, 10, VDemoRed);

  Card(C, 948, 368, 444, 276, '结果是什么', '', VDemoRed);
  C.DrawText(FVerdict, 968, 416, 20, VDemoRed);
  C.DrawText(Format('%d 片：档案放行，均值判退', [FEscape]), 968, 458, 11,
    VDemoRed);
  C.DrawText(Format('%d 片：均值放行，最大值判退', [FKill]), 968, 484, 11,
    VDemoMuted);
  { three fixed lines: the numbers must not be split across a break }
  C.DrawText(Format('一片被客户退回：档案 %.2f 放行，', [FRetArc]), 968, 512, 10,
    VDemoText);
  C.DrawText(Format('原始记录 %.2f、%.2f、%.2f。', [RetM0, RetM1, RetM2]), 968,
    532, 10, VDemoText);
  C.DrawText('下一页只看这一片。', 968, 552, 10, VDemoText);

  DeckPageFooter(C, W, H, 1, 6, '总览', '三次测量，一个数存档');
end;

procedure TArchiveScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, X0, X1, YT, YB2, XLim: Integer;
  V: Double;
  S: string;
begin
  DeckHeader(C, W, 2, 6, '一片',
    '退回的那一片，原始记录还在',
    Format('%d 号片：档案 %.2f 放行，客户测 %.2f', [RetIdx + 1, FRetArc,
      FRetCust]),
    '只有被退货的那一片还留着三次读数，其余 23 片的另外两个数已经没了。',
    VDemoRed);

  Card(C, 24, 96, 900, 548, Format('%d 号片的全部记录', [RetIdx + 1]),
    '横轴是级数，三条粗线是三次测量各自的落点', VDemoRed);

  X0 := 150;
  X1 := 860;
  YT := 176;
  YB2 := 386;

  for I := 0 to 3 do
    begin
      X := XOf(2.8 + I * 0.30, 2.8, 4.0, X0, X1);
      C.LineF(X, YT - 6, X, YB2, VDemoGrid, False);
      C.DrawText(Format('%.1f', [2.8 + I * 0.30]), X - 8, YB2 + 10, 9,
        VDemoMuted);
    end;

  { the release line, upper band only }
  XLim := XOf(Lim, 2.8, 4.0, X0, X1);
  C.LineF(XLim, YT - 12, XLim, YB2, VDemoRed, True);
  C.DrawText(Format('判退线 %.2f', [Lim]), XLim + 6, YT - 30, 9, VDemoRed);

  { three measurements }
  for I := 0 to 2 do
    begin
      Y := 206 + I * 76;
      V := FPart[RetIdx].M[I];
      C.DrawText(Format('%d 号站', [I + 1]), 44, Y - 6, 11, VDemoText);
      C.DrawText(Format('sigma %.2f', [StationSd[I]]), 44, Y + 12, 9,
        VDemoMuted);
      C.FillRect(X0, Y - 3, XOf(V, 2.8, 4.0, X0, X1), Y + 3, VDemoBlue);
      C.FillRect(XOf(V, 2.8, 4.0, X0, X1) - 3, Y - 10,
        XOf(V, 2.8, 4.0, X0, X1) + 4, Y + 10, VDemoBlue);
      C.DrawText(Format('%.2f', [V]), XOf(V, 2.8, 4.0, X0, X1) + 10, Y - 8, 11,
        ColIf(V <= Lim, VDemoGreen, VDemoRed));
      if V <= Lim then
          S := '放行'
      else
          S := '判退';
      C.DrawText(S, XOf(V, 2.8, 4.0, X0, X1) + 58,
        Y - 6, 9, ColIf(V <= Lim, VDemoGreen, VDemoRed));
    end;

  { lower band: the three answers, each on its own track, one release line }
  C.LineF(X0, 424, X1, 424, VDemoGrid, False);
  C.DrawText('同一片，三个数，三个结论', 44, 434, 10, VDemoMuted);
  C.LineF(XLim, 456, XLim, 574, VDemoRed, True);
  C.DrawText(Format('判退 %.2f', [Lim]), XLim + 6, 438, 9, VDemoRed);

  for I := 0 to 2 do
      C.LineF(X0, 474 + I * 44, X1, 474 + I * 44, VDemoGrid, False);

  C.DrawText('档案', 44, 468, 11, VDemoAmber);
  C.DrawText('取三次最小', 44, 484, 9, VDemoMuted);
  C.FillRect(XOf(FRetArc, 2.8, 4.0, X0, X1) - 5, 466,
    XOf(FRetArc, 2.8, 4.0, X0, X1) + 6, 482, VDemoAmber);
  C.DrawText(Format('%.2f  放行', [FRetArc]), XOf(FRetArc, 2.8, 4.0, X0, X1) +
    12, 466, 11, VDemoAmber);

  C.DrawText('均值', 44, 512, 11, VDemoBlue);
  C.DrawText('三数平均', 44, 528, 9, VDemoMuted);
  Ring(C, XOf(FRetMean, 2.8, 4.0, X0, X1), 518, VDemoBlue);
  C.DrawText(Format('%.2f  判退', [FRetMean]), XOf(FRetMean, 2.8, 4.0, X0, X1) +
    12, 510, 11, VDemoBlue);

  C.DrawText('客户', 44, 556, 11, VDemoRed);
  C.DrawText('退货复测', 44, 572, 9, VDemoMuted);
  C.FillRect(XOf(FRetCust, 2.8, 4.0, X0, X1) - 4, 556,
    XOf(FRetCust, 2.8, 4.0, X0, X1) + 5, 568, VDemoRed);
  C.DrawText(Format('%.2f  判退', [FRetCust]), XOf(FRetCust, 2.8, 4.0, X0, X1) +
    12, 552, 11, VDemoRed);

  C.DrawText('三条横轨用同一个刻度：越靠右，越接近判退线。', 44, 596, 9,
    VDemoMuted);

  Card(C, 948, 96, 444, 548, '这一片说明了什么', '', VDemoAmber);
  C.DrawText('三次读数：一过两退', 968, 142, 12, VDemoText);
  Para(C, 968, 168, 400, 10, 15, VDemoMuted,
    Format('%.2f 过、%.2f 退、%.2f 退。档案留的是 %.2f，正好是放行的那一次。'
    + '不是有人挑，是规则规定要挑最小的。', [RetM0, RetM1, RetM2, FRetArc]));
  C.DrawText(Format('均值 %.2f，也超线', [FRetMean]), 968, 240, 12, VDemoRed);
  Para(C, 968, 266, 400, 10, 15, VDemoMuted,
    '这一片按三次的平均本来就该判退，是取最小把它救回来的。'
    + '这不是运气不好，是每条片都在经历同一件事。');
  C.DrawText('其余 23 片呢', 968, 334, 12, VDemoText);
  Para(C, 968, 360, 400, 10, 15, VDemoMuted,
    '档案里只剩一个数和一个站号。另外两次没有落盘，所以那 23 片的决定'
    + '没法复核——想重算都没有数。');
  C.DrawText('记录不是日志，是证据。', 968, 462, 12, VDemoAmber);
  Para(C, 968, 488, 400, 10, 15, VDemoMuted,
    '只留一个数，等于只留结论不留过程；结论一旦被质疑，手上没有东西可查。');

  DeckPageFooter(C, W, H, 2, 6, '一片', '被退货的那一片，是唯一查得到的');
end;

procedure TArchiveScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X0, YBar, BarLen: Integer;
  Nm: array [0 .. 2] of Integer;
  Cl: array [0 .. 2] of TRColor;
  Cp: array [0 .. 2] of string;
  SdAvg: Double;
begin
  DeckHeader(C, W, 3, 6, '规则',
    '同一个批，三条规则，三个答案',
    '取最小 / 取均值 / 取最大，各自放行多少片',
    '规则不是精度问题，它直接改判定线。', VDemoAmber);

  Card(C, 24, 96, 760, 548, '三条规则的放行数',
    Format('%d 片边界批，判退线 %.2f', [PartN, Lim]), VDemoAmber);

  Cp[0] := '取最小（MES 现状）';
  Cp[1] := '取均值（推荐）';
  Cp[2] := '取最大（过度保守）';
  Nm[0] := FArcOk;
  Nm[1] := FMeanOk;
  Nm[2] := FMaxOk;
  Cl[0] := VDemoRed;
  Cl[1] := VDemoGreen;
  Cl[2] := VDemoMuted;

  X0 := 300;
  C.LineF(X0, 186, X0, 496, VDemoGrid, False);
  for I := 0 to 2 do
    begin
      YBar := 226 + I * 96;
      C.DrawText(Cp[I], 44, YBar - 6, 11, VDemoText);
      BarLen := Round(Nm[I] / PartN * 420);
      C.FillRect(X0, YBar - 14, X0 + BarLen, YBar + 16, Cl[I]);
      C.DrawText(Format('%d 片', [Nm[I]]), X0 + BarLen + 12, YBar - 8, 14, Cl[I]);
    end;
  C.DrawText('0', X0 - 4, 500, 9, VDemoMuted);
  C.DrawText('24', X0 + 416, 500, 9, VDemoMuted);

  C.DrawText(Format('取最小比取均值多放 %d 片。', [FArcOk - FMeanOk]), 44, 524,
    12, VDemoRed);
  C.DrawText(Format('取最大比取均值少放 %d 片，全是好片。', [FKill]), 44, 550,
    11, VDemoMuted);
  C.DrawText('三条线用的是同一批数据，差的只是最后留哪个数。', 44, 578, 10,
    VDemoMuted);

  Card(C, 800, 96, 592, 548, '为什么三条线不一样', '', VDemoAmber);
  C.DrawText('1  三次数值的散布是随机的', 820, 140, 12, VDemoText);
  Para(C, 820, 164, 550, 10, 15, VDemoMuted,
    '同一片测三次，三个数不会一样。最小的那个不是「最坏的真值」，'
    + '是「这次噪声最负」。它的期望比真值低约 0.85 个 sigma。');
  SdAvg := (FInstSd[0] + FInstSd[1] + FInstSd[2]) / 3;
  C.DrawText('2  所以取最小 = 判定线下移', 820, 232, 12, VDemoText);
  Para(C, 820, 256, 550, 10, 15, VDemoMuted,
    Format('三台站的 sigma 是 %.2f / %.2f / %.2f，平均 %.2f；0.85 个 sigma 就是 '
    + '%.2f 级。档案线从 %.2f 变成了 %.2f。', [FInstSd[0], FInstSd[1],
      FInstSd[2], SdAvg, Abs(FBiasArc), Lim, Lim + FBiasArc]));
  C.DrawText('3  取最大是同一个错误的反面', 820, 340, 12, VDemoText);
  Para(C, 820, 364, 550, 10, 15, VDemoMuted,
    Format('它把线抬到 %.2f，于是 %d 片真值合格的片子被判退。两端都错，'
    + '只有均值不偏。', [Lim + Abs(FBiasArc), FKill]));
  C.DrawText('一条规矩的三条路：', 820, 428, 11, VDemoAmber);
  C.DrawText('取最小 → 放走坏的', 820, 452, 11, VDemoRed);
  C.DrawText('取最大 → 扣下好的', 820, 474, 11, VDemoMuted);
  C.DrawText('取均值 → 答案回到片子本身', 820, 496, 11, VDemoGreen);
  Para(C, 820, 526, 550, 10, 15, VDemoMuted,
    '三种做法用的是同一批数据，区别只在于最后留哪个数。');

  DeckPageFooter(C, W, H, 3, 6, '规则', '同一批数据，三条线，三个答案');
end;

procedure TArchiveScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, YBar, XZero, XP0, XP1, XL, XR: Integer;
  Bias, Sd: Double;
begin
  DeckHeader(C, W, 4, 6, '台站',
    '三台站都合格，问题不在仪器',
    '每台站相对真值的偏倚（点）与 1 sigma 区间（横线）',
    '要怪就怪那条把三个数变成一个的规则。', VDemoBlue);

  Card(C, 24, 96, 760, 548, '三台站的偏差与散布',
    '横轴：相对真值的偏差，单位级；中间竖线是 0', VDemoBlue);

  XL := 150;
  XR := 700;
  XZero := XOf(0, -0.40, 0.40, XL, XR);
  XP0 := XOf(-0.40, -0.40, 0.40, XL, XR);
  XP1 := XOf(0.40, -0.40, 0.40, XL, XR);

  C.LineF(XZero, 200, XZero, 470, VDemoGrid, False);
  C.DrawText('0', XZero - 4, 476, 9, VDemoMuted);
  C.DrawText('-0.40', XP0 - 4, 476, 9, VDemoMuted);
  C.DrawText('+0.40', XP1 - 22, 476, 9, VDemoMuted);

  for I := 0 to 2 do
    begin
      YBar := 240 + I * 74;
      Bias := FInstBias[I];
      Sd := FInstSd[I];
      C.DrawText(Format('%d 号站', [I + 1]), 44, YBar - 6, 11, VDemoText);
      C.DrawText(Format('sigma %.2f', [Sd]), 44, YBar + 10, 9, VDemoMuted);
      C.LineF(XOf(Bias - Sd, -0.40, 0.40, XL, XR), YBar,
        XOf(Bias + Sd, -0.40, 0.40, XL, XR), YBar, VDemoBlue, False);
      C.FillRect(XOf(Bias, -0.40, 0.40, XL, XR) - 3, YBar - 7,
        XOf(Bias, -0.40, 0.40, XL, XR) + 4, YBar + 8, VDemoAmber);
      C.DrawText(Format('偏倚 %s', [Sgn(Bias)]), 712, YBar - 18, 9, VDemoAmber);
    end;

  C.DrawText('每台都在偏倚 ±0.10、sigma 0.30 以内：单独看，三台全部合格。',
    44, 496, 10, VDemoText);
  C.DrawText('没有任何一台需要修，也没有一台能让批跑偏。', 44, 518, 10,
    VDemoMuted);
  C.DrawText('修仪器不会改变这一页的任何一根线——偏倚不在横轴上。', 44, 570, 10,
    VDemoAmber);

  Card(C, 800, 96, 592, 548, '合格 + 合格 + 合格 = 不合格', '', VDemoText);
  C.DrawText(Format('规则偏倚 %s 级', [Sgn(FBiasArc)]), 820, 142, 20, VDemoRed);
  Para(C, 820, 182, 550, 10, 15, VDemoMuted,
    '没有任何一台站需要修，可档案里的那个数系统性偏低。偏倚不在仪器上，'
    + '在「三选一」这一步上。');
  C.DrawText('为什么偏倚落在负侧', 820, 244, 12, VDemoText);
  Para(C, 820, 268, 550, 10, 15, VDemoMuted,
    '三个独立读数取最小，等价于在真值下方挑一个。三次独立正态的最小值'
    + '期望约在 −0.85 sigma，sigma 越大压得越低。它换掉了判定对象：'
    + '判的不再是片子，是这次抽到的最小声。');
  C.DrawText('反过来，最大值的期望在 +0.85 sigma', 820, 356, 12, VDemoText);
  Para(C, 820, 380, 550, 10, 15, VDemoMuted,
    Format('所以取最大也不是「更保险」，它把线抬高 %.2f 级，扣下 %d 片'
    + '真值合格的片子。两个方向一样错。', [Abs(FBiasArc), FKill]));
  C.DrawText('三台站同时合格时，最该查的是组合规则。', 820, 458, 11, VDemoAmber);
  Para(C, 820, 484, 550, 10, 15, VDemoMuted,
    '仪器合格、夹具合格、程序合格，而货放错了——这类事故查到最后，'
    + '往往是一行「取值规则」。');

  DeckPageFooter(C, W, H, 4, 6, '台站', '三台都合格，组合偏倚为负');
end;

procedure TArchiveScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
  S: string;
begin
  DeckHeader(C, W, 5, 6, '后果',
    '多放的那几片，长什么样',
    '逐片列：三次读数、档案值、均值、两种规则下的判词',
    '红行 = 档案放行、均值判退。', VDemoRed);

  Card(C, 24, 96, 1392, 548, '逐片对照',
    Format('%d 片里 %d 片被档案放走；判退线 %.2f', [PartN, FEscape, Lim]),
    VDemoRed);

  C.DrawText('片号', 56, 156, 10, VDemoMuted);
  C.DrawText('真值', 104, 156, 10, VDemoMuted);
  C.DrawText('三次读数（1/2/3 号站）', 168, 156, 10, VDemoMuted);
  C.DrawText('档案', 340, 156, 10, VDemoMuted);
  C.DrawText('均值', 404, 156, 10, VDemoMuted);
  C.DrawText('档案判', 464, 156, 10, VDemoMuted);
  C.DrawText('均值判', 540, 156, 10, VDemoMuted);

  C.DrawText('片号', 764, 156, 10, VDemoMuted);
  C.DrawText('真值', 812, 156, 10, VDemoMuted);
  C.DrawText('三次读数（1/2/3 号站）', 876, 156, 10, VDemoMuted);
  C.DrawText('档案', 1048, 156, 10, VDemoMuted);
  C.DrawText('均值', 1112, 156, 10, VDemoMuted);
  C.DrawText('档案判', 1172, 156, 10, VDemoMuted);
  C.DrawText('均值判', 1248, 156, 10, VDemoMuted);

  for I := 0 to PartN - 1 do
    begin
      if I < 12 then
        begin
          X := 56;
          Y := 186 + I * 26;
        end
      else
        begin
          X := 764;
          Y := 186 + (I - 12) * 26;
        end;
      if FPart[I].Escaped then
          C.FillRect(X - 6, Y - 5, X + 570, Y + 17, $00201818);
      C.DrawText(IntToStr(I + 1), X, Y, 10,
        ColIf(FPart[I].Escaped, VDemoRed, VDemoMuted));
      C.DrawText(Format('%.2f', [FPart[I].Lev]), X + 48, Y, 10, VDemoMuted);
      C.DrawText(Format('%.2f / %.2f / %.2f', [FPart[I].M[0], FPart[I].M[1],
        FPart[I].M[2]]), X + 112, Y, 9, VDemoText);
      C.DrawText(Format('%.2f', [FPart[I].Arc]), X + 284, Y, 10,
        ColIf(FPart[I].Escaped, VDemoAmber, VDemoText));
      C.DrawText(Format('%.2f', [FPart[I].Mean]), X + 348, Y, 10, VDemoText);
      if FPart[I].PassArc then
          S := '放行'
      else
          S := '判退';
      C.DrawText(S, X + 408, Y, 10, ColIf(FPart[I].Escaped, VDemoRed,
        ColIf(FPart[I].PassArc, VDemoGreen, VDemoRed)));
      if FPart[I].PassMean then
          S := '放行'
      else
          S := '判退';
      C.DrawText(S, X + 484, Y, 10, ColIf(FPart[I].PassMean, VDemoGreen,
        VDemoRed));
    end;

  C.DrawText(Format('%d 片里，%d 片档案放行而均值判退。', [PartN, FEscape]),
    56, 512, 11, VDemoText);
  C.DrawText(Format('%d 号片（客户退回）：档案 %.2f 放行，均值 %.2f 判退，客户测 %.2f。',
    [RetIdx + 1, FRetArc, FRetMean, FRetCust]), 56, 538, 10, VDemoRed);
  C.DrawText('读法：档案列永远等于三次读数里的最小值——所以这一列永远看着最安全，'
    + '那不是因为它最好，是因为它被挑过。', 56, 580, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 5, 6, '后果', '统计量落到单片上才叫后果');
end;

procedure TArchiveScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '四条出口，第一条最便宜',
    '改取值规则 / 留全原始记录 / 复判已出货 / 换仪器（没用）',
    '先改规则，仪器一台都不用动。', VDemoGreen);

  Card(C, 24, 100, 348, 380, '改取值规则', '最小 → 均值', VDemoGreen);
  C.DrawText('立刻可做', 44, 152, 18, VDemoGreen);
  Para(C, 44, 196, 300, 10, 15, VDemoText,
    Format('把「取三次最小」改成「取三次均值」，同一批数据下放行数从 %d 降到 %d，'
    + '不动任何硬件。', [FArcOk, FMeanOk]));
  C.DrawText('改法：取值表达式', 44, 268, 9, VDemoMuted);
  C.DrawText('min(x1,x2,x3) → avg(x1,x2,x3)', 44, 284, 9, VDemoAmber);
  Para(C, 44, 310, 300, 10, 15, VDemoMuted,
    Format('均值的偏倚只有 %s 级，剩下的是噪声，不是系统误差。',
    [Sgn(FBiasMean)]));
  C.LineF(44, 420, 356, 420, VDemoGrid, False);
  C.DrawText('代价：判退率上升，要产线认。', 44, 432, 9, VDemoAmber);

  Card(C, 384, 100, 348, 380, '留全原始记录', '三个数都落盘', VDemoBlue);
  C.DrawText('必须做', 404, 152, 18, VDemoBlue);
  Para(C, 404, 196, 300, 10, 15, VDemoText,
    '档案只写一个数和站号，事后无法复算。三次读数、时间、站号、程序版本都要留，'
    + '否则追溯只能靠回忆。');
  C.DrawText('要落盘的四个字段', 404, 268, 9, VDemoMuted);
  C.DrawText('读数 ×3 · 站号 ×3 · 时间戳 ×3 · 程序版本', 404, 284, 9, VDemoAmber);
  Para(C, 404, 310, 300, 10, 15, VDemoMuted,
    '这也是 480/481/482 共同的底座：先有数，才谈得上判。');
  C.LineF(404, 420, 716, 420, VDemoGrid, False);
  C.DrawText('代价：存储与字段改动。', 404, 432, 9, VDemoAmber);

  Card(C, 744, 100, 348, 380, '复判已出货', '按均值重算一遍', VDemoRed);
  C.DrawText(Format('%d 片要复判', [FEscape]), 764, 152, 18, VDemoRed);
  Para(C, 764, 196, 300, 10, 15, VDemoText,
    Format('档案放行、均值判退的 %d 片已经出货。用留存数据把它们挑出来，'
    + '先冻结在客户端，再谈责任。', [FEscape]));
  C.DrawText('复判口径', 764, 268, 9, VDemoMuted);
  C.DrawText('均值重算 → 超线冻结 → 复测确认', 764, 284, 9, VDemoAmber);
  Para(C, 764, 310, 300, 10, 15, VDemoMuted,
    '其中一片已经回来了；剩下的还在客户仓里。');
  C.LineF(764, 420, 1076, 420, VDemoGrid, False);
  C.DrawText('代价：一次召回动作。', 764, 432, 9, VDemoAmber);

  Card(C, 1104, 100, 312, 380, '换仪器', '不是仪器的问题', VDemoMuted);
  C.DrawText('不必要', 1124, 152, 18, VDemoMuted);
  Para(C, 1124, 196, 268, 10, 15, VDemoText,
    Format('三台站偏倚都在 %.2f 以内，sigma 最大 %.2f 级，全部合格。'
    + '换掉一台，规则不变，偏倚照样在。',
    [Max(Abs(FInstBias[0]), Max(Abs(FInstBias[1]), Abs(FInstBias[2]))),
     Max(FInstSd[0], Max(FInstSd[1], FInstSd[2]))]));
  C.DrawText('什么时候才该换', 1124, 292, 9, VDemoMuted);
  C.DrawText('改规则后仍偏，才回头查仪器。', 1124, 308, 9, VDemoAmber);
  C.LineF(1124, 420, 1400, 420, VDemoGrid, False);
  C.DrawText('代价：白花钱，还不解决。', 1124, 432, 9, VDemoMuted);

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '规则与货，两条一起动', VDemoText);
  C.DrawText(Format('%d 片里 %d 片被最小值的规则放走；规则本身把线拉低了 %.2f 级。',
    [PartN, FEscape, Abs(FBiasArc)]), 44, 548, 11, VDemoText);
  C.DrawText(Format('先按均值把 %d 片挑出来复判，再改 MES 的取值规则。',
    [FEscape]), 44, 578, 10, VDemoAmber);
  C.DrawText('同一天把「保留三次原始读数」写进记录规范。', 44, 600, 10,
    VDemoAmber);

  Card(C, 744, 496, 672, 148, '四条坦白', '', VDemoMuted);
  C.DrawText('1  24 片是合成的，三台站的偏倚与 sigma 是设定值。', 764, 540, 9,
    VDemoMuted);
  C.DrawText('2  「最小值偏低 0.85 sigma」是独立同分布下的期望，真实数据会有偏。',
    764, 564, 9, VDemoMuted);
  C.DrawText('3  只算了一个批，没有跨批漂移；跨批要把 481 的那套搬过来。', 764,
    588, 9, VDemoMuted);
  C.DrawText('4  判退线 3.20 取自这条演示线，不是行业值。', 764, 612, 9,
    VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '改一行规则，比换一台仪器便宜');
end;

procedure TArchiveScene.Render(const C: TLearnCanvas; const W, H: Integer;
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
