unit _333_TalentForm;

{

  Window for demo 333 - hiring shortlist (LCL).

  Ported from S:\Industry_Demo\_333_TalentFit\_333_TalentForm.pas.

  The pool is drawn as cards, because a candidate is a person and not a row:
  eight file cards, each with its own six-bar reading, and a stamp in the
  corner that says why the person is in or out.  The right card is the part
  the score cannot say - a budget ruler, a notice-period gantt, and the six
  bars of the three survivors side by side with the shortest one marked.

      header
      KPI strip (survivors / best score / shortest edge / empty seat bill)
      +--------------------------+------------------------------+
      | eight candidate cards     | budget ruler + notice gantt  |
      |                            | + six bars of the survivors  |
      +--------------------------+------------------------------+
      bottom: view filter, export, about

  Port notes:
    * `Max`/`Min` are spelled `Math.Max`/`Math.Min` (see the 333 chart board
      note: a `Windows` import would shadow them with LongInt overloads);
    * `Copy(Name, 1, 6)` on a candidate name becomes `UTF8Copy`, otherwise the
      budget ruler would cut a Chinese character in half;
    * the view filter's `ItemIndex` moves from FormCreate to FormShow behind
      FSilent (defect #19), and ComboPickChange returns early while silent.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, LazUTF8,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _333_TalentScene;

type
  TTalentForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSub: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
    Cell1: TPanel;
    Cap1: TLabel;
    Val1: TLabel;
    Det1: TLabel;
    Cell2: TPanel;
    Cap2: TLabel;
    Val2: TLabel;
    Det2: TLabel;
    Cell3: TPanel;
    Cap3: TLabel;
    Val3: TLabel;
    Det3: TLabel;
    Cell4: TPanel;
    Cap4: TLabel;
    Val4: TLabel;
    Det4: TLabel;
    PanelBody: TPanel;
    CardPhoto: TPanel;
    LblPhotoTitle: TLabel;
    LblPhotoTag: TLabel;
    PaintPhoto: TPaintBox;
    CardCheck: TPanel;
    LblCheckTitle: TLabel;
    LblCheckTag: TLabel;
    PaintCheck: TPaintBox;
    PanelBottom: TPanel;
    LblPickCap: TLabel;
    ComboPick: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TTalentScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FOnlyPass: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPool(const C: TCanvas; const W, H: Integer);
    procedure DrawBoard(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  TalentForm333: TTalentForm;

implementation

{$R *.lfm}

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;
  CPickBg, CBalBg, CFailBg: TColor;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
end;

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(XRight - C.TextWidth(S), Y, S);
  C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Frame(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
begin
  C.Brush.Style := bsClear;
  C.Pen.Color := AColor;
  C.Rectangle(X1, Y1, X2, Y2);
  C.Pen.Color := CInk;
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Width := 1;
end;

function Pick(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

{ ------------------------------------------------------------- candidate cards }

procedure MiniBars(const C: TCanvas; const X, Y, W: Integer;
  const Dims: array of Double; const AShort: Integer);
var
  I, BarW, Gap, Bx, Bh: Integer;
begin
  Gap := 4;
  BarW := (W - Gap * 5) div 6;
  if BarW < 4 then BarW := 4;
  for I := 0 to 5 do
    begin
      Bx := X + I * (BarW + Gap);
      Box(C, Bx, Y, Bx + BarW, Y + 26, C_(240, 240, 235));
      Bh := Round(26 * Math.Max(0, Math.Min(100, Dims[I])) / 100);
      if I = AShort then
        Box(C, Bx, Y + 26 - Bh, Bx + BarW, Y + 26, CRed)
      else
        Box(C, Bx, Y + 26 - Bh, Bx + BarW, Y + 26,
          Pick(Dims[I] >= 70, CBlue, C_(196, 170, 120)));
      Seg(C, Bx, Y + 26 - Round(26 * 0.7), Bx + BarW, Y + 26 - Round(26 * 0.7),
        Pick(I = AShort, CRed, C_(214, 214, 208)), 1);
    end;
end;

function ShortAxis(const Dims: array of Double): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 5 do
    if Dims[I] < Dims[Result] then Result := I;
end;

procedure TTalentForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('333 talent fit');

  CDesk := C_(232, 234, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 213, 208);
  CInk := C_(32, 33, 31);
  CMuted := C_(116, 117, 112);
  CRed := C_(174, 56, 44);
  CGreen := C_(34, 104, 72);
  CBlue := C_(40, 74, 126);
  CAmber := C_(184, 130, 34);
  CPickBg := C_(233, 239, 249);
  CBalBg := C_(233, 244, 237);
  CFailBg := C_(249, 247, 244);

  FScene := TTalentScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardPhoto.Color := CCard;
  CardCheck.Color := CCard;

  Caption := '333 招聘台 — 分数说他们差不多，形状说不是';
  LblTitle.Caption := '招 聘 台';
  LblSub.Caption := '333 · CV 工程师 · 五个槽位当硬线 · 八人池进来，三个人出去';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '候 选 池';
  LblPhotoTag.Caption := '每张卡上的六个短条就是这个人的六条边；角的章写着进出理由';
  LblCheckTitle.Caption := '钱 与 时 间';
  LblCheckTag.Caption := '上：预算尺；中：到岗甘特；下：三条鱼的最短板';

  LblPickCap.Caption := '视图';
  BtnExport.Caption := '导出名单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('全部 8 人');
  ComboPick.Items.Add('只看 3 个过闸的');
end;

procedure TTalentForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TTalentForm.FormShow(Sender: TObject);
begin
  { The filter starts on the whole pool, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 0;
  FSilent := False;
  FOnlyPass := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('先按整池看一遍：谁被哪条硬线挡在外面');
end;

procedure TTalentForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TTalentForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TTalentForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，卡片的行高与甘特的天数刻度跟着重算');
  FReady := True;
end;

procedure TTalentForm.Layout;
var
  W: Integer;
begin
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W := W div 4;
  Cell1.Width := W;
  Cell2.Width := W;
  Cell3.Width := W;
  Cell4.Width := W;
  Cell2.Left := Cell1.Left + W;
  Cell3.Left := Cell2.Left + W;
  Cell4.Left := Cell3.Left + W;

  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 58 div 100;
  if CardPhoto.Width < 500 then CardPhoto.Width := 500;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TTalentForm.UpdateKpi;
var
  R: TTalentResult;
  P, U: TTalent;
begin
  R := FScene.Result_;
  if (R.PickIdx < 0) or (R.RunnerIdx < 0) then Exit;
  P := R.Items[R.PickIdx];
  U := R.Items[R.RunnerIdx];

  Cap1.Caption := '过 闸';
  Val1.Caption := IntToStr(R.PassCount) + '/' + IntToStr(Length(R.Items));
  Det1.Caption := '城市、语言、年限、带队、预算五条硬线';

  Cap2.Caption := '综合分第一';
  Val2.Caption := FormatFloat('0.0', P.Score) + ' 分';
  Det2.Caption := P.Name + ' · ' + FormatFloat('0', P.Salary) + 'k · 到岗 '
    + IntToStr(P.NoticeDays) + ' 天';

  Cap3.Caption := '第二条的短板';
  Val3.Caption := FormatFloat('0', U.MinDim) + ' 分';
  Det3.Caption := U.Name + '：' + U.Verdict;

  Cap4.Caption := '空岗账';
  Val4.Caption := FormatFloat('0', R.VacancyYuan) + ' 元';
  Det4.Caption := '1200 元/天 × ' + IntToStr(P.NoticeDays) + ' 天；'
    + '换成 60 天那位是 72000';
end;

procedure TTalentForm.UpdateStatus(const ANote: string);
var
  R: TTalentResult;
  P, U: TTalent;
begin
  R := FScene.Result_;
  if (R.PickIdx < 0) or (R.RunnerIdx < 0) then
    begin
      LblStatus.Caption := '没有人过全部硬线 —— ' + ANote;
      Exit;
    end;
  P := R.Items[R.PickIdx];
  U := R.Items[R.RunnerIdx];
  LblStatus.Caption := Format('过闸 %d/8 ／ ① %s %.1f 分（最短 %.0f）／ ② %s %.1f 分（最短 %.0f）／ 分差 %.1f，面积差 %.0f ｜ %s',
    [R.PassCount, P.Name, P.Score, P.MinDim, U.Name, U.Score, U.MinDim,
     Abs(P.Score - U.Score), P.AreaPct - U.AreaPct, ANote]);
end;

procedure TTalentForm.DrawPool(const C: TCanvas; const W, H: Integer);
var
  R: TTalentResult;
  I, Col, Row, Cols, Rows, CellW, CellH, X, Y, Shown, ShortIdx: Integer;
  T: TTalent;
  Stamp: string;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Result_;

  Say(C, 14, 6, '八人池，五条硬线', 9, CInk, True);
  Say(C, 14, 24, '灰章 = 被哪一条挡在外面；蓝章 = 过闸；红条 = 这个人最短的那条边', 8,
    CMuted);

  Cols := 2;
  Rows := 4;
  CellW := (W - 28 - 10) div Cols;
  CellH := (H - 42 - 30) div Rows;
  if CellH < 78 then CellH := 78;

  Shown := 0;
  for I := 0 to High(R.Items) do
    begin
      T := R.Items[I];
      if FOnlyPass and not T.HardPass then Continue;
      Col := Shown mod Cols;
      Row := Shown div Cols;
      if Row >= Rows then Break;
      X := 14 + Col * (CellW + 10);
      Y := 42 + Row * (CellH + 6);
      Inc(Shown);

      if I = R.PickIdx then
        Box(C, X, Y, X + CellW, Y + CellH, CPickBg)
      else if I = R.RunnerIdx then
        Box(C, X, Y, X + CellW, Y + CellH, CBalBg)
      else if not T.HardPass then
        Box(C, X, Y, X + CellW, Y + CellH, CFailBg);
      Frame(C, X, Y, X + CellW, Y + CellH, C_(226, 226, 220));

      Stamp := '';
      if I = R.PickIdx then Stamp := '①'
      else if I = R.RunnerIdx then Stamp := '②';

      Say(C, X + 10, Y + 6, T.Name, 10, Pick(T.HardPass, CInk, CMuted), True);
      Say(C, X + 10 + C.TextWidth(T.Name) + 6, Y + 9, T.Role, 7, CMuted);
      if Stamp <> '' then
        SayNum(C, X + CellW - 10, Y + 4, Stamp, 11, CBlue, True);

      Say(C, X + 10, Y + 26, Format('%d 年 · %s · %.1fk · 到岗 %d 天 · 带 %d 人',
        [T.Years, T.City, T.Salary, T.NoticeDays, T.TeamSize]), 7, CMuted);

      ShortIdx := ShortAxis(T.Dims);
      MiniBars(C, X + 10, Y + 44, CellW - 20, T.Dims, ShortIdx);

      if T.HardPass then
        Say(C, X + 10, Y + CellH - 18, Format('最短 %.0f · %s', [T.MinDim, T.Verdict]),
          7, Pick(T.MinDim >= 70, CGreen, CRed))
      else
        Say(C, X + 10, Y + CellH - 18, '✗ ' + T.Reject, 7, CRed);

      Say(C, X + CellW - 10 - C.TextWidth(FormatFloat('0.0', T.Score)), Y + CellH - 18,
        FormatFloat('0.0', T.Score), 7, Pick(T.HardPass, CInk, CMuted));
    end;

  if FOnlyPass then
    Say(C, 14, H - 22, '只看过闸的：三个人，两张是六边形，一张在到岗上缺一条边。', 8, CAmber)
  else
    Say(C, 14, H - 22, '三个人过闸：孙浩、刘洋、张伟。其余五个各被一条硬线挡住。', 8, CAmber);
end;

{ --------------------------------------------------------------- money + time }

procedure TTalentForm.DrawBoard(const C: TCanvas; const W, H: Integer);
var
  R: TTalentResult;
  I, K, Y, X0, X1, Days, Cols, BarH, ColW, Shown: Integer;
  T: TTalent;
  Pct: Double;
  { not `Name`: `Classes` already owns that identifier }
  AxisLabel: string;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Result_;
  X0 := 16;
  X1 := W - 20;

  Say(C, 14, 6, '预算尺：说 25k，就看谁在红线左边', 9, CInk, True);
  Y := 26;
  Box(C, X0, Y, X1, Y + 8, C_(240, 240, 235));
  { 12k .. 30k }
  for K := 12 to 30 do
    if K mod 2 = 0 then
      begin
        Cols := X0 + Round((X1 - X0) * (K - 12) / 18);
        Seg(C, Cols, Y + 8, Cols, Y + 12, C_(206, 206, 200));
        SayNum(C, Cols + 10, Y + 12, IntToStr(K), 6, CMuted);
      end;
  Cols := X0 + Round((X1 - X0) * (25 - 12) / 18);
  Seg(C, Cols, Y - 4, Cols, Y + 22, CRed, 2);
  Say(C, Cols + 3, Y - 16, '预算 25k', 7, CRed, True);

  for I := 0 to High(R.Items) do
    begin
      T := R.Items[I];
      Cols := X0 + Round((X1 - X0) * (T.Salary - 12) / 18);
      if (Cols < X0) or (Cols > X1) then Continue;
      if T.HardPass then
        begin
          Box(C, Cols - 3, Y + 2, Cols + 4, Y + 7, Pick(T.Salary <= 25, CBlue, CRed));
          { six characters, not six bytes }
          Say(C, Cols - 4, Y + 26, UTF8Copy(T.Name, 1, 6), 7, CBlue);
        end
      else
        Box(C, Cols - 2, Y + 3, Cols + 3, Y + 6, C_(206, 200, 194));
    end;

  { notice gantt }
  Y := Y + 60;
  Say(C, 14, Y, '到岗甘特：空一天 1200 元，说"尽快"没有意义', 9, CInk, True);
  Y := Y + 22;
  Say(C, X0, Y, '0', 6, CMuted);
  for K := 1 to 3 do
    begin
      Cols := X0 + Round((X1 - X0 - 40) * K / 3);
      SayNum(C, Cols + 10, Y, IntToStr(K * 30) + ' 天', 6, CMuted);
    end;
  Y := Y + 16;
  BarH := 14;
  Shown := 0;
  for I := 0 to High(R.Items) do
    begin
      T := R.Items[I];
      if not T.HardPass then Continue;
      if Shown >= 3 then Break;
      Inc(Shown);
      Box(C, X0, Y, X1 - 40, Y + BarH, C_(243, 243, 238));
      Days := Round((X1 - X0 - 40) * Math.Min(T.NoticeDays, 90) / 90);
      Box(C, X0, Y, X0 + Days, Y + BarH,
        Pick(T.NoticeDays <= 30, CBlue, Pick(T.NoticeDays <= 45, CAmber, CRed)));
      Say(C, X0 + 4, Y + 1, T.Name + ' · ' + IntToStr(T.NoticeDays) + ' 天', 7,
        C_(255, 255, 255), True);
      SayNum(C, X1 - 6, Y + 1, FormatFloat('0', T.NoticeDays * 1200) + ' 元', 7, CMuted);
      Inc(Y, BarH + 6);
    end;

  { six bars for the three survivors, side by side with the short edge marked }
  Y := Y + 8;
  if Y > H - 96 then Exit;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Y := Y + 6;
  Say(C, 14, Y, '六条边并排：短的画红，和 70 分线比', 8, CInk, True);
  Y := Y + 16;
  ColW := (W - 28) div 6;
  for K := 0 to 5 do
    begin
      AxisLabel := FScene.AxisName(K);
      Say(C, 14 + K * ColW + 2, H - 22, AxisLabel, 7, CMuted);
    end;
  Shown := 0;
  for I := 0 to High(R.Items) do
    begin
      T := R.Items[I];
      if not T.HardPass then Continue;
      if Shown >= 3 then Break;
      Inc(Shown);
      if Y + 26 > H - 26 then Break;
      for K := 0 to 5 do
        begin
          Pct := T.Dims[K];
          Box(C, 14 + K * ColW, Y, 14 + K * ColW + ColW - 6, Y + 22, C_(242, 242, 237));
          Box(C, 14 + K * ColW, Y + 22 - Round(22 * Pct / 100),
            14 + K * ColW + ColW - 6, Y + 22,
            Pick(Pct >= 70, Pick(Shown = 1, CBlue, CGreen), CRed));
          SayNum(C, 14 + K * ColW + ColW - 8, Y + 4, FormatFloat('0', Pct), 6,
            Pick(Pct >= 70, CInk, CRed));
        end;
      Inc(Y, 26);
    end;
end;

procedure TTalentForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TTalentForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPool(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TTalentForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawBoard(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TTalentForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FOnlyPass := ComboPick.ItemIndex = 1;
  PaintPhoto.Invalidate;
  if FOnlyPass then
    UpdateStatus('只看三个过闸的：两张六边形，一张缺到岗')
  else
    UpdateStatus('看整池：五个被硬线挡在外面的人，理由都写在章上');
end;

procedure TTalentForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R: TTalentResult;
  I, K: Integer;
  T: TTalent;
  Row: string;
  FileName: string;
begin
  R := FScene.Result_;
  FileName := DemoOutFile('shortlist', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('rank,name,role,hard_pass,reject,years,city,salary_k,notice_days,'
      + 'team_size,skill,years_ax,salary_ax,notice_ax,team_ax,stable_ax,'
      + 'score,min_dim,area_pct,verdict');
    for I := 0 to High(R.Items) do
      begin
        T := R.Items[I];
        Row := Format('%d,%s,%s,%d,%s,%d,%s,%.1f,%d,%d', [I + 1, T.Name, T.Role,
          Ord(T.HardPass), StringReplace(T.Reject, ',', ' ', [rfReplaceAll]),
          T.Years, T.City, T.Salary, T.NoticeDays, T.TeamSize]);
        for K := 0 to 5 do
          Row := Row + Format(',%.1f', [T.Dims[K]]);
        Row := Row + Format(',%.2f,%.1f,%.1f,%s', [T.Score, T.MinDim, T.AreaPct,
          StringReplace(T.Verdict, ',', ' ', [rfReplaceAll])]);
        Lines.Add(Row);
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TTalentForm.BtnAboutClick(Sender: TObject);
var
  R: TTalentResult;
begin
  R := FScene.Result_;
  ShowMessage('演示 333 ／ 招聘筛选：一句话 → 五个槽位 → 八人池 → 三条硬线'
    + sLineBreak + sLineBreak
    + '为什么分数和形状说的不是一回事：综合分是五个桌面能力的平均，'
    + '平均分天生擅长把一条很短的边摊平。刘洋的到岗要 60 天，'
    + '这一维只有 40 分，摊进五个数里只掉两三分，看不出来；'
    + '画成六条边，它立刻是那张图上唯一一处塌陷。'
    + sLineBreak + sLineBreak
    + '为什么到岗要算钱：岗位空一天 1200 元，60 天就是 7.2 万，'
    + '比这个人一年工资的三分之一还多。招聘里最容易省掉的一栏，'
    + '往往是最贵的一栏。'
    + sLineBreak + sLineBreak
    + '为什么城市、语言、年限是硬线而不是分数：这些不是"差一点"，'
    + '是"不行"——把它们折成分数，就会出现"综合 82 分但不会 Pascal"的推荐。'
    + sLineBreak + sLineBreak
    + Format('当前：%d/8 过闸，① %s %.1f 分，② %s 最短边 %.0f；空岗账 %.0f 元。',
      [R.PassCount, R.Items[R.PickIdx].Name, R.Items[R.PickIdx].Score,
       R.Items[R.RunnerIdx].Name, R.Items[R.RunnerIdx].MinDim, R.VacancyYuan]));
end;

procedure TTalentForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TTalentForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the RIGHT card here: the budget ruler, the notice gantt and
    the six bars are what the source captures. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(420, PaintCheck.ClientHeight);
    DrawBoard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TTalentForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TTalentForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TTalentForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TTalentForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
