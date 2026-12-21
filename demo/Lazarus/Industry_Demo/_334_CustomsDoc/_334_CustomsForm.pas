unit _334_CustomsForm;

{

  Window for demo 334 - the consistency board (LCL).

  Ported from S:\Industry_Demo\_334_CustomsDoc\_334_CustomsForm.pas.

  Four documents, six fields, twenty-four cells.  The board is the interface:
  a cell is green when the four documents say the same thing, red when two of
  them disagree, grey when the document does not carry that field at all -
  and the grey ones are not errors, they are what the document is for.

  The right card is the price of not looking: two blocking cells, one note,
  and the demurrage clock.

      header
      KPI strip (cells filled / conflicts / weakest field / verdict)
      +--------------------------+------------------------+
      | 6 x 4 consistency board   | blockers + six axes    |
      +--------------------------+------------------------+
      bottom: document filter, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate, so the
      preview can be compared pixel for pixel;
    * `Min`/`Max` are spelled `Math.Min`/`Math.Max`: a `Windows` import would
      have shadowed them with the LongInt overloads;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the
      csv goes through `DemoWriteCsv`;
    * the preview is a `TBitmap` saved with a `.png` extension - LCL picks the
      writer from the extension, so `TPngImage` stays out of the unit;
    * the combo index is set in FormShow behind FSilent (defect #19);
    * `FormClose` writes `<exe>_screen.png`, the same evidence a `--shot` run
      leaves, so the click sweep has a picture of its last state.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _334_CustomsScene;

type
  TCustomsForm = class(TForm)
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
    FScene: TCustomsScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FOnlyBad: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawBoard(const C: TCanvas; const W, H: Integer);
    procedure DrawSide(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CustomsForm334: TCustomsForm;

implementation

{$R *.lfm}

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;
  COk, CBad, CNa, CNote: TColor;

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

procedure TCustomsForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('334 customs doc');

  CDesk := C_(232, 234, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 213, 208);
  CInk := C_(32, 33, 31);
  CMuted := C_(116, 117, 112);
  CRed := C_(174, 56, 44);
  CGreen := C_(34, 104, 72);
  CBlue := C_(40, 74, 126);
  CAmber := C_(184, 130, 34);
  COk := C_(236, 246, 240);
  CBad := C_(251, 234, 231);
  CNa := C_(242, 242, 238);
  CNote := C_(250, 246, 230);

  FScene := TCustomsScene.Create;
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

  Caption := '334 报关台 — 四个字段说四句话，取最弱的那句';
  LblTitle.Caption := '一 致 性 板';
  LblSub.Caption := '334 · 128 箱不锈钢法兰 · 六字段 × 四单据 · 离截关 6 小时';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '六 字 段 × 四 单 据';
  LblPhotoTag.Caption := '绿 = 说得一致；红 = 两单打架；灰 = 这份单据本来就不写这一栏';
  LblCheckTitle.Caption := '卡 在 哪 里';
  LblCheckTag.Caption := '两条阻塞、一条备注、一张滞港账单';

  LblPickCap.Caption := '聚焦';
  BtnExport.Caption := '导出核对表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('全部六行');
  ComboPick.Items.Add('只看冲突行');
end;

procedure TCustomsForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TCustomsForm.FormShow(Sender: TObject);
begin
  { A combo box cannot take its index in FormCreate: in an LCL process that
    reaches the widget and dies with EOSError 6 (defect #19).  On the second
    visit - the resize timer - the index is already set, so FSilent guards the
    one time it must be written. }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先整板扫一遍：红格只有两个，其余是灰的不适用');
end;

procedure TCustomsForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    only be stopped by closing the window, so this is where its last picture
    comes from. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TCustomsForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCustomsForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，24 个格子按新宽高重排');
  FReady := True;
end;

procedure TCustomsForm.Layout;
var
  W: Integer;
begin
  { four KPI cells share one row, the board keeps 34 % of the body for the side
    card - the clamps are the source's, so a wide window cannot squeeze either
    card below its readable width }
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
  CardPhoto.Width := W * 66 div 100;
  if CardPhoto.Width < 520 then CardPhoto.Width := 520;
  if CardPhoto.Width > W - 340 then CardPhoto.Width := W - 340;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TCustomsForm.UpdateKpi;
var
  S: TCustomsScene;
begin
  S := FScene;
  Cap1.Caption := '格 子';
  Val1.Caption := IntToStr(24 - S.NaCount) + ' / ' + IntToStr(S.NaCount);
  Det1.Caption := '有值 / 本单不载，加起来正好 24';

  Cap2.Caption := '冲 突';
  Val2.Caption := IntToStr(S.BadCount) + ' 处';
  Det2.Caption := '金额 1,800 美元、净重 384 KG';

  Cap3.Caption := '最弱字段';
  Val3.Caption := FormatFloat('0', S.MinDim) + ' 分';
  Det3.Caption := '金额与净重同时 20 分';

  Cap4.Caption := '判 定';
  Val4.Caption := '扣单';
  Det4.Caption := '压两天 3,600 元，改单 20 分钟';
end;

procedure TCustomsForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('4 单 24 格 ／ 冲突 %d ／ 不适用 %d ／ 最短边 %.0f ／ %.0f 元/天滞港 ｜ %s',
    [FScene.BadCount, FScene.NaCount, FScene.MinDim, 1800.0, ANote]);
end;

{ ------------------------------------------------------------------ board }

procedure TCustomsForm.DrawBoard(const C: TCanvas; const W, H: Integer);
var
  LabelW, HeadH, ColW, RowH, X0, Y0, R, D, X, Y: Integer;
  RowBad, Faded: Boolean;
  S: TCustomsScene;
  Txt: string;
  St: TCellState;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '同一批货，四份单据，逐字段摆在一起', 9, CInk, True);
  Say(C, 14, 24, '红格里不是"没有"，是"两单不一样" —— 这两种情况处理方式完全不同', 8,
    CMuted);

  LabelW := 96;
  HeadH := 30;
  X0 := 14;
  Y0 := 48;
  ColW := (W - X0 - 14 - LabelW) div CdDocs;
  RowH := (H - Y0 - 34) div CdFields;
  if RowH > 76 then RowH := 76;
  if RowH < 40 then RowH := 40;

  { one header strip per document - the four columns of the board }
  for D := 0 to CdDocs - 1 do
    begin
      X := X0 + LabelW + D * ColW;
      Box(C, X, Y0 - HeadH, X + ColW - 2, Y0 - 2, C_(238, 240, 238));
      Say(C, X + 8, Y0 - HeadH + 7, S.DocName(D), 9, CInk, True);
    end;

  { one row per field, one cell per document }
  for R := 0 to CdFields - 1 do
    begin
      Y := Y0 + R * RowH;
      RowBad := False;
      for D := 0 to CdDocs - 1 do
        if S.CellState(R, D) = csBad then RowBad := True;
      { the filter does not delete rows: it greys the rows that do not conflict }
      Faded := FOnlyBad and not RowBad;
      Say(C, X0 + 4, Y + RowH div 2 - 9, S.FieldName(R), 9,
        Pick(RowBad, CRed, Pick(Faded, C_(176, 176, 170), CInk)), True);
      for D := 0 to CdDocs - 1 do
        begin
          X := X0 + LabelW + D * ColW;
          St := S.CellState(R, D);
          Txt := S.CellValue(R, D);
          if Faded then St := csNa;
          case St of
            csOk: Box(C, X, Y, X + ColW - 2, Y + RowH - 2, COk);
            csBad: Box(C, X, Y, X + ColW - 2, Y + RowH - 2, CBad);
            csNote: Box(C, X, Y, X + ColW - 2, Y + RowH - 2, CNote);
          else
            Box(C, X, Y, X + ColW - 2, Y + RowH - 2, CNa);
          end;
          Frame(C, X, Y, X + ColW - 2, Y + RowH - 2, C_(228, 228, 222));

          { a not-applicable cell says so: a missing row would look like an
            error, and the whole point is that it is not one }
          if St = csNa then
            Say(C, X + 8, Y + RowH div 2 - 8, '本单不载', 7, C_(168, 168, 162))
          else
            Say(C, X + 8, Y + RowH div 2 - 8, Txt, 8,
              Pick(St = csBad, CRed, CInk), St = csBad);

          case St of
            csBad: Say(C, X + ColW - 22, Y + 4, '✗', 9, CRed, True);
            csNote: Say(C, X + ColW - 22, Y + 4, '!', 9, CAmber, True);
          end;
        end;
      Seg(C, X0, Y + RowH - 1, W - 14, Y + RowH - 1, C_(226, 226, 220));
    end;

  Say(C, 14, H - 22, '灰格里写"本单不载"：提单从来不出金额，装箱单从来不写 HS —— 这不是缺项，是分工。',
    8, CAmber);
end;

procedure TCustomsForm.DrawSide(const C: TCanvas; const W, H: Integer);
var
  S: TCustomsScene;
  Y, I, BarW, Fill, X: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 8, '判定', 8, CMuted);
  Say(C, 14, 24, S.Verdict, 15, CRed, True);

  Y := 60;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Y := Y + 8;
  Say(C, 14, Y, '阻 塞 一 · 金 额', 8, CInk, True);
  Y := Y + 18;
  Say(C, 14, Y, '发票 USD 46,800 ／ 报关 USD 48,600', 8, CRed);
  Y := Y + 16;
  Say(C, 14, Y, '差 1,800 美元：不是报价变了，是 6 和 8 换位', 8, CMuted);

  Y := Y + 24;
  Say(C, 14, Y, '阻 塞 二 · 净 重', 8, CInk, True);
  Y := Y + 18;
  Say(C, 14, Y, '装箱单净重 = 毛重 3,264 KG', 8, CRed);
  Y := Y + 16;
  Say(C, 14, Y, '128 箱包装合计 384 KG 被写成 0', 8, CMuted);

  Y := Y + 24;
  Say(C, 14, Y, '备 注 · HS 依 据', 8, CInk, True);
  Y := Y + 18;
  Say(C, 14, Y, '装箱单漏了"不锈钢"这个材质词', 8, CAmber);
  Y := Y + 16;
  Say(C, 14, Y, '编码 7307.21 缺少可支撑的描述', 8, CMuted);

  { six fields, six bars, and the 80 % tick the release line sits on }
  Y := Y + 26;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Y := Y + 10;
  Say(C, 14, Y, '六条边，取最短的', 8, CInk, True);
  Y := Y + 16;
  BarW := W - 96;
  for I := 0 to CdFields - 1 do
    begin
      if Y + 18 > H - 68 then Break;
      Say(C, 14, Y, S.FieldName(I), 7, CMuted);
      Box(C, 66, Y + 3, 66 + BarW, Y + 12, C_(238, 238, 233));
      Fill := Round(BarW * S.Axis(I) / 100);
      Box(C, 66, Y + 3, 66 + Fill, Y + 12,
        Pick(S.Axis(I) >= 80, CGreen, Pick(S.Axis(I) >= 40, CAmber, CRed)));
      X := 66 + Round(BarW * 0.8);
      Seg(C, X, Y, X, Y + 15, CInk, 1);
      SayNum(C, W - 14, Y, FormatFloat('0', S.Axis(I)), 7, CInk);
      Inc(Y, 18);
    end;

  { the closing line only appears when the card is tall enough to hold it }
  if Y + 30 < H then
    begin
      Seg(C, 14, Y + 4, W - 14, Y + 4, CRule);
      Say(C, 14, Y + 10, '放行不是"平均分够了"，', 8, CInk, True);
      Say(C, 14, Y + 26, '是最弱那一栏也过得去。', 8, CInk, True);
    end;
end;

procedure TCustomsForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { A paint handler that raises would leave a blank card and no explanation;
    this is the explanation. }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TCustomsForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawBoard(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCustomsForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawSide(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCustomsForm.ComboPickChange(Sender: TObject);
begin
  if ComboPick.ItemIndex = 1 then
    begin
      FOnlyBad := True;
      UpdateStatus('只看冲突行：金额、净重两行红，其余四行已淡出');
    end
  else
    begin
      FOnlyBad := False;
      UpdateStatus('整板看：灰格子占了十格，它们不是错误');
    end;
  PaintPhoto.Invalidate;
end;

procedure TCustomsForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R, D: Integer;
  St: string;
  FileName: string;
begin
  { the whole board, one row per cell, so the csv can be checked against the
    picture cell by cell }
  FileName := DemoOutFile('customs_board', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('field,doc,value,state');
    for R := 0 to CdFields - 1 do
      for D := 0 to CdDocs - 1 do
        begin
          case FScene.CellState(R, D) of
            csOk: St := 'ok';
            csBad: St := 'conflict';
            csNote: St := 'note';
          else
            St := 'na';
          end;
          { a value carries its own commas: "USD 46,800" would split into two
            columns without this }
          Lines.Add(Format('%s,%s,%s,%s', [FScene.FieldName(R),
            FScene.DocName(D), StringReplace(FScene.CellValue(R, D), ',', ' ',
            [rfReplaceAll]), St]));
        end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TCustomsForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 334 ／ 报关一致性：四份单据 × 六个字段 = 24 格'
    + sLineBreak + sLineBreak
    + '为什么灰格不算错：提单本来就不写申报金额、净重和 HS 编码，'
    + '装箱单本来就不写 HS。把它们当"缺项"去追，等于让货代交一份'
    + '他从来不出具的文件。灰格子写"本单不载"，是对单据分工的尊重。'
    + sLineBreak + sLineBreak
    + '为什么金额那格要看差值形态：46,800 与 48,600 差 1,800，'
    + '正是 6 和 8 换了位。如果差的是 2,000 整，那更像"改了口价"，'
    + '处理方式完全不同——一个改单，一个要重谈。'
    + sLineBreak + sLineBreak
    + '为什么净重等于毛重是硬红灯：128 箱、每箱 3 KG 包装，'
    + '合计 384 KG。写成 0 不是打字错误，是整柜货在关务系统里'
    + '没有包装，查验时会被当作申报不实。'
    + sLineBreak + sLineBreak
    + '放行看最短边：这单六个字段里两个 20 分，平均 70 分很好看，'
    + '但那两个 20 分一个罚钱一个扣货。');
end;

procedure TCustomsForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TCustomsForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the board card on the left, not the side card - and that is
    what the Delphi source captures. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(420, PaintPhoto.ClientHeight);
    DrawBoard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TCustomsForm.SaveWindow(const AFileName: string): Boolean;
begin
  { A GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead. }
  Result := CaptureForm(Self, AFileName);
end;

function TCustomsForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCustomsForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCustomsForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
