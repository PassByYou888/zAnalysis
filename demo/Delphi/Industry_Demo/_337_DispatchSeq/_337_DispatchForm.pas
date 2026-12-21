unit _337_DispatchForm;

{

  Window for demo 337 - dispatch sequence (VCL).

  Left card is a route map: eight stops at their real grid positions, numbered in
  the visit order of the plan you pick, joined into one line.  Stops served after
  their window closed are ringed red.

  Right card is three clock strips - one per plan - each eight blocks from 8:00
  to the van's return, plus the cost split under them.  The shortest route is the
  one with the most red.

      header
      KPI (km / fines / return / best plan)
      +---------------------------+-------------------------+
      | route map, 8 numbered pts | 3 gantt strips + costs  |
      +---------------------------+-------------------------+
      bottom: plan picker, export, about

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.Types, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  _337_DispatchScene;

type
  TDispatchForm = class(TForm)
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
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TDispatchScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FPlan: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawMap(const C: TCanvas; const W, H: Integer);
    procedure DrawClock(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
    function PlanColor(const AIndex: Integer): TColor;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  DispatchForm337: TDispatchForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_337_DispatchSeq';
  DayMinutes = 290.0;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(X, Y, S); C.Brush.Style := bsSolid;
end;

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(XRight - C.TextWidth(S), Y, S); C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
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

function ClockText(const AMinutes: Double): string;
var
  Total, H, M: Integer;
begin
  Total := Round(480 + AMinutes);
  H := Total div 60;
  M := Total mod 60;
  Result := Format('%d:%.2d', [H, M]);
end;

procedure TDispatchForm.FormCreate(Sender: TObject);
begin
  FOutDir := DemoExeDir;

  CDesk := C_(230, 233, 236);
  CCard := C_(255, 255, 255);
  CRule := C_(210, 214, 218);
  CInk := C_(30, 34, 40);
  CMuted := C_(112, 118, 126);
  CRed := C_(176, 58, 46);
  CGreen := C_(32, 108, 76);
  CBlue := C_(36, 72, 132);
  CAmber := C_(186, 128, 26);

  FScene := TDispatchScene.Create;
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

  Caption := '337 派单顺序 — 最近的路，罚得最狠';
  LblTitle.Caption := '派 单 顺 序';
  LblSub.Caption := '337 · 8 个点 · 同一辆车 · 同一个 8:00 · 只换先跑哪家';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '路 线 图';
  LblPhotoTag.Caption := '数字是第几站，红圈是到的时候窗口已经关了';
  LblCheckTitle.Caption := '三 条 时 间 轴';
  LblCheckTag.Caption := '每格一段路或一次卸货，红色那段在窗口外';

  LblPickCap.Caption := '看哪条路线';
  BtnExport.Caption := '导出三条路线';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('原派单顺序（1 到 8）');
  ComboPick.Items.Add('半径最近（最短里程）');
  ComboPick.Items.Add('按时间窗先跑（总成本最低）');
  ComboPick.ItemIndex := 2;
  FPlan := 2;
end;

procedure TDispatchForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TDispatchForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先比里程，再比罚款；里程赢的那个输了成本');
end;

procedure TDispatchForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TDispatchForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，地图与时间轴按新尺寸重算');
  FReady := True;
end;

procedure TDispatchForm.Layout;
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
  CardPhoto.Width := W * 42 div 100;
  if CardPhoto.Width < 380 then CardPhoto.Width := 380;
  if CardPhoto.Width > W - 460 then CardPhoto.Width := W - 460;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TDispatchForm.UpdateKpi;
var
  S: TDispatchScene;
  P: TPlan;
begin
  S := FScene;
  P := S.Plan(S.BestIndex);
  Cap1.Caption := '最 短 里 程';
  Val1.Caption := FormatFloat('0.0', S.Plan(1).TotalKm) + ' km';
  Det1.Caption := '比原顺序省 ' + FormatFloat('0.0', S.Plan(0).TotalKm - S.Plan(1).TotalKm) + ' km';

  Cap2.Caption := '它 的 罚 款';
  Val2.Caption := FormatFloat('0.0', S.Plan(1).PenaltyYuan) + ' 元';
  Det2.Caption := IntToStr(S.Plan(1).LateCount) + ' 个点迟到，'
    + FormatFloat('0.0', S.Plan(1).LateMin) + ' 分钟';

  Cap3.Caption := '按 窗 收 车';
  Val3.Caption := ClockText(S.Plan(2).FinishMin);
  Det3.Caption := '0 个点迟到，比原顺序早 '
    + FormatFloat('0', S.Plan(0).FinishMin - S.Plan(2).FinishMin) + ' 分钟';

  Cap4.Caption := '总 成 本 最 低';
  Val4.Caption := S.PlanName(S.BestIndex);
  Det4.Caption := FormatFloat('0', P.TotalCostYuan) + ' 元／最近那条 '
    + FormatFloat('0', S.Plan(1).TotalCostYuan) + ' 元';
end;

procedure TDispatchForm.UpdateStatus(const ANote: string);
var
  S: TDispatchScene;
  P: TPlan;
begin
  S := FScene;
  P := S.Plan(FPlan);
  LblStatus.Caption := Format('%s：%.1f km ／ 罚款 %.0f 元 ／ %s 收车 ／ 总成本 %.0f 元 ｜ %s',
    [P.Name, P.TotalKm, P.PenaltyYuan, ClockText(P.FinishMin), P.TotalCostYuan, ANote]);
end;

function TDispatchForm.PlanColor(const AIndex: Integer): TColor;
begin
  case AIndex of
    0: Result := CMuted;
    1: Result := CAmber;
  else
    Result := CBlue;
  end;
end;

procedure TDispatchForm.DrawMap(const C: TCanvas; const W, H: Integer);
var
  S: TDispatchScene;
  P: TPlan;
  I, J, Idx, L, T, R, B, Seq, X, Y, OX, OY: Integer;
  MinX, MaxX, MinY, MaxY, Sx, Sy: Double;
  St: TStop;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  P := S.Plan(FPlan);

  Say(C, 14, 6, P.Name + ' 的走法', 10, PlanColor(FPlan), True);
  Say(C, 14, 26, '方＝仓库，圆＝客户，圆里的数字是第几站；线一旦交叉，多半就是绕了',
    8, CMuted);

  L := 40; T := 52; R := W - 24; B := H - 40;
  if R - L < 180 then R := L + 180;
  if B - T < 180 then B := T + 180;

  MinX := 0; MaxX := 0; MinY := 0; MaxY := 0;
  for I := 0 to 7 do
    begin
      St := S.Stop(I);
      if St.X < MinX then MinX := St.X;
      if St.X > MaxX then MaxX := St.X;
      if St.Y < MinY then MinY := St.Y;
      if St.Y > MaxY then MaxY := St.Y;
    end;
  Sx := (R - L) / Max(1, MaxX - MinX);
  Sy := (B - T) / Max(1, MaxY - MinY);
  if Sx < Sy then Sy := Sx;
  Sx := Sy;
  OX := L + Round((R - L - (MaxX - MinX) * Sx) / 2 - MinX * Sx);
  OY := B - Round((B - T - (MaxY - MinY) * Sy) / 2 + MinY * Sy);

  Box(C, L, T, R, B, C_(250, 251, 252));
  Seg(C, L, B, R, B, C_(200, 204, 210));
  Seg(C, L, T, L, B, C_(200, 204, 210));
  Say(C, L, B + 4, '东西向（km）', 7, CMuted);
  Say(C, L + 4, T + 4, '南北向（km）', 7, CMuted);

  { the route }
  for I := 0 to 6 do
    begin
      Idx := P.Visits[I].StopIdx;
      St := S.Stop(Idx);
      X := OX + Round(St.X * Sx);
      Y := OY - Round(St.Y * Sy);
      if I = 0 then
        Seg(C, OX, OY, X, Y, C_(150, 156, 164), 2)
      else
        begin
          St := S.Stop(P.Visits[I - 1].StopIdx);
          Seg(C, OX + Round(St.X * Sx), OY - Round(St.Y * Sy), X, Y,
            C_(150, 156, 164), 2);
        end;
    end;
  Idx := P.Visits[7].StopIdx;
  St := S.Stop(Idx);
  Seg(C, OX + Round(S.Stop(P.Visits[6].StopIdx).X * Sx),
    OY - Round(S.Stop(P.Visits[6].StopIdx).Y * Sy),
    OX + Round(St.X * Sx), OY - Round(St.Y * Sy), C_(150, 156, 164), 2);

  { depot }
  Box(C, OX - 7, OY - 7, OX + 7, OY + 7, CInk);
  Say(C, OX + 9, OY - 8, '仓库', 7, CInk);

  for I := 0 to 7 do
    begin
      Idx := P.Visits[I].StopIdx;
      St := S.Stop(Idx);
      X := OX + Round(St.X * Sx);
      Y := OY - Round(St.Y * Sy);
      if P.Visits[I].LateMin > 0 then
        begin
          C.Brush.Color := CCard;
          C.Brush.Style := bsSolid;
          C.Pen.Color := CRed;
          C.Pen.Width := 2;
          C.Ellipse(X - 11, Y - 11, X + 11, Y + 11);
          C.Pen.Width := 1;
          C.Brush.Color := CRed;
        end
      else
        begin
          C.Pen.Color := CCard;
          C.Brush.Color := PlanColor(FPlan);
        end;
      C.Ellipse(X - 8, Y - 8, X + 8, Y + 8);
      C.Brush.Style := bsClear;
      Say(C, X - 3, Y - 7, IntToStr(I + 1), 8, CCard, True);
      Seq := 0;
      if I = 7 then Seq := 24;
      Say(C, X + 11, Y - 18 + Seq div 24, St.Name, 7, CInk);
      if P.Visits[I].LateMin > 0 then
        Say(C, X + 11, Y - 6, '迟到 ' + FormatFloat('0', P.Visits[I].LateMin) + ' 分', 7, CRed);
    end;

  C.Brush.Style := bsClear;
  Say(C, 14, H - 22, Format('%.1f km，%d 个红圈。', [P.TotalKm, P.LateCount]), 8, CInk, True);
end;

procedure TDispatchForm.DrawClock(const C: TCanvas; const W, H: Integer);
var
  S: TDispatchScene;
  P: TPlan;
  I, K, Y, BarX, BarW, X1, X2, RowY: Integer;
  Pd: array [0 .. 2] of TPlan;
  MaxCost, Fill: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '三条时间轴，同一根 8:00 到收车', 9, CInk, True);
  Say(C, 14, 24, '每格是一段路加一次卸货；竖刻线是该点的窗口关闸时间', 8, CMuted);

  BarX := 118;
  BarW := W - BarX - 96;
  if BarW < 140 then BarW := 140;

  for I := 0 to 2 do
    begin
      P := S.Plan(I);
      Pd[I] := P;
      Y := 54 + I * 54;
      Say(C, 14, Y + 2, P.Name, 9, PlanColor(I), I = S.BestIndex);
      SayNum(C, W - 8, Y + 2, FormatFloat('0', P.TotalCostYuan), 8,
        CInk, I = S.BestIndex);
      Say(C, W - 64, Y + 3, 'km ' + FormatFloat('0.0', P.TotalKm), 7, CMuted);

      Box(C, BarX, Y + 20, BarX + BarW, Y + 36, C_(238, 240, 242));
      for K := 0 to 7 do
        begin
          X1 := BarX + Round(BarW * P.Visits[K].ArriveMin / DayMinutes);
          X2 := BarX + Round(BarW * P.Visits[K].DoneMin / DayMinutes);
          if X2 <= X1 then X2 := X1 + 2;
          if P.Visits[K].LateMin > 0 then
            Box(C, X1, Y + 20, X2, Y + 36, CRed)
          else
            Box(C, X1, Y + 20, X2, Y + 36, PlanColor(I));
        end;
      { the closing minute of each window, as a tick on the strip }
      for K := 0 to 7 do
        begin
          X1 := BarX + Round(BarW * S.Stop(K).WinEnd / DayMinutes);
          if X1 < BarX + BarW then
            Seg(C, X1, Y + 18, X1, Y + 38, C_(120, 124, 130));
        end;
      Say(C, BarX, Y + 38, '8:00', 7, CMuted);
      Say(C, BarX + BarW - 24, Y + 38, ClockText(P.FinishMin), 7, CInk);
      if P.LateCount > 0 then
        Say(C, BarX + BarW - 76, Y + 38, IntToStr(P.LateCount) + ' 红', 7, CRed);
    end;

  RowY := 54 + 3 * 54;
  Seg(C, 14, RowY - 6, W - 14, RowY - 6, CRule);
  Say(C, 14, RowY, '成本拆开：罚款 + 油 + 司机（司机按收车时间算）', 8, CInk, True);
  Inc(RowY, 20);

  MaxCost := 1;
  for I := 0 to 2 do
    if Pd[I].TotalCostYuan > MaxCost then MaxCost := Pd[I].TotalCostYuan;
  for I := 0 to 2 do
    begin
      if RowY + 20 > H - 8 then Break;
      Say(C, 14, RowY, Pd[I].Name, 8, PlanColor(I));
      Say(C, 150, RowY, Format('罚 %.0f ／ 油 %.0f ／ 人 %.0f', [Pd[I].PenaltyYuan,
        Pd[I].FuelYuan, Pd[I].LaborYuan]), 7, CMuted);
      Box(C, 14, RowY + 14, 14 + BarW, RowY + 20, C_(238, 240, 242));
      Fill := BarW * Pd[I].TotalCostYuan / MaxCost;
      Box(C, 14, RowY + 14, 14 + Max(2, Round(Fill)), RowY + 20, PlanColor(I));
      SayNum(C, W - 8, RowY + 8, FormatFloat('0', Pd[I].TotalCostYuan), 8, CInk);
      Inc(RowY, 30);
    end;

  if RowY + 16 < H then
    Say(C, 14, H - 20, Format('一分钟罚款 %.0f 元 = %.2f 公里：绕路省下的油，不够赔一分钟。',
      [5.0, 5.0 / 0.85]), 8, CAmber);
end;

procedure TDispatchForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TDispatchForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawMap(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TDispatchForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawClock(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TDispatchForm.ComboPickChange(Sender: TObject);
var
  P: TPlan;
begin
  FPlan := ComboPick.ItemIndex;
  if FPlan < 0 then FPlan := 0;
  P := FScene.Plan(FPlan);
  PaintPhoto.Invalidate;
  UpdateStatus('地图换成这条走法，' + IntToStr(P.LateCount) + ' 个点落在窗口外');
end;

procedure TDispatchForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, K: Integer;
  P: TPlan;
  Fn: string;
begin
  Fn := DemoOutFile('routes', '.csv');
  L := TStringList.Create;
  try
    L.Add('plan,seq,stop,arrive,start,done,late_min,leg_km');
    for I := 0 to 2 do
      begin
        P := FScene.Plan(I);
        for K := 0 to 7 do
          L.Add(Format('%s,%d,%s,%.1f,%.1f,%.1f,%.1f,%.2f', [P.Name, K + 1,
            FScene.Stop(P.Visits[K].StopIdx).Name, P.Visits[K].ArriveMin,
            P.Visits[K].StartMin, P.Visits[K].DoneMin, P.Visits[K].LateMin,
            P.Visits[K].LegKm]));
        L.Add(Format('%s,,,,,,,%.2f', [P.Name, P.TotalKm]));
      end;
    L.SaveToFile(Fn, TEncoding.UTF8);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 ' + ExtractFileName(Fn));
end;

procedure TDispatchForm.BtnAboutClick(Sender: TObject);
var
  S: TDispatchScene;
begin
  S := FScene;
  ShowMessage('演示 337 ／ 派单顺序：八个点，一辆车，一个 8:00，只换顺序。'
    + sLineBreak + sLineBreak
    + '办公室里照着订单抄下来的顺序：58.3 公里，3 个点迟到，罚款 1,339.5 元。'
    + '排线软件给的最近邻：39.7 公里，省了 18.6 公里，可罚款 1,494.7 元，'
    + '总成本 1,716.9 元，比手抄还贵。'
    + sLineBreak + sLineBreak
    + '按窗口先跑的那条：58.2 公里，跟手抄几乎一样长，0 个点迟到，'
    + '8:45 就收车（实际 11:45），总成本 218 元，是最近那条的八分之一。'
    + sLineBreak + sLineBreak
    + '账其实只有一句：一公里油钱 0.85 元，一分钟罚款 5 元，'
    + '一分钟等于 5.88 公里。绕路能省下的距离，永远不够赔一个迟到的分钟。'
    + sLineBreak + sLineBreak
    + '所以排线的目标函数不是里程，是"迟到分钟 × 5 + 公里 × 0.85 + 收车时间 × 0.75"。'
    + '把里程当目标，就会得到一条又短又赔钱的路线。');
end;

procedure TDispatchForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TDispatchForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.Width := Max(460, PaintPhoto.ClientWidth);
    Bmp.Height := Max(420, PaintPhoto.ClientHeight);
    DrawMap(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Png.Assign(Bmp);
    ForceDirectories(ExtractFilePath(AFileName));
    Png.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TDispatchForm.SaveWindow(const AFileName: string): Boolean;
var
  DC: HDC;
  Bmp: TBitmap;
  Jpg: TJPEGImage;
begin
  Result := False;
  DC := GetDC(Handle);
  Bmp := TBitmap.Create;
  Jpg := TJPEGImage.Create;
  try
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, 0, 0, SRCCOPY);
    Jpg.CompressionQuality := 88;
    Jpg.Assign(Bmp);
    ForceDirectories(ExtractFilePath(AFileName));
    Jpg.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Jpg.Free;
    Bmp.Free;
    ReleaseDC(Handle, DC);
  end;
end;

function TDispatchForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TDispatchForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TDispatchForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
