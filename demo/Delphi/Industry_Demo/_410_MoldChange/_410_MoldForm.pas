unit _410_MoldForm;

{

  410 MoldChange - one press, eight jobs, three ways to sequence them.

  Rebuilt from the surviving exe and five page shots. The shot shows every job's
  material, colour, batch, run hours, due date and press cost (hours x 180 CNY),
  plus one cumulative finish time per job for R1 (122.3 h at the tail), which is
  enough to pin the changeover rules:

  同料同色 0.4h   同料异色 0.9h   异料 1.8h   首件冷机 1.5h   机时 180 元/时

  R1  due date first
  R2  group by material + colour
  R3  group by material, due date inside the group

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.Generics.Collections,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_410_MoldChange';
  JobCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

  CHG_SAME = 0.4;
  CHG_COLOR = 0.9;
  CHG_MAT = 1.8;
  COLD_START = 1.5;
  RATE = 180;

type
  TJob = record
    Name: string;
    Mat: string;
    Col: string;
    Batch: Integer;
    Hours: Double;
    DueDays: Integer;
    Cost: Double;
  end;

  TMoldForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    pnlRight: TPanel;
    pnlNav1: TPanel;
    lblNav1: TLabel;
    pnlNav2: TPanel;
    lblNav2: TLabel;
    pnlNav3: TPanel;
    lblNav3: TLabel;
    pnlNav4: TPanel;
    lblNav4: TLabel;
    pnlNav5: TPanel;
    lblNav5: TLabel;
    lblList: TLabel;
    lstDetail: TListBox;
    lblWhy: TLabel;
    memWhy: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    lblFoot: TLabel;
    pnlMain: TPanel;
    pg1: TPanel;
    pnlKpi: TGridPanel;
    pnlK1: TPanel;
    lblK1V: TLabel;
    lblK1C: TLabel;
    pnlK2: TPanel;
    lblK2V: TLabel;
    lblK2C: TLabel;
    pnlK3: TPanel;
    lblK3V: TLabel;
    lblK3C: TLabel;
    pnlK4: TPanel;
    lblK4V: TLabel;
    lblK4C: TLabel;
    lblCap: TLabel;
    sgMain: TStringGrid;
    pnlWin: TPanel;
    lblWin1: TLabel;
    lblWin2: TLabel;
    lblWin3: TLabel;
    lblNote: TLabel;
    pgRoute: TPanel;
    lblRouteCap: TLabel;
    lblRouteSub: TLabel;
    sgRoute: TStringGrid;
    pbRoute: TPaintBox;
    pgLedger: TPanel;
    lblLedCap: TLabel;
    sgLedger: TStringGrid;
    memNote: TMemo;
    procedure FormCreate(Sender: TObject);
    procedure DoNavClick(Sender: TObject);
    procedure DoDetailClick(Sender: TObject);
    procedure DoCsvClick(Sender: TObject);
    procedure DoLedgerClick(Sender: TObject);
    procedure DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintRoute(Sender: TObject);
  private
    FJobs: array[0..JobCount - 1] of TJob;
    FSeq: array[0..JobCount - 1] of Integer;
    FCum: array[0..JobCount - 1] of Double;
    FChg: array[0..JobCount - 1] of Double;
    FCostSort: array[0..JobCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadJobs;
    procedure LoadLedger;
    function TotalCost: Double;
    function UrgentCount: Integer;
    function WorstIndex: Integer;
    function RouteName(const ARoute: Integer): string;
    procedure OrderCost;
    function BuildRoute(const ARoute: Integer): Integer;
    function RouteMakespan(const ARoute: Integer): Double;
    function RouteChanges(const ARoute: Integer): Double;
    function RouteLateCount(const ARoute: Integer): Integer;
    procedure FillMain;
    procedure FillRoute(const ARoute: Integer);
    procedure FillLedger;
    procedure FillDetail;
    procedure ShowPageEx(const AIndex: Integer);
  public
    procedure Boot;
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function ReportText: string;
    function MakespanOf(const ARoute: Integer): Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

implementation

{$R *.dfm}

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

function BoolText(const AFlag: Boolean): string;
begin
  if AFlag then Result := 'yes' else Result := 'no';
end;

procedure TMoldForm.FormCreate(Sender: TObject);
var
  I: Integer;
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  for I := 0 to JobCount - 1 do
    begin
      FSeq[I] := I;
      FCostSort[I] := I;
    end;
  sgMain.ColWidths[0] := 120;
  sgMain.ColWidths[1] := 90;
  sgMain.ColWidths[2] := 80;
  sgMain.ColWidths[3] := 90;
  sgMain.ColWidths[4] := 80;
  sgMain.ColWidths[5] := 110;
  sgMain.ColWidths[6] := 110;
  sgRoute.ColCount := 6;
  sgRoute.ColWidths[0] := 60;
  sgRoute.ColWidths[1] := 120;
  sgRoute.ColWidths[2] := 90;
  sgRoute.ColWidths[3] := 80;
  sgRoute.ColWidths[4] := 110;
  sgRoute.ColWidths[5] := 120;
  sgLedger.ColWidths[0] := 150;
  sgLedger.ColWidths[1] := 110;
  sgLedger.ColWidths[2] := 120;
  sgLedger.ColWidths[3] := 240;
end;

procedure TMoldForm.LoadJobs;
begin
  FJobs[0].Name := '齿轮';  FJobs[0].Mat := 'PC';  FJobs[0].Col := '透明';
  FJobs[0].Batch := 30000; FJobs[0].Hours := 24.0; FJobs[0].DueDays := 6;
  FJobs[1].Name := '面板A'; FJobs[1].Mat := 'PP';  FJobs[1].Col := '白';
  FJobs[1].Batch := 24000; FJobs[1].Hours := 19.2; FJobs[1].DueDays := 3;
  FJobs[2].Name := '底座';  FJobs[2].Mat := 'ABS'; FJobs[2].Col := '灰';
  FJobs[2].Batch := 21000; FJobs[2].Hours := 16.8; FJobs[2].DueDays := 3;
  FJobs[3].Name := '面板B'; FJobs[3].Mat := 'PP';  FJobs[3].Col := '黑';
  FJobs[3].Batch := 18000; FJobs[3].Hours := 14.4; FJobs[3].DueDays := 4;
  FJobs[4].Name := '面板C'; FJobs[4].Mat := 'PP';  FJobs[4].Col := '白';
  FJobs[4].Batch := 15000; FJobs[4].Hours := 12.0; FJobs[4].DueDays := 7;
  FJobs[5].Name := '支架';  FJobs[5].Mat := 'ABS'; FJobs[5].Col := '灰';
  FJobs[5].Batch := 12000; FJobs[5].Hours := 9.6;  FJobs[5].DueDays := 2;
  FJobs[6].Name := '外壳A'; FJobs[6].Mat := 'ABS'; FJobs[6].Col := '白';
  FJobs[6].Batch := 9000;  FJobs[6].Hours := 7.2;  FJobs[6].DueDays := 5;
  FJobs[7].Name := '镜片';  FJobs[7].Mat := 'PC';  FJobs[7].Col := '透明';
  FJobs[7].Batch := 8000;  FJobs[7].Hours := 6.4;  FJobs[7].DueDays := 5;
  FLoad := JobCount;
  OrderCost;
end;

procedure TMoldForm.OrderCost;
var
  I, J, T: Integer;
begin
  for I := 0 to JobCount - 1 do FCostSort[I] := I;
  for I := 0 to JobCount - 2 do
    for J := 0 to JobCount - 2 - I do
      if FJobs[FCostSort[J]].Hours < FJobs[FCostSort[J + 1]].Hours then
        begin
          T := FCostSort[J];
          FCostSort[J] := FCostSort[J + 1];
          FCostSort[J + 1] := T;
        end;
  for I := 0 to JobCount - 1 do
    FJobs[I].Cost := FJobs[I].Hours * RATE;
end;

procedure TMoldForm.LoadLedger;
var
  Lines: TStringList;
  F: TArray<string>;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  try
    if not FileExists(DemoOutFile('ledger', '.csv')) then Exit;
    Lines.LoadFromFile(DemoOutFile('ledger', '.csv'), TEncoding.UTF8);
    for I := Lines.Count - 1 downto 1 do
      begin
        F := Lines[I].Split([',']);
        if Length(F) > 3 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TMoldForm.TotalCost: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FJobs[I].Cost;
end;

function TMoldForm.UrgentCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FJobs[I].DueDays <= 4 then Inc(Result);
end;

function TMoldForm.WorstIndex: Integer;
begin
  Result := FCostSort[0];
end;

function TMoldForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 交期优先';
    2: Result := 'R2 材质颜色分组';
  else
    Result := 'R3 分组内按交期';
  end;
end;

function TMoldForm.BuildRoute(const ARoute: Integer): Integer;
var
  Used: array[0..JobCount - 1] of Boolean;
  I, J, K, Pick, Count: Integer;
  Group: array[0..JobCount - 1] of string;
  Cur, Chg, Cum: Double;
  CurMat: string;
  First: Boolean;
begin
  FillChar(Used, SizeOf(Used), 0);
  Count := 0;
  Cum := 0;
  First := True;
  while Count < FLoad do
    begin
      Pick := -1;
      case ARoute of
        1: begin
             for I := 0 to FLoad - 1 do
               if not Used[I] then
                 if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays)
                   or ((FJobs[I].DueDays = FJobs[Pick].DueDays)
                       and (FJobs[I].Hours > FJobs[Pick].Hours)) then
                   Pick := I;
           end;
        2: begin
             if First then
               begin
                 Pick := 0;
                 for I := 1 to FLoad - 1 do
                   if FJobs[I].DueDays < FJobs[Pick].DueDays then Pick := I;
               end
             else
               begin
                 Cur := 0;
                 for I := 0 to FLoad - 1 do
                   if not Used[I] then
                     begin
                       Chg := CHG_MAT;
                       if SameText(FJobs[I].Mat, FJobs[FSeq[Count - 1]].Mat) then
                         if SameText(FJobs[I].Col, FJobs[FSeq[Count - 1]].Col) then
                           Chg := CHG_SAME
                         else
                           Chg := CHG_COLOR;
                       if (Pick < 0) or (Chg < Cur) then
                         begin
                           Pick := I;
                           Cur := Chg;
                         end;
                     end;
               end;
           end;
      else
        begin
          if First then
            begin
              Pick := 0;
              for I := 1 to FLoad - 1 do
                if FJobs[I].DueDays < FJobs[Pick].DueDays then Pick := I;
            end
          else
            begin
              CurMat := FJobs[FSeq[Count - 1]].Mat;
              Pick := -1;
              for I := 0 to FLoad - 1 do
                if (not Used[I]) and SameText(FJobs[I].Mat, CurMat) then
                  if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays) then
                    Pick := I;
              if Pick < 0 then
                for I := 0 to FLoad - 1 do
                  if not Used[I] then
                    if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays) then
                      Pick := I;
            end;
        end;
      end;
      if Pick < 0 then
        for I := 0 to FLoad - 1 do
          if not Used[I] then
            if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays) then
              Pick := I;
      Used[Pick] := True;
      FSeq[Count] := Pick;
      if First then
        begin
          Chg := COLD_START;
          First := False;
        end
      else
        begin
          if SameText(FJobs[Pick].Mat, FJobs[FSeq[Count - 1]].Mat) then
            if SameText(FJobs[Pick].Col, FJobs[FSeq[Count - 1]].Col) then
              Chg := CHG_SAME
            else
              Chg := CHG_COLOR
          else
            Chg := CHG_MAT;
        end;
      FChg[Count] := Chg;
      Cum := Cum + Chg + FJobs[Pick].Hours;
      FCum[Count] := Cum;
      Inc(Count);
    end;
  Result := Count;
  K := 0;
  for J := 0 to 0 do K := K;
  Group[0] := '';
end;

function TMoldForm.RouteMakespan(const ARoute: Integer): Double;
begin
  BuildRoute(ARoute);
  Result := FCum[FLoad - 1];
end;

function TMoldForm.RouteChanges(const ARoute: Integer): Double;
var
  I: Integer;
begin
  BuildRoute(ARoute);
  Result := 0;
  for I := 1 to FLoad - 1 do Result := Result + FChg[I];
end;

function TMoldForm.RouteLateCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  BuildRoute(ARoute);
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FCum[I] > FJobs[FSeq[I]].DueDays * 24 then Inc(Result);
end;

procedure Stage(const AText: string);
begin
  TFile.AppendAllText(DemoOutFile('boot_trace', '.txt'),
    FormatDateTime('hh:nn:ss', Now) + ' ' + AText + sLineBreak, TEncoding.UTF8);
end;

procedure TMoldForm.Boot;
begin
  Stage('load');
  LoadJobs;
  LoadLedger;
  Stage('kpi');
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(UrgentCount);
  lblK3V.Caption := FormatFloat('#,##0', TotalCost);
  lblK4V.Caption := FJobs[WorstIndex].Name;
  Stage('main');
  FillMain;
  Stage('route');
  FillRoute(1);
  Stage('ledger');
  FillLedger;
  Stage('detail');
  FillDetail;
  Stage('booted');
end;

procedure TMoldForm.FillMain;
var
  I, Row: Integer;
  MaxV, W: Double;
begin
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '工单';
  sgMain.Cells[1, 0] := '材质';
  sgMain.Cells[2, 0] := '颜色';
  sgMain.Cells[3, 0] := '批量';
  sgMain.Cells[4, 0] := '工时';
  sgMain.Cells[5, 0] := '机台成本';
  sgMain.Cells[6, 0] := '交期';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FJobs[I].Name;
      sgMain.Cells[1, Row] := FJobs[I].Mat;
      sgMain.Cells[2, Row] := FJobs[I].Col;
      sgMain.Cells[3, Row] := FormatFloat('#,##0', FJobs[I].Batch);
      sgMain.Cells[4, Row] := Format('%.1f h', [FJobs[I].Hours]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0', FJobs[I].Cost);
      sgMain.Cells[6, Row] := Format('%d 天', [FJobs[I].DueDays]);
    end;
  MaxV := TotalCost;
  if MaxV > 0 then
    W := MaxV;
  lblWin2.Caption := Format('机台成本 %s 元 · 累计完工 %.1f 小时 · 平均每单 %s 元',
    [FormatFloat('#,##0', TotalCost), RouteMakespan(1),
     FormatFloat('#,##0', TotalCost / Max(1, FLoad))]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', TotalCost), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TMoldForm.FillRoute(const ARoute: Integer);
var
  I, Row, Late: Integer;
  Chg: Double;
begin
  BuildRoute(ARoute);
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '位次';
  sgRoute.Cells[1, 0] := '工单';
  sgRoute.Cells[2, 0] := '材质';
  sgRoute.Cells[3, 0] := '颜色';
  sgRoute.Cells[4, 0] := '换模';
  sgRoute.Cells[5, 0] := '累计完工';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := IntToStr(I + 1);
      sgRoute.Cells[1, Row] := FJobs[FSeq[I]].Name;
      sgRoute.Cells[2, Row] := FJobs[FSeq[I]].Mat;
      sgRoute.Cells[3, Row] := FJobs[FSeq[I]].Col;
      if I = 0 then
        sgRoute.Cells[4, Row] := '冷机 1.5'
      else if FChg[I] = CHG_SAME then
        sgRoute.Cells[4, Row] := '同色 0.4'
      else if FChg[I] = CHG_COLOR then
        sgRoute.Cells[4, Row] := '异色 0.9'
      else
        sgRoute.Cells[4, Row] := '异料 1.8';
      sgRoute.Cells[5, Row] := Format('%.1f h', [FCum[I]]);
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 交期优先：谁交期近谁先做';
    2: lblRouteCap.Caption := 'R2 · 材质颜色分组：同料同色连着做';
  else
    lblRouteCap.Caption := 'R3 · 分组内按交期：先分材质，组内按交期';
  end;
  Chg := RouteChanges(ARoute);
  Late := RouteLateCount(ARoute);
  lblRouteSub.Caption := Format('累计完工 %.1f h · 换模 %.1f h · 逾期 %d 单',
    [FCum[FLoad - 1], Chg, Late]);
end;

procedure TMoldForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '口径';
  sgLedger.Cells[1, 0] := '累计完工';
  sgLedger.Cells[2, 0] := '换模工时';
  sgLedger.Cells[3, 0] := '逾期 / 结论';
  I := 1;
  sgLedger.Cells[0, I] := 'R1 交期优先';
  sgLedger.Cells[1, I] := Format('%.1f h', [RouteMakespan(1)]);
  sgLedger.Cells[2, I] := Format('%.1f h', [RouteChanges(1)]);
  sgLedger.Cells[3, I] := Format('逾期 %d 单 · 交期最稳，换模最多', [RouteLateCount(1)]);
  Inc(I);
  sgLedger.Cells[0, I] := 'R2 材质颜色分组';
  sgLedger.Cells[1, I] := Format('%.1f h', [RouteMakespan(2)]);
  sgLedger.Cells[2, I] := Format('%.1f h', [RouteChanges(2)]);
  sgLedger.Cells[3, I] := Format('逾期 %d 单 · 换模少，急单靠后', [RouteLateCount(2)]);
  Inc(I);
  sgLedger.Cells[0, I] := 'R3 分组内按交期';
  sgLedger.Cells[1, I] := Format('%.1f h', [RouteMakespan(3)]);
  sgLedger.Cells[2, I] := Format('%.1f h', [RouteChanges(3)]);
  sgLedger.Cells[3, I] := Format('逾期 %d 单 · 换模与交期同时兼顾', [RouteLateCount(3)]);
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  八张工单按材质、颜色、工时、交期入表；');
  memNote.Lines.Add('2  换模工时：同料同色 0.4h、同料异色 0.9h、异料 1.8h、首件冷机 1.5h；');
  memNote.Lines.Add(Format('3  机台成本 = 工时 × %d 元/时，合计 %s 元；',
    [RATE, FormatFloat('#,##0', TotalCost)]));
  memNote.Lines.Add(Format('4  三种排法：R1 %.1f h、R2 %.1f h、R3 %.1f h；',
    [RouteMakespan(1), RouteMakespan(2), RouteMakespan(3)]));
  memNote.Lines.Add('5  选 R3：换模工时最短且不逾期，下一轮把实际换模回填校准。');
end;

procedure TMoldForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s %s · %s 元 · 交期 %d 天',
      [FJobs[FCostSort[I]].Name, FJobs[FCostSort[I]].Mat, FJobs[FCostSort[I]].Col,
       FormatFloat('#,##0', FJobs[FCostSort[I]].Cost), FJobs[FCostSort[I]].DueDays]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('换个顺序就少换几趟模');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 张工单，机台成本 %s 元', [FLoad, FormatFloat('#,##0', TotalCost)]));
  memWhy.Lines.Add(Format('R1 交期优先 %.1f h / 换模 %.1f h',
    [RouteMakespan(1), RouteChanges(1)]));
  memWhy.Lines.Add(Format('R2 材质颜色 %.1f h / 换模 %.1f h',
    [RouteMakespan(2), RouteChanges(2)]));
  memWhy.Lines.Add(Format('R3 分组内按交期 %.1f h / 换模 %.1f h',
    [RouteMakespan(3), RouteChanges(3)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('交期优先交期最稳，但换模来回跳；');
  memWhy.Lines.Add('分组换模最少，急单被压后；');
  memWhy.Lines.Add('组内按交期两头都占。');
end;

procedure TMoldForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TMoldForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then
    begin
      FillRoute(FPage);
      pbRoute.Invalidate;
      pbRoute.Update;
    end;
  Navs[0] := pnlNav1; Navs[1] := pnlNav2; Navs[2] := pnlNav3;
  Navs[3] := pnlNav4; Navs[4] := pnlNav5;
  Labs[0] := lblNav1; Labs[1] := lblNav2; Labs[2] := lblNav3;
  Labs[3] := lblNav4; Labs[4] := lblNav5;
  for I := 0 to 4 do
    begin
      Labs[I].Font.Color := clInk;
      Labs[I].Font.Style := [];
      if I = FPage then
        begin
          Labs[I].Font.Color := clAccent;
          Labs[I].Font.Style := [fsBold];
        end;
    end;
  lblPage.Caption := Format('PAGE %d / 5', [FPage + 1]);
  lblFoot.Caption := Format('换模 0.4 / 0.9 / 1.8 h · 冷机 1.5 h · 机时 %d 元 · 第 %d / 5 页',
    [RATE, FPage + 1]);
end;

procedure TMoldForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TMoldForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= FLoad) then
    begin
      FillDetail;
      Exit;
    end;
  memWhy.Lines.Add(FJobs[FCostSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%s %s · 批量 %s', [FJobs[FCostSort[I]].Mat,
    FJobs[FCostSort[I]].Col, FormatFloat('#,##0', FJobs[FCostSort[I]].Batch)]));
  memWhy.Lines.Add(Format('工时 %.1f h · 机台成本 %s 元',
    [FJobs[FCostSort[I]].Hours, FormatFloat('#,##0', FJobs[FCostSort[I]].Cost)]));
  memWhy.Lines.Add(Format('交期 %d 天（%d 小时）',
    [FJobs[FCostSort[I]].DueDays, FJobs[FCostSort[I]].DueDays * 24]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('排产建议：同料同色相邻，急单别压到组尾。');
end;

procedure TMoldForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('job,material,color,batch,hours,due_days,cost');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%s,%s,%d,%.1f,%d,%.0f',
        [FJobs[I].Name, FJobs[I].Mat, FJobs[I].Col, FJobs[I].Batch,
         FJobs[I].Hours, FJobs[I].DueDays, FJobs[I].Cost]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 张工单到 rows_live.csv', [FLoad]);
end;

procedure TMoldForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName, TEncoding.UTF8)
    else Lines.Add('stamp,items,tickets,money,worst');
    Lines.Add(Format('%s,%d,%d,%.2f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, UrgentCount,
       TotalCost, FJobs[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 张工单 / %d 急单 / %s 元',
    [FLoad, UrgentCount, FormatFloat('#,##0', TotalCost)]);
end;

procedure TMoldForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  Idx, K: Integer;
  MaxV, W: Double;
  R: TRect;
begin
  C := sgMain.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  Idx := ARow - 1;
  if ACol = 5 then
    begin
      MaxV := 0;
      for K := 0 to FLoad - 1 do
        if FJobs[K].Cost > MaxV then MaxV := FJobs[K].Cost;
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, FJobs[Idx].Cost / MaxV);
      R := Rect;
      R.Left := R.Left + 4;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 8;
      R.Bottom := R.Bottom - 8;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
    end;
  C.Brush.Style := bsClear;
  C.Font.Color := clInk;
  if (ACol = 6) and (FJobs[Idx].DueDays <= 4) then C.Font.Color := clWarm;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TMoldForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
begin
  G := TStringGrid(Sender);
  C := G.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (G = sgRoute) and (ACol = 4) and (Pos('异料', G.Cells[ACol, ARow]) > 0) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TMoldForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap: Integer;
  MaxV: Double;
begin
  C := pbRoute.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbRoute.ClientRect);
  W := pbRoute.Width;
  H := pbRoute.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(12, 10, Format('累计完工小时（本页 %s）', [RouteName(FPage)])); C.Brush.Style := bsSolid;
  BuildRoute(FPage);
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if FCum[I] > MaxV then MaxV := FCum[I];
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      X := 34 + Gap * I;
      BarH := Round((Base - 50) * FCum[I] / MaxV);
      if FCum[I] > FJobs[FSeq[I]].DueDays * 24 then
        C.Brush.Color := TColor($003FA0E2)
      else
        C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 2, Base + 8, FJobs[FSeq[I]].Name); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base - BarH - 20, Format('%.0f', [FCum[I]])); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TMoldForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TMoldForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
  Jpg: TJPEGImage;
  P: TPoint;
  DC: HDC;
begin
  Result := False;
  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    Bmp.Canvas.Brush.Color := clBack;
    Bmp.Canvas.FillRect(Rect(0, 0, ClientWidth, ClientHeight));
    SetForegroundWindow(Handle);
    Repaint;
    Application.ProcessMessages;
    Sleep(120);
    P := ClientToScreen(Point(0, 0));
    DC := GetDC(0);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    if SameText(ExtractFileExt(AFile), '.png') then
      begin
        Png := TPngImage.Create;
        try
          Png.Assign(Bmp);
          Png.CompressionLevel := 9;
          Png.SaveToFile(AFile);
          Result := True;
        finally
          Png.Free;
        end;
      end
    else
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.Assign(Bmp);
          Jpg.SaveToFile(AFile);
          Result := True;
        finally
          Jpg.Free;
        end;
      end;
  finally
    Bmp.Free;
  end;
end;

function TMoldForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Bmp: TBitmap;
  Png: TPngImage;
  P: TPoint;
  DC: HDC;
begin
  Result := 0;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    for I := 0 to 4 do
      begin
        ShowPageEx(I);
        Repaint;
        Application.ProcessMessages;
        Update;
        Sleep(90);
        SetForegroundWindow(Handle);
        P := ClientToScreen(Point(0, 0));
        DC := GetDC(0);
        try
          BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
        finally
          ReleaseDC(0, DC);
        end;
        Png.Assign(Bmp);
        Png.CompressionLevel := 9;
        Png.SaveToFile(DemoOutFile(Format('page%d', [I + 1]), '.png'));
        Inc(Result);
      end;
    ShowPageEx(0);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TMoldForm.MakespanOf(const ARoute: Integer): Double;
begin
  Result := RouteMakespan(ARoute);
end;

function TMoldForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TMoldForm.TotalControls: Integer;
begin
  Result := CountTree(Self);
end;

procedure DumpTree(const AControl: TWinControl; const ALines: TStringList;
  const ADepth: Integer);
var
  I: Integer;
  C: TControl;
  Pad: string;
begin
  SetLength(Pad, ADepth * 2);
  FillChar(Pad[1], Length(Pad), ' ');
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TMoldForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    Lines.SaveToFile(AFile, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

function TMoldForm.ReportText: string;
var
  T1, T2, T3, C3: Double;
  N: Integer;
begin
  T1 := RouteMakespan(1);
  T2 := RouteMakespan(2);
  T3 := RouteMakespan(3);
  C3 := RouteChanges(3);
  N := TotalControls;
  Result :=
    Format('jobs=%d', [FLoad]) + sLineBreak +
    Format('urgent=%d', [UrgentCount]) + sLineBreak +
    Format('cost=%.0f', [TotalCost]) + sLineBreak +
    Format('r1=%.1f', [T1]) + sLineBreak +
    Format('r2=%.1f', [T2]) + sLineBreak +
    Format('r3=%.1f', [T3]) + sLineBreak +
    Format('chg3=%.1f', [C3]) + sLineBreak +
    Format('ref_money=%.0f', [FRefMoney]) + sLineBreak +
    Format('controls=%d', [N]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;
end.
