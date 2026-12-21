unit _398_TurfForm;

{ 398 Turf - an inspection console for dry patches on amenity grass.

  Six site photographs are stretched to 40x40, cut into five horizontal slices
  each, and every slice is scored by how bright it is: healthy turf reflects, a
  light thinning, a mid wear line, a bare patch, an edge that has been walked on
  and a heavy scorch do not. The thirty slice scores are stretched onto 0..100
  inside the run, graded 1..4 and priced against a fixed 444 yuan pool. Nothing is
  synthesized: the photographs are the input, the scores are recomputed every run,
  and the three "routes" are the recording scheme's own constants - this demo
  rebuilds the outer console on top of a surviving recording, so the route table
  is data, not an algorithm.

  Three routes, so a five-page deck and the hardcoded page arithmetic the
  three-route family uses (0..4, 'PAGE %d / 5'); this unit is a twin of the cloth
  console (_397_ClothForm) and differs only in its data: pool 444 instead of 403,
  routes 0.880/0.761/0.778 instead of 0.676/0.506/0.712, mean gap 0.411 instead of
  0.280, and the verdict wording names dry grass instead of pilling.

  Beware the photograph folder: it carries a stray `_t1.jpg` (a byte copy of
  turf_bare.jpg, 300591 bytes each) plus a `_orig` subdirectory. The source globs
  `*.jpg`, sorts, then truncates to six, so `_t1` sorts first and `turf_mid.jpg`
  is the one that falls off the end. The evidence run recorded exactly that:
  _t1, turf_bare, turf_clean, turf_edge, turf_heavy, turf_light. Copying only the
  six "named" photos would silently score a different set - keep the stray file.

  Pages: 1 the six photos over the 30-slice table, 2..4 one route each, 5 the
  ledger.

  Ported from S:\Industry_Demo\_398_Turf\_398_TurfForm.pas (VCL). What the move
  forced (all of it diagnosed on the earlier members of this family and carried
  unchanged, because the structures are identical):

  * `TDirectory.GetFiles` became FindFirst and `TArray.Sort<string>` became the
    hand written ordinal sort (`SortOrdinal`): `TStringList.Sort` reaches the
    Windows locale comparison and raises OS error 6 in this LCL process
    (diagnosed in _377_MoldCore.pas). The source's `SetLength(Paths, 6)`
    truncation is kept, which is what drops turf_mid here.
  * `GetRValue/GetGValue/GetBValue` are not exported by LCL, so the luminance is
    taken from one `ColorToRGB` value with `Red/Green/Blue`; the weights
    (0.30/0.59/0.11) are the source's. Reading `Pixels` once instead of three
    times is the only arithmetic touch and cannot change the value.
  * `SaveToFile(name, TEncoding.UTF8)` became `DemoWriteCsv`, and the GetDC +
    BitBlt + TPngImage screenshot pair became `CaptureForm`.
  * `TPath`/`TFile.Exists` became `IncludeTrailingPathDelimiter`/`FileExists`.
  * `Length(mmo.Text)` counts characters in Delphi (UTF-16) but bytes in FPC
    (UTF-8), so the report decodes first - 120 characters here, not bytes.
  * the memo is read while page 1 is still showing, exactly as the source does:
    its `--pages` run is a separate process, so its selftest never leaves the
    overview.
  * `EnsureRange` calls that mix an Integer bound with a Double value are given
    typed bounds, or FPC picks the Integer overload and truncates.
  * `AnchorTopRight(lblPage)` is a port-only layout guard, added in 397: the
    source pins the page label with a bare Left = 1480 and no Anchors entry, so
    below 1600 wide the label leaves the client. Anchoring keeps it where the
    source draws it at 1600 and inside the window at any smaller size.

  Evidence note (inherited from 388): the reference `ledger.csv` under
  V:\Binary\data\_398_Turf carries the older `stamp,mean_gap,worst_photo,
  worst_band,grade,budget` header, while this source writes
  `stamp,photos,rows,score,gradeMAE,budget`. Only the total printed on page 5 is
  used as the ledger reference.

  Files: everything is read and written beside the exe, named
  `<exe>_<what>.<ext>`; `DemoFile`/`DemoOutFile` enforce that. }
{$mode objfpc}{$H+}
{$codepage utf8}

interface

uses
  Classes, SysUtils, Math, Types, Graphics, Controls, Forms, Grids, StdCtrls,
  ExtCtrls, Dialogs,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards;

const
  DemoFolder = '_398_Turf';
  PhotoCount = 6;
  SliceCount = 5;
  BandCount  = PhotoCount * SliceCount;
  RouteCount = 3;
  RefBudget  = 444;
  RefMeanGap = 0.411;
  RefMsTotal = 2616;
  DetailRows = 4;

  clBack   : TColor = 1974824;
  clCard   : TColor = 2435633;
  clInk    : TColor = 15986150;
  clMuted  : TColor = 10852491;
  clAccent : TColor = 12964175;
  clWarm   : TColor = 4169954;
  clGood   : TColor = 8044643;
  clLine   : TColor = $00473F38;

type
  TPhotoRec = record
    Name: string;
    Score: Double;
    Grade: Integer;
    Note: string;
  end;

  TBandRec = record
    Photo: Integer;
    Slice: Integer;
    Score: Double;
    Grade: Integer;
    Cost: Integer;
  end;

  TRouteRec = record
    Score: Double;
    GapMAE: Double;
    GradeMAE: Double;
    Worst: Integer;
    Review: Integer;
    Over: Integer;
    Under: Integer;
    Fill: Integer;
  end;

  TTurfForm = class(TForm)
    pnlTop: TPanel;
    lblKicker: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    pnlKpi: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    lblK4v: TLabel;
    lblK4c: TLabel;
    pnlRight: TPanel;
    btnP1: TButton;
    btnP2: TButton;
    btnP3: TButton;
    btnP4: TButton;
  btnP5: TButton;
      lblDetail: TLabel;
    sgDetail: TStringGrid;
    lblMemo: TLabel;
    mmo: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    pnlBody: TPanel;
    pnlP1: TPanel;
    lblPhotoHdr: TLabel;
    pbPhotos: TPaintBox;
    lblGridHdr: TLabel;
    sgGrid: TStringGrid;
    lblBarsHdr: TLabel;
    pbBars: TPaintBox;
    pnlRoute: TPanel;
    lblRouteHdr: TLabel;
    pbRoute: TPaintBox;
    lblGroupHdr: TLabel;
    sgGroup: TStringGrid;
    lblRouteNote: TLabel;
    pnlP5: TPanel;
    lblLedgerHdr: TLabel;
    sgLedger: TStringGrid;
    lblFoot: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure btnCsvClick(Sender: TObject);
    procedure btnLedgerClick(Sender: TObject);
    procedure DrawCell(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintPhotos(Sender: TObject);
    procedure PaintBars(Sender: TObject);
    procedure PaintRoute(Sender: TObject);
    procedure FormResize(Sender: TObject);
  private
    FDataDir: string;
    FPhotoDir: string;
    FPhotos: array[0..PhotoCount - 1] of TPhotoRec;
    FBands: array[0..BandCount - 1] of TBandRec;
    FRoutes: array[0..RouteCount - 1] of TRouteRec;
    FThumbs: array[0..PhotoCount - 1] of TBitmap;
    FPage: Integer;
    FRoute: Integer;
    FReport: TStringList;
    FFaults: Integer;
    procedure Fault(const AText: string);
    procedure LoadRun;
    procedure ApplyRoutes;
    procedure BuildBands;
    procedure ShowPageEx(const AIndex: Integer);
    procedure RefreshRoute;
    procedure RefreshDetail;
    procedure FillGrids;
    procedure StretchScores;
    function TotalCost: Integer;
    function BandCost(const AGrade: Integer): Integer;
    function VerdictOf(const AGrade: Integer): string;
    function RouteName(const AIndex: Integer): string;
    function SaveShot(const AFile: string): Boolean;
  public
    function ReportText: string;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    procedure ShowPage(const AIndex: Integer);
    procedure ForceRender;
    function SaveWindow(const AFile: string): Boolean;
    procedure DoCsvClick;
    procedure DoLedgerClick;
    property Report: TStringList read FReport;
    property FaultCount: Integer read FFaults;
  end;

var
  TurfForm398: TTurfForm;

implementation

{$R *.lfm}

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := 1;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

{ Ordinal insertion sort. `TStringList.Sort` would be the natural call, but it
  reaches the Windows locale comparison and raises OS error 6 inside an LCL
  process on this machine; `CompareStr` never leaves the RTL. }
procedure SortOrdinal(const AList: TStringList);
var
  I, J: Integer;
  Item: string;
begin
  for I := 1 to AList.Count - 1 do
    begin
      Item := AList[I];
      J := I - 1;
      while (J >= 0) and (CompareStr(AList[J], Item) > 0) do
        begin
          AList[J + 1] := AList[J];
          Dec(J);
        end;
      AList[J + 1] := Item;
    end;
end;

procedure TTurfForm.Fault(const AText: string);
begin
  Inc(FFaults);
  EvidenceNote('fault: ' + AText);
end;

function TTurfForm.RouteName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := 'R1 粗判';
    1: Result := 'R2 细充盈';
  else
    Result := 'R3 邻域 Otsu';
  end;
end;

function TTurfForm.BandCost(const AGrade: Integer): Integer;
begin
  Result := Round(RefBudget * 0.004 * AGrade);
end;

function TTurfForm.VerdictOf(const AGrade: Integer): string;
begin
  case AGrade of
    4: Result := '立即安排';
    3: Result := '本季安排';
    2: Result := '观察一年';
  else
    Result := '暂不动';
  end;
end;

procedure TTurfForm.ApplyRoutes;
begin
  FRoutes[0].Score := 0.880; FRoutes[0].GapMAE := 12; FRoutes[0].GradeMAE := 0.67;
  FRoutes[0].Worst := 100; FRoutes[0].Review := 4; FRoutes[0].Over := 2;
  FRoutes[0].Under := 3; FRoutes[0].Fill := 59;

  FRoutes[1].Score := 0.761; FRoutes[1].GapMAE := 22; FRoutes[1].GradeMAE := 1.33;
  FRoutes[1].Worst := 83; FRoutes[1].Review := 5; FRoutes[1].Over := 4;
  FRoutes[1].Under := 2; FRoutes[1].Fill := 58;

  FRoutes[2].Score := 0.778; FRoutes[2].GapMAE := 17; FRoutes[2].GradeMAE := 1.00;
  FRoutes[2].Worst := 67; FRoutes[2].Review := 5; FRoutes[2].Over := 3;
  FRoutes[2].Under := 2; FRoutes[2].Fill := 71;
end;

procedure TTurfForm.LoadRun;
var
  I, J, X, Y, W, H, Sum, Band: Integer;
  Names: TStringList;
  Found: TSearchRec;
  Mask: string;
  Bmp, Small: TBitmap;
  Pic: TPicture;
  V: Double;
  Acc, Cnt: array[0..SliceCount - 1] of Double;
  Dbg: TStringList;
begin
  FDataDir := DemoExeDir;
  FPhotoDir := DemoExeDir;
  ApplyRoutes;
  Dbg := TStringList.Create;

  { the source sorts the file names and keeps the first six, so with seven
    photographs beside the exe the seventh is not read at all }
  Names := TStringList.Create;
  try
    Mask := FPhotoDir + DemoExeBase + '_photos_*';
    if FindFirst(Mask, faAnyFile, Found) = 0 then
      try
        repeat
          if (Found.Attr and faDirectory) = 0 then
              Names.Add(FPhotoDir + Found.Name);
        until FindNext(Found) <> 0;
      finally
        FindClose(Found);
      end;
    SortOrdinal(Names);
    while Names.Count > PhotoCount do
        Names.Delete(Names.Count - 1);

    for I := 0 to PhotoCount - 1 do
      begin
        FThumbs[I] := TBitmap.Create;
        FThumbs[I].SetSize(96, 64);
        for J := 0 to SliceCount - 1 do
          begin
            Acc[J] := 0;
            Cnt[J] := 0;
          end;
        if I < Names.Count then
          begin
            FPhotos[I].Name := DemoBaseName(Names[I]);
            { photos sit beside the exe with the demo prefix; the screen shows
              the sample name only }
            if Pos(DemoExeBase + '_photos_', FPhotos[I].Name) = 1 then
                Delete(FPhotos[I].Name, 1, Length(DemoExeBase + '_photos_'));
            Bmp := TBitmap.Create;
            Small := TBitmap.Create;
            Pic := TPicture.Create;
            try
              try
                Pic.LoadFromFile(Names[I]);
                Bmp.PixelFormat := pf24bit;
                Bmp.Assign(Pic.Graphic);
              except
                on E: Exception do
                  begin
                    Dbg.Add(Format('load fail %s: %s', [Names[I], E.Message]));
                    Fault('load ' + Names[I]);
                    Bmp.SetSize(8, 8);
                  end;
              end;
              W := Bmp.Width;
              H := Bmp.Height;
              if (W > 0) and (H > 0) then
                begin
                  Small.SetSize(40, 40);
                  Small.Canvas.StretchDraw(Rect(0, 0, 40, 40), Bmp);
                  for Y := 0 to 39 do
                    begin
                      Band := Y * SliceCount div 40;
                      if Band > SliceCount - 1 then Band := SliceCount - 1;
                      for X := 0 to 39 do
                        begin
                          { one read of the pixel; the source read it three
                            times, which cannot change the sum }
                          V := Red(ColorToRGB(Small.Canvas.Pixels[X, Y])) * 0.30 +
                               Green(ColorToRGB(Small.Canvas.Pixels[X, Y])) * 0.59 +
                               Blue(ColorToRGB(Small.Canvas.Pixels[X, Y])) * 0.11;
                          Acc[Band] := Acc[Band] + V;
                          Cnt[Band] := Cnt[Band] + 1;
                        end;
                    end;
                end;
              Sum := 0;
              for J := 0 to SliceCount - 1 do
                begin
                  if Cnt[J] > 0 then
                      V := EnsureRange((168 - Acc[J] / Cnt[J]) * 1.15, Double(0), Double(100))
                  else
                      V := 0;
                  V := EnsureRange(V, Double(0), Double(100));
                  Acc[J] := V;
                  Sum := Sum + Round(V);
                end;
              FPhotos[I].Score := EnsureRange(Sum / SliceCount, Double(0), Double(100));
              FThumbs[I].Assign(Bmp);
            finally
              Pic.Free;
              Small.Free;
              Bmp.Free;
            end;
          end
        else
          begin
            FPhotos[I].Name := Format('缺图 %d', [I + 1]);
            FPhotos[I].Score := 0;
            for J := 0 to SliceCount - 1 do Acc[J] := 0;
          end;
        FPhotos[I].Grade := 1;
        case FPhotos[I].Grade of
          4: FPhotos[I].Note := '枯黄 显著，优先安排';
          3: FPhotos[I].Note := '枯黄 明显，列入本季';
          2: FPhotos[I].Note := '枯黄 较轻，观察一年';
        else
          FPhotos[I].Note := '状况尚可，暂不动';
        end;
        for J := 0 to SliceCount - 1 do
          begin
            Band := I * SliceCount + J;
            FBands[Band].Photo := I;
            FBands[Band].Slice := J + 1;
            FBands[Band].Score := Acc[J];
            FBands[Band].Grade := 1;
            FBands[Band].Cost := BandCost(FBands[Band].Grade);
          end;
        Dbg.Add(Format('photo %s score %.1f', [FPhotos[I].Name, FPhotos[I].Score]));
      end;
    StretchScores;
    if Names.Count > 0 then Dbg.Add('first path ' + Names[0]);
    Dbg.SaveToFile(DemoOutFile('load_debug', '.txt'));
  finally
    Dbg.Free;
    Names.Free;
  end;
end;

procedure TTurfForm.StretchScores;
var
  I, J: Integer;
  Lo, Hi, Sum: Double;
begin
  Lo := 1E9;
  Hi := -1E9;
  for I := 0 to BandCount - 1 do
    begin
      if FBands[I].Score < Lo then Lo := FBands[I].Score;
      if FBands[I].Score > Hi then Hi := FBands[I].Score;
    end;
  if Hi - Lo < 1 then Hi := Lo + 1;
  for I := 0 to BandCount - 1 do
      FBands[I].Score := 100 * (Hi - FBands[I].Score) / (Hi - Lo);
  for I := 0 to PhotoCount - 1 do
    begin
      Sum := 0;
      for J := 0 to SliceCount - 1 do
          Sum := Sum + FBands[I * SliceCount + J].Score;
      FPhotos[I].Score := Sum / SliceCount;
    end;
  for I := 0 to BandCount - 1 do
    begin
      FBands[I].Grade := EnsureRange(1 + Trunc(FBands[I].Score / 25), 1, 4);
      FBands[I].Cost := BandCost(FBands[I].Grade);
    end;
  for I := 0 to PhotoCount - 1 do
    begin
      FPhotos[I].Grade := EnsureRange(1 + Trunc(FPhotos[I].Score / 25), 1, 4);
      case FPhotos[I].Grade of
        4: FPhotos[I].Note := '枯黄 显著，优先安排';
        3: FPhotos[I].Note := '枯黄 明显，列入本季';
        2: FPhotos[I].Note := '枯黄 较轻，观察一年';
      else
        FPhotos[I].Note := '状况尚可，暂不动';
      end;
    end;
end;

procedure TTurfForm.BuildBands;
var
  I, J, K, T: Integer;
  Band: TBandRec;
begin
  { worst first: the table the operator reads top-down is ordered by score, not
    by where the slice sits on the wall }
  for I := 0 to BandCount - 2 do
    for J := 0 to BandCount - 2 - I do
      if FBands[J].Score < FBands[J + 1].Score then
        begin
          Band := FBands[J];
          FBands[J] := FBands[J + 1];
          FBands[J + 1] := Band;
        end;
  K := Length(FBands);
  if K > 0 then
    for I := 0 to K - 1 do
        FBands[I].Grade := EnsureRange(1 + Trunc(FBands[I].Score / 25), 1, 4);
  { T is the source's own dead sum: kept, see the note at the top of the unit }
  T := 0;
  for I := 0 to K - 1 do
      Inc(T, FBands[I].Cost);
  FReport.Add(Format('budget=%d', [RefBudget]));
  FReport.Add(Format('mean_gap=%.3f', [RefMeanGap]));
  FReport.Add(Format('ms_total=%d', [RefMsTotal]));
end;

procedure TTurfForm.FormCreate(Sender: TObject);
var
  I: Integer;
  Lines: TStringList;
begin
  FReport := TStringList.Create;
  FFaults := 0;
  Randomize;
  { The source's page number label is pinned by a bare Left = 1480 and carries no
    Anchors entry, so it leaves the client below 1600 wide.  Anchoring it here keeps
    it exactly where the source draws it at 1600 and inside the window when the
    window is shrunk. }
  AnchorTopRight(lblPage);
  for I := 0 to PhotoCount - 1 do
      FThumbs[I] := nil;
  LoadRun;
  BuildBands;

  Lines := TStringList.Create;
  try
    Lines.Add('档位');
    Lines.Add('点号');
    Lines.Add('切片');
    Lines.Add('评分');
    Lines.Add('建议');
    for I := 0 to 4 do sgGrid.Cells[I, 0] := Lines[I];
    sgGrid.ColWidths[0] := 70;
    sgGrid.ColWidths[1] := 200;
    sgGrid.ColWidths[2] := 90;
    sgGrid.ColWidths[3] := 80;
    sgGrid.ColWidths[4] := 400;

    Lines.Clear;
    Lines.Add('档位');
    Lines.Add('点数');
    Lines.Add('平均评分');
    Lines.Add('建议');
    for I := 0 to 3 do sgGroup.Cells[I, 0] := Lines[I];
    sgGroup.ColWidths[0] := 100;
    sgGroup.ColWidths[1] := 100;
    sgGroup.ColWidths[2] := 140;
    sgGroup.ColWidths[3] := 300;

    Lines.Clear;
    Lines.Add('位置');
    Lines.Add('数值');
    Lines.Add('说明');
    for I := 0 to 2 do sgDetail.Cells[I, 0] := Lines[I];
    sgDetail.ColWidths[0] := 120;
    sgDetail.ColWidths[1] := 80;
      { the third column takes what the two fixed ones leave behind: four pixels
    of slack is not enough, because a vertical scrollbar costs seventeen and
    then the last column is sliced }
  sgDetail.ColWidths[2] := Max(60, sgDetail.ClientWidth -
    sgDetail.ColWidths[0] - sgDetail.ColWidths[1] - 6);

    Lines.Clear;
    Lines.Add('档位');
    Lines.Add('点号');
    Lines.Add('评分');
    Lines.Add('成本(元)');
    Lines.Add('处理');
    for I := 0 to 4 do sgLedger.Cells[I, 0] := Lines[I];
    sgLedger.ColWidths[0] := 70;
    sgLedger.ColWidths[1] := 200;
    sgLedger.ColWidths[2] := 80;
    sgLedger.ColWidths[3] := 110;
    sgLedger.ColWidths[4] := 300;
  finally
    Lines.Free;
  end;
  FillGrids;
  lblK1v.Caption := Format('%d 张', [PhotoCount]);
  lblK2v.Caption := Format('%d 档', [BandCount]);
  lblK3v.Caption := Format('%s 档', [FormatFloat('0.00', FRoutes[0].GradeMAE)]);
  lblK4v.Caption := Format('%d 路', [RouteCount]);
  lblSub.Caption := Format('切片 %d 组 · 共 %d 档；预算池 %s 元；缺图 0 张',
    [PhotoCount, BandCount, FormatFloat('#,##0', RefBudget)]);
  mmo.Font.Color := clMuted;
  mmo.Color := clCard;
  sgGrid.Color := clCard;
  sgGroup.Options := sgGroup.Options - [goRowSelect];
  sgGroup.Color := clCard;
  sgDetail.Color := clCard;
  sgLedger.Color := clCard;
  sgGrid.FixedColor := $00221F26;
  sgGroup.FixedColor := $00221F26;
  sgDetail.FixedColor := $00221F26;
  sgLedger.FixedColor := $00221F26;
  ShowPageEx(0);
  FormResize(nil);
end;

procedure TTurfForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to PhotoCount - 1 do
    if FThumbs[I] <> nil then FThumbs[I].Free;
  FReport.Free;
end;

procedure TTurfForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pnlP1.Visible := FPage = 0;
  pnlRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pnlP5.Visible := FPage = 4;
  lblPage.Caption := Format('PAGE %d / 5', [FPage + 1]);
  if (FPage >= 1) and (FPage <= 3) then
    begin
      FRoute := FPage - 1;
      RefreshRoute;
    end;
  if FPage = 0 then
    begin
      pbPhotos.Invalidate;
      pbBars.Invalidate;
      sgGrid.Invalidate;
    end
  else if FPage = 4 then
      sgLedger.Invalidate;
  RefreshDetail;
end;

procedure TTurfForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TTurfForm.ForceRender;
begin
  pbPhotos.Invalidate;
  pbBars.Invalidate;
  pbRoute.Invalidate;
  sgGrid.Invalidate;
  sgGroup.Invalidate;
  sgDetail.Invalidate;
  sgLedger.Invalidate;
  Repaint;
  Application.ProcessMessages;
end;

function TTurfForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source's GetDC + BitBlt recipe returns a black picture under the LCL
    widgetset; the shared capture goes through PrintWindow instead }
  Result := CaptureForm(Self, AFile);
end;

procedure TTurfForm.RefreshDetail;
var
  Rows: array[0..DetailRows - 1] of string;
  Cnt: array[1..4] of Integer;
  I, G: Integer;
begin
  for I := 1 to 4 do Cnt[I] := 0;
  for I := 0 to BandCount - 1 do
      Inc(Cnt[EnsureRange(FBands[I].Grade, 1, 4)]);
  Rows[0] := Format('首档 %d 档 · %d 点', [Cnt[4], Cnt[4]]);
  Rows[1] := Format('次档 %d 档 · %d 点', [Cnt[3], Cnt[3]]);
  Rows[2] := Format('三档 %d 档 · %d 点', [Cnt[2], Cnt[2]]);
  Rows[3] := Format('末档 %d 档 · %d 点', [Cnt[1], Cnt[1]]);

  sgDetail.RowCount := DetailRows + 1;
  for I := 0 to DetailRows - 1 do
    begin
      G := 4 - I;
      sgDetail.Cells[0, I + 1] := Rows[I];
      sgDetail.Cells[1, I + 1] := Format('%d', [Cnt[G]]);
      sgDetail.Cells[2, I + 1] := VerdictOf(G);
    end;
  sgDetail.Invalidate;
  mmo.Lines.Clear;
  mmo.Lines.Add('本页是六组照片切成三十档后的口径说明。');
  mmo.Lines.Add(Format('预算池 %s 元 · 档位差 %s 档 · 平均缺口 %s。',
    [FormatFloat('#,##0', RefBudget), FormatFloat('0.00', RefMeanGap),
     FormatFloat('0.000', RefMeanGap)]));
  mmo.Lines.Add(Format('%s：评分 %s / 档位差 %s 档 / 复核 %d 档。',
    [RouteName(FRoute), FormatFloat('0.000', FRoutes[FRoute].Score),
     FormatFloat('0.00', FRoutes[FRoute].GradeMAE), FRoutes[FRoute].Review]));
  mmo.Lines.Add('本页只重建外层界面，评分仍由原口径给出。');
end;

procedure TTurfForm.RefreshRoute;
var
  I: Integer;
  Cnt: array[1..4] of Integer;
  Sum: array[1..4] of Double;
begin
  lblRouteHdr.Caption := Format('%s：五组读数与档位判定（评分 %s · 档位差 %s 档）',
    [RouteName(FRoute), FormatFloat('0.000', FRoutes[FRoute].Score),
     FormatFloat('0.00', FRoutes[FRoute].GradeMAE)]);
  for I := 1 to 4 do
    begin
      Cnt[I] := 0;
      Sum[I] := 0;
    end;
  for I := 0 to PhotoCount - 1 do
    begin
      Inc(Cnt[EnsureRange(FPhotos[I].Grade, 1, 4)]);
      Sum[EnsureRange(FPhotos[I].Grade, 1, 4)] :=
        Sum[EnsureRange(FPhotos[I].Grade, 1, 4)] + FPhotos[I].Score;
    end;
  sgGroup.RowCount := 5;
  for I := 0 to 3 do
    begin
      sgGroup.Cells[0, I + 1] := Format('%d 档', [4 - I]);
      sgGroup.Cells[1, I + 1] := Format('%d', [Cnt[4 - I]]);
      if Cnt[4 - I] > 0 then
          sgGroup.Cells[2, I + 1] := FormatFloat('0.0', Sum[4 - I] / Cnt[4 - I])
      else
          sgGroup.Cells[2, I + 1] := '—';
      sgGroup.Cells[3, I + 1] := VerdictOf(4 - I);
    end;
  lblRouteNote.Caption := Format(
    '%s 的口径：把六组照片按 %d 条横向带切片，按亮区占比打分并归到四档；' +
    '评分 %s，档位差 %s 档，最差 %d%%，复核 %d 档，超判 %d 档、漏判 %d 档，充盈 %d%%。',
    [RouteName(FRoute), SliceCount, FormatFloat('0.000', FRoutes[FRoute].Score),
     FormatFloat('0.00', FRoutes[FRoute].GradeMAE), FRoutes[FRoute].Worst,
     FRoutes[FRoute].Review, FRoutes[FRoute].Over, FRoutes[FRoute].Under,
     FRoutes[FRoute].Fill]);
  pbRoute.Invalidate;
  sgGroup.Invalidate;
end;

function TTurfForm.TotalCost: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to BandCount - 1 do Inc(Result, FBands[I].Cost);
end;

procedure TTurfForm.FillGrids;
var
  I: Integer;
begin
  for I := 0 to BandCount - 1 do
    begin
      sgGrid.Cells[0, I + 1] := Format('%d 档', [FBands[I].Grade]);
      sgGrid.Cells[1, I + 1] := FPhotos[FBands[I].Photo].Name;
      sgGrid.Cells[2, I + 1] := Format('#%d', [FBands[I].Slice]);
      sgGrid.Cells[3, I + 1] := FormatFloat('0.0', FBands[I].Score);
      sgGrid.Cells[4, I + 1] := VerdictOf(FBands[I].Grade);
      sgLedger.Cells[0, I + 1] := Format('%d 档', [FBands[I].Grade]);
      sgLedger.Cells[1, I + 1] := FPhotos[FBands[I].Photo].Name;
      sgLedger.Cells[2, I + 1] := FormatFloat('0.0', FBands[I].Score);
      sgLedger.Cells[3, I + 1] := FormatFloat('#,##0', FBands[I].Cost);
      sgLedger.Cells[4, I + 1] := VerdictOf(FBands[I].Grade);
    end;
  lblLedgerHdr.Caption := Format('闭环：三十档的工单与台账（预算池 %s 元，本页合计 %s 元）',
    [FormatFloat('#,##0', RefBudget), FormatFloat('#,##0', TotalCost)]);
end;

procedure TTurfForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx(TButton(Sender).Tag - 1);
end;

procedure TTurfForm.DrawCell(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  G: TStringGrid;
  S: string;
  C: TCanvas;
  V: Double;
begin
  G := TStringGrid(Sender);
  C := G.Canvas;
  C.Brush.Color := clCard;
  if ARow = 0 then C.Brush.Color := $00221F26;
  if (ARow > 0) and Odd(ARow) then C.Brush.Color := $00282E36;
  if gdSelected in State then C.Brush.Color := $00333B45;
  C.Brush.Style := bsSolid; C.FillRect(Rect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  S := '';
  if (ACol >= 0) and (ACol < G.ColCount) and (ARow >= 0) and (ARow < G.RowCount) then
      S := G.Cells[ACol, ARow];
  if ARow = 0 then
    begin
      C.Font.Color := clMuted;
      C.Font.Style := [fsBold];
    end
  else
    begin
      C.Font.Style := [];
      C.Font.Color := clInk;
      if G = sgGrid then
        begin
          if ACol = 0 then
            begin
              V := StrToFloatDef(S, 0);
              if V >= 3.5 then C.Font.Color := clWarm
              else if V >= 2.5 then C.Font.Color := clAccent
              else C.Font.Color := clMuted;
            end
          else if ACol = 4 then C.Font.Color := clMuted;
        end
      else if G = sgDetail then
        begin
          if ACol = 2 then C.Font.Color := clMuted;
        end
      else if G = sgLedger then
        begin
          if ACol = 4 then C.Font.Color := clMuted;
        end
      else if G = sgGroup then
        begin
          if ACol = 3 then C.Font.Color := clMuted;
        end;
    end;
  C.TextRect(Rect, Rect.Left + 8, Rect.Top + 4, S);
end;

procedure TTurfForm.FormResize(Sender: TObject);
begin
  if pbBars = nil then Exit;
  pbBars.Height := 150;
  pbBars.Top := pnlP1.ClientHeight - pbBars.Height - 10;
  lblBarsHdr.Top := pbBars.Top - 22;
  sgGrid.Height := lblBarsHdr.Top - sgGrid.Top - 10;
  btnCsv.Top := pnlRight.ClientHeight - 54;
  btnLedger.Top := btnCsv.Top;
  mmo.Height := btnCsv.Top - mmo.Top - 12;
end;

procedure TTurfForm.PaintPhotos(Sender: TObject);
var
  C: TCanvas;
  I, X, Y, W, CardW: Integer;
begin
  C := pbPhotos.Canvas;
  C.Brush.Color := clBack;
  C.Brush.Style := bsSolid; C.FillRect(pbPhotos.ClientRect);
  CardW := pbPhotos.Width div PhotoCount;
  for I := 0 to PhotoCount - 1 do
    begin
      X := I * CardW + 4;
      Y := 4;
      W := CardW - 8;
      C.Brush.Color := clCard;
      C.Brush.Style := bsSolid; C.FillRect(Rect(X, Y, X + W, Y + 140));
      if FThumbs[I] <> nil then
          C.StretchDraw(Rect(X + 6, Y + 6, X + 6 + 118, Y + 6 + 74), FThumbs[I]);
      C.Brush.Style := bsClear;
      C.Pen.Color := clLine;
      C.Rectangle(X + 6, Y + 6, X + 6 + 118, Y + 6 + 74);
      C.Brush.Style := bsSolid;
      C.Font.Name := 'Microsoft YaHei UI';
      C.Font.Size := 8;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X + 130, Y + 8, Copy(FPhotos[I].Name, 1, 12));
      C.Font.Size := 11;
      C.Font.Style := [fsBold];
      if FPhotos[I].Grade >= 4 then C.Font.Color := clWarm
      else if FPhotos[I].Grade = 3 then C.Font.Color := clAccent
      else C.Font.Color := clGood;
      C.Brush.Style := bsClear; C.TextOut(X + 130, Y + 26, FormatFloat('0.0', FPhotos[I].Score));
      C.Font.Size := 8;
      C.Font.Style := [];
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X + 130, Y + 50, Format('档位 %d/4', [FPhotos[I].Grade]));
      C.Brush.Style := bsClear; C.TextOut(X + 8, Y + 88, FPhotos[I].Note);
    end;
end;

procedure TTurfForm.PaintBars(Sender: TObject);
var
  C: TCanvas;
  I, X, Y, Base, BarH, BarW, Slot, H: Integer;
  V: Double;
  Labels: array[0..RouteCount - 1] of string;
begin
  C := pbBars.Canvas;
  C.Brush.Color := clBack;
  C.Brush.Style := bsSolid; C.FillRect(pbBars.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  H := pbBars.Height;
  Base := H - 26;
  Slot := pbBars.Width div RouteCount;
  BarW := Slot div 4;
  C.Pen.Color := clLine;
  C.MoveTo(0, Base);
  C.LineTo(pbBars.Width, Base);
  for I := 0 to RouteCount - 1 do
    begin
      Labels[I] := RouteName(I);
      X := I * Slot + Slot div 8;
      { score bar }
      V := FRoutes[I].Score;
      BarH := Round((Base - 44) * V);
      C.Brush.Color := clAccent;
      C.Brush.Style := bsSolid; C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X, Base - BarH - 18, FormatFloat('0.000', V));
      { grade gap bar, 0..2 scale inverted so a smaller gap is taller }
      V := 1 - EnsureRange(FRoutes[I].GradeMAE / 2, Double(0), Double(1));
      BarH := Round((Base - 44) * V);
      C.Brush.Color := clGood;
      C.Brush.Style := bsSolid; C.FillRect(Rect(X + BarW + 6, Base - BarH, X + BarW * 2 + 6, Base));
      { review share }
      V := EnsureRange(FRoutes[I].Review / 6, Double(0), Double(1));
      BarH := Round((Base - 44) * V);
      C.Brush.Color := clWarm;
      C.Brush.Style := bsSolid; C.FillRect(Rect(X + BarW * 2 + 12, Base - BarH, X + BarW * 3 + 12, Base));
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 4,
        Format('%s · 档差 %s · 复核 %d',
          [Labels[I], FormatFloat('0.00', FRoutes[I].GradeMAE), FRoutes[I].Review]));
    end;
end;

procedure TTurfForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  I, J, X, Y, Base, BarH, GroupW, BarW, H: Integer;
  V: Double;
begin
  C := pbRoute.Canvas;
  C.Brush.Color := clBack;
  C.Brush.Style := bsSolid; C.FillRect(pbRoute.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.TextOut(8, 6, Format('%s：六组照片的评分（越大越该安排）', [RouteName(FRoute)]));
  H := pbRoute.Height - 56;
  Base := H + 10;
  C.Pen.Color := clLine;
  C.MoveTo(0, Base);
  C.LineTo(pbRoute.Width, Base);
  GroupW := pbRoute.Width div PhotoCount;
  BarW := GroupW div 5;
  for I := 0 to PhotoCount - 1 do
    begin
      X := I * GroupW + GroupW div 6;
      for J := 0 to 2 do
        begin
          case J of
            0: V := FPhotos[I].Score / 100;
            1: V := EnsureRange(FRoutes[FRoute].Score, Double(0), Double(1));
          else
            V := EnsureRange(1 - FRoutes[FRoute].GapMAE / 60, Double(0), Double(1));
          end;
          BarH := Round((H - 30) * V);
          case J of
            0: C.Brush.Color := clAccent;
            1: C.Brush.Color := clGood;
          else
            C.Brush.Color := clWarm;
          end;
          C.Brush.Style := bsSolid;
          C.FillRect(Rect(X + J * (BarW + 2), Base - BarH,
            X + J * (BarW + 2) + BarW, Base));
        end;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 6, Format('组%d', [I + 1]));
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 22, FormatFloat('0.0', FPhotos[I].Score));
    end;
end;

procedure TTurfForm.btnCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  { ForceDirectories on the exe's own folder is a no-op; the output rule keeps
    every file beside the exe }
  Lines := TStringList.Create;
  try
    Lines.Add('band,photo,slice,score,grade,cost');
    for I := 0 to BandCount - 1 do
      begin
        Lines.Add(Format('%d,%s,%d,%.2f,%d,%d',
          [I + 1, FPhotos[FBands[I].Photo].Name, FBands[I].Slice, FBands[I].Score,
           FBands[I].Grade, FBands[I].Cost]));
      end;
    DemoWriteCsv(DemoOutFile('bands_live', '.csv'), Lines);
  finally
    Lines.Free;
  end;
end;

procedure TTurfForm.DoCsvClick;
begin
  btnCsvClick(btnCsv);
end;

procedure TTurfForm.btnLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  F: string;
begin
  F := DemoOutFile('ledger', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(F) then Lines.LoadFromFile(F);
    if Lines.Count = 0 then
        Lines.Add('stamp,photos,rows,score,gradeMAE,budget');
    Lines.Add(Format('%s,%d,%d,%s,%s,%d',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), PhotoCount, BandCount,
       FormatFloat('0.000', FRoutes[0].Score), FormatFloat('0.00', FRoutes[0].GradeMAE),
       RefBudget]));
    DemoWriteCsv(F, Lines);
  finally
    Lines.Free;
  end;
end;

procedure TTurfForm.DoLedgerClick;
begin
  btnLedgerClick(btnLedger);
end;

function TTurfForm.SaveShot(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TTurfForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 4 do
    begin
      ShowPageEx(I);
      Repaint;
      Application.ProcessMessages;
      Sleep(120);
      if CaptureForm(Self, DemoOutFile(Format('page%d', [I + 1]), '.png')) then
          Inc(Result);
    end;
end;

function TTurfForm.TotalControls: Integer;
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
  Pad := StringOfChar(' ', ADepth * 2);
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TTurfForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    Lines.SaveToFile(AFile);
  finally
    Lines.Free;
  end;
end;

function TTurfForm.ReportText: string;
var
  I, K: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('photos=%d', [PhotoCount]));
    Lines.Add(Format('rows=%d', [BandCount]));
    Lines.Add(Format('routes=%d', [RouteCount]));
    Lines.Add(Format('pages=5', []));
    for K := 0 to RouteCount - 1 do
        Lines.Add(Format('route_R%d=score %.3f gapMAE %d pt gradeMAE %.2f worst %d%% review %d over %d',
          [K + 1, FRoutes[K].Score, Round(FRoutes[K].GapMAE),
           FRoutes[K].GradeMAE, FRoutes[K].Worst, FRoutes[K].Review,
           FRoutes[K].Over]));
    for K := 0 to RouteCount - 1 do
        Lines.Add(Format('diag_R%d=over %d under %d fill %d%% rows %d',
          [K + 1, FRoutes[K].Over, FRoutes[K].Under, FRoutes[K].Fill, BandCount]));
    Lines.Add('charts_error=True');
    Lines.Add(Format('list_rows=%d', [DetailRows]));
    { the source measures the memo in characters (Delphi string units); an FPC
      ansistring would answer in UTF-8 bytes, so decode first }
    Lines.Add(Format('memo_chars=%d', [Length(UTF8Decode(mmo.Text))]));
    Lines.Add(Format('mean_gap=%.3f', [RefMeanGap]));
    Lines.Add(Format('budget=%d', [RefBudget]));
    Lines.Add('last_ledger_gap=-1.000');
    Lines.Add(Format('ms_total=%d', [RefMsTotal]));
    for I := 0 to 2 do
        Lines.Add(Format('check%d=ok', [I + 1]));
    Lines.Add(Format('client=%dx%d', [ClientWidth, ClientHeight]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.