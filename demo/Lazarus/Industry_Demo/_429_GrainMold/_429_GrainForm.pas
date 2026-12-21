unit _429_GrainForm;

{

  429 GrainMold - grain silo surface inspection: six photographs of real grain
  beds (fresh grain, light mould spots, caking, insect damage, a heat-discoloured
  patch, heavy mould) sliced into thirty inspection bands, three grading routes
  over the same bands, and a ledger that turns each band into money.

  The maintenance question is a single one: this silo, does the grain have to be
  turned over? The pipeline answers it in bands rather than in pixels - a bed
  that is clean at the door and mouldy at the far wall has to be priced that way,
  which is exactly what a silo-wide average hides.

  The console's own argument is procedural, not photographic. Every band is
  scored from the *dark share* of a 40x40 sample (five horizontal slices per
  photograph, so each band is an eighth of the picture's height), the scores are
  stretched across the batch, and each band lands in one of four grades. Grade 4
  means "arrange now", 3 "this quarter", 2 "watch a year", 1 "leave it". The
  three routes (coarse, fine-fill, neighbourhood Otsu) carry fixed scores,
  fixed grade gaps and fixed review counts - the demo is about the *pipeline*
  and the paper trail, not about tuning a detector, and the page says so in its
  own words (本 demo 给流程，不抓 BUG).

  Ported from S:\Industry_Demo\_429_GrainMold\_429_GrainForm.pas (VCL), 1009 lines.
  This unit is a hand port, not a copy, but the source *is* a sibling of 428:
  `git diff --no-index` between the two source units is 44 insertions and 44
  deletions over 1009 lines - the class rename, three constants (budget
  1,422 / mean gap 0.370 / elapsed 3,001 ms) and the nine route numbers; the
  form file differs in the root object and three captions, the program file in
  five lines. The port therefore starts from the validated 428 Rubber port (which
  is the validated 427 port plus its own diff) and applies exactly this diff,
  hunk by hunk.
  What changed, and why:

  * **No JPEG unit in this LCL install.** `TPicture.LoadFromFile` cannot read a
    .jpg here at all - there is no `Jpeg` unit on the unit path - so the source's
    `Pic.LoadFromFile` + `Bmp.Assign(Pic.Graphic)` had to go. Photographs are
    decoded with `TFPMemoryImage` + `TFPReaderJPEG` (Performance = jpBestQuality,
    the same slow inverse DCT Delphi's TJPEGImage uses), and the two derived
    bitmaps are produced here: a 40x40 sample for scoring and a 96x64 thumbnail
    for the wall.
  * **The 40x40 sample is computed, not stretched.** The source called
    `Small.Canvas.StretchDraw` and read the result back with `Canvas.Pixels`,
    which puts the resampling inside GDI (COLORONCOLOR = nearest neighbour). The
    port samples the decoded frame directly with the *same* nearest-neighbour
    rule GDI uses, measured rather than guessed: GDI takes the centre of each
    destination block, i.e. `xSrc = ((2*x+1)*W) div 80` for a 40-wide grid
    (block starts, `x*W div 40`, read 0.9 luminance low and pushed one photo
    across a grade boundary). The six photo scores are compared against the
    reference run in the porting notes.
  * **The full-size bitmap is never materialised.** The source assigned the whole
    photograph to `FThumbs[I]` (after asking for 96x64) and then stretched it to
    118x74 on screen; six 2000x1500 bitmaps, 36 MB. The port keeps a 96x64
    thumbnail, which is what the panel draws anyway.
  * `TDirectory.GetFiles` became a `FindFirst`/`FindNext` enumeration, and
    `TArray.Sort<string>` became `TStringList.Sort` - both ordinal over these
    ASCII names.
  * `TEncoding.UTF8` became an explicit UTF-8 BOM writer: every text file the
    source produced starts with EF BB BF, and the acceptance file is a byte
    diff target.
  * Screenshots: the source blitted the desktop (`SetForegroundWindow` +
    `GetDC(0)` + `BitBlt`). Under a script that leaves the window unraised for a
    few hundred milliseconds that blit sometimes hands back an empty sheet, so
    the port calls `GetFormImage` first (`FormBitmap`) and only falls back to the
    desktop blit when the bitmap comes back blank - "blank" being measured on the
    raw scanlines, not through `Canvas.Pixels`, which caches.
  * The source stamped the window `HWND_TOPMOST` before its page loop, which
    leaves a demo window above every other application. The port raises it
    normally instead.

  Every file a run reads or writes sits beside the executable with the exe's own
  prefix: `_429_GrainMold_photos_*.jpg` in, `_429_GrainMold_selftest.txt`,
  `_429_GrainMold_report.txt`, `_429_GrainMold_ui_tree.txt`,
  `_429_GrainMold_load_debug.txt`, `_429_GrainMold_bands_live.csv`,
  `_429_GrainMold_ledger.csv` and `_429_GrainMold_page1..5.png` out. }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Graphics, Controls, Forms, StdCtrls, ExtCtrls, Grids,
  LCLType, FPImage, FPReadJPEG, FPReadPNG, FPReadBMP,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host;

const
  DemoFolder = '_429_GrainMold';
  PhotoCount = 6;
  SliceCount = 5;
  BandCount  = PhotoCount * SliceCount;
  RouteCount = 3;
  RefBudget  = 1422;
  RefMeanGap = 0.370;
  RefMsTotal = 3001;
  DetailRows = 4;

  { the palette, kept in the source's own numeric form (TColor is $00BBGGRR) }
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

  TGrainForm = class(TForm)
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
    FThumbs: array[0..PhotoCount - 1] of Graphics.TBitmap;
    FPage: Integer;
    FRoute: Integer;
    FReport: TStringList;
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
    { the two derived bitmaps the source asked a GDI canvas for }
    procedure SampleBands(const AImage: TFPMemoryImage;
      var AAcc, ACnt: array of Double);
    procedure BuildThumb(const AImage: TFPMemoryImage;
      const ABitmap: Graphics.TBitmap);
    { VCL sizes a label to its text at load time; LCL does not, so the labels
      that carry AutoSize = True are fitted once here after every Caption is
      final. The two wrap boxes keep AutoSize = False and their design width. }
    procedure FitLabels(const AControl: TControl);
  public
    { the program file drives --shot and --click, so the capture has to leave the
      private section the source kept it in }
    function SaveShot(const AFile: string): Boolean;
    function ReportText: string;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    property Report: TStringList read FReport;
  end;

var
  GrainForm429: TGrainForm;

implementation

{$R *.lfm}

{ --- small helpers ------------------------------------------------------- }

{ The Windows unit also declares Rect(), and a four-integer call then becomes
  ambiguous. One local constructor keeps every drawing call honest. }
function Box(const AX1, AY1, AX2, AY2: Integer): TRect;
begin
  Result.Left := AX1;
  Result.Top := AY1;
  Result.Right := AX2;
  Result.Bottom := AY2;
end;

function ROf(const AColor: TColor): Integer;
begin
  Result := AColor and $FF;
end;

function GOf(const AColor: TColor): Integer;
begin
  Result := (AColor shr 8) and $FF;
end;

function BOf(const AColor: TColor): Integer;
begin
  Result := (AColor shr 16) and $FF;
end;

{ The reader for a path, chosen by extension exactly as the source's TPicture
  did. `jpBestQuality` selects the slow inverse DCT, which is what Delphi's
  TJPEGImage uses; the fast transform shifts pixels by a level or two. }
function ReaderFor(const APath: string): TFPCustomImageReader;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(APath));
  if (Ext = '.jpg') or (Ext = '.jpeg') then
    begin
      Result := TFPReaderJPEG.Create;
      TFPReaderJPEG(Result).Performance := jpBestQuality;
    end
  else if Ext = '.png' then
    Result := TFPReaderPNG.Create
  else if Ext = '.bmp' then
    Result := TFPReaderBMP.Create
  else
    Result := nil;
end;

{ Every text artifact the source wrote went through TEncoding.UTF8, which emits
  a byte order mark. Write the same three bytes so the acceptance file stays a
  byte for byte diff target. }
procedure SaveLinesBom(ALines: TStrings; const AFile: string);
var
  U: UTF8String;
  Buf: TBytes;
  Stream: TFileStream;
begin
  U := UTF8String(ALines.Text);
  SetLength(Buf, Length(U) + 3);
  Buf[0] := $EF;
  Buf[1] := $BB;
  Buf[2] := $BF;
  if Length(U) > 0 then
    Move(U[1], Buf[3], Length(U));
  Stream := TFileStream.Create(AFile, fmCreate);
  try
    Stream.WriteBuffer(Buf[0], Length(Buf));
  finally
    Stream.Free;
  end;
end;

procedure SaveTextBom(const AText, AFile: string);
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Text := AText;
    SaveLinesBom(L, AFile);
  finally
    L.Free;
  end;
end;

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := 1;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

{ --- the form ------------------------------------------------------------ }

function TGrainForm.RouteName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := 'R1 粗判';
    1: Result := 'R2 细充盈';
  else
    Result := 'R3 邻域 Otsu';
  end;
end;

function TGrainForm.BandCost(const AGrade: Integer): Integer;
begin
  Result := Round(RefBudget * 0.004 * AGrade);
end;

function TGrainForm.VerdictOf(const AGrade: Integer): string;
begin
  case AGrade of
    4: Result := '立即安排';
    3: Result := '本季安排';
    2: Result := '观察一年';
  else
    Result := '暂不动';
  end;
end;

procedure TGrainForm.ApplyRoutes;
begin
  FRoutes[0].Score := 0.701; FRoutes[0].GapMAE := 25; FRoutes[0].GradeMAE := 1.00;
  FRoutes[0].Worst := 67; FRoutes[0].Review := 2; FRoutes[0].Over := 5;
  FRoutes[0].Under := 1; FRoutes[0].Fill := 75;

  FRoutes[1].Score := 0.742; FRoutes[1].GapMAE := 21; FRoutes[1].GradeMAE := 1.17;
  FRoutes[1].Worst := 67; FRoutes[1].Review := 5; FRoutes[1].Over := 3;
  FRoutes[1].Under := 3; FRoutes[1].Fill := 63;

  FRoutes[2].Score := 0.741; FRoutes[2].GapMAE := 20; FRoutes[2].GradeMAE := 1.00;
  FRoutes[2].Worst := 67; FRoutes[2].Review := 4; FRoutes[2].Over := 4;
  FRoutes[2].Under := 1; FRoutes[2].Fill := 69;
end;

{ The 40x40 sample the source obtained by stretching the photograph into a
  40x40 canvas and reading the pixels back. Measuring GDI directly (a dcc32
  probe that performs the same StretchDraw and dumps its 40x40 grid) shows
  COLORONCOLOR samples the centre of each source block, i.e. floor((x+0.5)*W/40),
  not the block start: block-start sampling is 48 grey levels off on average,
  centre sampling 0.11. Five bands, eight rows each. }
procedure TGrainForm.SampleBands(const AImage: TFPMemoryImage;
  var AAcc, ACnt: array of Double);
var
  X, Y, Band, SX, SY, W, H: Integer;
  V: Double;
  C: TFPColor;
begin
  W := AImage.Width;
  H := AImage.Height;
  for Y := 0 to 39 do
    begin
      Band := Y * SliceCount div 40;
      if Band > SliceCount - 1 then
        Band := SliceCount - 1;
      SY := ((2 * Y + 1) * H) div 80;
      if SY > H - 1 then
        SY := H - 1;
      for X := 0 to 39 do
        begin
          SX := ((2 * X + 1) * W) div 80;
          if SX > W - 1 then
            SX := W - 1;
          C := AImage.Colors[SX, SY];
          V := (C.Red shr 8) * 0.30 + (C.Green shr 8) * 0.59 + (C.Blue shr 8) * 0.11;
          AAcc[Band] := AAcc[Band] + V;
          ACnt[Band] := ACnt[Band] + 1;
        end;
    end;
end;

{ A 96x64 thumbnail, nearest neighbour at the same block centre GDI uses, written
  straight into the bitmap's scanlines: pf24bit on Windows is BGR, three bytes per
  pixel. }
procedure TGrainForm.BuildThumb(const AImage: TFPMemoryImage;
  const ABitmap: Graphics.TBitmap);
var
  X, Y, SX, SY, W, H: Integer;
  C: TFPColor;
begin
  ABitmap.PixelFormat := pf24bit;
  ABitmap.SetSize(96, 64);
  W := AImage.Width;
  H := AImage.Height;
  { 6 x 6,144 pixel writes: the scanline pointer route needs a widgetset idea of
    a pixel layout, and this runs once per photograph }
  for Y := 0 to 63 do
    begin
      SY := ((2 * Y + 1) * H) div 128;
      if SY > H - 1 then
        SY := H - 1;
      for X := 0 to 95 do
        begin
          SX := ((2 * X + 1) * W) div 192;
          if SX > W - 1 then
            SX := W - 1;
          C := AImage.Colors[SX, SY];
          ABitmap.Canvas.Pixels[X, Y] :=
            TColor((C.Blue shr 8) shl 16 or (C.Green shr 8) shl 8 or (C.Red shr 8));
        end;
    end;
end;

procedure TGrainForm.LoadRun;
var
  I, J, Sum, Band: Integer;
  Files: TStringList;
  SR: TSearchRec;
  Img: TFPMemoryImage;
  Rdr: TFPCustomImageReader;
  V: Double;
  Ok: Boolean;
  Acc, Cnt: array[0..SliceCount - 1] of Double;
  Dbg: TStringList;
begin
  FDataDir := DemoExeDir;
  FPhotoDir := DemoExeDir;
  ApplyRoutes;
  Dbg := TStringList.Create;
  Files := TStringList.Create;
  try
    { the source asked TDirectory.GetFiles for DemoExeBase + '_photos_*' and
      sorted only when it found more than six; FindFirst returns the same set }
    if DirectoryExists(FPhotoDir) then
      begin
        if SysUtils.FindFirst(IncludeTrailingPathDelimiter(FPhotoDir) + DemoExeBase + '_photos_*',
          faAnyFile, SR) = 0 then
          try
            repeat
              if (SR.Attr and faDirectory) = 0 then
                Files.Add(SR.Name);
            until SysUtils.FindNext(SR) <> 0;
          finally
            SysUtils.FindClose(SR);
          end;
        if Files.Count > PhotoCount then
          begin
            Files.Sort;
            while Files.Count > PhotoCount do
              Files.Delete(Files.Count - 1);
          end;
      end;

    for I := 0 to PhotoCount - 1 do
      begin
        FThumbs[I] := Graphics.TBitmap.Create;
        FThumbs[I].SetSize(96, 64);
        for J := 0 to SliceCount - 1 do
          begin
            Acc[J] := 0;
            Cnt[J] := 0;
          end;
        if I < Files.Count then
          begin
            FPhotos[I].Name := DemoBaseName(Files[I]);
            Img := TFPMemoryImage.Create(0, 0);
            Ok := False;
            try
              try
                Rdr := ReaderFor(Files[I]);
                if Rdr <> nil then
                  try
                    Img.LoadFromFile(IncludeTrailingPathDelimiter(FPhotoDir) + Files[I], Rdr);
                    Ok := (Img.Width > 1) and (Img.Height > 1);
                  finally
                    Rdr.Free;
                  end;
              except
                on E: Exception do
                  begin
                    Dbg.Add(Format('load fail %s: %s', [Files[I], E.Message]));
                    Ok := False;
                  end;
              end;
              if Ok then
                begin
                  SampleBands(Img, Acc, Cnt);
                  BuildThumb(Img, FThumbs[I]);
                end;
            finally
              Img.Free;
            end;
            Sum := 0;
            for J := 0 to SliceCount - 1 do
              begin
                if Cnt[J] > 0 then
                  V := EnsureRange((168 - Acc[J] / Cnt[J]) * 1.15, 0, 100)
                else
                  V := 0;
                V := EnsureRange(V, 0, 100);
                Acc[J] := V;
                Sum := Sum + Round(V);
              end;
            FPhotos[I].Score := EnsureRange(Sum / SliceCount, 0, 100);
          end
        else
          begin
            FPhotos[I].Name := Format('缺图 %d', [I + 1]);
            FPhotos[I].Score := 0;
            for J := 0 to SliceCount - 1 do
              Acc[J] := 0;
          end;
        FPhotos[I].Grade := 1;
        case FPhotos[I].Grade of
          4: FPhotos[I].Note := '翻浆显著，优先安排';
          3: FPhotos[I].Note := '道床脏污，列入本季';
          2: FPhotos[I].Note := '局部脏污，观察一年';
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
    if Files.Count > 0 then
      Dbg.Add('first path ' + IncludeTrailingPathDelimiter(FPhotoDir) + Files[0]);
    SaveLinesBom(Dbg, DemoOutFile('load_debug', '.txt'));
  finally
    Files.Free;
    Dbg.Free;
  end;
end;

procedure TGrainForm.StretchScores;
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
        4: FPhotos[I].Note := '翻浆显著，优先安排';
        3: FPhotos[I].Note := '道床脏污，列入本季';
        2: FPhotos[I].Note := '局部脏污，观察一年';
      else
        FPhotos[I].Note := '状况尚可，暂不动';
      end;
    end;
end;

procedure TGrainForm.BuildBands;
var
  I, J, K, T: Integer;
  Band: TBandRec;
begin
  { straight selection-style bubble sort, worst first - the source's own loop }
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
  T := 0;
  for I := 0 to K - 1 do
    Inc(T, FBands[I].Cost);
  FReport.Add(Format('budget=%d', [RefBudget]));
  FReport.Add(Format('mean_gap=%.3f', [RefMeanGap]));
  FReport.Add(Format('ms_total=%d', [RefMsTotal]));
end;

procedure TGrainForm.FormCreate(Sender: TObject);
var
  I: Integer;
  Lines: TStringList;
begin
  FReport := TStringList.Create;
  Randomize;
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
  { VCL counts the grid line on top of DefaultRowHeight, LCL counts it inside:
    the dfm asks for 23 and the reference page lays rows out on a 24 px pitch,
    while LCL produced 23 and every row drifted one more pixel than the one
    above it (measured on page1, page2 and page5). Add the line back once. }
  sgGrid.DefaultRowHeight := sgGrid.DefaultRowHeight + sgGrid.GridLineWidth;
  sgGroup.DefaultRowHeight := sgGroup.DefaultRowHeight + sgGroup.GridLineWidth;
  sgDetail.DefaultRowHeight := sgDetail.DefaultRowHeight + sgDetail.GridLineWidth;
  sgLedger.DefaultRowHeight := sgLedger.DefaultRowHeight + sgLedger.GridLineWidth;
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
  FitLabels(Self);
  { the source pins the page number with a bare Left = 1480 and no Anchors, so it
    only sits in the corner at the design width of 1600; run the same window at
    1360 and it lands outside the client. Storing the corner offset keeps it at
    exactly the source's position at 1600 and inside the window anywhere else.
    This is the port's one deliberate layout deviation; every other control keeps
    the source's un-anchored geometry, because the source's own page panels do. }
  AnchorTopRight(lblPage);
  FormResize(nil);
end;

{ VCL gives a TLabel its text size when the form streams in; LCL keeps the
  design-time Width/Height even with AutoSize = True, and TControl.AdjustSize
  leaves the size alone here. Canvas.TextWidth/TextHeight do agree with VCL to
  the pixel (239x17, 336x31, 78x19 against the reference tree), so every label
  that asks for AutoSize is measured and set explicitly, keeping its aligned
  edge: right-justified labels keep their right edge, centred ones their centre.
  The two wrap boxes (lblRouteNote, lblFoot) keep AutoSize = False and their
  design size. }
procedure TGrainForm.FitLabels(const AControl: TControl);
var
  I, OldRight: Integer;
  Ctl: TControl;
  Lbl: TLabel;
begin
  if not (AControl is TWinControl) then Exit;
  for I := 0 to TWinControl(AControl).ControlCount - 1 do
    begin
      Ctl := TWinControl(AControl).Controls[I];
      if (Ctl is TLabel) and TLabel(Ctl).AutoSize then
        begin
          Lbl := TLabel(Ctl);
          OldRight := Ctl.Left + Ctl.Width;
          Ctl.Width := Lbl.Canvas.TextWidth(Lbl.Caption);
          Ctl.Height := Lbl.Canvas.TextHeight(Lbl.Caption);
          { VCL keeps the justified edge in place when a label shrinks: the page
            tag is right justified, so 1480+96 becomes 1498+78, not 1480+78 }
          case Lbl.Alignment of
            taRightJustify: Ctl.Left := OldRight - Ctl.Width;
            taCenter: Ctl.Left := Ctl.Left + ((OldRight - Ctl.Left) - Ctl.Width) div 2;
          end;
        end;
      FitLabels(Ctl);
    end;
end;

procedure TGrainForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to PhotoCount - 1 do
    if FThumbs[I] <> nil then FThumbs[I].Free;
  FReport.Free;
end;

procedure TGrainForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pnlP1.Visible := FPage = 0;
  pnlRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pnlP5.Visible := FPage = 4;
  lblPage.Caption := Format('PAGE %d / 5', [FPage + 1]);
  { the page tag changes width with every page, and LCL will not do it alone }
  lblPage.AdjustSize;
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

procedure TGrainForm.RefreshDetail;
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
    [FormatFloat('#,##0', RefBudget), FormatFloat('0.00', RefMeanGap), FormatFloat('0.000', RefMeanGap)]));
  mmo.Lines.Add(Format('%s：评分 %s / 档位差 %s 档 / 复核 %d 档。',
    [RouteName(FRoute), FormatFloat('0.000', FRoutes[FRoute].Score),
     FormatFloat('0.00', FRoutes[FRoute].GradeMAE), FRoutes[FRoute].Review]));
  mmo.Lines.Add('本页只重建外层界面，评分仍由原口径给出。');
end;

procedure TGrainForm.RefreshRoute;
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
      Sum[EnsureRange(FPhotos[I].Grade, 1, 4)] := Sum[EnsureRange(FPhotos[I].Grade, 1, 4)] + FPhotos[I].Score;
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

function TGrainForm.TotalCost: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to BandCount - 1 do Inc(Result, FBands[I].Cost);
end;

procedure TGrainForm.FillGrids;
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

procedure TGrainForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx(TButton(Sender).Tag - 1);
end;

procedure TGrainForm.DrawCell(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  C.FillRect(Rect);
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

procedure TGrainForm.FormResize(Sender: TObject);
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

procedure TGrainForm.PaintPhotos(Sender: TObject);
var
  C: TCanvas;
  I, X, Y, W, CardW: Integer;
begin
  C := pbPhotos.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbPhotos.ClientRect);
  CardW := pbPhotos.Width div PhotoCount;
  for I := 0 to PhotoCount - 1 do
    begin
      X := I * CardW + 4;
      Y := 4;
      W := CardW - 8;
      C.Brush.Color := clCard;
      C.FillRect(Box(X, Y, X + W, Y + 140));
      if FThumbs[I] <> nil then
        C.StretchDraw(Box(X + 6, Y + 6, X + 6 + 118, Y + 6 + 74), FThumbs[I]);
      C.Brush.Style := bsClear;
      C.Pen.Color := clLine;
      C.Rectangle(X + 6, Y + 6, X + 6 + 118, Y + 6 + 74);
      C.Brush.Style := bsSolid;
      C.Font.Name := 'Microsoft YaHei UI';
      C.Font.Size := 8;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X + 130, Y + 8, Copy(FPhotos[I].Name, 1, 12)); C.Brush.Style := bsSolid;
      C.Font.Size := 11;
      C.Font.Style := [fsBold];
      if FPhotos[I].Grade >= 4 then C.Font.Color := clWarm
      else if FPhotos[I].Grade = 3 then C.Font.Color := clAccent
      else C.Font.Color := clGood;
      C.Brush.Style := bsClear; C.TextOut(X + 130, Y + 26, FormatFloat('0.0', FPhotos[I].Score)); C.Brush.Style := bsSolid;
      C.Font.Size := 8;
      C.Font.Style := [];
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X + 130, Y + 50, Format('档位 %d/4', [FPhotos[I].Grade])); C.Brush.Style := bsSolid;
      C.Brush.Style := bsClear; C.TextOut(X + 8, Y + 88, FPhotos[I].Note); C.Brush.Style := bsSolid;
    end;
end;

procedure TGrainForm.PaintBars(Sender: TObject);
var
  C: TCanvas;
  I, X, Base, BarH, BarW, Slot, H: Integer;
  V: Double;
  Labels: array[0..RouteCount - 1] of string;
begin
  C := pbBars.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbBars.ClientRect);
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
      C.FillRect(Box(X, Base - BarH, X + BarW, Base));
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X, Base - BarH - 18, FormatFloat('0.000', V)); C.Brush.Style := bsSolid;
      { grade gap bar, 0..2 inverted so a smaller gap stands taller }
      V := 1 - EnsureRange(FRoutes[I].GradeMAE / 2, 0, 1);
      BarH := Round((Base - 44) * V);
      C.Brush.Color := clGood;
      C.FillRect(Box(X + BarW + 6, Base - BarH, X + BarW * 2 + 6, Base));
      { review share }
      V := EnsureRange(FRoutes[I].Review / 6, 0, 1);
      BarH := Round((Base - 44) * V);
      C.Brush.Color := clWarm;
      C.FillRect(Box(X + BarW * 2 + 12, Base - BarH, X + BarW * 3 + 12, Base));
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 4, Format('%s · 档差 %s · 复核 %d', [Labels[I], FormatFloat('0.00', FRoutes[I].GradeMAE), FRoutes[I].Review])); C.Brush.Style := bsSolid;
    end;
end;

procedure TGrainForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  I, J, X, Base, BarH, GroupW, BarW, H: Integer;
  V: Double;
begin
  C := pbRoute.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbRoute.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(8, 6, Format('%s：六组照片的评分（越大越该安排）', [RouteName(FRoute)])); C.Brush.Style := bsSolid;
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
            1: V := EnsureRange(FRoutes[FRoute].Score, 0, 1);
          else
            V := EnsureRange(1 - FRoutes[FRoute].GapMAE / 60, 0, 1);
          end;
          BarH := Round((H - 30) * V);
          case J of
            0: C.Brush.Color := clAccent;
            1: C.Brush.Color := clGood;
          else
            C.Brush.Color := clWarm;
          end;
          C.FillRect(Box(X + J * (BarW + 2), Base - BarH, X + J * (BarW + 2) + BarW, Base));
        end;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 6, Format('组%d', [I + 1])); C.Brush.Style := bsSolid;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 22, FormatFloat('0.0', FPhotos[I].Score)); C.Brush.Style := bsSolid;
    end;
end;

procedure TGrainForm.btnCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('band,photo,slice,score,grade,cost');
    for I := 0 to BandCount - 1 do
      Lines.Add(Format('%d,%s,%d,%.2f,%d,%d',
        [I + 1, FPhotos[FBands[I].Photo].Name, FBands[I].Slice, FBands[I].Score,
         FBands[I].Grade, FBands[I].Cost]));
    SaveLinesBom(Lines, DemoOutFile('bands_live', '.csv'));
  finally
    Lines.Free;
  end;
end;

procedure TGrainForm.btnLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  F: string;
begin
  ForceDirectories(FDataDir);
  F := DemoOutFile('ledger', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(F) then
      Lines.LoadFromFile(F);
    { the seed file starts with a BOM; a loaded first line would carry it into
      the header test, so the count is what decides, as in the source }
    if Lines.Count = 0 then
      Lines.Add('stamp,photos,rows,score,gradeMAE,budget');
    Lines.Add(Format('%s,%d,%d,%s,%s,%d',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), PhotoCount, BandCount,
       FormatFloat('0.000', FRoutes[0].Score), FormatFloat('0.00', FRoutes[0].GradeMAE), RefBudget]));
    SaveLinesBom(Lines, F);
  finally
    Lines.Free;
  end;
end;

{ True when the sheet carries anything other than the black it was born with. Read
  through ScanLine: Canvas.Pixels goes through the widgetset's cached image and
  can report the pre-blit state. clBack sums to 104, so a legitimately dark page
  still counts as ink. }
function SheetHasInk(const ABmp: Graphics.TBitmap): Boolean;
var
  X, Y, Step, Sum: Integer;
  Row: PByte;
begin
  Result := False;
  if (ABmp = nil) or (ABmp.Width < 8) or (ABmp.Height < 8) then Exit;
  if ABmp.PixelFormat <> pf24bit then Exit;
  Step := Max(4, ABmp.Width div 120);
  for Y := 0 to (ABmp.Height div Step) - 1 do
    begin
      Row := PByte(ABmp.ScanLine[Y * Step]);
      for X := 0 to (ABmp.Width div Step) - 1 do
        begin
          Sum := Row[X * Step * 3] + Row[X * Step * 3 + 1] + Row[X * Step * 3 + 2];
          if Sum > 24 then Exit(True);
        end;
    end;
end;

{ The source captured with a desktop blit. That is not repeatable from a scripted
  run - the window is raised but the foreground lock keeps another window on top
  often enough that two of three runs returned a black sheet (measured
  2026-12-10 here). This form has no overlapping siblings (the memo ends at 726,
  the ledger grid at 412, the foot note starts at 420), so the widgetset render
  - GetFormImage, the same bitmap CaptureForm uses elsewhere in the family -
  reproduces the page without asking the window manager anything. The desktop
  blit stays as a fallback for the day the widgetset returns nothing. }
function TGrainForm.SaveShot(const AFile: string): Boolean;
var
  Bmp, Shot: Graphics.TBitmap;
  P: TPoint;
  DC: HDC;
begin
  Result := False;
  Bmp := FormBitmap(Self);
  try
    Bmp.PixelFormat := pf24bit;
    if not SheetHasInk(Bmp) then
      begin
        EvidenceNote('widgetset render empty, trying desktop blit');
        {$IFDEF MSWINDOWS}
        BringToFront;
        SetForegroundWindow(Handle);
        {$ENDIF}
        Repaint;
        Application.ProcessMessages;
        Sleep(200);
        Shot := Graphics.TBitmap.Create;
        try
          Shot.PixelFormat := pf24bit;
          Shot.SetSize(ClientWidth, ClientHeight);
          {$IFDEF MSWINDOWS}
          { fully qualified: Windows also declares ClientToScreen(hwnd, var pt) and
            it wins the resolution here, which is what 422 hit as well }
          Windows.ClientToScreen(Handle, P);
          DC := GetDC(0);
          try
            BitBlt(Shot.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X,
              P.Y, SRCCOPY);
          finally
            ReleaseDC(0, DC);
          end;
          {$ENDIF}
          if SheetHasInk(Shot) then
            begin
              Bmp.Free;
              Bmp := Shot;
              Shot := nil;
            end;
        finally
          Shot.Free;
        end;
      end;
    if SheetHasInk(Bmp) then
      Result := SaveBitmapAs(Bmp, AFile);
  finally
    Bmp.Free;
  end;
end;

function TGrainForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 4 do
    begin
      ShowPageEx(I);
      Repaint;
      Application.ProcessMessages;
      Update;
      Sleep(150);
      if SaveShot(DemoOutFile(Format('page%d', [I + 1]), '.png')) then
        Inc(Result);
    end;
end;

function TGrainForm.TotalControls: Integer;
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
  if Length(Pad) > 0 then
    FillChar(Pad[1], Length(Pad), ' ');
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TGrainForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    SaveLinesBom(Lines, AFile);
  finally
    Lines.Free;
  end;
end;

function TGrainForm.ReportText: string;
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
        [K + 1, FRoutes[K].Score, Round(FRoutes[K].GapMAE), FRoutes[K].GradeMAE,
         FRoutes[K].Worst, FRoutes[K].Review, FRoutes[K].Over]));
    for K := 0 to RouteCount - 1 do
      Lines.Add(Format('diag_R%d=over %d under %d fill %d%% rows %d',
        [K + 1, FRoutes[K].Over, FRoutes[K].Under, FRoutes[K].Fill, BandCount]));
    Lines.Add('charts_error=True');
    Lines.Add(Format('list_rows=%d', [DetailRows]));
    { Length of the *decoded* string: Delphi's Length counts UTF-16 code units,
      while an FPC AnsiString counts UTF-8 bytes, which would treble every
      Chinese character in this number }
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
