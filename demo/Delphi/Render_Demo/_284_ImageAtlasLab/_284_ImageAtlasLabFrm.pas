unit _284_ImageAtlasLabFrm;

{
  IMAGE ATLAS LAB  (demo 284)
  ===========================

  WHAT THIS DEMO DOES
  -------------------
  One 512 x 512 bitmap holds sixteen 128 x 128 cells: eight sprites, one frame
  tile, a thumbnail of the shared photograph and six pattern cells.  The page
  then draws that single bitmap four ways, all through TDrawEngine.DrawPicture:

    ATLAS       the whole sheet, the selected cell marked
    CELL        one cell blown up out of the sheet, source rectangle only
    NINE PATCH  the frame tile stretched over a wide box, corners intact
    SPIN        one cell rotated around its own centre

  WHY IT IS A SEPARATE PAGE
  -------------------------
  Demos 282 and 283 place and resample a whole picture.  This one never resizes
  the picture at all: it moves the *source rectangle* inside a bigger bitmap and
  hands the engine a destination rectangle.  That is the whole of sprite
  rendering, tiling and nine-slice UI chrome, and every part of it is a pair of
  rectangles rather than a new bitmap.

  THE ENGINE DETAILS THIS PAGE IS BUILT ON
    * the engine has no clip stack, so a sub picture is drawn by passing the
      source rectangle, never by drawing the sheet and covering it up
    * a rotated picture is `DrawPicture(bitmap, sour, dest, angle, alpha)`, the
      angle in degrees, and the picture turns inside its destination box
    * every rectangle here is fractional; the page keeps the arithmetic in
      floats and only rounds what it prints

  READINGS (written to <exe>_run.log)
    adt:atlas   sheet size, grid and provenance
    adt:cell    the selected cell's source rectangle
    adt:nine    the nine slices and the corners they keep, swept over the
                slice range so the claim is not one lucky setting
    adt:spin    the rotated bounding box, swept over four angles
    adt:draw    build and cell milliseconds
    adt:state   ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name
}

{$POINTERMATH ON}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  System.StrUtils,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { The sheet.  Sixteen cells of 128 fit a power of two texture, which is what
    every GPU path likes and what an artist would hand over. }
  ATLAS_W = 512;
  ATLAS_H = 512;
  ATLAS_COLS = 4;
  ATLAS_ROWS = 4;
  CELL_PX = 128;

  { Cell indices with a meaning.  Everything else is background pattern. }
  SPRITES = 8;              { cells 0 .. 7 are the sprites }
  NINE_CELL = 8;            { the frame tile the nine patch stretches }
  PHOTO_CELL = 12;          { the shared photograph, shrunk to one cell }

  { Page grid, shared with 282 and 283 so the three pages read as one series. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  { Nine patch slice limits, in source pixels.  Below 8 a corner stops reading
    as a corner; above 64 the middle of a 128 px tile would be stretched away. }
  SLICE_MIN = 8;
  SLICE_MAX = 56;

type
  { Nine slices of one rectangle, already resolved to floats.  The painter and
    the self check both call PlanNine, so the picture on screen and the numbers
    in the log cannot describe different geometry. }
  TNinePlan = record
    SX: array [0 .. 3] of Single;
    SY: array [0 .. 3] of Single;
    DX: array [0 .. 3] of Single;
    DY: array [0 .. 3] of Single;
    { The corner size actually used on each axis.  Equal to the slice when the
      destination is big enough, smaller when it is not. }
    CornerX: Single;
    CornerY: Single;
  end;

  TAtlasScene = class(TDemoScene)
  private
    FAtlas: TMRaster;
    FThumb: TMRaster;
    FAtlasSlot: TRasterSlot;
    FThumbSlot: TRasterSlot;
    FFromFile: Boolean;
    FSaved: Boolean;
    FBuildMs: Double;
    FCellMs: Double;
    FLastCell: Single;
    FLastSlice: Single;
    FLastSpin: Single;
    FSel: Integer;
    FBuilt: Boolean;
    procedure LoadOrBuildAtlas;
    function AtlasFileName: string;
    procedure DrawAtlasPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawCellPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawNinePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawSpinPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawTable(D: TDrawEngine; const R: TDERect);
    procedure DrawSlicePlan(D: TDrawEngine; const R: TDERect);
    procedure DrawSpinReadout(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
    function CellRect(const AIndex: Integer): TDERect;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_284_ImageAtlasLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TAtlasScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _284_ImageAtlasLabForm: T_284_ImageAtlasLabForm;

implementation

{$R *.fmx}

{ "ok" or "bad" for the readings: a log line should not print True. }
function OkStr(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

{ ------------------------------- the sheet -------------------------------- }

{ One cell of sprite art, drawn from implicit equations so the sheet is
  identical on every machine and needs no asset files.  Each cell is a test
  pattern with its own edge behaviour: a ring is thin curves, a hatch is high
  frequency, a disc is a large flat area.  A sprite sheet in the wild looks
  nothing like this; what it shares with this one is that every cell has to
  keep its own pixels when it is cut out. }
procedure PaintCell(A: TMRaster; const OX, OY, IDX: Integer);
var
  LX, LY, C, R, G, B, I: Integer;
  NX, NY, D, M, R2: Single;
  P: PRColor;
begin
  C := CELL_PX div 2;
  for LY := 0 to CELL_PX - 1 do
    begin
      P := A.PixelPtr[0, OY + LY];
      Inc(P, OX);
      NY := (LY - C) / C;
      for LX := 0 to CELL_PX - 1 do
        begin
          NX := (LX - C) / C;

          { Base: a quiet vertical gradient, tinted per cell so the grid reads
            as sixteen separate cells even in a thumbnail. }
          R := 8 + (IDX * 3) mod 18;
          G := 12 + (IDX * 5) mod 20;
          B := 20 + (IDX * 7) mod 26;
          D := Sqrt(NX * NX + NY * NY);

          case IDX of
            0:
              begin
                { ring }
                if (D > 0.50) and (D < 0.72) then
                  begin
                    R := 58;
                    G := 214;
                    B := 250;
                  end
                else if D <= 0.50 then
                  begin
                    R := 14;
                    G := 40;
                    B := 52;
                  end;
              end;
            1:
              begin
                { disc with a socket }
                if D < 0.34 then
                  begin
                    R := 90;
                    G := 70;
                    B := 26;
                  end
                else if D < 0.62 then
                  begin
                    R := 250;
                    G := 188;
                    B := 74;
                  end;
              end;
            2:
              begin
                { square ring }
                M := Max(Abs(NX), Abs(NY));
                if (M > 0.52) and (M < 0.80) then
                  begin
                    R := 74;
                    G := 236;
                    B := 148;
                  end
                else if M <= 0.52 then
                  begin
                    R := 16;
                    G := 42;
                    B := 32;
                  end;
              end;
            3:
              begin
                { cross }
                if (Abs(NX) < 0.15) or (Abs(NY) < 0.15) then
                  begin
                    R := 250;
                    G := 118;
                    B := 176;
                  end;
              end;
            4:
              begin
                { diagonal hatch, the high frequency cell }
                if ((LX + LY) mod 18) <= 3 then
                  begin
                    R := 172;
                    G := 138;
                    B := 250;
                  end;
              end;
            5:
              begin
                { dot grid }
                if ((LX mod 18) <= 7) and ((LY mod 18) <= 7) then
                  begin
                    R := 70;
                    G := 200;
                    B := 224;
                  end;
              end;
            6:
              begin
                { concentric rings: a radial frequency sweep }
                R2 := Frac(D * 3.4);
                if Abs(R2 - 0.5) < 0.10 then
                  begin
                    R := 250;
                    G := 196;
                    B := 92;
                  end;
              end;
            7:
              begin
                { chevrons }
                R2 := Frac((LY + Abs(LX - C) * 1.15) / 26);
                if Abs(R2 - 0.5) < 0.12 then
                  begin
                    R := 88;
                    G := 232;
                    B := 160;
                  end;
              end;
            NINE_CELL:
              begin
                { The frame tile.  Three concentric rings plus corner brackets
                  and edge ticks: exactly the shape a nine slice exists for,
                  because the rings have to stay round-ish at the corners while
                  the edges are free to stretch. }
                R := 12;
                G := 18;
                B := 28;
                M := Max(Abs(NX), Abs(NY));
                if (M > 0.86) and (M <= 0.94) then
                  begin
                    R := 40;
                    G := 96;
                    B := 120;
                  end
                else if (M > 0.74) and (M <= 0.80) then
                  begin
                    R := 66;
                    G := 206;
                    B := 240;
                  end
                else if (M > 0.60) and (M <= 0.64) then
                  begin
                    R := 34;
                    G := 86;
                    B := 108;
                  end;
                { Corner brackets: a short diagonal in each corner only.  Both
                  coordinates have to be out there, or the diagonal runs across
                  the middle of the tile and stops reading as a corner. }
                if (Abs(Abs(LX - C) - Abs(LY - C)) < 1.2) and
                   (Abs(LX - C) > 0.55 * C) and (Abs(LX - C) < 0.70 * C) and
                   (Abs(LY - C) > 0.55 * C) and (Abs(LY - C) < 0.70 * C) then
                  begin
                    R := 250;
                    G := 160;
                    B := 80;
                  end;
                { Edge ticks: period 8 along the four edges.  Stretching an edge
                  turns these into stripes, which is the visible cost of a nine
                  slice and the reason corners exist. }
                if (((LY < 12) or (LY > CELL_PX - 13)) and ((LX mod 8) < 3)) or
                   (((LX < 12) or (LX > CELL_PX - 13)) and ((LY mod 8) < 3)) then
                  begin
                    R := 92;
                    G := 120;
                    B := 150;
                  end;
              end;
          else
            begin
              { Plain cells: a dim hatch plus one bright tick per cell index, so
                the grid can be counted at a glance. }
              if ((LX + LY) mod 22) <= 1 then
                begin
                  R := R + 10;
                  G := G + 14;
                  B := B + 20;
                end;
              for I := 0 to (IDX mod 7) do
                if (LX >= 10 + I * 8) and (LX < 13 + I * 8) and
                   (LY > CELL_PX - 20) then
                  begin
                    R := 120;
                    G := 210;
                    B := 240;
                  end;
            end;
          end;

          { A one pixel inner edge keeps two cells from bleeding into each
            other once the sheet is filtered down to a thumbnail. }
          if (LX = 0) or (LY = 0) or (LX = CELL_PX - 1) or (LY = CELL_PX - 1) then
            begin
              R := R div 2;
              G := G div 2;
              B := B div 2;
            end;

          P^ := RColor(ClampByte(R), ClampByte(G), ClampByte(B), 255);
          Inc(P);
        end;
    end;
end;

{ Copies SRC into A at (DX, DY), clipped to A.  Used to drop the photograph
  thumbnail into its cell without a second bitmap in the sheet. }
procedure BlitInto(A, Src: TMRaster; const DX, DY: Integer);
var
  X, Y, W, H: Integer;
  PA, PS: PRColor;
begin
  W := Min(Src.Width, A.Width - DX);
  H := Min(Src.Height, A.Height - DY);
  for Y := 0 to H - 1 do
    begin
      PA := A.PixelPtr[DX, DY + Y];
      PS := Src.PixelPtr[0, Y];
      for X := 0 to W - 1 do
        begin
          PA^ := PS^;
          Inc(PA);
          Inc(PS);
        end;
    end;
end;

procedure BuildAtlas(A, AThumb: TMRaster);
var
  I, X, Y: Integer;
  P: PRColor;
  OX, OY: Integer;
begin
  A.SetSize(ATLAS_W, ATLAS_H);
  A.ReadyBits;
  for I := 0 to ATLAS_COLS * ATLAS_ROWS - 1 do
    PaintCell(A, (I mod ATLAS_COLS) * CELL_PX, (I div ATLAS_COLS) * CELL_PX, I);

  { The photograph cell: the same art demos 282 and 283 use, generated straight
    at cell size so no resampler is needed here. }
  OX := (PHOTO_CELL mod ATLAS_COLS) * CELL_PX;
  OY := (PHOTO_CELL div ATLAS_COLS) * CELL_PX;
  BuildPhotoRaster(AThumb, CELL_PX, 80);
  BlitInto(A, AThumb, OX, OY + (CELL_PX - 80) div 2);

  { One pixel separators on the cell boundaries, drawn last so no cell art can
    paint over them. }
  for I := 1 to ATLAS_COLS - 1 do
    for Y := 0 to ATLAS_H - 1 do
      begin
        P := A.PixelPtr[I * CELL_PX, Y];
        P^ := RColor(28, 38, 52, 255);
      end;
  for I := 1 to ATLAS_ROWS - 1 do
    for X := 0 to ATLAS_W - 1 do
      begin
        P := A.PixelPtr[X, I * CELL_PX];
        P^ := RColor(28, 38, 52, 255);
      end;
end;

{ ------------------------------ nine slices ------------------------------- }

{ Resolves one nine slice.  The source is split at the slice distance, the
  destination at the same distance - that identity is the whole point of a nine
  patch: corners are not scaled.  When the destination is too small for two
  corners the corner shrinks and the flag corner_given tells the caller. }
function PlanNine(const Src, Dest: TDERect; const ASlice: Single): TNinePlan;
var
  S, SW, SH, DW, DH: Single;
begin
  SW := Src[1, 0] - Src[0, 0];
  SH := Src[1, 1] - Src[0, 1];
  DW := Dest[1, 0] - Dest[0, 0];
  DH := Dest[1, 1] - Dest[0, 1];
  { Half the tile would leave no middle to stretch, so the corner is capped one
    pixel short of that: a nine patch with a zero width middle is not a nine
    patch, it is four corners. }
  S := EnsureRange(ASlice, 1, Min(SW, SH) * 0.5 - 1);

  Result.SX[0] := Src[0, 0];
  Result.SX[1] := Src[0, 0] + S;
  Result.SX[2] := Src[1, 0] - S;
  Result.SX[3] := Src[1, 0];
  Result.SY[0] := Src[0, 1];
  Result.SY[1] := Src[0, 1] + S;
  Result.SY[2] := Src[1, 1] - S;
  Result.SY[3] := Src[1, 1];

  Result.CornerX := Min(S, DW * 0.5);
  Result.CornerY := Min(S, DH * 0.5);

  Result.DX[0] := Dest[0, 0];
  Result.DX[1] := Dest[0, 0] + Result.CornerX;
  Result.DX[2] := Dest[1, 0] - Result.CornerX;
  Result.DX[3] := Dest[1, 0];
  Result.DY[0] := Dest[0, 1];
  Result.DY[1] := Dest[0, 1] + Result.CornerY;
  Result.DY[2] := Dest[1, 1] - Result.CornerY;
  Result.DY[3] := Dest[1, 1];
end;

procedure DrawNinePlan(D: TDrawEngine; Bmp: TBitmap; const Plan: TNinePlan);
var
  IX, IY: Integer;
  S, T: TDERect;
begin
  if Bmp = nil then
      Exit;
  for IY := 0 to 2 do
    for IX := 0 to 2 do
      begin
        S := RectV2(Plan.SX[IX], Plan.SY[IY], Plan.SX[IX + 1], Plan.SY[IY + 1]);
        T := RectV2(Plan.DX[IX], Plan.DY[IY], Plan.DX[IX + 1], Plan.DY[IY + 1]);
        { A degenerate piece would be a divide by zero inside the engine. }
        if (T[1, 0] - T[0, 0] > 0.01) and (T[1, 1] - T[0, 1] > 0.01) then
            D.DrawPicture(Bmp, S, T, 1.0);
      end;
end;

{ ---------------------------- small page tools ---------------------------- }

procedure DashH(D: TDrawEngine; X0, X1, Y: Single; const AColor: TDEColor);
var
  X: Single;
begin
  X := X0;
  while X < X1 do
    begin
      D.FillBox(RectV2(X, Y, Min(X + 5, X1), Y + 1), AColor);
      X := X + 9;
    end;
end;

procedure DashV(D: TDrawEngine; Y0, Y1, X: Single; const AColor: TDEColor);
var
  Y: Single;
begin
  Y := Y0;
  while Y < Y1 do
    begin
      D.FillBox(RectV2(X, Y, X + 1, Min(Y + 5, Y1)), AColor);
      Y := Y + 9;
    end;
end;

{ Snaps a destination rectangle to whole device pixels.  Sprite art is drawn
  1:1 at its corners, and a fractional destination offset would resample every
  one of those pixels into a slightly different shade - the classic reason a
  sprite sheet looks soft in a UI. }
function PixelRect(const R: TDERect): TDERect;
begin
  Result := RectV2(Round(R[0, 0]), Round(R[0, 1]), Round(R[1, 0]), Round(R[1, 1]));
end;

{ Rotated bounding box of a w x h box, in the same units.  Pure geometry, shared
  by the painter's note and by the self check. }
procedure SpinBox(const AAngle, AW, AH: Double; out BW, BH: Double);
var
  Rad, CA, SA: Double;
begin
  Rad := DegToRad(AAngle);
  CA := Abs(Cos(Rad));
  SA := Abs(Sin(Rad));
  BW := AW * CA + AH * SA;
  BH := AW * SA + AH * CA;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TAtlasScene.Create;
begin
  Meta.FileBase := '_284_ImageAtlasLab';
  Meta.Title := 'IMAGE ATLAS LAB';
  Meta.Subtitle := 'one sheet, four ways of cutting it up';
  Meta.Description := 'atlas, cell, nine patch and rotation, all one bitmap';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'ATLAS CELL', 1, SPRITES, 1, ' of 8');
  SetLiveParamSpec(1, 'SLICE', SLICE_MIN, SLICE_MAX, 32, ' px');
  SetLiveParamSpec(2, 'SPIN', 0, 360, 30, ' deg');
  PhaseCount := 1;

  FAtlas := TMRaster.Create;
  FThumb := TMRaster.Create;
  FAtlasSlot := TRasterSlot.Create;
  FThumbSlot := TRasterSlot.Create;
end;

destructor TAtlasScene.Destroy;
begin
  FAtlasSlot.Free;
  FThumbSlot.Free;
  FThumb.Free;
  FAtlas.Free;
  inherited;
end;

function TAtlasScene.AtlasFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_atlas.png';
end;

{ The sheet is an asset: if the file beside the exe exists it is loaded, so a
  user can paint over it and see their own art in the page.  Otherwise the
  built-in sheet is generated and written out, which makes the demo the only
  source of its own asset and keeps the folder self describing. }
procedure TAtlasScene.LoadOrBuildAtlas;
var
  F: string;
  Clock: TStopwatch;
begin
  if FBuilt then
      Exit;
  F := AtlasFileName;
  Clock := TStopwatch.StartNew;
  if FileExists(F) then
    begin
      try
        FAtlas.LoadFromFile(F);
        FFromFile := True;
      except
        FFromFile := False;
      end;
    end;
  if not FFromFile or (FAtlas.Width = 0) then
    begin
      BuildAtlas(FAtlas, FThumb);
      FFromFile := False;
      try
        FAtlas.SaveToFile(F);
        FSaved := True;
      except
        { A read-only folder must not stop the page from drawing. }
        FSaved := False;
      end;
    end
  else
      BuildPhotoRaster(FThumb, CELL_PX, 80);
  FBuildMs := Clock.Elapsed.TotalMilliseconds;
  FAtlasSlot.Invalidate;
  FThumbSlot.Invalidate;
  FBuilt := True;
end;

function TAtlasScene.CellRect(const AIndex: Integer): TDERect;
var
  OX, OY: Integer;
begin
  OX := (AIndex mod ATLAS_COLS) * CELL_PX;
  OY := (AIndex div ATLAS_COLS) * CELL_PX;
  Result := RectV2(OX, OY, OX + CELL_PX, OY + CELL_PX);
end;

{ -------------------------------- the panels ------------------------------ }

procedure TAtlasScene.DrawAtlasPanel(D: TDrawEngine; const R: TDERect);
var
  Bmp: TBitmap;
  Side, X0, Y0, CR, TY: Single;
  I, Sel: Integer;
  L1, L2: string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('ATLAS', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('the whole sheet, one bitmap', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  { The sheet is square and so is the box, so "fit" is exact: no letterbox. }
  Side := Min((R[1, 0] - R[0, 0]) - CELL_INSET, (R[1, 1] - R[0, 1]) - TITLE_H - CAPTION_H);
  Side := Max(60, Side);
  X0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - Side) * 0.5;
  Y0 := R[0, 1] + TITLE_H;

  D.FillBox(RectV2(X0, Y0, X0 + Side, Y0 + Side), C(0.010, 0.014, 0.020, 1));
  Bmp := FAtlasSlot.BitmapOf(FAtlas);
  if Bmp <> nil then
      D.DrawPicture(Bmp, RectV2(0, 0, FAtlas.Width, FAtlas.Height),
        PixelRect(RectV2(X0, Y0, X0 + Side, Y0 + Side)), 1.0);
  D.DrawBox(RectV2(X0, Y0, X0 + Side, Y0 + Side), C(0.30, 0.42, 0.54, 0.8), 1);

  { Cell boundaries and the selected cell.  Everything is derived from Side, so
    the overlay survives any window size. }
  for I := 1 to ATLAS_COLS - 1 do
    begin
      D.FillBox(RectV2(X0 + Side * I / ATLAS_COLS, Y0, X0 + Side * I / ATLAS_COLS + 1,
        Y0 + Side), C(0.10, 0.16, 0.22, 0.55));
      D.FillBox(RectV2(X0, Y0 + Side * I / ATLAS_ROWS, X0 + Side,
        Y0 + Side * I / ATLAS_ROWS + 1), C(0.10, 0.16, 0.22, 0.55));
    end;
  CR := Side / ATLAS_COLS;
  Sel := FSel;
  D.DrawBox(RectV2(X0 + (Sel mod ATLAS_COLS) * CR, Y0 + (Sel div ATLAS_COLS) * CR,
    X0 + (Sel mod ATLAS_COLS + 1) * CR, Y0 + (Sel div ATLAS_COLS + 1) * CR),
    AmberColor, 2);

  TY := Y0 + Side + 10;
  L1 := Format('%d x %d sheet, %d x %d cells of %d px', [FAtlas.Width,
    FAtlas.Height, ATLAS_COLS, ATLAS_ROWS, CELL_PX]);
  if FFromFile then
      L2 := 'sheet loaded from ' + Meta.FileBase + '_atlas.png'
  else if FSaved then
      L2 := 'sheet built here, then saved beside the exe'
  else
      L2 := 'sheet built here (folder is read only)';
  D.DrawText(L1, 11, RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18), InkColor, False);
  D.DrawText(L2, 9, RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34),
    AccentColor, False);
end;

procedure TAtlasScene.DrawCellPanel(D: TDrawEngine; const R: TDERect);
var
  Bmp: TBitmap;
  Src, Dst: TDERect;
  FW, FX0, FY0, TY, Scale: Single;
  L1: string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('CELL', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('one source rectangle out of the sheet', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  FW := Max(60, Min((R[1, 0] - R[0, 0]) - CELL_INSET,
    (R[1, 1] - R[0, 1]) - TITLE_H - CAPTION_H));
  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - FW) * 0.5;
  FY0 := R[0, 1] + TITLE_H;
  D.FillBox(RectV2(FX0, FY0, FX0 + FW, FY0 + FW), C(0.010, 0.014, 0.020, 1));

  Src := CellRect(FSel);
  Dst := PixelRect(RectV2(FX0, FY0, FX0 + FW, FY0 + FW));
  Bmp := FAtlasSlot.BitmapOf(FAtlas);
  if Bmp <> nil then
      D.DrawPicture(Bmp, Src, Dst, 1.0);
  D.DrawBox(Dst, C(0.30, 0.42, 0.54, 0.8), 1);

  Scale := FW / CELL_PX;
  TY := FY0 + FW + 10;
  L1 := Format('cell %d of %d, %d x %d px', [FSel + 1, SPRITES, CELL_PX, CELL_PX]);
  D.DrawText(L1, 11, RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18), InkColor, False);
  D.DrawText(Format('drawn at %.2f x, no filter asked for', [Scale]), 9,
    RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34), AccentColor, False);
  D.DrawText(Format('source rect %.0f, %.0f  -  %.0f, %.0f', [Src[0, 0], Src[0, 1],
    Src[1, 0], Src[1, 1]]), 9, RectV2(R[0, 0] + 18, TY + 32, R[1, 0] - 12, TY + 46),
    MutedColor, False);
end;

procedure TAtlasScene.DrawNinePanel(D: TDrawEngine; const R: TDERect);
var
  Bmp: TBitmap;
  Plan: TNinePlan;
  Src, Dst: TDERect;
  AW, AH, FX0, FY0, TY: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('NINE PATCH', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('corners kept, edges stretched', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  AW := (R[1, 0] - R[0, 0]) - CELL_INSET;
  AH := Min((R[1, 1] - R[0, 1]) - TITLE_H - CAPTION_H, AW * 0.52);
  AH := Max(60, AH);
  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - AW) * 0.5;
  FY0 := R[0, 1] + TITLE_H;

  Src := CellRect(NINE_CELL);
  Dst := PixelRect(RectV2(FX0, FY0, FX0 + AW, FY0 + AH));
  D.FillBox(Dst, C(0.010, 0.014, 0.020, 1));
  Plan := PlanNine(Src, Dst, FLastSlice);
  Bmp := FAtlasSlot.BitmapOf(FAtlas);
  DrawNinePlan(D, Bmp, Plan);
  D.DrawBox(Dst, C(0.30, 0.42, 0.54, 0.8), 1);

  { The slice boundaries, dashed, so the picture explains its own arithmetic. }
  DashV(D, Dst[0, 1], Dst[1, 1], Plan.DX[1], C(1.0, 0.72, 0.30, 0.55));
  DashV(D, Dst[0, 1], Dst[1, 1], Plan.DX[2], C(1.0, 0.72, 0.30, 0.55));
  DashH(D, Dst[0, 0], Dst[1, 0], Plan.DY[1], C(1.0, 0.72, 0.30, 0.55));
  DashH(D, Dst[0, 0], Dst[1, 0], Plan.DY[2], C(1.0, 0.72, 0.30, 0.55));

  TY := FY0 + AH + 10;
  D.DrawText(Format('slice %.0f px  ->  corner %.0f px kept', [FLastSlice,
    Plan.CornerX]), 11, RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18), InkColor, False);
  D.DrawText(Format('middle stretch %.2f x  /  %.2f x', [
    (Plan.DX[2] - Plan.DX[1]) / Max(1, Plan.SX[2] - Plan.SX[1]),
    (Plan.DY[2] - Plan.DY[1]) / Max(1, Plan.SY[2] - Plan.SY[1])]), 9,
    RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34), AccentColor, False);
  D.DrawText('dashed amber: where the tile is cut', 9,
    RectV2(R[0, 0] + 18, TY + 32, R[1, 0] - 12, TY + 46), MutedColor, False);
end;

procedure TAtlasScene.DrawSpinPanel(D: TDrawEngine; const R: TDERect);
var
  Bmp: TBitmap;
  Src, Dst: TDERect;
  FW, FX0, FY0, TY, Sp, SX0, SY0, Spot, CX0, CY0: Single;
  BW, BH: Double;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('SPIN', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('the same cell, turned about its centre', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  FW := Max(60, Min((R[1, 0] - R[0, 0]) - CELL_INSET,
    (R[1, 1] - R[0, 1]) - TITLE_H - CAPTION_H));
  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - FW) * 0.5;
  FY0 := R[0, 1] + TITLE_H;
  Dst := RectV2(FX0, FY0, FX0 + FW, FY0 + FW);
  D.FillBox(Dst, C(0.010, 0.014, 0.020, 1));

  { The engine turns a picture about the centre of the box it is given and
    keeps that box's size, so a turned cell needs |cos| + |sin| times the room.
    The sprite is therefore drawn at 62 per cent of the panel: 0.62 * 1.414 is
    still under 1, so no angle can push it over the panel edge.  A guide box at
    the full size shows how much room the panel reserves. }
  Sp := FW * 0.62;
  SX0 := FX0 + (FW - Sp) * 0.5;
  SY0 := FY0 + (FW - Sp) * 0.5;
  Src := CellRect(FSel);
  Bmp := FAtlasSlot.BitmapOf(FAtlas);
  if Bmp <> nil then
    begin
      D.DrawPicture(Bmp, Src, PixelRect(RectV2(SX0, SY0, SX0 + Sp, SY0 + Sp)),
        0.0, 0.14);
      D.DrawPicture(Bmp, Src, PixelRect(RectV2(SX0, SY0, SX0 + Sp, SY0 + Sp)),
        FLastSpin, 1.0);
    end;

  { The largest box any angle will produce, drawn as a corner mark so the claim
    is visible: the turned cell must stay inside it. }
  Spot := FW * 0.62 * (Abs(Cos(DegToRad(FLastSpin))) + Abs(Sin(DegToRad(FLastSpin))));
  CX0 := FX0 + (FW - Spot) * 0.5;
  CY0 := FY0 + (FW - Spot) * 0.5;
  D.DrawBox(RectV2(CX0, CY0, CX0 + Spot, CY0 + Spot), C(0.30, 0.42, 0.54, 0.55), 1);

  SpinBox(FLastSpin, CELL_PX, CELL_PX, BW, BH);
  TY := FY0 + FW + 10;
  D.DrawText(Format('angle %.1f deg', [FLastSpin]), 11,
    RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18), InkColor, False);
  D.DrawText(Format('box grows to %.0f x %.0f px', [BW, BH]), 9,
    RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34), AccentColor, False);
  D.DrawText('faint copy: the same cell at zero', 9,
    RectV2(R[0, 0] + 18, TY + 32, R[1, 0] - 12, TY + 46), MutedColor, False);
end;

procedure TAtlasScene.DrawTable(D: TDrawEngine; const R: TDERect);
var
  Y, XLabel, XValue, XNote: Single;
  Src: TDERect;
  BW, BH: Double;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('ATLAS TABLE', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  XLabel := R[0, 0] + 16;
  XValue := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.34;
  XNote := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.68;
  Y := R[0, 1] + 32;

  D.DrawText('SHEET', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%d x %d px', [FAtlas.Width, FAtlas.Height]), 10,
    RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
  D.DrawText(Format('%d cells', [ATLAS_COLS * ATLAS_ROWS]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('GRID', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%d x %d', [ATLAS_COLS, ATLAS_ROWS]), 10,
    RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
  D.DrawText(Format('%d px cells', [CELL_PX]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  Src := CellRect(FSel);
  D.DrawText('SELECTED', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('cell %d', [FSel + 1]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText(Format('%.0f, %.0f', [Src[0, 0], Src[0, 1]]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('ASPECT', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.3f : 1', [CELL_PX / CELL_PX]), 10,
    RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
  D.DrawText('square cells', 10, RectV2(XNote, Y, R[1, 0] - 14, Y + 18),
    AccentColor, False);
  Y := Y + 18;

  SpinBox(FLastSpin, CELL_PX, CELL_PX, BW, BH);
  D.DrawText('SPIN BOX', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.0f x %.0f px', [BW, BH]), 10,
    RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
  D.DrawText(Format('fits %.0f px box', [Min(BW, BH)]), 10,
    RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
  Y := Y + 18;

  D.DrawText('BUILD', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.1f ms', [FBuildMs]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText('sheet, once', 10, RectV2(XNote, Y, R[1, 0] - 14, Y + 18),
    AccentColor, False);
  Y := Y + 18;

  D.DrawText('DRAW', 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
  D.DrawText(Format('%.1f ms', [FCellMs]), 10, RectV2(XValue, Y, XNote - 6, Y + 18),
    InkColor, False);
  D.DrawText('four panels', 10, RectV2(XNote, Y, R[1, 0] - 14, Y + 18),
    AccentColor, False);
end;

{ A schematic of the cut: three by three boxes, drawn with the real corner size
  and the real stretch, over a sample destination.  This is the panel that
  explains what the amber dashes in NINE PATCH mean. }
procedure TAtlasScene.DrawSlicePlan(D: TDrawEngine; const R: TDERect);
var
  Src, Dst: TDERect;
  Plan: TNinePlan;
  AW, AH, FX0, FY0, TY: Single;
  IX, IY: Integer;
  B: TDERect;
  Col: TDEColor;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('SLICE PLAN', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);
  D.DrawText('nine rectangles, four corners untouched', 9,
    RectV2(R[0, 0] + 16, R[0, 1] + 26, R[1, 0] - 14, R[0, 1] + 42), MutedColor, False);

  { A fixed sample destination so the diagram shows the arithmetic rather than
    the current window size. }
  AW := (R[1, 0] - R[0, 0]) - 60;
  AH := Min(AW * 0.46, (R[1, 1] - R[0, 1]) - 84);
  AH := Max(48, AH);
  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - AW) * 0.5;
  FY0 := R[0, 1] + 50;
  Src := RectV2(0, 0, CELL_PX, CELL_PX);
  Dst := RectV2(FX0, FY0, FX0 + AW, FY0 + AH);
  Plan := PlanNine(Src, Dst, FLastSlice);

  for IY := 0 to 2 do
    for IX := 0 to 2 do
      begin
        B := RectV2(Plan.DX[IX], Plan.DY[IY],
          Plan.DX[IX + 1], Plan.DY[IY + 1]);
        if (IX = 1) and (IY = 1) then
            Col := C(0.10, 0.16, 0.22, 1)
        else if (IX = 1) or (IY = 1) then
            Col := C(0.20, 0.34, 0.44, 1)
        else
            Col := C(0.16, 0.62, 0.72, 1);
        D.FillBox(B, Col);
        D.DrawBox(B, C(0.02, 0.04, 0.06, 1), 1);
      end;

  TY := Dst[1, 1] + 10;
  D.DrawText(Format('corner %.0f px  fixed   /   edge %.0f px  stretched',
    [Plan.CornerX, Plan.DX[2] - Plan.DX[1]]), 9,
    RectV2(R[0, 0] + 16, TY, R[1, 0] - 14, TY + 18), AccentColor, False);
  D.DrawText(Format('middle %.0f x %.0f px becomes %.2f x %.2f',
    [Src[1, 0] - Src[0, 0] - 2 * Plan.CornerX, Src[1, 1] - Src[0, 1] - 2 * Plan.CornerY,
    (Plan.DX[2] - Plan.DX[1]) / Max(1, Src[1, 0] - Src[0, 0] - 2 * Plan.CornerX),
    (Plan.DY[2] - Plan.DY[1]) / Max(1, Src[1, 1] - Src[0, 1] - 2 * Plan.CornerY)]), 9,
    RectV2(R[0, 0] + 16, TY + 16, R[1, 0] - 14, TY + 34), MutedColor, False);
end;

procedure TAtlasScene.DrawSpinReadout(D: TDrawEngine; const R: TDERect);
var
  BW, BH: Double;
  Y, X0, X1, XA: Single;
  I: Integer;
  Tick: Single;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('SPIN READOUT', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  SpinBox(FLastSpin, CELL_PX, CELL_PX, BW, BH);
  Y := R[0, 1] + 34;
  D.DrawText(Format('angle        %.1f deg', [FLastSpin]), 10,
    RectV2(R[0, 0] + 16, Y, R[1, 0] - 14, Y + 18), InkColor, False);
  Y := Y + 18;
  D.DrawText(Format('bounding box %.0f x %.0f px', [BW, BH]), 10,
    RectV2(R[0, 0] + 16, Y, R[1, 0] - 14, Y + 18), InkColor, False);
  Y := Y + 18;
  D.DrawText(Format('cell          %d x %d px', [CELL_PX, CELL_PX]), 10,
    RectV2(R[0, 0] + 16, Y, R[1, 0] - 14, Y + 18), MutedColor, False);

  { An angle scale with quarter ticks: cheap, and it makes the number grabbable
    while the animation is running. }
  Y := Y + 28;
  X0 := R[0, 0] + 16;
  X1 := R[1, 0] - 16;
  D.FillBox(RectV2(X0, Y, X1, Y + 6), C(0.09, 0.12, 0.16, 1));
  for I := 0 to 4 do
    begin
      Tick := X0 + (X1 - X0) * I / 4;
      D.FillBox(RectV2(Tick, Y - 3, Min(Tick + 1, X1), Y + 9), C(0.22, 0.30, 0.38, 1));
    end;
  XA := X0 + (X1 - X0) * EnsureRange(FLastSpin / 360, 0, 1);
  D.FillBox(RectV2(X0, Y, XA, Y + 6), PinkColor);
  D.FillBox(RectV2(XA - 1, Y - 5, XA + 2, Y + 11), InkColor);

  Y := Y + 22;
  D.DrawText('0          90          180         270         360', 8,
    RectV2(X0, Y, X1, Y + 14), MutedColor, False);
  D.DrawText(Format('at %.1f deg the box needs %.0f px of room', [FLastSpin,
    Max(BW, BH)]), 9, RectV2(X0, Y + 16, R[1, 0] - 16, Y + 32), AccentColor, False);
end;

procedure TAtlasScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTable, RPlan, RRead: TDERect;
  CellW: Single;
  Clock: TStopwatch;
begin
  LoadOrBuildAtlas;

  FLastCell := EnsureRange(Ctx.LiveParam[0], 1, SPRITES);
  FLastSlice := EnsureRange(Ctx.LiveParam[1], SLICE_MIN, SLICE_MAX);
  FLastSpin := EnsureRange(Ctx.LiveParam[2], 0, 360);
  FSel := EnsureRange(Round(FLastCell) - 1, 0, SPRITES - 1);

  { The spin is the only quantity with a free animation: everything else is a
    decision the user made.  Time only advances while ANIMATE is on, so the
    still page is reproducible frame for frame. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
    begin
      FLastSpin := FLastSpin + Ctx.Time * 45;
      FLastSpin := FLastSpin - Floor(FLastSpin / 360) * 360;
    end;

  FCellMs := 0;

  DrawHeader(D, Ctx, '_284  ATLAS', 'IMAGE ATLAS LAB',
    'one 512 px sheet, cut four ways: whole, one cell, nine slices, rotated',
    'Z.DRAWENGINE  /  SOURCE RECTANGLES', 'SHEET + CUTS');

  R := ContentRect(Ctx);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;

  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.74),
    Round(TITLE_H + CellW - CELL_INSET + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { The engine books picture commands and rasterises them on flush, so the
    honest cost of the four panels is the flush that follows them. }
  D.Flush;
  Clock := TStopwatch.StartNew;

  Cell := ColumnRect(RowA, 0, CELLS, GUTTER);
  DrawAtlasPanel(D, Cell);
  Cell := ColumnRect(RowA, 1, CELLS, GUTTER);
  DrawCellPanel(D, Cell);
  Cell := ColumnRect(RowA, 2, CELLS, GUTTER);
  DrawNinePanel(D, Cell);
  Cell := ColumnRect(RowA, 3, CELLS, GUTTER);
  DrawSpinPanel(D, Cell);

  D.Flush;
  FCellMs := Clock.Elapsed.TotalMilliseconds;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RTable := RectV2(RowB[0, 0], RowB[0, 1],
        RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RPlan := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1],
        RTable[1, 0] + GUTTER + CellW, RowB[1, 1]);
      RRead := RectV2(RPlan[1, 0] + GUTTER, RowB[0, 1],
        RPlan[1, 0] + GUTTER + CellW, RowB[1, 1]);
      DrawTable(D, RTable);
      DrawSlicePlan(D, RPlan);
      DrawSpinReadout(D, RRead);
    end;

  DrawFooter(D, Ctx,
    'One sheet, one bitmap handle: every panel differs only in the source and destination rectangles handed to TDrawEngine.DrawPicture.',
    Format('BUILD %.1f ms  /  CELLS %.1f ms', [FBuildMs, FCellMs]));
end;

{ ------------------------------- the readings ----------------------------- }

function TAtlasScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Src, Dst: TDERect;
  Plan: TNinePlan;
  Slices: array [0 .. 2] of Single;
  Angles: array [0 .. 3] of Double;
  I: Integer;
  SumX, SumY, BW, BH: Double;
begin
  Ok := True;

  ALog.Add(Format('adt:atlas=%s size=%dx%d grid=%dx%d cell=%d px', [
    OkStr((FAtlas.Width = ATLAS_W) and (FAtlas.Height = ATLAS_H)),
    FAtlas.Width, FAtlas.Height, ATLAS_COLS, ATLAS_ROWS, CELL_PX]));
  Ok := Ok and (FAtlas.Width = ATLAS_W) and (FAtlas.Height = ATLAS_H);
  if FFromFile then
      ALog.Add('adt:source=file')
  else if FSaved then
      ALog.Add('adt:source=synth+saved')
  else
      ALog.Add('adt:source=synth');

  { The selected cell must be a well formed source rectangle inside the sheet:
    this is the only thing that can go wrong with a hard coded grid. }
  Src := CellRect(FSel);
  ALog.Add(Format('adt:cell=%s index=%d rect=%.0f,%.0f,%.0f,%.0f size=%.0fx%.0f', [
    OkStr((Src[0, 0] >= 0) and (Src[0, 1] >= 0) and (Src[1, 0] <= FAtlas.Width) and
    (Src[1, 1] <= FAtlas.Height) and (Src[1, 0] - Src[0, 0] = CELL_PX)),
    FSel + 1, Src[0, 0], Src[0, 1], Src[1, 0], Src[1, 1],
    Src[1, 0] - Src[0, 0], Src[1, 1] - Src[0, 1]]));
  Ok := Ok and (Src[0, 0] >= 0) and (Src[0, 1] >= 0) and
    (Src[1, 0] <= FAtlas.Width) and (Src[1, 1] <= FAtlas.Height) and
    (Src[1, 0] - Src[0, 0] = CELL_PX) and (Src[1, 1] - Src[0, 1] = CELL_PX);

  { Nine slices over the whole slice range.  The destination is fixed so the
    three runs describe the same box: what changes is how much corner is kept.
    The pieces must partition the destination exactly, and the corners must not
    be scaled while there is room for them. }
  Slices[0] := SLICE_MIN;
  Slices[1] := 32;
  Slices[2] := SLICE_MAX;
  for I := Low(Slices) to High(Slices) do
    begin
      Dst := RectV2(0, 0, 300, 170);
      Plan := PlanNine(Src, Dst, Slices[I]);
      SumX := (Plan.DX[1] - Plan.DX[0]) + (Plan.DX[2] - Plan.DX[1]) +
        (Plan.DX[3] - Plan.DX[2]);
      SumY := (Plan.DY[1] - Plan.DY[0]) + (Plan.DY[2] - Plan.DY[1]) +
        (Plan.DY[3] - Plan.DY[2]);
      ALog.Add(Format('adt:nine slice=%.0f corner=%.0f sum=%.2fx%.2f stretch=%.2fx%.2f', [
        Slices[I], Plan.CornerX, SumX, SumY,
        (Plan.DX[2] - Plan.DX[1]) / Max(1, Plan.SX[2] - Plan.SX[1]),
        (Plan.DY[2] - Plan.DY[1]) / Max(1, Plan.SY[2] - Plan.SY[1])]));
      Ok := Ok and (Abs(SumX - 300) < 0.01) and (Abs(SumY - 170) < 0.01);
      Ok := Ok and (Plan.CornerX = EnsureRange(Slices[I], 1, CELL_PX * 0.5));
      { Corners keep their source size exactly while the destination is wider
        than two corners; the source rectangle is 128 px, so 2 x 64 fits. }
      Ok := Ok and (Abs((Plan.DX[1] - Plan.DX[0]) -
        (Plan.SX[1] - Plan.SX[0])) < 0.01);
      Ok := Ok and (Plan.DX[1] <= Plan.DX[2] + 0.01);
      Ok := Ok and (Plan.DY[1] <= Plan.DY[2] + 0.01);
    end;
  ALog.Add(Format('adt:nine=%s', [OkStr(Ok)]));

  { Rotation: the bounding box of a square cell is sqrt(w^2 + h^2) at 45 deg and
    back to the cell size at every quarter turn.  A wrong angle unit (radians
    fed as degrees, say) breaks both numbers. }
  Angles[0] := 0;
  Angles[1] := 30;
  Angles[2] := 45;
  Angles[3] := 90;
  for I := Low(Angles) to High(Angles) do
    begin
      SpinBox(Angles[I], CELL_PX, CELL_PX, BW, BH);
      ALog.Add(Format('adt:spin angle=%.0f box=%.1fx%.1f', [Angles[I], BW, BH]));
      if (I = 0) or (I = 3) then
          Ok := Ok and (Abs(BW - CELL_PX) < 0.01) and (Abs(BH - CELL_PX) < 0.01)
      else
          Ok := Ok and (BW > CELL_PX) and (BW <= CELL_PX * Sqrt(2) + 0.01) and
            (Abs(BW - BH) < 0.01);
    end;
  ALog.Add(Format('adt:spin=%s', [OkStr(Ok)]));

  if FBuildMs > 0 then
      ALog.Add(Format('adt:draw=ok build_ms=%.1f cell_ms=%.1f', [FBuildMs, FCellMs]))
  else
      ALog.Add('adt:draw=not-measured');

  if Ok then
      ALog.Add('adt:state=ok')
  else
      ALog.Add('adt:state=failed');
  Result := Ok;
end;

procedure TAtlasScene.Report(const ALog: TStrings);
begin
  { A report must stand on its own: if no paint ran, load the sheet first so
    the numbers describe a real bitmap. }
  LoadOrBuildAtlas;
  CheckReadings(ALog);
end;

{ -------------------------------- the form -------------------------------- }

procedure T_284_ImageAtlasLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TAtlasScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  FHost.ParseCommandLine;
end;

procedure T_284_ImageAtlasLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_284_ImageAtlasLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_284_ImageAtlasLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_284_ImageAtlasLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_284_ImageAtlasLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_284_ImageAtlasLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_284_ImageAtlasLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_284_ImageAtlasLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_284_ImageAtlasLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_284_ImageAtlasLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_284_ImageAtlasLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_284_ImageAtlasLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_284_ImageAtlasLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
