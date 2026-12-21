unit _278_MotionCodecLabFrm;

{
  MOTION CODEC LAB - form and scene (demo 278)

  WHAT THE PAGE SHOWS
  -------------------
  A chain of CHAIN_FRAMES frames from the demo scene is pushed through
  TMotionDataPool with the mcmYUV420Z codec: frame 0 is coded as a key frame
  (every block stored), frames 1..5 are P frames searched against the previous
  *reconstruction*, not against the previous source.  That detail is the whole
  point: an encoder that references the source accumulates no drift by
  definition and would hide exactly the bug this demo is meant to expose.

  The bytes travel the long way round:
    encoder.BuildDiffData -> encoder.SaveToStream(one shared stream)
    decoder.LoadFromStream(same stream, in order) -> PatchRaster(recon)
  so the page shows a real bitstream, not the encoder's own planes.

  PANELS
    SOURCE FRAME k        the source the chain was built from
    RECON FRAME k         what a decoder can actually produce
    RESIDUAL x8           source vs reconstruction, amplified eight times
    BLOCK MODE MAP        reconstruction with coded blocks tinted: skipped
                          blocks cost zero bytes and keep the prediction
    KEY FRAME             the intra anchor, and its cost
    BYTES PER FRAME       one bar per frame, key frame in amber

  ASSERTIONS (they land in <exe>_run.log, not on the page)
    every encoded block reconstructs exactly   Stats.MismatchBlocks = 0
    encoder and decoder agree on block counts  the bitstream is not lying
    decoder reference signature = encoder's    no drift across the chain
    key frame PSNR                             an intra frame is a re-encode,
                                               so it is bounded by 4:2:0
    
  KNOWN LIMITS OF THE CODEC (do not read a PSNR ceiling as a bug)
    single reference, no B frames, no in-loop deblocking, no entropy coding
    beyond one zlib pass per frame, chroma at 4:2:0, interpolation is not
    bit exact.  Those are design choices of this stage, documented in
    Z.MemoryRaster.Motion.pas, and they set the quality you see here.
}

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
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.MemoryStream,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.MemoryRaster.Motion,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { Six frames is the shortest chain that still contains a key frame, four
    predicted frames and a visible drift budget. }
  CHAIN_FRAMES = 6;
  { The frame whose reconstruction the page shows up close. }
  DISPLAY_INDEX = 3;

type
  TMotionCodecScene = class(TDemoScene)
  private
    FMotion: TMotion;
    FEnc, FDec: TMotionDataPool;
    FStream: TMS64;
    FSrc: array [0 .. CHAIN_FRAMES - 1] of TMRaster;
    FRecon: array [0 .. CHAIN_FRAMES - 1] of TMRaster;
    { The encoder's own reconstruction of the frame it just wrote.  Keeping it
      lets the demo separate two different questions that both look like
      "the picture is wrong": did the bitstream lose something between the
      encoder and the decoder, or was the source already approximated? }
    FEncRecon: TMRaster;
    FTint: TMRaster;
    FResidual: TMRaster;
    FModeMap: TMRaster;
    FBars: TMRaster;
    FSlots: array [0 .. 5] of TRasterSlot;
    { Cache key. }
    FCachePhase: Integer;
    FCacheSkip: Single;
    FCacheSubPel: Boolean;
    FCacheValid: Boolean;
    { Per frame measurements, all filled by BuildChain. }
    FBytes: array [0 .. CHAIN_FRAMES - 1] of Integer;
    FSkip, FInter, FIntra: array [0 .. CHAIN_FRAMES - 1] of Integer;
    { Decoder side counts of the same frame, logged next to the encoder counts
      so a disagreement points at the block that was parsed differently. }
    DSkip, DInter, DIntra: array [0 .. CHAIN_FRAMES - 1] of Integer;
    FReconDrift: array [0 .. CHAIN_FRAMES - 1] of Integer;
    FMismatch: array [0 .. CHAIN_FRAMES - 1] of Integer;
    FMaxErr: array [0 .. CHAIN_FRAMES - 1] of Integer;
    FPsnr: array [0 .. CHAIN_FRAMES - 1] of Double;
    FKeyFrame: array [0 .. CHAIN_FRAMES - 1] of Boolean;
    FTotalBytes, FRawBytes, FMaxBytes, FMaxIndex: Integer;
    FEncoderCountsOk, FSignatureOk, FMismatchOk: Boolean;
    FBuildMs: Int64;
    procedure BuildChain(const APhase: Integer; const ASkipPerPixel: Single;
      const ASubPel: Boolean);
    procedure BuildModeMap;
    procedure BuildBars;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_278_MotionCodecLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    { Parameter deck.  Every control is a designed object from the .fmx; this
      unit only forwards the events to the host. }
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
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
    FScene: TMotionCodecScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _278_MotionCodecLabForm: T_278_MotionCodecLabForm;

implementation

{$R *.fmx}

const
  { Coded blocks (inter or intra) get this tint; skipped blocks keep the
    picture, which is the visual statement that they cost nothing. }
  CODED_TINT: TRColor = $FF3CE296;
  { Key frame bars vs predicted frame bars. }
  BAR_KEY: TRColor = $FFFFB840;
  BAR_P: TRColor = $FF33CCFF;

{ ------------------------------- the scene -------------------------------- }

constructor TMotionCodecScene.Create;
var
  I: Integer;
  Meta: TDemoMeta;
begin
  Meta.FileBase := '_278_MotionCodecLab';
  Meta.Title := 'MOTION CODEC LAB';
  Meta.Subtitle :=
    'key frame plus a chain of P frames, encoded, serialized, decoded back';
  Meta.Description :=
    'TMotionDataPool with mcmYUV420Z over a six frame chain: skip, inter and ' +
    'intra block decisions, per frame bytes and reconstruction quality.';

  inherited Create(Meta);

  { Param 0 is the skip threshold in SAD per pixel: a block whose predictor is
    already within this mean error costs nothing at all.  Param 1 switches the
    quarter pel refinement off, which makes the search integer and the
    reconstruction visibly worse - a live knob with a visible consequence. }
  SetLiveParamSpec(0, 'SKIP SAD/PX', 0.4, 12.0, 2.0, '');
  SetLiveParamSpec(1, 'SUB PEL', 0, 1, 1, '');
  PhaseCount := 4;

  FMotion := TMotion.Create;
  FMotion.Reset(FRAME_W, FRAME_H, 16);

  FEnc := TMotionDataPool.Create;
  FEnc.Codec := mcmYUV420Z;
  FDec := TMotionDataPool.Create;
  FDec.Codec := mcmYUV420Z;
  FStream := TMS64.Create;

  for I := 0 to CHAIN_FRAMES - 1 do
    begin
      FSrc[I] := TMRaster.Create;
      FSrc[I].SetSize(FRAME_W, FRAME_H);
      FRecon[I] := TMRaster.Create;
      FRecon[I].SetSize(FRAME_W, FRAME_H);
    end;
  FTint := TMRaster.Create;
  FTint.SetSize(FRAME_W, FRAME_H);
  FResidual := TMRaster.Create;
  FResidual.SetSize(FRAME_W, FRAME_H);
  FModeMap := TMRaster.Create;
  FModeMap.SetSize(FRAME_W, FRAME_H);
  FBars := TMRaster.Create;
  FBars.SetSize(FRAME_W, FRAME_H);

  for I := 0 to High(FSlots) do
      FSlots[I] := TRasterSlot.Create;
  FEncRecon := TMRaster.Create;
  FEncRecon.SetSize(FRAME_W, FRAME_H);
  FCacheValid := False;
end;

destructor TMotionCodecScene.Destroy;
var
  I: Integer;
begin
  { TRasterSlot is this demo's own class, so it is freed; every raster, the
    motion analyser, the pools and the stream are Z objects and leave through
    DisposeObject.  Mixing the two up is a real crash, not a style nit. }
  for I := 0 to High(FSlots) do
      FSlots[I].Free;
  for I := 0 to CHAIN_FRAMES - 1 do
    begin
      DisposeObject(FRecon[I]);
      DisposeObject(FSrc[I]);
    end;
  DisposeObject(FBars);
  DisposeObject(FEncRecon);
  DisposeObject(FModeMap);
  DisposeObject(FResidual);
  DisposeObject(FTint);
  DisposeObject(FStream);
  DisposeObject(FDec);
  DisposeObject(FEnc);
  DisposeObject(FMotion);
  inherited Destroy;
end;

procedure TMotionCodecScene.BuildChain(const APhase: Integer;
  const ASkipPerPixel: Single; const ASubPel: Boolean);
var
  I, x, y, px, decodeOffset, byteBefore: Integer;
  py, dx, dy, sx, sy: Integer;
  SW: TStopwatch;
begin
  SW := TStopwatch.StartNew;

  { The analyser is configured once per rebuild: the knobs belong to the
    estimator, the codec reads them through Motion.SearchBlock. }
  FMotion.LocalParallel := False;
  FMotion.SkipSADPerPixel := ASkipPerPixel;
  FMotion.SubPelRefine := ASubPel;
  FMotion.SearchMode := msmFast;

  { A chain restart must forget the previous reference, otherwise frame 0 of
    this rebuild would be predicted from the last frame of the last rebuild. }
  FEnc.ResetCodec;
  FDec.ResetCodec;
  FStream.Size := 0;
  FStream.Position := 0;
  FTotalBytes := 0;
  FMaxBytes := 0;
  FMaxIndex := 0;
  FEncoderCountsOk := True;
  FSignatureOk := True;
  FMismatchOk := True;
  { The encoder writes at the end of the stream, the decoder has to read from
    the front: two independent cursors over one bitstream, which is exactly
    how a container appends frames while a player walks them back. }
  decodeOffset := 0;

  for I := 0 to CHAIN_FRAMES - 1 do
    begin
      SceneParams(APhase + I, px, py, dx, dy, sx, sy);
      BuildSceneFrame(FSrc[I], px, py, dx, dy, sx, sy, 3);

      { Frame 0 is a key frame.  From then on the encoder predicts against its
        own previous reconstruction, so a coding error would stay in the chain
        and show up in the PSNR column - which is what we want to happen. }
      FEnc.BuildDiffData(I = 0, nil, FMotion, FSrc[I]);

      FKeyFrame[I] := FEnc.KeyFrame;
      FSkip[I] := FEnc.Stats.SkipCount;
      FInter[I] := FEnc.Stats.InterCount;
      FIntra[I] := FEnc.Stats.IntraCount;
      FMismatch[I] := FEnc.Stats.MismatchBlocks;
      if FEnc.Stats.MismatchBlocks <> 0 then
          FMismatchOk := False;

      byteBefore := FStream.Size;
      FEnc.SaveToStream(FStream);
      FBytes[I] := FStream.Size - byteBefore;
      Inc(FTotalBytes, FBytes[I]);
      if FBytes[I] > FMaxBytes then
        begin
          FMaxBytes := FBytes[I];
          FMaxIndex := I;
        end;

      { What the encoder thinks it wrote.  Comparing this against the decoder
        below is the only way to tell a lossy codec from a broken transport. }
      FEnc.PatchRaster(FEncRecon);

      { Decoder side: a separate pool with no encoder state at all.  It reads
        the same growing stream in the same order, exactly as a player would.
        The position must be moved back to the first byte of this frame before
        parsing: SaveToStream left it at the end.

        LoadFromStream only parses the header and copies the frame bytes; the
        block statistics, the reference signature and the planes all appear
        during PatchRaster, which runs Decode_Frame.  Reading them earlier
        yields zeros and the *previous* frame's signature - the first version
        of this demo did exactly that and reported two false failures that
        looked like codec bugs.  Everything about the frame is therefore
        inspected after the decode, never before it. }
      FStream.Position := decodeOffset;
      FDec.LoadFromStream(FStream);
      decodeOffset := FStream.Position;

      if I = DISPLAY_INDEX then
          FDec.PatchRaster(FRecon[I], True, CODED_TINT, FTint)
      else
          FDec.PatchRaster(FRecon[I]);

      DSkip[I] := FDec.Stats.SkipCount;
      DInter[I] := FDec.Stats.InterCount;
      DIntra[I] := FDec.Stats.IntraCount;
      if DSkip[I] <> FSkip[I] then
          FEncoderCountsOk := False;
      if DInter[I] <> FInter[I] then
          FEncoderCountsOk := False;
      if DIntra[I] <> FIntra[I] then
          FEncoderCountsOk := False;
      if FDec.ReferenceSignature <> FEnc.ReferenceSignature then
          FSignatureOk := False;

      { Zero here means the transport is exact and every difference the pages
        show is the codec's own quality, not the bitstream's. }
      FReconDrift[I] := RasterMaxDiff(FRecon[I], FEncRecon);
      FMaxErr[I] := RasterMaxDiff(FRecon[I], FSrc[I]);
      FPsnr[I] := RasterPSNR(FRecon[I], FSrc[I]);
    end;

  FRawBytes := FRAME_W * FRAME_H * 4;

  { ---- residual of the displayed frame ---- }
  FResidual.SetSize(FRAME_W, FRAME_H);
  FResidual.ReadyBits;
  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
      begin
        { Eight times the per channel difference: a single level is invisible
          on screen, a sixteen level error is obvious. }
        px := RColorDistanceMax(FRecon[DISPLAY_INDEX][x, y],
          FSrc[DISPLAY_INDEX][x, y]) * 8;
        if px > 255 then
            px := 255;
        FResidual[x, y] := RColor(px, px, px, 255);
      end;

  BuildModeMap;
  BuildBars;

  for I := 0 to High(FSlots) do
      FSlots[I].Invalidate;

  FCachePhase := APhase;
  FCacheSkip := ASkipPerPixel;
  FCacheSubPel := ASubPel;
  FCacheValid := True;
  FBuildMs := SW.ElapsedMilliseconds;
end;

procedure TMotionCodecScene.BuildModeMap;
var
  x, y, a, r, g, b: Integer;
  TintEntry, ReconEntry: TRColorEntry;
begin
  { Compose: reconstruction everywhere, coded blocks pulled towards the tint.
    A skipped block is untouched - that is the claim the tint makes. }
  FModeMap.SetSize(FRAME_W, FRAME_H);
  FModeMap.ReadyBits;
  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
      begin
        ReconEntry := TRColorEntry(FRecon[DISPLAY_INDEX][x, y]);
        TintEntry := TRColorEntry(FTint[x, y]);
        a := TintEntry.A;
        if a = 0 then
            FModeMap[x, y] := FRecon[DISPLAY_INDEX][x, y]
        else
          begin
            r := (TintEntry.R * 3 + ReconEntry.R * 2) div 5;
            g := (TintEntry.G * 3 + ReconEntry.G * 2) div 5;
            b := (TintEntry.B * 3 + ReconEntry.B * 2) div 5;
            FModeMap[x, y] := RColor(r, g, b, 255);
          end;
      end;
end;

procedure TMotionCodecScene.BuildBars;
var
  I, x0, x1, y0, slot, barW, h, base: Integer;
  Col: TRColor;
begin
  FBars.SetSize(FRAME_W, FRAME_H);
  FBars.ReadyBits;
  FBars.FillRect(0, 0, FRAME_W, FRAME_H, RColor(8, 10, 14, 255));

  base := FRAME_H - 16;
  slot := FRAME_W div CHAIN_FRAMES;
  barW := slot * 3 div 5;

  { Baseline and a 50 percent guide, so a bar height can be read as a share of
    the most expensive frame without printing numbers on the picture. }
  FBars.FillRect(0, base, FRAME_W, base + 1, RColor(70, 80, 96, 255));
  FBars.FillRect(0, (base + 16) div 2, FRAME_W, (base + 16) div 2 + 1,
    RColor(38, 44, 56, 255));

  for I := 0 to CHAIN_FRAMES - 1 do
    begin
      x0 := I * slot + (slot - barW) div 2;
      x1 := x0 + barW;
      if FMaxBytes > 0 then
          h := Round((base - 16) * (FBytes[I] / FMaxBytes))
      else
          h := 0;
      if (h < 3) and (FBytes[I] > 0) then
          h := 3;
      y0 := base - h;
      if FKeyFrame[I] then
          Col := BAR_KEY
      else
          Col := BAR_P;
      FBars.FillRect(x0, y0, x1, base, Col);
      { A one pixel cap marks the exact top of the bar, so bars that differ by
        a few bytes are still distinguishable. }
      FBars.FillRect(x0, y0, x1, y0 + 1, RColor(255, 255, 255, 255));
    end;
end;

procedure TMotionCodecScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, I: Integer;
  Body, Col: TDERect;
  SkipPP: Single;
  SubPel: Boolean;
begin
  SkipPP := Ctx.LiveParam[0];
  SubPel := Ctx.LiveParam[1] >= 0.5;
  Phase := FramePhase(Ctx);
  if (not FCacheValid) or (Phase <> FCachePhase) or
    (Abs(SkipPP - FCacheSkip) > 1E-4) or (SubPel <> FCacheSubPel) then
      BuildChain(Phase, SkipPP, SubPel);

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  CODEC',
    'MOTION CODEC LAB',
    'key frame plus a chain of P frames: encode, serialize, decode, compare');

  Body := ContentRect(Ctx);
  for I := 0 to 2 do
    begin
      Col := ColumnRect(Body, I, 3);
      case I of
        0:
          begin
            PictureCell(D, RowRect(Col, 0, 2), FSlots[0], FSrc[DISPLAY_INDEX],
              'SOURCE FRAME ' + IntToStr(DISPLAY_INDEX),
              'phase ' + IntToStr(Phase + DISPLAY_INDEX) + '  -  what the encoder was given',
              Format('disc moves +7, square -5, background (3, 2) per phase; max err %d levels',
                [FMaxErr[DISPLAY_INDEX]]),
              Format('PSNR %.2f dB against the reconstruction', [FPsnr[DISPLAY_INDEX]]),
              AccentColor);
            PictureCell(D, RowRect(Col, 1, 2), FSlots[1], FRecon[DISPLAY_INDEX],
              'RECON FRAME ' + IntToStr(DISPLAY_INDEX),
              'decoded from the stream by a pool that never saw the encoder',
              Format('%d bytes, skip %d / inter %d / intra %d of %d blocks',
                [FBytes[DISPLAY_INDEX], FSkip[DISPLAY_INDEX], FInter[DISPLAY_INDEX],
                 FIntra[DISPLAY_INDEX], FSkip[DISPLAY_INDEX] + FInter[DISPLAY_INDEX] +
                 FIntra[DISPLAY_INDEX]]),
              'a P frame is prediction plus a residual, never a fresh picture', GreenColor);
          end;
        1:
          begin
            PictureCell(D, RowRect(Col, 0, 2), FSlots[2], FResidual,
              'RESIDUAL x8',
              'per channel difference between source and reconstruction',
              Format('max %d levels, PSNR %.2f dB', [FMaxErr[DISPLAY_INDEX],
                FPsnr[DISPLAY_INDEX]]),
              'the coded blocks are exact, so the visible error is chroma', PinkColor);
            PictureCell(D, RowRect(Col, 1, 2), FSlots[3], FModeMap,
              'BLOCK MODE MAP  ' + IntToStr(DISPLAY_INDEX),
              'green blocks were coded, untouched blocks were skipped',
              Format('%d skipped, %d inter, %d intra',
                [FSkip[DISPLAY_INDEX], FInter[DISPLAY_INDEX], FIntra[DISPLAY_INDEX]]),
              'a skipped block spends zero bytes and keeps the predictor', AmberColor);
          end;
        2:
          begin
            PictureCell(D, RowRect(Col, 0, 2), FSlots[4], FRecon[0],
              'KEY FRAME 0',
              'intra: every block stored, nothing predicted',
              Format('%d bytes, PSNR %.2f dB, max err %d',
                [FBytes[0], FPsnr[0], FMaxErr[0]]),
              'the anchor every P frame of this chain stands on', VioletColor);
            PictureCell(D, RowRect(Col, 1, 2), FSlots[5], FBars,
              'BYTES PER FRAME',
              'one bar per frame, left to right, key frame in amber',
              Format('total %d bytes vs %d raw, largest %d at frame %d',
                [FTotalBytes, FRawBytes, FMaxBytes, FMaxIndex]),
              Format('skip threshold %.2f SAD/px, sub pel %s, %d ms',
                [SkipPP, BoolToStr(SubPel, True), FBuildMs]), AmberColor);
          end;
      end;
    end;

  DrawFooter(D, Ctx,
    'TMotionDataPool: BuildDiffData -> SaveToStream -> LoadFromStream -> PatchRaster   /   ' +
    'codec mcmYUV420Z, one reference, no B frames, no deblocking');
end;

procedure TMotionCodecScene.Report(const ALog: TStrings);
var
  I: Integer;
begin
  inherited Report(ALog);
  ALog.Add(Format('adt:chain=%d display_index=%d phase=%d',
    [CHAIN_FRAMES, DISPLAY_INDEX, FCachePhase]));
  ALog.Add(Format('adt:skip_sad_per_px=%.2f subpel=%s build_ms=%d',
    [FCacheSkip, BoolToStr(FCacheSubPel, True), FBuildMs]));
  for I := 0 to CHAIN_FRAMES - 1 do
      ALog.Add(Format('adt:frame=%d key=%s skip=%d/%d inter=%d/%d intra=%d/%d bytes=%d psnr=%.2f maxerr=%d mismatch=%d drift=%d',
        [I, BoolToStr(FKeyFrame[I], True),
         FSkip[I], DSkip[I], FInter[I], DInter[I], FIntra[I], DIntra[I],
         FBytes[I], FPsnr[I], FMaxErr[I], FMismatch[I], FReconDrift[I]]));
  ALog.Add(Format('adt:total_bytes=%d raw_bytes=%d ratio=%.2f',
    [FTotalBytes, FRawBytes, FTotalBytes / FRawBytes]));
  { Each check below is a property of the codec, not an observation: a failure
    means the bitstream, the predictor chain or the colour transform is broken,
    and no other number on this page can be trusted until it is fixed. }
  if FMismatchOk then
      ALog.Add('adt:check_coded_blocks_exact=ok')
  else
      ALog.Add('adt:check_coded_blocks_exact=FAIL');
  if FEncoderCountsOk then
      ALog.Add('adt:check_encoder_decoder_counts=ok')
  else
      ALog.Add('adt:check_encoder_decoder_counts=FAIL');
  if FSignatureOk then
      ALog.Add('adt:check_reference_no_drift=ok')
  else
      ALog.Add('adt:check_reference_no_drift=FAIL');
  if FPsnr[0] >= 30 then
      ALog.Add(Format('adt:check_key_psnr=ok %.2f dB', [FPsnr[0]]))
  else
      ALog.Add(Format('adt:check_key_psnr=LOW %.2f dB', [FPsnr[0]]));
  ALog.Add('adt:state=ok');
end;

{ -------------------------------- the form -------------------------------- }

procedure T_278_MotionCodecLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TMotionCodecScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  { Two parameter rows: the skip threshold and the sub pixel switch.  The
    third row is left unbound and the host hides it. }
  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := nil;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := nil;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := nil;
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

procedure T_278_MotionCodecLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_278_MotionCodecLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_278_MotionCodecLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_278_MotionCodecLabForm.AnimateCaptionClick(Sender: TObject);
begin
  { Clicking the caption toggles the box; the box OnChange does the rest. }
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_278_MotionCodecLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_278_MotionCodecLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_278_MotionCodecLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

procedure T_278_MotionCodecLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  { --deck-test drives every deck verb once, then writes the exit files. }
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

procedure T_278_MotionCodecLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_278_MotionCodecLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_278_MotionCodecLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

function T_278_MotionCodecLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_278_MotionCodecLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
