unit _632_CvTool_DerivModesPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  This page closes the three API faces that had no card of their own: the
  exported derivative kernels (CVTOOLDerivKernels at ksize 3/5/7 plus Scharr),
  the five fixed threshold modes of ThresholdPlane, and UndistortPoints
  inverting the Brown-Conrady model by fixed point iteration. }


{
  Ported from S:\CVTool_Demo\_632_CvTool_DerivModes\CV632Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Deriv,
  Z.MemoryRaster.CVTOOL.Threshold,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Homography,
  Z.MemoryRaster.CVTOOL.Calib3D;

type
  TCV632Page = class(TCVPage)
  private
    { The cards are built by standalone helpers, so the two live values sit at
      unit level and the page fields only mirror them for the report. }
    FThresh: Integer;
    FK1: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values the four helper procedures read. }
  G632Thresh: Integer;
  G632K1: Double;

constructor TCV632Page.Create;
begin
  inherited Create('_632_CvTool_DerivModes',
    'Derivative kernels, threshold modes, undistortion',
    'The exported derivative kernels and what their aperture does to an edge, ' +
    'the five fixed threshold modes drawn as transfer curves, and undistortPoints ' +
    'inverting the distortion model by fixed point iteration.');
  FThresh := 120;
  FK1 := -0.6;
  G632Thresh := 120;
  G632K1 := -0.6;
end;

{ ---- drawing helpers --------------------------------------------------- }

procedure BlankRaster(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Border(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

{ A single pixel line. Kernel bars and response profiles are written pixel by
  pixel so every sample lands on an exact column; the pen would round twice. }
procedure PutLine(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  DX, DY, SX, SY, E, E2, X, Y: Integer;
begin
  DX := Abs(X2 - X1);
  DY := Abs(Y2 - Y1);
  if X1 < X2 then SX := 1 else SX := -1;
  if Y1 < Y2 then SY := 1 else SY := -1;
  E := DX - DY;
  X := X1;
  Y := Y1;
  while True do
    begin
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
      if (X = X2) and (Y = Y2) then
          Break;
      E2 := 2 * E;
      if E2 > -DY then
        begin
          Dec(E, DY);
          Inc(X, SX);
        end;
      if E2 < DX then
        begin
          Inc(E, DX);
          Inc(Y, SY);
        end;
    end;
end;

procedure PutRect(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  X, Y, Tmp: Integer;
begin
  if X2 < X1 then
    begin
      Tmp := X1; X1 := X2; X2 := Tmp;
    end;
  if Y2 < Y1 then
    begin
      Tmp := Y1; Y1 := Y2; Y2 := Tmp;
    end;
  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
end;

{ Horizontal ramp 0..255: every fixed threshold mode is a pure function of one
  byte, so a ramp displays the whole transfer curve without needing an image. }
function RampPlane(const W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Result.Pixel[X, Y] := Byte(Round(X * 255 / (W - 1)));
end;

function StepPlane(const W, H, EdgeX, Lo, Hi: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if X < EdgeX then
          Result.Pixel[X, Y] := Byte(Lo)
      else
          Result.Pixel[X, Y] := Byte(Hi);
end;

{ Samples X1..X2 of one row into a box, normalised to the row's own peak. }
procedure PlotRow(const Dst: TMRaster; const Src: TRasterPlane8; const Row: Integer;
  const X1, X2, BX, BY, BW, BH: Integer; const Color: TRColor);
var
  X, V, PX, PY, Base, VMax, PrevPX: Integer;
begin
  VMax := 1;
  for X := X1 to X2 do
    if Src.Pixel[X, Row] > VMax then
        VMax := Src.Pixel[X, Row];
  Base := BY + BH - 1;
  PrevPX := BX;
  for X := X1 to X2 do
    begin
      V := Src.Pixel[X, Row];
      PX := BX + Round((X - X1) * (BW - 1) / Max(1, X2 - X1));
      PY := Base - Round(V * (BH - 1) / VMax);
      { Filling from the previous column keeps the area continuous: at a non
        integer stretch factor rounding alone leaves one pixel holes. }
      PutRect(Dst, PrevPX, PY, PX, Base, Color);
      PrevPX := PX + 1;
    end;
end;

{ Same profile, read from the 32 bit label map: the raw derivative is kept
  intact, so a wide aperture can show its true height instead of a clipped one. }
procedure PlotLabelRow(const Dst: TMRaster; const Src: TCVTOOLLabelMap; const Row: Integer;
  const X1, X2, BX, BY, BW, BH: Integer; const Color: TRColor);
var
  X, V, PX, PY, Base, VMax, PrevPX: Integer;
begin
  VMax := 1;
  for X := X1 to X2 do
    if Abs(Src.Labels[X, Row]) > VMax then
        VMax := Abs(Src.Labels[X, Row]);
  Base := BY + BH - 1;
  PrevPX := BX;
  for X := X1 to X2 do
    begin
      V := Abs(Src.Labels[X, Row]);
      PX := BX + Round((X - X1) * (BW - 1) / Max(1, X2 - X1));
      PY := Base - Round(V * (BH - 1) / VMax);
      PutRect(Dst, PrevPX, PY, PX, Base, Color);
      PrevPX := PX + 1;
    end;
end;

{ Stretch a plane into a box by nearest sampling and frame it with a border. }
procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

function ModeName(const Mode: TCVTOOLThresholdType): string;begin
  case Mode of
    ttBinary: Result := 'binary';
    ttBinaryInv: Result := 'binary inv';
    ttTrunc: Result := 'trunc';
    ttToZero: Result := 'to zero';
  else
    Result := 'to zero inv';
  end;
end;

{ ---- card 1: exported derivative kernels ------------------------------- }

procedure DrawKernelStrip(const Dst: TMRaster; const Y: Integer; const Label_: string;
  const K: TCVTOOLKernel; const Color: TRColor);
var
  I, CX, ZeroY, MaxAbs, Top, Bottom: Integer;
  Txt: string;
begin
  Dst.DrawText(Label_, 8, Y - 6, 12, CvInk);
  ZeroY := Y + 20;
  MaxAbs := 1;
  for I := 0 to High(K) do
    if Abs(K[I]) > MaxAbs then
        MaxAbs := Abs(K[I]);
  PutLine(Dst, 66, ZeroY, 212, ZeroY, CvGrid);
  Txt := '';
  for I := 0 to High(K) do
    begin
      CX := 68 + I * 20;
      if K[I] > 0 then
        begin
          Top := ZeroY - Round(K[I] * 18 / MaxAbs);
          Bottom := ZeroY - 1;
          PutRect(Dst, CX, Top, CX + 12, Bottom, Color);
        end
      else if K[I] < 0 then
        begin
          Top := ZeroY + 1;
          Bottom := ZeroY + Round(-K[I] * 18 / MaxAbs);
          PutRect(Dst, CX, Top, CX + 12, Bottom, Color);
        end
      else
        PutRect(Dst, CX, ZeroY - 1, CX + 12, ZeroY + 1, CvDim);
      Txt := Txt + IntToStr(K[I]) + ' ';
    end;
  Dst.DrawText(Txt, 222, ZeroY - 6, 9, CvDim);
end;

procedure TCV632Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'THRESH') then
    begin
      FThresh := EnsureRange(StrToIntDef(V, 120), 5, 250);
      G632Thresh := FThresh;
    end
  else if SameText(Name, 'K1') then
    begin
      FK1 := EnsureRange(StrToFloatDef(V, -0.6), -0.9, 0.4);
      G632K1 := FK1;
    end;
end;

procedure BuildKernelCard(const Page: TCVPage; const Patch: TMRaster);
var
  KX, KY: TCVTOOLKernel;
  I, S3, S5, S7, SS: Integer;
  Txt: string;
begin
  BlankRaster(Patch);
  Txt := '';
  CVTOOLDerivKernels(1, 0, 3, KX, KY);
  S3 := 0;
  for I := 0 to High(KX) do
    begin
      S3 := S3 + KX[I];
      Txt := Txt + ' ' + IntToStr(KX[I]);
    end;
  DrawKernelStrip(Patch, 12, 'k3', KX, CvAccentCyan);
  CVTOOLDerivKernels(1, 0, 5, KX, KY);
  S5 := 0;
  for I := 0 to High(KX) do
      S5 := S5 + KX[I];
  DrawKernelStrip(Patch, 50, 'k5', KX, CvAccentBlue);
  CVTOOLDerivKernels(1, 0, 7, KX, KY);
  S7 := 0;
  for I := 0 to High(KX) do
      S7 := S7 + KX[I];
  DrawKernelStrip(Patch, 88, 'k7', KX, CvAccentViolet);
  CVTOOLDerivKernels(1, 0, 0, KX, KY);
  SS := 0;
  for I := 0 to High(KX) do
      SS := SS + KX[I];
  DrawKernelStrip(Patch, 126, 'scharr', KX, CvAccentLime);
  Patch.DrawText('sum / kernel  ' + IntToStr(S3) + '  ' + IntToStr(S5) + '  ' +
    IntToStr(S7) + '  ' + IntToStr(SS), 66, 156, 10, CvDim);
  Page.AddMetric('KERNEL_K3', Txt);
  Page.AddMetric('KERNEL_SUM_3_5_7_SCHARR', IntToStr(S3) + '/' + IntToStr(S5) +
    '/' + IntToStr(S7) + '/' + IntToStr(SS));
  Page.AddCard('The kernels are integer pairs, and they are exported',
    'Every derivative kernel sums to zero: it measures change.',
    'k3..k7 + scharr', Patch, CvAccentCyan);
end;

{ ---- card 2: aperture against a step edge ------------------------------ }

procedure BuildApertureCard(const Page: TCVPage; const Patch: TMRaster);
var
  Step: TRasterPlane8;
  L3, L5, L7: TCVTOOLLabelMap;
  I, X, V, Peak, Support, SumX, Row: Integer;
  SumW: Double;
  Img: TCVTOOLLabelMap;
begin
  { A step of ten grey levels rather than sixty: the 32 bit response of a k7
    Sobel reaches 64 * 10, so nothing has to be clamped for the plot. }
  Step := StepPlane(400, 300, 200, 120, 130);
  L3 := nil; L5 := nil; L7 := nil;
  try
    L3 := SobelPlane(Step, 1, 0, 3, 1, 0, bmReflect101);
    L5 := SobelPlane(Step, 1, 0, 5, 1, 0, bmReflect101);
    L7 := SobelPlane(Step, 1, 0, 7, 1, 0, bmReflect101);
    BlankRaster(Patch);
    PlotLabelRow(Patch, L3, 150, 175, 225, 8, 8, 156, 36, CvAccentCyan);
    PlotLabelRow(Patch, L5, 150, 175, 225, 172, 8, 156, 36, CvAccentBlue);
    PlotLabelRow(Patch, L7, 150, 175, 225, 8, 96, 320, 36, CvAccentViolet);
    PutLine(Patch, 86, 6, 86, 46, CvGrid);
    PutLine(Patch, 250, 6, 250, 46, CvGrid);
    PutLine(Patch, 168, 94, 168, 134, CvGrid);
    Patch.DrawText('k3', 8, 2, 11, CvMuted);
    Patch.DrawText('k5', 172, 2, 11, CvMuted);
    Patch.DrawText('k7', 8, 90, 11, CvMuted);
    Patch.DrawText('window x=175..225, edge at 200', 8, 136, 9, CvDim);

    { Two numbers per aperture: how wide the answer is, and where its centre of
      mass sits. A symmetric kernel keeps the centroid on the edge at 200. }
    for I := 0 to 2 do
      begin
        case I of
          0: Img := L3;
          1: Img := L5;
        else
          Img := L7;
        end;
        Row := 150;
        Peak := 0;
        for X := 175 to 225 do
          if Abs(Img.Labels[X, Row]) > Peak then
              Peak := Abs(Img.Labels[X, Row]);
        Support := 0;
        SumW := 0;
        SumX := 0;
        for X := 175 to 225 do
          begin
            V := Abs(Img.Labels[X, Row]);
            if V <> 0 then
                Inc(Support);
            SumW := SumW + V;
            SumX := SumX + X * V;
          end;
        if SumW > 0 then
            Page.AddMetric('CENTROID_K' + IntToStr(3 + 2 * I), CvFmtFloat(SumX / SumW, 2))
        else
            Page.AddMetric('CENTROID_K' + IntToStr(3 + 2 * I), '0');
        Page.AddMetric('SUPPORT_K' + IntToStr(3 + 2 * I), IntToStr(Support));
        Page.AddMetric('PEAK_K' + IntToStr(3 + 2 * I), IntToStr(Peak));
      end;
    Page.AddCard('A wider aperture answers over more pixels',
      'Support 2/4/6 for k3/k5/k7; centroid stays on the edge.',
      'centroid 199.5', Patch, CvAccentViolet);
  finally
    if L7 <> nil then L7.Free;
    if L5 <> nil then L5.Free;
    if L3 <> nil then L3.Free;
    Step.Free;
  end;
end;
{ ---- card 3: signed response and the abs clamp ------------------------- }

procedure BuildResponseCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster);
var
  A, Abs3: TRasterPlane8;
  Signed, SignedScaled: TCVTOOLLabelMap;
  X, Y, V, Neg, Clipped, Total, MinV, MaxV, Bin, Diff: Integer;
  Bins: array[0..25] of Integer;
  BX, BY, BW, BH, Base, H, MaxBin, ZeroX: Integer;
  Col: TRColor;
begin
  A := TRasterPlane8.Create;
  Abs3 := nil;
  Signed := nil;
  SignedScaled := nil;
  try
    A.BuildFromRaster(Lena, gmAverage);
    Signed := SobelPlane(A, 1, 0, 3, 1, 0, bmReflect101);
    SignedScaled := SobelPlane(A, 1, 0, 3, 2, 0, bmReflect101);
    Abs3 := SobelAbsPlane(A, 1, 0, 3, 1, 0, bmReflect101);

    Neg := 0;
    Clipped := 0;
    Total := 0;
    MinV := 100000;
    MaxV := -100000;
    for Y := 0 to Signed.Height - 1 do
      for X := 0 to Signed.Width - 1 do
        begin
          V := Signed.Labels[X, Y];
          Inc(Total);
          if V < 0 then
              Inc(Neg);
          if V < MinV then MinV := V;
          if V > MaxV then MaxV := V;
          if Abs(V) > 255 then
              Inc(Clipped);
        end;
    Page.AddMetric('SOBEL_NEG_PCT', CvFmtFloat(Neg * 100 / Total, 1));
    Page.AddMetric('SOBEL_RANGE', IntToStr(MinV) + '..' + IntToStr(MaxV));
    Page.AddMetric('ABS_WOULD_CLIP_PCT', CvFmtFloat(Clipped * 100 / Total, 1));

    { Scale is an integer multiply on the 32 bit response, so doubling it has
      to double every sample; a resampling step could never pass this. }
    Diff := 0;
    for Y := 0 to Signed.Height - 1 do
      for X := 0 to Signed.Width - 1 do
        if SignedScaled.Labels[X, Y] <> 2 * Signed.Labels[X, Y] then
            Inc(Diff);
    Page.AddMetric('SCALE2_MISMATCH', IntToStr(Diff));

    BlankRaster(Patch);
    for Y := 0 to 159 do
      for X := 0 to 159 do
          Patch.Pixel[4 + X, 6 + Y] := RColor(Abs3.Pixel[X * 3, Y * 3],
            Abs3.Pixel[X * 3, Y * 3], Abs3.Pixel[X * 3, Y * 3]);
    Border(Patch, 4, 6, 160, 160);

    for X := 0 to 25 do
        Bins[X] := 0;
    for Y := 0 to Signed.Height - 1 do
      for X := 0 to Signed.Width - 1 do
        begin
          Bin := (Signed.Labels[X, Y] + 260) div 30;
          if Bin < 0 then Bin := 0;
          if Bin > 25 then Bin := 25;
          Inc(Bins[Bin]);
        end;
    BX := 172;
    BY := 14;
    BW := 160;
    BH := 96;
    Base := BY + BH;
    MaxBin := 1;
    for X := 0 to 25 do
      if Bins[X] > MaxBin then
          MaxBin := Bins[X];
    for X := 0 to 25 do
      begin
        H := Round(Bins[X] * (BH - 1) / MaxBin);
        if (X * 30 - 260) < 0 then
            Col := CvAccentRose
        else
            Col := CvAccentBlue;
        PutRect(Patch, BX + X * 6, Base - H, BX + X * 6 + 5, Base, Col);
      end;
    ZeroX := BX + Round(260 * 6 / 30);
    PutLine(Patch, ZeroX, BY - 2, ZeroX, Base, CvGrid);
    Patch.DrawText('bins of 30, -260..+490', BX, 4, 9, CvDim);
    Patch.DrawText('negative', BX, Base + 6, 10, CvAccentRose);
    Patch.DrawText('positive', BX + 92, Base + 6, 10, CvAccentBlue);
    Page.AddCard('A signed response, then the usual abs clamp',
      'Signed in 32 bits; the abs conversion saturates at 255.',
      IntToStr(Neg * 100 div Max(Total, 1)) + '% negative', Patch, CvAccentBlue);
  finally
    if SignedScaled <> nil then SignedScaled.Free;
    if Signed <> nil then Signed.Free;
    if Abs3 <> nil then Abs3.Free;
    A.Free;
  end;
end;

{ ---- card 4: the five fixed threshold modes ---------------------------- }

procedure BuildModesCard(const Page: TCVPage; const Patch: TMRaster);
var
  Ramp, OutP: TRasterPlane8;
  K, X, V, White, NonZero, Peak: Integer;
  Mode: TCVTOOLThresholdType;
begin
  Ramp := RampPlane(256, 6);
  try
    BlankRaster(Patch);
    for K := 0 to 4 do
      begin
        Mode := TCVTOOLThresholdType(K);
        OutP := ThresholdPlane(Ramp, G632Thresh, 255, Mode);
        try
          PlotRow(Patch, OutP, 2, 0, 255, 6, 4 + K * 33, 234, 26, CvAccentGreen);
          Patch.DrawText(ModeName(Mode), 248, 12 + K * 33, 9, CvMuted);
          White := 0;
          NonZero := 0;
          Peak := 0;
          for X := 0 to 255 do
            begin
              V := OutP.Pixel[X, 2];
              if V = 255 then
                  Inc(White);
              if V <> 0 then
                  Inc(NonZero);
              if V > Peak then
                  Peak := V;
            end;
          case Mode of
            ttBinary: Page.AddMetric('BIN_WHITE', IntToStr(White));
            ttBinaryInv: Page.AddMetric('BININV_WHITE', IntToStr(White));
            ttTrunc: Page.AddMetric('TRUNC_PEAK', IntToStr(Peak));
            ttToZero: Page.AddMetric('TOZERO_NONZERO', IntToStr(NonZero));
            ttToZeroInv: Page.AddMetric('TOZEROINV_NONZERO', IntToStr(NonZero));
          end;
        finally
          OutP.Free;
        end;
      end;
    Page.AddCard('Five fixed modes, five transfer curves',
      'Thresh ' + IntToStr(G632Thresh) + ' on a 0..255 ramp: five different shapes.',
      'binary .. tozero inv', Patch, CvAccentGreen);
    Page.AddCardParam(Page.CardCount - 1, 'THRESH', IntToStr(G632Thresh));
  finally
    Ramp.Free;
  end;
end;

{ ---- card 5: threshold families on one frame --------------------------- }

procedure BuildFamiliesCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster);
var
  A, OtsuP, AutoP, Fixed128, MeanP, GaussP: TRasterPlane8;
  BinMean, BinGauss: TMorphologyBinaryzation;
  Lv, X, Y, Diff, Total: Integer;
begin
  A := TRasterPlane8.Create;
  OtsuP := nil; AutoP := nil; Fixed128 := nil; MeanP := nil; GaussP := nil;
  BinMean := nil; BinGauss := nil;
  try
    A.BuildFromRaster(Lena, gmAverage);
    Lv := OtsuThresholdPlane(A);
    OtsuP := ThresholdPlane(A, Byte(Lv), 255, ttBinary);
    AutoP := ThresholdAutoPlane(A, Lv, atOtsu);
    Fixed128 := ThresholdPlane(A, 128, 255, ttBinary);
    BinMean := AdaptiveThresholdRaster(Lena, amMeanC, 31, 8);
    BinGauss := AdaptiveThresholdRaster(Lena, amGaussianC, 31, 8);
    MeanP := TRasterPlane8.Create;
    MeanP.BuildFromBinaryzation(BinMean);
    GaussP := TRasterPlane8.Create;
    GaussP.BuildFromBinaryzation(BinGauss);

    Diff := 0;
    Total := 0;
    for Y := 0 to A.Height - 1 do
      for X := 0 to A.Width - 1 do
        begin
          Inc(Total);
          if OtsuP.Pixel[X, Y] <> AutoP.Pixel[X, Y] then
              Inc(Diff);
        end;
    Page.AddMetric('OTSU_VS_AUTO_MISMATCH', IntToStr(Diff));
    Diff := 0;
    for Y := 0 to A.Height - 1 do
      for X := 0 to A.Width - 1 do
        if OtsuP.Pixel[X, Y] <> Fixed128.Pixel[X, Y] then
            Inc(Diff);
    Page.AddMetric('FIXED128_MISMATCH_PCT', CvFmtFloat(Diff * 100 / Total, 1));
    Diff := 0;
    for Y := 0 to MeanP.Height - 1 do
      for X := 0 to MeanP.Width - 1 do
        if MeanP.Pixel[X, Y] <> GaussP.Pixel[X, Y] then
            Inc(Diff);
    Page.AddMetric('ADAPT_MEAN_VS_GAUSS_PCT',
      CvFmtFloat(Diff * 100 / (MeanP.Width * MeanP.Height), 1));

    BlankRaster(Patch);
    BlitPlane(Patch, OtsuP, 4, 4, 160, 160);
    BlitPlane(Patch, Fixed128, 172, 4, 160, 160);
    BlitPlane(Patch, MeanP, 4, 172, 160, 160);
    BlitPlane(Patch, GaussP, 172, 172, 160, 160);
    Page.AddCard('Same frame, four levels of ambition',
      'TL otsu, TR fixed 128, bottom the two adaptive kernels.',
      'otsu ' + IntToStr(Lv), Patch, CvAccentCyan);
  finally
    if BinGauss <> nil then BinGauss.Free;
    if BinMean <> nil then BinMean.Free;
    if GaussP <> nil then GaussP.Free;
    if MeanP <> nil then MeanP.Free;
    if Fixed128 <> nil then Fixed128.Free;
    if AutoP <> nil then AutoP.Free;
    if OtsuP <> nil then OtsuP.Free;
    A.Free;
  end;
end;

{ ---- card 6: undo the distortion --------------------------------------- }

procedure BuildUndistortCard(const Page: TCVPage; const Patch: TMRaster);
var
  K: TCVTOOLPerspectiveMatrix;
  Dist: TCVTOOLDistortion;
  Obj: TCVTOOLPoint3DArray;
  Ideal, ImagePts, Undist: TCVTOOLPoint2FArray;
  Rvec, Tvec: TCVTOOLPoint3D;
  I, Row, Col, BX, Base, H, Log: Integer;
  PX, PY, QX, QY, EX, EY, Err, MaxErr, S: Double;
  ErrBar: array[0..7] of Double;
  ItList: array[0..7] of Integer;
  MaxBar: Double;
begin
  Dist := CVTOOLZeroDistortion;
  Dist.K1 := G632K1;
  Dist.K2 := 0.15;
  Dist.P1 := 0.002;
  Dist.P2 := -0.001;
  K.M11 := 520; K.M12 := 0; K.M13 := 200;
  K.M21 := 0; K.M22 := 520; K.M23 := 150;
  K.M31 := 0; K.M32 := 0; K.M33 := 1;
  Rvec.X := 0; Rvec.Y := 0; Rvec.Z := 0;
  Tvec.X := 0; Tvec.Y := 0; Tvec.Z := 0;

  { A 5x5 grid on the Z=1 plane, and the normalised coordinates it must come
    back to. Comparing against the projected grid instead would only prove the
    round trip is self consistent, not that it inverts the model. }
  SetLength(Obj, 25);
  SetLength(Ideal, 25);
  for Row := 0 to 4 do
    for Col := 0 to 4 do
      begin
        Obj[Row * 5 + Col].X := (Col - 2) * 0.12;
        Obj[Row * 5 + Col].Y := (Row - 2) * 0.12;
        Obj[Row * 5 + Col].Z := 1;
        Ideal[Row * 5 + Col].X := Obj[Row * 5 + Col].X;
        Ideal[Row * 5 + Col].Y := Obj[Row * 5 + Col].Y;
      end;
  ImagePts := ProjectPoints(Obj, Rvec, Tvec, K, Dist);

  ItList[0] := 1; ItList[1] := 2; ItList[2] := 3; ItList[3] := 4;
  ItList[4] := 6; ItList[5] := 8; ItList[6] := 12; ItList[7] := 16;
  for I := 0 to 7 do
    begin
      UndistortPoints(ImagePts, Undist, K, Dist, ItList[I]);
      MaxErr := 0;
      for Log := 0 to High(Undist) do
        begin
          EX := (Undist[Log].X - Ideal[Log].X) * K.M11;
          EY := (Undist[Log].Y - Ideal[Log].Y) * K.M22;
          Err := Sqrt(EX * EX + EY * EY);
          if Err > MaxErr then
              MaxErr := Err;
        end;
      ErrBar[I] := MaxErr;
    end;
  Page.AddMetric('UNDIST_ERR_1_PX', CvFmtFloat(ErrBar[0], 3));
  Page.AddMetric('UNDIST_ERR_8_PX', CvFmtFloat(ErrBar[5], 3));
  Page.AddMetric('UNDIST_ERR_16_PX', CvFmtFloat(ErrBar[7], 4));
  Page.AddMetric('UNDIST_ERR_IMPROVES', BoolToStr(ErrBar[7] <= ErrBar[0], True));

  BlankRaster(Patch);
  { Sensor space 400x300 mapped at 0.4 into the left panel: rose dots are the
    projected grid, cyan crosses are the grid the inverse must recover. }
  for I := 0 to High(ImagePts) do
    begin
      PX := 4 + ImagePts[I].X * 0.4;
      PY := 24 + ImagePts[I].Y * 0.4;
      PutRect(Patch, Round(PX) - 1, Round(PY) - 1, Round(PX) + 1, Round(PY) + 1,
        CvAccentRose);
      QX := 4 + (K.M11 * Ideal[I].X + K.M13) * 0.4;
      QY := 24 + (K.M22 * Ideal[I].Y + K.M23) * 0.4;
      PutLine(Patch, Round(QX) - 3, Round(QY), Round(QX) + 3, Round(QY), CvAccentCyan);
      PutLine(Patch, Round(QX), Round(QY) - 3, Round(QX), Round(QY) + 3, CvAccentCyan);
    end;
  Border(Patch, 4, 24, 160, 120);
  Patch.DrawText('rose distorted, cyan ideal', 8, 148, 9, CvDim);

  { Right panel: worst error against the pass count, log scaled because the
    first pass already lands three orders of magnitude below a pixel. }
  BX := 176;
  H := 112;
  Base := 24 + 120;
  MaxBar := 1E-6;
  for I := 0 to 7 do
    if ErrBar[I] > MaxBar then
        MaxBar := ErrBar[I];
  for I := 0 to 7 do
    begin
      Err := ErrBar[I];
      if Err < 1E-6 then
          Err := 1E-6;
      S := Ln(Err / 1E-6) / Ln(MaxBar / 1E-6);
      if S < 0 then S := 0;
      PutRect(Patch, BX + I * 18, Base - Round(S * H) - 1, BX + I * 18 + 12, Base - 1,
        CvAccentLime);
    end;
  Border(Patch, BX - 4, 24, 156, 120);
  PutLine(Patch, BX - 4, Base, BX + 151, Base, CvGrid);
  Patch.DrawText('1 2 3 4 6 8 12 16 passes', BX, Base + 4, 9, CvMuted);
  Page.AddCard('Undistort inverts the model, not the picture',
    'Grid recovered: ' + CvFmtFloat(ErrBar[0], 3) + ' px at 1 pass, ' + CvFmtFloat(ErrBar[7], 4) + ' at 16.',
    CvFmtFloat(ErrBar[7], 3) + ' px at 16', Patch, CvAccentRose);
  Page.AddCardParam(Page.CardCount - 1, 'K1', CvFmtFloat(G632K1, 2));
end;

{ ---- page -------------------------------------------------------------- }

procedure TCV632Page.Build;
var
  Patch: TMRaster;
  Lena: TMRaster;
begin
  Lena := CvLoadImage('cvtool_lena.png');
  try
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildKernelCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildApertureCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildResponseCard(Self, Lena, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildModesCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 336);
    BuildFamiliesCard(Self, Lena, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildUndistortCard(Self, Patch);

    AddNote('A derivative kernel sums to zero because it measures change, not level; ' +
      'a wider aperture answers over more pixels, and that is a property, not a defect.');
    AddNote('The five fixed modes share one comparison, src > thresh, so they differ ' +
      'only in what they write for the values that fail it.');
    AddNote('UndistortPoints returns normalised coordinates: the error is only pixels ' +
      'after multiplying by the focal length.');
  finally
    Lena.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV632Page.Create;
end;

end.
