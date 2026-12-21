program _275_KMeansPaletteLab;

{
  K-MEANS PALETTE LAB  (demo 275)
  ==============================

  WHAT THIS DEMO DOES
  -------------------
  Quantises one 160 x 160 test image to a palette of k colours where the
  palette is computed, not chosen:

    KMeansCluster   k-means++ seeding plus Lloyd iterations over RGB triples
                    sampled on a 2:1 grid, with a live restart count
    KArray          centres transposed per channel, KArray[channel][cluster]
    kIndex          the sample assignment produced by the clustering

  Every pixel of the full image is then mapped to the nearest centre, and the
  damage is measured rather than described: MSE per channel, PSNR, bits per
  pixel, and a histogram of the maximum channel error per pixel. Pixel assignment runs through a 32 x 32 x 32 nearest-centre lookup, so a palette change costs tens of milliseconds, not seconds.

  SOURCE IMAGE
  ------------
  A smooth two-axis gradient, three hard edged discs, one bright horizontal
  bar, and a noise floor of +-5 levels. Gradients expose banding after
  quantisation, hard edges expose colour bleeding, and the noise keeps MSE
  away from zero, so PSNR comparisons are meaningful.

  PANELS
  ------
  SOURCE IMAGE
    The 24 bit raster that becomes the clustering input and the reference for
    every error number on the page.

  QUANTISED IMAGE
    The same pixels after nearest-centre replacement, drawn from a raster
    built in the same pass that measured the error. The bpp line compares the
    palette cost with 24 bit per pixel.

  PALETTE AND COST
    Up to sixteen swatches, sorted by pixel share, each labelled with its hex
    value and percentage. Below: PSNR, MSE, bits per pixel, rebuild time,
    clustering status, and the error histogram in eight 8 level bins (last bin 56+).

  READINGS
  ---------
    k                 2..16 live
    restarts          1..4 live
    status            1 = success, -3 = degenerate input, -1 = bad parameters
    MSE               mean squared error over all three channels
    PSNR              10 * log10(255^2 / MSE)
    bits per pixel    log2(k), the entropy cost of an index into the palette
    build time        milliseconds spent sampling, clustering and quantising

  TRY THIS
  ---------
    * k = 2: the gradient collapses into two bands and PSNR drops hard.
    * k = 16: gradients are smooth again but the three discs may share
      centres with the background, depending on how the restarts landed.
    * Restarts 1 vs 4 at the same k: watch PSNR improve when k-means++ is
      allowed to try again. This is the cheapest way to see why restarts
      exist.

  NOTE ON REPEATABILITY
  ---------------------
  KMeansCluster seeds its centres from the process random generator, so two
  runs of the exe can produce slightly different palettes at the same k. The
  numbers on screen always describe the palette actually drawn, and inside
  one run the result is cached until k or restarts changes.

  SOURCE
  ------
  Z.Learn.KM: KMeansCluster, KArray, kIndex.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _275_KMeansPaletteLabFrm in '_275_KMeansPaletteLabFrm.pas' {_275_KMeansPaletteLabForm};

{ True when the caller asked for an unattended run.  FMX defers the real form
  creation until the message loop starts, so automation cannot rely on OnCreate
  having fired: it must force creation first. }
function HasAutomationArg: Boolean;
var
  I: Integer;
  S: string;
begin
  Result := False;
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      if SameText(S, '--auto') or S.StartsWith('--ui-shot') then
          Exit(True);
    end;
end;

begin
  Application.Initialize;
  Application.CreateForm(T_275_KMeansPaletteLabForm, _275_KMeansPaletteLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _275_KMeansPaletteLabForm.RunAutomation then
        begin
          Halt(_275_KMeansPaletteLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_275_KMeansPaletteLabForm.ExitCode);
end.
