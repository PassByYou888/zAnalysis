{
  Z.JLS.Lossy - compatibility unit for the near-lossless part of the codec.

  The 2017 port implemented near-lossless coding in a separate unit.  Since the
  near-lossless path only differs by the NEAR parameter of the very same scan
  codec (quantization of the prediction error plus the reconstruction of the
  sample), the implementation now lives entirely in Z.JLS.Lossless.

  This unit is kept so that existing "uses Z.JLS.Lossy" clauses keep compiling.
  TJLSLossy is the unified scan codec; configure it through
  TJlsScanParams.NearLossless.
}
unit Z.JLS.Lossy;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.JLS.Global, Z.JLS.Lossless;

type
  { Alias of the unified scan codec; set NearLossless > 0 for near-lossless. }
  TJLSLossy = TJLSScanCodec;
  PJLSLossy = ^TJLSLossy;

implementation

end.
