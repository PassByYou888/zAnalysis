{******************************************************************************}
{                                                                              }
{  Z.MemoryRaster.WEBP                                                        }
{                                                                              }
{  Pure Pascal WebP (RIFF/WEBP) raster codec for the Z.MemoryRaster family.     }
{                                                                              }
{  Decoding                                                                     }
{    * RIFF/WEBP container: 'VP8 ' (lossy), 'VP8L' (lossless), 'VP8X' with       }
{      'ALPH' (lossy + alpha), animated containers with all ANMF frames.        }
{    * Bit exact VP8 key frame reconstruction (boolean decoder, intra          }
{      prediction, inverse transforms, loop filter) matching libwebp/ffmpeg.   }
{    * Full VP8L lossless reconstruction (all four transforms, meta Huffman,    }
{      colour cache, LZ77 back references).                                    }
{    * ALPH chunk: raw and lossless payloads with all four unfilter modes.      }
{    * Animation: every frame is composited onto the canvas honouring the       }
{      frame offsets, the blend mode and the disposal mode, and comes back as   }
{      a finished canvas (WebP_Decode_Animation).                               }
{                                                                              }
{  Encoding                                                                     }
{    * VP8L lossless with LZ77 back references plus a per-image predictor       }
{      transform.  Gradients reach libwebp-like sizes; flat and repetitive      }
{      content often beats it.  An alpha channel is carried inline.             }
{    * VP8 lossy at quality 0..100 (simple profile: no segmentation, one        }
{      partition, no skip bit, no RD/trellis); an alpha channel travels as an   }
{      uncompressed ALPH chunk (VP8X + ALPH + VP8).                             }
{    * Animation writer: one full canvas VP8L frame per entry, global loop      }
{      count (WebP_Encode_Animation).                                           }
{                                                                              }
{  Every decoder routine was derived from the published WebP bitstream format   }
{  and cross checked against the libwebp reference sources that ship with the   }
{  OpenCV third party tree, so that the produced pixels are identical to the    }
{  reference implementation.                                                    }
{                                                                              }
{  No external DLL, no C object files: the unit is self contained.              }
{                                                                              }
{******************************************************************************}

unit Z.MemoryRaster.WEBP;

{ Every Render library unit carries the same header above 'interface': it
  selects Delphi mode for fpc and lets Z.Define.inc set the switches the whole
  library is written against.  The include is relative on purpose, so the
  folder keeps building after it is copied elsewhere. }
{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes,
  Z.Core, Z.MemoryRaster;

type
  { Container level description of a WebP file. }
  TWebP_Kind = (wkUnknow, wkLossy, wkLossless, wkAnimation);

  TWebP_Info = record
    Width, Height: Integer;   { Canvas size, as declared by the container. }
    HasAlpha: Boolean;
    Kind: TWebP_Kind;
    FrameCount: Integer;      { 1 for still images, >1 for animations. }
  end;

  { Canonical pixel pointer of this codec: 32 bit BGRA, identical to TRColor. }
  PWebPColor = ^TRColor;

  { One frame to be encoded. Every frame covers the whole canvas and replaces
    the previous picture, which is what every decoder renders identically. }
  TWebP_Anim_Frame = record
    Pixels: PWebPColor;
    Duration: Integer;        { display time in milliseconds }
  end;

  { One decoded animation frame. Pixels is the fully composited canvas, so a
    consumer never has to replay disposal or blending. }
  TWebP_AnimationFrame = record
    Duration: Integer;        { display time in milliseconds, 0 when unknown }
    HasAlpha: Boolean;
    Pixels: PWebPColor;       { canvas pixels, owned by the frames array }
  end;

  TWebP_AnimationFrames = array of TWebP_AnimationFrame;

{ Cheap signature test: 'RIFF' + size + 'WEBP'. The stream position is
  restored on exit. }
function WebP_Is_Stream(Stream: TCore_Stream): Boolean;

{ Parses the container headers only; no pixel decoding is performed. }
function WebP_Probe_Stream(Stream: TCore_Stream; out Info: TWebP_Info;
  out ErrorMessage: string): Boolean;

{ Decodes the whole image into Raster (BGRA in memory, matching TRColor).
  Raster is left untouched on failure. }
function TryLoadRasterFromWebPEx(Raster: TMRaster; Stream: TCore_Stream;
  out ErrorMessage: string): Boolean;

{ Encodes Raster as a lossless WebP image. When Raster has a non opaque
  alpha channel the file is written as VP8X + ALPH + VP8L. }
function TrySaveRasterToWebPEx(Raster: TMRaster; Stream: TCore_Stream;
  out ErrorMessage: string): Boolean;

{ Encodes Raster as a lossy WebP image at the given quality (0..100). An
  alpha channel, when present, travels as an uncompressed ALPH chunk, so the
  file becomes VP8X + ALPH + VP8. }
function TrySaveRasterToWebPLossyEx(Raster: TMRaster; Stream: TCore_Stream;
  const Quality: Integer; out ErrorMessage: string): Boolean;

{ Decodes every frame of an animated WebP (or the single image of a still
  file) into fully composited canvases. The caller frees the result with
  WebP_Release_Animation. }
function WebP_Decode_Animation(const Data: PByte; const Size: Integer;
  out Frames: TWebP_AnimationFrames; out LoopCount: Integer;
  out ErrorMessage: string): Boolean;

procedure WebP_Release_Animation(var Frames: TWebP_AnimationFrames);

{ Writes an animated WebP in the lossless profile: one VP8L frame per entry,
  all covering the canvas, with a global loop count. }
function WebP_Encode_Animation(const Frames: array of TWebP_Anim_Frame;
  const Width, Height, LoopCount: Integer; out Buffer: PByte;
  out BufferSize: Integer; out ErrorMessage: string): Boolean;

{ Round trip self test of the VP8 arithmetic coder pair.  Returns False and
  fills ErrorMessage when the encoder and the decoder disagree. }
function WebP_Test_Bool_Coder(out ErrorMessage: string): Boolean;

{ Reconstructs a bare VP8 key frame into its YUV 4:2:0 planes. The planes are
  padded to whole macroblocks, hence the explicit strides; the caller owns
  them and releases them with WebP_Release_Byte. Used by the differential
  tests to compare against reference decoder output. }
function WebP_Decode_VP8_YUV(const Data: PByte; const Size: Integer;
  out W, H, YStride, UVStride: Integer; out PY, PU, PV: PByte;
  out ErrorMessage: string): Boolean;

{ Frees a buffer handed out by this unit and clears the pointer. }
procedure WebP_Release_Byte(var p: PByte);

implementation

{ The decoders walk plane and pixel buffers with pointer arithmetic (P + offset,
  P[index]) exactly like the reference C sources. Z.Define.inc sets POINTERMATH
  OFF globally, so it is re-enabled here before the include files - the same
  pattern the PNG codec unit uses. }
{$POINTERMATH ON}

{$I Z.MemoryRaster.WEBP.Common.inc}
{$I Z.MemoryRaster.WEBP.BitReader.inc}
{$I Z.MemoryRaster.WEBP.Huffman.inc}
{$I Z.MemoryRaster.WEBP.Container.inc}
{$I Z.MemoryRaster.WEBP.VP8L.inc}
{$I Z.MemoryRaster.WEBP.VP8.inc}
{$I Z.MemoryRaster.WEBP.Alpha.inc}
{$I Z.MemoryRaster.WEBP.Encode.inc}
{$I Z.MemoryRaster.WEBP.VP8Enc.inc}
{$I Z.MemoryRaster.WEBP.Raster.inc}

end.
