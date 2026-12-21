{ ****************************************************************************** }
{ * Memory rasterization: Portable Network Graphic (PNG) codec                 }
{ *                                                                            }
{ * Reference: ISO/IEC 15948 (PNG 1.2).                                        }
{ *                                                                            }
{ * Coverage:                                                                  }
{ *   - colour types 0/2/3/4/6 with every legal bit depth (1,2,4,8,16)          }
{ *   - non interlaced and Adam7, both decode and encode                       }
{ *   - scanline filters 0..4 with an adaptive per row selector                }
{ *   - tRNS transparency for grey, truecolour and indexed images              }
{ *   - optional gAMA application, sBIT/sRGB/iCCP/text chunks preserved        }
{ *   - CRC32 validation on read, emitted on write                             }
{ *                                                                            }
{ * The implementation is split into include files, each with a single         }
{ * concern, so that a change in one area can be reviewed in isolation:        }
{ *                                                                            }
{ *   .Common.inc    types, chunk record, byte level helpers                   }
{ *   .Checksum.inc  CRC32 and the shared lookup tables                        }
{ *   .Compress.inc  incremental zlib reader/writer (no whole image buffer)    }
{ *   .Filter.inc    scanline filter/unfilter primitives + cost estimation     }
{ *   .Chunks.inc    PNG container: chunk parsing, validation, serialisation   }
{ *   .Decode.inc    row converters and the decoder (progressive and Adam7)    }
{ *   .Encode.inc    row writers and the encoder (progressive and Adam7)       }
{ *   .Raster.inc    TMRaster glue and the public entry points                 }
{ ****************************************************************************** }

unit Z.MemoryRaster.PNG;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses Z.Core, Z.PascalStrings, Z.MemoryStream, Z.MemoryRaster, Z.Geometry2D;

type
  /// <summary>Selects the colour layout used when saving.</summary>
  /// <remarks>
  /// Every value is honoured exactly, because callers that pass an explicit
  /// format are stating what they need: pofGrayscale writes colour type 0
  /// (8bit greyscale, alpha dropped), pofRGB24 writes colour type 2 (8bit
  /// truecolour, alpha dropped) and pofRGBA32 always writes colour type 6,
  /// even when the current content happens to be fully opaque.
  /// SaveRasterToPNG, which takes no format, is the entry point that looks at
  /// the content and picks the smallest lossless layout instead.
  /// </remarks>
  TPNG_Output_Format = (pofGrayscale, pofRGB24, pofRGBA32);

var
  /// <summary>Verify the CRC32 of every chunk while decoding.</summary>
  /// <remarks>
  /// The check costs about one cycle per byte, which is small compared with
  /// the inflate and unfilter work. Turn it off only for trusted input.
  /// </remarks>
  PNG_Verify_CRC: Boolean = True;

  /// <summary>Apply the gAMA chunk to the sample values while decoding.</summary>
  /// <remarks>
  /// This mirrors the historical behaviour of the library: gAMA 45455
  /// (sRGB) is treated as neutral, other values are converted through a
  /// 256 entry lookup table. Set to False to keep the raw stored samples.
  /// </remarks>
  PNG_Apply_Gamma: Boolean = True;

  /// <summary>Emit Adam7 interlaced files from the save routines.</summary>
  PNG_Encode_Interlace: Boolean = False;

  /// <summary>Forces one scanline filter while encoding.</summary>
  /// <remarks>
  /// 0..4 select None/Sub/Up/Average/Paeth explicitly; any other value keeps
  /// the adaptive selector, which is the normal mode and usually produces the
  /// smallest file.
  /// </remarks>
  PNG_Encode_Filter: Byte = 255;

/// <summary>True when the stream starts with the 8 byte PNG signature.</summary>
/// <remarks>The stream position is restored before returning.</remarks>
function IsPNG(const Stream: TCore_Stream): Boolean;

/// <summary>Decodes a PNG stream into Raster.</summary>
/// <remarks>
/// Kept behaviour compatible with earlier releases: a malformed stream
/// leaves an empty raster instead of raising. Use TryLoadRasterFromPNGEx when
/// the reason of a failure has to be known.
/// </remarks>
procedure LoadRasterFromPNG(Raster: TMRaster; Stream: TCore_Stream);

/// <summary>Decodes a PNG stream, returning False instead of raising.</summary>
function TryLoadRasterFromPNG(Raster: TMRaster; Stream: TCore_Stream): Boolean;

/// <summary>Decodes a PNG stream and reports the failure reason.</summary>
function TryLoadRasterFromPNGEx(Raster: TMRaster; Stream: TCore_Stream; out ErrorMessage: string): Boolean;

/// <summary>Encodes Raster as PNG, choosing the layout automatically.</summary>
procedure SaveRasterToPNG(Raster: TMRaster; Stream: TCore_Stream);

/// <summary>Encodes Raster as PNG with an explicit layout and zlib level.</summary>
procedure SaveRasterToPNGEx(Raster: TMRaster; Stream: TCore_Stream;
  OutputFormat: TPNG_Output_Format; CompressionLevel: Byte = 6);

/// <summary>Encodes Raster as PNG, returning False instead of raising.</summary>
function TrySaveRasterToPNG(Raster: TMRaster; Stream: TCore_Stream): Boolean;

/// <summary>Encodes Raster as PNG and reports the failure reason.</summary>
function TrySaveRasterToPNGEx(Raster: TMRaster; Stream: TCore_Stream;
  OutputFormat: TPNG_Output_Format; CompressionLevel: Byte; out ErrorMessage: string): Boolean;

implementation

uses
  SysUtils, Classes, Math,
{$IFDEF FPC}
  zbase, zdeflate, zinflate,
{$ELSE FPC}
  ZLib,
{$ENDIF FPC}
  Z.Status;

{ The filter primitives address neighbouring bytes as P[-BPP] and Q[-BPP].
  Z.Define.inc sets POINTERMATH OFF globally, so it has to be re-enabled here,
  before the include files, or the arithmetic on PByte is rejected. }
{$POINTERMATH ON}

{$I Z.MemoryRaster.PNG.Common.inc}
{$I Z.MemoryRaster.PNG.Checksum.inc}
{$I Z.MemoryRaster.PNG.Compress.inc}
{$I Z.MemoryRaster.PNG.Filter.inc}
{$I Z.MemoryRaster.PNG.Chunks.inc}
{$I Z.MemoryRaster.PNG.Decode.inc}
{$I Z.MemoryRaster.PNG.Encode.inc}
{$I Z.MemoryRaster.PNG.Raster.inc}

initialization
  PNG_Init_Tables;

finalization
end.
