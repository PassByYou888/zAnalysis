unit Z.MemoryRaster.DocumentTextDetector;
{ ****************************************************************************** }
{ * Document text layout detector (rewrite, version 2.2)                       * }
{ ****************************************************************************** }
{                                                                              }
{  2.2 hardening over 2.1                                                      }
{                                                                              }
{   * Optional per-line / per-word / calibration raster snapshots default off. }
{     Building them eagerly on every call wasted most of the budget on pages   }
{     that only read the boxes; a 3024x4032 photo dropped from ~23 s to ~1.2 s.}
{                                                                              }
{   * Picture and chart blobs are rejected by page geometry alone.  Their size }
{     and fill are compared against the page, not the (possibly poisoned)      }
{     median character height, so a photo block cannot drag the character      }
{     reference down and survive as a "line".                                  }
{                                                                              }
{   * Strongly aligned neighbours may share a wide inter-sentence gap and still }
{     belong to the same row.  A second grouping pass merges components that    }
{     overlap at least 0.8 of the smaller height, which keeps justified lines  }
{     together without bridging stacked rows or two columns.                  }
{                                                                              }
{   * The word space threshold takes the valley between the two gap modes      }
{     instead of the Otsu bin: Otsu weights the large letter-gap class and     }
{     pushes the boundary into it, splitting English words apart.              }
{                                                                              }
{   * Micro fragments, thin border strips and page-edge solid bars are dropped }
{     before line grouping, so scan frames, rotation halos and stamp edges do   }
{     not survive as bands.                                                    }
{                                                                              }
{                                                                              }
{  Purpose: given a page raster (scan, photo, screenshot) find its text lines  }
{  and, optionally, the words inside each line, and report the boxes in         }
{  document coordinates.                                                       }
{                                                                              }
{  Why this version differs from the previous implementation                   }
{                                                                              }
{   * One analysis space.  All morphology runs on a single downscaled working   }
{     raster with a known scale, and every geometry is carried by an explicit   }
{     affine transform.  The old code mixed three spaces (fitted page, rotated  }
{     page, full resolution page) and rebuilt boxes through nested projections, }
{     which made a single coordinate impossible to reason about.               }
{                                                                              }
{   * Scale relative parameters.  The old code used absolute pixel values       }
{     (11 px horizontal closing, 21 px dilatation) that only matched one        }
{     document resolution.  On a 1400 px page with 26 px text that closing      }
{     was too small and every word became its own "line": 41 candidates for 8   }
{     real lines.  Every threshold here is a fraction of the measured           }
{     character height.                                                        }
{                                                                              }
{   * Adaptive thresholding.  A single Otsu threshold over the whole page fails }
{     on uneven illumination: on a gradient page one half turns into solid      }
{     ink.  Per tile Otsu with bilinearly interpolated thresholds is used       }
{     instead, the same idea as Tesseract's ThresholdRectToPix.                }
{                                                                              }
{   * Component based grouping instead of unconditional smearing.  Characters   }
{     are labelled as connected components, filtered by size and aspect (blob   }
{     filtering, as in Tesseract textord), and chained into a line only when    }
{     their vertical ranges really overlap and the horizontal gap is small.     }
{     Two columns therefore stay apart without a special case.                 }
{                                                                              }
{   * Reading order.  Lines are assigned to columns by locating the vertical    }
{     gutters the text does not cross, then ordered column major.  The old code }
{     sorted by Y with a 10 px tolerance, which interleaved two columns.       }
{                                                                              }
{   * Statistics.  Baseline, x height, ascender, descender, mean character      }
{     width, space width, ink fill and a text likeness confidence are exported  }
{     so callers can filter false positives without measuring the page again.   }
{                                                                              }
{   * Frames and borders are recognised, not detected as text.  A page frame,   }
{     a scanner edge or a rotation halo is one closed ring component whose ink  }
{     lies on its own bounding box border and whose interior is empty.  Such a }
{     ring is dropped before the character height is estimated, because it both }
{     fakes a full page line and poisons every later size test.  Loose frame    }
{     dashes are rejected one step later by the per line text likeness test,   }
{     which asks most of a band's ink to come from glyph sized blobs.          }
{                                                                              }
{   * The word space threshold comes from the page itself.  Every gap between  }
{     neighbouring components is measured first and a one dimensional Otsu     }
{     separates letter gaps from word gaps, so the splitter follows the font    }
{     and the resolution instead of trusting a constant.                      }
{                                                                              }
{   * The deskew estimate has to prove itself.  It must rest on several        }
{     distinct rows and it must measurably sharpen the row profile, otherwise  }
{     the page is declared straight.  A straight page must never be rotated by  }
{     the fraction of a degree that a resampling artefact suggests, because     }
{     every box inherits that error.                                          }
{                                                                              }
{   * The analysis budget is a pixel count, not a side length.  A panorama      }
{     keeps its native resolution, which is exactly what preserves the few      }
{     pixels that separate one word from the next.                            }
{                                                                              }
{                                                                              }
{  Coordinate systems referenced by the returned structures                   }
{                                                                              }
{   document space : pixel coordinates of the caller's raster.  Authoritative:  }
{                    DocumentLineBox / DocumentWordBox.                        }
{   analysis space : the deskewed, downscaled working raster.                  }
{                    CalibrateLineBoundBox lives here; TLineDataList.          }
{                    AnalysisScale converts analysis pixels to document px.    }
{   raster space   : pixel coordinates of LineRaster / WordRaster.             }
{                    CalibrateWordBox is expressed there and RasterOrigin      }
{                    reports the document coordinate of pixel (0,0).           }
{                                                                              }
{  Ownership: the returned TLineDataList owns every raster and record, release  }
{  it with DisposeObject().  The input raster is never modified.               }
{ ****************************************************************************** }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
{$IFDEF FPC}
  Z.FPC.GenericList,
{$ENDIF FPC}
  SysUtils,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UPascalStrings, Z.UnicodeMixedLib,
  Z.MemoryRaster, Z.Status;

const
  CTextDetectorVersion = '2.2';

type
  { How the page is converted into an ink mask. }
  TTextDetectorBinarization = (
    tbAuto,        // tile Otsu, global Otsu for flat pages
    tbTiledOtsu,   // per tile Otsu with interpolated thresholds (recommended)
    tbGlobalOtsu,  // one threshold for the whole page (fast, flat pages only)
    tbBernsen);    // Bernsen local contrast threshold (slow, noisy pages)

  { Which side of the threshold is ink. }
  TTextDetectorInvert = (
    tiAuto,       // decide from the ink ratio of a subsample
    tiDarkText,   // text darker than the paper
    tiLightText); // text lighter than the paper (inverted scan, dark UI theme)

  { How a line is split into words. }
  TTextDetectorWordMode = (
    twAuto,       // gap split with a fallback for over long runs
    twGap,        // gap split only
    twCharacter); // one word per connected component (ideographic scripts)

  { Script family inferred per line from pure glyph geometry (no OCR / classifier).
    Used only to pick the splitting strategy; the caller never sees this enum. }
  TTextDetectorScript = (
    skMixed,         { weak / ambiguous evidence: fall back to gap splitting }
    skFixed,         { fixed-pitch / CJK-like: near-square glyphs, uniform advance }
    skProportional); { proportional Latin-like: wide glyphs, variable advance }

  { Optional log sink; when not assigned the detector calls DoStatus(). }
  TTextDetectorLog = procedure(const Text_: SystemString);

  TTextDetectorOptions = record
    // ---- analysis space -----------------------------------------------------
    // Pixel budget of the working raster, not a side length.  A square page of
    // 1600 x 1600 and a panorama of 2600 x 500 both stay within the same cost,
    // and the panorama keeps its native resolution instead of losing the few
    // pixels that separate one word from the next.  The page is never upscaled.
    AnalysisMaxPixels: Integer;

    // Pre blur applied before thresholding, in working pixels (0 disables).
    LineSIGMA: TGeoFloat;
    LineSigmaGaussianKernelFactor: Integer;

    // ---- binarization -------------------------------------------------------
    Binarization: TTextDetectorBinarization;
    ThresholdTileSize: Integer;        // tile edge, working pixels
    ThresholdMinContrast: TGeoFloat;   // 0..1, flat tiles inherit the global level
    Invert: TTextDetectorInvert;

    // ---- deskew -------------------------------------------------------------
    DeskewEnabled: Boolean;
    DeskewSampleSize: Integer;         // longest side of the Hough sample
    DeskewMaxAngle: TGeoFloat;         // searched skew range, degrees
    DeskewAlphaStep: TGeoFloat;        // Hough angular resolution, degrees
    DeskewMinVote: TGeoFloat;          // line vote threshold, fraction of the best
    DeskewMinLines: Integer;           // fewer supporting lines means no rotation
    DeskewMinAngle: TGeoFloat;         // |angle| below this is treated as straight
  DeskewMinGain: TGeoFloat;          // required row profile sharpening, e.g. 1.3

    // ---- line detection -----------------------------------------------------
    NoiseSuppressFactor: TGeoFloat;    // speck limit, relative to character height
    LineGapFactor: TGeoFloat;          // max horizontal gap inside a line
    LineRowGapFactor: TGeoFloat;       // second tier gap for strongly aligned parts
    LineMergeOverlapFactor: TGeoFloat;// min vertical overlap to chain components
    LineSplitFactor: TGeoFloat;        // split a band taller than factor * x-height
    LineMinHeightFactor: TGeoFloat;    // reject bands below factor * x-height
    LineMaxHeightFactor: TGeoFloat;    // reject bands above factor * x-height
    RuleSuppressFactor: TGeoFloat;     // drop rules: height <= f*h, width >= 2.5*h
    MinLinePixelSum: Integer;          // absolute ink floor of a band

    // ---- word detection -----------------------------------------------------
    WordDetectionEnabled: Boolean;
    WordMode: TTextDetectorWordMode;
    WordSpaceFactor: TGeoFloat;        // space gap relative to the line x-height
    WordMinPixelSum: Integer;

    // ---- script-aware splitting (geometry only, twAuto only) ---------------
    // Fraction of near-square glyphs above which a line is treated as fixed-pitch
    // / CJK.  Below ScriptSquareLow the line is treated as proportional Latin.
    ScriptSquareHigh: TGeoFloat;
    ScriptSquareLow: TGeoFloat;
    // Median glyph width/height a proportional line must reach to qualify.
    ScriptArWidth: TGeoFloat;
    // Max accepted advance dispersion (IQR/median) for a fixed-pitch verdict.
    ScriptPitchDispersion: TGeoFloat;

    // ---- reading order ------------------------------------------------------
    ColumnGapFactor: TGeoFloat;        // gutter width, in character heights
    SortRowToleranceFactor: TGeoFloat; // row bucket size, in character heights

    // ---- block / paragraph grouping (geometry only) -------------------------
    BlockLineGapFactor: TGeoFloat;     // max vertical gap between lines in one block, x-heights
    BlockOverlapRatio: TGeoFloat;      // min x-range overlap of two lines in one block
    BlockHeightRatio: TGeoFloat;       // max x-height ratio between lines in one block
    BlockIndentFactor: TGeoFloat;      // first-line indent that opens a new block, x-heights

    // ---- output -------------------------------------------------------------
    BuildLineRaster: Boolean;          // crop LineRaster at document resolution
    BuildWordRaster: Boolean;          // crop WordRaster (implies LineRaster)
    BuildCalibrateRaster: Boolean;     // keep the deskewed document raster
    RasterMargin: Integer;             // margin around crops, document pixels

    Log_: TTextDetectorLog;
    Silent: Boolean;
    // When not empty, intermediate rasters are written into this directory
    // (an existing folder): deskew.png and binarization.png.  Meant for
    // diagnosing a page the detector handles badly; empty disables it.
    DebugPath: SystemString;

    { Fill every field with a sane default.  Always call this before overriding  }
    { single values: a partially initialised record is exactly why the old      }
    { Boolean overload crashed.                                                }
    procedure Init;
    { Clamp out of range values.  Applied to a private copy, the caller's      }
    { record is never modified.                                                }
    procedure Validate;
  end;

  PTextDetectorOptions = ^TTextDetectorOptions;

  PWordData = ^TWordData;
  PLineData = ^TLineData;

  TWordData = record
    // ---- compatibility fields ----------------------------------------------
    CalibrateWordBox: TRectV2;  // word box in LineRaster pixel coordinates
    DocumentWordBox: TV2R4;     // word quad in document coordinates
    WordRaster: TMRaster;       // optional crop, owned by this record
    L, R: PWordData;            // reserved, always nil
    // ---- extensions ---------------------------------------------------------
    Line_: PLineData;           // owning line, never owned
    WordIndex: Integer;         // index inside the line, left to right
    CharCount: Integer;         // connected components in this word
    PixelSum: Integer;          // ink pixels
    Fill: TGeoFloat;            // PixelSum / box area, 0..1
    GapBefore, GapAfter: TGeoFloat; // gaps to the previous / next word, doc px
  end;

  TWordDataList_ = TGenericsList<PWordData>;

  TWordDataList = class(TWordDataList_)
  public
    constructor Create;
    destructor Destroy; override;
    function AddWordData(Box: TRectV2; WordRaster: TMRaster): PWordData;
    procedure Remove(p: PWordData);
    procedure Delete(index: Integer);
    procedure Clear;
  end;

  TLineData = record
    // ---- compatibility fields ----------------------------------------------
    CalibrateLineBoundBox: TRectV2; // line box in analysis space
    CalibrateLineAngle: TGeoFloat;  // local residual angle, 0 after a page deskew
    DocumentLineBox: TV2R4;         // line quad in document coordinates
    LineRaster: TMRaster;           // optional document resolution crop
    LineCalibrateRaster: TMRaster;  // always nil: LineRaster is already deskewed
    WordList: TWordDataList;        // words of this line, always created
    // ---- extensions ---------------------------------------------------------
    LineIndex: Integer;             // reading order, 0 is the first line
    ColumnIndex: Integer;           // detected column, 0 is the left most
    BlockIndex: Integer;            // detected paragraph/block, -1 before grouping
    CharCount: Integer;             // connected components in the line
    WordCount: Integer;             // words, valid when word detection ran
    Baseline: TGeoFloat;            // document y of the text baseline
    XHeight: TGeoFloat;             // document x height
    Ascender, Descender: TGeoFloat; // document extents above / below baseline
    MeanCharWidth: TGeoFloat;       // document mean character width
    SpaceWidth: TGeoFloat;          // document width of a space
    Fill: TGeoFloat;                // ink / box area, 0..1
    Confidence: TGeoFloat;          // text likeness, 0..1
    PixelSum: Integer;              // ink pixels of the line
    RasterOrigin: TVec2;            // document coordinate of LineRaster pixel (0,0)
  end;

  TLineDataList_ = TGenericsList<PLineData>;

  TLineDataList = class(TLineDataList_)
  public
    // ---- compatibility fields ----------------------------------------------
    DocumentCalibrateRaster: TMRaster; // deskewed document raster, owned; nil when
                                       // the page was not rotated
    DocumentCalibrateV2Rect4: TV2R4;   // page quad inside the calibrated raster
    DocumentCalibrateAngle: TGeoFloat;// rotation applied to the page, degrees
    DocumentCalibrateRectV2: TRectV2;  // bounds of the calibrated raster
    // ---- extensions ---------------------------------------------------------
    SourceRectV2: TRectV2;             // input raster bounds
    AnalysisScale: TGeoFloat;          // document px per analysis px
    SkewConfidence: TGeoFloat;         // 0..1 confidence of the deskew estimate
    InkRatio: TGeoFloat;               // fraction of the page classified as ink
    Inverted: Boolean;                 // light text on dark background
    GlobalThreshold: Byte;             // page wide Otsu level, 0..255
    BinarizationTiles: Integer;        // tiles used by the local threshold

    constructor Create;
    destructor Destroy; override;

    procedure AddLineData(CalibrateBoundBox: TRectV2; LineRaster: TMRaster);
    procedure Remove(p: PLineData);
    procedure Delete(index: Integer);
    procedure Clear;

    { Draws the detected lines and words on a copy of the source raster. }
    function BuildOverlay(Source: TMRaster; LineColor, WordColor: TRColor): TMRaster;
    { Human readable page statistics and lines, useful for automated checks. }
    function ToText: SystemString;
  end;

{ Detect text lines (and words) on a page raster.  Returns an empty list for an  }
{ empty input, never nil.                                                       }
function DocumentTextDetector(InputRaster: TMRaster; const opt: PTextDetectorOptions): TLineDataList; overload;
function DocumentTextDetector(InputRaster: TMRaster): TLineDataList; overload;
function DocumentTextDetector(InputRaster: TMRaster; WordDetectionEnabled: Boolean): TLineDataList; overload;

implementation

uses
  Math;

const
  CEpsilon = 1e-5;
  CHistBins = 256;

{ Guarded ratio, shared by the diagnostics and the deskew acceptance test. }
function Ratio_Of(Num, Den: TGeoFloat): TGeoFloat;
begin
  if Den <= 0 then
      Result := 0.0
  else
      Result := Num / Den;
end;

type
  TDetectorIntArray = array of Integer;
  TDetectorFloatArray = array of TGeoFloat;
  TDetectorKeyArray = array of Int64;

  TDetectorComponent = record
    Bounds: TRectV2;      // inclusive pixel box in analysis space
    PixelSum: Integer;
    InteriorSum: Integer; // ink pixels away from the box border, see Is_Thin_Ring
  end;

  TDetectorComponentArray = array of TDetectorComponent;
  TDetectorOrderArray = array of TDetectorIntArray;
  TDetectorGapArrays = array of TDetectorFloatArray;
  TDetectorBoolArray = array of Boolean;

  { One horizontal run of ink, the unit of the connected component pass. }
  TDetectorRun = record
    Y, X0, X1: Integer; // inclusive pixel coordinates of the run
    Label_: Integer;    // provisional label, resolved through the union find
  end;

  TDetectorRunArray = array of TDetectorRun;

  TDetectorBand = record
    Bounds: TRectV2;
    Members: TDetectorIntArray;
  end;

  TDetectorBandArray = array of TDetectorBand;

  { 2D affine transform: x' = M[0,0]*x + M[0,1]*y + M[0,2], same for y. }
  TDetectorAffine = record
    M: array [0 .. 1, 0 .. 2] of TGeoFloat;
    class function Identity: TDetectorAffine; static;
    class function FromScale(SX, SY: TGeoFloat): TDetectorAffine; static;
    class function FromQuad(const SrcRect: TRectV2; const DstQuad: TV2R4): TDetectorAffine; static;
    function Map(X, Y: TGeoFloat): TVec2;
    function MapRectBounds(const R: TRectV2): TRectV2;
    function MapRect(const R: TRectV2): TV2R4;
    function Inverse: TDetectorAffine;
    function Compose(const Next: TDetectorAffine): TDetectorAffine;
    function UnitScale: TGeoFloat;
  end;

  TDetectorBinarizeInfo = record
    Inverted: Boolean;
    GlobalThreshold: Byte;
    InkRatio: TGeoFloat;
    TilesX, TilesY: Integer;
    Method: TTextDetectorBinarization;
  end;

procedure InternalLog(const opt: TTextDetectorOptions; const Text_: SystemString);
begin
  if opt.Silent then
      exit;
  if Assigned(opt.Log_) then
      opt.Log_(Text_)
  else
      DoStatus(Text_);
end;

function Quad_Move(const Q: TV2R4; dx, dy: TGeoFloat): TV2R4;
begin
  Result.LeftTop := Vec2(Q.LeftTop[0] + dx, Q.LeftTop[1] + dy);
  Result.RightTop := Vec2(Q.RightTop[0] + dx, Q.RightTop[1] + dy);
  Result.RightBottom := Vec2(Q.RightBottom[0] + dx, Q.RightBottom[1] + dy);
  Result.LeftBottom := Vec2(Q.LeftBottom[0] + dx, Q.LeftBottom[1] + dy);
end;

{ ---------------------------------------------------------------------------- }
{ Affine helpers                                                              }
{ ---------------------------------------------------------------------------- }

class function TDetectorAffine.Identity: TDetectorAffine;
begin
  Result.M[0, 0] := 1; Result.M[0, 1] := 0; Result.M[0, 2] := 0;
  Result.M[1, 0] := 0; Result.M[1, 1] := 1; Result.M[1, 2] := 0;
end;

class function TDetectorAffine.FromScale(SX, SY: TGeoFloat): TDetectorAffine;
begin
  Result.M[0, 0] := SX; Result.M[0, 1] := 0; Result.M[0, 2] := 0;
  Result.M[1, 0] := 0; Result.M[1, 1] := SY; Result.M[1, 2] := 0;
end;

{ Maps SrcRect onto the parallelogram DstQuad.  Exact for parallelograms, so a }
{ rotated box stays a rotated box instead of degrading into its bounds.        }
class function TDetectorAffine.FromQuad(const SrcRect: TRectV2; const DstQuad: TV2R4): TDetectorAffine;
var
  sw, sh: TGeoFloat;
begin
  sw := RectWidth(SrcRect);
  sh := RectHeight(SrcRect);
  if sw <= CEpsilon then
      sw := 1;
  if sh <= CEpsilon then
      sh := 1;
  Result.M[0, 0] := (DstQuad.RightTop[0] - DstQuad.LeftTop[0]) / sw;
  Result.M[0, 1] := (DstQuad.LeftBottom[0] - DstQuad.LeftTop[0]) / sh;
  Result.M[1, 0] := (DstQuad.RightTop[1] - DstQuad.LeftTop[1]) / sw;
  Result.M[1, 1] := (DstQuad.LeftBottom[1] - DstQuad.LeftTop[1]) / sh;
  Result.M[0, 2] := DstQuad.LeftTop[0] - Result.M[0, 0] * SrcRect[0, 0] - Result.M[0, 1] * SrcRect[0, 1];
  Result.M[1, 2] := DstQuad.LeftTop[1] - Result.M[1, 0] * SrcRect[0, 0] - Result.M[1, 1] * SrcRect[0, 1];
end;

function TDetectorAffine.Map(X, Y: TGeoFloat): TVec2;
begin
  Result[0] := M[0, 0] * X + M[0, 1] * Y + M[0, 2];
  Result[1] := M[1, 0] * X + M[1, 1] * Y + M[1, 2];
end;

function TDetectorAffine.MapRect(const R: TRectV2): TV2R4;
begin
  Result.LeftTop := Map(R[0, 0], R[0, 1]);
  Result.RightTop := Map(R[1, 0], R[0, 1]);
  Result.RightBottom := Map(R[1, 0], R[1, 1]);
  Result.LeftBottom := Map(R[0, 0], R[1, 1]);
end;

function TDetectorAffine.MapRectBounds(const R: TRectV2): TRectV2;
var
  q: TV2R4;
begin
  q := MapRect(R);
  Result := RectV2(Min(q.LeftTop[0], Min(q.RightTop[0], Min(q.RightBottom[0], q.LeftBottom[0]))),
    Min(q.LeftTop[1], Min(q.RightTop[1], Min(q.RightBottom[1], q.LeftBottom[1]))),
    Max(q.LeftTop[0], Max(q.RightTop[0], Max(q.RightBottom[0], q.LeftBottom[0]))),
    Max(q.LeftTop[1], Max(q.RightTop[1], Max(q.RightBottom[1], q.LeftBottom[1]))));
end;

function TDetectorAffine.Inverse: TDetectorAffine;
var
  det, a, b, c, d, e, f: TGeoFloat;
begin
  a := M[0, 0]; b := M[0, 1]; e := M[0, 2];
  c := M[1, 0]; d := M[1, 1]; f := M[1, 2];
  det := a * d - b * c;
  if Abs(det) < CEpsilon then
    begin
      Result := Identity;
      exit;
    end;
  Result.M[0, 0] := d / det;
  Result.M[0, 1] := -b / det;
  Result.M[1, 0] := -c / det;
  Result.M[1, 1] := a / det;
  Result.M[0, 2] := -(Result.M[0, 0] * e + Result.M[0, 1] * f);
  Result.M[1, 2] := -(Result.M[1, 0] * e + Result.M[1, 1] * f);
end;

{ Applies Self first, then Next. }
function TDetectorAffine.Compose(const Next: TDetectorAffine): TDetectorAffine;
begin
  Result.M[0, 0] := Next.M[0, 0] * M[0, 0] + Next.M[0, 1] * M[1, 0];
  Result.M[0, 1] := Next.M[0, 0] * M[0, 1] + Next.M[0, 1] * M[1, 1];
  Result.M[0, 2] := Next.M[0, 0] * M[0, 2] + Next.M[0, 1] * M[1, 2] + Next.M[0, 2];
  Result.M[1, 0] := Next.M[1, 0] * M[0, 0] + Next.M[1, 1] * M[1, 0];
  Result.M[1, 1] := Next.M[1, 0] * M[0, 1] + Next.M[1, 1] * M[1, 1];
  Result.M[1, 2] := Next.M[1, 0] * M[0, 2] + Next.M[1, 1] * M[1, 2] + Next.M[1, 2];
end;

function TDetectorAffine.UnitScale: TGeoFloat;
begin
  Result := (Sqrt(M[0, 0] * M[0, 0] + M[1, 0] * M[1, 0]) +
    Sqrt(M[0, 1] * M[0, 1] + M[1, 1] * M[1, 1])) * 0.5;
  if Result < CEpsilon then
      Result := 1.0;
end;

{ ---------------------------------------------------------------------------- }
{ Small numeric helpers                                                       }
{ ---------------------------------------------------------------------------- }

function Median_Int(var Values: TDetectorIntArray): Integer;
var
  I, J, V: Integer;
begin
  Result := 0;
  if length(Values) = 0 then
      exit;
  for I := 1 to length(Values) - 1 do
    begin
      V := Values[I];
      J := I - 1;
      while (J >= 0) and (Values[J] > V) do
        begin
          Values[J + 1] := Values[J];
          dec(J);
        end;
      Values[J + 1] := V;
    end;
  Result := Values[length(Values) div 2];
end;

{ Insertion sort, ascending.  Used on the short Hough candidate lists and on   }
{ the word gap lists; both hold tens of entries, so O(n^2) is not worth a       }
{ generic sort call and it keeps the unit free of a comparator closure.        }
procedure Sort_Floats(var Values: TDetectorFloatArray);
var
  I, J: Integer;
  V: TGeoFloat;
begin
  for I := 1 to length(Values) - 1 do
    begin
      V := Values[I];
      J := I - 1;
      while (J >= 0) and (Values[J] > V) do
        begin
          Values[J + 1] := Values[J];
          dec(J);
        end;
      Values[J + 1] := V;
    end;
end;

function Median_Float(var Values: TDetectorFloatArray): TGeoFloat;
var
  I, J, L: Integer;
  V: TGeoFloat;
begin
  Result := 0;
  L := length(Values);
  if L = 0 then
      exit;
  for I := 1 to L - 1 do
    begin
      V := Values[I];
      J := I - 1;
      while (J >= 0) and (Values[J] > V) do
        begin
          Values[J + 1] := Values[J];
          dec(J);
        end;
      Values[J + 1] := V;
    end;
  if (L mod 2) = 1 then
      Result := Values[L div 2]
  else
      Result := (Values[L div 2 - 1] + Values[L div 2]) * 0.5;
end;

{ Reference character height of a page.                                        }
{                                                                              }
{ The plain median of component heights is not robust: a one pixel frame, a     }
{ ruled table or scan edge lines produce hundreds of very short components,    }
{ which pulls the median down to two or three pixels and makes every later      }
{ size test meaningless.  Text is however the dominant ink mass on a document   }
{ page, so the mode of the height histogram weighted by ink pixels lands on     }
{ the text height even when such structures are present.  The histogram is      }
{ smoothed across neighbouring bins because a font splits its heights between   }
{ two integer values.                                                         }
function Estimate_Char_Height(const Comps: TDetectorComponentArray): Integer;
var
  i, MaxH, BinIdx, BestBin: Integer;
  Hist, Smooth: TDetectorIntArray;
  BestScore: Int64;
begin
  Result := 2;
  if length(Comps) = 0 then
      exit;
  MaxH := 1;
  for i := 0 to length(Comps) - 1 do
      MaxH := Max(MaxH, Round(RectHeight(Comps[i].Bounds)));
  if MaxH > 4096 then
      MaxH := 4096;
  SetLength(Hist, MaxH + 2);
  for i := 0 to length(Comps) - 1 do
    begin
      BinIdx := Max(0, Min(MaxH + 1, Round(RectHeight(Comps[i].Bounds))));
      inc(Hist[BinIdx], Comps[i].PixelSum);
    end;
  SetLength(Smooth, MaxH + 2);
  for i := 0 to MaxH + 1 do
    begin
      Smooth[i] := Hist[i];
      if i > 0 then
          inc(Smooth[i], Hist[i - 1]);
      if i < MaxH + 1 then
          inc(Smooth[i], Hist[i + 1]);
    end;
  BestBin := 0;
  BestScore := -1;
  for i := 0 to MaxH + 1 do
      if Smooth[i] > BestScore then
        begin
          BestScore := Smooth[i];
          BestBin := i;
        end;
  if BestScore <= 0 then
      exit;
  Result := BestBin;
  if Result < 2 then
      Result := 2;
end;

{ Ascending sort of an index array by a parallel key array.            }
{                                                                            }
{ Contract: Keys[i] is the key of Idx[i] (positional, same length as Idx).    }
{ Keys is permuted together with Idx, so the two arrays stay aligned.         }
{ An earlier version indexed Keys by the *value* of Idx, which only worked    }
{ while Idx happened to hold 0..n-1 and silently produced an unsorted order   }
{ as soon as Idx held arbitrary ids. Do not reintroduce that form.           }
procedure Sort_Index_By_Key(var Idx: TDetectorIntArray; var Keys: TDetectorKeyArray);
var
  i, j, V: Integer;
  K: Int64;
begin
  if (length(Idx) < 2) or (length(Keys) <> length(Idx)) then
      exit;
  for i := 1 to length(Idx) - 1 do
    begin
      V := Idx[i];
      K := Keys[i];
      j := i - 1;
      while (j >= 0) and (Keys[j] > K) do
        begin
          Idx[j + 1] := Idx[j];
          Keys[j + 1] := Keys[j];
          dec(j);
        end;
      Idx[j + 1] := V;
      Keys[j + 1] := K;
    end;
end;

{ Counts out of order key pairs; zero means the sort produced an ascending key }
{ sequence.  Cheap invariant check kept in the detection path.                }
function Sort_Violations(const Idx: TDetectorIntArray; const Keys: TDetectorKeyArray): Integer;
var
  i: Integer;
begin
  Result := 0;
  if (length(Idx) < 2) or (length(Keys) <> length(Idx)) then
      exit;
  for i := 1 to length(Idx) - 1 do
      if Keys[i] < Keys[i - 1] then
          inc(Result);
end;

function Point_In_Rect(const R: TRectV2; X, Y: TGeoFloat): Boolean;
begin
  Result := (X >= R[0, 0]) and (X <= R[1, 0]) and (Y >= R[0, 1]) and (Y <= R[1, 1]);
end;

{ Writes the ink mask as a black on white image, for the debug path. }
{ Writes the gray morph as a png so the binarization input can be inspected. }
procedure Save_Morph_Preview(const M: TMorphMath; const FileName: SystemString);
var
  r: TMRaster;
  x, y: Integer;
  v: Integer;
begin
  r := NewRaster();
  try
    r.SetSize(M.Width, M.Height, RColor(0, 0, 0));
    for y := 0 to M.Height - 1 do
      for x := 0 to M.Width - 1 do
        begin
          v := Round(M[x, y] * 255);
          if v < 0 then
              v := 0;
          if v > 255 then
              v := 255;
          r.PixelGray[x, y] := v;
        end;
    r.SaveToFile(FileName);
  finally
    DisposeObject(r);
  end;
end;

procedure Save_Binary_Preview(const Bin: TMBin; const FileName: SystemString);
var
  r: TMRaster;
  x, y: Integer;
begin
  r := NewRaster();
  try
    r.SetSize(Bin.Width, Bin.Height, RColor(255, 255, 255));
    for y := 0 to Bin.Height - 1 do
      for x := 0 to Bin.Width - 1 do
        if Bin[x, y] then
            r.Pixel[x, y] := RColor(0, 0, 0);
    r.SaveToFile(FileName);
  finally
    DisposeObject(r);
  end;
end;

{ Elapsed milliseconds since a mark; used for the phase timings in the log. }
function MsSince(const T0: TDateTime): Integer;
begin
  Result := Round((Now - T0) * 86400000);
end;

{ Otsu is defined further down but the gap threshold needs it earlier. }
function Otsu_Level(const Hist: array of Integer; Total: Integer): Integer; forward;
function Otsu_Level_Stats(const Hist: array of Integer; Total: Integer;
  out MeanLow, MeanHigh: TGeoFloat): Integer; forward;

{ Orders the components of one band left to right and measures the gaps        }
{ between neighbouring components.  The gaps are the only evidence used to      }
{ decide where a word ends; no font metric is assumed.  Returns the number of   }
{ out of order key pairs as a self check (always 0 in a correct build).        }
function Build_Band_Order(const Members: TDetectorIntArray; const Comps: TDetectorComponentArray;
  var Ordered_: TDetectorIntArray; var Gaps_: TDetectorFloatArray): Integer;
var
  i, n: Integer;
  Keys: TDetectorKeyArray;
  prev_, cur: TRectV2;
  g: TGeoFloat;
begin
  Result := 0;
  n := length(Members);
  SetLength(Ordered_, n);
  SetLength(Gaps_, Max(0, n - 1));
  if n = 0 then
      exit;
  SetLength(Keys, n);
  for i := 0 to n - 1 do
    begin
      Ordered_[i] := Members[i];
      Keys[i] := Int64(Round(Comps[Members[i]].Bounds[0, 0]));
    end;
  Sort_Index_By_Key(Ordered_, Keys);
  Result := Sort_Violations(Ordered_, Keys);
  for i := 1 to n - 1 do
    begin
      prev_ := Comps[Ordered_[i - 1]].Bounds;
      cur := Comps[Ordered_[i]].Bounds;
      g := cur[0, 0] - prev_[1, 0];
      if g < 0 then
          g := 0;
      Gaps_[i - 1] := g;
    end;
end;

{ Page level word gap threshold.                                               }
{                                                                              }
{ The gap histogram of a text page is bimodal: small gaps inside a word (       }
{ sidebearings, narrow letter forms) and larger gaps at word boundaries.       }
{ Otsu on that histogram locates the valley without any font dependent          }
{ constant, which is the same reasoning Tesseract applies when it estimates     }
{ the space width from gap statistics.  The geometric value is kept as a       }
{ fallback for pages with too few gaps or without a clear bimodal split.       }
function Space_Threshold_From_Gaps(const All_: TDetectorGapArrays; XHeight: TGeoFloat;
  SpaceFactor: TGeoFloat): TGeoFloat;
var
  i, j, BinCount, Total, Level, CntLow, CntHigh: Integer;
  Hist: TDetectorIntArray;
  g, MaxBinF, SumLow, SumHigh, MeanLow, MeanHigh: TGeoFloat;
  ModeLow, ModeHigh, Valley, BestValleyCount: Integer;
begin
  Result := Max(2.0, SpaceFactor * XHeight);
  MaxBinF := Max(6.0, XHeight * 2);
  BinCount := Round(MaxBinF) + 2;
  SetLength(Hist, BinCount);
  Total := 0;
  for i := 0 to length(All_) - 1 do
    for j := 0 to length(All_[i]) - 1 do
      begin
        g := All_[i][j];
        if g > MaxBinF then
            g := MaxBinF;
        inc(Hist[Round(g)]);
        inc(Total);
      end;

  if Total < 8 then
      exit;

  Level := Otsu_Level_Stats(Hist, Total, MeanLow, MeanHigh);
  if Level < 1 then
      exit;

  CntLow := 0;
  CntHigh := 0;
  SumLow := 0;
  SumHigh := 0;
  for i := 0 to BinCount - 1 do
    if i <= Level then
      begin
        inc(CntLow, Hist[i]);
        SumLow := SumLow + i * Hist[i];
      end
    else
      begin
        inc(CntHigh, Hist[i]);
        SumHigh := SumHigh + i * Hist[i];
      end;

  if (CntLow = 0) or (CntHigh = 0) then
      exit;
  MeanLow := SumLow / CntLow;
  MeanHigh := SumHigh / CntHigh;
  { Require the two gap families to be clearly apart, otherwise the page is      }
  { tight set text or a single word and the geometric fallback is safer.        }
  DoStatus(Format('gap histogram bins=%d otsu=%d low n=%d mean=%.2f high n=%d mean=%.2f',
    [BinCount, Level, CntLow, MeanLow, CntHigh, MeanHigh]));
  if (MeanHigh - MeanLow < XHeight * 0.08) or (MeanHigh < MeanLow * 1.6) then
      exit;

  { Locate the empty valley between the two modes instead of trusting the Otsu  }
  { bin: Otsu weights by class size, and the sparse word-gap class pulls its     }
  { boundary down into the letter-gap cluster, which splits words whose wider   }
  { letters sit near the top of that cluster.  The threshold sits just past the }
  { least populated bin between the low and high mode.                          }
  ModeLow := 0;
  ModeHigh := BinCount - 1;
  for i := 0 to Level do
    if Hist[i] > Hist[ModeLow] then
        ModeLow := i;
  for i := Level + 1 to BinCount - 1 do
    if Hist[i] > Hist[ModeHigh] then
        ModeHigh := i;

  Valley := Level;
  BestValleyCount := MaxInt;
  for i := ModeLow to ModeHigh do
    if Hist[i] < BestValleyCount then
      begin
        BestValleyCount := Hist[i];
        Valley := i;
      end;

  Result := Valley + 0.5;
  if Result < 2 then
      Result := 2;
  if Result > XHeight * 1.5 then
      Result := XHeight * 1.5;
end;

{ Per-row word gap threshold, mirroring the Tesseract `row_words` two-cluster
  estimate: the row's own gaps are split into a kern (intra-word) cluster and a
  space cluster, and the threshold sits between their medians.  Row-end and
  paragraph jumps (>2x x-height) are excluded first.  When the row has too few
  gaps or the two clusters are not separated, the page fallback is returned
  unchanged.  Geometry only; no classifier or dictionary. }
function Row_Space_Threshold(const Gaps: TDetectorFloatArray; XHeight,
  Fallback: TGeoFloat): TGeoFloat;
var
  i, n, Split: Integer;
  v, low, high: TDetectorFloatArray;
  medLow, medHigh: TGeoFloat;
begin
  Result := Fallback;
  n := 0;
  SetLength(v, length(Gaps));
  for i := 0 to length(Gaps) - 1 do
    if (Gaps[i] >= 0) and (Gaps[i] <= XHeight * 2.0) then
      begin
        v[n] := Gaps[i];
        inc(n);
      end;
  if n < 4 then
      exit;
  SetLength(v, n);
  Sort_Floats(v);
  Split := n div 2;
  SetLength(low, Split);
  SetLength(high, n - Split);
  for i := 0 to Split - 1 do
      low[i] := v[i];
  for i := 0 to n - Split - 1 do
      high[i] := v[Split + i];
  medLow := Median_Float(low);
  medHigh := Median_Float(high);
  { Require a real two-cluster separation; a single tight family keeps the
    page fallback rather than inventing a split. }
  if (medHigh - medLow < XHeight * 0.08) or (medHigh < medLow * 1.3) then
      exit;
  { Threshold between the two medians, biased toward the kern side so a wide
    sidebearing inside a word does not force a cut. }
  Result := medLow + (medHigh - medLow) * 0.35;
  if Result < 2 then
      Result := 2;
  if Result > XHeight * 1.5 then
      Result := XHeight * 1.5;
end;

{ Per-line script classification from glyph geometry only (no OCR, no classifier).

  Two signals separate fixed-pitch / CJK lines from proportional Latin lines,
  matching the H1 prototype measured on the exported masks:
    * square fraction: share of near-square glyphs (width/height in [0.6,1.4],
      height within +/-30% of the line x-height); CJK ideographs are near-square,
      Latin letters are tall and narrow or wide.
    * advance dispersion: IQR/median of in-row left-edge steps; a fixed grid has
      a tight advance distribution, proportional type varies widely.  The
      dispersion is treated as unknown (1.0) when there are too few clean steps,
      so it can never push a weak line into the fixed verdict.

  Lines below the evidence bar fall back to skMixed, which keeps the legacy gap
  split. }
function Classify_Line_Script(const Ordered: TDetectorIntArray;
  const Comps: TDetectorComponentArray; XHeight: TGeoFloat;
  SquareHigh, SquareLow, ArWidth, MaxDispersion: TGeoFloat;
  out SqFrac, ArMed, Disp, AdvMed: TGeoFloat): TTextDetectorScript;
var
  k, n, squareN, L, q1, q3: Integer;
  b, pb: TRectV2;
  w, h, ar, squareFrac, medAr, adv, medAdv, iqrAdv, dispersion, fixedDisp, gap: TGeoFloat;
  ars, advClean: TDetectorFloatArray;
begin
  Result := skMixed;
  SqFrac := 0; ArMed := 0; Disp := 1.0; AdvMed := 0;
  medAdv := 0;
  n := length(Ordered);
  if n < 4 then
      exit; // too few blobs for a reliable verdict
  if XHeight <= 0 then
      exit;

  SetLength(ars, n);
  SetLength(advClean, 0);
  squareN := 0;
  for k := 0 to n - 1 do
    begin
      b := Comps[Ordered[k]].Bounds;
      w := RectWidth(b);
      h := RectHeight(b);
      if h <= 0 then
          h := 1;
      ar := w / h;
      ars[k] := ar;
      if (ar >= 0.6) and (ar <= 1.4) and
         (h >= XHeight * 0.7) and (h <= XHeight * 1.3) then
          inc(squareN);
      if k > 0 then
        begin
          pb := Comps[Ordered[k - 1]].Bounds;
          gap := b[0, 0] - pb[1, 0]; // >= 0 means the two blobs do not overlap
          adv := (b[0, 0] - pb[0, 0]) / XHeight; // pitch: left-edge step
          if (gap >= 0) and (adv <= 2.0) then
            begin
              SetLength(advClean, length(advClean) + 1);
              advClean[High(advClean)] := adv;
            end;
        end;
    end;

  squareFrac := squareN / n;
  medAr := Median_Float(ars);

  dispersion := 1.0; // unknown -> does not qualify as fixed pitch
  L := length(advClean);
  if L >= 4 then
    begin
      Sort_Floats(advClean);
      medAdv := Median_Float(advClean);
      if medAdv > 0 then
        begin
          q1 := L div 4;
          q3 := (L * 3) div 4;
          iqrAdv := advClean[q3] - advClean[q1];
          dispersion := iqrAdv / medAdv;
        end;
    end;

  SqFrac := squareFrac;
  ArMed := medAr;
  Disp := dispersion;
  AdvMed := medAdv;

  { Pitch dispersion is only a supporting signal: in-row punctuation and the
    occasional wide glyph inflate the IQR even on a uniform CJK grid.  When the
    square fraction is very high the glyph shape alone is enough evidence for a
    fixed verdict, so the dispersion bar is relaxed; a wildly irregular advance
    (receipts, mixed digits and symbols) still fails. }
  fixedDisp := MaxDispersion;
  if squareFrac >= SquareHigh + 0.30 then
      fixedDisp := 1.0;

  if (squareFrac >= SquareHigh) and (medAr <= 1.15) and
     (dispersion <= fixedDisp) then
      Result := skFixed
  else if (squareFrac <= SquareLow) and (medAr >= ArWidth) then
      Result := skProportional
  else
      Result := skMixed;
end;

{ Short stable label for the per-line script verdict, used in diagnostic logs. }
function Script_Name(Script_: TTextDetectorScript): SystemString;
begin
  case Script_ of
    skFixed:
      Result := 'fixed';
    skProportional:
      Result := 'proportional';
    else
      Result := 'mixed';
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Union find over component indices                                           }
{ ---------------------------------------------------------------------------- }

function Find_Root(var Parent_: TDetectorIntArray; I: Integer): Integer;
var
  Root, Next_: Integer;
begin
  Root := I;
  while Parent_[Root] <> Root do
      Root := Parent_[Root];
  while Parent_[I] <> I do
    begin
      Next_ := Parent_[I];
      Parent_[I] := Root;
      I := Next_;
    end;
  Result := Root;
end;

procedure Union_Set(var Parent_: TDetectorIntArray; A, B: Integer);
var
  RA, RB: Integer;
begin
  RA := Find_Root(Parent_, A);
  RB := Find_Root(Parent_, B);
  if RA <> RB then
    begin
      { keep the smaller root so the result is deterministic }
      if RA < RB then
          Parent_[RB] := RA
      else
          Parent_[RA] := RB;
    end;
end;

{ ---------------------------------------------------------------------------- }
{ Lists                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TWordDataList.Create;
begin
  inherited Create;
end;

destructor TWordDataList.Destroy;
begin
  Clear;
  inherited Destroy;
end;

function TWordDataList.AddWordData(Box: TRectV2; WordRaster: TMRaster): PWordData;
var
  p: PWordData;
begin
  new(p);
  FillChar(p^, SizeOf(TWordData), 0);
  p^.CalibrateWordBox := Box;
  p^.DocumentWordBox := TV2R4.Init();
  p^.WordRaster := WordRaster;
  p^.L := nil;
  p^.R := nil;
  inherited Add(p);
  Result := p;
end;

procedure TWordDataList.Remove(p: PWordData);
begin
  Delete(IndexOf(p));
end;

procedure TWordDataList.Delete(index: Integer);
var
  p: PWordData;
begin
  if (index < 0) or (index >= Count) then
      exit;
  p := Items[index];
  DisposeObject(p^.WordRaster);
  Dispose(p);
  inherited Delete(index);
end;

procedure TWordDataList.Clear;
var
  p: PWordData;
  i: Integer;
begin
  for i := 0 to Count - 1 do
    begin
      p := Items[i];
      DisposeObject(p^.WordRaster);
      Dispose(p);
    end;
  inherited Clear;
end;

constructor TLineDataList.Create;
begin
  inherited Create;
  DocumentCalibrateRaster := nil;
  DocumentCalibrateV2Rect4 := TV2R4.Init();
  DocumentCalibrateAngle := 0;
  DocumentCalibrateRectV2 := ZeroRectV2;
  SourceRectV2 := ZeroRectV2;
  AnalysisScale := 1.0;
  SkewConfidence := 0;
  InkRatio := 0;
  Inverted := False;
  GlobalThreshold := 0;
  BinarizationTiles := 0;
end;

destructor TLineDataList.Destroy;
begin
  DisposeObject(DocumentCalibrateRaster);
  Clear;
  inherited Destroy;
end;

procedure TLineDataList.AddLineData(CalibrateBoundBox: TRectV2; LineRaster: TMRaster);
var
  p: PLineData;
begin
  new(p);
  FillChar(p^, SizeOf(TLineData), 0);
  p^.CalibrateLineBoundBox := CalibrateBoundBox;
  p^.DocumentLineBox := TV2R4.Init(CalibrateBoundBox);
  p^.LineRaster := LineRaster;
  p^.LineCalibrateRaster := nil;
  p^.WordList := TWordDataList.Create;
  p^.LineIndex := Count;
  p^.ColumnIndex := 0;
  p^.BlockIndex := -1;
  p^.RasterOrigin := Vec2(0, 0);
  inherited Add(p);
end;

procedure TLineDataList.Remove(p: PLineData);
begin
  Delete(IndexOf(p));
end;

procedure TLineDataList.Delete(index: Integer);
var
  p: PLineData;
begin
  if (index < 0) or (index >= Count) then
      exit;
  p := Items[index];
  DisposeObject(p^.LineRaster);
  DisposeObject(p^.LineCalibrateRaster);
  DisposeObject(p^.WordList);
  Dispose(p);
  inherited Delete(index);
end;

procedure TLineDataList.Clear;
var
  p: PLineData;
  i: Integer;
begin
  for i := 0 to Count - 1 do
    begin
      p := Items[i];
      DisposeObject(p^.LineRaster);
      DisposeObject(p^.LineCalibrateRaster);
      DisposeObject(p^.WordList);
      Dispose(p);
    end;
  inherited Clear;
end;

function TLineDataList.BuildOverlay(Source: TMRaster; LineColor, WordColor: TRColor): TMRaster;
var
  i, j: Integer;
begin
  Result := Source.clone;
  for i := 0 to Count - 1 do
    begin
      Result.DrawRect(Items[i]^.DocumentLineBox, LineColor);
      for j := 0 to Items[i]^.WordList.Count - 1 do
          Result.DrawRect(Items[i]^.WordList[j]^.DocumentWordBox, WordColor);
    end;
end;

function TLineDataList.ToText: SystemString;
var
  s: SystemString;
  i, j: Integer;
  p: PLineData;
begin
  s := Format('page=%d,%d analysis_scale=%.3f angle=%.2f skew_confidence=%.2f ink=%.3f inverted=%s threshold=%d tiles=%d lines=%d',
    [Round(RectWidth(SourceRectV2)), Round(RectHeight(SourceRectV2)), AnalysisScale,
    DocumentCalibrateAngle, SkewConfidence, InkRatio, BoolToStr(Inverted, True),
    GlobalThreshold, BinarizationTiles, Count]);
  for i := 0 to Count - 1 do
    begin
      p := Items[i];
      s := s + #13#10 + Format('line[%d] col=%d box=%.1f,%.1f-%.1f,%.1f chars=%d words=%d baseline=%.1f xheight=%.1f meanw=%.1f space=%.1f fill=%.2f conf=%.2f',
        [p^.LineIndex, p^.ColumnIndex,
        p^.DocumentLineBox.LeftTop[0], p^.DocumentLineBox.LeftTop[1],
        p^.DocumentLineBox.RightBottom[0], p^.DocumentLineBox.RightBottom[1],
        p^.CharCount, p^.WordCount, p^.Baseline, p^.XHeight, p^.MeanCharWidth, p^.SpaceWidth,
        p^.Fill, p^.Confidence]);
      for j := 0 to p^.WordList.Count - 1 do
          s := s + #13#10 + Format('  word[%d] box=%.1f,%.1f-%.1f,%.1f chars=%d ink=%d gap_before=%.1f',
          [j, p^.WordList[j]^.DocumentWordBox.LeftTop[0], p^.WordList[j]^.DocumentWordBox.LeftTop[1],
          p^.WordList[j]^.DocumentWordBox.RightBottom[0], p^.WordList[j]^.DocumentWordBox.RightBottom[1],
          p^.WordList[j]^.CharCount, p^.WordList[j]^.PixelSum, p^.WordList[j]^.GapBefore]);
    end;
  Result := s;
end;

{ ---------------------------------------------------------------------------- }
{ Options                                                                     }
{ ---------------------------------------------------------------------------- }

procedure TTextDetectorOptions.Init;
begin
  { 2.5 Mpx keeps a square page at the previous 1600 x 1600 budget while letting  }
  { wide pages keep their native width.                                        }
  AnalysisMaxPixels := 2500000;
  LineSIGMA := 1.2;
  LineSigmaGaussianKernelFactor := 3;

  Binarization := tbAuto;
  ThresholdTileSize := 96;
  ThresholdMinContrast := 0.28;
  Invert := tiAuto;

  DeskewEnabled := True;
  DeskewSampleSize := 640;
  DeskewMaxAngle := 12;
  DeskewAlphaStep := 0.5;
  DeskewMinVote := 0.3;
  DeskewMinLines := 3;
  DeskewMinAngle := 0.25;
  DeskewMinGain := 1.3;

  NoiseSuppressFactor := 0.30;
  LineGapFactor := 1.0;
  LineRowGapFactor := 1.8;
  LineMergeOverlapFactor := 0.5;
  LineSplitFactor := 1.9;
  { 0.45 rather than 0.25: a one pixel frame, a dashed border drawn by a scan or  }
  { a page rotation halo produces short bars that would otherwise be reported as }
  { text lines. Their height stays far below half of the real character height.  }
  LineMinHeightFactor := 0.45;
  LineMaxHeightFactor := 4.0;
  RuleSuppressFactor := 0.22;
  MinLinePixelSum := 8;
  WordDetectionEnabled := True;
  WordMode := twAuto;
  WordSpaceFactor := 0.18;
  WordMinPixelSum := 3;

  ScriptSquareHigh := 0.60;
  ScriptSquareLow := 0.30;
  ScriptArWidth := 1.30;
  ScriptPitchDispersion := 0.50;

  ColumnGapFactor := 2.5;
  SortRowToleranceFactor := 0.35;

  BlockLineGapFactor := 1.15;
  BlockOverlapRatio := 0.30;
  BlockHeightRatio := 1.60;
  BlockIndentFactor := 1.00;

  { Raster crops are document-resolution copies made per line and per word.  }
  { They are only useful to a downstream OCR step that wants the pixel strip,  }
  { and each copy scans the full-resolution document raster.  They therefore   }
  { default to off: detection itself never reads LineRaster/WordRaster, and a  }
  { high-res page spent ~20 s in the emit stage only to produce unused crops.  }
  BuildLineRaster := False;
  BuildWordRaster := False;
  BuildCalibrateRaster := False;
  RasterMargin := 2;

  Log_ := nil;
  Silent := False;
  DebugPath := '';
end;

procedure TTextDetectorOptions.Validate;
begin
  if AnalysisMaxPixels < 200000 then
      AnalysisMaxPixels := 200000;
  if AnalysisMaxPixels > 16000000 then
      AnalysisMaxPixels := 16000000;
  if (LineSIGMA < 0) or (LineSIGMA <> LineSIGMA) then
      LineSIGMA := 0;
  if LineSigmaGaussianKernelFactor < 1 then
      LineSigmaGaussianKernelFactor := 1;
  if LineSigmaGaussianKernelFactor > 15 then
      LineSigmaGaussianKernelFactor := 15;

  if ThresholdTileSize < 24 then
      ThresholdTileSize := 24;
  if ThresholdTileSize > 512 then
      ThresholdTileSize := 512;
  if (ThresholdMinContrast < 0) or (ThresholdMinContrast <> ThresholdMinContrast) then
      ThresholdMinContrast := 0;
  if ThresholdMinContrast > 1 then
      ThresholdMinContrast := 1;

  if DeskewSampleSize < 128 then
      DeskewSampleSize := 128;
  if DeskewSampleSize > 2048 then
      DeskewSampleSize := 2048;
  if DeskewMaxAngle < 0 then
      DeskewMaxAngle := -DeskewMaxAngle;
  if DeskewMaxAngle > 45 then
      DeskewMaxAngle := 45;
  if DeskewAlphaStep < 0.05 then
      DeskewAlphaStep := 0.05;
  if (DeskewMinVote < 0) or (DeskewMinVote > 1) or (DeskewMinVote <> DeskewMinVote) then
      DeskewMinVote := 0.3;
  if DeskewMinLines < 1 then
      DeskewMinLines := 1;
  if DeskewMinAngle < 0 then
      DeskewMinAngle := 0;
  if DeskewMinAngle > 5 then
      DeskewMinAngle := 5;
  if (DeskewMinGain < 1.0) or (DeskewMinGain <> DeskewMinGain) then
      DeskewMinGain := 1.3;
  if DeskewMinGain > 4.0 then
      DeskewMinGain := 4.0;

  if (NoiseSuppressFactor < 0.05) or (NoiseSuppressFactor <> NoiseSuppressFactor) then
      NoiseSuppressFactor := 0.05;
  if NoiseSuppressFactor > 2 then
      NoiseSuppressFactor := 2;
  if LineGapFactor <= 0 then
      LineGapFactor := 1.0;
  if LineGapFactor > 4 then
      LineGapFactor := 4;
  if LineRowGapFactor <= 0 then
      LineRowGapFactor := 1.8;
  if LineRowGapFactor > 6 then
      LineRowGapFactor := 6;
  if LineMergeOverlapFactor <= 0 then
      LineMergeOverlapFactor := 0.5;
  if LineMergeOverlapFactor > 1 then
      LineMergeOverlapFactor := 1;
  if LineSplitFactor < 1.2 then
      LineSplitFactor := 1.2;
  if LineMinHeightFactor <= 0 then
      LineMinHeightFactor := 0.25;
  if LineMaxHeightFactor < 1.5 then
      LineMaxHeightFactor := 1.5;
  if RuleSuppressFactor <= 0 then
      RuleSuppressFactor := 0.22;
  if RuleSuppressFactor > 1 then
      RuleSuppressFactor := 1;
  if MinLinePixelSum < 0 then
      MinLinePixelSum := 0;

  if WordSpaceFactor <= 0 then
      WordSpaceFactor := 0.18;
  if WordSpaceFactor > 1 then
      WordSpaceFactor := 1;
  if WordMinPixelSum < 0 then
      WordMinPixelSum := 0;

  if (ScriptSquareHigh < ScriptSquareLow) or (ScriptSquareHigh <> ScriptSquareHigh) then
      ScriptSquareHigh := 0.60;
  if ScriptSquareHigh > 1 then
      ScriptSquareHigh := 1;
  if (ScriptSquareLow < 0) or (ScriptSquareLow <> ScriptSquareLow) then
      ScriptSquareLow := 0.30;
  if ScriptSquareLow > ScriptSquareHigh then
      ScriptSquareLow := ScriptSquareHigh * 0.6;
  if (ScriptArWidth < 0.5) or (ScriptArWidth <> ScriptArWidth) then
      ScriptArWidth := 1.30;
  if ScriptArWidth > 4 then
      ScriptArWidth := 4;
  if (ScriptPitchDispersion <= 0) or (ScriptPitchDispersion <> ScriptPitchDispersion) then
      ScriptPitchDispersion := 0.50;
  if ScriptPitchDispersion > 3 then
      ScriptPitchDispersion := 3;

  if ColumnGapFactor <= 0 then
      ColumnGapFactor := 2.5;
  if SortRowToleranceFactor <= 0 then
      SortRowToleranceFactor := 0.35;
  if BlockLineGapFactor <= 0 then
      BlockLineGapFactor := 1.15;
  if BlockOverlapRatio <= 0 then
      BlockOverlapRatio := 0.30;
  if BlockOverlapRatio > 0.95 then
      BlockOverlapRatio := 0.95;
  if BlockHeightRatio <= 1 then
      BlockHeightRatio := 1.60;
  if BlockIndentFactor < 0 then
      BlockIndentFactor := 1.00;
  if BlockIndentFactor > 3 then
      BlockIndentFactor := 3;
  if RasterMargin < 0 then
      RasterMargin := 0;
  if RasterMargin > 64 then
      RasterMargin := 64;
  { A word crop lives inside its line crop, so enabling words implicitly needs  }
  { the line raster.                                                          }
  if BuildWordRaster then
      BuildLineRaster := True;
end;

{ ---------------------------------------------------------------------------- }
{ Otsu                                                                        }
{ ---------------------------------------------------------------------------- }

{ Classic Otsu over an arbitrary histogram: returns the highest level of the    }
{ dark class and the mean of each class.  Used for grey levels, for the gap      }
{ histogram that separates letter spacing from word spacing, and to decide      }
{ whether a tile is worth thresholding locally at all.                        }
function Otsu_Level_Stats(const Hist: array of Integer; Total: Integer;
  out MeanLow, MeanHigh: TGeoFloat): Integer;
var
  i, BinCount: Integer;
  SumAll, SumBack, WeightBack, WeightFore: Int64;
  MuBack, MuFore, Score, BestScore: TGeoFloat;
  RestSum, RestWeight: Int64;
begin
  MeanLow := 0;
  MeanHigh := 0;
  BinCount := length(Hist);
  Result := BinCount div 2;
  if (Total <= 0) or (BinCount < 2) then
      exit;
  SumAll := 0;
  for i := 0 to BinCount - 1 do
      SumAll := SumAll + Int64(i) * Hist[i];
  SumBack := 0;
  WeightBack := 0;
  BestScore := -1;
  for i := 0 to BinCount - 2 do
    begin
      WeightBack := WeightBack + Hist[i];
      SumBack := SumBack + Int64(i) * Hist[i];
      WeightFore := Total - WeightBack;
      if (WeightBack > 0) and (WeightFore > 0) then
        begin
          MuBack := SumBack / WeightBack;
          MuFore := (SumAll - SumBack) / WeightFore;
          Score := (MuFore - MuBack) * WeightBack * WeightFore;
          if Score > BestScore then
            begin
              BestScore := Score;
              Result := i;
            end;
        end;
    end;

  { means of the two classes at the winning level }
  RestSum := 0;
  RestWeight := 0;
  for i := 0 to Result do
    begin
      RestWeight := RestWeight + Hist[i];
      RestSum := RestSum + Int64(i) * Hist[i];
    end;
  if RestWeight > 0 then
      MeanLow := RestSum / RestWeight;
  if Total - RestWeight > 0 then
      MeanHigh := (SumAll - RestSum) / (Total - RestWeight);
end;

{ Level only, means discarded. }
function Otsu_Level(const Hist: array of Integer; Total: Integer): Integer;
var
  MeanLow, MeanHigh: TGeoFloat;
begin
  Result := Otsu_Level_Stats(Hist, Total, MeanLow, MeanHigh);
end;

{ ---------------------------------------------------------------------------- }
{ Binarization                                                                }
{ ---------------------------------------------------------------------------- }

{ Per tile Otsu with bilinearly interpolated thresholds.  A tile whose contrast }
{ is too low gets a level placed on the far side of its own paper, which is the  }
{ Tesseract fallback when a threshold rectangle is not reliable.               }
function Build_Ink_Binary(const Src: TMorphMath; const opt: TTextDetectorOptions;
  out Info: TDetectorBinarizeInfo): TMBin;
var
  W, H, X, Y, I, J, TX, TY: Integer;
  Hist: array [0 .. CHistBins - 1] of Integer;
  Total: Int64;
  GlobalLevel: Integer;
  TileSize, TilesX, TilesY: Integer;
  TileHist: array [0 .. CHistBins - 1] of Integer;
  TileTotal: Integer;
  TileLevel: TDetectorFloatArray;
  FMin, FMax, Contrast: TGeoFloat;
  Level, MeanLow, MeanHigh: TGeoFloat;
  TileSum, TileMean: TGeoFloat;
  GlobalMeanLow, GlobalMeanHigh, FlatDelta: TGeoFloat;
  FX, FY, WX, WY: TGeoFloat;
  T0, T1, T2, T3, Threshold: TGeoFloat;
  SampleInk, SampleTotal: Integer;
  Inverted: Boolean;
  V: TGeoFloat;
  ByteValue: Byte;
  LowWeight: Int64;
  PaperIsDark: Boolean;
begin
  W := Src.Width;
  H := Src.Height;
  Info.TilesX := 1;
  Info.TilesY := 1;
  Info.InkRatio := 0;
  Info.Inverted := False;
  Info.GlobalThreshold := 128;
  Info.Method := opt.Binarization;

  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        ByteValue := Round(Src[X, Y] * (CHistBins - 1));
        inc(Hist[ByteValue]);
      end;
  Total := Int64(W) * H;
  GlobalLevel := Otsu_Level_Stats(Hist, H * W, GlobalMeanLow, GlobalMeanHigh);
  Info.GlobalThreshold := Byte(GlobalLevel);
  { Which class holds the paper?  The dark class normally is the ink, but on an
    inverted page (light text on a dark ground) the dark class is the ground and
    it covers most of the sheet.  The flat tile rule below has to know, because
    a tile without ink must end up with an empty ink mask whichever side its
    ground is on. }
  LowWeight := 0;
  for I := 0 to GlobalLevel do
      LowWeight := LowWeight + Hist[I];
  PaperIsDark := LowWeight * 2 > Total;
  { Margin used for tiles that carry no ink at all: their own paper mean plus or }
  { minus a fraction of the page ink to paper separation.  A flat tile then      }
  { yields nothing, while a tile sitting in a dark illumination corner still     }
  { does not swallow its own paper.  Inheriting the page wide level was wrong    }
  { here, because on a page with a strong illumination ramp Otsu splits the      }
  { paper ramp itself and returns a level far above the darkest paper.          }
  { The sign of the margin follows the paper side.  Subtracting it on a dark      }
  { ground turned the level into zero, and "value <= 0" then marked only the     }
  { exactly zero pixels as ink; after the polarity flip every faintly non zero   }
  { pixel of that region became ink and the page grew a phantom text line.      }
  FlatDelta := Max(6.0, (GlobalMeanHigh - GlobalMeanLow) * 0.25);

  Result := TMBin.Create;
  Result.SetSize(W, H, False);

  if opt.Binarization in [tbAuto, tbTiledOtsu] then
    begin
      TileSize := opt.ThresholdTileSize;
      TilesX := Max(1, (W + TileSize - 1) div TileSize);
      TilesY := Max(1, (H + TileSize - 1) div TileSize);
      Info.TilesX := TilesX;
      Info.TilesY := TilesY;

      SetLength(TileLevel, TilesX * TilesY);
      for TY := 0 to TilesY - 1 do
        for TX := 0 to TilesX - 1 do
          begin
            FillChar(TileHist, SizeOf(TileHist), 0);
            TileTotal := 0;
            FMin := 1;
            FMax := 0;
            TileSum := 0;
            for Y := Max(0, TY * TileSize) to Min(H - 1, (TY + 1) * TileSize - 1) do
              for X := Max(0, TX * TileSize) to Min(W - 1, (TX + 1) * TileSize - 1) do
                begin
                  V := Src[X, Y];
                  inc(TileHist[Round(V * (CHistBins - 1))]);
                  inc(TileTotal);
                  TileSum := TileSum + V;
                  if V < FMin then
                      FMin := V;
                  if V > FMax then
                      FMax := V;
                end;
            Contrast := FMax - FMin;
            { A tile is worth thresholding on its own only when its histogram     }
            { really has an ink class and a paper class.  The pixel range is not   }
            { enough evidence: a tile that contains nothing but an illumination    }
            { gradient has a wide range too, and Otsu would cut the gradient in    }
            { half, turning half of the paper into ink.  Comparing the two class   }
            { means separates the cases correctly, because paper and ink are far   }
            { apart while two shades of paper are not.                            }
            Level := Otsu_Level_Stats(TileHist, TileTotal, MeanLow, MeanHigh);
            if (TileTotal > 0) and (Contrast >= opt.ThresholdMinContrast) and
              ((MeanHigh - MeanLow) >= opt.ThresholdMinContrast * (CHistBins - 1)) then
                TileLevel[TY * TilesX + TX] := Level
            else
              begin
                { No ink family in this tile, so the level has to be pushed to the }
                { far side of this tile's own paper: below the paper when the      }
                { ground is light, above it when the ground is dark.  Either way the }
                { tile ends up with an empty ink mask after the polarity decision. }
                TileMean := 0;
                if TileTotal > 0 then
                    TileMean := TileSum / TileTotal * (CHistBins - 1);
                if PaperIsDark then
                    TileLevel[TY * TilesX + TX] := Min(CHistBins - 1, TileMean + FlatDelta)
                else
                    TileLevel[TY * TilesX + TX] := Max(0, TileMean - FlatDelta);
              end;
          end;

      // threshold surface: bilinear between tile centres, edges replicated
      for Y := 0 to H - 1 do
        begin
          FY := Y / TileSize - 0.5;
          if FY < 0 then
              FY := 0;
          I := Trunc(FY);
          WY := FY - I;
          if I >= TilesY - 1 then
            begin
              I := TilesY - 1;
              WY := 0;
            end;
          J := Min(I + 1, TilesY - 1);

          for X := 0 to W - 1 do
            begin
              FX := X / TileSize - 0.5;
              if FX < 0 then
                  FX := 0;
              TX := Trunc(FX);
              WX := FX - TX;
              if TX >= TilesX - 1 then
                begin
                  TX := TilesX - 1;
                  WX := 0;
                end;
              TY := Min(TX + 1, TilesX - 1);

              T0 := TileLevel[I * TilesX + TX];
              T1 := TileLevel[I * TilesX + TY];
              T2 := TileLevel[J * TilesX + TX];
              T3 := TileLevel[J * TilesX + TY];
              Threshold := (T0 * (1 - WX) + T1 * WX) * (1 - WY) + (T2 * (1 - WX) + T3 * WX) * WY;
              Result[X, Y] := Src[X, Y] * (CHistBins - 1) <= Threshold;
            end;
        end;
    end
  else if opt.Binarization = tbGlobalOtsu then
    begin
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
            Result[X, Y] := Src[X, Y] * (CHistBins - 1) <= GlobalLevel;
    end
  else
    begin
      { Bernsen answers "brighter than the local mid grey", so the result is     }
      { inverted to obtain ink.  The radius follows the image size.              }
      DisposeObject(Result);
      Result := Src.Binarization_Bernsen(Max(2, Max(W, H) div 32), opt.ThresholdMinContrast * 0.55);
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
            Result[X, Y] := not Result[X, Y];
    end;

  SampleInk := 0;
  SampleTotal := 0;
  for Y := 0 to H - 1 do
      if (Y mod 4) = 0 then
        for X := 0 to W - 1 do
            if (X mod 4) = 0 then
              begin
                inc(SampleTotal);
                if Result[X, Y] then
                    inc(SampleInk);
              end;

  Inverted := False;
  if SampleTotal > 0 then
      case opt.Invert of
        tiAuto: Inverted := (SampleInk / SampleTotal) > 0.5;
        tiDarkText: Inverted := False;
        tiLightText: Inverted := True;
      end;

  if Inverted then
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
          Result[X, Y] := not Result[X, Y];

  Info.Inverted := Inverted;
  if Total > 0 then
      Info.InkRatio := Result.ValueSum(True) / Total;
end;

{ ---------------------------------------------------------------------------- }
{ Connected components                                                        }
{ ---------------------------------------------------------------------------- }

{ Labelling is delegated to the library segmentation, which already groups the  }
{ True pixels of a binarization and caches each pool bounding box and ink count: }
{ exactly the blob list Tesseract calls outlines.                             }
{ Connected component labelling.                                              }
{                                                                            }
{ Runs of ink are extracted row by row and merged with the runs of the row     }
{ above when their horizontal extents touch (8 connectivity, so diagonal       }
{ strokes stay in one blob).  The result is one entry per blob with its exact   }
{ inclusive bounding box and its ink pixel count.                             }
{                                                                            }
{ This replaces TMorphologySegmentation here on purpose: that component is      }
{ correct but slow, because ClassifyMapFillVacancy re-labels the whole page     }
{ repeatedly until no gap is closed, which cost 3.9 s on a 1400x900 page        }
{ against 8 ms for this pass. It also expands every pool box by one pixel,      }
{ which inflated the reported line boxes.                                     }
function Build_Components(const Bin: TMBin; MinPixelSum: Integer): TDetectorComponentArray;
var
  Runs: TDetectorRunArray;
  Parent_: TDetectorIntArray;
  LabelSum, MinX_, MinY_, MaxX_, MaxY_, SumLen, Interior: TDetectorIntArray;
  LabelCount, RunIdx, RowStart, RowEnd, CurStart, PrevIdx: Integer;
  X, Y, RunX0, RunX1, Root, J, BoxW, BoxH, BandK, X0_, X1_: Integer;
begin
  SetLength(Result, 0);
  SetLength(Runs, 0);
  SetLength(Parent_, 0);
  LabelCount := 0;
  RowStart := 0;
  RowEnd := 0;

  for Y := 0 to Bin.Height - 1 do
    begin
      CurStart := length(Runs);
      X := 0;
      while X < Bin.Width do
        begin
          if not Bin[X, Y] then
            begin
              inc(X);
              continue;
            end;
          RunX0 := X;
          while (X < Bin.Width) and Bin[X, Y] do
              inc(X);
          RunX1 := X - 1;

          RunIdx := length(Runs);
          SetLength(Runs, RunIdx + 1);
          Runs[RunIdx].Y := Y;
          Runs[RunIdx].X0 := RunX0;
          Runs[RunIdx].X1 := RunX1;
          Runs[RunIdx].Label_ := -1;

          { merge with every touching run of the previous row }
          PrevIdx := RowStart;
          while (PrevIdx < RowEnd) and (Runs[PrevIdx].X1 < RunX0 - 1) do
              inc(PrevIdx);
          while (PrevIdx < RowEnd) and (Runs[PrevIdx].X0 <= RunX1 + 1) do
            begin
              if Runs[RunIdx].Label_ < 0 then
                  Runs[RunIdx].Label_ := Runs[PrevIdx].Label_
              else
                  Union_Set(Parent_, Runs[RunIdx].Label_, Runs[PrevIdx].Label_);
              inc(PrevIdx);
            end;

          if Runs[RunIdx].Label_ < 0 then
            begin
              Runs[RunIdx].Label_ := LabelCount;
              SetLength(Parent_, LabelCount + 1);
              Parent_[LabelCount] := LabelCount;
              inc(LabelCount);
            end;
        end;
      RowStart := CurStart;
      RowEnd := length(Runs);
    end;

  if LabelCount = 0 then
      exit;

  SetLength(LabelSum, LabelCount);
  SetLength(MinX_, LabelCount);
  SetLength(MinY_, LabelCount);
  SetLength(MaxX_, LabelCount);
  SetLength(MaxY_, LabelCount);
  SetLength(SumLen, LabelCount);
  SetLength(Interior, LabelCount);
  for J := 0 to LabelCount - 1 do
    begin
      MinX_[J] := MaxInt;
      MinY_[J] := MaxInt;
      MaxX_[J] := -1;
      MaxY_[J] := -1;
      SumLen[J] := 0;
      Interior[J] := 0;
    end;

  for J := 0 to length(Runs) - 1 do
    begin
      Root := Find_Root(Parent_, Runs[J].Label_);
      if Runs[J].X0 < MinX_[Root] then
          MinX_[Root] := Runs[J].X0;
      if Runs[J].X1 > MaxX_[Root] then
          MaxX_[Root] := Runs[J].X1;
      if Runs[J].Y < MinY_[Root] then
          MinY_[Root] := Runs[J].Y;
      if Runs[J].Y > MaxY_[Root] then
          MaxY_[Root] := Runs[J].Y;
      inc(SumLen[Root], Runs[J].X1 - Runs[J].X0 + 1);
    end;

  { Second pass: count the ink that sits away from the border of the box.  A   }
  { page frame, a scanner edge or a picture border is a closed ring, so its     }
  { border-free ink is exactly zero, while every real glyph has some.          }
  for J := 0 to length(Runs) - 1 do
    begin
      Root := Find_Root(Parent_, Runs[J].Label_);
      BoxW := MaxX_[Root] - MinX_[Root];
      BoxH := MaxY_[Root] - MinY_[Root];
      BandK := Min(3, Min(BoxW, BoxH) div 8);
      if BandK < 1 then
          continue;
      if (Runs[J].Y < MinY_[Root] + BandK) or (Runs[J].Y > MaxY_[Root] - BandK) then
          continue;
      X0_ := Max(MinX_[Root] + BandK, Runs[J].X0);
      X1_ := Min(MaxX_[Root] - BandK, Runs[J].X1);
      if X1_ >= X0_ then
          inc(Interior[Root], X1_ - X0_ + 1);
    end;

  J := 0;
  SetLength(Result, LabelCount);
  for RunIdx := 0 to LabelCount - 1 do
      if (SumLen[RunIdx] >= MinPixelSum) and (MaxX_[RunIdx] > MinX_[RunIdx]) then
        begin
          Result[J].Bounds := RectV2(MinX_[RunIdx], MinY_[RunIdx], MaxX_[RunIdx], MaxY_[RunIdx]);
          Result[J].PixelSum := SumLen[RunIdx];
          Result[J].InteriorSum := Interior[RunIdx];
          inc(J);
        end;
  SetLength(Result, J);
end;

{ A page frame, a scanner edge or a picture border is a closed ring: its ink is
  a narrow band along its own bounding box and nothing at all in the middle.
  Several glyphs are hollow too ('o', 'O', '0', the CJK body), so being hollow
  is not enough.  A ring is rejected only when it is also far longer than it is
  thick: its ink divided by the box perimeter gives twice the stroke width,
  and no character is 12 strokes long on its short side.  Dropping such a ring
  early matters because it is a single huge component whose box covers the
  whole page; left in place it becomes a "line" and it also poisons the
  reference character height, after which every size test fails. }
function Is_Thin_Ring(const C: TDetectorComponent): Boolean;
var
  W_, H_, Stroke: TGeoFloat;
begin
  Result := False;
  if C.InteriorSum > 0 then
      exit;
  W_ := C.Bounds[1, 0] - C.Bounds[0, 0];
  H_ := C.Bounds[1, 1] - C.Bounds[0, 1];
  if (W_ < 8) or (H_ < 8) then
      exit;
  { ring ink is about 2 * stroke * (W + H), so this is twice the stroke width }
  Stroke := C.PixelSum / (W_ + H_);
  if Stroke <= 0 then
      exit;
  Result := Min(W_, H_) >= 12 * Stroke;
end;

{ Picture and diagram block rejection.

  A scanned page can carry a portrait, a logo, a shaded diagram or a table
  image that binarizes into one dense blob.  Such a blob is never a glyph, but
  left in place it does two kinds of damage: its ink mass pulls the reference
  character height estimate up to its own size, after which every glyph size
  test is measured against the wrong scale; and it is then emitted as a text
  line of its own.

  The test is stated against the page geometry, not against a character
  height: on a rotated or noisy page most components are fragments, so any
  height derived from them is itself untrustworthy, while a picture block is
  still large in absolute page terms and usually filled well above glyph
  density.  A real heading component is at most a few glyphs wide, far below
  three percent of the page area. }
function Is_Picture_Blob(const C: TDetectorComponent; PageW, PageH: TGeoFloat): Boolean;
var
  W_, H_, Area, PageArea, Fill: TGeoFloat;
begin
  Result := False;
  if (PageW <= 0) or (PageH <= 0) then
      exit;
  W_ := C.Bounds[1, 0] - C.Bounds[0, 0];
  H_ := C.Bounds[1, 1] - C.Bounds[0, 1];
  if (W_ < 4) or (H_ < 4) then
      exit;
  Area := W_ * H_;
  PageArea := PageW * PageH;
  Fill := Ratio_Of(C.PixelSum, Area);
  { A block covering a third of the page in both directions is structural.    }
  { The absolute side floor keeps a whole-text block on a tiny thumbnail page  }
  { from being mistaken for one.                                               }
  if (W_ > PageW * 0.30) and (H_ > PageH * 0.30) and (W_ > 24) and (H_ > 24) then
    begin
      Result := True;
      exit;
    end;
  { A dense block larger than three percent of the page area.  Glyph clusters  }
  { stay below this density, and the side floor protects thumbnail pages.      }
  if (Area > PageArea * 0.03) and (Fill > 0.30) and (W_ > 16) and (H_ > 16) then
      Result := True;
end;

{ A band qualifies as a text line only when most of its ink comes from glyph  shaped blobs.  A glyph reaches at least a third of the reference height and
  does not tower over it, while the leftovers that fake a line - page frame
  dashes, rules, specks, vector art fragments - are short or flat.  The test
  is stated on ink rather than on blob count on purpose: heavy anti aliasing
  and low scan resolution merge a whole word into one blob, and such a blob is
  still reference sized and therefore text like.  Punctuation taller than the
  clause ("." or a comma) is a small fraction of the line ink, so the "most of
  the ink" formulation is what makes the test usable. }
function Is_Text_Like(const C: TDetectorComponent; XHeight: TGeoFloat): Boolean;
var
  H_: TGeoFloat;
begin
  H_ := C.Bounds[1, 1] - C.Bounds[0, 1];
  Result := (H_ >= XHeight * 0.33) and (H_ <= XHeight * 2.5);
end;

{ Small solid blob that the size gates would otherwise drop outright: a CJK
  full-stop, comma, colon, enumeration mark, decimal point or a Latin dot.  It
  is parked as a pending member and reattached to a line after the bands are
  formed.  Sparse specks, elongated bars and large glyphs still fail here. }
function Is_Punctuation_Candidate(const C: TDetectorComponent; XHeight: TGeoFloat): Boolean;
var
  w, h, fill, aspect: TGeoFloat;
begin
  Result := False;
  if XHeight <= 0 then
      exit;
  w := RectWidth(C.Bounds);
  h := RectHeight(C.Bounds);
  if (w < 1) or (h < 1) then
      exit;
  { The mark must be clearly smaller than a glyph: a fragmented letter piece
    keeps a near x-height box and must stay out of the punctuation pool. }
  if (w > XHeight * 0.40) or (h > XHeight * 0.40) then
      exit;
  if C.PixelSum < 2 then
      exit;
  fill := Ratio_Of(C.PixelSum, Max(1.0, w * h));
  if fill < 0.50 then
      exit;
  aspect := Max(w, h) / Max(1.0, Min(w, h));
  if aspect > 1.8 then
      exit;
  Result := True;
end;

{ ---------------------------------------------------------------------------- }
{ Skew detection                                                              }
{ ---------------------------------------------------------------------------- }

{ Concentration of the ink profile along a slanted row direction: the ink is  }
{ accumulated into bins of "distance from a slanted origin" and the sharpness   }
{ is the sum of the squared bin counts.  A straight page puts its ink into a    }
{ few row bins, a skewed page smears the same ink over twice as many bins, so   }
{ comparing the value at zero slope with the value at the estimated slope tells }
{ whether the estimated rotation really straightens the page.  This is the cheap }
{ form of hypothesis validation that Tesseract applies before it trusts a skew  }
{ estimate, and it is what stops a straight page from being rotated by the      }
{ fraction of a degree that a raster resampling artefact suggests.             }
function Slope_Sharpness(const Bin: TMBin; SlopeDeg: TGeoFloat): TGeoFloat;
var
  X, Y, R, Bins: Integer;
  CA, SA, Offset: TGeoFloat;
  Hist: TDetectorFloatArray;
begin
  CA := Cos(SlopeDeg * Pi / 180);
  SA := Sin(SlopeDeg * Pi / 180);
  Offset := Abs(SA) * Bin.Width + 2;
  Bins := Bin.Height + Ceil(Abs(SA) * Bin.Width) + 4;
  SetLength(Hist, Bins);
  for Y := 0 to Bin.Height - 1 do
    for X := 0 to Bin.Width - 1 do
      if Bin[X, Y] then
        begin
          R := Round(Y * CA - X * SA + Offset);
          if (R >= 0) and (R < Bins) then
              Hist[R] := Hist[R] + 1;
        end;
  Result := 0;
  for R := 0 to Bins - 1 do
      Result := Result + Hist[R] * Hist[R];
end;

{ Hough based skew estimate following Tesseract's deskew: dilate the ink        }
{ horizontally so characters merge into bars, accumulate lines, take the robust }
{ mean of the strongest families and reject outliers.                          }
function Detect_Skew_Angle(const Work: TMRaster; const opt: TTextDetectorOptions;
  out Confidence: TGeoFloat): TGeoFloat;
var
  Sample, Sample2: TMRaster;
  Morph: TMorphMath;
  Bin, Bars: TMBin;
  Info: TDetectorBinarizeInfo;
  Comps: TDetectorComponentArray;
  Heights_: TDetectorIntArray;
  HEst, I, W2, H2, BarWidth, MaxWork: Integer;
  Best: THoughLineArry;
  Alphas: TDetectorFloatArray;
  Weights: TDetectorFloatArray;
  Distances: TDetectorFloatArray;
  MedianAlpha, Refined, WeightSum, SharpBefore, SharpAfter: TGeoFloat;
  Collected, CollectedVotes, MaxCount, RowCount, MinimumRows: Integer;
  SampleOpt: TTextDetectorOptions;
  ScaleFactor: TGeoFloat;
begin
  Result := 0;
  Confidence := 0;

  if (Work.Width < 32) or (Work.Height < 32) then
      exit;

  ScaleFactor := Min(1.0, opt.DeskewSampleSize / Max(Work.Width, Work.Height));
  if ScaleFactor >= 1.0 then
      Sample := Work.clone
  else
    begin
      W2 := Max(16, Round(Work.Width * ScaleFactor));
      H2 := Max(16, Round(Work.Height * ScaleFactor));
      Sample := Work.FitScaleAsNew(W2, H2);
    end;

  SampleOpt := opt;
  SampleOpt.Binarization := tbAuto;
  SampleOpt.ThresholdTileSize := Max(24, Round(opt.ThresholdTileSize * ScaleFactor));
  SampleOpt.LineSIGMA := 0;
  SampleOpt.Silent := True;

  Morph := Sample.BuildMorphomatics(mpYIQ_Y);
  try
    Bin := Build_Ink_Binary(Morph, SampleOpt, Info);
  finally
    DisposeObject(Morph);
  end;

  Comps := Build_Components(Bin, 1);
  if length(Comps) < 3 then
    begin
      DisposeObject(Bin);
      DisposeObject(Sample);
      exit;
    end;

  HEst := Estimate_Char_Height(Comps);
  if HEst < 2 then
      HEst := 2;

  { A page whose text forms one single row cannot support a skew estimate:      }
  { the strokes of the few glyphs still vote for a long line in the accumulator,  }
  { and a fraction of a degree is reported with full confidence.  The estimate    }
  { is therefore additionally required to rest on several distinct rows, told    }
  { apart by the Hough distance, which is the offset of the line from the        }
  { origin.  Tesseract has the same weakness and guards it by requiring enough   }
  { long lines; the distance test is the sharper form of the same idea.        }
  MinimumRows := opt.DeskewMinLines;

  Bars := Bin.clone;
  BarWidth := Max(3, Round(HEst * 1.2));
  Bars.Dilatation(BarWidth, 1);
  Best := Bars.BuildHoughLine(opt.DeskewMaxAngle, opt.DeskewAlphaStep, 32);
  DisposeObject(Bars);

  if length(Best) = 0 then
    begin
      DisposeObject(Bin);
      DisposeObject(Sample);
      exit;
    end;

  MaxCount := 1;
  for I := 0 to length(Best) - 1 do
      if Best[I].Count > MaxCount then
          MaxCount := Best[I].Count;

  SetLength(Alphas, length(Best));
  SetLength(Weights, length(Best));
  SetLength(Distances, length(Best));
  Collected := 0;
  CollectedVotes := 0;
  for I := 0 to length(Best) - 1 do
      if (Best[I].Count >= opt.DeskewMinVote * MaxCount) and (Best[I].Count > 0) then
        begin
          Alphas[Collected] := Best[I].alpha;
          Weights[Collected] := Best[I].Count;
          Distances[Collected] := Best[I].Distance;
          inc(CollectedVotes, Best[I].Count);
          inc(Collected);
        end;
  SetLength(Alphas, Collected);
  SetLength(Weights, Collected);
  SetLength(Distances, Collected);

  { Count the rows the accepted lines belong to: distances are sorted and a new  }
  { row starts whenever the gap exceeds one character height.                   }
  RowCount := 0;
  if Collected > 0 then
    begin
      Sort_Floats(Distances);
      RowCount := 1;
      for I := 1 to Collected - 1 do
          if Distances[I] - Distances[I - 1] > HEst * 1.2 then
              inc(RowCount);
    end;
  InternalLog(opt, Format('skew lines=%d rows=%d', [Collected, RowCount]));

  if (Collected < opt.DeskewMinLines) or (RowCount < MinimumRows) then
    begin
      SetLength(Best, 0);
      exit;
    end;

  MedianAlpha := Median_Float(Alphas);
  Refined := 0;
  WeightSum := 0;
  for I := 0 to Collected - 1 do
      if Abs(Alphas[I] - MedianAlpha) <= 1.5 then
        begin
          Refined := Refined + Alphas[I] * Weights[I];
          WeightSum := WeightSum + Weights[I];
        end;
  if WeightSum <= 0 then
    begin
      SetLength(Best, 0);
      DisposeObject(Bin);
      DisposeObject(Sample);
      exit;
    end;

  Refined := Refined / WeightSum;

  { Hypothesis validation.  The rotation is accepted only when it measurably     }
  { sharpens the row profile of the very sample the estimate came from; otherwise }
  { the page is declared straight.  A straight page must not be rotated by the    }
  { fraction of a degree that a resampling artefact of the Hough accumulator      }
  { suggests, because every later box and word cut inherits that error. The     }
  { gain threshold lives in the options so the calibration stays adjustable.     }
  SharpBefore := Slope_Sharpness(Bin, 0);
  SharpAfter := Slope_Sharpness(Bin, Refined);
  DisposeObject(Bin);
  DisposeObject(Sample);
  InternalLog(opt, Format('skew refine=%.2f sharp zero=%.4g tilted=%.4g gain=%.2f',
    [Refined, SharpBefore, SharpAfter, Ratio_Of(SharpAfter, SharpBefore)]));

  Confidence := Min(1.0, (Collected / 6.0) * (CollectedVotes / (MaxCount * Collected)));

  { The Hough alpha is the direction of the text rows; the page has to be rotated }
  { by the opposite angle to straighten them.                                   }
  Result := -Refined;
  if SharpAfter < SharpBefore * opt.DeskewMinGain then
    begin
      Result := 0;
      Confidence := 0;
    end;
  SetLength(Best, 0);
end;

{ ---------------------------------------------------------------------------- }
{ Band splitting                                                              }
{ ---------------------------------------------------------------------------- }

{ Splits a band that still contains several text rows.  The cut goes to the     }
{ emptiest row of the middle part, which is how Tesseract separates rows that   }
{ a morphological merge joined through a descender.                            }
procedure Split_Band_By_Rows(const Bin: TMBin; const Band: TRectV2; XHeight: TGeoFloat;
  Depth: Integer; var Out_: TDetectorBandArray);
var
  Y, Y0, Y1, BestY, RowInk, BestInk, MaxInk, MidFrom, MidTo: Integer;
  LineLeft, LineRight: Integer;
  Sub: TDetectorBand;
begin
  Y0 := Max(0, Floor(Band[0, 1]));
  Y1 := Min(Bin.Height - 1, Ceil(Band[1, 1]));
  LineLeft := Max(0, Floor(Band[0, 0]));
  LineRight := Min(Bin.Width - 1, Ceil(Band[1, 0]));

  if (Depth <= 0) or ((Y1 - Y0 + 1) < 2 * XHeight) or (LineRight <= LineLeft) then
    begin
      SetLength(Out_, length(Out_) + 1);
      Out_[high(Out_)].Bounds := Band;
      Out_[high(Out_)].Members := nil;
      exit;
    end;

  MidFrom := Y0 + Round((Y1 - Y0) * 0.3);
  MidTo := Y0 + Round((Y1 - Y0) * 0.7);
  BestY := -1;
  BestInk := MaxInt;
  MaxInk := 1;
  for Y := Y0 to Y1 do
    begin
      RowInk := Bin.LineHitSum(LineLeft, Y, LineRight, Y, True, True);
      if RowInk > MaxInk then
          MaxInk := RowInk;
      if (Y >= MidFrom) and (Y <= MidTo) and (RowInk < BestInk) then
        begin
          BestInk := RowInk;
          BestY := Y;
        end;
    end;

  if (BestY < 0) or (BestInk > MaxInk * 0.15) then
    begin
      SetLength(Out_, length(Out_) + 1);
      Out_[high(Out_)].Bounds := Band;
      Out_[high(Out_)].Members := nil;
      exit;
    end;

  Sub.Members := nil;
  Sub.Bounds := RectV2(Band[0, 0], Band[0, 1], Band[1, 0], BestY - 1);
  Split_Band_By_Rows(Bin, Sub.Bounds, XHeight, Depth - 1, Out_);
  Sub.Bounds := RectV2(Band[0, 0], BestY + 1, Band[1, 0], Band[1, 1]);
  Split_Band_By_Rows(Bin, Sub.Bounds, XHeight, Depth - 1, Out_);
end;

{ ---------------------------------------------------------------------------- }
{ Main pipeline                                                               }
{ ---------------------------------------------------------------------------- }

function DocumentTextDetector(InputRaster: TMRaster; const opt: PTextDetectorOptions): TLineDataList;
var
  O: TTextDetectorOptions;
  Doc, Work, Desk, DocDesk, CropRaster: TMRaster;  WorkMorph: TMorphMath;
  WorkBin: TMBin;
  Info: TDetectorBinarizeInfo;
  DocW, DocH, WorkW, WorkH, SX_, SY_: Integer;
  DocPixels: Int64;
  WorkScale: TGeoFloat;
  ScaleX, ScaleY: TGeoFloat;
  A_WorkToDoc, A_WorkToDesk, A_DeskToDoc, A_DocToDocDesk: TDetectorAffine;
  Angle, SkewConf, DocScale: TGeoFloat;
  Comps: TDetectorComponentArray;
  Pending: TDetectorComponentArray;
  Heights_: TDetectorIntArray;
  XHeightRef, LineXHeight: Integer;
  Parent_, Order, Roots, RootSlot: TDetectorIntArray;
  Keys: TDetectorKeyArray;
  Bands, SplitBands: TDetectorBandArray;
  I, J, K, L, M, Root, Slot, L0, K0, bestBand, PendingBase, PendingCount: Integer;
  OrderExt: TDetectorIntArray;
  A, B_: TRectV2;
  Overlap, MinH, Gap, MaxGap, RowMaxGap, BandH, BandW, MaxBandWidth: TGeoFloat;
  px, py, vTop, vBot, hL, hR, ov, bestOv: TGeoFloat;
  MinPix, NeedRaster: Boolean;
  MinPixInt: Integer;
  QuadWork, QuadDoc: TV2R4;
  BoundWork, BoundDoc: TRectV2;
  MarginF, MinGutter, RowTol, TopV: TGeoFloat;
  DocBounds, LineRect, CropRect, ClipRect, ColMaskRect: TRectV2;
  LineOrigin, CropOrigin: TVec2;
  LinePtr: PLineData;
  WordPtr: PWordData;
  CompOrder: TDetectorIntArray;
  Gaps: TDetectorFloatArray;
  BandOrder: TDetectorOrderArray;
  BandGaps: TDetectorGapArrays;
  GlobalSpace: TGeoFloat;
  BandIdx, Violations: Integer;
  Absorbed: TDetectorBoolArray;
  Cx, Cy: TGeoFloat;
  TMark, TStart: TDateTime;
  TotalMs: Integer;
  SpaceThreshold, GapBeforeV: TGeoFloat;
  WordStart, WordEnd, Wi, Wj, WordsMade: Integer;
  WordRect: TRectV2;
  WordSumPix: TGeoFloat;
  RetrySplit: Integer;
  MaxCompHeight, MaxMembers, HistBest, BestCount: Integer;
  HeightHist: TDetectorIntArray;
  BottomHist: TDetectorIntArray;
  BaselineRel, XHeightLine, SumPix, SumArea: TGeoFloat;
  TextPix: TGeoFloat;
  CompWidths: TDetectorFloatArray;
  TextLike, TotalMembers: Integer;
  LineScript: TTextDetectorScript;
  SplitCharacter: Boolean;
  SqFrac, ArMed, Disp, AdvMed: TGeoFloat;
  ColMask: array of Byte;
  GutterRuns: TDetectorIntArray;
  ColIndex, ColCount: Integer;
  KeyI: Int64;
  LineCount: Integer;
  DbgGaps: SystemString;
  // --- H2 diagnostic: band-limited white-run gap, page accumulators (no split) ---
  H2_BnT, H2_BnW, H2_WnT, H2_WnW, H2_Na: Integer;
  H2_BsT, H2_BsW, H2_WsT, H2_WsW: TGeoFloat;
  H2K, H2Y0, H2Y1, H2Ink: Integer;
  H2X, H2Y: Integer;
  H2B, H2W: TGeoFloat;
  H2HasInk: Boolean;
  // --- Step D: line -> block/paragraph grouping (geometry only) --------------
  BlkId, BlkPrev, I2, BlkCount, BlkLines, BlkMaxLines: Integer;
  BlkPrevRect: TRectV2;
  BlkPrevXH, BlkPrevCol: Integer;
  BlkOv, BlkGapV, BlkWMin, BlkHRat: TGeoFloat;
  CurRect: TRectV2;
  BlockPtr: PLineData;
  PrevBlockPtr: PLineData;
  BlkLeftBase, BlkWidthBase, CurWidth, BlkIndent: TGeoFloat;
  BlkIndentBreaks: Integer;
  BlkIndentBreak: Boolean;

  { Adds the components From_ .. To_ of CompOrder as one word of LinePtr. }
  procedure Emit_Word(From_, To_: Integer);
  var
    k2: Integer;
    w, a2: TRectV2;
    ink: Integer;
    area: TGeoFloat;
    gp: TGeoFloat;
  begin
    w := Comps[CompOrder[From_]].Bounds;
    ink := 0;
    for k2 := From_ to To_ do
      begin
        a2 := Comps[CompOrder[k2]].Bounds;
        w := RectV2(Min(w[0, 0], a2[0, 0]), Min(w[0, 1], a2[0, 1]),
          Max(w[1, 0], a2[1, 0]), Max(w[1, 1], a2[1, 1]));
        ink := ink + Comps[CompOrder[k2]].PixelSum;
      end;
    if ink < O.WordMinPixelSum then
        exit;
    { GapBefore is recomputed from the current CompOrder neighbours rather than
      the pre-pass Gaps array: after the fixed-line pending refill the order has
      extra inserted components, so the old slot index no longer lines up and
      reading Gaps[From_-1] could index past the array. }
    if From_ > 0 then
        gp := Max(0, Comps[CompOrder[From_]].Bounds[0, 0] -
            Comps[CompOrder[From_ - 1]].Bounds[1, 0])
    else
        gp := 0;
    WordPtr := LinePtr^.WordList.AddWordData(RectV2(0, 0, 0, 0), nil);
    WordPtr^.Line_ := LinePtr;
    WordPtr^.WordIndex := WordsMade;
    WordPtr^.CharCount := To_ - From_ + 1;
    WordPtr^.PixelSum := ink;
    area := Max(1, RectWidth(w) * RectHeight(w));
    WordPtr^.Fill := Min(1.0, ink / area);
    WordPtr^.GapBefore := gp * DocScale;
    WordPtr^.DocumentWordBox := A_DeskToDoc.MapRect(w);
    inc(WordsMade);
  end;

begin
  O := opt^;
  O.Validate;
  TMark := Now;
  TStart := TMark;

  Result := TLineDataList.Create;
  H2_BnT := 0; H2_BnW := 0; H2_WnT := 0; H2_WnW := 0; H2_Na := 0;
  H2_BsT := 0; H2_BsW := 0; H2_WsT := 0; H2_WsW := 0;
  Doc := InputRaster;
  if (Doc = nil) or Doc.Empty then
    begin
      InternalLog(O, 'empty input raster');
      exit;
    end;

  DocW := Doc.Width;
  DocH := Doc.Height;
  Result.SourceRectV2 := Doc.BoundsRectV20;

  // ---- analysis scale -------------------------------------------------------
  { The working raster is chosen so that its pixel count, not its longest side,  }
  { stays inside the budget.  Bounding the side length penalised panoramic      }
  { pages twice: they were shrunk until the pixel gap between two words was      }
  { about to vanish, which is exactly the signal the word splitter needs.       }
  DocPixels := Int64(DocW) * DocH;
  if DocPixels <= O.AnalysisMaxPixels then
    begin
      WorkW := DocW;
      WorkH := DocH;
    end
  else
    begin
      WorkScale := Sqrt(O.AnalysisMaxPixels / DocPixels);
      WorkW := Max(8, Round(DocW * WorkScale));
      WorkH := Max(8, Round(DocH * WorkScale));
    end;

  Work := Doc.FitScaleAsNew(WorkW, WorkH);
  WorkW := Work.Width;
  WorkH := Work.Height;
  ScaleX := WorkW / DocW;
  ScaleY := WorkH / DocH;
  A_WorkToDoc := TDetectorAffine.FromScale(1 / ScaleX, 1 / ScaleY);
  Result.AnalysisScale := A_WorkToDoc.UnitScale;
  TMark := Now;
  InternalLog(O, Format('analysis raster %dx%d of document %dx%d, scale %.3f, %d ms',
    [WorkW, WorkH, DocW, DocH, Result.AnalysisScale, MsSince(TMark)]));
  TMark := Now;

  // ---- skew estimate --------------------------------------------------------
  Angle := 0;
  SkewConf := 0;
  if O.DeskewEnabled then
      Angle := Detect_Skew_Angle(Work, O, SkewConf);
  Result.SkewConfidence := SkewConf;
  if Abs(Angle) < O.DeskewMinAngle then
      Angle := 0;
  Result.DocumentCalibrateAngle := Angle;
  InternalLog(O, Format('skew angle %.2f deg, confidence %.2f, %d ms', [Angle, SkewConf, MsSince(TMark)]));
  TMark := Now;

  // ---- deskew the analysis raster -------------------------------------------
  if Angle <> 0 then
    begin
      MarginF := 2;
      QuadWork := TV2R4.Init(Work.BoundsRectV20, Angle);
      BoundWork := QuadWork.BoundRect;
      QuadWork := Quad_Move(QuadWork, MarginF - BoundWork[0, 0], MarginF - BoundWork[0, 1]);
      SX_ := Round(RectWidth(BoundWork) + 2 * MarginF);
      SY_ := Round(RectHeight(BoundWork) + 2 * MarginF);
      if SX_ < 8 then
          SX_ := 8;
      if SY_ < 8 then
          SY_ := 8;
      Desk := NewRaster();
      Desk.SetSize(SX_, SY_, RColor(255, 255, 255));
      Work.ProjectionTo(Desk, Work.BoundsV2Rect40, QuadWork, True, 1.0);
      A_WorkToDesk := TDetectorAffine.FromQuad(Work.BoundsRectV20, QuadWork);
      A_DeskToDoc := A_WorkToDesk.Inverse.Compose(A_WorkToDoc);
    end
  else
    begin
      Desk := Work;
      A_WorkToDesk := TDetectorAffine.Identity;
      A_DeskToDoc := A_WorkToDoc;
    end;

  DocScale := A_DeskToDoc.UnitScale;

  if O.DebugPath <> '' then
      { 'deskew.png' is the raster the whole analysis actually runs on: when the   }
      { page was straight this is the downscaled analysis raster itself, so a       }
      { diagnostic image always exists and always shows the same conditioning.    }
      Desk.SaveToFile(O.DebugPath + PathDelim + 'deskew.png');

  // ---- binarization ---------------------------------------------------------
  WorkMorph := Desk.BuildMorphomatics(mpYIQ_Y);
  try
    if O.LineSIGMA > 0 then
        WorkMorph.SigmaGaussian(O.LineSIGMA, O.LineSigmaGaussianKernelFactor);
    { The morph is the only thing the binarizer ever sees, so saving it next to  }
    { the mask is what lets a repro decide whether a wrong mask comes from the    }
    { conditioning or from the threshold.                                        }
    if O.DebugPath <> '' then
        Save_Morph_Preview(WorkMorph, O.DebugPath + PathDelim + 'morph.png');
    WorkBin := Build_Ink_Binary(WorkMorph, O, Info);
  finally
    DisposeObject(WorkMorph);
  end;
  Result.InkRatio := Info.InkRatio;
  Result.Inverted := Info.Inverted;
  Result.GlobalThreshold := Info.GlobalThreshold;
  Result.BinarizationTiles := Info.TilesX * Info.TilesY;
  InternalLog(O, Format('binarization method=%d tiles=%dx%d ink=%.3f inverted=%s, %d ms',
    [Ord(Info.Method), Info.TilesX, Info.TilesY, Info.InkRatio, BoolToStr(Info.Inverted, True),
    MsSince(TMark)]));
  TMark := Now;
  if O.DebugPath <> '' then
      Save_Binary_Preview(WorkBin, O.DebugPath + PathDelim + 'binarization.png');

  Comps := Build_Components(WorkBin, 1);
  InternalLog(O, Format('connected components=%d, %d ms', [length(Comps), MsSince(TMark)]));
  TMark := Now;
  if length(Comps) = 0 then
    begin
      DisposeObject(WorkBin);
      if Desk <> Work then
          DisposeObject(Desk);
      DisposeObject(Work);
      exit;
    end;

  { Page frames and picture borders come first: they are single components that }
  { cover the page, and they would both fake a text line and destroy the         }
  { reference height estimate.                                                  }
  J := 0;
  for I := 0 to length(Comps) - 1 do
      if not Is_Thin_Ring(Comps[I]) then
        begin
          Comps[J] := Comps[I];
          inc(J);
        end;
  if J <> length(Comps) then
      InternalLog(O, Format('rejected page frames=%d', [length(Comps) - J]));
  SetLength(Comps, J);

  { Picture / diagram blocks come before the reference height estimate: an ink  }
  { mass this large would otherwise pull the character height mode up to its   }
  { own size and poison every later size test.                                 }
  J := 0;
  for I := 0 to length(Comps) - 1 do
      if not Is_Picture_Blob(Comps[I], Desk.Width, Desk.Height) then
        begin
          Comps[J] := Comps[I];
          inc(J);
        end;
  if J <> length(Comps) then
      InternalLog(O, Format('rejected picture blocks=%d', [length(Comps) - J]));
  SetLength(Comps, J);

  // ---- reference character height -------------------------------------------
  XHeightRef := Estimate_Char_Height(Comps);
  InternalLog(O, Format('character height reference=%d', [XHeightRef]));

  // ---- blob filtering: specks, rules, pictures ------------------------------
  MinPixInt := Max(1, Round(XHeightRef * XHeightRef * 0.02));
  SetLength(Pending, 0);
  J := 0;
  for I := 0 to length(Comps) - 1 do
    begin
      A := Comps[I].Bounds;
      BandH := RectHeight(A);
      BandW := RectWidth(A);
      if Comps[I].PixelSum < MinPixInt then
        begin
          { Low-ink solid mark may still be a small punctuation blob; park it    }
          { for line reattachment instead of dropping it outright.              }
          if Is_Punctuation_Candidate(Comps[I], XHeightRef) then
            begin
              SetLength(Pending, length(Pending) + 1);
              Pending[High(Pending)] := Comps[I];
            end;
          continue;
        end;
      if (BandH < XHeightRef * O.NoiseSuppressFactor) and (BandW < XHeightRef * O.NoiseSuppressFactor) then
        begin
          if Is_Punctuation_Candidate(Comps[I], XHeightRef) then
            begin
              SetLength(Pending, length(Pending) + 1);
              Pending[High(Pending)] := Comps[I];
            end;
          continue;
        end;
      if (BandH <= XHeightRef * O.RuleSuppressFactor) and (BandW >= XHeightRef * 2.5) then
          continue;
      if BandH > XHeightRef * (O.LineMaxHeightFactor * 2) then
          continue;
      { Thin solid strip glued to a page border: scan frame or rotation halo.  A   }
      { real glyph at the page edge is not a solid filled block, so the fill      }
      { separates the two.                                                        }
      if ((A[0, 0] <= 1) or (A[1, 0] >= Desk.Width - 2)) and
         (BandW <= XHeightRef * 0.65) and
         (Ratio_Of(Comps[I].PixelSum, Max(1.0, BandW * BandH)) >= 0.5) then
          continue;
      Comps[J] := Comps[I];
      inc(J);
    end;
  SetLength(Comps, J);
  InternalLog(O, Format('components after filtering=%d, pending punctuation=%d',
    [J, length(Pending)]));
  if J = 0 then
    begin
      DisposeObject(WorkBin);
      if Desk <> Work then
          DisposeObject(Desk);
      DisposeObject(Work);
      exit;
    end;

  { Re-estimate on the surviving components: the first estimate may have been   }
  { biased by structures that are no longer present.                          }
  XHeightRef := Estimate_Char_Height(Comps);
  if XHeightRef < 2 then
      XHeightRef := 2;

  // ---- chain components into text lines -------------------------------------
  SetLength(Parent_, J);
  for I := 0 to J - 1 do
      Parent_[I] := I;

  MaxGap := O.LineGapFactor * XHeightRef;
  { Second tier: two parts of the same row can be separated by a wide clause    }
  { space (justified CJK text, a colon gap in a form) that exceeds the normal   }
  { character gap.  Such parts still share the baseline almost completely, so a }
  { stronger overlap requirement admits the wider gap.  Two stacked rows do not }
  { reach that overlap, and a real column gutter stays far wider than this tier. }
  RowMaxGap := O.LineRowGapFactor * XHeightRef;
  SetLength(Order, J);
  SetLength(Keys, J);
  for I := 0 to J - 1 do
    begin
      Order[I] := I;
      Keys[I] := Int64(Round(Comps[I].Bounds[0, 0])) * 100000 + Int64(Round(Comps[I].Bounds[0, 1]));
    end;
  Sort_Index_By_Key(Order, Keys);

  for K := 0 to J - 1 do
    begin
      I := Order[K];
      L := K + 1;
      while (L < J) and (Comps[Order[L]].Bounds[0, 0] <= Comps[I].Bounds[1, 0] + RowMaxGap) do
        begin
          M := Order[L];
          A := Comps[I].Bounds;
          B_ := Comps[M].Bounds;
          Overlap := Min(A[1, 1], B_[1, 1]) - Max(A[0, 1], B_[0, 1]);
          MinH := Min(RectHeight(A), RectHeight(B_));
          if MinH <= 0 then
              MinH := 1;
          Gap := Max(B_[0, 0] - A[1, 0], A[0, 0] - B_[1, 0]);
          if Gap < 0 then
              Gap := 0;
          if ((Overlap >= O.LineMergeOverlapFactor * MinH) and (Gap <= MaxGap)) or
             ((Overlap >= 0.8 * MinH) and (Gap <= RowMaxGap)) then
              Union_Set(Parent_, I, M);
          inc(L);
        end;
    end;

  // ---- collect the groups ---------------------------------------------------
  SetLength(RootSlot, J);
  for I := 0 to J - 1 do
      RootSlot[I] := -1;
  SetLength(Roots, 0);
  SetLength(Bands, 0);
  for I := 0 to J - 1 do
    begin
      Root := Find_Root(Parent_, I);
      Slot := RootSlot[Root];
      if Slot < 0 then
        begin
          Slot := length(Bands);
          RootSlot[Root] := Slot;
          SetLength(Roots, Slot + 1);
          Roots[Slot] := Root;
          SetLength(Bands, Slot + 1);
          Bands[Slot].Bounds := Comps[I].Bounds;
          SetLength(Bands[Slot].Members, 0);
        end;
      SetLength(Bands[Slot].Members, length(Bands[Slot].Members) + 1);
      Bands[Slot].Members[high(Bands[Slot].Members)] := I;
      A := Bands[Slot].Bounds;
      B_ := Comps[I].Bounds;
      Bands[Slot].Bounds := RectV2(Min(A[0, 0], B_[0, 0]), Min(A[0, 1], B_[0, 1]),
        Max(A[1, 0], B_[1, 0]), Max(A[1, 1], B_[1, 1]));
    end;
  InternalLog(O, Format('line candidates=%d', [length(Bands)]));

  // ---- split bands that still hold several rows -----------------------------
  SetLength(SplitBands, 0);
  for I := 0 to length(Bands) - 1 do
    begin
      BandH := RectHeight(Bands[I].Bounds);
      if BandH > O.LineSplitFactor * XHeightRef then
          Split_Band_By_Rows(WorkBin, Bands[I].Bounds, XHeightRef, 3, SplitBands)
      else
        begin
          SetLength(SplitBands, length(SplitBands) + 1);
          SplitBands[high(SplitBands)].Bounds := Bands[I].Bounds;
          SplitBands[high(SplitBands)].Members := nil;
        end;
    end;
  Bands := SplitBands;

  // ---- absorb diacritic scale fragments -------------------------------------
  { A dot above an i, a diaeresis or an accent can be separated from its letter  }
  { by a thin anti aliasing gap and end up as its own group.  Such a group is    }
  { short and its centre lies inside the row of a real line, so it is merged     }
  { back instead of being reported as a line of its own.                       }
  SetLength(Absorbed, length(Bands));
  for I := 0 to length(Bands) - 1 do
      Absorbed[I] := False;
  for I := 0 to length(Bands) - 1 do
    begin
      A := Bands[I].Bounds;
      if RectHeight(A) >= XHeightRef * 0.7 then
          continue;
      Cx := (A[0, 0] + A[1, 0]) * 0.5;
      Cy := (A[0, 1] + A[1, 1]) * 0.5;
      for J := 0 to length(Bands) - 1 do
        begin
          if (J = I) or Absorbed[J] then
              continue;
          B_ := Bands[J].Bounds;
          if RectHeight(B_) < XHeightRef * 0.7 then
              continue;
          if Point_In_Rect(B_, Cx, Cy) then
            begin
              Bands[J].Bounds := RectV2(Min(B_[0, 0], A[0, 0]), Min(B_[0, 1], A[0, 1]),
                Max(B_[1, 0], A[1, 0]), Max(B_[1, 1], A[1, 1]));
              Absorbed[I] := True;
              break;
            end;
        end;
    end;
  M := 0;
  for I := 0 to length(Bands) - 1 do
      if not Absorbed[I] then
        begin
          Bands[M] := Bands[I];
          inc(M);
        end;
  SetLength(Bands, M);
  SetLength(Absorbed, 0);
  InternalLog(O, Format('line candidates after fragment absorption=%d', [length(Bands)]));

  // ---- reattach members by component centre ---------------------------------
  for I := 0 to length(Bands) - 1 do
    begin
      SetLength(Bands[I].Members, 0);
      A := Bands[I].Bounds;
      K := 0;
      for J := 0 to length(Comps) - 1 do
        begin
          B_ := Comps[J].Bounds;
          if Point_In_Rect(A, (B_[0, 0] + B_[1, 0]) * 0.5, (B_[0, 1] + B_[1, 1]) * 0.5) then
            begin
              SetLength(Bands[I].Members, K + 1);
              Bands[I].Members[K] := J;
              inc(K);
            end;
        end;
    end;

  // ---- reject non text bands ------------------------------------------------
  J := 0;
  for I := 0 to length(Bands) - 1 do
    begin
      if length(Bands[I].Members) = 0 then
          continue;
      A := Bands[I].Bounds;
      BandH := RectHeight(A);
      BandW := RectWidth(A);
      if BandH < XHeightRef * O.LineMinHeightFactor then
          continue;
      if BandH > XHeightRef * O.LineMaxHeightFactor then
          continue;
      { Micro fragment: too small in both directions to carry a text glyph. }
      if (BandW < XHeightRef * 0.35) and (BandH < XHeightRef * 0.7) then
          continue;
      { Page-border speckle: a thin strip glued to the left or right edge, the    }
      { usual signature of a scan frame or a rotated page halo.  Normal text    }
      { starts a few pixels inside and keeps a normal line width.               }
      if ((A[0, 0] <= 1) or (A[1, 0] >= Desk.Width - 2)) and
         (BandW < XHeightRef * 0.5) then
          continue;
      SumPix := 0;
      TextPix := 0;
      for K := 0 to length(Bands[I].Members) - 1 do
        begin
          SumPix := SumPix + Comps[Bands[I].Members[K]].PixelSum;
          if Is_Text_Like(Comps[Bands[I].Members[K]], XHeightRef) then
              TextPix := TextPix + Comps[Bands[I].Members[K]].PixelSum;
        end;
      if SumPix < O.MinLinePixelSum then
          continue;
      if TextPix < SumPix * 0.5 then
          continue;
      Bands[J] := Bands[I];
      inc(J);
    end;
  SetLength(Bands, J);
  InternalLog(O, Format('lines after filtering=%d, %d ms', [J, MsSince(TMark)]));
  TMark := Now;
  if J = 0 then
    begin
      DisposeObject(WorkBin);
      if Desk <> Work then
          DisposeObject(Desk);
      DisposeObject(Work);
      exit;
    end;

  // ---- column detection -----------------------------------------------------
  { A gutter is a vertical strip that no detected line crosses.  Every band is   }
  { painted into the coverage mask, because a strip crossed by even one line is   }
  { not a gutter.  An earlier version only painted bands narrower than the        }
  { widest band, which on a two column page with equally wide columns excluded    }
  { every band and therefore never found any gutter at all.                     }
  SetLength(ColMask, Desk.Width);
  for I := 0 to Desk.Width - 1 do
      ColMask[I] := 0;
  for I := 0 to length(Bands) - 1 do
    begin
      K := Max(0, Floor(Bands[I].Bounds[0, 0]));
      L := Min(Desk.Width - 1, Ceil(Bands[I].Bounds[1, 0]));
      for M := K to L do
          ColMask[M] := 1;
    end;

  MinGutter := Max(6, O.ColumnGapFactor * XHeightRef);
  SetLength(GutterRuns, 0);
  K := 0;
  while K < Desk.Width do
    begin
      if ColMask[K] = 0 then
        begin
          L := K;
          while (L < Desk.Width) and (ColMask[L] = 0) do
              inc(L);
          if (L - K >= MinGutter) and (K > 0) and (L < Desk.Width) then
            begin
              SetLength(GutterRuns, length(GutterRuns) + 1);
              GutterRuns[high(GutterRuns)] := (K + L - 1) div 2;
            end;
          K := L;
        end
      else
          inc(K);
    end;
  ColCount := length(GutterRuns) + 1;
  InternalLog(O, Format('columns=%d gutters=%d', [ColCount, length(GutterRuns)]));

  // ---- reading order --------------------------------------------------------
  RowTol := Max(2, O.SortRowToleranceFactor * XHeightRef);
  SetLength(Keys, length(Bands));
  SetLength(Order, length(Bands));
  for I := 0 to length(Bands) - 1 do
    begin
      Order[I] := I;
      ColIndex := 0;
      for K := 0 to length(GutterRuns) - 1 do
          if GutterRuns[K] < Bands[I].Bounds[0, 0] then
              inc(ColIndex);
      KeyI := Int64(ColIndex) * 1000000 + Int64(Trunc(Bands[I].Bounds[0, 1] / RowTol)) * 4096 +
        Int64(Round(Bands[I].Bounds[0, 0]));
      Keys[I] := KeyI;
    end;
  Sort_Index_By_Key(Order, Keys);

  // ---- prepare the document resolution crop raster --------------------------
  NeedRaster := O.BuildLineRaster or O.BuildWordRaster;
  if (Angle <> 0) and (NeedRaster or O.BuildCalibrateRaster) then
    begin
      MarginF := O.RasterMargin + 2;
      QuadDoc := TV2R4.Init(Doc.BoundsRectV20, Angle);
      BoundDoc := QuadDoc.BoundRect;
      QuadDoc := Quad_Move(QuadDoc, MarginF - BoundDoc[0, 0], MarginF - BoundDoc[0, 1]);
      SX_ := Round(RectWidth(BoundDoc) + 2 * MarginF);
      SY_ := Round(RectHeight(BoundDoc) + 2 * MarginF);
      if SX_ < 8 then
          SX_ := 8;
      if SY_ < 8 then
          SY_ := 8;
      DocDesk := NewRaster();
      DocDesk.SetSize(SX_, SY_, RColor(255, 255, 255));
      Doc.ProjectionTo(DocDesk, Doc.BoundsV2Rect40, QuadDoc, True, 1.0);
      A_DocToDocDesk := TDetectorAffine.FromQuad(Doc.BoundsRectV20, QuadDoc);
      CropRaster := DocDesk;
      if O.BuildCalibrateRaster then
        begin
          Result.DocumentCalibrateRaster := DocDesk;
          Result.DocumentCalibrateRectV2 := DocDesk.BoundsRectV20;
          Result.DocumentCalibrateV2Rect4 := A_DocToDocDesk.MapRect(Doc.BoundsRectV20);
        end;
    end
  else
    begin
      CropRaster := Doc;
      A_DocToDocDesk := TDetectorAffine.Identity;
    end;

  // ---- pre-pass: component order and gaps per band --------------------------
  { Word splitting needs a page level space threshold, so the gap evidence is }
  { gathered for every band before any word box is produced.                 }
  { Pending punctuation blobs are appended to Comps up front but are NOT added
    to any band Member list, so they do not bias the gap threshold or the line
    geometry; they are attached only to fixed-pitch (CJK) lines at emit time. }
  PendingBase := length(Comps);
  PendingCount := length(Pending);
  if PendingCount > 0 then
    begin
      SetLength(Comps, PendingBase + PendingCount);
      for K0 := 0 to PendingCount - 1 do
          Comps[PendingBase + K0] := Pending[K0];
    end;

  GlobalSpace := Max(2.0, O.WordSpaceFactor * XHeightRef);
  if O.WordDetectionEnabled then
    begin
      SetLength(BandOrder, length(Bands));
      SetLength(BandGaps, length(Bands));
      Violations := 0;
      for I := 0 to length(Bands) - 1 do
          inc(Violations, Build_Band_Order(Bands[I].Members, Comps, BandOrder[I], BandGaps[I]));
      if Violations > 0 then
          InternalLog(O, Format('warning: %d component order violations, please report', [Violations]));
      GlobalSpace := Space_Threshold_From_Gaps(BandGaps, XHeightRef, O.WordSpaceFactor);
      InternalLog(O, Format('word space threshold=%.2f analysis px (%.2f document px)',
        [GlobalSpace, GlobalSpace * DocScale]));
    end;

  // ---- emit lines -----------------------------------------------------------
  LineCount := 0;
  for I := 0 to length(Bands) - 1 do
    begin
      BandIdx := Order[I];
      Result.AddLineData(Bands[BandIdx].Bounds, nil);
      LinePtr := Result[Result.Count - 1];
      LineRect := Bands[BandIdx].Bounds;
      A := LineRect;

      DocBounds := A_DeskToDoc.MapRectBounds(A);
      LinePtr^.DocumentLineBox := A_DeskToDoc.MapRect(A);
      LineOrigin := Vec2(Floor(DocBounds[0, 0]), Floor(DocBounds[0, 1]));
      CropOrigin := Vec2(LineOrigin[0] - O.RasterMargin, LineOrigin[1] - O.RasterMargin);
      LinePtr^.RasterOrigin := CropOrigin;

      LinePtr^.LineIndex := LineCount;
      inc(LineCount);
      LinePtr^.ColumnIndex := 0;
      for K := 0 to length(GutterRuns) - 1 do
          if GutterRuns[K] < A[0, 0] then
              inc(LinePtr^.ColumnIndex);

      // ---- per line statistics -----------------------------------------------
      LineXHeight := Max(1, Round(RectHeight(A)));
      MaxMembers := length(Bands[BandIdx].Members);
      LinePtr^.CharCount := MaxMembers;

      SumPix := 0;
      MaxCompHeight := 1;
      for K := 0 to MaxMembers - 1 do
        begin
          SumPix := SumPix + Comps[Bands[BandIdx].Members[K]].PixelSum;
          MaxCompHeight := Max(MaxCompHeight, Round(RectHeight(Comps[Bands[BandIdx].Members[K]].Bounds)));
        end;
      LinePtr^.PixelSum := Round(SumPix);

      SetLength(HeightHist, MaxCompHeight + 2);
      SetLength(BottomHist, MaxCompHeight + 2);
      for K := 0 to MaxCompHeight + 1 do
        begin
          HeightHist[K] := 0;
          BottomHist[K] := 0;
        end;
      CompWidths := nil;
      for K := 0 to MaxMembers - 1 do
        begin
          B_ := Comps[Bands[BandIdx].Members[K]].Bounds;
          inc(HeightHist[Max(0, Min(MaxCompHeight + 1, Round(RectHeight(B_))))]);
          inc(BottomHist[Max(0, Min(MaxCompHeight + 1, Round(B_[1, 1] - A[0, 1])))]);
          SetLength(CompWidths, length(CompWidths) + 1);
          CompWidths[high(CompWidths)] := RectWidth(B_);
        end;

      HistBest := 0;
      BestCount := 0;
      for K := 0 to MaxCompHeight + 1 do
          if HeightHist[K] > BestCount then
            begin
              BestCount := HeightHist[K];
              HistBest := K;
            end;
      if HistBest < 2 then
          HistBest := LineXHeight;
      XHeightLine := HistBest;
      LineXHeight := Round(XHeightLine);

      HistBest := 0;
      BestCount := 0;
      for K := 0 to MaxCompHeight + 1 do
          if BottomHist[K] > BestCount then
            begin
              BestCount := BottomHist[K];
              HistBest := K;
            end;
      BaselineRel := A[0, 1] + HistBest;

      LinePtr^.XHeight := XHeightLine * DocScale;
      LinePtr^.Baseline := A_DeskToDoc.Map((A[0, 0] + A[1, 0]) * 0.5, BaselineRel)[1];
      LinePtr^.Ascender := (BaselineRel - A[0, 1]) * DocScale;
      LinePtr^.Descender := (A[1, 1] - BaselineRel) * DocScale;
      LinePtr^.MeanCharWidth := Median_Float(CompWidths) * DocScale;
      CompWidths := nil;

      SumArea := Max(1, RectWidth(A) * RectHeight(A));
      LinePtr^.Fill := Min(1.0, SumPix / SumArea);

      TextLike := 0;
      TotalMembers := MaxMembers;
      for K := 0 to MaxMembers - 1 do
        begin
          B_ := Comps[Bands[BandIdx].Members[K]].Bounds;
          if (RectHeight(B_) >= XHeightLine * 0.45) and (RectHeight(B_) <= XHeightLine * 2.2) and
            (RectWidth(B_) <= XHeightLine * 10) then
              inc(TextLike);
        end;
      if TotalMembers > 0 then
          LinePtr^.Confidence := TextLike / TotalMembers
      else
          LinePtr^.Confidence := 0;

      // ---- words -------------------------------------------------------------
      if O.WordDetectionEnabled and (MaxMembers > 0) then
        begin
          { Component order and gaps were measured in the pre-pass, so the page  }
          { level space threshold could be derived from all of them before any  }
          { word box is produced.                                              }
          CompOrder := BandOrder[BandIdx];
          Gaps := BandGaps[BandIdx];
          if not O.Silent then
              InternalLog(O, Format('line%d comps=%d xheight=%.0f ink=%d box=%.0f,%.0f-%.0f,%.0f space=%.2f',
                [I, MaxMembers, XHeightLine, LinePtr^.PixelSum, LineRect[0, 0], LineRect[0, 1],
                LineRect[1, 0], LineRect[1, 1], GlobalSpace]));
          if not O.Silent then
            begin
              DbgGaps := '';
              for J := 0 to length(Gaps) - 1 do
                begin
                  if J = 0 then
                      DbgGaps := Format('%.2f', [Gaps[J]])
                  else
                      DbgGaps := DbgGaps + Format(',%.2f', [Gaps[J]]);
                end;
              InternalLog(O, 'line' + IntToStr(I) + ' gaps=' + DbgGaps);
            end;

          { --- H2 diagnostic: band-limited white-run gap (measurement only, does
            not feed the split decision).  For each adjacent pair in the row order,
            compare the bbox edge gap with the residual pure-white run inside the
            shared vertical strip; columns that still carry ink in that strip are
            subtracted.  Pairs with no vertical overlap are marked unavailable. }
          if not O.Silent then
            begin
              for H2K := 1 to length(CompOrder) - 1 do
                begin
                  A := Comps[CompOrder[H2K - 1]].Bounds;
                  B_ := Comps[CompOrder[H2K]].Bounds;
                  H2B := (B_[0, 0] - A[1, 0]) / Max(1, XHeightLine);
                  if H2B < 0 then
                    inc(H2_Na)
                  else
                    begin
                      H2Y0 := Max(Round(A[0, 1]), Round(B_[0, 1]));
                      H2Y1 := Min(Round(A[1, 1]), Round(B_[1, 1]));
                      if H2Y1 < H2Y0 then
                        inc(H2_Na)
                      else
                        begin
                          if H2Y0 < 0 then
                              H2Y0 := 0;
                          if H2Y1 > WorkBin.Height - 1 then
                              H2Y1 := WorkBin.Height - 1;
                          H2Ink := 0;
                          for H2X := Round(A[1, 0]) + 1 to Round(B_[0, 0]) - 1 do
                            begin
                              if (H2X < 0) or (H2X > WorkBin.Width - 1) then
                                  continue;
                              H2HasInk := False;
                              for H2Y := H2Y0 to H2Y1 do
                                if WorkBin[H2X, H2Y] then
                                  begin
                                    H2HasInk := True;
                                    break;
                                  end;
                              if H2HasInk then
                                  inc(H2Ink);
                            end;
                          H2W := (H2B * XHeightLine - H2Ink) / Max(1, XHeightLine);
                          if H2B < 0.35 then
                            begin
                              inc(H2_BnT);
                              H2_BsT := H2_BsT + H2B;
                            end
                          else if H2B > 0.60 then
                            begin
                              inc(H2_BnW);
                              H2_BsW := H2_BsW + H2B;
                            end;
                          if H2W < 0.35 then
                            begin
                              inc(H2_WnT);
                              H2_WsT := H2_WsT + H2W;
                            end
                          else if H2W > 0.60 then
                            begin
                              inc(H2_WnW);
                              H2_WsW := H2_WsW + H2W;
                            end;
                        end;
                    end;
                end;
            end;

          { Script-aware strategy selection (twAuto only).  A fixed-pitch / CJK
            line has no reliable inter-word gap, so each component is emitted as
            its own word; proportional and ambiguous lines keep the gap split. }
          SplitCharacter := False;
          if O.WordMode = twCharacter then
              SplitCharacter := True
          else if O.WordMode = twAuto then
            begin
              LineScript := Classify_Line_Script(CompOrder, Comps, XHeightLine,
                O.ScriptSquareHigh, O.ScriptSquareLow, O.ScriptArWidth,
                O.ScriptPitchDispersion, SqFrac, ArMed, Disp, AdvMed);
              SplitCharacter := LineScript = skFixed;
              if not O.Silent then
                InternalLog(O, Format('line%d script=%s sq=%.2f ar=%.2f adv=%.2f disp=%.2f',
                  [I, Script_Name(LineScript), SqFrac, ArMed, AdvMed, Disp]))
            end;

          { On a fixed-pitch / CJK line, attach the pending punctuation marks
            whose centre falls inside (or just below) the line box; they become
            their own one-component word like every other glyph.  Proportional
            and mixed lines keep their pre-pass member list untouched. }
          if SplitCharacter and (PendingCount > 0) then
            begin
              SetLength(OrderExt, length(CompOrder));
              for J := 0 to length(CompOrder) - 1 do
                  OrderExt[J] := CompOrder[J];
              for K0 := 0 to PendingCount - 1 do
                begin
                  B_ := Comps[PendingBase + K0].Bounds;
                  px := (B_[0, 0] + B_[1, 0]) * 0.5;
                  py := (B_[0, 1] + B_[1, 1]) * 0.5;
                  vTop := LineRect[0, 1] - XHeightLine * 0.25;
                  vBot := LineRect[1, 1] + XHeightLine * 0.30;
                  hL := LineRect[0, 0] - XHeightLine * 0.15;
                  hR := LineRect[1, 0] + XHeightLine * 0.15;
                  if (px >= hL) and (px <= hR) and (py >= vTop) and (py <= vBot) then
                    begin
                      L := length(OrderExt);
                      SetLength(OrderExt, L + 1);
                      OrderExt[L] := PendingBase + K0;
                    end;
                end;
              { Insertion sort by left edge so the appended marks sit in reading
                order between the existing glyphs. }
              for J := 1 to length(OrderExt) - 1 do
                begin
                  K := OrderExt[J];
                  py := Comps[K].Bounds[0, 0];
                  L := J - 1;
                  while (L >= 0) and (Comps[OrderExt[L]].Bounds[0, 0] > py) do
                    begin
                      OrderExt[L + 1] := OrderExt[L];
                      dec(L);
                    end;
                  OrderExt[L + 1] := K;
                end;
              CompOrder := OrderExt;
              MaxMembers := length(CompOrder);
            end;

          if SplitCharacter then
            begin
              // one component per word: ideographic scripts have no spaces
              for J := 0 to MaxMembers - 1 do
                begin
                  WordStart := J;
                  Emit_Word(WordStart, WordStart);
                end;
            end
          else
            begin
              { Row-level two-cluster estimate is kept as a diagnostic helper
                (Row_Space_Threshold) but not wired in: on doc8 the median
                split put the threshold on the kern side and fragmented words
                further.  Without a labelled English ground truth the page
                GlobalSpace fallback is the safe default. }
              SpaceThreshold := GlobalSpace;
              RetrySplit := 0;
              repeat
                LinePtr^.WordList.Clear;
                WordsMade := 0;
                WordStart := 0;
                for Wi := 0 to MaxMembers - 1 do
                  begin
                    if (Wi > 0) and (Gaps[Wi - 1] > SpaceThreshold) then
                      begin
                        Emit_Word(WordStart, Wi - 1);
                        WordStart := Wi;
                      end;
                  end;
                Emit_Word(WordStart, MaxMembers - 1);

                { A single word on a long line means the space threshold is too }
                { high (justified text); retry with a tighter threshold.        }
                if (O.WordMode = twAuto) and (WordsMade = 1) and (MaxMembers >= 3) and
                  (RectWidth(LineRect) > XHeightLine * 6) and (RetrySplit < 2) then
                  begin
                    SpaceThreshold := SpaceThreshold * 0.5;
                    inc(RetrySplit);
                  end
                else
                    RetrySplit := 3;
              until RetrySplit >= 3;
            end;

          LinePtr^.WordCount := LinePtr^.WordList.Count;
          LinePtr^.SpaceWidth := SpaceThreshold * DocScale;
          SetLength(CompOrder, 0);
          SetLength(Gaps, 0);
        end
      else
        begin
          LinePtr^.WordCount := 0;
          LinePtr^.SpaceWidth := 0;
        end;

      // ---- line raster -------------------------------------------------------
      if NeedRaster then
        begin
          CropRect := A_DocToDocDesk.MapRectBounds(DocBounds);
          CropRect := RectV2(Floor(CropRect[0, 0]) - O.RasterMargin, Floor(CropRect[0, 1]) - O.RasterMargin,
            Ceil(CropRect[1, 0]) + O.RasterMargin, Ceil(CropRect[1, 1]) + O.RasterMargin);
          ClipRect := CropRect;
          if ClipRect[0, 0] < 0 then
              ClipRect[0, 0] := 0;
          if ClipRect[0, 1] < 0 then
              ClipRect[0, 1] := 0;
          if ClipRect[1, 0] > CropRaster.Width - 1 then
              ClipRect[1, 0] := CropRaster.Width - 1;
          if ClipRect[1, 1] > CropRaster.Height - 1 then
              ClipRect[1, 1] := CropRaster.Height - 1;
          CropRect := ClipRect;
          if (RectWidth(CropRect) >= 2) and (RectHeight(CropRect) >= 2) then
            begin
              LinePtr^.LineRaster := CropRaster.BuildAreaCopyAs(CropRect);
              { document coordinate of the raster pixel (0,0) }
              ClipRect := A_DocToDocDesk.Inverse.MapRectBounds(CropRect);
              LinePtr^.RasterOrigin := Vec2(Floor(ClipRect[0, 0]), Floor(ClipRect[0, 1]));
            end;
        end;

      // ---- word boxes in raster coordinates ---------------------------------
      for J := 0 to LinePtr^.WordList.Count - 1 do
        begin
          WordPtr := LinePtr^.WordList[J];
          ClipRect := A_DeskToDoc.MapRectBounds(WordPtr^.DocumentWordBox.BoundRect);
          WordPtr^.CalibrateWordBox := RectV2(ClipRect[0, 0] - LinePtr^.RasterOrigin[0],
            ClipRect[0, 1] - LinePtr^.RasterOrigin[1],
            ClipRect[1, 0] - LinePtr^.RasterOrigin[0], ClipRect[1, 1] - LinePtr^.RasterOrigin[1]);
          if O.BuildWordRaster and (LinePtr^.LineRaster <> nil) then
            begin
              ClipRect := WordPtr^.CalibrateWordBox;
              if ClipRect[0, 0] < 0 then
                  ClipRect[0, 0] := 0;
              if ClipRect[0, 1] < 0 then
                  ClipRect[0, 1] := 0;
              if ClipRect[1, 0] > LinePtr^.LineRaster.Width - 1 then
                  ClipRect[1, 0] := LinePtr^.LineRaster.Width - 1;
              if ClipRect[1, 1] > LinePtr^.LineRaster.Height - 1 then
                  ClipRect[1, 1] := LinePtr^.LineRaster.Height - 1;
              if (RectWidth(ClipRect) >= 1) and (RectHeight(ClipRect) >= 1) then
                  WordPtr^.WordRaster := LinePtr^.LineRaster.BuildAreaCopyAs(ClipRect);
            end;
        end;

      { gap after the word, measured in document pixels }
      for J := 0 to LinePtr^.WordList.Count - 2 do
          LinePtr^.WordList[J]^.GapAfter :=
            LinePtr^.WordList[J + 1]^.DocumentWordBox.LeftTop[0] -
            LinePtr^.WordList[J]^.DocumentWordBox.RightBottom[0];
    end;

  // ---- Step D: group lines into blocks / paragraphs (geometry only) ----------
  // References: MMOCR stitch_boxes_into_lines (vertical overlap + x gap tier),
  // MinerU span merge (Y overlap, width>4x height), NovaLAD column x-centre
  // grouping, PyMuPDF4LLM non-intersecting block join.  Only box geometry is
  // used: same column, x-range overlap, adjacent-line vertical gap and matched
  // x-height.  A spacing jump, a column change, a non-overlapping x-range or a
  // very different height opens a new block.
  BlkCount := 0;
  BlkMaxLines := 0;
  BlkId := 0;
  BlkPrev := -1;
  BlkLines := 0;
  BlkIndentBreaks := 0;
  for I2 := 0 to Result.Count - 1 do
    begin
      BlockPtr := Result[I2];
      CurRect := BlockPtr^.DocumentLineBox.BoundRect;
      CurWidth := RectWidth(CurRect);
      if CurWidth < 1 then
          CurWidth := 1;
      if BlkPrev < 0 then
        begin
          BlockPtr^.BlockIndex := 0;
          BlkPrevRect := CurRect;
          BlkPrevXH := Max(1, Round(BlockPtr^.XHeight));
          BlkPrevCol := BlockPtr^.ColumnIndex;
          BlkPrev := I2;
          BlkLines := 1;
          BlkCount := 1;
          BlkMaxLines := 1;
          BlkLeftBase := CurRect[0, 0];
          BlkWidthBase := CurWidth;
        end
      else
        begin
          PrevBlockPtr := Result[BlkPrev];
          BlkWMin := Min(CurWidth, RectWidth(BlkPrevRect));
          if BlkWMin < 1 then
              BlkWMin := 1;
          BlkOv := (Min(CurRect[1, 0], BlkPrevRect[1, 0]) -
                    Max(CurRect[0, 0], BlkPrevRect[0, 0])) / BlkWMin;
          BlkGapV := CurRect[0, 1] - BlkPrevRect[1, 1];
          BlkPrevXH := Max(BlkPrevXH, 1);
          BlkHRat := Max(Max(1, Round(BlockPtr^.XHeight)), BlkPrevXH) /
                     Min(Max(1, Round(BlockPtr^.XHeight)), BlkPrevXH);
          { First-line indent: a line whose left edge sits at least
            BlockIndentFactor x-heights right of the block's flush-left edge,
            and which is still a body-width line (not a centred short heading),
            starts a new paragraph.  Disabled when BlockIndentFactor = 0. }
          BlkIndent := CurRect[0, 0] - BlkLeftBase;
          BlkIndentBreak := (O.BlockIndentFactor > 0) and (BlkLines >= 1) and
            (BlkIndent >= O.BlockIndentFactor * Max(1, Round(BlockPtr^.XHeight))) and
            (CurWidth >= 0.5 * BlkWidthBase);
          if (BlockPtr^.ColumnIndex = BlkPrevCol) and
             (BlkOv >= O.BlockOverlapRatio) and
             (BlkGapV <= O.BlockLineGapFactor *
                 Max(Max(1, Round(BlockPtr^.XHeight)), BlkPrevXH)) and
             (BlkHRat <= O.BlockHeightRatio) and
             not BlkIndentBreak then
            begin
              BlockPtr^.BlockIndex := BlkId;
              inc(BlkLines);
              if BlkLines > BlkMaxLines then
                  BlkMaxLines := BlkLines;
              if CurRect[0, 0] < BlkLeftBase then
                  BlkLeftBase := CurRect[0, 0];
              if CurWidth > BlkWidthBase then
                  BlkWidthBase := CurWidth;
            end
          else
            begin
              inc(BlkId);
              BlockPtr^.BlockIndex := BlkId;
              BlkLines := 1;
              inc(BlkCount);
              if BlkIndentBreak then
                  inc(BlkIndentBreaks);
              BlkLeftBase := CurRect[0, 0];
              BlkWidthBase := CurWidth;
            end;
          BlkPrevRect := CurRect;
          BlkPrevXH := Max(1, Round(BlockPtr^.XHeight));
          BlkPrevCol := BlockPtr^.ColumnIndex;
          BlkPrev := I2;
        end;
    end;

  if not O.Silent then
      InternalLog(O, Format('blocks=%d from %d lines (max lines/block=%d, indent breaks=%d)',
        [BlkCount, Result.Count, BlkMaxLines, BlkIndentBreaks]));

  // ---- H2 summary (diagnostic) ----------------------------------------------
  if not O.Silent then
    begin
      InternalLog(O, Format('H2 bbox gap: tight n=%d mean=%.2fh  wide n=%d mean=%.2fh  ratio=%.2f',
        [H2_BnT, H2_BsT / Max(1, H2_BnT), H2_BnW, H2_BsW / Max(1, H2_BnW),
         (H2_BsW / Max(1, H2_BnW)) / Max(0.01, H2_BsT / Max(1, H2_BnT))]));
      InternalLog(O, Format('H2 band gap:  tight n=%d mean=%.2fh  wide n=%d mean=%.2fh  ratio=%.2f  unavailable=%d',
        [H2_WnT, H2_WsT / Max(1, H2_WnT), H2_WnW, H2_WsW / Max(1, H2_WnW),
         (H2_WsW / Max(1, H2_WnW)) / Max(0.01, H2_WsT / Max(1, H2_WnT)), H2_Na]));
    end;

  // ---- release ---------------------------------------------------------------
  DisposeObject(WorkBin);
  if Desk <> Work then
      DisposeObject(Desk);
  DisposeObject(Work);

  TotalMs := MsSince(TStart);
  InternalLog(O, Format('detected lines=%d, emit %d ms, total %d ms', [Result.Count, MsSince(TMark), TotalMs]));
end;

function DocumentTextDetector(InputRaster: TMRaster): TLineDataList;
var
  opt: TTextDetectorOptions;
begin
  opt.Init;
  Result := DocumentTextDetector(InputRaster, @opt);
end;

function DocumentTextDetector(InputRaster: TMRaster; WordDetectionEnabled: Boolean): TLineDataList;
var
  opt: TTextDetectorOptions;
begin
  { The previous version assigned the flag without calling Init, so every other  }
  { field held uninitialised garbage and the call crashed.                      }
  opt.Init;
  opt.WordDetectionEnabled := WordDetectionEnabled;
  Result := DocumentTextDetector(InputRaster, @opt);
end;

end.
