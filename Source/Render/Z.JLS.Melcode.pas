{
  Z.JLS.Melcode - run length coding tables of JPEG-LS (ISO/IEC 14495-1, A.2.1).

  JPEG-LS codes runs of identical samples with a sequence of one bits.  The
  number of pixels represented by one bit grows with the run index J; the table
  below is the normative "J" table.  The actual coding lives in
  Z.JLS.Lossless (TJLSScanCodec) because it is tightly coupled to the line
  buffers, this unit only owns the shared table so that both the encoder and the
  decoder use exactly the same values.
}
unit Z.JLS.Melcode;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

const
  { ISO/IEC 14495-1, A.2.1 step 3: J[0..31]. }
  JLS_J: array [0 .. 31] of Integer = (
    0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3,
    4, 4, 5, 5, 6, 6, 7, 7, 8, 9, 10, 11, 12, 13, 14, 15);

  JLS_RUN_INDEX_MAX = 31;

implementation

end.
