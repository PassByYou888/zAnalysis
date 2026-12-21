{
  Z.JLS.BaseCodec - parameter holder shared by the JPEG-LS encoder and decoder.

  The class keeps the public property surface of the 2017 port so that existing
  call sites keep compiling, but it no longer owns the bit stream objects: the
  encoder and decoder create their own scan codec instances.  Every setter now
  really stores the value.  The original implementation silently ignored
  RestartInterval, ignored every Reset assignment and could not represent the
  value 0 for the thresholds.

  Effective parameter rules (matching ISO/IEC 14495-1, C.2.4.1.1):
    * MaxVal = 0  -> 2^bpp - 1
    * t1..t3 <= 0 -> defaults computed from the effective MAXVAL and NEAR
    * Reset  <= 0 -> 64
}
unit Z.JLS.BaseCodec;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Z.Core, Z.JLS.Global;

type
  { Status sink of the codec.  The 2017 port called the global Z.Status.DoStatus
    directly; that forced every user of the codec to link the status / parser /
    geometry chain.  A callback keeps the codec light and lets the caller decide
    where the text goes (Z.MemoryRaster forwards it to DoStatus). }
  TJlsStatusEvent = procedure(const AText: string) of object;

  TJLSBaseCodec = class(TCore_Object_Intermediate)
  private
    FWidth: Integer;
    FHeight: Integer;
    FComponents: Integer;
    FMaxVal: Integer;
    FNear: Integer;
    FResetValue: Integer;
    FInterleaveMode: Integer;
    FRestartInterval: Integer;
    FInputStream: TCore_Stream;
    FOutputStream: TCore_Stream;
    FEnableLog: Boolean;
    FLimit: Integer;
    FOnStatus: TJlsStatusEvent;
    function GetComponents: Integer;
    procedure SetComponents(const Value: Integer);
    function GetHeight: Integer;
    procedure SetHeight(const Value: Integer);
    function GetWidth: Integer;
    procedure SetWidth(const Value: Integer);
    function GetNEAR: Integer;
    procedure SetNEAR(const Value: Integer);
    procedure SetMAXVAL(const Value: Integer);
    function GetMAXVAL: Integer;
    procedure SetT1(const Value: Integer);
    procedure SetT2(const Value: Integer);
    procedure SetT3(const Value: Integer);
    procedure SetAlpha(const Value: Integer);
    function GetRESET: Integer;
    procedure SetRESET(const Value: Integer);
    function GetLimit: Integer;
    procedure SetLimit(const Value: Integer);
    function GetAlpha: Integer;
    function GetInputStream: TCore_Stream;
    procedure SetInputStream(const Value: TCore_Stream);
    function GetOutputStream: TCore_Stream;
    procedure SetOutputStream(const Value: TCore_Stream);
    procedure SetInterleaveMode(const Value: Integer);
    procedure SetRestartInterval(const Value: Integer);
  public
    { Bits per sample of the image.  8 by default, valid range 2..16. }
    bpp: Integer;
    { Legacy fields of the 2017 port, kept for source compatibility. }
    quant: Integer;
    lutmax: Integer;
    Lossy: Boolean;
    nopause: Boolean;
    nolegal: Boolean;
    disclaimer: PChar;
    ceil_half_qbeta: Integer;
    sampling: array [0 .. MAX_COMPONENTS - 1] of Integer;
    { Thresholds; a value <= 0 selects the default for the active MAXVAL/NEAR. }
    FT1: Integer;
    FT2: Integer;
    FT3: Integer;
    FTa: Integer;
    constructor Create; virtual;
    function Execute: Boolean; virtual;
    { MAXVAL after applying the "0 means 2^bpp-1" rule. }
    function EffectiveMaxVal: Integer;
    function EffectiveThreshold1: Integer;
    function EffectiveThreshold2: Integer;
    function EffectiveThreshold3: Integer;
    function EffectiveResetValue: Integer;
    property height: Integer read GetHeight write SetHeight;
    property width: Integer read GetWidth write SetWidth;
    property Components: Integer read GetComponents write SetComponents;
    property _near: Integer read GetNEAR write SetNEAR;
    property t1: Integer read FT1 write SetT1;
    property t2: Integer read FT2 write SetT2;
    property t3: Integer read FT3 write SetT3;
    property Reset: Integer read GetRESET write SetRESET;
    property MaxVal: Integer read GetMAXVAL write SetMAXVAL;
    property Limit: Integer read GetLimit write SetLimit;
    property alpha: Integer read GetAlpha write SetAlpha;
    property InterleavedMode: Integer read FInterleaveMode write SetInterleaveMode;
    property RestartInterval: Integer read FRestartInterval write SetRestartInterval;
    property InputStream: TCore_Stream read GetInputStream write SetInputStream;
    property OutputStream: TCore_Stream read GetOutputStream write SetOutputStream;
    property EnableLog: Boolean read FEnableLog write FEnableLog;
    { Receives every diagnostic message; nothing is emitted when unassigned.
      Messages are always English and always end without a line break. }
    property OnStatus: TJlsStatusEvent read FOnStatus write FOnStatus;
  protected
    { Single funnel for status text: keeps formatting and the EnableLog rule in
      one place instead of repeating them in every unit. }
    procedure ReportStatus(const AText: string); overload;
    procedure ReportStatus(const AFormat: string; const AArgs: array of const); overload;
  end;

implementation

constructor TJLSBaseCodec.Create;
var
  i: Integer;
begin
  inherited Create;
  FWidth := 0;
  FHeight := 0;
  FComponents := 1;
  FMaxVal := 0;
  FNear := 0;
  FResetValue := 0;
  FInterleaveMode := DEFAULT_COLOR_MODE;
  FRestartInterval := 0;
  FInputStream := nil;
  FOutputStream := nil;
  FEnableLog := False;
  FLimit := 0;
  bpp := 8;
  quant := 0;
  lutmax := 0;
  Lossy := False;
  nopause := True;
  nolegal := True;
  disclaimer := nil;
  ceil_half_qbeta := 0;
  FT1 := 0;
  FT2 := 0;
  FT3 := 0;
  FTa := 0;
  for i := 0 to MAX_COMPONENTS - 1 do
      sampling[i] := 1;
end;

function TJLSBaseCodec.Execute: Boolean;
begin
  Result := False;
end;

procedure TJLSBaseCodec.ReportStatus(const AText: string);
begin
  if Assigned(FOnStatus) then
      FOnStatus(AText);
end;

procedure TJLSBaseCodec.ReportStatus(const AFormat: string; const AArgs: array of const);
begin
  if Assigned(FOnStatus) then
      FOnStatus(Format(AFormat, AArgs));
end;

function TJLSBaseCodec.EffectiveMaxVal: Integer;
begin
  if FMaxVal > 0 then
      Result := FMaxVal
  else if bpp >= 31 then
      Result := MaxInt
  else
      Result := (1 shl bpp) - 1;
end;

function TJLSBaseCodec.EffectiveThreshold1: Integer;
var
  d1, d2, d3, d4: Integer;
begin
  if FT1 > 0 then
      Result := FT1
  else
    begin
      JlsComputeDefaultParameters(EffectiveMaxVal, FNear, d1, d2, d3, d4);
      Result := d1;
    end;
end;

function TJLSBaseCodec.EffectiveThreshold2: Integer;
var
  d1, d2, d3, d4: Integer;
begin
  if FT2 > 0 then
      Result := FT2
  else
    begin
      JlsComputeDefaultParameters(EffectiveMaxVal, FNear, d1, d2, d3, d4);
      Result := d2;
    end;
end;

function TJLSBaseCodec.EffectiveThreshold3: Integer;
var
  d1, d2, d3, d4: Integer;
begin
  if FT3 > 0 then
      Result := FT3
  else
    begin
      JlsComputeDefaultParameters(EffectiveMaxVal, FNear, d1, d2, d3, d4);
      Result := d3;
    end;
end;

function TJLSBaseCodec.EffectiveResetValue: Integer;
var
  d1, d2, d3, d4: Integer;
begin
  if FResetValue > 0 then
      Result := FResetValue
  else
    begin
      JlsComputeDefaultParameters(EffectiveMaxVal, FNear, d1, d2, d3, d4);
      Result := d4;
    end;
end;

function TJLSBaseCodec.GetAlpha: Integer;
begin
  Result := EffectiveMaxVal + 1;
end;

procedure TJLSBaseCodec.SetAlpha(const Value: Integer);
begin
  if Value > 0 then
      FMaxVal := Value - 1;
end;

function TJLSBaseCodec.GetComponents: Integer;
begin
  Result := FComponents;
end;

function TJLSBaseCodec.GetHeight: Integer;
begin
  Result := FHeight;
end;

function TJLSBaseCodec.GetInputStream: TCore_Stream;
begin
  Result := FInputStream;
end;

function TJLSBaseCodec.GetLimit: Integer;
begin
  if FLimit > 0 then
      Result := FLimit
  else
      Result := JlsComputeLimit(bpp);
end;

function TJLSBaseCodec.GetMAXVAL: Integer;
begin
  Result := EffectiveMaxVal;
end;

function TJLSBaseCodec.GetNEAR: Integer;
begin
  Result := FNear;
end;

function TJLSBaseCodec.GetOutputStream: TCore_Stream;
begin
  Result := FOutputStream;
end;

function TJLSBaseCodec.GetRESET: Integer;
begin
  Result := EffectiveResetValue;
end;

function TJLSBaseCodec.GetWidth: Integer;
begin
  Result := FWidth;
end;

procedure TJLSBaseCodec.SetComponents(const Value: Integer);
begin
  FComponents := Value;
end;

procedure TJLSBaseCodec.SetHeight(const Value: Integer);
begin
  FHeight := Value;
end;

procedure TJLSBaseCodec.SetInterleaveMode(const Value: Integer);
begin
  FInterleaveMode := Value;
end;

procedure TJLSBaseCodec.SetInputStream(const Value: TCore_Stream);
begin
  FInputStream := Value;
end;

procedure TJLSBaseCodec.SetLimit(const Value: Integer);
begin
  FLimit := Value;
end;

procedure TJLSBaseCodec.SetMAXVAL(const Value: Integer);
begin
  FMaxVal := Value;
end;

procedure TJLSBaseCodec.SetNEAR(const Value: Integer);
begin
  FNear := Value;
end;

procedure TJLSBaseCodec.SetOutputStream(const Value: TCore_Stream);
begin
  FOutputStream := Value;
end;

procedure TJLSBaseCodec.SetRESET(const Value: Integer);
begin
  FResetValue := Value;
end;

procedure TJLSBaseCodec.SetRestartInterval(const Value: Integer);
begin
  FRestartInterval := Value;
end;

procedure TJLSBaseCodec.SetT1(const Value: Integer);
begin
  FT1 := Value;
end;

procedure TJLSBaseCodec.SetT2(const Value: Integer);
begin
  FT2 := Value;
end;

procedure TJLSBaseCodec.SetT3(const Value: Integer);
begin
  FT3 := Value;
end;

procedure TJLSBaseCodec.SetWidth(const Value: Integer);
begin
  FWidth := Value;
end;

end.
