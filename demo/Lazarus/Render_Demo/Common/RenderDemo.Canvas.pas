unit RenderDemo.Canvas;

{
  Additive byte canvas for the Render_Demo port (S:\Render_Demo -> Lazarus/FPC).

  Why this unit exists
  --------------------
  A group of the ported scenes is a field of thousands of small glowing
  primitives (particles, seeds, dust, sparks).  Drawing them as shapes is not an
  option: this engine prices a stroke at roughly ten microseconds per vertex
  (Porting_KB/06, defect D3), so three thousand discs plus their trails cost more
  than a hundred milliseconds a frame - the scene becomes a slideshow.  The same
  primitives cost a few milliseconds when they are accumulated into a pixel
  buffer and uploaded once.

  The buffer is three byte planes rather than packed colours for one reason: the
  inner loops must not decode or repack anything per pixel.  The floating point
  version of the lift and of the glow was five to seven times slower than the
  fixed point / squared distance versions below (Porting_KB/09).

  Semantics: light adds.  A primitive is a source, not a coat of paint, so
  overlaps brighten and clamp.  That is what a field of glowing dust does, and it
  means no blending order has to be maintained.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  RenderDemo.Effects;

type
  TByteCanvas = class
  private
    FWidth, FHeight: Integer;
    FR, FG, FB: array of Byte;
    { The source planes; LiftPlanes copies them in so the caller keeps ownership
      of whatever it built. }
    FSrcR, FSrcG, FSrcB: array of Byte;
    FSrcW, FSrcH: Integer;
    { Fixed point lift tables: source index and weight in 1/256ths. }
    FMapX, FMapXW: array of Integer;
    FMapY, FMapYW: array of Integer;
    procedure BuildMaps(AW, AH: Integer);
  public
    { Allocates (or reuses) the three planes and clears them. }
    procedure SetSize(AWidth, AHeight: Integer; ARed, AGreen, ABlue: Byte);
    procedure Clear(ARed, AGreen, ABlue: Byte);

    { Same lift from three byte planes.  Procedural backdrops are built as byte
      planes in the first place, so this path exists to keep a packed colour out
      of the chain entirely: the channel order of a TRColor is an AGG detail and
      nothing in a demo should have to depend on it. }
    procedure LiftPlanes(ARed, AGreen, ABlue: array of Byte; AW, AH: Integer);
    { Adds one soft disc.  Coverage is 1 - k^2 over the radius, so there is no
      square root in the loop and the rim stays soft. }
    procedure AddGlow(CX, CY, Radius, Alpha: Single; ARed, AGreen, ABlue: Byte);
    { Adds a straight segment as a chain of discs, spaced so the chain reads as
      a line rather than as beads. }
    procedure AddTrail(X0, Y0, X1, Y1, Radius, Alpha: Single;
      ARed, AGreen, ABlue: Byte);
    { Writes the buffer into a colour grid at full opacity. }
    procedure BlitTo(G: TColorGrid);
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
  end;

implementation

procedure TByteCanvas.SetSize(AWidth, AHeight: Integer; ARed, AGreen, ABlue: Byte);
begin
  if (AWidth < 2) or (AHeight < 2) then
      Exit;
  if (FWidth = AWidth) and (FHeight = AHeight) and
     (Length(FR) = AWidth * AHeight) then
    begin
      Clear(ARed, AGreen, ABlue);
      Exit;
    end;

  FWidth := AWidth;
  FHeight := AHeight;
  SetLength(FR, AWidth * AHeight);
  SetLength(FG, AWidth * AHeight);
  SetLength(FB, AWidth * AHeight);
  Clear(ARed, AGreen, ABlue);
end;

procedure TByteCanvas.Clear(ARed, AGreen, ABlue: Byte);
var
  I: Integer;
begin
  for I := 0 to Length(FR) - 1 do
    begin
      FR[I] := ARed;
      FG[I] := AGreen;
      FB[I] := ABlue;
    end;
end;

procedure TByteCanvas.BuildMaps(AW, AH: Integer);
var
  I, Src, W: Integer;
  P: Single;
begin
  SetLength(FMapX, FWidth);
  SetLength(FMapXW, FWidth);
  for I := 0 to FWidth - 1 do
    begin
      P := I * (AW - 1) / (FWidth - 1);
      Src := Trunc(P);
      if Src > AW - 2 then
          Src := AW - 2;
      W := Round((P - Src) * 256);
      if W > 256 then
          W := 256;
      FMapX[I] := Src;
      FMapXW[I] := W;
    end;

  SetLength(FMapY, FHeight);
  SetLength(FMapYW, FHeight);
  for I := 0 to FHeight - 1 do
    begin
      P := I * (AH - 1) / (FHeight - 1);
      Src := Trunc(P);
      if Src > AH - 2 then
          Src := AH - 2;
      W := Round((P - Src) * 256);
      if W > 256 then
          W := 256;
      FMapY[I] := Src;
      FMapYW[I] := W;
    end;
end;

procedure TByteCanvas.LiftPlanes(ARed, AGreen, ABlue: array of Byte;
  AW, AH: Integer);
var
  X, Y, I, GX, GY, WX, WY, I0, I1, I2, I3, RowBase, Dst, T, B: Integer;
begin
  if (AW < 2) or (AH < 2) then
      Exit;
  if (FWidth < 2) or (FHeight < 2) then
      Exit;
  if (Length(ARed) < AW * AH) or (Length(AGreen) < AW * AH) or
     (Length(ABlue) < AW * AH) then
      Exit;

  if (FSrcW <> AW) or (FSrcH <> AH) then
    begin
      FSrcW := AW;
      FSrcH := AH;
      SetLength(FSrcR, AW * AH);
      SetLength(FSrcG, AW * AH);
      SetLength(FSrcB, AW * AH);
    end;
  if (Length(FMapX) <> FWidth) or (Length(FMapY) <> FHeight) then
      BuildMaps(FSrcW, FSrcH);

  Move(ARed[0], FSrcR[0], AW * AH);
  Move(AGreen[0], FSrcG[0], AW * AH);
  Move(ABlue[0], FSrcB[0], AW * AH);

  for Y := 0 to FHeight - 1 do
    begin
      GY := FMapY[Y];
      WY := FMapYW[Y];
      RowBase := GY * FSrcW;
      Dst := Y * FWidth;
      for X := 0 to FWidth - 1 do
        begin
          GX := FMapX[X];
          WX := FMapXW[X];
          I0 := RowBase + GX;
          I1 := I0 + 1;
          I2 := I0 + FSrcW;
          I3 := I2 + 1;

          T := (FSrcR[I0] * (256 - WX) + FSrcR[I1] * WX) shr 8;
          B := (FSrcR[I2] * (256 - WX) + FSrcR[I3] * WX) shr 8;
          FR[Dst + X] := (T * (256 - WY) + B * WY) shr 8;

          T := (FSrcG[I0] * (256 - WX) + FSrcG[I1] * WX) shr 8;
          B := (FSrcG[I2] * (256 - WX) + FSrcG[I3] * WX) shr 8;
          FG[Dst + X] := (T * (256 - WY) + B * WY) shr 8;

          T := (FSrcB[I0] * (256 - WX) + FSrcB[I1] * WX) shr 8;
          B := (FSrcB[I2] * (256 - WX) + FSrcB[I3] * WX) shr 8;
          FB[Dst + X] := (T * (256 - WY) + B * WY) shr 8;
        end;
    end;
end;

procedure TByteCanvas.AddGlow(CX, CY, Radius, Alpha: Single;
  ARed, AGreen, ABlue: Byte);
var
  X0, X1, Y0, Y1, X, Y, I: Integer;
  DX, DY, D2, R2, K, A: Single;
  RAdd, GAdd, BAdd, V: Single;
begin
  if (FWidth < 2) or (FHeight < 2) then
      Exit;
  if Radius < 0.6 then
      Radius := 0.6;
  R2 := Radius * Radius;
  if R2 < 0.36 then
      R2 := 0.36;

  X0 := Floor(CX - Radius - 1);
  X1 := Ceil(CX + Radius + 1);
  Y0 := Floor(CY - Radius - 1);
  Y1 := Ceil(CY + Radius + 1);
  if X0 < 0 then
      X0 := 0;
  if Y0 < 0 then
      Y0 := 0;
  if X1 > FWidth - 1 then
      X1 := FWidth - 1;
  if Y1 > FHeight - 1 then
      Y1 := FHeight - 1;

  RAdd := ARed * Alpha;
  GAdd := AGreen * Alpha;
  BAdd := ABlue * Alpha;

  for Y := Y0 to Y1 do
    begin
      DY := Y + 0.5 - CY;
      DY := DY * DY;
      I := Y * FWidth;
      for X := X0 to X1 do
        begin
          DX := X + 0.5 - CX;
          D2 := DX * DX + DY;
          if D2 >= R2 then
              Continue;
          K := D2 / R2;
          A := 1.0 - K * K;

          V := FR[I + X] + RAdd * A;
          if V > 255.0 then
              FR[I + X] := 255
          else
              FR[I + X] := Round(V);

          V := FG[I + X] + GAdd * A;
          if V > 255.0 then
              FG[I + X] := 255
          else
              FG[I + X] := Round(V);

          V := FB[I + X] + BAdd * A;
          if V > 255.0 then
              FB[I + X] := 255
          else
              FB[I + X] := Round(V);
        end;
    end;
end;

procedure TByteCanvas.AddTrail(X0, Y0, X1, Y1, Radius, Alpha: Single;
  ARed, AGreen, ABlue: Byte);
var
  DX, DY, Len, Steps, K, SX, SY: Single;
  N: Integer;
begin
  DX := X1 - X0;
  DY := Y1 - Y0;
  Len := Sqrt(DX * DX + DY * DY);
  if Len < 0.01 then
    begin
      AddGlow(X0, Y0, Radius, Alpha, ARed, AGreen, ABlue);
      Exit;
    end;

  { One splat per half radius of travel: fewer leaves a bead chain, more just
    burns the same pixels again. }
  Steps := Ceil(Len / (Radius * 0.5 + 0.2));
  if Steps < 1 then
      Steps := 1;
  if Steps > 96 then
      Steps := 96;

  for N := 0 to Round(Steps) do
    begin
      K := N / Steps;
      SX := X0 + DX * K;
      SY := Y0 + DY * K;
      AddGlow(SX, SY, Radius, Alpha / (Steps * 0.5 + 0.5), ARed, AGreen, ABlue);
    end;
end;

procedure TByteCanvas.BlitTo(G: TColorGrid);
var
  X, Y, I: Integer;
  Dst: PRColor;
begin
  if (G = nil) or (G.Width <> FWidth) or (G.Height <> FHeight) then
      Exit;
  for Y := 0 to FHeight - 1 do
    begin
      Dst := G.RowPtr(Y);
      I := Y * FWidth;
      for X := 0 to FWidth - 1 do
        begin
          Dst^ := RColor(FR[I + X], FG[I + X], FB[I + X], 255);
          Inc(Dst);
        end;
    end;
end;

end.
