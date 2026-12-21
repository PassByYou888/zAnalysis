unit RenderDemo.AlphaCards;

{ The six photo cards of demo 297, generated from arithmetic.

  Lifted verbatim from S:\Render_Demo\_297_AlphaTexGen\_297_AlphaTexGen.dpr, which
  is a console tool: it writes _297_ShadowWallLab_tex0..5.png and nothing else.  That
  tool is still the reference for the pixels, so this unit keeps the maths identical
  and only wraps it for two consumers:

    * _297_AlphaTexGen - the UI rebuild of the tool (rule 14: a console demo becomes
      a UI demo on the same theme), which shows the cards and their alpha;
    * _297_ShadowWallLab - the demo the cards were made for, which needs them in
      memory rather than on disk.

  Why the shape matters
  ---------------------
  Every card is a rounded rectangle with the top right corner die cut.  The cut is
  the whole point: a shadow cast from this alpha channel shows the cut, a shadow
  cast from a bounding box cannot, so one look at the wall tells which one the
  engine actually used.  Nothing else on the card is special.

  Every card is 512x192 with straight alpha and a one pixel feather, so a blur has
  an edge to work with.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.MemoryRaster;

const
  CARD_W = 512;
  CARD_H = 192;
  CARD_MARGIN = 10;
  CARD_RADIUS = 26;
  CARD_CUT = 54;
  CARD_KINDS = 6;

  { D <= 0 is inside, and the alpha ramp runs over half a pixel either side. }
  CARD_FEATHER = 0.5;

type
  { What one card measures, so a demo can prove its own claim instead of asserting
    it.  All counts are over the full 512x192 plate. }
  TCardStats = record
    Ink: Integer;         // pixels with alpha > 0
    Solid: Integer;       // pixels with alpha = 255
    Feather: Integer;     // pixels with 0 < alpha < 255
    CutPixels: Integer;   // transparent pixels that the rounded rect would have kept
    CutX1: Integer;       // right edge of the die cut
    CutY1: Integer;       // lowest row the die cut reaches
    MinAlpha: Integer;
    MaxAlpha: Integer;
  end;

function CardName(const AKind: Integer): string;

{ Builds one card at the native size.  ARaster is resized and filled. }
procedure BuildCard(const AKind: Integer; const ARaster: TMRaster);

{ Measures a built card.  Cheap enough to call once per card at load. }
procedure MeasureCard(const ARaster: TMRaster; out AStats: TCardStats);

{ The signed distance of the silhouette at a pixel, kept public because the UI
  draws its contour and a wrong sign there would be invisible at a glance. }
function CardSdf(const X, Y, AWidth, AHeight: Integer): Single;

{ The die cut line, in the same signed distance form.  Max(sdf, cut) is the final
  field the alpha ramp reads. }
function CardCut(const X, Y, AWidth, AHeight: Integer): Single;

{ Sets every card up in one go, at native size.  The caller times it: Now() here
  would quantise the result to the 15 ms system tick and hide the cost. }
procedure BuildCardSet(const ARasters: array of TMRaster);

implementation

function CardName(const AKind: Integer): string;
begin
  case AKind of
    0: Result := 'DUSK RIDGE';
    1: Result := 'COLD SEA';
    2: Result := 'SKYLINE';
    3: Result := 'MISTY RIDGE';
    4: Result := 'DUNE';
  else
    Result := 'AURORA';
  end;
end;

function ClampByteLocal(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

function CardSdf(const X, Y, AWidth, AHeight: Integer): Single;
var
  HarfW, HarfH, Rad, CenX, CenY, QX, QY: Single;
begin
  CenX := (AWidth - 1) * 0.5;
  CenY := (AHeight - 1) * 0.5;
  HarfW := (AWidth - 1 - CARD_MARGIN * 2) * 0.5;
  HarfH := (AHeight - 1 - CARD_MARGIN * 2) * 0.5;
  Rad := CARD_RADIUS;
  QX := Abs(X - CenX) - (HarfW - Rad);
  QY := Abs(Y - CenY) - (HarfH - Rad);
  Result := Sqrt(Sqr(Max(QX, 0)) + Sqr(Max(QY, 0))) + Min(Max(QX, QY), 0) - Rad;
end;

function CardCut(const X, Y, AWidth, AHeight: Integer): Single;
var
  HarfW, HarfH: Single;
begin
  HarfW := (AWidth - 1 - CARD_MARGIN * 2) * 0.5;
  HarfH := (AHeight - 1 - CARD_MARGIN * 2) * 0.5;
  { A single straight die cut across the top right corner.  The cut length is fixed
    at CARD_CUT so the same line works at any plate size. }
  HarfH := HarfH;
  Result := (X - CARD_MARGIN) - (Y - CARD_MARGIN) - (HarfW * 2 - CARD_CUT);
end;

procedure BuildCard(const AKind: Integer; const ARaster: TMRaster);
var
  X, Y, R, G, B, Gr, A: Integer;
  U, V, Dx, Dy, Dist, Glow, Band, BarH, Ribbon, Win: Single;
  Haze, Sheen, Vig, SDF, CutD, D: Single;
begin
  if ARaster = nil then
      Exit;
  ARaster.SetSize(CARD_W, CARD_H);

  for Y := 0 to CARD_H - 1 do
    begin
      V := Y / (CARD_H - 1);
      for X := 0 to CARD_W - 1 do
        begin
          U := X / (CARD_W - 1);
          R := 0;
          G := 0;
          B := 0;

          case AKind of
            0:
              begin
                { A dusk ridge: warm at the horizon, cold at the top, one sun. }
                R := Round(56 + 158 * (1 - V) * (1 - V));
                G := Round(38 + 92 * (1 - V) * (1 - V));
                B := Round(70 + 122 * (1 - V));
                Dx := U - 0.72;
                Dy := (V - 0.34) * 0.62;
                Dist := Sqrt(Dx * Dx + Dy * Dy);
                if Dist < 0.20 then
                  begin
                    Glow := 1 - Dist / 0.20;
                    Inc(R, Round(150 * Glow));
                    Inc(G, Round(118 * Glow));
                    Inc(B, Round(38 * Glow));
                  end;
                if V > 0.54 + 0.05 * Sin(U * 7.3 + 0.8) then
                  begin
                    R := 22;
                    G := 20;
                    B := 33;
                  end;
              end;
            1:
              begin
                { A cold sea: banded water lines and a low moon. }
                R := Round(14 + 26 * V);
                G := Round(64 + 74 * (1 - V));
                B := Round(92 + 86 * (1 - V));
                if ((Y + Round(3 * Sin(X * 0.05))) mod 11) = 0 then
                  begin
                    Inc(R, 26);
                    Inc(G, 30);
                    Inc(B, 26);
                  end;
                Dx := U - 0.28;
                Dy := (V - 0.26) * 0.70;
                Dist := Sqrt(Dx * Dx + Dy * Dy);
                if Dist < 0.13 then
                  begin
                    Glow := 1 - Dist / 0.13;
                    Inc(R, Round(170 * Glow));
                    Inc(G, Round(172 * Glow));
                    Inc(B, Round(160 * Glow));
                  end;
              end;
            2:
              begin
                { A skyline: one band of towers, lit windows, no antialiasing on
                  purpose - hard edges are what a shadow silhouette shows. }
                R := Round(24 + 40 * (1 - V));
                G := Round(34 + 48 * (1 - V));
                B := Round(58 + 84 * (1 - V));
                BarH := 0.22 + 0.30 * Abs(Sin((X div 32) * 1.7 + AKind * 0.9));
                if V > 1 - BarH then
                  begin
                    R := 16 + Round(10 * V);
                    G := 20 + Round(12 * V);
                    B := 32 + Round(16 * V);
                    { Windows have to survive the trip down to a 288 px card, so
                      they are 6 by 8 blocks on a 16 by 22 lattice and only three in
                      five are lit: a city, not a dot screen. }
                    if ((X mod 16) <= 5) and ((Y mod 22) <= 7) then
                        if (((X div 16) * 7 + (Y div 22) * 5 + AKind) mod 5) < 3 then
                          begin
                            R := 226;
                            G := 196;
                            B := 128;
                          end;
                  end;
              end;
            3:
              begin
                { A misty ridge at dawn: a pale sky, a far ridge, a near ridge with
                  tree spikes, and a mist band on the horizon. }
                R := Round(126 + 62 * (1 - V));
                G := Round(146 + 46 * (1 - V));
                B := Round(162 + 18 * (1 - V));
                if (V > 0.48) and (V < 0.64) then
                  begin
                    Inc(R, 26);
                    Inc(G, 24);
                    Inc(B, 20);
                  end;
                if V > 0.58 - 0.05 * Sin(U * 4.2 + 0.6) then
                  begin
                    R := 96;
                    G := 116;
                    B := 100;
                  end;
                if V > 0.72 - 0.04 * Sin(U * 6.1 + 1.4) -
                  0.06 * Abs(Sin(U * 23.0)) then
                  begin
                    R := 38;
                    G := 60;
                    B := 46;
                  end;
              end;
            4:
              begin
                { A dune: a warm sky, a low sun, a ridge with a lit crest and a
                  shadow side, then a darker dune in front of it. }
                R := Round(244 - 26 * V);
                G := Round(222 - 34 * V);
                B := Round(186 - 40 * V);
                Dx := U - 0.78;
                Dy := (V - 0.22) * 0.75;
                Dist := Sqrt(Dx * Dx + Dy * Dy);
                if Dist < 0.16 then
                  begin
                    Glow := 1 - Dist / 0.16;
                    Inc(R, Round(10 * Glow));
                    Inc(G, Round(22 * Glow));
                    Inc(B, Round(48 * Glow));
                  end;
                Band := 0.46 + 0.10 * Sin(U * 2.6 + 0.9) + 0.03 * Sin(U * 7.1);
                if V > Band then
                  begin
                    Win := (V - Band) / Max(0.001, 1 - Band);
                    R := Round(224 - 92 * Win);
                    G := Round(170 - 82 * Win);
                    B := Round(104 - 56 * Win);
                    { Wind streaks follow the slope: a thin light line every nine
                      rows reads as sand, not as a gradient. }
                    if ((Y + Round(10 * Sin(U * 5.0))) mod 9) = 0 then
                      begin
                        Inc(R, 14);
                        Inc(G, 11);
                        Inc(B, 8);
                      end;
                  end;
                Band := 0.56 + 0.04 * Sin(U * 3.4 + 2.2);
                if V > Band then
                  begin
                    Win := (V - Band) / Max(0.001, 1 - Band);
                    R := Round(158 - 58 * Win);
                    G := Round(104 - 44 * Win);
                    B := Round(62 - 26 * Win);
                  end;
              end;
          else
            begin
              { Aurora ribbons over a night sky, plus stars. }
              R := 12;
              G := 15;
              B := 38;
              Ribbon := 0.38 + 0.20 * Sin(U * 4.2 + 0.7) + 0.06 * Sin(U * 11.0);
              Dist := Abs(V - Ribbon);
              if Dist < 0.22 then
                begin
                  Win := 1 - Dist / 0.22;
                  Win := Win * Win;
                  Inc(R, Round(40 * Win));
                  Inc(G, Round(196 * Win));
                  Inc(B, Round(152 * Win));
                end;
              if ((X * 37 + Y * 61) mod 97) = 0 then
                begin
                  R := 238;
                  G := 244;
                  B := 255;
                end;
            end;
          end;

          { A shared photo finish: a haze band that lifts the sky off a flat
            gradient, a soft print sheen across the card and a corner falloff, so
            the card reads as a print instead of a coloured panel. }
          Haze := (1 - V) * (0.5 + 0.5 * Sin(V * 6.0 + U * 1.7 + 0.4));
          Inc(R, Round(12 * Haze));
          Inc(G, Round(13 * Haze));
          Inc(B, Round(19 * Haze));
          Sheen := Exp(-Sqr((U + V * 0.55 - 0.42) * 3.4));
          Inc(R, Round(30 * Sheen));
          Inc(G, Round(30 * Sheen));
          Inc(B, Round(26 * Sheen));
          Vig := (1 - 0.30 * Sqr(Min(Abs(U - 0.5) * 2, 1))) *
            (1 - 0.22 * Sqr(Min(Abs(V - 0.5) * 2, 1)));
          R := Round(R * Vig);
          G := Round(G * Vig);
          B := Round(B * Vig);

          { A little grain, so a flat gradient does not band on a wide card. }
          Gr := ((X * 13 + Y * 7) mod 11) - 5;
          Inc(R, Gr);
          Inc(G, Gr);
          Inc(B, Gr);

          { The silhouette.  The rim band inside the edge is darkened by hand: a
            shadow does not need it, but the card does, or the print looks cut out
            with scissors. }
          SDF := CardSdf(X, Y, CARD_W, CARD_H);
          CutD := CardCut(X, Y, CARD_W, CARD_H);
          D := Max(SDF, CutD);

          if (D > -3.5) and (D <= 0) then
            begin
              Dec(R, 46);
              Dec(G, 44);
              Dec(B, 38);
            end;

          A := Round(255 * Min(Max(CARD_FEATHER - D, 0), 1));
          if A <= 0 then
              ARaster.Pixel[X, Y] := RColor(0, 0, 0, 0)
          else
              ARaster.Pixel[X, Y] := RColor(ClampByteLocal(R), ClampByteLocal(G),
                ClampByteLocal(B), ClampByteLocal(A));
        end;
    end;
  ARaster.ReadyBits;
end;

procedure MeasureCard(const ARaster: TMRaster; out AStats: TCardStats);
var
  X, Y, Al: Integer;
  SDF, CutD: Single;
begin
  AStats.Ink := 0;
  AStats.Solid := 0;
  AStats.Feather := 0;
  AStats.CutPixels := 0;
  AStats.CutX1 := -1;
  AStats.CutY1 := -1;
  AStats.MinAlpha := 255;
  AStats.MaxAlpha := 0;
  for Y := 0 to ARaster.Height - 1 do
    for X := 0 to ARaster.Width - 1 do
      begin
        { The PixelAlpha property rather than a pointer walk: TRColor is a bare Cardinal
          this build, so there is no .A field to read. }
        Al := ARaster.PixelAlpha[X, Y];
        if Al > 0 then
            Inc(AStats.Ink);
        if Al = 255 then
            Inc(AStats.Solid)
        else if Al > 0 then
            Inc(AStats.Feather);
        if Al < AStats.MinAlpha then
            AStats.MinAlpha := Al;
        if Al > AStats.MaxAlpha then
            AStats.MaxAlpha := Al;
        { Transparent where the rounded rectangle alone would have been solid: that
          region can only be the die cut. }
        if Al = 0 then
          begin
            SDF := CardSdf(X, Y, ARaster.Width, ARaster.Height);
            CutD := CardCut(X, Y, ARaster.Width, ARaster.Height);
            if (SDF <= -1) and (CutD > 1) then
              begin
                Inc(AStats.CutPixels);
                if X > AStats.CutX1 then
                    AStats.CutX1 := X;
                if Y > AStats.CutY1 then
                    AStats.CutY1 := Y;
              end;
          end;
      end;
  if AStats.Ink = 0 then
      AStats.MinAlpha := 0;
end;

procedure BuildCardSet(const ARasters: array of TMRaster);
var
  I: Integer;
begin
  for I := 0 to High(ARasters) do
      BuildCard(I mod CARD_KINDS, ARasters[I]);
end;

end.
