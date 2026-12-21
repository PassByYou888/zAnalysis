program _297_AlphaTexGen;

{
  ALPHA CARD GENERATOR  (tool for demo 297)
  =========================================
  Writes the six photo cards of _297_ShadowWallLab as real RGBA PNG files, so
  the demo's shadows are built from a file's alpha channel and not from a
  rectangle the code happens to fill.

  Every card is a rounded rectangle with the top right corner die cut.  The cut
  is on purpose: a shadow taken from this alpha shows the cut, a shadow taken
  from the bounding box cannot, so one look tells which one the engine did.

  Usage:  _297_AlphaTexGen.exe [output folder] [file prefix]
  Output: _297_ShadowWallLab_tex0.png .. _297_ShadowWallLab_tex5.png, 512x192,
          straight alpha, transparent outside the card.
}

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.Math,
  Z.Core,
  Z.MemoryRaster;

const
  TEX_W = 512;
  TEX_H = 192;
  TEX_MARGIN = 10;
  TEX_RADIUS = 26;
  TEX_CUT = 54;
  TEX_KINDS = 6;
  FILE_PREFIX = '_297_ShadowWallLab_tex';

var
  X, Y, A, K: Integer;
  R, G, B, Gr: Integer;
  P: PRColor;
  U, V, HarfW, HarfH, CenX, CenY, Rad: Single;
  QX, QY, SDF, Dx, Dy, Dist, Glow, Band, BarH, Ribbon, Win: Single;
  Haze, Sheen, Vig, CutD, D: Single;
  Card: TRaster;
  Folder: string;
  Prefix: string;

function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

begin
  Folder := ParamStr(1);
  if Folder = '' then
      Folder := ExtractFilePath(ParamStr(0));
  Folder := IncludeTrailingPathDelimiter(Folder);
  Prefix := ParamStr(2);
  if Prefix = '' then
      Prefix := FILE_PREFIX;

  for K := 0 to TEX_KINDS - 1 do
    begin
      Card := TRaster.Create;
      try
        Card.SetSize(TEX_W, TEX_H, RColor(0, 0, 0, 0));
        Card.ReadyBits;

        CenX := (TEX_W - 1) * 0.5;
        CenY := (TEX_H - 1) * 0.5;
        HarfW := (TEX_W - 1 - TEX_MARGIN * 2) * 0.5;
        HarfH := (TEX_H - 1 - TEX_MARGIN * 2) * 0.5;
        Rad := TEX_RADIUS;

        for Y := 0 to TEX_H - 1 do
          begin
            P := Card.PixelPtr[0, Y];
            V := Y / (TEX_H - 1);
            for X := 0 to TEX_W - 1 do
              begin
                U := X / (TEX_W - 1);
          case K of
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
                { A skyline: one band of towers, lit windows, no antialiasing
                  on purpose - hard edges are what a shadow silhouette shows. }
                R := Round(24 + 40 * (1 - V));
                G := Round(34 + 48 * (1 - V));
                B := Round(58 + 84 * (1 - V));
                BarH := 0.22 + 0.30 * Abs(Sin((X div 32) * 1.7 + K * 0.9));
                if V > 1 - BarH then
                  begin
                    R := 16 + Round(10 * V);
                    G := 20 + Round(12 * V);
                    B := 32 + Round(16 * V);
                    { Windows have to survive the trip down to a 288 px card,
                      so they are 6 by 8 blocks on a 16 by 22 lattice and only
                      three in five are lit: a city, not a dot screen. }
                    if ((X mod 16) <= 5) and ((Y mod 22) <= 7) then
                      if (((X div 16) * 7 + (Y div 22) * 5 + K) mod 5) < 3 then
                        begin
                          R := 226;
                          G := 196;
                          B := 128;
                        end;
                  end;
              end;
            3:
              begin
                { A misty ridge at dawn: a pale sky, a far ridge, a near ridge
                  with tree spikes, and a mist band on the horizon. }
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
                    { Wind streaks follow the slope: a thin light line every
                      nine rows reads as sand, not as a gradient. }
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
              { K = 5: aurora ribbons over a night sky, plus stars. }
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
            gradient, a soft print sheen across the card and a corner falloff,
            so the card reads as a print instead of a coloured panel. }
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

                { The silhouette: a rounded rectangle with the top right corner
                  die cut, one pixel of feather so the blur has an edge to work
                  with.  Straight alpha all the way, and a transparent pixel is
                  written as black with alpha zero, which is what a PNG viewer
                  shows as empty. }
                QX := Abs(X - CenX) - (HarfW - Rad);
                QY := Abs(Y - CenY) - (HarfH - Rad);
                SDF := Sqrt(Sqr(Max(QX, 0)) + Sqr(Max(QY, 0))) +
                  Min(Max(QX, QY), 0) - Rad;
                CutD := (X - TEX_MARGIN) - (Y - TEX_MARGIN) -
                  (HarfW * 2 - TEX_CUT);
                D := Max(SDF, CutD);

                if (D > -3.5) and (D <= 0) then
                  begin
                    Dec(R, 46);
                    Dec(G, 44);
                    Dec(B, 38);
                  end;

                A := Round(255 * Min(Max(0.5 - D, 0), 1));
                if A <= 0 then
                    P^ := RColor(0, 0, 0, 0)
                else
                    P^ := RColor(ClampByte(R), ClampByte(G), ClampByte(B),
                      ClampByte(A));
                Inc(P);
              end;
          end;

        Card.SaveToPNGFile(Folder + Prefix + IntToStr(K) + '.png');
        Writeln(Format('tex %d -> %s%d.png', [K, Prefix, K]));
      finally
        Card.Free;
      end;
    end;

  Writeln('done: ', Folder);
end.