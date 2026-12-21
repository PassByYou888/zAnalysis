unit Z.DrawEngine.UI.Theme;

{
  Theme tokens for the Z UI layer.

  Why tokens and not per-widget constants: the same button must look identical
  in the demo deck, in a window and inside a dialog, and a theme switch must be
  one assignment instead of a search for hard coded colours.  Every widget asks
  the scene for its theme and never defines a colour of its own.

  Sizes are in design pixels, the same unit as the engine's DrawText size, so a
  theme value is directly usable as a font size (see FontSize/FontSmall).
}

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Math, Z.Core, Z.DrawEngine, Z.DrawEngine.UI.Types;

type
  TUITheme = class
  public
    { surfaces }
    FormBg: TDEColor;
    FormGrid: TDEColor;
    WindowBg: TDEColor;
    WindowBorder: TDEColor;
    WindowShadow: TDEColor;
    TitleBarBg: TDEColor;
    TitleBarInk: TDEColor;
    PanelBg: TDEColor;
    PanelStroke: TDEColor;

    { type }
    Ink: TDEColor;
    Muted: TDEColor;
    Accent: TDEColor;
    AccentInk: TDEColor;
    Danger: TDEColor;

    { controls }
    ButtonBg: TDEColor;
    ButtonBgHover: TDEColor;
    ButtonBgPress: TDEColor;
    ButtonStroke: TDEColor;
    ButtonInk: TDEColor;
    FieldBg: TDEColor;
    FieldStroke: TDEColor;
    FieldStrokeFocus: TDEColor;
    ToggleOn: TDEColor;
    ToggleOff: TDEColor;
    ToggleMark: TDEColor;
    FocusRing: TDEColor;
    Caret: TDEColor;
    { value controls: progress bar and slider share the track look }
    TrackBg: TDEColor;
    TrackFill: TDEColor;
    ThumbBg: TDEColor;
    ThumbBgPress: TDEColor;
    ThumbStroke: TDEColor;

    { metrics }
    FontSize: TDEFloat;          { body / control label }
    FontSmall: TDEFloat;         { hint, placeholder }
    FontTitle: TDEFloat;         { window caption }
    RowHeight: TDEFloat;         { one control row }
    TitleHeight: TDEFloat;       { window title bar }
    { Air above and below a line of text inside a row, and the extra the title
      bar takes.  These are the only vertical numbers a layout has to choose:
      RowHeight and TitleHeight are then *measured* from one real line of glyphs
      (UICalibrateTheme), so a font that renders taller gets taller rows instead
      of clipped text.  Until a host calibrates, the declared values stand. }
    RowPad: TDEFloat;
    TitlePad: TDEFloat;
    PadX: TDEFloat;
    PadY: TDEFloat;
    Gap: TDEFloat;               { space between stacked controls }
    Stroke: TDEFloat;
    CaretWidth: TDEFloat;
    ButtonMinWidth: TDEFloat;
    ToggleBox: TDEFloat;         { square checkbox size }
    { Focus ring geometry.  Width is the ring thickness; Pad is how far the ring
      sits OUTSIDE the widget.  Two pixels of pad is the difference between a
      ring that reads as "this control has the focus" and one that is mistaken
      for part of the checkbox it was drawn over. }
    FocusWidth: TDEFloat;
    FocusPad: TDEFloat;
    { Space between an icon and its caption, inside a button or a list row. }
    IconGap: TDEFloat;
    TrackHeight: TDEFloat;       { progress bar and slider groove }
    ThumbWidth: TDEFloat;
    ThumbHeight: TDEFloat;
    FieldMinWidth: TDEFloat;
    WindowMinWidth: TDEFloat;
    WindowMinHeight: TDEFloat;

    constructor Create;
    procedure AssignFrom(Src: TUITheme);
    { Every metric multiplied by F, colours untouched, in a new instance.

      This is the whole DPI story of the layer.  Layout is explicit - a host
      sets every rectangle - so the library cannot scale a layout it does not
      own; what it can do is make one number govern the metrics that must grow
      with the type.  A host on a 1.5x display therefore writes
      `Scene.Theme := UIThemeDefault.Scaled(1.5)` and multiplies the numbers it
      puts into UIRectWH by the same 1.5.  F = 1 returns an identical copy. }
    function Scaled(const F: TDEFloat): TUITheme;
    { Two ready made palettes.  Dark is the deck palette (same hues the demo
      suite uses), Light exists to prove no widget hard codes a colour. }
    class function Dark: TUITheme;
    class function Light: TUITheme;
  end;

  { Palette identity.  A host that offers "F1 cycles the colour scheme" walks
    this enum instead of naming colours one by one, so adding a palette here is
    the only edit a new scheme needs. }
  TUIThemeKind = (utLab, utDark, utLight, utMidnight, utSolarizedLight,
    utContrast, utForest, utPaper);

const
  UIThemeKindCount = Ord(High(TUIThemeKind)) + 1;

type
  { Every palette in one call.  Named() returns a *new* instance the caller
    owns (a scene only borrows its theme), so a host can keep one instance per
    profile and switch by assignment.  Metrics are the Dark set in every
    palette: only colours differ, which is what makes the switch safe - no
    layout moves when a page changes scheme. }
  TUIThemes = class
  public
    class function Named(const Kind: TUIThemeKind): TUITheme;
    class function KindName(const Kind: TUIThemeKind): SystemString;
    class function Next(const Kind: TUIThemeKind): TUIThemeKind;
  end;

var
  { Process wide default, created in the initialization of this unit.  A scene
    may point at its own theme; widgets always read through the scene. }
  UIThemeDefault: TUITheme;

function UICol(r, g, b, a: TDEFloat): TDEColor;

implementation

function UICol(r, g, b, a: TDEFloat): TDEColor;
begin
  Result := DEColor(r, g, b, a);
end;

constructor TUITheme.Create;
begin
  inherited Create;
  { Neutral fallback, overwritten by Dark/Light. }
  FormBg := UICol(0.04, 0.05, 0.07, 1);
  FormGrid := UICol(0.10, 0.13, 0.17, 1);
  WindowBg := UICol(0.07, 0.09, 0.12, 1);
  WindowBorder := UICol(0.20, 0.30, 0.40, 0.85);
  WindowShadow := UICol(0.0, 0.0, 0.0, 0.35);
  TitleBarBg := UICol(0.10, 0.13, 0.17, 1);
  TitleBarInk := UICol(0.93, 0.95, 0.98, 1);
  PanelBg := UICol(0.08, 0.10, 0.13, 1);
  PanelStroke := UICol(0.18, 0.26, 0.34, 0.7);
  Ink := UICol(0.93, 0.95, 0.98, 1);
  Muted := UICol(0.52, 0.58, 0.65, 1);
  Accent := UICol(0.20, 0.80, 0.95, 1);
  AccentInk := UICol(0.03, 0.06, 0.08, 1);
  Danger := UICol(1.00, 0.36, 0.44, 1);
  ButtonBg := UICol(0.13, 0.17, 0.22, 1);
  ButtonBgHover := UICol(0.17, 0.23, 0.30, 1);
  ButtonBgPress := UICol(0.10, 0.13, 0.17, 1);
  ButtonStroke := UICol(0.26, 0.36, 0.46, 0.9);
  ButtonInk := UICol(0.93, 0.95, 0.98, 1);
  FieldBg := UICol(0.05, 0.07, 0.09, 1);
  FieldStroke := UICol(0.22, 0.30, 0.38, 0.9);
  FieldStrokeFocus := Accent;
  ToggleOn := Accent;
  ToggleOff := UICol(0.16, 0.20, 0.25, 1);
  ToggleMark := UICol(0.03, 0.06, 0.08, 1);
  FocusRing := UICol(0.35, 0.85, 1.00, 0.9);
  Caret := UICol(0.95, 0.98, 1.00, 1);
  TrackBg := UICol(0.16, 0.20, 0.25, 1);
  TrackFill := Accent;
  ThumbBg := UICol(0.82, 0.87, 0.92, 1);
  ThumbBgPress := UICol(0.95, 0.98, 1.00, 1);
  ThumbStroke := UICol(0.55, 0.62, 0.70, 1);
  FontSize := 15;
  FontSmall := 12;
  FontTitle := 16;
  RowHeight := 34;
  TitleHeight := 40;
  { Nine pixels of air above and below a line gives a 34 px row at the default
    16 px body type, which is where the old constant came from.  The point of
    keeping it as padding is that the row now follows the glyphs: a font whose
    line measures 20 px yields a 38 px row instead of a clipped one. }
  RowPad := 9;
  TitlePad := 6;
  PadX := 14;
  PadY := 10;
  Gap := 10;
  Stroke := 1;
  CaretWidth := 2;
  ButtonMinWidth := 96;
  ToggleBox := 18;
  FocusWidth := 2;
  FocusPad := 2;
  IconGap := 6;
  TrackHeight := 8;
  ThumbWidth := 12;
  ThumbHeight := 22;
  FieldMinWidth := 160;
  { A frame must hold the close box, one title line and one control row, and
    no more: the demo pages open frames as small as 400x160, and a floor above
    that made the grip snap them bigger on the first drag. }
  WindowMinWidth := 200;
  WindowMinHeight := 96;
end;

function TUITheme.Scaled(const F: TDEFloat): TUITheme;
begin
  Result := TUITheme.Create;
  Result.AssignFrom(Self);
  if F = 1 then
      Exit;
  Result.FontSize := FontSize * F;
  Result.FontSmall := FontSmall * F;
  Result.FontTitle := FontTitle * F;
  Result.RowHeight := RowHeight * F;
  Result.TitleHeight := TitleHeight * F;
  Result.RowPad := RowPad * F;
  Result.TitlePad := TitlePad * F;
  Result.PadX := PadX * F;
  Result.PadY := PadY * F;
  Result.Gap := Gap * F;
  { Stroke stays a hairline: scaling a 1 px frame to 1.5 px would blur it in
    both backends, and a 2 px frame at 2x is a design decision the host makes. }
  Result.CaretWidth := CaretWidth * F;
  Result.ButtonMinWidth := ButtonMinWidth * F;
  Result.ToggleBox := ToggleBox * F;
  { The ring and its pad scale with the type: on a 1.5x display a 2 px ring
    around a 27 px checkbox would read as a hairline that hugs the glyph. }
  Result.FocusWidth := Max(1, FocusWidth * F);
  Result.FocusPad := FocusPad * F;
  Result.IconGap := IconGap * F;
  Result.TrackHeight := TrackHeight * F;
  Result.ThumbWidth := ThumbWidth * F;
  Result.ThumbHeight := ThumbHeight * F;
  Result.FieldMinWidth := FieldMinWidth * F;
  Result.WindowMinWidth := WindowMinWidth * F;
  Result.WindowMinHeight := WindowMinHeight * F;
end;

procedure TUITheme.AssignFrom(Src: TUITheme);
begin
  if Src = nil then
      Exit;
  FormBg := Src.FormBg;
  FormGrid := Src.FormGrid;
  WindowBg := Src.WindowBg;
  WindowBorder := Src.WindowBorder;
  WindowShadow := Src.WindowShadow;
  TitleBarBg := Src.TitleBarBg;
  TitleBarInk := Src.TitleBarInk;
  PanelBg := Src.PanelBg;
  PanelStroke := Src.PanelStroke;
  Ink := Src.Ink;
  Muted := Src.Muted;
  Accent := Src.Accent;
  AccentInk := Src.AccentInk;
  Danger := Src.Danger;
  ButtonBg := Src.ButtonBg;
  ButtonBgHover := Src.ButtonBgHover;
  ButtonBgPress := Src.ButtonBgPress;
  ButtonStroke := Src.ButtonStroke;
  ButtonInk := Src.ButtonInk;
  FieldBg := Src.FieldBg;
  FieldStroke := Src.FieldStroke;
  FieldStrokeFocus := Src.FieldStrokeFocus;
  ToggleOn := Src.ToggleOn;
  ToggleOff := Src.ToggleOff;
  ToggleMark := Src.ToggleMark;
  FocusRing := Src.FocusRing;
  Caret := Src.Caret;
  TrackBg := Src.TrackBg;
  TrackFill := Src.TrackFill;
  ThumbBg := Src.ThumbBg;
  ThumbBgPress := Src.ThumbBgPress;
  ThumbStroke := Src.ThumbStroke;
  FontSize := Src.FontSize;
  FontSmall := Src.FontSmall;
  FontTitle := Src.FontTitle;
  RowHeight := Src.RowHeight;
  TitleHeight := Src.TitleHeight;
  RowPad := Src.RowPad;
  TitlePad := Src.TitlePad;
  PadX := Src.PadX;
  PadY := Src.PadY;
  Gap := Src.Gap;
  Stroke := Src.Stroke;
  CaretWidth := Src.CaretWidth;
  ButtonMinWidth := Src.ButtonMinWidth;
  ToggleBox := Src.ToggleBox;
  FocusWidth := Src.FocusWidth;
  FocusPad := Src.FocusPad;
  IconGap := Src.IconGap;
  TrackHeight := Src.TrackHeight;
  ThumbWidth := Src.ThumbWidth;
  ThumbHeight := Src.ThumbHeight;
  FieldMinWidth := Src.FieldMinWidth;
  WindowMinWidth := Src.WindowMinWidth;
  WindowMinHeight := Src.WindowMinHeight;
end;

class function TUITheme.Dark: TUITheme;
begin
  Result := TUITheme.Create;
end;

class function TUITheme.Light: TUITheme;
begin
  Result := TUITheme.Create;
  Result.FormBg := UICol(0.96, 0.97, 0.98, 1);
  Result.FormGrid := UICol(0.90, 0.92, 0.94, 1);
  Result.WindowBg := UICol(0.99, 0.99, 1.00, 1);
  Result.WindowBorder := UICol(0.72, 0.77, 0.82, 1);
  Result.WindowShadow := UICol(0.0, 0.0, 0.0, 0.14);
  Result.TitleBarBg := UICol(0.93, 0.95, 0.97, 1);
  Result.TitleBarInk := UICol(0.10, 0.13, 0.17, 1);
  Result.PanelBg := UICol(0.96, 0.97, 0.99, 1);
  Result.PanelStroke := UICol(0.78, 0.82, 0.86, 1);
  Result.Ink := UICol(0.10, 0.13, 0.17, 1);
  Result.Muted := UICol(0.42, 0.47, 0.53, 1);
  Result.Accent := UICol(0.05, 0.45, 0.72, 1);
  Result.AccentInk := UICol(1.0, 1.0, 1.0, 1);
  Result.Danger := UICol(0.78, 0.16, 0.26, 1);
  Result.ButtonBg := UICol(0.93, 0.95, 0.97, 1);
  Result.ButtonBgHover := UICol(0.88, 0.92, 0.96, 1);
  Result.ButtonBgPress := UICol(0.82, 0.88, 0.93, 1);
  Result.ButtonStroke := UICol(0.70, 0.76, 0.82, 1);
  Result.ButtonInk := UICol(0.10, 0.13, 0.17, 1);
  Result.FieldBg := UICol(1.0, 1.0, 1.0, 1);
  Result.FieldStroke := UICol(0.74, 0.79, 0.84, 1);
  Result.FieldStrokeFocus := Result.Accent;
  Result.ToggleOn := Result.Accent;
  Result.ToggleOff := UICol(0.86, 0.89, 0.92, 1);
  Result.ToggleMark := UICol(1.0, 1.0, 1.0, 1);
  Result.FocusRing := UICol(0.05, 0.45, 0.72, 0.9);
  Result.Caret := UICol(0.10, 0.13, 0.17, 1);
  Result.TrackBg := UICol(0.86, 0.89, 0.92, 1);
  Result.TrackFill := Result.Accent;
  Result.ThumbBg := UICol(1.0, 1.0, 1.0, 1);
  Result.ThumbBgPress := UICol(0.97, 0.98, 1.0, 1);
  Result.ThumbStroke := UICol(0.66, 0.72, 0.78, 1);
end;

{ ------------------------------- palettes -------------------------------- }

class function TUIThemes.Named(const Kind: TUIThemeKind): TUITheme;
begin
  case Kind of
    utLab:
      begin
        { The Render_Demo house style, sampled from the 217-325 series: page
          near-black #0D0805, section labels cream #EEE2D6, the one accent amber
          #FFCC33.  It is the first kind so a UI page and a canvas page read as
          one family, and it is where a page starts unless it asks otherwise. }
        Result := TUITheme.Dark;
        Result.FormBg := UICol(0.051, 0.031, 0.020, 1);
        Result.FormGrid := UICol(0.184, 0.125, 0.094, 1);
        Result.WindowBg := UICol(0.063, 0.039, 0.024, 1);
        Result.WindowBorder := UICol(0.290, 0.204, 0.145, 1);
        Result.WindowShadow := UICol(0.0, 0.0, 0.0, 0.45);
        Result.TitleBarBg := UICol(0.086, 0.055, 0.035, 1);
        Result.TitleBarInk := UICol(1.000, 0.984, 0.969, 1);
        Result.PanelBg := UICol(0.078, 0.051, 0.031, 1);
        Result.PanelStroke := UICol(0.240, 0.169, 0.118, 1);
        Result.Ink := UICol(0.933, 0.886, 0.839, 1);
        Result.Muted := UICol(0.600, 0.498, 0.435, 1);
        Result.Accent := UICol(1.000, 0.800, 0.200, 1);
        Result.AccentInk := UICol(0.102, 0.071, 0.024, 1);
        Result.Danger := UICol(0.878, 0.353, 0.235, 1);
        Result.ButtonBg := UICol(0.110, 0.071, 0.043, 1);
        Result.ButtonBgHover := UICol(0.157, 0.106, 0.067, 1);
        Result.ButtonBgPress := UICol(0.078, 0.051, 0.031, 1);
        Result.ButtonStroke := UICol(0.290, 0.204, 0.145, 1);
        Result.ButtonInk := UICol(0.933, 0.886, 0.839, 1);
        Result.FieldBg := UICol(0.043, 0.027, 0.016, 1);
        Result.FieldStroke := UICol(0.240, 0.169, 0.118, 1);
        Result.ToggleOff := UICol(0.157, 0.106, 0.067, 1);
        Result.ToggleMark := UICol(0.102, 0.071, 0.024, 1);
        Result.FocusRing := UICol(1.000, 0.800, 0.200, 0.9);
        Result.Caret := UICol(1.000, 0.800, 0.200, 1);
        { Accent is the whole story of this palette, so every derived colour has
          to follow it: a checked box, a progress fill and a focused field that
          kept the cold blue default would read as a different theme. }
        Result.ToggleOn := Result.Accent;
        Result.TrackFill := Result.Accent;
        Result.FieldStrokeFocus := Result.Accent;
        Result.TrackBg := UICol(0.157, 0.106, 0.067, 1);
        Result.ThumbBg := UICol(0.933, 0.886, 0.839, 1);
        Result.ThumbBgPress := UICol(1.000, 0.800, 0.200, 1);
        Result.ThumbStroke := UICol(1.000, 0.800, 0.200, 1);
        Exit;
      end;
    utLight: Exit(TUITheme.Light);
    utMidnight:
      begin
        { Deep navy: the same dark structure as the deck palette with a colder
          accent, for pages that sit next to blue artwork. }
        Result := TUITheme.Dark;
        Result.FormBg := UICol(0.03, 0.05, 0.09, 1);
        Result.FormGrid := UICol(0.07, 0.11, 0.18, 1);
        Result.WindowBg := UICol(0.06, 0.09, 0.16, 1);
        Result.WindowBorder := UICol(0.22, 0.34, 0.55, 0.9);
        Result.WindowShadow := UICol(0.0, 0.0, 0.02, 0.40);
        Result.TitleBarBg := UICol(0.08, 0.14, 0.26, 1);
        Result.TitleBarInk := UICol(0.90, 0.94, 1.00, 1);
        Result.PanelBg := UICol(0.05, 0.08, 0.14, 1);
        Result.PanelStroke := UICol(0.18, 0.28, 0.44, 0.75);
        Result.Ink := UICol(0.90, 0.94, 1.00, 1);
        Result.Muted := UICol(0.50, 0.58, 0.70, 1);
        Result.Accent := UICol(0.30, 0.60, 1.00, 1);
        Result.AccentInk := UICol(0.02, 0.04, 0.09, 1);
        Result.Danger := UICol(1.00, 0.36, 0.42, 1);
        Result.ButtonBg := UICol(0.10, 0.15, 0.24, 1);
        Result.ButtonBgHover := UICol(0.14, 0.21, 0.33, 1);
        Result.ButtonBgPress := UICol(0.08, 0.12, 0.19, 1);
        Result.ButtonStroke := UICol(0.24, 0.36, 0.52, 0.9);
        Result.ButtonInk := UICol(0.92, 0.95, 1.00, 1);
        Result.FieldBg := UICol(0.03, 0.06, 0.11, 1);
        Result.FieldStroke := UICol(0.20, 0.30, 0.45, 0.9);
        Result.FieldStrokeFocus := Result.Accent;
        Result.ToggleOff := UICol(0.12, 0.18, 0.28, 1);
        Result.ToggleMark := UICol(0.02, 0.04, 0.09, 1);
        Result.FocusRing := UICol(0.40, 0.70, 1.00, 0.9);
        Result.Caret := UICol(0.88, 0.94, 1.00, 1);
        Result.TrackBg := UICol(0.12, 0.18, 0.28, 1);
        Result.ThumbBg := UICol(0.78, 0.86, 0.96, 1);
        Result.ThumbBgPress := UICol(0.92, 0.96, 1.00, 1);
        Result.ThumbStroke := UICol(0.50, 0.60, 0.74, 1);
        Exit;
      end;
    utSolarizedLight:
      begin
        { Solarized light: warm paper with the canonical blue accent.  Kept as a
          full palette, not an accent swap, so every control keeps contrast. }
        Result := TUITheme.Light;
        Result.FormBg := UICol(0.992, 0.965, 0.890, 1);
        Result.FormGrid := UICol(0.930, 0.910, 0.840, 1);
        Result.WindowBg := UICol(0.980, 0.960, 0.890, 1);
        Result.WindowBorder := UICol(0.800, 0.770, 0.690, 1);
        Result.TitleBarBg := UICol(0.930, 0.910, 0.840, 1);
        Result.TitleBarInk := UICol(0.150, 0.220, 0.260, 1);
        Result.PanelBg := UICol(0.960, 0.940, 0.870, 1);
        Result.PanelStroke := UICol(0.830, 0.800, 0.710, 1);
        Result.Ink := UICol(0.160, 0.240, 0.280, 1);
        Result.Muted := UICol(0.420, 0.480, 0.500, 1);
        Result.Accent := UICol(0.150, 0.550, 0.820, 1);
        Result.Danger := UICol(0.860, 0.200, 0.180, 1);
        Result.ButtonBg := UICol(0.940, 0.920, 0.850, 1);
        Result.ButtonBgHover := UICol(0.890, 0.870, 0.790, 1);
        Result.ButtonBgPress := UICol(0.850, 0.820, 0.740, 1);
        Result.ButtonStroke := UICol(0.790, 0.760, 0.670, 1);
        Result.ButtonInk := UICol(0.160, 0.240, 0.280, 1);
        Result.FieldBg := UICol(1.000, 0.990, 0.950, 1);
        Result.FieldStroke := UICol(0.800, 0.770, 0.680, 1);
        Result.ToggleOff := UICol(0.870, 0.850, 0.770, 1);
        Result.FocusRing := UICol(0.150, 0.550, 0.820, 0.9);
        Result.Caret := UICol(0.160, 0.240, 0.280, 1);
        Result.TrackBg := UICol(0.870, 0.850, 0.770, 1);
        Result.ThumbStroke := UICol(0.720, 0.690, 0.600, 1);
        Exit;
      end;
    utContrast:
      begin
        { Maximum contrast: pure black and white with a yellow accent, for a
          projector or a bright room.  Danger is a red that survives on black. }
        Result := TUITheme.Dark;
        Result.FormBg := UICol(0.0, 0.0, 0.0, 1);
        Result.FormGrid := UICol(0.10, 0.10, 0.10, 1);
        Result.WindowBg := UICol(0.0, 0.0, 0.0, 1);
        Result.WindowBorder := UICol(1.0, 1.0, 1.0, 1);
        Result.WindowShadow := UICol(0.0, 0.0, 0.0, 0.0);
        Result.TitleBarBg := UICol(0.0, 0.0, 0.0, 1);
        Result.TitleBarInk := UICol(1.0, 1.0, 0.0, 1);
        Result.PanelBg := UICol(0.0, 0.0, 0.0, 1);
        Result.PanelStroke := UICol(1.0, 1.0, 1.0, 1);
        Result.Ink := UICol(1.0, 1.0, 1.0, 1);
        Result.Muted := UICol(0.80, 0.80, 0.80, 1);
        Result.Accent := UICol(1.0, 0.88, 0.0, 1);
        Result.AccentInk := UICol(0.0, 0.0, 0.0, 1);
        Result.Danger := UICol(1.0, 0.25, 0.25, 1);
        Result.ButtonBg := UICol(0.0, 0.0, 0.0, 1);
        Result.ButtonBgHover := UICol(0.20, 0.20, 0.0, 1);
        Result.ButtonBgPress := UICol(0.30, 0.26, 0.0, 1);
        Result.ButtonStroke := UICol(1.0, 1.0, 1.0, 1);
        Result.ButtonInk := UICol(1.0, 1.0, 1.0, 1);
        Result.FieldBg := UICol(0.0, 0.0, 0.0, 1);
        Result.FieldStroke := UICol(1.0, 1.0, 1.0, 1);
        Result.ToggleOff := UICol(0.15, 0.15, 0.15, 1);
        Result.ToggleMark := UICol(0.0, 0.0, 0.0, 1);
        Result.FocusRing := UICol(1.0, 1.0, 0.0, 1);
        Result.Caret := UICol(1.0, 1.0, 0.0, 1);
        Result.TrackBg := UICol(0.20, 0.20, 0.20, 1);
        Result.ThumbBg := UICol(1.0, 1.0, 1.0, 1);
        Result.ThumbBgPress := UICol(1.0, 1.0, 0.0, 1);
        Result.ThumbStroke := UICol(1.0, 1.0, 0.0, 1);
        Exit;
      end;
    utForest:
      begin
        { Dark green: for pages about terrain, life or growth. }
        Result := TUITheme.Dark;
        Result.FormBg := UICol(0.03, 0.08, 0.05, 1);
        Result.FormGrid := UICol(0.06, 0.14, 0.09, 1);
        Result.WindowBg := UICol(0.05, 0.11, 0.07, 1);
        Result.WindowBorder := UICol(0.22, 0.42, 0.28, 0.9);
        Result.TitleBarBg := UICol(0.07, 0.16, 0.10, 1);
        Result.TitleBarInk := UICol(0.90, 0.97, 0.91, 1);
        Result.PanelBg := UICol(0.04, 0.10, 0.06, 1);
        Result.PanelStroke := UICol(0.18, 0.34, 0.22, 0.75);
        Result.Ink := UICol(0.90, 0.97, 0.91, 1);
        Result.Muted := UICol(0.55, 0.68, 0.57, 1);
        Result.Accent := UICol(0.38, 0.85, 0.48, 1);
        Result.AccentInk := UICol(0.02, 0.10, 0.04, 1);
        Result.Danger := UICol(0.95, 0.40, 0.36, 1);
        Result.ButtonBg := UICol(0.08, 0.17, 0.11, 1);
        Result.ButtonBgHover := UICol(0.11, 0.23, 0.15, 1);
        Result.ButtonBgPress := UICol(0.06, 0.13, 0.08, 1);
        Result.ButtonStroke := UICol(0.24, 0.42, 0.28, 0.9);
        Result.ButtonInk := UICol(0.92, 0.98, 0.93, 1);
        Result.FieldBg := UICol(0.03, 0.08, 0.05, 1);
        Result.FieldStroke := UICol(0.20, 0.38, 0.25, 0.9);
        Result.ToggleOff := UICol(0.12, 0.22, 0.15, 1);
        Result.ToggleMark := UICol(0.02, 0.10, 0.04, 1);
        Result.FocusRing := UICol(0.45, 0.95, 0.55, 0.9);
        Result.Caret := UICol(0.90, 0.98, 0.91, 1);
        Result.TrackBg := UICol(0.12, 0.23, 0.15, 1);
        Result.ThumbBg := UICol(0.82, 0.92, 0.84, 1);
        Result.ThumbStroke := UICol(0.52, 0.66, 0.55, 1);
        Exit;
      end;
    utPaper:
      begin
        { Warm paper with a rust accent: a light scheme for long reading. }
        Result := TUITheme.Light;
        Result.FormBg := UICol(0.960, 0.940, 0.880, 1);
        Result.FormGrid := UICol(0.910, 0.880, 0.810, 1);
        Result.WindowBg := UICol(0.980, 0.960, 0.910, 1);
        Result.WindowBorder := UICol(0.780, 0.740, 0.650, 1);
        Result.TitleBarBg := UICol(0.920, 0.890, 0.820, 1);
        Result.TitleBarInk := UICol(0.180, 0.160, 0.130, 1);
        Result.PanelBg := UICol(0.950, 0.920, 0.860, 1);
        Result.PanelStroke := UICol(0.800, 0.760, 0.680, 1);
        Result.Ink := UICol(0.180, 0.160, 0.130, 1);
        Result.Muted := UICol(0.450, 0.410, 0.360, 1);
        Result.Accent := UICol(0.700, 0.340, 0.120, 1);
        Result.AccentInk := UICol(1.000, 0.980, 0.950, 1);
        Result.Danger := UICol(0.720, 0.180, 0.140, 1);
        Result.ButtonBg := UICol(0.940, 0.910, 0.850, 1);
        Result.ButtonBgHover := UICol(0.900, 0.860, 0.790, 1);
        Result.ButtonBgPress := UICol(0.860, 0.810, 0.730, 1);
        Result.ButtonStroke := UICol(0.770, 0.720, 0.630, 1);
        Result.ButtonInk := UICol(0.180, 0.160, 0.130, 1);
        Result.FieldBg := UICol(1.000, 0.990, 0.960, 1);
        Result.FieldStroke := UICol(0.790, 0.740, 0.650, 1);
        Result.ToggleOff := UICol(0.860, 0.820, 0.750, 1);
        Result.FocusRing := UICol(0.700, 0.340, 0.120, 0.9);
        Result.Caret := UICol(0.180, 0.160, 0.130, 1);
        Result.TrackBg := UICol(0.860, 0.820, 0.750, 1);
        Result.ThumbStroke := UICol(0.720, 0.680, 0.600, 1);
        Exit;
      end;
  end;
  { utDark is also the fallback: a kind value outside the enum cannot happen in
    Pascal, but the function still has to return an owned instance. }
  Result := TUITheme.Dark;
end;

class function TUIThemes.KindName(const Kind: TUIThemeKind): SystemString;
begin
  case Kind of
    utLab: Result := 'Canvas Lab';
    utLight: Result := 'Light';
    utMidnight: Result := 'Midnight';
    utSolarizedLight: Result := 'Solarized Light';
    utContrast: Result := 'High Contrast';
    utForest: Result := 'Forest';
    utPaper: Result := 'Paper';
  else
    Result := 'Dark';
  end;
end;

class function TUIThemes.Next(const Kind: TUIThemeKind): TUIThemeKind;
begin
  if Ord(Kind) >= Ord(High(TUIThemeKind)) then
      Result := Low(TUIThemeKind)
  else
      Result := TUIThemeKind(Ord(Kind) + 1);
end;

initialization
  UIThemeDefault := TUITheme.Dark;

finalization
  FreeAndNil(UIThemeDefault);

end.
