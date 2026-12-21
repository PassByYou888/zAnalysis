unit ZUIDemo.IME;

{
  Places the IME composition and candidate windows under a caret.

  The UI layer paints the whole interface into one surface, so Windows has no
  idea where the insertion point is: an IME keeps its candidate list at the
  default corner of the window, far away from the text being typed.  A host that
  knows the caret rectangle can tell the IME where the composition starts
  (ImmSetCompositionWindow) and where the candidate list may not cover
  (ImmSetCandidateWindow) - that is all this unit does, and it is the difference
  between a Chinese or Japanese user seeing the candidates under the field and
  seeing them in the corner.

  Coordinates: the caller passes the caret in client pixels of the window.  The
  two Windows structures disagree on this point - a COMPOSITIONFORM talks client
  coordinates, a CANDIDATEFORM talks screen coordinates - so the conversion is
  done here, once, instead of in every host.
}

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  {$IFDEF MSWINDOWS}Windows,{$ENDIF} SysUtils;

type
  { A caret rectangle in client pixels: the bar the text field draws. }
  TZUICaretRect = record
    X, Y, W, H: Integer;
  end;

{ Points the IME at R, in client pixels of AWindow.  False means the system has
  no IME context for this window (no IME installed, or the window detached it),
  which a host should read as "there is nothing to position". }
function ZUIPlaceIME(AWindow: THandle; const R: TZUICaretRect): Boolean;

{ Sends the IME back to its default placement.  A host calls this when the focus
  leaves the text field: a candidate list hanging under an empty spot looks like
  a bug even though it is only stale state. }
procedure ZUIRestoreIME(AWindow: THandle);

implementation

{$IFDEF MSWINDOWS}

const
  { dwStyle values of the two structures.  They are not in the RTL's Windows
    unit, and both are part of the documented imm32 contract. }
  CFS_POINT = $0002;
  CFS_EXCLUDE = $0080;

type
  TCompositionForm = record
    dwStyle: DWORD;
    ptCurrentPos: TPoint;
    rcArea: TRect;
  end;

  TCandidateForm = record
    dwIndex: DWORD;
    dwStyle: DWORD;
    ptCurrentPos: TPoint;
    rcArea: TRect;
  end;

function ImmGetContext(hWnd: HWND): THandle; stdcall;
  external 'imm32' name 'ImmGetContext';
function ImmReleaseContext(hWnd: HWND; hIMC: THandle): BOOL; stdcall;
  external 'imm32' name 'ImmReleaseContext';
function ImmSetCompositionWindow(hIMC: THandle; const Form: TCompositionForm): BOOL;
  stdcall; external 'imm32' name 'ImmSetCompositionWindow';
function ImmSetCandidateWindow(hIMC: THandle; const Form: TCandidateForm): BOOL;
  stdcall; external 'imm32' name 'ImmSetCandidateWindow';

function ZUIPlaceIME(AWindow: THandle; const R: TZUICaretRect): Boolean;
var
  Ctx: THandle;
  Comp: TCompositionForm;
  Cand: TCandidateForm;
  W, H: Integer;
  TL, BR: TPoint;
begin
  Result := False;
  if AWindow = 0 then
      Exit;
  Ctx := ImmGetContext(AWindow);
  if Ctx = 0 then
      Exit;
  try
    W := R.W;
    if W < 1 then
        W := 1;
    H := R.H;
    if H < 1 then
        H := 1;

    { Composition: the IME draws the pre-edit text from this point down, in
      client coordinates.  The bottom of the caret is where the text continues.
      Fields are assigned one by one: the RTL ships two different Point/Rect
      helpers and a qualified assignment keeps this unit free of that choice. }
    FillChar(Comp, SizeOf(Comp), 0);
    Comp.dwStyle := CFS_POINT;
    Comp.ptCurrentPos.X := R.X;
    Comp.ptCurrentPos.Y := R.Y + H;
    Comp.rcArea.Left := R.X;
    Comp.rcArea.Top := R.Y;
    Comp.rcArea.Right := R.X + W;
    Comp.rcArea.Bottom := R.Y + H;
    ImmSetCompositionWindow(Ctx, Comp);

    { Candidate list: screen coordinates, and the caret rectangle is excluded so
      the list opens below or beside the text instead of on top of it. }
    TL.X := R.X;
    TL.Y := R.Y;
    BR.X := R.X + W;
    BR.Y := R.Y + H;
    Windows.ClientToScreen(AWindow, TL);
    Windows.ClientToScreen(AWindow, BR);
    FillChar(Cand, SizeOf(Cand), 0);
    Cand.dwIndex := 0;
    Cand.dwStyle := CFS_EXCLUDE;
    Cand.ptCurrentPos.X := TL.X;
    Cand.ptCurrentPos.Y := BR.Y;
    Cand.rcArea.Left := TL.X;
    Cand.rcArea.Top := TL.Y;
    Cand.rcArea.Right := BR.X;
    Cand.rcArea.Bottom := BR.Y;
    ImmSetCandidateWindow(Ctx, Cand);
    Result := True;
  finally
    ImmReleaseContext(AWindow, Ctx);
  end;
end;

procedure ZUIRestoreIME(AWindow: THandle);
var
  Ctx: THandle;
  Comp: TCompositionForm;
begin
  if AWindow = 0 then
      Exit;
  Ctx := ImmGetContext(AWindow);
  if Ctx = 0 then
      Exit;
  try
    { dwStyle 0 is CFS_DEFAULT: the IME goes back to its own idea of a place,
      which is what every other window on the desktop uses. }
    FillChar(Comp, SizeOf(Comp), 0);
    ImmSetCompositionWindow(Ctx, Comp);
  finally
    ImmReleaseContext(AWindow, Ctx);
  end;
end;

{$ELSE}

function ZUIPlaceIME(AWindow: THandle; const R: TZUICaretRect): Boolean;
begin
  Result := False;
end;

procedure ZUIRestoreIME(AWindow: THandle);
begin
end;

{$ENDIF}

end.
