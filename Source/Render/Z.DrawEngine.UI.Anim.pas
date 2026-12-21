unit Z.DrawEngine.UI.Anim;

{
  Scene level animation.

  A window that appears all at once is what every toolkit does and it is why
  they all feel the same.  A game window assembles: pieces fly in from off
  screen, land, and the panel is suddenly there.  Closing does the opposite.

  Design notes:
    * an animation is a rectangle move over time, nothing more.  Every visible
      property of a control (label, sliding panel, popup) ultimately moves a
      rectangle, so one primitive covers them all;
    * the clock is the scene's existing tick, so a host needs no second timer.
      The animator binds itself to Scene.AnimTick in its constructor;
    * a view can be freed while animating (a window closes).  Before each touch
      the animator asks Scene.Contains, which walks live objects only, so a dead
      pointer is never dereferenced;
    * off screen means outside the scene rectangle.  The scene paints into the
      window surface, so a control that flies out is clipped by the surface
      without needing a clip rectangle.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core;

type
  TUIEase = (ueLinear, ueOutQuad, ueOutCubic, ueInCubic, ueInOutCubic,
    ueOutBack, ueOutElastic);

  { Where a flown piece comes from, or goes to. }
  TUIEdge = (edLeft, edRight, edTop, edBottom, edRandom, edAuto);

  TUIAnim = class
  public
    View: TUIView;
    From, Target: TUIRect;
    Delay, Dur: Double;
    Elapsed: Double;
    Ease: TUIEase;
    Tag: Integer;
  end;

  { Where a piece belongs.  FlyIn needs a destination; after a FlyOut the view
    sits off screen, so its current rectangle is no longer the answer.  The
    animator remembers the rectangle a piece had when it was first captured and
    flies back to that. }
  TUIHome = class
  public
    View: TUIView;
    Rect: TUIRect;
  end;

  TUIAnimator = class
  private
    FScene: TUIScene;
    FItems: TList;
    FHomes: TList;
    FAutoRepaint: Boolean;
    procedure Step(Dt: Double);
    function SceneW: TDEFloat;
    function SceneH: TDEFloat;
    procedure Add(A: TUIAnim);
    function HomeOf(V: TUIView): TUIRect;
  public
    constructor Create(AScene: TUIScene);
    destructor Destroy; override;

    { Moves V to Target over DurMs.  Returns the running animation so a caller
      can tag it; the animator owns it either way. }
    function MoveTo(V: TUIView; const Target: TUIRect; DurMs: Integer;
      Ease: TUIEase = ueOutCubic; DelayMs: Integer = 0): TUIAnim;
    { Drops every animation of V (it is about to be hidden or re-laid out). }
    procedure Cancel(V: TUIView);
    procedure Clear;
    function Busy: Boolean;
    function Count: Integer;
    { Records the current rectangle of every view as its home.  Call once after
      the layout is built; call again after a resize. }
    procedure RememberHome(const Views: array of TUIView);
    procedure RememberHomeOf(Parent: TUIView);

    { Entrance and exit.  A piece starts just outside the scene on Edge and
      flies to the rectangle the layout gave it; exit is the mirror.  Stagger
      delays piece I by I * StaggerMs, which is what makes an assembly read as
      an assembly rather than a single twitch. }
    procedure FlyIn(const Views: array of TUIView; DurMs: Integer = 420;
      StaggerMs: Integer = 40; Ease: TUIEase = ueOutCubic;
      Edge: TUIEdge = edAuto);
    procedure FlyOut(const Views: array of TUIView; DurMs: Integer = 300;
      StaggerMs: Integer = 24; Ease: TUIEase = ueInCubic;
      Edge: TUIEdge = edAuto);
    { Same, over every visible child of Parent. }
    procedure FlyInChildren(Parent: TUIView; DurMs: Integer = 420;
      StaggerMs: Integer = 40; Ease: TUIEase = ueOutCubic;
      Edge: TUIEdge = edAuto);
    procedure FlyOutChildren(Parent: TUIView; DurMs: Integer = 300;
      StaggerMs: Integer = 24; Ease: TUIEase = ueInCubic;
      Edge: TUIEdge = edAuto);

    property AutoRepaint: Boolean read FAutoRepaint write FAutoRepaint;
  end;

function UIApplyEase(E: TUIEase; T: Double): Double;
function UILerpRect(const A, B: TUIRect; T: Double): TUIRect;

implementation

function UIApplyEase(E: TUIEase; T: Double): Double;
var
  U: Double;
begin
  if T <= 0 then
      Exit(0);
  if T >= 1 then
      Exit(1);
  case E of
    ueOutQuad:
      begin
        U := 1 - T;
        Result := 1 - U * U;
      end;
    ueOutCubic:
      begin
        U := 1 - T;
        Result := 1 - U * U * U;
      end;
    ueInCubic:
      Result := T * T * T;
    ueInOutCubic:
      if T < 0.5 then
          Result := 4 * T * T * T
      else
        begin
          U := 2 - 2 * T;
          Result := 1 - U * U * U / 2;
        end;
    ueOutBack:
      begin
        U := T - 1;
        Result := 1 + 2.70158 * U * U * U + 1.70158 * U * U;
      end;
    ueOutElastic:
      begin
        U := T - 1;
        Result := Power(2, -10 * T) * Sin((T * 10 - 0.75) * (2 * Pi / 3)) + 1;
      end;
  else
    Result := T;
  end;
  if Result < -0.35 then
      Result := -0.35;
  if Result > 1.35 then
      Result := 1.35;
end;

function UILerpRect(const A, B: TUIRect; T: Double): TUIRect;
begin
  Result := UIRect(A[0, 0] + (B[0, 0] - A[0, 0]) * T,
    A[0, 1] + (B[0, 1] - A[0, 1]) * T,
    A[1, 0] + (B[1, 0] - A[1, 0]) * T,
    A[1, 1] + (B[1, 1] - A[1, 1]) * T);
end;

{ --------------------------------- TUIAnimator ---------------------------- }

constructor TUIAnimator.Create(AScene: TUIScene);
begin
  inherited Create;
  FScene := AScene;
  FItems := TList.Create;
  FHomes := TList.Create;
  FAutoRepaint := True;
  if FScene <> nil then
      FScene.AddAnimTick(Step);
end;

destructor TUIAnimator.Destroy;
var
  I: Integer;
  Mine: TUITickProc;

begin
  if (FScene <> nil) then
    begin
      Mine := Step;
      FScene.RemoveAnimTick(Mine);
    end;
  Clear;
  FreeAndNil(FItems);
  for I := 0 to FHomes.Count - 1 do
      TUIHome(FHomes[I]).Free;
  FreeAndNil(FHomes);
  inherited Destroy;
end;

procedure TUIAnimator.RememberHome(const Views: array of TUIView);
var
  I, J: Integer;
  V: TUIView;
  H: TUIHome;
  Found: Boolean;
begin
  for I := 0 to High(Views) do
    begin
      V := Views[I];
      if V = nil then
          Continue;
      Found := False;
      for J := 0 to FHomes.Count - 1 do
          if TUIHome(FHomes[J]).View = V then
            begin
              TUIHome(FHomes[J]).Rect := V.Bounds;
              Found := True;
              Break;
            end;
      if not Found then
        begin
          H := TUIHome.Create;
          H.View := V;
          H.Rect := V.Bounds;
          FHomes.Add(H);
        end;
    end;
end;

procedure TUIAnimator.RememberHomeOf(Parent: TUIView);
var
  I, N: Integer;
  List: array of TUIView;
begin
  if Parent = nil then
      Exit;
  SetLength(List, Parent.ChildCount);
  N := 0;
  for I := 0 to Parent.ChildCount - 1 do
    begin
      List[N] := Parent.Children[I];
      Inc(N);
    end;
  SetLength(List, N);
  RememberHome(List);
end;

function TUIAnimator.HomeOf(V: TUIView): TUIRect;
var
  I: Integer;
  H: TUIHome;
begin
  for I := 0 to FHomes.Count - 1 do
      if TUIHome(FHomes[I]).View = V then
          Exit(TUIHome(FHomes[I]).Rect);
  { First sighting: where it stands now is where it belongs. }
  H := TUIHome.Create;
  H.View := V;
  H.Rect := V.Bounds;
  FHomes.Add(H);
  Result := H.Rect;
end;

function TUIAnimator.SceneW: TDEFloat;
begin
  if FScene <> nil then
      Result := FScene.Width
  else
      Result := 800;
end;

function TUIAnimator.SceneH: TDEFloat;
begin
  if FScene <> nil then
      Result := FScene.Height
  else
      Result := 600;
end;

procedure TUIAnimator.Clear;
var
  I: Integer;
begin
  for I := 0 to FItems.Count - 1 do
      TUIAnim(FItems[I]).Free;
  FItems.Clear;
end;

function TUIAnimator.Count: Integer;
begin
  Result := FItems.Count;
end;

function TUIAnimator.Busy: Boolean;
begin
  Result := FItems.Count > 0;
end;

procedure TUIAnimator.Cancel(V: TUIView);
var
  I: Integer;
begin
  for I := FItems.Count - 1 downto 0 do
      if TUIAnim(FItems[I]).View = V then
        begin
          TUIAnim(FItems[I]).Free;
          FItems.Delete(I);
        end;
end;

function TUIAnimator.MoveTo(V: TUIView; const Target: TUIRect;
  DurMs: Integer; Ease: TUIEase; DelayMs: Integer): TUIAnim;
begin
  Cancel(V);
  Result := TUIAnim.Create;
  Result.View := V;
  Result.From := V.Bounds;
  Result.Target := Target;
  Result.Dur := DurMs / 1000;
  if Result.Dur < 0.001 then
      Result.Dur := 0.001;
  Result.Delay := DelayMs / 1000;
  Result.Elapsed := 0;
  Result.Ease := Ease;
  Add(Result);
end;

procedure TUIAnimator.Add(A: TUIAnim);
begin
  FItems.Add(A);
end;

procedure TUIAnimator.Step(Dt: Double);
var
  I: Integer;
  A: TUIAnim;
  T: Double;
  R: TUIRect;
begin
  if FItems.Count = 0 then
      Exit;
  for I := FItems.Count - 1 downto 0 do
    begin
      A := TUIAnim(FItems[I]);
      { A closed window freed its children; the pointer is stale, so ask the
        tree - which only walks live objects - instead of dereferencing it. }
      if (FScene <> nil) and not FScene.Contains(A.View) then
        begin
          FItems.Delete(I);
          A.Free;
          Continue;
        end;
      A.Elapsed := A.Elapsed + Dt;
      T := (A.Elapsed - A.Delay) / A.Dur;
      if T <= 0 then
          Continue;
      if T >= 1 then
        begin
          T := 1;
          R := A.Target;
        end
      else
          R := UILerpRect(A.From, A.Target, UIApplyEase(A.Ease, T));
      A.View.Bounds := R;
      if T >= 1 then
        begin
          FItems.Delete(I);
          A.Free;
        end;
    end;
  if FAutoRepaint and (FScene <> nil) then
      FScene.Invalidate;
end;

{ Entrance / exit ---------------------------------------------------------- }

{ A deterministic "random" edge: the same page assembles the same way twice,
  which is what a demo and a test both need. }
function EdgeForIndex(Edge: TUIEdge; Index: Integer): TUIEdge;
begin
  if Edge <> edRandom then
      Exit(Edge);
  case (Index * 5 + 3) mod 4 of
    0: Result := edLeft;
    1: Result := edTop;
    2: Result := edRight;
  else
    Result := edBottom;
  end;
end;

{ Auto picks the edge nearest the piece, so a button at the bottom leaves
  downwards instead of crossing the whole window.  Fragments of one assembly
  then read as one burst from the panel edge, not four unrelated slides. }
function AutoEdge(V: TUIView; const R: TUIRect; W, H: TDEFloat): TUIEdge;
var
  DL, DR, DT, DB: TDEFloat;
begin
  DL := R[0, 0];
  DR := W - R[1, 0];
  DT := R[0, 1];
  DB := H - R[1, 1];
  if (DL <= DR) and (DL <= DT) and (DL <= DB) then
      Result := edLeft
  else if (DR <= DT) and (DR <= DB) then
      Result := edRight
  else if DT <= DB then
      Result := edTop
  else
      Result := edBottom;
end;

function OffRect(const R: TUIRect; Edge: TUIEdge; W, H: TDEFloat;
  From: Boolean): TUIRect;
var
  RW, RH, Gap: TDEFloat;
begin
  RW := UIRectWidth(R);
  RH := UIRectHeight(R);
  Gap := 48;
  case Edge of
    edLeft:
      Result := UIRectWH(-RW - Gap, R[0, 1], RW, RH);
    edRight:
      Result := UIRectWH(W + Gap, R[0, 1], RW, RH);
    edTop:
      Result := UIRectWH(R[0, 0], -RH - Gap, RW, RH);
  else
    Result := UIRectWH(R[0, 0], H + Gap, RW, RH);
  end;
  if not From then
      { Exit keeps the size it has; nothing else to do. }
      Result := Result;
end;

procedure TUIAnimator.FlyIn(const Views: array of TUIView; DurMs, StaggerMs: Integer;
  Ease: TUIEase; Edge: TUIEdge);
var
  I: Integer;
  V: TUIView;
  Target, Start: TUIRect;
  E: TUIEdge;
  W, H: TDEFloat;
begin
  W := SceneW;
  H := SceneH;
  for I := 0 to High(Views) do
    begin
      V := Views[I];
      if V = nil then
          Continue;
      Target := HomeOf(V);
      E := Edge;
      if E = edAuto then
          E := AutoEdge(V, Target, W, H);
      E := EdgeForIndex(E, I);
      Start := OffRect(Target, E, W, H, True);
      V.Bounds := Start;
      MoveTo(V, Target, DurMs, Ease, I * StaggerMs);
    end;
end;

procedure TUIAnimator.FlyOut(const Views: array of TUIView; DurMs, StaggerMs: Integer;
  Ease: TUIEase; Edge: TUIEdge);
var
  I: Integer;
  V: TUIView;
  Current, Away: TUIRect;
  E: TUIEdge;
  W, H: TDEFloat;
begin
  W := SceneW;
  H := SceneH;
  for I := 0 to High(Views) do
    begin
      V := Views[I];
      if V = nil then
          Continue;
      Current := V.Bounds;
      E := Edge;
      if E = edAuto then
          E := AutoEdge(V, Current, W, H);
      E := EdgeForIndex(E, I);
      Away := OffRect(Current, E, W, H, False);
      MoveTo(V, Away, DurMs, Ease, I * StaggerMs);
    end;
end;

procedure TUIAnimator.FlyInChildren(Parent: TUIView; DurMs, StaggerMs: Integer;
  Ease: TUIEase; Edge: TUIEdge);
var
  I, N: Integer;
  List: array of TUIView;
begin
  if Parent = nil then
      Exit;
  N := 0;
  SetLength(List, Parent.ChildCount);
  for I := 0 to Parent.ChildCount - 1 do
    begin
      if not Parent.Children[I].Visible then
          Continue;
      List[N] := Parent.Children[I];
      Inc(N);
    end;
  SetLength(List, N);
  FlyIn(List, DurMs, StaggerMs, Ease, Edge);
end;

procedure TUIAnimator.FlyOutChildren(Parent: TUIView; DurMs, StaggerMs: Integer;
  Ease: TUIEase; Edge: TUIEdge);
var
  I, N: Integer;
  List: array of TUIView;
begin
  if Parent = nil then
      Exit;
  N := 0;
  SetLength(List, Parent.ChildCount);
  for I := 0 to Parent.ChildCount - 1 do
    begin
      if not Parent.Children[I].Visible then
          Continue;
      List[N] := Parent.Children[I];
      Inc(N);
    end;
  SetLength(List, N);
  FlyOut(List, DurMs, StaggerMs, Ease, Edge);
end;

end.
