program _327_WindowStack;

{
  Z UI demo 271 - window management.

  What to click
  -------------
    a title bar          drag it; the clicked window comes to the front
    the corner grip      drag it: the frame grows, never shrinks below its
                         minimum size, and stays inside the parent rectangle
    the close box        that window goes away
    OPEN MODAL           a dialog joins the modal stack; every click behind it
                         is refused until it closes (Esc, OK, CANCEL or X)
    NEW WINDOW           adds another frame, cascaded

  Shared keys: F1 theme, F2 GL/software, F3 glyph cache, F5 still, Tab focus.
}

{$MODE DELPHI}{$H+}

{ A GUI subsystem binary: the page is the only window, no console box behind it. }
{$APPTYPE GUI}

uses
  Interfaces, Forms, Controls, Graphics, Classes, SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Window, Z.DrawEngine.UI.List,
  Z.DrawEngine.UI.Popup, Z.DrawEngine.UI.Combo, Z.DrawEngine.UI.Text,
  ZUIDemo.Host;

type
  TDemo = class(TZUIDemoForm)
  private
    FBase: TUIWindow;
    FDlg: TUIWindow;
    FCascade: Integer;
    FOpened: Integer;
    procedure ModalClick(Sender: TObject);
    procedure DlgOk(Sender: TObject);
    procedure DlgCancel(Sender: TObject);
    procedure DlgClose(Sender: TObject);
    procedure NewClick(Sender: TObject);
    procedure CloseDlg;
    function AddWindowAt(const ATitle: string; X, Y, W, H: TDEFloat): TUIWindow;
  protected
    procedure BuildScene; override;
    procedure PaintBackdrop(D: TDrawEngine); override;
    procedure ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean); override;
  end;

function TDemo.AddWindowAt(const ATitle: string; X, Y, W, H: TDEFloat): TUIWindow;
var
  Lb: TUILabel;
  B: TUIButton;
  BW: TDEFloat;
begin
  Inc(FOpened);
  Result := NewWindow(ATitle, X, Y, W, H);

  { Two buttons share the row whatever the frame width is: 16 px on both sides
    and 16 px between them.  Pinned at 190 px they ran 6 px past the 400 px
    frame C, so NEW WINDOW sat half outside its own window. }
  BW := (W - 48) / 2;

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 10, W - 32, 20);
  Lb.Text := 'Drag the title bar or the corner grip.';
  Result.Content.Add(Lb);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 34, W - 32, 20);
  { the old caption called the creation size a minimum, which then read as a
    broken minimum when the frame did shrink. }
  Lb.Text := Format('frame %d  -  opened at %0.0f x %0.0f', [FOpened, W, H]);
  Result.Content.Add(Lb);

  B := TUIButton.Create;
  B.Caption := 'OPEN MODAL';
  B.Bounds := R(16, 62, BW, 34);
  B.OnClick := ModalClick;
  Result.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'NEW WINDOW';
  B.Bounds := R(16 + BW + 16, 62, BW, 34);
  B.OnClick := NewClick;
  Result.Content.Add(B);
end;

procedure TDemo.BuildScene;
begin
  FBase := AddWindowAt('A  /  parent', 26, 16, 430, 160);
  AddWindowAt('B  /  child', 300, 150, 430, 160);
  AddWindowAt('C  /  child', 130, 300, 400, 160);

  Say('drag a title bar to move and raise, drag the corner grip to resize');
end;

procedure TDemo.PaintBackdrop(D: TDrawEngine);
var
  I, W, H: Integer;
begin
  W := Round(FLogicalW * FScale);
  H := Round(FLogicalH * FScale);
  inherited PaintBackdrop(D);
  { a grid, so the window movement reads against something }
  for I := 0 to (W div 32) do
      D.DrawLine(DEVec(I * 32, 0), DEVec(I * 32, H), DEColor(0.16, 0.19, 0.23, 1), 1);
  for I := 0 to (H div 32) do
      D.DrawLine(DEVec(0, I * 32), DEVec(W, I * 32), DEColor(0.16, 0.19, 0.23, 1), 1);
end;

procedure TDemo.ModalClick(Sender: TObject);
var
  Lb: TUILabel;
  B: TUIButton;
begin
  if FDlg <> nil then
      Exit;
  FDlg := NewWindow('MODAL  /  input stops here', 230, 190, 360, 200);
  FDlg.ShowClose := True;
  FDlg.OnClose := DlgClose;

  { push first: the depth line below must read the stack as the user sees it }
  { re-add so it is the last child: the tree paints in order, so last is on top }
  FScene.Root.Remove(FDlg);
  FScene.Root.Add(FDlg);
  FScene.PushModal(FDlg);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 10, 328, 22);
  Lb.Text := 'The scene is modal: nothing behind';
  FDlg.Content.Add(Lb);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 34, 328, 22);
  Lb.Text := 'this frame reacts until it closes.';
  FDlg.Content.Add(Lb);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 62, 328, 20);
  Lb.Text := Format('modal depth = %d', [FScene.ModalCount]);
  FDlg.Content.Add(Lb);

  B := TUIButton.Create;
  B.Caption := 'OK';
  B.IsDefault := True;
  { the modal is 360 wide: two 190 px buttons plus the 16 px margin ended at
    406, so CANCEL hung outside the frame.  150 px keeps both inside. }
  B.Bounds := R(16, 130, 150, 34);
  B.OnClick := DlgOk;
  FDlg.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'CANCEL';
  B.Bounds := R(194, 130, 150, 34);
  B.OnClick := DlgCancel;
  FDlg.Content.Add(B);

  Say(Format('modal depth %d: click the frames below, nothing reacts', [FScene.ModalCount]));
end;


procedure TDemo.CloseDlg;
begin
  if FDlg = nil then
      Exit;
  { drop the focus ring first: a focused control inside the dialog would be
    freed under the scene }
  FScene.ClearFocus;
  FScene.PopModal;
  FScene.Root.Remove(FDlg);
  FreeAndNil(FDlg);
  Say('modal closed - the frames below answer again');
end;

procedure TDemo.DlgOk(Sender: TObject);
begin
  CloseDlg;
  Say('modal: OK');
end;

procedure TDemo.DlgCancel(Sender: TObject);
begin
  CloseDlg;
  Say('modal: CANCEL');
end;

procedure TDemo.DlgClose(Sender: TObject);
begin
  CloseDlg;
  Say('modal: closed from its own close box');
end;

procedure TDemo.NewClick(Sender: TObject);
var
  X, Y: TDEFloat;
begin
  Inc(FCascade);
  X := 70 + (FCascade mod 5) * 40;
  Y := 40 + (FCascade mod 5) * 34;
  AddWindowAt(Format('D%d  /  cascade', [FCascade]), X, Y, 400, 160);
  Say(Format('frame %d added at %0.0f, %0.0f', [FOpened, X, Y]));
end;

procedure TDemo.ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean);
begin
  Handled := False;
  if Key = 27 then { Esc }
    begin
      if FDlg <> nil then
        begin
          CloseDlg;
          Handled := True;
        end;
    end;
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '327_windowstack';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 327  -  windows';
  Demo.Show;
  Application.Run;
end.
