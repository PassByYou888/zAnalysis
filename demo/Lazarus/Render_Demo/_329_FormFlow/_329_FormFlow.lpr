program _329_FormFlow;

{
  Z UI demo 273 - a form that actually validates.

  What to click
  -------------
    Tab / Shift+Tab     walks the focus ring in creation order
    typing              edits the focused field
    the radio column    picks a plan; the price line follows
    the drop-down       picks a seat; click outside or Esc closes it
    the slider          picks a duration in months
    SUBMIT (Enter)      validates: name must be non-empty, mail must carry an
                        @ and a dot; the error goes under the field that
                        failed and the summary line stays empty
    RESET               puts every control back and clears the summary

  Shared keys: F1 theme, F2 GL/software, F3 glyph cache, F5 still.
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
    FWin: TUIWindow;
    FName, FMail: TUIEdit;
    FNameErr, FMailErr: TUILabel;
    FPlan: TUIRadioGroup;
    FSeat: TUICombo;
    FMonths: TUISlider;
    FPrice: TUILabel;
    FBar: TUIProgress;
    FSummary: TUILabel;
    FSubmits: Integer;
    procedure Price;
    procedure Submit(Sender: TObject);
    procedure Reset(Sender: TObject);
    procedure Relax(Sender: TObject);
  protected
    procedure BuildScene; override;
    procedure Tick(Sender: TObject); override;
  end;

procedure TDemo.Price;
const
  PlanW: array[0..2] of Double = (39, 59, 89);
var
  V: Double;
  Plan: Integer;
begin
  Plan := FPlan.ItemIndex;
  if Plan < 0 then
      Plan := 0;
  V := PlanW[Plan] * FMonths.Value;
  FPrice.Text := Format('plan %d x %0.0f months = %0.0f', [Plan + 1, FMonths.Value, V]);
  Say(Format('plan index %d, %0.0f months, total %0.0f', [Plan, FMonths.Value, V]));
  FView.InvalidateGL;
end;

procedure TDemo.Submit(Sender: TObject);
var
  Bad: Boolean;
  Mail: string;
begin
  Bad := False;
  FNameErr.Text := '';
  FMailErr.Text := '';
  if Trim(FName.Text) = '' then
    begin
      FNameErr.Text := 'required';
      Bad := True;
    end;
  Mail := Trim(FMail.Text);
  if (Pos('@', Mail) = 0) or (Pos('.', Mail) = 0) or (Length(Mail) < 6) then
    begin
      FMailErr.Text := 'need an address with @ and a dot';
      Bad := True;
    end;
  Inc(FSubmits);
  if Bad then
    begin
      FSummary.Text := 'not submitted: fix the two fields above';
      FBar.Value := 0;
      Say(Format('submit #%d rejected - validation ran on both fields', [FSubmits]));
    end
  else
    begin
      FSummary.Text := Format('submitted "%s" <%s>, plan %d, %0.0f months',
        [Trim(FName.Text), Mail, FPlan.ItemIndex + 1, FMonths.Value]);
      FBar.Value := 100;
      Say(Format('submit #%d accepted - Enter works because SUBMIT is the default button', [FSubmits]));
    end;
  FView.InvalidateGL;
end;

procedure TDemo.Reset(Sender: TObject);
begin
  FName.Text := '';
  FMail.Text := '';
  FNameErr.Text := '';
  FMailErr.Text := '';
  FPlan.ItemIndex := 0;
  FSeat.ItemIndex := 0;
  FMonths.Value := 12;
  FBar.Value := 0;
  FSummary.Text := 'nothing submitted yet';
  Price;
  Say('form reset - focus stays where it was, Tab walks from here');
end;

procedure TDemo.Relax(Sender: TObject);
begin
  Price;
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
begin
  FWin := NewWindow('ACCOUNT  /  validation, focus ring, default button', 20, 12, 700, 432);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 8, 640, 18);
  Lb.Text := 'Tab walks the ring, Enter fires SUBMIT: it is the default button.';
  FWin.Content.Add(Lb);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 32, 90, 18);
  Lb.Text := 'name';
  FWin.Content.Add(Lb);

  FName := TUIEdit.Create;
  FName.Bounds := R(120, 30, 300, 34);
  FName.Placeholder := 'Ada Lovelace';
  FWin.Content.Add(FName);

  FNameErr := TUILabel.Create;
  FNameErr.Bounds := R(428, 36, 240, 18);
  FNameErr.Size := 12;
  FNameErr.Color := DEColor(0.95, 0.45, 0.42, 1);
  FNameErr.Anchors := [akTop, akRight];
  FNameErr.Text := '';
  FWin.Content.Add(FNameErr);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 72, 90, 18);
  Lb.Text := 'mail';
  FWin.Content.Add(Lb);

  FMail := TUIEdit.Create;
  FMail.Bounds := R(120, 70, 300, 34);
  FMail.Placeholder := 'ada@example.com';
  FWin.Content.Add(FMail);

  FMailErr := TUILabel.Create;
  FMailErr.Bounds := R(428, 76, 240, 18);
  FMailErr.Size := 12;
  FMailErr.Color := DEColor(0.95, 0.45, 0.42, 1);
  FMailErr.Anchors := [akTop, akRight];
  FMailErr.Text := '';
  FWin.Content.Add(FMailErr);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 118, 90, 18);
  Lb.Text := 'plan';
  FWin.Content.Add(Lb);

  FPlan := TUIRadioGroup.Create;
  { three rows of RowHeight did not fit 96 px: the third radio hung 6 px below
    the group frame, which read as a clipped option. }
  { three rows at RowHeight 35 are 105 px; anything more runs into the combo
    that starts at 220 }
  FPlan.Bounds := R(120, 114, 300, 105);
  FPlan.AddItem('starter');
  FPlan.AddItem('studio');
  FPlan.AddItem('engine room');
  FPlan.ItemIndex := 1;
  FWin.Content.Add(FPlan);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 224, 104, 18);
  Lb.Text := 'seat class';
  FWin.Content.Add(Lb);

  FSeat := TUICombo.Create;
  FSeat.Bounds := R(136, 220, 240, 34);
  FSeat.Items.Add('window');
  FSeat.Items.Add('aisle');
  FSeat.Items.Add('front row');
  FSeat.Items.Add('standing');
  FSeat.ItemIndex := 0;
  FSeat.ItemsChanged;
  FWin.Content.Add(FSeat);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 264, 90, 18);
  Lb.Text := 'months';
  FWin.Content.Add(Lb);

  FMonths := TUISlider.Create;
  FMonths.Bounds := R(120, 262, 400, 26);
  FMonths.Min := 1;
  FMonths.Max := 36;
  FMonths.Value := 12;
  FMonths.Step := 1;
  FMonths.OnChange := Relax;
  FWin.Content.Add(FMonths);

  FPrice := TUILabel.Create;
  FPrice.Bounds := R(120, 292, 400, 18);
  FPrice.Size := 12;
  FPrice.Text := 'plan 2 x 12 months';
  FWin.Content.Add(FPrice);

  FBar := TUIProgress.Create;
  FBar.Bounds := R(24, 320, 496, 22);
  FBar.Value := 0;
  FBar.ShowText := True;
  FWin.Content.Add(FBar);

  B := TUIButton.Create;
  B.Caption := 'SUBMIT';
  B.IsDefault := True;
  B.Bounds := R(544, 316, 128, 34);
  B.Anchors := [akTop, akRight];
  B.OnClick := Submit;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'RESET';
  B.Bounds := R(544, 356, 128, 34);
  B.Anchors := [akTop, akRight];
  B.OnClick := Reset;
  FWin.Content.Add(B);

  FSummary := TUILabel.Create;
  FSummary.Bounds := R(24, 356, 500, 34);
  FSummary.Text := 'nothing submitted yet';
  FWin.Content.Add(FSummary);

  { the radio group announces a change; the price line has to follow it }
  FPlan.OnChange := Relax;

  Say('Tab to move, type to edit, Enter to submit, RESET to clear');

  { a first pass, so the price line is not empty on screen }
  Price;
end;

procedure TDemo.Tick(Sender: TObject);
begin
  inherited Tick(Sender);
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '329_formflow';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 329  -  form flow';
  Demo.Show;
  Application.Run;
end.
