program _274_DecisionTreeLab;

{
  DECISION TREE LAB  (demo 274)
  =============================

  WHAT THIS DEMO DOES
  -------------------
  Grows one CART classification tree over 120 training points in the unit
  square and shows three things at once: where the tree cuts the plane, what
  each leaf contains, and the exact threshold path that decides one probe
  point.

  From Z.Learn.DecisionTree:

    DefaultDecisionTreeConfig   depth 4, min leaf 30, min gain 0.005
    Fit                         Gini gain splits on two numeric features
    Predict                     class, posteriors and the visited node path
    Explain                     the same path written as threshold tests
    Nodes / LeafCount / TreeDepth / FeatureImportance
                                the model itself, not a redrawn summary

  DATA
  ----
  Three overlapping blobs, 50 points each, placed by an integer hash:
  ALPHA at (0.28, 0.28), BETA at (0.72, 0.30), GAMMA at (0.50, 0.76).
  Forty points per class are training data, ten are held out. Every ninth
  point is pushed twice as far from its centre, so some leaves really do mix
  classes; a perfect partition would teach nothing about regularisation.

  PANELS
  ------
  DECISION REGIONS AND SAMPLES
    Shading is a real 440 x 440 prediction grid: every pixel is one
    PredictClass call, rendered into a raster and drawn as a single bitmap.
    Bright rims mark cells where neighbouring pixels disagree. Dots are
    training points, the white cross is the probe.

  LEAF MIX
    The eight largest leaves as stacked bars of class counts, with the
    majority share at the right. Below them, FeatureImportance as two bars:
    impurity reduction accumulated per feature.

  WHY THIS POINT
    The probe at (0.56, 0.58) sits between BETA and GAMMA. The three bars are
    the leaf posteriors, the text below is Explain() verbatim: one threshold
    test per line, in the order the tree applied them.

  READINGS
  ---------
    train accuracy      fraction of the 120 training points classified right
    held-out accuracy   same measure on 30 unseen points
    nodes / leaves      size of the grown tree
    depth               actual depth reached, not the cap
    feature importance  normalised impurity reduction per feature

  TRY THIS
  ---------
    * Depth 1 draws three straight half-planes; raise it one step at a time
      and watch the boundary bend around the blobs.
    * Min leaf 4 lets the tree carve tiny cells around the outliers; min leaf
      30 forces those points into larger, mixed leaves and the leaf-mix bars
      show the cost.
    * Watch the held-out accuracy when the tree gets deep: it usually stops
      improving before the training accuracy does.

  SOURCE
  ------
  Z.Learn.DecisionTree: TDecisionTree, DefaultDecisionTreeConfig,
  Predict, Explain, Nodes, FeatureImportance.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _274_DecisionTreeLabFrm in '_274_DecisionTreeLabFrm.pas' {_274_DecisionTreeLabForm};

{ True when the caller asked for an unattended run.  FMX defers the real form
  creation until the message loop starts, so automation cannot rely on OnCreate
  having fired: it must force creation first. }
function HasAutomationArg: Boolean;
var
  I: Integer;
  S: string;
begin
  Result := False;
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      if SameText(S, '--auto') or S.StartsWith('--ui-shot') then
          Exit(True);
    end;
end;

begin
  Application.Initialize;
  Application.CreateForm(T_274_DecisionTreeLabForm, _274_DecisionTreeLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _274_DecisionTreeLabForm.RunAutomation then
        begin
          Halt(_274_DecisionTreeLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_274_DecisionTreeLabForm.ExitCode);
end.
