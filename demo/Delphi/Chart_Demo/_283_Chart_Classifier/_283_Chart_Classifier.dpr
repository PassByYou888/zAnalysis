program _283_Chart_Classifier;

{ Entry point of the classifier demo: ROC/AUC, confusion heatmap and a grouped
  metric bar. The page UI lives in ClassifierForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _283_Chart_Classifier.exe --auto=20 --mode=hardware --theme=paper
    _283_Chart_Classifier.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  ClassifierForm in 'ClassifierForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TClassifierForm, DemoForm);
  Application.Run;
end.
