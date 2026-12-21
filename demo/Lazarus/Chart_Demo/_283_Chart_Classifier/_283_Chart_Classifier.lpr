program _283_Chart_Classifier;

{ Chart_Demo 283 - Classifier Evidence (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _283_Chart_Classifier_data.json in the executable folder (created on first
  run), and closing the window writes _283_Chart_Classifier_run.log plus
  _283_Chart_Classifier_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit.
  Command line:
    --auto=<frames>  --mode=raster|hardware  --theme=<name>  --no-shot }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms,
  ChartDemo.Host,
  _283_Chart_ClassifierForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 283 Classifier';
  Application.CreateForm(TClassifierForm, ClassifierForm);
  Application.Run;
end.
