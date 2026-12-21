program _216_Learn_LatentSemanticAnalysis;
{$APPTYPE GUI}
{
  Learn demo 216 - latent semantic analysis.

  A 10 x 12 term-document count matrix is decomposed with Z.Learn RMatrixSVD;
  the window shows the singular value spectrum, the document map, the cosine
  similarity matrix and the term loadings.  The selftest also checks the rank-3
  captured energy and the rank-k reconstruction error.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The count matrix is built from constants, so
  no data file has to be shipped next to the executable.

    _216_Learn_LatentSemanticAnalysis_preview.png   chart raster
    _216_Learn_LatentSemanticAnalysis_ui.png        whole-window capture
    _216_Learn_LatentSemanticAnalysis_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _216_Learn_LatentSemanticAnalysis_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _216_Learn_LatentSemanticAnalysis_Logic;

var
  Form: TLearnDemoForm;
  Model: TLSAModel;

begin
  Application.Initialize;
  BuildLSAModel(Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.LatentSemanticAnalysis - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.LatentSemanticAnalysis (10 documents x 12 terms).' + sLineBreak +
    'Chart: singular values, document map, cosine similarity, term loadings.' + sLineBreak +
    'Algorithm: Z.Learn RMatrixSVD, rank-3 LSA, rank-k reconstruction error.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderLatentSemanticAnalysis(Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildLSAReport(Model);
    end;
  Form.Execute;
end.
