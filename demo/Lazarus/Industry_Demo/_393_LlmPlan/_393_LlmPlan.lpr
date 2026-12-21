{

  Demo 393 - four model tiers sharing a 500 CNY monthly budget.

  This is not a chat client and it does not call a model.  It is the arithmetic
  behind a monthly plan: four tiers (a strong model for the hard work a human
  must sign off, a daytime workhorse, a cheap night batch, a light task tier),
  each with its own share, marginal price, budget and daily throughput.  The mix
  keeps weighted quality at 6.97 while the blended price lands at 0.99 CNY per
  million tokens, and prefix caching takes another 12.2 percent off the bill.

  Page 1 is where the money goes; page 2 is the split of duties; page 3 is the
  cache hit curve and the tier steps; page 4 is the certificate - four tiers,
  the plan, and a memo.

  The author wrote the report inside the form and blitted the screen for the
  four pages.  The port keeps the report where it is and asks the widgetset for
  the form bitmap instead, because a test run has no foreground window.

  Switches (the author two, plus the port harness):
    --selftest            write selftest.txt + report.txt + page1..4.png + ui.jpg
    --pages               write page1..4.png and exit
    --shot=<file>         write one window shot and exit
    --page=<1..4>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown
    --dumpui              write <exe>_ui_tree.txt and exit (port only)

}

{$mode objfpc}{$H+}

uses
  Interfaces, Classes, SysUtils, Forms, Controls, Graphics, Dialogs,
  IndustryDemo.Files, IndustryDemo.Host,
  _393_LlmForm;

var
  Ok, Fail: Integer;

{ One line per check, in the shape the rest of the suite writes: the text a
  reader sees and the detail a diff can compare. }
procedure Note(const APass: Boolean; const AText, ADetail: string);
begin
  if APass then
    begin
      Inc(Ok);
      IndustryDemo.Host.EvidenceNote('PASS|' + AText + '|' + ADetail);
    end
  else
    begin
      Inc(Fail);
      IndustryDemo.Host.EvidenceNote('FAIL|' + AText + '|' + ADetail);
    end;
end;

procedure RunSelfTest;
var
  Rep: string;
  Lines: TStringList;
begin
  Ok := 0;
  Fail := 0;
  Rep := FrmLlm.ReportText;
  Lines := TStringList.Create;
  try
    Note(Pos('tiers=4', Rep) > 0, 'four price tiers are loaded', 'tiers=4');
    Note(Pos('pages=4', Rep) > 0, 'the deck carries four pages', 'pages=4');
    Note(Pos('budget=500', Rep) > 0, 'the monthly budget is exact', '500');
    Note(Pos('plan_price=0.99', Rep) > 0, 'the blended price is kept', '0.99');
    Note(Pos('achieved_q=6.970', Rep) > 0, 'the quality target is met', '6.970');
    Note(Pos('cache_saving=0.122', Rep) > 0, 'the cache saving is reported', '0.122');
    Note(Pos('rank=2', Rep) > 0, 'the plan rank is kept', 'rank=2');
    Note(Pos('tier=Doubao', Rep) > 0, 'every tier carries its numbers', 'tier rows');
    Note((Pos('memo_chars=', Rep) > 0) and (Length(FrmLlm.memoConc.Text) > 60),
      'the conclusion memo is written', 'memo');
    Note(FrmLlm.TotalControls > 25, 'the form carries its controls',
      IntToStr(FrmLlm.TotalControls) + ' controls');

    Lines.Add(Format('checks=%d fails=%d client=%dx%d controls=%d',
      [Ok + Fail, Fail, FrmLlm.ClientWidth, FrmLlm.ClientHeight,
       FrmLlm.TotalControls]));
    Lines.Add('');
    Lines.Add(Rep);
    Lines.SaveToFile(DemoOutFile('selftest', '.txt'));
    Lines.Clear;
    Lines.Add(Rep);
    Lines.SaveToFile(DemoOutFile('report', '.txt'));
  finally
    Lines.Free;
  end;
  FrmLlm.DumpUi(DemoOutFile('ui_tree', '.txt'));
  FrmLlm.SavePages(DemoExeDir);
  CaptureForm(FrmLlm, DemoOutFile('ui', '.jpg'));
end;

var
  Page, Shot: string;

begin
  Application.Initialize;
  Application.Title := '393 LlmPlan';
  Application.CreateForm(TLlmForm, FrmLlm);

  EvidenceBegin('393 llmplan');

  try
    ApplySizeSwitch(FrmLlm);
    FrmLlm.Show;
    Application.ProcessMessages;

    Page := SwitchValue('--page=');
    if Page <> '' then
      begin
        FrmLlm.ShowPageFor(StrToIntDef(Page, 1));
        Application.ProcessMessages;
      end;

    if HasSwitch('--selftest') then
      begin
        RunSelfTest;
        EvidenceFinish;
        if Fail > 0 then Halt(1) else Halt(0);
      end;

    if HasSwitch('--pages') then
      begin
        FrmLlm.SavePages(DemoExeDir);
        Halt(0);
      end;

    if HasSwitch('--dumpui') then
      begin
        FrmLlm.DumpUi(DemoFile('ui_tree', '.txt'));
        Halt(0);
      end;

    Shot := SwitchValue('--shot=');
    if Shot <> '' then
      begin
        if not CaptureForm(FrmLlm, Shot) then Halt(3);
        Halt(0);
      end;

    Application.Run;
  except
    on E: Exception do
      begin
        EvidenceNote('unhandled ' + E.ClassName + ': ' + E.Message);
        EvidenceFinish;
        Halt(9);
      end;
  end;
end.
