program _284_Chart_Financial;

{ Entry point of the market demo: OHLC candles with a moving average, stacked
  volume, an equity band and a drawdown area. The page UI lives in
  FinancialForm.fmx.

  Interactive:
    T           cycle the 30 demo themes
    SHIFT+T     step back one theme
    R / H       raster (AGG) or hardware (FMX) render path
    S           write <exe>_screen.png and <exe>_run.log next to the exe
    ESC         quit

  Automated (every file is resolved against the exe directory):
    _284_Chart_Financial.exe --auto=20 --mode=hardware --theme=paper
    _284_Chart_Financial.exe --mode=raster --no-shot }

uses
  System.StartUpCopy,
  FMX.Forms,
  FinancialForm in 'FinancialForm.pas' {DemoForm};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TFinancialForm, DemoForm);
  Application.Run;
end.
