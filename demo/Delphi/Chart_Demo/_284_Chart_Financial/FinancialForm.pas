unit FinancialForm;

{ Thin FMX form for demo 04. No chart logic belongs here. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Financial;

type
  TFinancialForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TFinancialForm;

implementation

{$R *.fmx}

procedure TFinancialForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateFinancialPage);
end;

procedure TFinancialForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
