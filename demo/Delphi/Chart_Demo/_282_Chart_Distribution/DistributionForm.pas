unit DistributionForm;

{ Thin FMX form for demo 02. Keeping form code minimal makes the shared host
  the single place that owns rendering, snapshots and the R/H switch. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Distribution;

type
  TDistributionForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TDistributionForm;

implementation

{$R *.fmx}

procedure TDistributionForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateDistributionPage);
end;

procedure TDistributionForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
