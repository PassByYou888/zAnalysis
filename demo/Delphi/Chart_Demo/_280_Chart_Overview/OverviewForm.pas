unit OverviewForm;

{ Thin FMX form. All visual work lives in TDemoPage descendants and
  TChartDemoHost; keeping the form small makes it obvious that every demo uses
  the identical host and therefore the identical raster/hardware switch. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Overview;

type
  TOverviewForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TOverviewForm;

implementation

{$R *.fmx}

procedure TOverviewForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateOverviewPage);
end;

procedure TOverviewForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
