unit DashboardForm;

{ Thin FMX form for demo 05. The host owns both render paths and snapshots. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Dashboard;

type
  TDashboardForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TDashboardForm;

implementation

{$R *.fmx}

procedure TDashboardForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateDashboardPage);
end;

procedure TDashboardForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
