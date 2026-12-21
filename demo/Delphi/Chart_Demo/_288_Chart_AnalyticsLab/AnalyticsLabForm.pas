unit AnalyticsLabForm;

{ Thin FMX form for demo 288. The host and the page own every pixel; this unit
  only wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.AnalyticsLab;

type
  TAnalyticsLabForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TAnalyticsLabForm;

implementation

{$R *.fmx}

procedure TAnalyticsLabForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateAnalyticsLabPage);
end;

procedure TAnalyticsLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
