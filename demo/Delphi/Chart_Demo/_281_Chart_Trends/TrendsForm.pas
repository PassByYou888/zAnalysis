unit TrendsForm;

{ Thin FMX form for demo 01. The host and the page own every pixel; this unit
  only wires the form lifecycle so the demo can be built as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Trends;

type
  TTrendsForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TTrendsForm;

implementation

{$R *.fmx}

procedure TTrendsForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateTrendsPage);
end;

procedure TTrendsForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
