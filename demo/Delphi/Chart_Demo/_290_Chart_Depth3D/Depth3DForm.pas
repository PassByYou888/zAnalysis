unit Depth3DForm;

{ Thin FMX form for demo 290. The host and page own every pixel; this unit only
  wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Depth3D;

type
  TDepth3DForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TDepth3DForm;

implementation

{$R *.fmx}

procedure TDepth3DForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateDepth3DPage);
end;

procedure TDepth3DForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
