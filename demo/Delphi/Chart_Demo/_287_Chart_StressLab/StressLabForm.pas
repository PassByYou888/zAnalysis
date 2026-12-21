unit StressLabForm;

{ Thin FMX form for demo 287. The host and the page own every pixel; this unit
  only wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.StressLab;

type
  TStressLabForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TStressLabForm;

implementation

{$R *.fmx}

procedure TStressLabForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateStressLabPage);
end;

procedure TStressLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
