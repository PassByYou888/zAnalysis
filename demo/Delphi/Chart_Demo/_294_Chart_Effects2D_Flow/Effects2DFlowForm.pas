unit Effects2DFlowForm;

{ Thin FMX form for demo 294. The host and page own every pixel; this unit only
  wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Effects2D.Flow;

type
  TEffects2DFlowForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TEffects2DFlowForm;

implementation

{$R *.fmx}

procedure TEffects2DFlowForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateEffects2DFlowPage);
end;

procedure TEffects2DFlowForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
