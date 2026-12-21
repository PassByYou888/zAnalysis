unit Effects3DMoreForm;

{ Thin FMX form for demo 295. The host and page own every pixel; this unit only
  wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Effects3D.More;

type
  TEffects3DMoreForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TEffects3DMoreForm;

implementation

{$R *.fmx}

procedure TEffects3DMoreForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateEffects3DMorePage);
end;

procedure TEffects3DMoreForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
