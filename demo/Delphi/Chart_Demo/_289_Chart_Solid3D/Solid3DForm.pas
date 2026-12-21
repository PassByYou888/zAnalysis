unit Solid3DForm;

{ Thin FMX form for demo 289. The host and the page own every pixel; this unit
  only wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Solid3D;

type
  TSolid3DForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TSolid3DForm;

implementation

{$R *.fmx}

procedure TSolid3DForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateSolid3DPage);
end;

procedure TSolid3DForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
