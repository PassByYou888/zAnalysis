unit ClassifierForm;

{ Thin FMX form for demo 03. All chart behaviour is shared through
  TChartDemoHost; the form only creates and destroys the host. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.Classifier;

type
  TClassifierForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TClassifierForm;

implementation

{$R *.fmx}

procedure TClassifierForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateClassifierPage);
end;

procedure TClassifierForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
