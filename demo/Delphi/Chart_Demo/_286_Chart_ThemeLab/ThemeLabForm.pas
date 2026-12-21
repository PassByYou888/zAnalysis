unit ThemeLabForm;

{ Thin FMX form for demo 286. The host and the page own every pixel; this unit
  only wires the form lifecycle so the project builds as a normal .dproj. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ChartDemo.Common, ChartDemo.Host, ChartDemo.Page.ThemeLab;

type
  TThemeLabForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
  end;

var
  DemoForm: TThemeLabForm;

implementation

{$R *.fmx}

procedure TThemeLabForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, CreateThemeLabPage);
end;

procedure TThemeLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
