unit ScriptOverviewForm;

{ Thin FMX form. All visual work lives in TScriptPage and TScriptDemoHost;
  keeping the form small makes it obvious that every page uses the identical
  host, and therefore the identical raster/hardware switch. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics,
  ScriptDemo.Host;

type
  TScriptOverviewForm = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TScriptDemoHost;
  public
  end;

var
  DemoForm: TScriptOverviewForm;

implementation

{$R *.fmx}

procedure TScriptOverviewForm.FormCreate(Sender: TObject);
begin
  FHost := TScriptDemoHost.Create(Self);
end;

procedure TScriptOverviewForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

end.
