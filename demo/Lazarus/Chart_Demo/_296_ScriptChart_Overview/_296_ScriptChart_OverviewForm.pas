unit _296_ScriptChart_OverviewForm;

{ Window of demo 296. The .lfm declares the OpenGL surface; the host unit owns
  behaviour, pages and capture; this unit only wires the two together. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Forms,
  Z.DrawEngine.LCL.OpenGL,
  ChartDemo.Base,
  _296_ScriptChart_OverviewHost;

type
  TScriptOverviewForm = class(TForm)
    GLView: TDrawEngine_OpenGL;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TScriptOverviewHost;
  public
  end;

var
  ScriptOverviewForm: TScriptOverviewForm;

implementation

{$R *.lfm}

procedure TScriptOverviewForm.FormCreate(Sender: TObject);
begin
  FHost := TScriptOverviewHost.Create(Self, GLView);
end;

procedure TScriptOverviewForm.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FHost);
end;

initialization
  { The class is not on the Lazarus palette, so the unit registers it before
    the .lfm is streamed; otherwise loading the form fails with
    "EReadError: Unknown property/class". }
  if Classes.GetClass('TDrawEngine_OpenGL') = nil then
    Classes.RegisterClass(TDrawEngine_OpenGL);

end.
