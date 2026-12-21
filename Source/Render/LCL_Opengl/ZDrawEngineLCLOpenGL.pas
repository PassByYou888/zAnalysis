{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit ZDrawEngineLCLOpenGL;

{$warn 5023 off : no warning about unused units}
interface

uses
  Z.DrawEngine.LCL.OpenGL, LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('Z.DrawEngine.LCL.OpenGL', @Z.DrawEngine.LCL.OpenGL.Register);
end;

initialization
  RegisterPackage('ZDrawEngineLCLOpenGL', @Register);
end.
