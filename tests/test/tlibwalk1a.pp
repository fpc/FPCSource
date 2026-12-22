{ %norun }
{ %needlibrary }
{ %target=linux }
{ %cpu=i386,x86_64,arm,aarch64,riscv32,riscv64 }
{ %opt=-O- }

{ The library of tlibwalk1b: raises and catches an exception and returns how
  many frames the raise recorded }
library tlibwalk1a;

{$mode objfpc}

uses
  cthreads,
  SysUtils;

procedure Raiser;
begin
  raise TObject.Create;
end;

function RaiseFrameCount: longint; cdecl;
begin
  Result:=-1;
  try
    Raiser;
  except
    Result:=ExceptFrameCount;
  end;
end;

exports
  RaiseFrameCount;

end.
