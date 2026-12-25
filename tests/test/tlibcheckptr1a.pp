{ %norun }
{ %needlibrary }
{ %target=linux }
{ %opt=-gh -gc }

{ The library of tlibcheckptr1b: heaptrc checks the pointer it reads through }
library tlibcheckptr1a;

{$mode objfpc}

uses
  cthreads;

function ReadIt(aValue: plongint): longint; cdecl;
begin
  Result:=aValue^;
end;

exports
  ReadIt;

end.
