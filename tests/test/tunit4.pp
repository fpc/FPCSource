{ %RECOMPILE }

{ uunit4 uses this unit in its implementation and contains a nested routine in a
  generic routine: when this unit is recompiled, uunit4 is loaded from its ppu and
  waits for this unit before its implementation is loaded, so the nested routine is
  not dereferenced yet when this unit is finished (crashed the WebAssembly code
  generator while it declared the function types of all used units) }
unit tunit4;

{$mode objfpc}

interface

uses
  uunit4;

function GetRec: TRec4;

implementation

function GetRec: TRec4;
begin
  GetRec.x:=1;
end;

end.
