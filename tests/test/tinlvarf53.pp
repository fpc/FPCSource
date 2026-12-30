{ %fail }
{ %expectmsgs=5002 }

{ mode ObjFPC: an inline variable cannot have the name of its function (without
  m_duplicate_names; tinlvar2 and tinlvar20 have the Delphi rule) }
program tinlvarf53;

{$mode objfpc}
{$modeswitch inlinevars}

function OwnName: longint;
begin
  Result := 1;
  var OwnName := 2;
end;

begin
  OwnName;
end.
