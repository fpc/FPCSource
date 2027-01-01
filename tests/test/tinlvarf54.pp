{ %fail }
{ %expectmsgs=5002 }

{ mode ObjFPC: an inline variable cannot have the name of its method, a member of the class
  (without m_duplicate_names; tinlvar50 has the Delphi rule) }
program tinlvarf54;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TObj = class
    procedure OwnName;
  end;

procedure TObj.OwnName;
begin
  var OwnName := 1;
end;

begin
end.
