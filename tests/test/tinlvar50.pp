{ mode Delphi: an inline variable can have the name of its method, which it hides until its block
  ends (m_duplicate_names; tinlvarf54 has the ObjFPC rule) }
program tinlvar50;

{$mode delphi}
{$modeswitch inlinevars}

procedure Check(aGot, aWant, aCode: longint);
begin
  if aGot <> aWant then
    begin
      Writeln('check ', aCode, ': ', aGot, ', expected ', aWant);
      Halt(aCode);
    end;
end;

type
  TObj = class
    Calls: longint;
    procedure OwnName(aDepth: longint);
  end;

procedure TObj.OwnName(aDepth: longint);
begin
  Calls := Calls + 1;
  begin
    var OwnName := 5;
    OwnName := OwnName + aDepth;
    Check(OwnName, 5 + aDepth, 1);
  end;
  if aDepth > 0 then
    OwnName(aDepth - 1);
end;

var
  o: TObj;
begin
  o := TObj.Create;
  o.OwnName(2);
  Check(o.Calls, 3, 2);
  o.Free;
end.
