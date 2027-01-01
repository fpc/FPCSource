{ mode ObjFPC: a procedure's own name, and Result and Self in a plain procedure, are free for an
  inline variable }
program tinlvar49;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Check(aGot, aWant, aCode: longint);
begin
  if aGot <> aWant then
    begin
      Writeln('check ', aCode, ': ', aGot, ', expected ', aWant);
      Halt(aCode);
    end;
end;

procedure OwnName;
begin
  var OwnName := 1;
  OwnName := OwnName + 1;
  Check(OwnName, 2, 1);
end;

procedure PlainNames;
begin
  var Result := 3;
  var Self := 4;
  Result := Result + 10;
  Self := Self + 20;
  Check(Result, 13, 2);
  Check(Self, 24, 3);
end;

begin
  OwnName;
  PlainNames;
end.
