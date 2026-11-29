{ %OPT=-vn }
{ %SCANMESSAGES=5025 }
{ %NORUN }

{ tests the %SCANMESSAGES test directive with the message markers:
  each local variable not being used must be reported (5025) exactly on
  the lines carrying a marker }

procedure p1;
  var
    unused1 : longint;  { @msg=5025 }
    used1 : longint;
  begin
    used1:=1;
    writeln(used1);
  end;

procedure p2;
  var
    unused2,            { @msg=5025 }
    unused3 : longint;  { @msg=5025 }
    used2 : longint;
  begin
    used2:=1;
    writeln(used2);
  end;

begin
  p1;
  p2;
end.
