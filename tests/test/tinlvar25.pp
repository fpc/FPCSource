{ the jumps around inline variables that are allowed: over an unmanaged declaration, and wholly before
  or wholly behind a managed one, also in an exception handler }
program tinlvar25;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

procedure Check(aCode: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

procedure Unmanaged;
label
  L;
begin
  var N := 0;
L:
  var U: Integer := N;
  Inc(N);
  if N < 3 then
    goto L;
  Check(1, U = 2);
end;

procedure Before;
label
  L;
begin
  var N := 0;
L:
  Inc(N);
  if N < 3 then
    goto L;
  var S: string := 'a';
  Check(2, (N = 3) and (S = 'a'));
end;

procedure Behind;
label
  L;
begin
  var S: string := 'a';
L:
  S := S + 'b';
  if Length(S) < 3 then
    goto L;
  Check(3, S = 'abb');
end;

procedure InHandler;
label
  L;
begin
  try
    raise TObject.Create;
  except
    var S: string := 'a';
  L:
    S := S + 'b';
    if Length(S) < 4 then
      goto L;
    Check(4, S = 'abbb');
  end;
end;

begin
  Unmanaged;
  Before;
  Behind;
  InHandler;
  Writeln('ok');
end.