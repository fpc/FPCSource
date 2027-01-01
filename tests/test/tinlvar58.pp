{ goto and inline true constants: a jump over the declaration does not matter, also for a string }
program tinlvar58;

{$mode objfpc}{$H+}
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

procedure Back;
label
  L;
var
  N: Integer;
begin
  N := 0;
L:
  const K = 5;
  const S = 'abc';
  Inc(N);
  if N < 3 then
    goto L;
  Check(1, (N = 3) and (K = 5) and (S = 'abc'));
end;

procedure Forward_;
label
  L;
var
  N: Integer;
begin
  N := 0;
  if N = 0 then
    goto L;
  const K = 5;
  const S = 'abc';
  N := -1;
L:
  Check(2, (N = 0) and (K = 5) and (S = 'abc'));
end;

begin
  Back;
  Forward_;
  Writeln('ok');
end.
