{ %cpu=i386,x86_64 }
program tcpstrfuncretasm1;

{ A pure assembler routine whose result is a string with a code page gets no
  check of that code page before its body: the check would overwrite the
  registers its parameters arrive in. }

{$mode objfpc}
{$asmmode intel}

{ stops with an invalid instruction unless a and b arrive unchanged }
function CheckArgs(a, b: PtrInt): AnsiString; assembler;
asm
  cmp a, 12345
  jne @fail
  cmp b, 23456
  je @done
@fail:
  ud2
@done:
end;

{ the destination already holds a string, which the check would read }
procedure Run;
var
  s: AnsiString;
begin
  s:='abc';
  s:=CheckArgs(12345,23456);
end;

begin
  Run;
  writeln('ok');
end.
