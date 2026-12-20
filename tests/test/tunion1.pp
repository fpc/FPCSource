{ %RECOMPILE }
{ the second compilation loads uunion1 from its ppu, then the caller must
  pass tunionrec the same way as the callee expects it }
uses
  uunion1;

var
  r: tunionrec;
begin
  r.d:=2.5;
  if getd(r)<>2.5 then
    halt(1);
  writeln('ok');
end.
