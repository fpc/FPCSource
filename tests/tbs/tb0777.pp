{ %RECOMPILE }
{ a generic of a dotted unit loaded from its ppu can still use hidden unit names }
program tb0777;

{$mode delphi}

uses
  ub0777.gen;

var
  l: TGen<LongInt>;

begin
  l := TGen<LongInt>.Create;
  SetLength(l.FItems, 2);
  l.FItems[0] := 1;
  l.FItems[1] := 5;
  if l.Shift <> 4 then
    halt(1);
  if l.FItems[0] <> 5 then
    halt(2);
  l.Free;
  writeln('ok');
end.
