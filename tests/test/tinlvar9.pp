{ %cpu=i386 }

{ inline variables: a Turbo Pascal INLINE() statement refers to an inline variable by name; the
  offset is resolved when the routine's code is generated, after the variable's scope ended }
program tinlvar9;

{$mode tp}
{$modeswitch inlinevars}

function Probe(V: longint): longint;
var
  A, B: longint;
begin
  begin
    var Src: longint;
    var Dst: longint;
    Src := V;
    Dst := 0;
    inline(
      $8b/$45/<Src/         (* MOV EAX,Src *)
      $89/$45/<Dst);        (* MOV Dst,EAX *)
    A := Dst;
  end;
  begin
    { a sibling block's variable of the same name has its own slot }
    var Src: longint;
    Src := V + 1;
    inline(
      $ff/$45/<Src);        (* INC Src *)
    B := Src;
  end;
  Probe := A * 1000 + B;
end;

begin
  if Probe(7) <> 7009 then
    Halt(1);
  Writeln('ok');
end.
