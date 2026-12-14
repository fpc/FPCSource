{ %CPU=avr }
{ %OPT=-O3 }

{ Ensure peephole optimization ClrAdc2Adc does not remove clr r1 instruction
  if MCU has MUL capability, else r1 may be nonzero after mul instruction. }

program tclradc2adc;

type
  TArr = array[0..3] of Byte;

var
  ma: TArr;

procedure f2(var pa: TArr; i: Byte);
begin
  pa[i] := $FF * i;
end;

begin
  ma[0] := 0; ma[1] := 1; ma[2] := 2; ma[3] := 3;
  f2(ma, 3);
  { ma[3] = byte(3*$FF) = $FD, rest of elements should stay the same }
  if (ma[0] <> 0) or (ma[1] <> 1) or (ma[2] <> 2) or (ma[3] <> $FD) then
    halt(1);

  ExitCode := 0;
end.

