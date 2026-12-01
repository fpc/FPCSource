{ %target=linux }
{ %cpu=i386,x86_64 }
{ %opt=-Aelf }

{ the internal ELF object writer: an object of more than 65,279 sections (every
  routine has its own; the macros nest 16 x 16 x 16 x 16 routines) needs the
  extended section numbering of the ELF specification: the section count and
  the index of .shstrtab in the null section header, and a symbol's section
  index in .symtab_shndx }

program telfxindex1;

{$mode objfpc}
{$macro on}

{ repeat16X: the text of repX sixteen times, with idX as X0 ... X15 }
{$define repeat16A :=
  {$define idA := A0} repA {$define idA := A1} repA {$define idA := A2} repA {$define idA := A3} repA
  {$define idA := A4} repA {$define idA := A5} repA {$define idA := A6} repA {$define idA := A7} repA
  {$define idA := A8} repA {$define idA := A9} repA {$define idA := A10} repA {$define idA := A11} repA
  {$define idA := A12} repA {$define idA := A13} repA {$define idA := A14} repA {$define idA := A15} repA
{$undef idA} {$undef repA}}

{$define repeat16B :=
  {$define idB := B0} repB {$define idB := B1} repB {$define idB := B2} repB {$define idB := B3} repB
  {$define idB := B4} repB {$define idB := B5} repB {$define idB := B6} repB {$define idB := B7} repB
  {$define idB := B8} repB {$define idB := B9} repB {$define idB := B10} repB {$define idB := B11} repB
  {$define idB := B12} repB {$define idB := B13} repB {$define idB := B14} repB {$define idB := B15} repB
{$undef idB} {$undef repB}}

{$define repeat16C :=
  {$define idC := C0} repC {$define idC := C1} repC {$define idC := C2} repC {$define idC := C3} repC
  {$define idC := C4} repC {$define idC := C5} repC {$define idC := C6} repC {$define idC := C7} repC
  {$define idC := C8} repC {$define idC := C9} repC {$define idC := C10} repC {$define idC := C11} repC
  {$define idC := C12} repC {$define idC := C13} repC {$define idC := C14} repC {$define idC := C15} repC
{$undef idC} {$undef repC}}

{$define repeat16D :=
  {$define idD := D0} repD {$define idD := D1} repD {$define idD := D2} repD {$define idD := D3} repD
  {$define idD := D4} repD {$define idD := D5} repD {$define idD := D6} repD {$define idD := D7} repD
  {$define idD := D8} repD {$define idD := D9} repD {$define idD := D10} repD {$define idD := D11} repD
  {$define idD := D12} repD {$define idD := D13} repD {$define idD := D14} repD {$define idD := D15} repD
{$undef idD} {$undef repD}}

var
  count: longint;

{$define repA :=
  procedure idA;
  {$define repB :=
    procedure idB;
    {$define repC :=
      procedure idC;
      {$define repD :=
        procedure idD;
        begin
          inc(count);
        end;} repeat16D
      begin
      {$define repD :=
        idD;} repeat16D
      end;} repeat16C
    begin
    {$define repC :=
      idC;} repeat16C
    end;} repeat16B
  begin
  {$define repB :=
    idB;} repeat16B
  end;} repeat16A

begin
  count := 0;
{$define repA :=
  idA;} repeat16A
  if count <> 65536 then
    begin
      writeln('count ', count);
      halt(1);
    end;
  writeln('ok');
end.
