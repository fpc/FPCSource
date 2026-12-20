{ %CPU=i386 }
{ %OPT=-O2 -Cp80386 }
{ tjccincdec1 for the 80386: the code generator uses inc/dec also without
  -Os, so the peephole optimizer may turn jcc/inc/dec into setcc/add }
{$i tjccincdec1.pp}
