{ %CPU=i386 }
{ %OPT=-CpCOREAVX2 }

{ tmul3264 for processors that have MULX }

{$define BMI2}
{$i tmul3264.pp}
