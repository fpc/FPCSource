{ %OPT=-Sew }

{$mode objfpc} {$h+} {$macro on}

program tw38802a;

{$define do_A := {$ifdef non_existing_define} {$endif}}
{$define do_B := {$ifdef non_existing_define} {$endif}}
{$define do_C := {$ifdef non_existing_define} {$endif}}
{$define do_D := {$ifdef non_existing_define} {$endif}}
{$define do_E := {$ifdef non_existing_define} {$endif}}
{$define do_F := {$ifdef non_existing_define} {$endif}}
{$define do_G := {$ifdef non_existing_define} {$endif}}
{$define do_H := {$ifdef non_existing_define} {$endif}}
{$define do_I := {$ifdef non_existing_define} {$endif}}
{$define do_J := {$ifdef non_existing_define} {$endif}}
{$define do_K := {$ifdef non_existing_define} {$endif}}
{$define do_L := {$ifdef non_existing_define} {$endif}}
{$define do_M := {$ifdef non_existing_define} {$endif}}
{$define do_N := {$ifdef non_existing_define} {$endif}}
{$define do_O := {$ifdef non_existing_define} {$endif}}
{$define do_P := {$ifdef non_existing_define} {$endif}}
{$define do_Q := {$ifdef non_existing_define} {$endif}}
{$define do_R := (* comment *)}
{$define do_S := // comment
}
{$define do_All := do_A do_B do_C do_D do_E do_F do_G do_H do_I do_J do_K do_L do_M do_N do_O do_P do_Q}

var
  lCount: Integer;

begin
  lCount:=0;
  do_A do_B do_C do_D do_E do_F do_G do_H do_I do_J do_K do_L do_M do_N do_O do_P do_Q
  do_R do_S do_R do_S do_R do_S do_R do_S do_R do_S do_R do_S do_R do_S do_R do_S do_R do_S
  do_All
  Inc(lCount);
  if lCount<>1 then
    Halt(1);
  Writeln('ok');
end.
