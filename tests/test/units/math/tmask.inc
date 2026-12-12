var
  mask,oldmask : TFPUExceptionMask;

begin
f1:=1.0;
f2:=0.0;
f3:=3.0;

{ the exception mask reads back as it was set, also after an inexact operation
  set a status flag and after a comparison set the condition flags, and
  SetExceptionMask returns the mask set before }
mask:=[exDenormalized,exOverflow,exUnderflow,exPrecision];
oldmask:=SetExceptionMask(mask);
if GetExceptionMask<>mask then
  halt(3);
if f1/f3=0.0 then
  halt(4);
if GetExceptionMask<>mask then
  halt(5);
if not(f1<f3) then
  halt(6);
if GetExceptionMask<>mask then
  halt(7);
if SetExceptionMask(oldmask)<>mask then
  halt(8);
if GetExceptionMask<>oldmask then
  halt(9);

caught := false;
try
  writeln('dividing by zero without having disabled FPU Exceptions...');
  writeln(f1/f2);
  writeln('no exception was raised');
except on E:Exception do
  begin
    writeln('Exception occurred: ',E.Message);
    caught := true;
  end;
end;

if not caught then
  halt(1);

writeln('Masking exceptions');

writeln(Integer(SetExceptionMask([exDenormalized,exInvalidOp,exOverflow,exPrecision,exUnderflow,exZeroDivide])));  //Returns 61, as expected
writeln(integer(GetExceptionMask));  //Returns 4 - unexpected???
writeln(byte([exZeroDivide]));    //Returns 4

caught := false;
try
  writeln('dividing by zero with FPU Exceptions disabled...');
  writeln(f1/f2);
  writeln('no exception was raised');
except on E:Exception do
  begin
    writeln('Exception occurred: ',E.Message);
    caught := true;
  end;
end;

if caught then
  halt(2);

writeln(integer(SetExceptionMask([exDenormalized,exInvalidOp,exOverflow,exPrecision,exUnderflow])));  //Returns 61, as expected
writeln(integer(GetExceptionMask));  //Returns 4 - unexpected???
writeln(byte([exZeroDivide]));    //Returns 4

caught := false;

try
  writeln('dividing by zero without having disabled FPU Exceptions...');
  writeln(f1/f2);
  writeln('no exception was raised');
except on E:Exception do
  begin
    writeln('Exception occurred: ',E.Message);
    caught := true;
  end;
end;

if not caught  then
  halt(2);
writeln('ok');
end.
