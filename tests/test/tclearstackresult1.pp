{ %OPT=-O2 }
{ A result that is returned by reference, and the frame pointer of a nested
  routine, are hidden parameters. The stack pointer has to be the same after a
  call with them: a difference adds up in the loops, until the stack is used up
  or the variables are overwritten. }
program tclearstackresult1;

{$mode objfpc}
{$modeswitch nestedprocvars}

const
  Count = 5000000;

type
  TRec = record
    A, B, C, D, E: LongInt;
  end;
  TNestedCdecl = function(A: LongInt): TRec is nested; cdecl;
  TNestedStdCall = function(A: LongInt): TRec is nested; stdcall;

procedure Check(A, B: LongInt; const Name: string);
begin
  if A <> B then
    begin
      WriteLn('wrong: ', Name);
      Halt(1);
    end;
end;

function Global(A: LongInt): TRec; cdecl; noinline;
begin
  Result.A := A;
end;

procedure CallGlobal; noinline;
var
  I: LongInt;
begin
  for I := 1 to Count do
    Check(Global(I).A, I, 'cdecl');
end;

procedure CallNested(Base: LongInt); noinline;

  function WithoutBase(A: LongInt): TRec; cdecl; noinline;
  begin
    Result.A := A;
  end;

  function WithBase(A: LongInt): TRec; cdecl; noinline;
  begin
    Result.A := A + Base;
  end;

  function StdCallWithBase(A: LongInt): TRec; stdcall; noinline;
  begin
    Result.A := A + Base;
  end;

var
  I: LongInt;
  P: TNestedCdecl;
  S: TNestedStdCall;
begin
  P := @WithBase;
  S := @StdCallWithBase;
  for I := 1 to Count do
    Check(WithoutBase(I).A, I, 'nested, without the frame pointer');
  for I := 1 to Count do
    Check(WithBase(I).A, I + Base, 'nested');
  for I := 1 to Count do
    Check(StdCallWithBase(I).A, I + Base, 'nested, stdcall');
  for I := 1 to Count do
    Check(P(I).A, I + Base, 'nested variable');
  for I := 1 to Count do
    Check(S(I).A, I + Base, 'nested variable, stdcall');
end;

begin
  CallGlobal;
  CallNested(3);
  WriteLn('ok');
end.
