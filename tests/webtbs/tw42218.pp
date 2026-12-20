program jump_zero;
{$inline off}

{ This is required to load system unit }
const
  Dummy : integer = 0;	

{$if declared(longjmp)}
  {$define LONGJMP_DECLARED}
  {$if not declared(setjmp)}
    {$error Inconsistent RTL longjmp exists but not setjmp}
    {$undef LONGJMP_DECLARED}
  {$endif}
{$else}
  {$if declared(setjmp)}
    {$error Inconsistent RTL setjmp exists but not longjmp}
  {$endif}
{$endif}

{$ifdef LONGJMP_DECLARED}
var
  Env: jmp_buf;
  Jumped: Boolean;

procedure Jump;
begin
  LongJmp(Env, 0);
end;

procedure Check;
var Ret: LongInt;
begin
  Ret := SetJmp(Env);
  if (Ret = 0) and not Jumped then
  begin
    Jumped := True;
    Jump;
  end;
  WriteLn(Ret);
  if Ret <> 1 then Halt(1);
end;

begin
  Dummy:=1;
  Check;
  writeln('Test success: LongJmp(Env,0) returns to SetJmp with return value 1');
{$else LONGJMP_DECLARED}
  { dummy test for targets that do not have lonjjmp procedure }
begin
  Dummy:=1;
{$endif LONGJMP_DECLARED}
end.

