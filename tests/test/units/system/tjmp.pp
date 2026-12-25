{ Tests the system unit routines for longjmp and setjmp }
{ By Carl Eric Codere - Copyright (c) 2002              }
program tjmp;

var
 global_envbuf: jmp_buf;


 type
   tmyobject = object
     envbuf : jmp_buf;
     j : integer;
     jmpresult : integer;
     constructor init;
     destructor done;
     procedure testlongjmp;virtual;
     procedure testsetjmp;virtual;
   end;

  pderivedobject = ^tderivedobject;
  tderivedobject = object(tmyobject)
     procedure testlongjmp; virtual;
     procedure testsetjmp; virtual;
  end;





constructor tmyobject.init;
 begin
 end;



destructor tmyobject.done;
 begin
 end;


procedure tmyobject.testlongjmp;
 begin
 end;

procedure tmyobject.testsetjmp;
 begin
 end;

procedure tderivedobject.testlongjmp;
 begin
    longjmp(envbuf, 127);
 end;

procedure tderivedobject.testsetjmp;
  var
    i : integer;
 begin
   j:=0;
   jmpresult:=setjmp(envbuf);
   case jmpresult of
   0 :
     begin
       for i:=0 to 255 do
        begin
          j:=j + 13;
          if j = 13 then
            self.testlongjmp;
        end;
     end;
   127 : WriteLn('Success!');
   else
     begin
       WriteLn('Failure!');
       halt(1);
     end
   end;
 end;

procedure testlongjmp;
 begin
    longjmp(global_envbuf, 127);
 end;


procedure testsetjmp;
  var
     i, j : integer;
     jmpresult : integer;
 begin
   j:=0;
   jmpresult:=setjmp(global_envbuf);
   case jmpresult of
   0 :
     begin
       for i:=0 to 255 do
        begin
          j:=j + 13;
          if j = 13 then
            testlongjmp;
        end;
     end;
   127 : WriteLn('Success!');
   else
     begin
       WriteLn('Failure!');
       halt(1);
     end
   end;
 end;

{ d8-d15 belong to the caller on ARM: longjmp must give them back the values
  they had when setjmp was called. Runs where setjmp saves them with vstmia }
{$if defined(cpuarm) and defined(FPUARM_HAS_VFP_EXTENSION) and not(defined(CPUARMV3) or defined(CPUARMV4) or defined(CPUARMV5))}
{$define test_vfp_regs}
{$endif}

{$ifdef test_vfp_regs}
type
  { 0..15: d8-d15; in vfp_after, 16: 1 once longjmp was called, 17: what
    setjmp returned after the jump }
  tvfpwords = array[0..17] of dword;

var
  vfp_envbuf: jmp_buf;
  vfp_before, vfp_jumper, vfp_after: tvfpwords;

{ calls setjmp(env^) with d8-d15 loaded from before; on the first return
  marks the jump in after, loads d8-d15 from jumper and calls
  longjmp(env^, 0), which must come back from setjmp with 1 (were longjmp to
  return, the result reads 2); then stores d8-d15 and the result of setjmp
  into after. Gives its caller's d8-d15 back }
procedure vfp_setjmp(env, before, jumper, after: pointer); assembler; nostackframe;
asm
  stmfd sp!, {r4, r5, r6, r7, lr}
  mov r7, sp
  bic r12, r7, #7
  mov sp, r12
  sub sp, sp, #64
  vstmia sp, {d8-d15}
  mov r4, r0
  mov r5, r2
  mov r6, r3
  vldmia r1, {d8-d15}
  bl setjmp
  ldr r1, [r6, #64]
  orrs r1, r1, r0
  bne .Lvfp_back
  mov r1, #1
  str r1, [r6, #64]
  vldmia r5, {d8-d15}
  mov r0, r4
  mov r1, #0
  bl longjmp
  mov r0, #2
.Lvfp_back:
  str r0, [r6, #68]
  vstmia r6, {d8-d15}
  vldmia sp, {d8-d15}
  mov sp, r7
  ldmfd sp!, {r4, r5, r6, r7, pc}
end;

procedure testvfpregs;
  var
    i : longint;
    ok : boolean;
 begin
   for i:=0 to 15 do
     begin
       vfp_before[i]:=$11110000+i;
       vfp_jumper[i]:=$22220000+i;
     end;
   fillchar(vfp_after,sizeof(vfp_after),0);
   vfp_setjmp(@vfp_envbuf,@vfp_before,@vfp_jumper,@vfp_after);
   ok:=true;
   if vfp_after[16]<>1 then
     begin
       WriteLn('Failure! longjmp was not taken');
       ok:=false;
     end;
   if vfp_after[17]<>1 then
     begin
       WriteLn('Failure! setjmp returned ',vfp_after[17],' after the jump, expected 1');
       ok:=false;
     end;
   for i:=0 to 15 do
     if vfp_after[i]<>vfp_before[i] then
       begin
         WriteLn('Failure! word ',i,' of d8-d15 is $',hexstr(vfp_after[i],8),', expected $',hexstr(vfp_before[i],8));
         ok:=false;
       end;
   if not ok then
     halt(1);
   WriteLn('Success!');
 end;
{$endif test_vfp_regs}

var
 pobj : pderivedobject;
begin
  Write('Testing setjmp/longjmp simple case...');
  testsetjmp;
  Write('Testing setjmp/longjmp in virtual method...');
  pobj:=new(pderivedobject, init);
  pobj^.testsetjmp;
  dispose(pobj, done);
{$ifdef test_vfp_regs}
  Write('Testing setjmp/longjmp keep d8-d15...');
  testvfpregs;
{$endif test_vfp_regs}
end.
