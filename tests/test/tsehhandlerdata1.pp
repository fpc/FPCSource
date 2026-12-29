{ %target=win64 }
{ %cpu=x86_64 }
{ %opt=-WI }
{ -WI puts all routines into one code section, and their handler data must not take room there }
{$mode objfpc}{$H+}

type
  PRuntimeFunction = ^TRuntimeFunction;
  TRuntimeFunction = record
    BeginAddress, EndAddress, UnwindData: DWord;
  end;

function RtlLookupFunctionEntry(ControlPc: QWord; out ImageBase: QWord;
  HistoryTable: Pointer): PRuntimeFunction; stdcall; external 'kernel32.dll';

procedure Handler; [public, alias: 'TSEHHANDLERDATA1_HANDLER']; assembler; nostackframe;
asm
end;

{ f1 and f2 return the address of a label in their handler data }
{$asmmode att}
function f1: pointer; assembler; nostackframe;
asm
    subq   $40,%rsp
.seh_stackalloc 40
.seh_endprologue
    leaq   .Lmark(%rip),%rax
.seh_handler TSEHHANDLERDATA1_HANDLER,@except
.seh_handlerdata
    .long  1111111111
.text
    addq   $40,%rsp
.seh_handlerdata
.Lmark:
    .long  1222222222
    .balign 16
    .long  1333333333
end;

{$asmmode intel}
function f2: pointer; assembler; nostackframe;
asm
    sub    rsp,40
.seh_stackalloc 40
.seh_endprologue
    lea    rax,[rip+@@mark]
    add    rsp,40
.seh_handler TSEHHANDLERDATA1_HANDLER,@except
.seh_handlerdata
    dd     1111111111
@@mark:
    dd     1222222222
end;

function f3(a: longint): longint;
var
  s: string;
begin
  result:=a;
  try
    try
      str(a,s);
      if s='42' then
        raise TObject.Create;
    finally
      inc(result,100);
    end;
  except
    inc(result,1000);
  end;
end;

procedure check(f: pointer; mark: plongword; code: longint);
var
  base: QWord;
  entry: PRuntimeFunction;
begin
  entry:=RtlLookupFunctionEntry(PtrUInt(f),base,nil);
  { 16 bytes of code: the three instructions and the ret that the compiler adds }
  if (entry=nil) or (base+entry^.BeginAddress<>PtrUInt(f)) or
     (entry^.EndAddress-entry^.BeginAddress<>16) or (PByte(base+entry^.EndAddress-1)^<>$c3) then
    halt(code);
  { 12 bytes of unwind information and the first value }
  if (pointer(mark)<>pointer(base+entry^.UnwindData+16)) or (mark[-1]<>1111111111) or (mark[0]<>1222222222) then
    halt(code+1);
end;

begin
  check(@f1,f1,1);
  if plongword(align(f1+4,16))^<>1333333333 then
    halt(3);
  check(@f2,f2,4);
  if f3(42)<>1142 then
    halt(6);
  if f3(5)<>105 then
    halt(7);
  writeln('ok');
end.
