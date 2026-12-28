{ %OPT=-O2 }
{ -O2 is needed to get the frame pointer of the parent optimized away if a nested
  routine does not use it }
{$mode objfpc}
{$modeswitch nestedprocvars}

type
  tnestedfunc = function (i: longint): longint is nested;

function test: longint;
var
  i: longint;

  function func3(aa: longint): longint;
  begin
    result:=i+aa;
  end;

  function func(aa: integer): integer;
  var
    nf: tnestedfunc;
  begin
    nf:=@func3;
    result:=nf(aa);
  end;

begin
  i:=100;
  result:=func(10);
end;

{$ifndef cpujvm}
type
  trec = record
    a, b, c, d, e: longint;
  end;

  tnestedcdecl = function (i: longint): trec is nested; cdecl;
  tnestedstdcall = function (i: longint): trec is nested; stdcall;

var
  failed: boolean = false;

{ The address of a result that is returned by reference and the frame pointer of
  the parent are hidden parameters. The stack pointer has to be the same before
  and after a call with them, the address of a local variable shows where it is }
function stackpos: ptruint; noinline;
var
  l: longint;
  p: ^longint;
begin
  l:=1;
  p:=@l;
  result:=ptruint(p);
end;

procedure check(before, after: ptruint; value, expected: longint; const name: shortstring); noinline;
begin
  if before<>after then
    begin
      writeln(name,': stack pointer differs by ',ptrint(after-before));
      failed:=true;
    end;
  if value<>expected then
    begin
      writeln(name,': result is ',value,' instead of ',expected);
      failed:=true;
    end;
end;

function globalcdecl(i: longint): trec; cdecl; noinline;
begin
  result.a:=i;
end;

function globalstdcall(i: longint): trec; stdcall; noinline;
begin
  result.a:=i;
end;

function globalregister(i: longint): trec; noinline;
begin
  result.a:=i;
end;

procedure testglobal;
var
  before, after: ptruint;
  r: trec;
begin
  before:=stackpos;
  r:=globalcdecl(1);
  after:=stackpos;
  check(before,after,r.a,1,'cdecl');

  before:=stackpos;
  r:=globalstdcall(2);
  after:=stackpos;
  check(before,after,r.a,2,'stdcall');

  before:=stackpos;
  r:=globalregister(3);
  after:=stackpos;
  check(before,after,r.a,3,'default');
end;

procedure testnested(base: longint);

  { without the frame pointer of the parent }
  function simplecdecl(i: longint): longint; cdecl; noinline;
  begin
    result:=i;
  end;

  function simplestdcall(i: longint): longint; stdcall; noinline;
  begin
    result:=i;
  end;

  function reccdecl(i: longint): trec; cdecl; noinline;
  begin
    result.a:=i;
  end;

  function recstdcall(i: longint): trec; stdcall; noinline;
  begin
    result.a:=i;
  end;

  { with the frame pointer of the parent }
  function simplecdeclfp(i: longint): longint; cdecl; noinline;
  begin
    result:=i+base;
  end;

  function reccdeclfp(i: longint): trec; cdecl; noinline;
  begin
    result.a:=i+base;
  end;

  function recstdcallfp(i: longint): trec; stdcall; noinline;
  begin
    result.a:=i+base;
  end;

  function recregisterfp(i: longint): trec; noinline;
  begin
    result.a:=i+base;
  end;

var
  before, after: ptruint;
  l: longint;
  r: trec;
  nc: tnestedcdecl;
  ns: tnestedstdcall;
begin
  before:=stackpos;
  l:=simplecdecl(1);
  after:=stackpos;
  check(before,after,l,1,'nested cdecl, simple result');

  before:=stackpos;
  l:=simplestdcall(2);
  after:=stackpos;
  check(before,after,l,2,'nested stdcall, simple result');

  before:=stackpos;
  r:=reccdecl(3);
  after:=stackpos;
  check(before,after,r.a,3,'nested cdecl');

  before:=stackpos;
  r:=recstdcall(4);
  after:=stackpos;
  check(before,after,r.a,4,'nested stdcall');

  before:=stackpos;
  l:=simplecdeclfp(5);
  after:=stackpos;
  check(before,after,l,base+5,'nested cdecl with frame pointer, simple result');

  before:=stackpos;
  r:=reccdeclfp(6);
  after:=stackpos;
  check(before,after,r.a,base+6,'nested cdecl with frame pointer');

  before:=stackpos;
  r:=recstdcallfp(7);
  after:=stackpos;
  check(before,after,r.a,base+7,'nested stdcall with frame pointer');

  before:=stackpos;
  r:=recregisterfp(8);
  after:=stackpos;
  check(before,after,r.a,base+8,'nested default with frame pointer');

  nc:=@reccdeclfp;
  before:=stackpos;
  r:=nc(9);
  after:=stackpos;
  check(before,after,r.a,base+9,'nested cdecl variable');

  ns:=@recstdcallfp;
  before:=stackpos;
  r:=ns(10);
  after:=stackpos;
  check(before,after,r.a,base+10,'nested stdcall variable');
end;
{$endif cpujvm}

begin
  if test <> 110 then
    halt(1);
{$ifndef cpujvm}
  testglobal;
  testnested(1000);
  if failed then
    halt(2);
{$endif cpujvm}
  writeln('OK');
end.
