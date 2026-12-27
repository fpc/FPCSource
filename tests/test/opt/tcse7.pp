{ %OPT=-O2 }
{ the CONSTS optimization (do_consttovar) may put a real constant into a
  register, but not where the address of the constant or of a part of it is
  taken, as it happens when inlining a routine with a constref parameter, see
  also tests/webtbs/tw41011.pp; the addresses of VMTs may be put into registers
  as well }
{$mode objfpc}
type
  trec = packed record
    lo,hi: longword;
  end;
  tarr = array[0..7] of byte;
  plongword = ^longword;

const
  c: double = 1.1;

var
  err: longint = 0;

procedure checkv(d: double; code: longint); noinline;
  begin
    if d<>c then
      err:=code;
  end;

procedure checkd(p: pointer; code: longint); noinline;
  begin
    if pdouble(p)^<>c then
      err:=code;
  end;

procedure checkl(p: pointer; code: longint); noinline;
  begin
    if plongword(p)^<>trec(c).hi then
      err:=code;
  end;

procedure checkb(p: pointer; code: longint); noinline;
  begin
    if pbyte(p)^<>tarr(c)[7] then
      err:=code;
  end;

procedure addrwhole(constref d: double; code: longint); inline;
  begin
    checkd(@d,code);
  end;

procedure addrunaligned(constref d: double; code: longint); inline;
  begin
    checkd(@unaligned(d),code);
  end;

procedure addrfield(constref d: double; code: longint); inline;
  begin
    checkl(@trec(d).hi,code);
  end;

procedure addrelement(constref d: double; code: longint); inline;
  begin
    checkb(@tarr(d)[7],code);
  end;

procedure withfield(constref d: double; code: longint); inline;
  begin
    with trec(d) do
      checkl(@hi,code);
  end;

{ the System V ABI has no callee-saved xmm registers, so the constant would
  never be put into a register in a routine containing calls }
procedure p;{$ifdef cpux86_64} ms_abi_default;{$endif}
  begin
    checkv(1.1,1);
    checkv(1.1,2);
    checkv(1.1,3);
    checkv(1.1,4);
    checkv(1.1,5);
    addrwhole(1.1,6);
    addrwhole(1.1,7);
    addrunaligned(1.1,8);
    addrunaligned(1.1,9);
    addrfield(1.1,10);
    addrfield(1.1,11);
    addrelement(1.1,12);
    addrelement(1.1,13);
    withfield(1.1,14);
    withfield(1.1,15);
  end;

type
  tbase = class
    value: longint;
    constructor create(v: longint);
    class function id: longint; virtual;
    class function selfclass: tclass;
  end;
  tbaseclass = class of tbase;

  tderived = class(tbase)
    class function id: longint; override;
  end;

  tother = class(tbase)
  end;

  tmyexception = class
  end;

  pobj = ^tobj;
  tobj = object
    value: longint;
    constructor init(v: longint);
    destructor done; virtual;
    function id: longint; virtual;
  end;

  pobj2 = ^tobj2;
  tobj2 = object(tobj)
    function id: longint; virtual;
  end;

constructor tbase.create(v: longint);
  begin
    value:=v;
  end;

class function tbase.id: longint;
  begin
    result:=1;
  end;

class function tbase.selfclass: tclass;
  begin
    result:=self;
  end;

class function tderived.id: longint;
  begin
    result:=2;
  end;

constructor tobj.init(v: longint);
  begin
    value:=v;
  end;

destructor tobj.done;
  begin
  end;

function tobj.id: longint;
  begin
    id:=1;
  end;

function tobj2.id: longint;
  begin
    id:=2;
  end;

procedure check(b: boolean; code: longint); noinline;
  begin
    if not(b) and (err=0) then
      err:=code;
  end;

procedure checkclass(o: tobject; c: tclass; code: longint); noinline;
  begin
    check(o.classtype=c,code);
  end;

{ only constructor calls }
procedure vmtcreate;
  var
    a: array[0..4] of tbase;
    i: longint;
  begin
    a[0]:=tderived.create(0);
    a[1]:=tderived.create(1);
    a[2]:=tderived.create(2);
    a[3]:=tderived.create(3);
    a[4]:=tother.create(4);
    for i:=0 to 4 do
      begin
        check(a[i].value=i,16);
        check(a[i].id=2-ord(i=4),17);
        a[i].free;
      end;
  end;

{ constructor calls, is, as, comparisons, class methods and class references }
procedure vmtmixed;
  var
    b: tbase;
    d: tderived;
    c: tbaseclass;
  begin
    b:=tderived.create(5);
    checkclass(b,tderived,18);
    check(b is tderived,19);
    check(not(b is tother),20);
    d:=b as tderived;
    check(d=b,21);
    check(b.classtype=tderived,22);
    check(tderived.id=2,23);
    check(tother.id=1,24);
    check(tderived.selfclass=tderived,25);
    check(tother.selfclass=tother,26);
    c:=tderived;
    check(c.id=2,27);
    b.free;
    c:=tother;
    b:=c.create(6);
    checkclass(b,tother,28);
    check(b is tother,29);
    check(not(b is tderived),30);
    b.free;
  end;

procedure raiseit(i: longint); noinline;
  begin
    if i>=0 then
      raise tmyexception.create;
  end;

{ the address must be still valid after an exception was caught }
procedure vmtexcept;
  var
    b: tbase;
    i,caught: longint;
  begin
    caught:=0;
    b:=nil;
    for i:=0 to 2 do
      begin
        try
          b:=tderived.create(i);
          checkclass(b,tderived,31);
          raiseit(i);
          check(false,32);
        except
          on e: tmyexception do
            begin
              inc(caught);
              checkclass(e,tmyexception,33);
              checkclass(b,tderived,34);
              check(b is tderived,35);
            end;
        end;
        checkclass(b,tderived,36);
        try
          check(b is tderived,37);
        finally
          checkclass(b,tderived,38);
          b.free;
        end;
      end;
    check(caught=3,39);
  end;

{ leaf routine }
function vmtleaf(c: tclass): longint; noinline;
  begin
    result:=0;
    if c=tderived then
      inc(result);
    if c=tother then
      inc(result,2);
    if (result=0) and (c<>tderived) then
      inc(result,4);
    if c=tderived then
      inc(result,8);
  end;

{ VMTs of objects }
procedure vmtobject;
  var
    o1,o2,o3: tobj2;
    p1,p2,p3: pobj;
  begin
    o1.init(1);
    o2.init(2);
    o3.init(3);
    p1:=new(pobj2,init(4));
    p2:=new(pobj2,init(5));
    p3:=new(pobj,init(6));
    check(o1.value+o2.value+o3.value=6,40);
    check(p1^.value+p2^.value+p3^.value=15,41);
    check(pobj(@o1)^.id+pobj(@o2)^.id+pobj(@o3)^.id=6,42);
    check((p1^.id=2) and (p2^.id=2) and (p3^.id=1),43);
    check((typeof(o1)=typeof(tobj2)) and (typeof(p1^)=typeof(tobj2)),44);
    check((typeof(p2^)=typeof(tobj2)) and (typeof(p3^)=typeof(tobj)),45);
    dispose(p1,done);
    dispose(p2,done);
    dispose(p3,done);
  end;

{ an array that is passed to a cdecl routine as an open array is still the array
  it is everywhere else in the routine }
type
  tints = array[2..4] of longint;

var
  ints: tints = (1,2,3);
  sum: longint;

procedure addfirst(const a: array of longint); cdecl;
  begin
    inc(sum,a[0]);
  end;

procedure openarray;
  var
    copy: tints;
  begin
    addfirst(ints);
    addfirst(ints);
    copy:=ints;
    check(sum=2,47);
    check(copy[2]+copy[3]+copy[4]=6,48);
  end;

begin
  p;
  openarray;
  vmtcreate;
  vmtmixed;
  vmtexcept;
  check((vmtleaf(tderived)=9) and (vmtleaf(tother)=2) and (vmtleaf(tbase)=4),46);
  vmtobject;
  if err<>0 then
    begin
      writeln('error ',err);
      halt(err);
    end;
  writeln('ok');
end.
