{ %OPT=-O3 }
{ tests merged constant stores, store to load forwarding, folding of
  (x op c1) op c2, folding of sign and zero extensions into operands and the
  removal of register copies by swapping registers }
{$mode objfpc}
{$Q-}
{$R-}
uses
  sysutils;

type
  trec = record
    a, b, c, d: longint;
  end;

  tpackedrec = packed record
    x: byte;
    a, b: longint;
    y: byte;
  end;

  tvariant = record
    case byte of
      0: (q: int64);
      1: (lo, hi: longint);
      2: (b: array[0..7] of byte);
      3: (sb: array[0..7] of shortint);
      4: (w: array[0..3] of word);
      5: (sl: array[0..1] of longint);
  end;

  plistrec = ^tlistrec;
  tlistrec = record
    next: plistrec;
    b, c: int64;
  end;

var
  gr: trec;
  gpr: tpackedrec;
  gv: tvariant;
  ga: array[0..15] of int64;
  gna: array[-4..4] of int64;
  gl: longint;

procedure check(b: boolean; code: longint);
  begin
    if not b then
      begin
        writeln('error ', code);
        halt(code);
      end;
  end;

procedure clearrec(var r: trec);
  begin
    r.a:=-1;
    r.b:=-1;
    r.c:=-1;
    r.d:=-1;
  end;

{ constant stores to adjacent locations }
procedure store1(var r: trec);
  begin
    r.a:=1;
    r.b:=2;
    r.c:=3;
    r.d:=4;
  end;

procedure store2(var r: trec);
  begin
    r.a:=0;
    r.b:=$12340000;
    r.c:=$5678;
    r.d:=0;
  end;

procedure store3(var r: trec);
  begin
    r.b:=longint($ffff0000);
    r.c:=$10000;
  end;

procedure store4(var r: trec);
  begin
    r.a:=$12345678;
    r.b:=$9abc;
    r.c:=0;
    r.d:=0;
  end;

procedure store5;
  begin
    gr.a:=7;
    gr.b:=0;
    gr.c:=0;
    gr.d:=8;
  end;

procedure store6;
  begin
    gpr.a:=1;
    gpr.b:=2;
  end;

procedure store7(out r: trec);
  var
    l: trec;
  begin
    l.a:=11;
    l.b:=12;
    l.c:=13;
    l.d:=14;
    r:=l;
  end;

{ constants which need one and two instructions }
procedure store8(var r: trec);
  begin
    r.a:=$12345678;
    r.b:=5;
    r.c:=6;
    r.d:=$76543210;
  end;

procedure store9(var r: trec);
  begin
    r.a:=$12345678;
    r.b:=$10000;
    r.c:=$20000;
    r.d:=$23450000+$10001;
  end;

{ constants which cannot be merged into one register }
procedure store10(p: pint64);
  begin
    p[0]:=1;
    p[1]:=$123456789abc;
    p[2]:=-1;
    p[3]:=-$123456789;
  end;

{ descending addresses }
procedure store11(p: pint64);
  begin
    p[3]:=1;
    p[2]:=2;
    p[1]:=-3;
    p[0]:=4;
  end;

procedure store12(p: plongint; l: longint);
  begin
    p[0]:=l;
    p[1]:=-2;
    p[2]:=-3;
    p[3]:=l;
  end;

{ leaf routine with a lot of used registers, the return address must be kept }
function store13(a,b,c,d,e,f,g: int64; p: pint64): int64;
  var
    h,i,j,k,l,m,n,o: int64;
  begin
    h:=a*b; i:=b*c; j:=c*d; k:=d*e; l:=e*f; m:=f*g; n:=g*a; o:=a*c;
    p[0]:=101;
    p[1]:=102;
    result:=a+b*2+c*3+d*4+e*5+f*6+g*7+h*8+i*9+j*10+k*11+l*12+m*13+n*14+o*15+
      (h xor i)+(j xor k)+(l xor m)+(n xor o);
  end;

procedure teststores;
  var
    r: trec;
    a: array[0..4] of int64;
    l: array[0..4] of longint;
    i: longint;
  begin
    clearrec(r);
    store1(r);
    check((r.a=1) and (r.b=2) and (r.c=3) and (r.d=4),1);
    clearrec(r);
    store2(r);
    check((r.a=0) and (r.b=$12340000) and (r.c=$5678) and (r.d=0),2);
    clearrec(r);
    store3(r);
    check((r.a=-1) and (r.b=longint($ffff0000)) and (r.c=$10000) and (r.d=-1),3);
    clearrec(r);
    store4(r);
    check((r.a=$12345678) and (r.b=$9abc) and (r.c=0) and (r.d=0),4);
    clearrec(gr);
    store5;
    check((gr.a=7) and (gr.b=0) and (gr.c=0) and (gr.d=8),5);
    gpr.x:=$aa;
    gpr.y:=$bb;
    store6;
    check((gpr.x=$aa) and (gpr.a=1) and (gpr.b=2) and (gpr.y=$bb),6);
    store7(r);
    check((r.a=11) and (r.b=12) and (r.c=13) and (r.d=14),7);
    clearrec(r);
    store8(r);
    check((r.a=$12345678) and (r.b=5) and (r.c=6) and (r.d=$76543210),100);
    clearrec(r);
    store9(r);
    check((r.a=$12345678) and (r.b=$10000) and (r.c=$20000) and (r.d=$23460001),101);
    for i:=0 to 4 do
      a[i]:=99;
    store10(@a[0]);
    check((a[0]=1) and (a[1]=$123456789abc) and (a[2]=-1) and (a[3]=-$123456789) and (a[4]=99),102);
    store11(@a[0]);
    check((a[0]=4) and (a[1]=-3) and (a[2]=2) and (a[3]=1) and (a[4]=99),103);
    l[4]:=99;
    store12(@l[0],7);
    check((l[0]=7) and (l[1]=-2) and (l[2]=-3) and (l[3]=7) and (l[4]=99),104);
    check(store13(1,2,3,4,5,6,7,@a[0])=1683,105);
    check((a[0]=101) and (a[1]=102) and (a[2]=2),106);
  end;

{ store to load forwarding }
function fwd1(var r: trec): longint;
  begin
    r.a:=0;
    r.b:=0;
    r.c:=r.a+r.b;
    r.d:=0;
    result:=r.c;
  end;

function fwd2(var v: tvariant): longint;
  begin
    v.q:=0;
    result:=v.b[3]+v.hi+v.w[1];
  end;

function fwd3(var v: tvariant): longint;
  begin
    { overlapping store between the store and the load }
    v.q:=0;
    v.b[2]:=5;
    result:=v.lo;
  end;

function fwd4(var v: tvariant): int64;
  begin
    { the loads read only a part of the stored value }
    v.q:=$123456789;
    result:=v.lo+v.hi;
  end;

function fwd5(var v: tvariant; l: longint): int64;
  begin
    v.lo:=l;
    v.b[4]:=1;
    result:=v.sl[0];
  end;

function fwd6(var v: tvariant; s: shortint): longint;
  begin
    v.sb[1]:=s;
    v.lo:=0;
    result:=v.sb[1];
  end;

function fwd7(var v: tvariant; s: shortint): longint;
  begin
    v.sb[1]:=s;
    v.b[2]:=3;
    result:=v.sb[1];
  end;

function fwd8(var v: tvariant; w: word; p: pword): longint;
  begin
    v.w[0]:=w;
    { might alias }
    p^:=7;
    result:=v.w[0];
  end;

function fwd9(var v: tvariant; i: ptrint): ptrint;
  var
    l: longint;
  begin
    { the stored register is modified by a post-indexed load }
    v.b[0]:=byte(i);
    l:=plongint(i)^;
    inc(i,4);
    v.hi:=l;
    result:=v.b[0]+i;
  end;

function fwd10(p: plongint; i: sizeint; l,m: longint): longint;
  begin
    { reference with index }
    p[i]:=l;
    m:=m*5;
    result:=p[i]+l+m;
  end;

function fwd11(p: plongint; i: sizeint; l: longint): longint;
  begin
    { index changed between the store and the load }
    p[i]:=l;
    i:=i*2;
    result:=p[i]+l;
  end;

function fwd12(p: pbyte; l: longint): longint;
  begin
    { negative offset }
    plongint(p-4)^:=l;
    p[4]:=1;
    result:=plongint(p-4)^+l;
  end;

function fwd13(p: pptruint): ptruint;
  begin
    { base register stored }
    p^:=ptruint(p);
    p[1]:=1;
    result:=p^;
  end;

function fwd14(var v: tvariant; l: longint): longint;
  begin
    { sign extending load directly after the store }
    v.b[0]:=l;
    result:=v.sb[0];
  end;

function fwd15(var v: tvariant; q: int64): int64;
  begin
    v.q:=q;
    result:=v.lo;
  end;

function fwd16(var v: tvariant; q: int64): int64;
  begin
    v.q:=q;
    result:=v.hi;
  end;

function fwd17(var v: tvariant; q: int64): qword;
  begin
    v.q:=q;
    result:=longword(v.lo);
  end;

function fwd18(var v: tvariant; q: int64): qword;
  begin
    v.q:=q;
    result:=v.w[3]+v.b[1];
  end;

function fwd19(var v: tvariant; q: int64): longint;
  begin
    v.q:=q;
    result:=v.sb[6]+v.sb[1];
  end;

function fwd20(var v: tvariant; l: longint): longint;
  begin
    v.lo:=l;
    result:=v.w[1]*2+v.sb[1];
  end;

{ a loaded zero is an operand }
function zeroop(var r: trec; l: longint; q: int64): int64;
  var
    z: int64;
  begin
    r.a:=0;
    r.b:=l+r.a;
    r.c:=l-r.a;
    r.d:=r.a-l;
    z:=r.a;
    result:=(q xor z)+(z or q)-z;
  end;

procedure testforwarding;
  var
    r: trec;
    v: tvariant;
    a: array[0..3] of longint;
    p: array[0..1] of ptruint;
  begin
    clearrec(r);
    check(fwd1(r)=0,20);
    check((r.a=0) and (r.b=0) and (r.c=0) and (r.d=0),21);
    v.q:=-1;
    check(fwd2(v)=0,22);
    v.q:=-1;
    check(fwd3(v)=5 shl 16,23);
    check(fwd4(v)=$123456789 shr 32+$23456789,24);
    v.q:=0;
    check(fwd5(v,-3)=-3,25);
    check(v.b[4]=1,26);
    check(fwd6(v,-5)=0,27);
    check(fwd7(v,-5)=-5,28);
    check(fwd8(v,1234,@v.w[1])=1234,29);
    check(fwd8(v,1234,@v.w[0])=7,30);
    a[0]:=1;
    a[1]:=2;
    a[2]:=3;
    a[3]:=4;
    check(fwd9(v,ptrint(@a))=byte(ptrint(@a))+ptrint(@a)+4,31);
    check(v.hi=1,32);
    check(fwd10(@a,1,7,2)=24,33);
    check(fwd11(@a,1,8)=11,34);
    check(a[1]=8,35);
    check(fwd12(@a[1],9)=18,36);
    check((a[0]=9) and (a[2]=1),37);
    check(fwd13(@p)=ptruint(@p),38);
    check(p[1]=1,39);
    check(fwd14(v,$1ff)=-1,93);
    check(fwd15(v,int64($8123456789abcdef))=int64(longint($89abcdef)),110);
    check(fwd16(v,int64($8123456789abcdef))=int64(longint($81234567)),111);
    check(fwd17(v,int64($8123456789abcdef))=$89abcdef,112);
    check(fwd18(v,int64($8123456789abcdef))=$8123+$cd,113);
    check(fwd19(v,int64($8193456789abcdef))=shortint($93)+shortint($cd),114);
    check(fwd20(v,longint($8123c567))=$8123*2+shortint($c5),115);
    check(zeroop(r,-7,-9)=-18,116);
    check((r.a=0) and (r.b=-7) and (r.c=-7) and (r.d=7),117);
  end;

{ folding of (x op c1) op c2 }
function fold1(x: longint): longint;
  begin
    result:=(x-1)+1;
  end;

function fold2(x: longint): longint;
  begin
    result:=(x+5)-7;
  end;

function fold3(x: longint): longint;
  begin
    result:=(x-3)-4;
  end;

function fold4(x: qword): qword;
  begin
    result:=(x-1)+3;
  end;

function fold5(x: qword): qword;
  begin
    result:=(x+1)-3;
  end;

function fold6(x: int64): int64;
  begin
    result:=(x-high(int64))-2;
  end;

{$Q+}
function fold7(x: int64): int64;
  begin
    result:=(x-1)+1;
  end;
{$Q-}

function loopcount(n: longint): longint;
  var
    i: longint;
  begin
    result:=0;
    for i:=0 to n-1 do
      inc(result);
  end;

function loopsum(p: plongint; n: longint): longint;
  var
    i: longint;
  begin
    result:=0;
    for i:=0 to n-1 do
      begin
        inc(result,p^);
        inc(p);
      end;
  end;

procedure testfolding;
  var
    a: array[0..9] of longint;
    i: longint;
    ok: boolean;
  begin
    check(fold1(low(longint))=low(longint),40);
    check(fold1(5)=5,41);
    check(fold2(low(longint)+1)=high(longint),42);
    check(fold2(10)=8,43);
    check(fold3(low(longint))=high(longint)-6,44);
    check(fold4(high(qword))=1,45);
    check(fold5(1)=high(qword),46);
    check(fold6(low(int64))=-1,47);
    check(fold7(5)=5,48);
    ok:=false;
    try
      fold7(low(int64));
    except
      on EIntOverflow do
        ok:=true;
    end;
    check(ok,49);
    check(loopcount(0)=0,50);
    check(loopcount(1)=1,51);
    check(loopcount(10)=10,52);
    check(loopcount(-5)=0,53);
    for i:=0 to 9 do
      a[i]:=i;
    check(loopsum(@a[0],10)=45,54);
    check(loopsum(@a[0],0)=0,55);
  end;

{ sign extensions folded into shifted operands and register swapping }
procedure shift1(i: longint);
  begin
    ga[i]:=ga[i+1];
  end;

procedure shift2(i: longint);
  begin
    gna[i]:=gna[i+1]+i;
  end;

function swap1(var r: trec): longint;
  begin
    r.a:=1;
    r.b:=2;
    r.c:=r.a+r.b;
    result:=r.c;
  end;

function swap2(p: pint64; i: longint): int64;
  begin
    p[i]:=p[i+2]*3;
    result:=p[i];
  end;

{ the original value is still used after its register has been overwritten }
procedure swap3(p: pint64; i: int64);
  var
    q: pint64;
  begin
    q:=p;
    p:=p+i*3;
    q^:=p^;
    p^:=q[1];
  end;

procedure swap4(p: plistrec);
  var
    q: plistrec;
  begin
    q:=p;
    p:=p^.next;
    q^.b:=p^.b;
    p^.c:=q^.c;
  end;

procedure swap5(a, b: int64);
  var
    c: int64;
  begin
    c:=a;
    a:=a-b;
    ga[0]:=a;
    ga[1]:=c;
    ga[2]:=a xor c;
  end;

procedure swap6(p: pint64);
  var
    x, y: int64;
  begin
    x:=p[0];
    y:=x;
    x:=x*x;
    p[1]:=x;
    p[2]:=y;
  end;

procedure testshifts;
  var
    l1, l2: tlistrec;
    i: longint;
    r: trec;
    b: array[0..9] of int64;
  begin
    for i:=0 to 15 do
      ga[i]:=i*10;
    for i:=0 to 14 do
      shift1(i);
    for i:=0 to 14 do
      check(ga[i]=(i+1)*10,60+i);
    check(ga[15]=150,75);
    for i:=-4 to 4 do
      gna[i]:=i*100;
    for i:=-4 to 3 do
      shift2(i);
    for i:=-4 to 3 do
      check(gna[i]=(i+1)*100+i,80+i+4);
    check(gna[4]=400,88);
    clearrec(r);
    check(swap1(r)=3,89);
    check((r.a=1) and (r.b=2) and (r.c=3) and (r.d=-1),90);
    for i:=0 to 9 do
      b[i]:=i;
    check(swap2(@b[0],3)=15,91);
    check((b[3]=15) and (b[2]=2) and (b[4]=4) and (b[5]=5),92);
    for i:=0 to 9 do
      b[i]:=i+10;
    swap3(@b[0],2);
    check((b[0]=16) and (b[1]=11) and (b[6]=11) and (b[7]=17),94);
    l1.next:=@l2;
    l1.b:=1;
    l1.c:=2;
    l2.next:=nil;
    l2.b:=3;
    l2.c:=4;
    swap4(@l1);
    check((l1.next=@l2) and (l1.b=3) and (l1.c=2),95);
    check((l2.next=nil) and (l2.b=3) and (l2.c=2),96);
    swap5(100,7);
    check((ga[0]=93) and (ga[1]=100) and (ga[2]=93 xor 100),97);
    b[0]:=-5;
    swap6(@b[0]);
    check((b[0]=-5) and (b[1]=25) and (b[2]=-5) and (b[3]=13),98);
  end;

var
  gq: qword;

procedure addtogq(a,b: qword); noinline;
  begin
    gq:=gq+a+b;
  end;

{ the zero extended value is used by both operands of the addition, so it must
  not be folded into only one of them }
function doubleext(a: longword): qword; noinline;
  var
    q: qword;
  begin
    addtogq(1,2);
    q:=a;
    addtogq(q+q,q-q);
    result:=qword(a)+qword(a)+gq;
  end;

{ the subtrahend is a constant loaded by a mov and not a zero extended register }
{$push}
{$optimization noconstprop}
function subconst: boolean; noinline;
  var
    a,b: longword;
  begin
    a:=$80000000;
    b:=$7fffffff;
    result:=a-b=1;
  end;
{$pop}

procedure testextensions;
  begin
    gq:=0;
    check(doubleext(4)=19,93);
    check(gq=11,94);
    check(subconst,95);
  end;

begin
  teststores;
  testforwarding;
  testfolding;
  testshifts;
  testextensions;
  writeln('ok');
end.
