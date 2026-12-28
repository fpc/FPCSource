{ %OPT=-O2 }
{ -O2 is needed to get the frame pointer of the parent optimized away if a nested
  routine does not use it }
{$mode objfpc}

function test: longint;

  function func(aa: integer): integer;

    function func_nested(b: integer): integer;
    begin
      if b < 10 then
        Result:=func_nested(b+1)
      else
        Result:=b;
      Inc(Result, aa);
    end;

  begin
    Result:=func_nested(0);
  end;

begin
  result:=func(10);
end;

function test2: longint;
var
  i: integer;

  function func(aa: integer): integer;

    function func_nested(b: integer): integer;
    begin
      if b < 10 then
        Result:=func(b+1)
      else
        Result:=b;
    end;

  begin
    Result:=func_nested(aa);
    Inc(Result, i);
  end;

begin
  i:=100;
  result:=func(0);
end;

{ On several CPUs a function result is returned in the register which belongs to
  the frame pointer parameter. The large array puts the variables and temporary
  locations of the caller out of reach of a simple store, so storing the result
  needs another register }
const
{$if defined(cpui8086) or defined(cpuz80) or defined(embedded) or defined(freertos)}
  { small stack }
  padsize = 1000;
{$else}
  padsize = 40000;
{$endif}

type
  trec3 = packed record b: array[0..2] of byte; end;
  trec4 = packed record b: array[0..3] of byte; end;
  trec5 = packed record b: array[0..4] of byte; end;
  trec6 = packed record b: array[0..5] of byte; end;
  trec7 = packed record b: array[0..6] of byte; end;
  trec8 = packed record b: array[0..7] of byte; end;
  trec12 = packed record b: array[0..11] of byte; end;
  trec16 = packed record b: array[0..15] of byte; end;

  tobj = object
    procedure test;
  end;

var
  failed: boolean = false;
  bytes: array[0..15] of byte = (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16);

procedure check(const buf: array of byte; first, nr: longint); noinline;
  var
    i: longint;
  begin
    for i:=0 to high(buf) do
      if buf[i]<>first+i then
        begin
          writeln('check ',nr,', byte ',i,': ',buf[i]);
          failed:=true;
          exit;
        end;
  end;

procedure fill(var buf: array of byte); noinline;
  begin
    fillchar(buf,sizeof(buf),$a5);
  end;

procedure test3;
  var
    pad: array[1..padsize] of byte;
    r3: trec3;
    r4: trec4;
    r5: trec5;
    r6: trec6;
    r7: trec7;
    r8: trec8;
    r12: trec12;
    r16: trec16;

  function get3: trec3; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get4: trec4; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get5: trec5; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get6: trec6; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get7: trec7; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get8: trec8; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get12: trec12; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  function get16: trec16; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  { with parameters of its own }
  function getpara(first: longint): trec6; noinline;
    var
      i: longint;
    begin
      for i:=0 to high(result.b) do
        result.b[i]:=first+i;
    end;

  { this one uses its parent, so the frame pointer is passed }
  function getfromparent: trec3; noinline;
    begin
      result:=r3;
    end;

  begin
    fill(pad);
    r3:=get3;
    check(r3.b,1,1);
    r4:=get4;
    check(r4.b,1,2);
    r5:=get5;
    check(r5.b,1,3);
    r6:=get6;
    check(r6.b,1,4);
    r7:=get7;
    check(r7.b,1,5);
    r8:=get8;
    check(r8.b,1,6);
    r12:=get12;
    check(r12.b,1,7);
    r16:=get16;
    check(r16.b,1,8);
    { the result stays in a temporary location }
    check(get6.b,1,9);
    r6:=getpara(20);
    check(r6.b,20,10);
    r6:=getpara(getpara(30).b[1]);
    check(r6.b,31,11);
    r3.b[0]:=1;
    r3.b[1]:=2;
    r3.b[2]:=3;
    check(getfromparent.b,1,12);
    fill(pad);
  end;

procedure tobj.test;
  var
    pad: array[1..padsize] of byte;
    r6: trec6;

  function get6: trec6; noinline;
    begin
      move(bytes,result,sizeof(result));
    end;

  begin
    fill(pad);
    r6:=get6;
    check(r6.b,1,13);
    fill(pad);
  end;

var
  o: tobj;

begin
  if test <> 120 then
    halt(1);
  if test2 <> 1110 then
    halt(2);
  test3;
  o.test;
  if failed then
    halt(3);
  writeln('OK');
end.
