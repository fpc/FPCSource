{$mode objfpc}
uses sysutils;

var
  counter: integer;

type
  TPoint3 = record
    x, y, z: longint;
  end;
  TPart = class
    count: longint;
    next: TPart;
  end;

function makepoint(base: longint): TPoint3;
begin
  makepoint.x:=base;
  makepoint.y:=base+1;
  makepoint.z:=base+2;
end;

{ copies its parameter when it is expanded }
procedure addpoint(p: TPoint3); inline;
begin
  inc(p.x,p.z);
  inc(counter,p.x+p.y);
end;

{ flow control statements in try..except must not bypass finally code of outer try..finally }
{ test 1: 'exit' in 'try' block }
procedure test;
 begin
   try
     try
       inc(counter);
       exit;
     except
     end;
   finally
     inc(counter);
   end;
 end;

{ test 2: 'exit' in 'except' block }
procedure test2;
begin
  try
    try
      raise exception.create('catch me');
    except
      inc(counter);
      exit;
    end;
  finally
    inc(counter);
  end;
end;

{ test 3: 'exit' in 'on' statement }
procedure test3;
begin
  try
    try
      raise exception.create('catch me');
    except
      on E: Exception do
      begin
        inc(counter);
        exit;
      end;
    end;
  finally
    inc(counter);
  end;
end;

{ test 4: 'continue' in try..except nested in loop nested in try..finally
           in this case the control stays within protected region
           (Mantis #28584)  }
procedure test4;
var
  i: integer;
begin
  try
    for i:=0 to 2 do
    begin
      try
        inc(counter);
        raise exception.create('catch me');
      except
        continue;
      end;
    end;
  finally
    inc(counter);
  end;
end;

{ test 5: same as above but with 'break' statement instead }
procedure test5;
var
  i: integer;
begin
  try
    for i:=0 to 15 do
    begin
      try
        inc(counter);
        raise exception.create('catch me');
      except
        if i=2 then
          break;
      end;
    end;
    inc(counter);
  finally
    inc(counter);
  end;
end;

{ test 6: a finally block in the handler of an 'on' statement reads the exception,
           also if the statement is in a finally block itself }
procedure test6;
begin
  try
    raise exception.create('one');
  except
    on E: Exception do
      try
        inc(counter);
      finally
        try
          raise exception.create('three');
        except
          on F: Exception do
            try
              inc(counter,10*length(E.message));
            finally
              if length(F.message)=5 then
                inc(counter,60*length(E.message));
            end;
        end;
      end;
  end;
end;

{ test 7: a finally block uses what a 'with' statement of the finally block
           around it holds }
procedure test7;
var
  p: TPart;
begin
  p:=TPart.create;
  p.next:=TPart.create;
  try
    inc(counter);
  finally
    with p.next do
      try
        inc(count,2);
      finally
        inc(count,30);
        inc(counter,count);
      end;
  end;
  p.next.free;
  p.free;
end;

{ test 8: the memory that a finally block needs for itself does not belong to a
           variable of the procedure }
procedure test8;
var
  a,b,c,d: TPoint3;
begin
  a:=makepoint(100);
  b:=makepoint(200);
  c:=makepoint(300);
  d:=makepoint(400);
  addpoint(makepoint(1));
  try
    addpoint(makepoint(2));
  finally
    addpoint(makepoint(3));
    addpoint(makepoint(4));
    addpoint(makepoint(5));
  end;
  counter:=ord(a.x+a.y+a.z=303)+ord(b.x+b.y+b.z=603)+
    ord(c.x+c.y+c.z=903)+ord(d.x+d.y+d.z=1203);
end;

{ test 9: a finally block reads parameters passed on the stack, and variables and
           parameters of the procedures around its own }
procedure test9(a,b,c,d,e,f,g,h,i: longint);
var
  k: longint;

  procedure inner(m: longint);
  begin
    try
      inc(k,m);
    finally
      try
        inc(k,i);
      finally
        inc(counter,k*100+m+h);
      end;
    end;
  end;

begin
  k:=0;
  try
    inner(1);
  finally
    try
      inc(k,h);
    finally
      inc(counter,k+i+a+b+c+d+e+f+g+h+i+a+b+c+d+7);
    end;
  end;
end;

{ test 11: 'continue' and 'break' out of try..finally and try..except in a finally block }
procedure test11;
var
  i: longint;
begin
  try
    inc(counter);
  finally
    for i:=1 to 3 do
      begin
        try
          if i<3 then
            continue;
          break;
        finally
          inc(counter,10);
        end;
        inc(counter,1000);
      end;
    for i:=1 to 3 do
      try
        raise exception.create('catch me');
      except
        inc(counter,100);
        if i=2 then
          break;
      end;
  end;
  { the code behind the finally block still runs }
  inc(counter,10000);
end;

{ test 12: an inlined function with managed temps in a finally block }
procedure test12;
var
  s: ansistring;
begin
  try
    inc(counter);
  finally
    s:=inttostr(counter)+inttostr(counter+1);
  end;
  counter:=length(s);
end;

{$ifdef cpuaarch64}
{ an assembler block may change any register that it names }
procedure test10;
var
  a, b: longint;
begin
  a:=3;
  b:=4;
  inc(counter);
  try
    inc(counter);
  finally
    asm
      mov x19,#0
    end ['x19'];
    inc(a,b);
    b:=a+counter;
    counter:=b;
  end;
  inc(counter,a);
end;
{$endif cpuaarch64}

begin
  counter:=0;
  test;
  if counter<>2 then
    Halt(1);

  counter:=0;
  test2;
  if counter<>2 then
    Halt(2);

  counter:=0;
  test3;
  if counter<>2 then
    Halt(3);

  counter:=0;
  test4;
  if counter<>4 then
    Halt(4);

  counter:=0;
  test5;
  if counter<>5 then
    Halt(5);

  counter:=0;
  test6;
  if counter<>211 then
    Halt(6);

  counter:=0;
  test7;
  if counter<>33 then
    Halt(7);

  counter:=0;
  test8;
  if counter<>4 then
    Halt(8);

  counter:=0;
  test9(1,2,3,4,5,6,7,8,9);
  if counter<>1098 then
    Halt(9);

  counter:=0;
  test11;
  if counter<>10231 then
    Halt(11);

  counter:=0;
  test12;
  if counter<>2 then
    Halt(12);

{$ifdef cpuaarch64}
  counter:=0;
  test10;
  if counter<>16 then
    Halt(10);
{$endif cpuaarch64}
end.
