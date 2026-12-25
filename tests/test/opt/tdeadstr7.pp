{ %OPT=-O3 -Oodeadstore }
{ -Oodeadstore normalizes the node tree first: blocks used as values, e.g.
  inlined functions, are moved in front of the statement using them }
program tdeadstr7;

{$mode objfpc}

type
  tbytes = array of byte;

  tlist = class
    a : array[0..15] of pointer;
    function get(i : longint) : pointer; inline;
    function find(const s : ansistring) : pointer; inline;
    function internalfind(h : longint;const s : ansistring) : pointer;
  end;

var
  cnt : longint;

function tlist.get(i : longint) : pointer;
  begin
    inc(i);
    result:=a[i-1];
    if result=pointer(1) then
      result:=nil;
  end;

function hash(const s : ansistring) : longint; inline;
  var
    i : longint;
  begin
    result:=0;
    for i:=1 to length(s) do
      result:=result*31+ord(s[i]);
  end;

function tlist.internalfind(h : longint;const s : ansistring) : pointer;
  begin
    if (h=hash('abc')) and (s='abc') then
      result:=a[3]
    else
      result:=nil;
  end;

{ an inlined function used in the result of another one, its argument is a
  temp. of the outer one }
function tlist.find(const s : ansistring) : pointer;
  begin
    result:=internalfind(hash(s),s);
  end;

function nxt : longint; inline;
  begin
    inc(cnt);
    if cnt>100 then
      cnt:=0;
    result:=cnt;
  end;

function test_nested(l : tlist;const s : shortstring) : boolean;
  begin
    result:=l.find(s)=pointer(l);
  end;

{ an inlined function in a loop condition }
function test_while(l : tlist) : longint;
  var
    i : longint;
  begin
    i:=0;
    while l.get(i)<>nil do
      inc(i);
    result:=i;
  end;

{ an inlined function in the right operand of a short-circuit and }
function test_and(l : tlist;i : longint) : longint;
  begin
    result:=0;
    if assigned(l) and (l.get(i)<>nil) then
      result:=1;
  end;

{ inlined functions in branches and loop bodies without begin/end }
procedure test_branches(c : boolean;n : longint);
  var
    x : longint;
  begin
    x:=0;
    if c then
      x:=nxt;
    while c do
      x:=nxt;
    case n of
      5: x:=nxt;
    end;
    if c then
      x:=1
    else if n=7 then
      x:=nxt;
    if x<>0 then
      halt(10);
  end;

function add(l : tlist;i : longint) : longint;
  begin
    if assigned(l.a[i]) then
      result:=1
    else
      result:=0;
  end;

{ a loop body ending with a call whose result is ignored }
function test_continue(l : tlist) : longint;
  var
    i : longint;
    p : pointer;
  begin
    result:=0;
    i:=0;
    while i<12 do
      begin
        p:=l.get(i);
        inc(i);
        if p=nil then
          continue;
        inc(result);
        add(l,i);
      end;
  end;

{ a range checked array access is a block, it must stay a reference }
{$push}
{$r+}
procedure setlast(var a : array of byte);
  begin
    a[high(a)]:=5;
  end;
{$pop}

{ the result of the inlined function is the temp. of the insertion, the init
  code of the temp. must not be moved out of it; only the compilation is
  tested, the result is wrong also without -Oodeadstore }
function inlmake : tbytes; inline;
  begin
    result:=nil;
    setlength(result,1);
    result[0]:=1;
    insert(result,result,1);
  end;

function test_tempinit : longint;
  var
    b : tbytes;
  begin
    b:=nil;
    insert(inlmake(),b,0);
    result:=length(b);
  end;

var
  l : tlist;
  a : array[0..3] of byte;
begin
  l:=tlist.create;
  l.a[0]:=l;
  l.a[1]:=l;
  l.a[2]:=l;
  l.a[3]:=l;
  if not(test_nested(l,'abc')) then
    halt(1);
  if test_while(l)<>4 then
    halt(2);
  if test_and(l,0)<>1 then
    halt(3);
  if test_and(nil,0)<>0 then
    halt(4);
  cnt:=0;
  test_branches(false,0);
  if cnt<>0 then
    halt(5);
  if test_continue(l)<>4 then
    halt(6);
  fillchar(a,sizeof(a),0);
  setlast(a);
  if a[3]<>5 then
    halt(7);
  test_tempinit;
  l.free;
  writeln('ok');
end.
