{ %OPT=-O2 }
{ The nested functions get3 to get16 use nothing of their parent, so the caller
  does not pass its frame pointer. On several CPUs the function result comes
  back in the register that belongs to this parameter.
  The large array puts the variables and temporary locations of the caller out
  of reach of a simple store, so storing the result needs another register }
program tunusedparentfp1;

{$mode objfpc}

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

var
  failed: longint = 0;
  bytes: array[0..15] of byte = (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16);

procedure check(const buf: array of byte; row: longint); noinline;
  var
    i: longint;
  begin
    for i:=0 to high(buf) do
      if buf[i]<>i+1 then
        begin
          writeln('row ',row,', byte ',i,': ',buf[i]);
          inc(failed);
          exit;
        end;
  end;

procedure fill(var buf: array of byte); noinline;
  begin
    fillchar(buf,sizeof(buf),$a5);
  end;

procedure test;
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

  { this one uses its parent, so the frame pointer is passed }
  function getfromparent: trec3; noinline;
    begin
      result:=r3;
    end;

  begin
    fill(pad);
    r3:=get3;
    check(r3.b,1);
    r4:=get4;
    check(r4.b,2);
    r5:=get5;
    check(r5.b,3);
    r6:=get6;
    check(r6.b,4);
    r7:=get7;
    check(r7.b,5);
    r8:=get8;
    check(r8.b,6);
    r12:=get12;
    check(r12.b,7);
    r16:=get16;
    check(r16.b,8);
    { the result stays in a temporary location }
    check(get6.b,9);
    r3.b[0]:=1;
    r3.b[1]:=2;
    r3.b[2]:=3;
    check(getfromparent.b,10);
    fill(pad);
  end;

begin
  test;
  if failed<>0 then
    halt(1);
  writeln('ok');
end.
