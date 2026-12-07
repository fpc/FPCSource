{ Overflow checks of QWord additions and subtractions of a constant with its
  top bit set: such a constant is a negative tcgint, which a code generator may
  emit as the opposite operation on its negation. The unsigned check must still
  test the operation that was written. }
program tovfconstneg;

{$mode objfpc}
{$Q+}

uses
  sysutils;

var
  failures: longint = 0;

function vq(x: qword): qword;
begin
  result:=x;
end;

procedure check(const name: string; raised: boolean; got, want: qword; wantraise: boolean);
begin
  if wantraise then
    begin
      if not raised then
        begin
          writeln(name, ': no overflow reported, result ', IntToHex(got, 16));
          inc(failures);
        end;
    end
  else if raised then
    begin
      writeln(name, ': overflow reported, expected ', IntToHex(want, 16));
      inc(failures);
    end
  else if got<>want then
    begin
      writeln(name, ': result ', IntToHex(got, 16), ', expected ', IntToHex(want, 16));
      inc(failures);
    end;
end;

function addtop(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + qword($8123456789ABCD01);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addtopleft(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=qword($8123456789ABCD01) + v;
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function subtop(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v - qword($8000000000000001);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addmax(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + high(qword);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function submax(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v - high(qword);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addshifted(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + qword($FFFFFFFFFFFFF000);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addimmedge(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + qword($FFFFFFFFFFFFF001);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addregsmall(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + qword($FFFFFFFFFFFFEFFF);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addshiftedge(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + qword($FFFFFFFFFF001000);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function subshifted(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v - qword($FFFFFFFFFFFFF000);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function sublow(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v - qword($8000000000000000);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

function addlow(v: qword; out r: qword): boolean;
begin
  result:=false;
  r:=0;
  try
    r:=v + qword($8000000000000000);
  except
    on EIntOverflow do
      result:=true;
  end;
end;

var
  q: qword;
  raised: boolean;
begin
  { unsigned, a constant with the top bit set }
  raised:=addtop(vq(1), q);
  check('1 + $8123456789ABCD01', raised, q, qword($8123456789ABCD02), false);
  raised:=addtop(vq($7EDCBA98765432FE), q);
  check('$7EDCBA98765432FE + $8123456789ABCD01', raised, q, high(qword), false);
  raised:=addtop(vq($7EDCBA98765432FF), q);
  check('$7EDCBA98765432FF + $8123456789ABCD01', raised, q, 0, true);
  raised:=addtopleft(vq(1), q);
  check('$8123456789ABCD01 + 1', raised, q, qword($8123456789ABCD02), false);
  raised:=addtopleft(vq($7EDCBA98765432FF), q);
  check('$8123456789ABCD01 + $7EDCBA98765432FF', raised, q, 0, true);
  raised:=subtop(vq(1), q);
  check('1 - $8000000000000001', raised, q, 0, true);
  raised:=subtop(vq(qword($8000000000000001)), q);
  check('$8000000000000001 - $8000000000000001', raised, q, 0, false);
  raised:=subtop(vq(qword($8000000000000000)), q);
  check('$8000000000000000 - $8000000000000001', raised, q, 0, true);
  raised:=subtop(vq(high(qword)), q);
  check('high(qword) - $8000000000000001', raised, q, qword($7FFFFFFFFFFFFFFE), false);
  { unsigned, a constant whose negation fits an immediate }
  raised:=addmax(vq(0), q);
  check('0 + high(qword)', raised, q, high(qword), false);
  raised:=addmax(vq(1), q);
  check('1 + high(qword)', raised, q, 0, true);
  raised:=submax(vq(high(qword)), q);
  check('high(qword) - high(qword)', raised, q, 0, false);
  raised:=submax(vq(qword($FFFFFFFFFFFFFFFE)), q);
  check('$FFFFFFFFFFFFFFFE - high(qword)', raised, q, 0, true);
  raised:=addshifted(vq($FFF), q);
  check('$FFF + $FFFFFFFFFFFFF000', raised, q, high(qword), false);
  raised:=addshifted(vq($1000), q);
  check('$1000 + $FFFFFFFFFFFFF000', raised, q, 0, true);
  raised:=subshifted(vq(qword($FFFFFFFFFFFFF123)), q);
  check('$FFFFFFFFFFFFF123 - $FFFFFFFFFFFFF000', raised, q, $123, false);
  raised:=subshifted(vq(qword($FFFFFFFFFFFFF000)), q);
  check('$FFFFFFFFFFFFF000 - $FFFFFFFFFFFFF000', raised, q, 0, false);
  raised:=subshifted(vq(qword($FFFFFFFFFFFFEFFF)), q);
  check('$FFFFFFFFFFFFEFFF - $FFFFFFFFFFFFF000', raised, q, 0, true);
  { unsigned, at the edges of the immediate forms: negations 4095, 4097 and $FFF000 }
  raised:=addimmedge(vq($FFE), q);
  check('$FFE + $FFFFFFFFFFFFF001', raised, q, high(qword), false);
  raised:=addimmedge(vq($FFF), q);
  check('$FFF + $FFFFFFFFFFFFF001', raised, q, 0, true);
  raised:=addregsmall(vq($1000), q);
  check('$1000 + $FFFFFFFFFFFFEFFF', raised, q, high(qword), false);
  raised:=addregsmall(vq($1001), q);
  check('$1001 + $FFFFFFFFFFFFEFFF', raised, q, 0, true);
  raised:=addshiftedge(vq($FFEFFF), q);
  check('$FFEFFF + $FFFFFFFFFF001000', raised, q, high(qword), false);
  raised:=addshiftedge(vq($FFF000), q);
  check('$FFF000 + $FFFFFFFFFF001000', raised, q, 0, true);
  { unsigned, the constant $8000000000000000 }
  raised:=sublow(vq(high(qword)), q);
  check('high(qword) - $8000000000000000', raised, q, qword($7FFFFFFFFFFFFFFF), false);
  raised:=sublow(vq($7FFFFFFFFFFFFFFF), q);
  check('$7FFFFFFFFFFFFFFF - $8000000000000000', raised, q, 0, true);
  raised:=addlow(vq($7FFFFFFFFFFFFFFF), q);
  check('$7FFFFFFFFFFFFFFF + $8000000000000000', raised, q, high(qword), false);
  raised:=addlow(vq(qword($8000000000000000)), q);
  check('$8000000000000000 + $8000000000000000', raised, q, 0, true);
  if failures<>0 then
    begin
      writeln(failures, ' failure(s)');
      halt(1);
    end;
  writeln('ok');
end.
