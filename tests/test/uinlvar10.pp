{ inline routines with inline variables and constants, inlined from the ppu by tinlvar10 }
unit uinlvar10;

{$mode objfpc}{$H+}
{$modeswitch inlinevars}
{$modeswitch advancedrecords}

interface

type
  { counts the calls of its management operators }
  TCounted = record
    Value: longint;
    class operator Initialize(var r: TCounted);
    class operator Finalize(var r: TCounted);
  end;

  TNamed = object
    Name: ansistring;
  end;

var
  Initialized, Finalized: longint;

function Sum(a: longint): longint; inline;
function Scale(a: longint): longint; inline;
function CountedRecord(a: longint): longint; inline;
function CountedArray(a: longint): longint; inline;
function Names(const a: ansistring): longint; inline;
function Checked(a: longint): longint; inline;

implementation

class operator TCounted.Initialize(var r: TCounted);
begin
  r.Value := 100;
  inc(Initialized);
end;

class operator TCounted.Finalize(var r: TCounted);
begin
  inc(Finalized);
end;

function Sum(a: longint): longint; inline;
begin
  begin
    var x := a + 1;
    result := x;
  end;
  begin
    { sibling blocks declare the same name with another type }
    var x: int64 := result;
    result := result + longint(x) * 2;
  end;
  begin
    var x: byte := 3;
    result := result + x;
  end;
end;

function Scale(a: longint): longint; inline;
begin
  const k = a * 2;
  const m: longint = 5;
  { no storage }
  const z = 7;
  result := k + m + z - 7;
end;

{ the variable is initialized and finalized by its block, once for each pass of the loop }
function CountedRecord(a: longint): longint; inline;
begin
  result := 0;
  while a > 0 do
    begin
      var r: TCounted;
      result := result + r.Value + a;
      r.Value := 0;
      dec(a);
    end;
end;

function CountedArray(a: longint): longint; inline;
begin
  var r: array[0..2] of TCounted;
  r[1].Value := a;
  result := r[0].Value + r[1].Value + r[2].Value;
end;

function Names(const a: ansistring): longint; inline;
begin
  var o: TNamed;
  o.Name := a + 'x';
  var s: array[0..1] of ansistring;
  s[1] := o.Name + a;
  result := length(o.Name) * 10 + length(s[0]) + length(s[1]);
end;

{$push}{$q+}
function Checked(a: longint): longint; inline;
begin
  var x := a + 1;
  var y := -x * 2;
  result := y;
end;
{$pop}

end.
