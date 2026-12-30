{ inline variables of an anonymous record type }
program tinlvar52;

{$mode objfpc}
{$H+}
{$modeswitch inlinevars}

procedure Check(aGot, aWant, aCode: LongInt);
begin
  if aGot <> aWant then
    begin
      Writeln('check ', aCode, ': ', aGot, ', expected ', aWant);
      Halt(aCode);
    end;
end;

{ every call has a record of its own }
procedure Recursive(aDepth: LongInt);
begin
  var p: record x, y: LongInt; end;
  p.x := aDepth;
  p.y := aDepth + 10;
  if aDepth > 0 then
    Recursive(aDepth - 1);
  Check(p.x, aDepth, 1);
  Check(p.y, aDepth + 10, 2);
  Check(SizeOf(p), 2 * SizeOf(LongInt), 3);
end;

{ two names of one declaration have the same type; the record has a managed field }
procedure Managed;
begin
  begin
    var q, r: record
      s: string;
      n: LongInt;
    end;
    Check(Length(q.s), 0, 4);
    q.s := 'a';
    q.s := q.s + 'b';
    q.n := 7;
    r := q;
    q.s := 'other';
    Check(Ord(r.s = 'ab'), 1, 5);
    Check(r.n, 7, 6);
  end;
end;

procedure VariantPart;
begin
  var v: packed record
    case Boolean of
      True: (w: Word);
      False: (b: array[0..1] of Byte);
  end;
  v.w := $0101;
  Check(v.b[0], 1, 7);
  Check(v.b[1], 1, 8);
  Check(SizeOf(v), 2, 9);
end;

procedure WithStatement;
begin
  var p: record x, y: LongInt; end;
  with p do
    begin
      x := 3;
      y := 4;
    end;
  Check(p.x, 3, 10);
  Check(p.y, 4, 11);
end;

begin
  Recursive(2);
  Managed;
  VariantPart;
  WithStatement;
  var g: record x, y: LongInt; end;
  g.x := 1;
  g.y := 2;
  Check(g.x + g.y, 3, 12);
end.
