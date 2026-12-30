{ as tinlvar46, in mode delphiunicode }
program tinlvar46a;

{$mode delphiunicode}
{$modeswitch inlinevars}

var
  Failed: LongInt = 0;

procedure Check(const aRow: ShortString; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('failed: ', aRow);
      Inc(Failed);
    end;
end;

procedure Run;
begin
  var AbcSet := ['a'..'c'];
  Check('a', 'a' in AbcSet);
  Check('b', 'b' in AbcSet);
  Check('c', 'c' in AbcSet);
  Check('before the range', not ('`' in AbcSet));
  Check('after the range', not ('d' in AbcSet));
  Check('equal', AbcSet = ['a', 'b', 'c']);
  Exclude(AbcSet, 'b');
  Check('exclude', ('a' in AbcSet) and not ('b' in AbcSet) and ('c' in AbcSet));
  Include(AbcSet, 'b');
  Check('include', AbcSet = ['a'..'c']);
end;

begin
  Run;
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.
