{ inline variables of array types: a dynamic array inferred from real constants, a static array of
  strings, whose elements are initialized and finalized with their block, and a declared dynamic array
  of strings with an array constructor }
program tinlvar47;

{$mode delphi}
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

function K(const v: Single): ShortString; overload; begin Result := 'Single'; end;
function K(const v: Double): ShortString; overload; begin Result := 'Double'; end;
{$ifdef FPC_HAS_TYPE_EXTENDED}
function K(const v: Extended): ShortString; overload; begin Result := 'Extended'; end;
{$endif}

function Join(const a: array of string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(a) do
    Result := Result + a[I] + ';';
end;

procedure Reals;
begin
  var doubles := [0.0, 1.5];
  Check('reals: length', (Length(doubles) = 2) and (Low(doubles) = 0) and (High(doubles) = 1));
  Check('reals: values', (doubles[0] = 0.0) and (doubles[1] = 1.5));
  { the best real type of the target }
  Check('reals: type', K(doubles[0]) =
    {$ifdef FPC_HAS_TYPE_EXTENDED}'Extended'{$else}'Double'{$endif});
  SetLength(doubles, 3);
  doubles[2] := 2.5;
  Check('reals: dynamic', (Length(doubles) = 3) and (doubles[1] = 1.5) and (doubles[2] = 2.5));
end;

procedure StaticStrings;
var
  S: string;
  I: Integer;
begin
  { a string on the heap, to count its references }
  S := 'foo';
  UniqueString(S);
  Check('static: one reference before', StringRefCount(S) = 1);
  begin
    var arr1: array[1..3] of string;
    Check('static: bounds', (Low(arr1) = 1) and (High(arr1) = 3) and (Length(arr1) = 3));
    Check('static: size', SizeOf(arr1) = 3 * SizeOf(Pointer));
    Check('static: initialized', (arr1[1] = '') and (arr1[2] = '') and (arr1[3] = ''));
    arr1[1] := S;
    arr1[2] := 'bar';
    arr1[3] := S;
    Check('static: values', Join(arr1) = 'foo;bar;foo;');
    Check('static: references', StringRefCount(S) = 3);
  end;
  Check('static: finalized after the block', StringRefCount(S) = 1);
  for I := 1 to 3 do
    begin
      var arr1: array[1..3] of string;
      Check('static: initialized in each iteration', Join(arr1) = ';;;');
      arr1[I] := S;
      Check('static: references in the loop', StringRefCount(S) = 2);
    end;
  Check('static: finalized after the loop', StringRefCount(S) = 1);
end;

{ a routine of its own: the temporary array of the constructor lives until the end of the routine }
procedure DynamicVariables(const S: string);
begin
  var refs: array of string := [S, 'bar', S];
  Check('dynamic: variables', Join(refs) = 'foo;bar;foo;');
end;

procedure DynamicStrings;
var
  S: string;
begin
  var arr2: array of string := ['foo', 'bar', 'baz'];
  Check('dynamic: length', (Length(arr2) = 3) and (Low(arr2) = 0) and (High(arr2) = 2));
  Check('dynamic: values', Join(arr2) = 'foo;bar;baz;');
  SetLength(arr2, 4);
  arr2[3] := 'end';
  Check('dynamic: resized', Join(arr2) = 'foo;bar;baz;end;');
  { the declared type decides, not the elements }
  var mixed: array of string := ['a', 'bob'];
  Check('dynamic: a character and a string', Join(mixed) = 'a;bob;');
  var chars: array of string := ['a', 'b'];
  Check('dynamic: only characters', Join(chars) = 'a;b;');
  chars[0] := 'long';
  Check('dynamic: characters are strings', Join(chars) = 'long;b;');
  S := 'foo';
  UniqueString(S);
  DynamicVariables(S);
  Check('dynamic: finalized', StringRefCount(S) = 1);
end;

begin
  Reals;
  StaticStrings;
  DynamicStrings;
  { the main block's inline variables are static }
  var doubles := [0.0, 1.5];
  Check('main: reals', (Length(doubles) = 2) and (doubles[0] = 0.0) and (doubles[1] = 1.5));
  var arr1: array[1..3] of string;
  Check('main: static initialized', Join(arr1) = ';;;');
  arr1[3] := 'foo';
  Check('main: static', Join(arr1) = ';;foo;');
  var arr2: array of string := ['foo', 'bar', 'baz'];
  Check('main: dynamic', Join(arr2) = 'foo;bar;baz;');
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.
