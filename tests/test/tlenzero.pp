{ %opt=-O2 }
{$mode objfpc} {$longstrings on}
var
	somethingFailed: boolean = false;

	procedure Expect(got, expected: boolean; const what: string);
	begin
		if got <> expected then
		begin
			writeln(what, ' is ', got, ', expected ', expected, '.');
			somethingFailed := true;
		end;
	end;

var
	s: string;
	sideeffectOk: boolean;

	function GetS: string; noinline;
	begin
		result := 'a';
		sideeffectOk := true;
	end;

{$ifdef FPC_WINLIKEWIDESTRING}
	function SysAllocStringLen(psz: pointer; len: dword): pointer; stdcall; external 'oleaut32.dll' name 'SysAllocStringLen';

var
	nextCalls: longint = 0;
	firstNext: widestring;

	{ firstNext at the first call, empty at the next ones }
	function Next: widestring; noinline;
	begin
		inc(nextCalls);
		if nextCalls = 1 then result := firstNext else result := '';
	end;

	function NextIsEmpty: boolean; inline;
	begin
		result := Next = '';
	end;

	procedure ExpectOnce(got, expected: boolean; const what: string);
	begin
		Expect(got, expected, what);
		Expect(nextCalls = 1, true, what + ' calls the function once');
		nextCalls := 0;
	end;

var
	ws: widestring;
{$endif}

begin
	s := ''; if random(0) = 1 then s := 'a';
	Expect(length(s) > 0, false, 'length('''') > 0');
	Expect(length(s) <= 0, true, 'length('''') <= 0');
	Expect(length(s) = 0, true, 'length('''') = 0');
	Expect(length(s) <> 0, false, 'length('''') <> 0');
	Expect(0 < length(s), false, '0 < length('''')');
	Expect(0 >= length(s), true, '0 >= length('''')');
	Expect(0 = length(s), true, '0 = length('''')');
	Expect(0 <> length(s), false, '0 <> length('''')');

	if random(0) = 0 then s := 'a';
	Expect(length(s) > 0, true, 'length(''a'') > 0');
	Expect(length(s) <= 0, false, 'length(''a'') <= 0');
	Expect(length(s) = 0, false, 'length(''a'') = 0');
	Expect(length(s) <> 0, true, 'length(''a'') <> 0');
	Expect(0 < length(s), true, '0 < length(''a'')');
	Expect(0 >= length(s), false, '0 >= length(''a'')');
	Expect(0 = length(s), false, '0 = length(''a'')');
	Expect(0 <> length(s), true, '0 <> length(''a'')');

	Expect(length(s) >= 0, true, 'length(''a'') >= 0');
	Expect(0 <= length(s), true, '0 <= length(''a'')');
	Expect(length(s) < 0, false, 'length(''a'') < 0');
	Expect(0 > length(s), false, '0 > length(''a'')');

	Expect(IsConstValue(length(s) > 0), false, 'IsConstValue(length(''a'') > 0)');
	Expect(IsConstValue(length(s) >= 0), true, 'IsConstValue(length(''a'') >= 0)');
	Expect(IsConstValue(length(s) < 0), true, 'IsConstValue(length(''a'') < 0)');
	Expect(IsConstValue(0 < length(s)), false, 'IsConstValue(0 < length(''a''))');
	Expect(IsConstValue(0 <= length(s)), true, 'IsConstValue(0 <= length(''a''))');
	Expect(IsConstValue(0 > length(s)), true, 'IsConstValue(0 > length(''a''))');

	sideeffectOk := false;
	if (Length(GetS) < 0) or not sideeffectOk then
	begin
		writeln('Length(GetS) is either < 0 or, more likely, ignored the side effect of GetS.');
		somethingFailed := true;
	end;

{$ifdef FPC_WINLIKEWIDESTRING}
	ws := '';
	pointer(ws) := SysAllocStringLen(nil, 0);
	Expect(pointer(ws) <> nil, true, 'SysAllocStringLen(nil, 0) <> nil');
	Expect(length(ws) = 0, true, 'length(allocated but empty COM widestring) = 0');
	Expect(ws = '', true, 'allocated but empty COM widestring = ''''');
	Expect(ws <> '', false, 'allocated but empty COM widestring <> ''''');

	firstNext := 'a';
	ExpectOnce(Next = '', false, 'Next = ''''');
	ExpectOnce(Next <> '', true, 'Next <> ''''');
	ExpectOnce('' = Next, false, ''''' = Next');
	ExpectOnce(Next > '', true, 'Next > ''''');
	ExpectOnce(Next <= '', false, 'Next <= ''''');
	ExpectOnce(length(Next) = 0, false, 'length(Next) = 0');
	ExpectOnce(length(Next) <> 0, true, 'length(Next) <> 0');
	ExpectOnce(length(Next) > 0, true, 'length(Next) > 0');
	ExpectOnce(length(Next) <= 0, false, 'length(Next) <= 0');
	ExpectOnce(0 = length(Next), false, '0 = length(Next)');
	ExpectOnce(0 <> length(Next), true, '0 <> length(Next)');
	ExpectOnce(0 < length(Next), true, '0 < length(Next)');
	ExpectOnce(0 >= length(Next), false, '0 >= length(Next)');

	{ inlined twice, so the comparison is copied }
	ExpectOnce(NextIsEmpty, false, 'NextIsEmpty');
	ExpectOnce(not NextIsEmpty, true, 'not NextIsEmpty');

	firstNext := '';
	ExpectOnce(Next = '', true, 'empty Next = ''''');
	ExpectOnce(length(Next) <> 0, false, 'length(empty Next) <> 0');
{$endif}

	if somethingFailed then halt(1);
end.
