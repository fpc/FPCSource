// Creator threads create strings, interleaved: i-th thread creates strings whose indices have residue i modulo CreatorThreads.
// Then they enter a FreeMem(GetMem(10000)) busy loop to provoke cache line bouncing while others attempt to free the strings.

{$mode objfpc} {$longstrings on} {$coperators on} {$modeswitch underscoreisseparator}
uses
{$ifdef unix} cthreads, {$endif}
	System.Diagnostics;
const
	StringCount = 16_000_000;
	CreatorThreads = 2;
	FreerThreads = 2;
var
	creators: array[0 .. CreatorThreads - 1] of TThreadID;
	freers: array[0 .. FreerThreads - 1] of TThreadID;
	iTh, allCreatedCountdown: SizeInt;
	strings: array of string;
	allCreated: pRTLEvent;
	creatorsPleaseDie: boolean;
	time: TStopwatch;

	function CreatorMain(param: pointer): PtrInt;
	var
		i: SizeInt;
	begin
		i := PtrUint(param);
		while i < length(strings) do
		begin
			SetLength(strings[i], (SizeUint(i) div CreatorThreads mod 8 + 1) * 4);
			i += CreatorThreads;
		end;
		if AtomicDecrement(allCreatedCountdown) = 0 then RTLEventSetEvent(allCreated);
		while not creatorsPleaseDie do FreeMem(GetMem(10000));
		result := 0;
	end;

	function FreerMain(param: pointer): PtrInt;
	var
		i: SizeInt;
	begin
		for i := uint64(length(strings)) * PtrUint(param) div FreerThreads
			to uint64(length(strings)) * (PtrUint(param) + 1) div FreerThreads - 1 do
			strings[i] := '';
		result := 0;
	end;

begin
	SetLength(strings, StringCount);
	allCreated := RTLEventCreate;

	time := TStopwatch.StartNew;
	allCreatedCountdown := CreatorThreads;
	for iTh := 0 to CreatorThreads - 1 do
		creators[iTh] := BeginThread(@CreatorMain, pointer(PtrUint(iTh)));
	RTLEventWaitFor(allCreated);
	RTLEventDestroy(allCreated);
	time.Stop;
	writeln(StringCount, ' strings created by ', CreatorThreads, ' threads in ', time.Elapsed.TotalSeconds:0:2, ' s.');

	time := TStopwatch.StartNew;
	for iTh := 1 to FreerThreads - 1 do
		freers[iTh]:= BeginThread(@FreerMain, pointer(PtrUint(iTh)));
	FreerMain(nil);
	for iTh := 1 to FreerThreads - 1 do
	begin
		WaitForThreadTerminate(freers[iTh], 0);
		CloseThread(freers[iTh]);
	end;
	SetLength(strings, 0);
	time.Stop;
	writeln(StringCount, ' strings freed by ', FreerThreads, ' threads in   ', time.Elapsed.TotalSeconds:0:2, ' s.');

	time := TStopwatch.StartNew;
	creatorsPleaseDie := true;
	for iTh := 0 to CreatorThreads - 1 do
	begin
		WaitForThreadTerminate(creators[iTh], 0);
		CloseThread(creators[iTh]);
	end;
	time.Stop;
	writeln('Creators joined in ', StringOfChar(' ', 15 + trunc(ln(StringCount) / ln(10)) + trunc(ln(CreatorThreads) / ln(10)) + trunc(ln(FreerThreads) / ln(10))),
		time.Elapsed.TotalSeconds:0:2, ' s.');
{$ifdef windows} readln; {$endif}
end.