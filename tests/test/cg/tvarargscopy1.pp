{ %OPT=-O2 }
{ %NOTE=This test requires a C library }
{ Calls of a C function with variable arguments in conditions that the compiler copies. }
program tvarargscopy1;

{$mode objfpc}

uses
  ctypes;

{$ifdef windows}
const
{$ifdef wince}
  CrtLib = 'coredll.dll';
{$else}
  CrtLib = 'msvcrt.dll';
{$endif}

function c_sprintf(aBuf, aFormat: PAnsiChar): cint; cdecl; varargs; external CrtLib name 'sprintf';
{$else}
{$linklib c}
function c_sprintf(aBuf, aFormat: PAnsiChar): cint; cdecl; varargs; external name 'sprintf';
{$endif}

var
  Failures: LongInt = 0;
  Buf: array[0..63] of AnsiChar;

procedure Check(const aName: ShortString; aGot, aWanted: LongInt; const aText: ShortString);
begin
  if (aGot<>aWanted) or (ShortString(PAnsiChar(@Buf))<>aText) then
    begin
      WriteLn(aName,': got ',aGot,' and ',PAnsiChar(@Buf),', wanted ',aWanted,' and ',aText);
      Inc(Failures);
    end;
end;

function InAnd(aValue: cint): LongInt; noinline;
begin
  Result:=0;
  if (c_sprintf(@Buf,'%d',aValue)<>0) and (aValue=5) then
    Result:=7;
end;

function InOr(aValue: cint): LongInt; noinline;
begin
  Result:=0;
  if (c_sprintf(@Buf,'%d %d',aValue,cint(aValue+1))=0) or (aValue=5) then
    Result:=7;
end;

function WithDouble(const aValue: Double; aOther: cint): LongInt; noinline;
begin
  Result:=0;
  if (c_sprintf(@Buf,'%d %.2f',aOther,aValue)=6) and (aOther=5) then
    Result:=7;
end;

{$ifndef win64}
{ more than there are registers for them. Not on win64: there the compiler stops
  with an internal error at such a call, in a condition or not }
function ManyDoubles(const aValue: Double; aOther: cint): LongInt; noinline;
begin
  Result:=0;
  if (c_sprintf(@Buf,'%d %.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f %d',aOther,aValue,2.0,aValue,4.0,aValue,6.0,aValue,8.0,aValue,aOther)=21) and (aOther=5) then
    Result:=7;
end;
{$endif win64}

function InWhile(aValue: cint): LongInt; noinline;
begin
  Result:=0;
  while (c_sprintf(@Buf,'%d',aValue)=1) and (aValue>3) do
    begin
      Dec(aValue);
      Inc(Result);
    end;
end;

begin
  Check('InAnd 5',InAnd(5),7,'5');
  Check('InAnd 6',InAnd(6),0,'6');
  Check('InOr 5',InOr(5),7,'5 6');
  Check('InOr 6',InOr(6),0,'6 7');
  Check('WithDouble 5',WithDouble(1.25,5),7,'5 1.25');
  Check('WithDouble 6',WithDouble(1.25,6),0,'6 1.25');
{$ifndef win64}
  Check('ManyDoubles 5',ManyDoubles(1.0,5),7,'5 1 2 1 4 1 6 1 8 1 5');
  Check('ManyDoubles 6',ManyDoubles(1.0,6),0,'6 1 2 1 4 1 6 1 8 1 6');
{$endif win64}
  Check('InWhile',InWhile(8),5,'3');
  if Failures<>0 then
    Halt(1);
  WriteLn('ok');
end.
