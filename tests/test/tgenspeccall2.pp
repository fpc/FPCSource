{ %skipcpu=jvm }
{ a function reference specialized where cdecl is the default keeps the
  calling convention of its declaration }
program tgenspeccall2;

{$mode objfpc}
{$modeswitch functionreferences}
{$calling cdecl}

uses
  ugenspeccall2;

type
  { specialized here first; TRefImpl's specialization below reuses it }
  TIntRef = specialize TRef<LongInt>;
  TIntRefImpl = specialize TRefImpl<LongInt>;
  { declared with a calling-convention switch before its hint directive }
  TIntTailRef = specialize TTailRef<LongInt>;
  TIntTailRefImpl = specialize TTailRefImpl<LongInt>;

var
  r: TIntRef;
  tr: TIntTailRef;
begin
  r:=TIntRefImpl.Create;
  r([1,2,3],4);
  if Stored<>3004 then
    halt(1);
  r:=nil;
  tr:=TIntTailRefImpl.Create;
  tr([1,2],5);
  if Stored<>20005 then
    halt(2);
  tr:=nil;
end.
