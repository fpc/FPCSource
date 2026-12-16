{ %skipcpu=jvm }
{ a generic routine specialized where cdecl is the default keeps the calling
  convention of its declaration }
program tgenspeccall4;

{$mode objfpc}
{$calling cdecl}

uses
  ugenspeccall2;

begin
  specialize Put<LongInt>([1,2],3);
  if Stored<>203 then
    halt(1);
end.
