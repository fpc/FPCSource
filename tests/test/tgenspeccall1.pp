{ %skipcpu=jvm }
{ a procedural type specialized from a generic declared in another module
  takes the calling convention its declaration was completed with }
program tgenspeccall1;

{$mode objfpc}

uses
  ugenspeccall1;

type
  TIntCallback = specialize TCallback<LongInt>;
  TIntTailCallback = specialize TTailCallback<LongInt>;
  TIntLateCallback = specialize TLateCallback<LongInt>;

var
  cb: TIntCallback;
  tcb: TIntTailCallback;
  lcb: TIntLateCallback;
begin
  cb:=@Store;
  cb(5);
  if Stored<>5 then
    halt(1);
  tcb:=@StoreDefault;
  tcb(7);
  if Stored<>7 then
    halt(2);
  lcb:=@Store;
  lcb(9);
  if Stored<>9 then
    halt(3);
end.
