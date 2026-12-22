{ %TARGET=linux }
{ %CPU=riscv32,riscv64,aarch64 }
{ an exception made from a signal has an address inside the routine that faulted,
  and its stack walk reaches a routine further out }
program tsigexceptaddr;

{$mode objfpc}{$h+}

uses
  SysUtils;

var
  Sink: LongInt;


procedure Fault(p: PLongInt); noinline;
begin
  p^:=1;
  Inc(Sink);
end;


procedure FaultEnd; noinline;
begin
end;


procedure Middle(p: PLongInt); noinline;
begin
  Fault(p);
  Inc(Sink);
end;


procedure Outer(p: PLongInt); noinline;
begin
  Middle(p);
  Inc(Sink);
end;


procedure OuterEnd; noinline;
begin
end;


function Within(p, aLow, aHigh: CodePointer): Boolean;
begin
  Result:=(PtrUInt(p)>=PtrUInt(aLow)) and (PtrUInt(p)<PtrUInt(aHigh));
end;


var
  i, lErrors: LongInt;
  lFound: Boolean;
begin
  lErrors:=0;
  try
    Outer(nil);
    WriteLn('no exception');
    Halt(1);
  except
    on e: EAccessViolation do
      begin
        if not Within(ExceptAddr,@Fault,@FaultEnd) then
          begin
            WriteLn('address ',HexStr(ExceptAddr),' is not in ',HexStr(@Fault),'..',HexStr(@FaultEnd));
            lErrors:=lErrors or 2;
          end;
        lFound:=False;
        for i:=0 to ExceptFrameCount-1 do
          if Within(ExceptFrames[i],@Outer,@OuterEnd) then
            lFound:=True;
        if not lFound then
          begin
            WriteLn('the stack walk of ',ExceptFrameCount,' frames does not name the outer routine');
            lErrors:=lErrors or 4;
          end;
      end;
  end;
  if lErrors<>0 then
    Halt(lErrors);
  WriteLn('ok');
end.
