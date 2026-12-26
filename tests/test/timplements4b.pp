{ %OPT=-gh }
{$ifdef fpc}
{$mode objfpc}
{$endif fpc}
uses
  {$ifndef fpc}System.{$endif}Classes;

type
  to1 = class(TObject,IInterface)
    fi : TInterfacedObject;
    property i : TInterfacedObject read fi implements IInterface;
  end;

var
  o1 : to1;
  i1,i2 : IInterface;
  d : TInterfacedObject;
begin
  o1:=to1.create;
  o1.fi:=TInterfacedObject.Create;
  writeln('o1 and o1.fi created');
  i1:=o1;
  i1.QueryInterface(IInterface,i2);
  writeln('i2 queried the first time');
  if i2=nil then
    halt(1);
  writeln('setting o1.fi to nil');
  d:=o1.fi;
  o1.fi:=nil;
  o1.free;
  try
    i1.QueryInterface(IInterface,i2);
    if i2=nil then
      halt(1);
  except
    { i1 references the freed o1, so it cannot be released anymore:
      clear it and release the reference to the delegate it holds manually }
    pointer(i1):=nil;
    IInterface(d)._Release;
    writeln('ok');
    halt(0);
  end;
  halt(1)
end.

