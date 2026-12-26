{ %FAIL }
{ %SCANMESSAGES=4001 }

{ "+" copies the raw data of dynamic arrays, so it must not accept arrays with
  different element types }

program tarray25;

{$mode objfpc}
{$modeswitch arrayoperators}

type
  TLongIntArray = array of LongInt;

procedure Show(const aArr: array of Byte);
begin
end;

var
  ints: array of LongInt;
  ints2: TLongIntArray;
  bytes, bytes2: array of Byte;
  doubles: array of Double;
  strs: array of AnsiString;
  objs: array of TObject;
begin
  bytes := bytes + ints;              { @msg=4001 }
  ints := ints + bytes;               { @msg=4001 }
  strs := strs + ints;                { @msg=4001 }
  doubles := doubles + ints;          { @msg=4001 }
  objs := objs + ints;                { @msg=4001 }
  bytes := bytes + ints + bytes2;     { @msg=4001 }
  bytes := bytes + bytes2 + ints;     { @msg=4001 }
  Show(bytes + ints);                 { @msg=4001 }

  { same element type }
  ints := ints + ints2;
  ints2 := ints2 + ints + [1];
  Show(bytes + bytes2);
end.
