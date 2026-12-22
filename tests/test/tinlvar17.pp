{ inline variables: a list of attributes before the names of an inline variable is
  for each of them, as in a var section. An [Unsafe] interface inline variable is not
  counted and not released at the end of its block, also when the declaration runs
  again or an exception leaves the block; a [Weak] one is not counted and reads nil
  once its object is destroyed. }
program tinlvar17;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch prefixedattributes}

uses
  SysUtils;

type
  IPing = interface
    ['{4D3A2B1C-0E9F-4A8B-9C7D-6E5F4A3B2C17}']
    function Refs: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    function Refs: LongInt;
  end;

function TObj.Refs: LongInt;
begin
  Result := RefCount;
end;

procedure Check(aOk: Boolean; aCode: LongInt; const aWhat: string);
begin
  if not aOk then
  begin
    Writeln('failed ', aCode, ': ', aWhat);
    Halt(aCode);
  end;
end;

procedure UnsafeInBlock(const aStrong: IPing);
begin
  begin
    var [Unsafe] lTyped: IPing := aStrong;
    var [Unsafe] lInferred := aStrong;
    Check(aStrong.Refs = 1, 1, 'unsafe inline variables do not count');
    Check((lTyped <> nil) and (lInferred <> nil), 2, 'unsafe inline variables hold the reference');
  end;
  Check(aStrong.Refs = 1, 3, 'unsafe inline variables are not released at the end of the block');
end;

procedure UnsafeTwoNames(const aStrong: IPing);
begin
  var [Unsafe] lOne, lTwo: IPing;
  lOne := aStrong;
  lTwo := aStrong;
  Check(aStrong.Refs = 1, 4, 'one list for two names');
end;

procedure UnsafeInLoop(const aStrong: IPing);
var
  lIdx: LongInt;
begin
  for lIdx := 1 to 3 do
  begin
    var [Unsafe] lLoop: IPing := aStrong;
    Check(lLoop <> nil, 5, 'unsafe inline variable in a loop');
  end;
  Check(aStrong.Refs = 1, 6, 'a declaration run again releases nothing');
end;

procedure UnsafeRaises(const aStrong: IPing);
begin
  var [Unsafe] lLeft: IPing := aStrong;
  if lLeft <> nil then
    raise Exception.Create('leaving');
end;

procedure WeakInBlock;
var
  lStrong: IPing;
begin
  lStrong := TObj.Create;
  var [Weak] lTyped: IPing := lStrong;
  var [Weak] lInferred := lStrong;
  Check(lStrong.Refs = 1, 10, 'weak inline variables do not count');
  lStrong := nil;
  Check((lTyped = nil) and (lInferred = nil), 11, 'weak inline variables read nil');
end;

var
  lStrong: IPing;
begin
  { lStrong is the one counted reference; the parameters are const }
  lStrong := TObj.Create;
  UnsafeInBlock(lStrong);
  UnsafeTwoNames(lStrong);
  UnsafeInLoop(lStrong);
  try
    UnsafeRaises(lStrong);
  except
    on E: Exception do
      ;
  end;
  Check(lStrong.Refs = 1, 7, 'an exception leaving the block released nothing');
  lStrong := nil;
  WeakInBlock;
  Writeln('ok');
end.
