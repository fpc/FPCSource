{ arrays of anonymous function references from another unit and in
  specializations (issue 42248) }
program tw42248a;

{$mode objfpc}
{$modeswitch functionreferences}
{$modeswitch anonymousfunctions}

uses
  uw42248a;

type
  TIntHolder = specialize TGenHolder<LongInt>;
  TIntRec = specialize TGenRec<LongInt>;
  TIntArray = specialize TGenArray<LongInt>;

var
  gSum: LongInt;
  lArr: TProcArray;
  lHolder: TIntHolder;
  lRec: TIntRec;
  lGenArr: TIntArray;
  lStrHolder: specialize TGenHolder<String>;

begin
  SetLength(lArr,1);
  lArr[0]:=procedure(aValue: LongInt) begin Inc(gSum,aValue); end;
  lArr[0](3);
  SetLength(gProcs,1);
  gProcs[0]:=lArr[0];
  gProcs[0](4);
  if gSum<>7 then
    Halt(1);
  lHolder:=TIntHolder.Create;
  SetLength(lHolder.Funcs,1);
  lHolder.Funcs[0]:=function: LongInt begin Result:=gSum*2; end;
  if lHolder.Funcs[0]()<>14 then
    Halt(2);
  SetLength(lHolder.Nested,1,2);
  lHolder.Nested[0,1]:=function: LongInt begin Result:=gSum*3; end;
  if lHolder.Nested[0,1]()<>21 then
    Halt(3);
  lHolder.Grid[1,2]:=function: LongInt begin Result:=gSum*4; end;
  if lHolder.Grid[1,2]()<>28 then
    Halt(4);
  lHolder.Free;
  SetLength(lRec.Funcs,1);
  lRec.Funcs[0]:=function(aValue: LongInt): LongInt begin Result:=aValue+gSum; end;
  if lRec.Funcs[0](1)<>8 then
    Halt(5);
  SetLength(lGenArr,1);
  lGenArr[0]:=function: LongInt begin Result:=gSum-1; end;
  if lGenArr[0]()<>6 then
    Halt(6);
  lStrHolder:=specialize TGenHolder<String>.Create;
  SetLength(lStrHolder.Funcs,1);
  lStrHolder.Funcs[0]:=function: String begin Result:='abc'; end;
  if lStrHolder.Funcs[0]()<>'abc' then
    Halt(7);
  lStrHolder.Free;
  Writeln('ok');
end.
