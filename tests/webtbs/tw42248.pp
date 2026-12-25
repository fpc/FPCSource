{ arrays of anonymous function references: dynamic, static, nested, in a record
  and in a named array type (issue 42248) }
program tw42248;

{$mode objfpc}
{$modeswitch functionreferences}
{$modeswitch anonymousfunctions}

type
  TFuncArray = array of reference to function: LongInt;
  TRec = record
    Procs: array of reference to procedure(aValue: LongInt);
  end;

var
  gSum: LongInt;

procedure TestLocal;

var
  lArr: array of reference to function(aValue: LongInt): LongInt;
  lStatic: array[0..1] of reference to function: LongInt;
  lNested: array of array of reference to function: LongInt;
  lFuncs: TFuncArray;
  lRec: TRec;
  lBase, i: LongInt;

begin
  lBase:=10;
  SetLength(lArr,2);
  lArr[0]:=function(aValue: LongInt): LongInt begin Result:=aValue+lBase; end;
  lArr[1]:=function(aValue: LongInt): LongInt begin Result:=aValue*lBase; end;
  lBase:=20;
  if lArr[0](1)<>21 then
    Halt(1);
  if lArr[1](2)<>40 then
    Halt(2);
  lStatic[0]:=function: LongInt begin Result:=lBase+1; end;
  lStatic[1]:=function: LongInt begin Result:=lBase+2; end;
  if lStatic[0]()+lStatic[1]()<>43 then
    Halt(3);
  SetLength(lNested,2,3);
  lNested[1,2]:=function: LongInt begin Result:=lBase*3; end;
  if lNested[1,2]()<>60 then
    Halt(4);
  SetLength(lFuncs,3);
  for i:=0 to High(lFuncs) do
    lFuncs[i]:=function: LongInt begin Result:=lBase; end;
  lBase:=5;
  if lFuncs[2]()<>5 then
    Halt(5);
  SetLength(lRec.Procs,1);
  lRec.Procs[0]:=procedure(aValue: LongInt) begin gSum:=gSum+aValue+lBase; end;
  lRec.Procs[0](1);
  if gSum<>6 then
    Halt(6);
end;


var
  gArr: array of reference to procedure;

begin
  SetLength(gArr,1);
  gArr[0]:=procedure begin Inc(gSum,100); end;
  gArr[0]();
  if gSum<>100 then
    Halt(7);
  gSum:=0;
  TestLocal;
  gArr:=nil;
  Writeln('ok');
end.
