{ %OPT=-O2 }
{ A call in a condition that the compiler copies: its arguments on the stack are not
  overwritten by the calls that compute the later ones. }
program tcallcopy1;

{$mode objfpc}

var
  Failures: LongInt = 0;
  Seen: ShortString;

procedure Check(const aName: ShortString; aGot, aWanted: LongInt; const aText: ShortString);
begin
  if (aGot<>aWanted) or (Seen<>aText) then
    begin
      WriteLn(aName,': got ',aGot,' and ',Seen,', wanted ',aWanted,' and ',aText);
      Inc(Failures);
    end;
end;

function Inner(a,b,c,d,e,f,g,h,i,j,k: Int64): Int64; noinline;
begin
  Result:=a+i+j+k-297;
end;

function Outer(a,b,c,d,e,f,g,h,i,j,k: Int64): LongInt; noinline;
var
  s1,s2,s3: String[20];
begin
  Str(i,s1);
  Str(j,s2);
  Str(k,s3);
  Seen:=s1+' '+s2+' '+s3;
  Result:=i*100+j*10+k;
end;

function InAnd(x: Int64; d: LongInt): LongInt; noinline;
begin
  Result:=0;
  if (Outer(0,0,0,0,0,0,0,0,Inner(x,0,0,0,0,0,0,0,99,99,99),Inner(x+1,0,0,0,0,0,0,0,99,99,99),Inner(x+2,0,0,0,0,0,0,0,99,99,99))=123) and (d=0) then
    Result:=7;
end;

function InOr(x: Int64; d: LongInt): LongInt; noinline;
begin
  Result:=0;
  if (Outer(0,0,0,0,0,0,0,0,x,Inner(x+1,0,0,0,0,0,0,0,99,99,99),Inner(x+2,0,0,0,0,0,0,0,99,99,99))=123) or (d=1) then
    Result:=7;
end;

function Plain(x: Int64): LongInt; noinline;
begin
  Result:=Outer(0,0,0,0,0,0,0,0,Inner(x,0,0,0,0,0,0,0,99,99,99),Inner(x+1,0,0,0,0,0,0,0,99,99,99),Inner(x+2,0,0,0,0,0,0,0,99,99,99));
end;

begin
  Check('Plain',Plain(1),123,'1 2 3');
  Check('InAnd',InAnd(1,0),7,'1 2 3');
  Check('InAnd, right side false',InAnd(1,1),0,'1 2 3');
  Check('InOr',InOr(1,0),7,'1 2 3');
  if Failures<>0 then
    Halt(1);
  WriteLn('ok');
end.
