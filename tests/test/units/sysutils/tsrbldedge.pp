{ %OPT=-gh }

{ TStringBuilder at capacity 0, at full capacity and with empty arguments }

program tsrbldedge;

{$mode objfpc}{$H+}

uses
  SysUtils;

var
  lFails: Integer = 0;

// Compare a result with the expected text and count mismatches
procedure Check(const aWhat, aGot, aExpected: string);

begin
  if aGot=aExpected then
    Exit;
  WriteLn('FAIL ',aWhat,': got "',aGot,'" expected "',aExpected,'"');
  Inc(lFails);
end;


// Builder whose capacity equals the length of aText
function Full(const aText: string): TStringBuilder;

begin
  Result:=TStringBuilder.Create(Length(aText));
  Result.Append(aText);
end;


// Run one case; the result is the builder text or the class of the exception
function Run(aCase: Integer): string;

var
  lB, lB2: TStringBuilder;
  lC: Char;
  lA: array of Char;

begin
  Result:='';
  lB:=nil;
  lB2:=nil;
  try
    try
      case aCase of
        1: begin
           lB:=TStringBuilder.Create(0);
           for lC in lB do
             Result:=Result+lC;
           end;
        2: begin
           lB:=TStringBuilder.Create(0);
           lB2:=TStringBuilder.Create(0);
           Result:=BoolToStr(lB.Equals(lB2),True);
           end;
        3: begin
           lB:=TStringBuilder.Create(16);
           lB.Append('ab');
           Result:=lB[2];
           end;
        4: begin
           lB:=Full('ab');
           SetLength(lA,0);
           lB.Append(lA,0,0);
           Result:=lB.ToString;
           end;
        5: begin
           lB:=Full('ab');
           SetLength(lA,2);
           lA[0]:=#0;
           lA[1]:='x';
           lB.Append(lA);
           Result:=lB.ToString;
           end;
        6: begin
           lB:=TStringBuilder.Create(0);
           lB.Append('abc');
           Result:=lB.ToString;
           end;
        7: begin
           lB:=Full('abc');
           lB.Replace('a','');
           Result:=lB.ToString;
           end;
        8: begin
           lB:=Full('abc');
           lB.Replace('c','');
           Result:=lB.ToString;
           end;
        9: begin
           lB:=Full('abc');
           lB.Replace('c','xy');
           Result:=lB.ToString;
           end;
        10: begin
            lB:=Full('abcd');
            lB.Replace('cd','x');
            Result:=lB.ToString;
            end;
        11: begin
            lB:=Full('aaa');
            lB.Replace('a','b',1,3);
            Result:=lB.ToString;
            end;
        12: begin
            lB:=Full('abc');
            lB.Replace('','x');
            Result:=lB.ToString;
            end;
        13: begin
            lB:=Full('aXbXc');
            lB.Replace('X','');
            Result:=lB.ToString;
            end;
        14: begin
            lB:=Full('ab');
            lB.Replace('a','b',0,2);
            Result:=lB.ToString;
            end;
        15: begin
            lB:=Full('ab');
            lB.Remove(0,2);
            lB.ToString(True);
            lB.Append('xyz');
            Result:=lB.ToString;
            end;
        16: begin
            lB:=Full('ab');
            SetLength(lA,1);
            lA[0]:='x';
            lB.Append(lA,0,-1);
            Result:=lB.ToString;
            end;
      end;
    except
      on E: Exception do
        Result:=E.ClassName;
    end;
  finally
    lB.Free;
    lB2.Free;
  end;
end;


begin
  Check('enumerate builder with capacity 0',Run(1),'');
  Check('equals with capacity 0',Run(2),'True');
  Check('Chars[Length]',Run(3),'ERangeError');
  Check('append empty array at full capacity',Run(4),'ab');
  Check('append array starting with #0',Run(5),'ab');
  Check('append to builder with capacity 0',Run(6),'abc');
  Check('replace at start by empty string',Run(7),'bc');
  Check('replace at end by empty string',Run(8),'ab');
  Check('replace at end, growing',Run(9),'abxy');
  Check('replace at end, shrinking, full capacity',Run(10),'abx');
  Check('replace char past Length',Run(11),'ERangeError');
  Check('replace empty old value',Run(12),'EArgumentException');
  Check('replace every match by empty string',Run(13),'abc');
  Check('replace char in whole text',Run(14),'bb');
  Check('append after shrinking capacity to 0',Run(15),'xyz');
  Check('append array with negative count',Run(16),'ERangeError');
  if lFails>0 then
    Halt(1);
  WriteLn('ok');
end.
