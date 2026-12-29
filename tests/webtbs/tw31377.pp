{ %TARGET=linux,win32,win64 }
{ %OPT=-gl -O- }
{ Line info of the first instructions of routines which follow a routine with an exception frame }
program tw31377;

{$mode objfpc}{$H+}

var
  gValue, gErrors: Integer;

const
  Line1 = {$I %LINENUM%};

procedure Proc1;

begin
  try
    Inc(gValue);
  except
    gValue:=0;
  end;
end;

const
  Line2 = {$I %LINENUM%};

procedure Proc2;

begin
  try
    Inc(gValue);
    Inc(gValue);
  except
    gValue:=0;
  end;
end;

const
  Line3 = {$I %LINENUM%};

procedure Proc3;

begin
  try
    Inc(gValue);
    Inc(gValue);
    Inc(gValue);
  except
    gValue:=0;
  end;
end;

const
  Line4 = {$I %LINENUM%};

procedure Proc4;

begin
  try
    Inc(gValue);
    Inc(gValue);
    Inc(gValue);
    Inc(gValue);
  except
    gValue:=0;
  end;
end;

const
  Line5 = {$I %LINENUM%};

procedure Proc5;

begin
  try
    Inc(gValue);
    Inc(gValue);
    Inc(gValue);
    Inc(gValue);
    Inc(gValue);
  except
    gValue:=0;
  end;
end;

const
  Line6 = {$I %LINENUM%};


procedure Check(const aName: string; aAddr: CodePointer; aFirst, aLast: Integer);

const
  Offsets: array[0..1] of Integer = (1,8);

var
  lFunc, lSource: ShortString;
  lLine: LongInt;
  i: Integer;

begin
  for i:=Low(Offsets) to High(Offsets) do
    begin
    lLine:=-1;
    if not GetLineInfo(CodePtrUInt(aAddr)+Offsets[i],lFunc,lSource,lLine) or
       (lLine<=aFirst) or (lLine>=aLast) then
      begin
      Writeln(aName,'+',Offsets[i],': line ',lLine,', expected between ',aFirst,' and ',aLast);
      Inc(gErrors);
      end;
    end;
end;


begin
  Proc1;
  Proc2;
  Proc3;
  Proc4;
  Proc5;
  if gValue<>15 then
    begin
    Writeln('Value ',gValue,', expected 15');
    Inc(gErrors);
    end;
  Check('Proc1',@Proc1,Line1,Line2);
  Check('Proc2',@Proc2,Line2,Line3);
  Check('Proc3',@Proc3,Line3,Line4);
  Check('Proc4',@Proc4,Line4,Line5);
  Check('Proc5',@Proc5,Line5,Line6);
  Halt(gErrors);
end.
