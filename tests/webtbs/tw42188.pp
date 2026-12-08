{ %OPT=-gh }

{ TStringBuilder.Insert accepts Index = Length and array inserts stay inside the buffer }

program tw42188;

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


// Insert a string into a builder and check the text or the exception class
procedure TryStr(const aWhat: string; aCap: Integer; const aInit: string; aIndex: Integer; const aIns, aExpected: string);

var
  lB: TStringBuilder;

begin
  lB:=TStringBuilder.Create(aCap);
  try
    lB.Append(aInit);
    try
      lB.Insert(aIndex,aIns);
      Check(aWhat,lB.ToString,aExpected);
    except
      on E: Exception do
        Check(aWhat,E.ClassName,aExpected);
    end;
  finally
    lB.Free;
  end;
end;


// Insert an array of Char into a builder and check the text or the exception class
procedure TryArr(const aWhat: string; aCap: Integer; const aInit: string; aIndex: Integer; const aIns, aExpected: string);

var
  lB: TStringBuilder;
  lA: array of Char;
  i: Integer;

begin
  SetLength(lA,Length(aIns));
  for i:=1 to Length(aIns) do
    lA[i-1]:=aIns[i];
  lB:=TStringBuilder.Create(aCap);
  try
    lB.Append(aInit);
    try
      lB.Insert(aIndex,lA);
      Check(aWhat,lB.ToString,aExpected);
    except
      on E: Exception do
        Check(aWhat,E.ClassName,aExpected);
    end;
  finally
    lB.Free;
  end;
end;


// Insert an array of WideChar into a TUnicodeStringBuilder and check the text
procedure TryUni(const aWhat: string; const aInit: UnicodeString; aIndex: Integer; const aIns: UnicodeString; const aExpected: string);

var
  lB: TUnicodeStringBuilder;
  lA: array of WideChar;
  i: Integer;

begin
  SetLength(lA,Length(aIns));
  for i:=1 to Length(aIns) do
    lA[i-1]:=aIns[i];
  lB:=TUnicodeStringBuilder.Create(4);
  try
    lB.Append(aInit);
    try
      lB.Insert(aIndex,lA);
      Check(aWhat,string(lB.ToString),aExpected);
    except
      on E: Exception do
        Check(aWhat,E.ClassName,aExpected);
    end;
  finally
    lB.Free;
  end;
end;


// Insert an integer into a builder with capacity 4 and check the text
procedure TryInt(const aWhat: string; const aInit: string; aIndex: Integer; aValue: Integer; const aExpected: string);

var
  lB: TStringBuilder;

begin
  lB:=TStringBuilder.Create(4);
  try
    lB.Append(aInit);
    try
      lB.Insert(aIndex,aValue);
      Check(aWhat,lB.ToString,aExpected);
    except
      on E: Exception do
        Check(aWhat,E.ClassName,aExpected);
    end;
  finally
    lB.Free;
  end;
end;


begin
  TryStr('string at end',16,'ab',2,'c','abc');
  TryStr('string into empty builder',16,'',0,'abc','abc');
  TryStr('string in middle',4,'abcd',2,'XY','abXYcd');
  TryStr('string at start, full capacity',4,'abcd',0,'XYZ','XYZabcd');
  TryStr('string at index -1',16,'ab',-1,'c','ERangeError');
  TryStr('string at index Length+1',16,'ab',3,'c','ERangeError');
  TryStr('empty string at end',2,'ab',2,'','ab');
  TryStr('empty string into empty builder',0,'',0,'','');
  TryArr('array at start, capacity 4',4,'ab',0,'xy','xyab');
  TryArr('array at end',4,'ab',2,'xy','abxy');
  TryArr('array in middle',4,'abcd',1,'xyz','axyzbcd');
  TryArr('array into empty builder',16,'',0,'xy','xy');
  TryArr('array at index Length+1',16,'ab',3,'x','ERangeError');
  TryArr('empty array at end',2,'ab',2,'','ab');
  TryUni('unicode array at start','ab',0,'xy','xyab');
  TryUni('unicode array at end','ab',2,'xy','abxy');
  TryInt('integer at end','ab',2,42,'ab42');
  if lFails>0 then
    Halt(1);
  WriteLn('ok');
end.
