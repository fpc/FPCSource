{ %opt=-O- -gw3 }
{ %target=linux,win32,win64 }
{ %cpu=i386,x86_64}
{ //=aarch64 }

{ $define DWARF_LINE_VERBOSE}

program tdwarflineinfo;
{$mode objfpc}{$H+}

uses
  dwarfinforeader, dwarflinereader, udwarfhelper, udwarflinehelper, SysUtils;

const
  PROG_NAME='tdwarflineinfo.pp';

type
  TTestEnumerator = class
  private
    FCur: integer;
  public
    function MoveNext: Boolean;
    property Current: Integer read FCur;
  end;

  TTestFoo = class
    constructor FooCreate;
    constructor FooCreate1;
    constructor FooCreate2;
    function GetEnumerator: TTestEnumerator;
  end;

var
  Dummy1: integer;
  Foo: TTestFoo;

(*
 * TestSimple: Simple procedure, no try, no managed types
 *)
const S_TestSimple = {$I %LINENUM%} + 2; // the begin line
Procedure TestSimple;
begin
  inc(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_TestSimple = {$I %LINENUM%} - 1;


(*
 * TestSimpleOpt: Simple procedure, no try, no managed types // no frame
 *)
{$PUSH}{$Optimization FORCENOSTACKFRAME}
const S_TestSimpleOpt = {$I %LINENUM%} + 2; // the begin line
Procedure TestSimpleOpt;
begin
  inc(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_TestSimpleOpt = {$I %LINENUM%} - 1;
{$Optimization FORCENOSTACKFRAME-}{$POP}


(*
 * TestImplicitString: managed types, implicit try/finally
 *)
const S_TestImplicitString = {$I %LINENUM%} + 4; // the begin line
Procedure TestImplicitString;
var
  s: string;
begin
  inc(Dummy1);
  s := IntToHex(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1, length(s));
end;
const E_TestImplicitString = {$I %LINENUM%} - 1;


(*
 * TestImplicitString: managed types, BUT NO implicit try/finally
 *)
{$PUSH}{$ImplicitExceptions off}
const S_TestImplicitStringOFF = {$I %LINENUM%} + 4; // the begin line
Procedure TestImplicitStringOFF;
var
  s: string;
begin
  inc(Dummy1);
  s := IntToHex(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1, length(s));
end;
const E_TestImplicitStringOFF = {$I %LINENUM%} - 1;
{$ImplicitExceptions on}{$POP}


(*
 * TestImplicitEnum: managed types, implicit for enumerator
 *)
const S_TestImplicitEnum = {$I %LINENUM%} + 4; // the begin line
Procedure TestImplicitEnum;
var
  x: integer;
begin
  inc(Dummy1);
  for x in Foo do inc(Dummy1, x); // keep in one line, or the "for" will create a backward line
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_TestImplicitEnum = {$I %LINENUM%} - 1;


(*
 * TestTryFin: try finally
 *)
const S_TestTryFin = {$I %LINENUM%} + 2; // the begin line
Procedure TestTryFin;
begin
  inc(Dummy1);
  try
    inc(Dummy1);
    if Dummy1 > 1 then
      inc(Dummy1);
    if Dummy1 > 1 then
      exit;
    inc(Dummy1);
  finally                 // S_TestTryFin_BLOCK
    inc(Dummy1);
    if Dummy1 > 1 then
      inc(Dummy1);
    inc(Dummy1);
  end;                    // E_TestTryFin_BLOCK
  inc(Dummy1);
end;
const E_TestTryFin = {$I %LINENUM%} - 1;
const S_TestTryFin_BLOCK = E_TestTryFin - 7;
const E_TestTryFin_BLOCK = E_TestTryFin - 2;


(*
 * TestTryFinLoop: try finally with loop control
 *)
const S_TestTryFinLoop = {$I %LINENUM%} + 2; // the begin line
Procedure TestTryFinLoop;
begin
  repeat inc(Dummy1);
    inc(Dummy1);
    try
      inc(Dummy1);
      if Dummy1 > 3 then
        continue;
      if Dummy1 > 7 then
        exit;
      inc(Dummy1);
    finally                 // S_TestTryFinLoop_BLOCK
      inc(Dummy1);
      if Dummy1 > 1 then
        inc(Dummy1);
      inc(Dummy1);
    end;                    // E_TestTryFinLoop_BLOCK
    inc(Dummy1);
  until Dummy1 > 9;
  inc(Dummy1);
end;
const E_TestTryFinLoop = {$I %LINENUM%} - 1;
const S_TestTryFinLoop_BLOCK = E_TestTryFinLoop - 9;
const E_TestTryFinLoop_BLOCK = E_TestTryFinLoop - 4;


(*
 * TestTryExcept: try except
 *)
const S_TestTryExcept = {$I %LINENUM%} + 2; // the begin line
Procedure TestTryExcept;
begin
  inc(Dummy1);
  try
    inc(Dummy1);
    if Dummy1 > 1 then
      inc(Dummy1);
    if Dummy1 > 1 then
      exit;
    inc(Dummy1);
  except                  // S_TestTryExcept_BLOCK
    inc(Dummy1);
    if Dummy1 > 1 then
      inc(Dummy1);
    inc(Dummy1);
  end;                    // E_TestTryExcept_BLOCK
  inc(Dummy1);
end;
const E_TestTryExcept = {$I %LINENUM%} - 1;
const S_TestTryExcept_BLOCK = E_TestTryExcept - 7;
const E_TestTryExcept_BLOCK = E_TestTryExcept - 2;


(*
 * TestTryExcept: try except with loop control
 *)
const S_TestTryExceptLoop = {$I %LINENUM%} + 2; // the begin line
Procedure TestTryExceptLoop;
begin
  repeat inc(Dummy1);
    inc(Dummy1);
    try
      inc(Dummy1);
      if Dummy1 > 1 then
        continue;
      if Dummy1 > 1 then
        exit;
      inc(Dummy1);
    except                  // S_TestTryExceptLoop_BLOCK
      inc(Dummy1);
      if Dummy1 > 1 then
        inc(Dummy1);
      inc(Dummy1);
    end;                    // E_TestTryExceptLoop_BLOCK
    inc(Dummy1);
  until Dummy1 > 9;
  inc(Dummy1);
end;
const E_TestTryExceptLoop = {$I %LINENUM%} - 1;
const S_TestTryExceptLoop_BLOCK = E_TestTryExceptLoop - 9;
const E_TestTryExceptLoop_BLOCK = E_TestTryExceptLoop - 4;

type
  E1 = class(Exception) end;
  E2 = class(Exception) end;

(*
 * TestTryExceptOn: try except
 *)
const S_TestTryExceptOn = {$I %LINENUM%} + 2; // the begin line
Procedure TestTryExceptOn;
begin
  inc(Dummy1);
  try
    inc(Dummy1);
    if Dummy1 > 1 then
      inc(Dummy1);
    if Dummy1 > 1 then
      exit;
    inc(Dummy1);
  except                  // S_TestTryExceptOn_BLOCK
    on E: E1 do begin inc(Dummy1);
      inc(Dummy1);
      if Dummy1 > 1 then
        inc(Dummy1);
      inc(Dummy1);
    end;
    on E: E2 do begin inc(Dummy1);
      inc(Dummy1);
      if Dummy1 > 1 then
        inc(Dummy1);
      inc(Dummy1);
    end;
    else begin inc(Dummy1);
      inc(Dummy1);
    end;
  end;                  // E_TestTryExceptOn_BLOCK
  inc(Dummy1);
end;
const E_TestTryExceptOn = {$I %LINENUM%} - 1;
const S_TestTryExceptOn_BLOCK = E_TestTryExceptOn - 18;
const E_TestTryExceptOn_BLOCK = E_TestTryExceptOn - 2;
const S_TestTryExceptOn_E1 = S_TestTryExceptOn_BLOCK + 1;
const S_TestTryExceptOn_E2 = S_TestTryExceptOn_BLOCK + 7;


function TTestEnumerator.MoveNext: Boolean;
begin
  inc(FCur);
  Result := FCur < 2;
end;

(*
 * FooCreate: constructor
 *)
const S_FooCreate = {$I %LINENUM%} + 2; // the begin line
constructor TTestFoo.FooCreate;
begin
  inc(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_FooCreate = {$I %LINENUM%} - 1;

const S_FooCreate1 = {$I %LINENUM%} + 3; // the begin line
constructor TTestFoo.FooCreate1;
var s: ansistring;
begin
  inc(Dummy1);
  s := IntToStr(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1, Length(s));
end;
const E_FooCreate1 = {$I %LINENUM%} - 1;

{$PUSH}{$ImplicitExceptions off}
const S_FooCreate2 = {$I %LINENUM%} + 2; // the begin line
constructor TTestFoo.FooCreate2;
begin
  inc(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_FooCreate2 = {$I %LINENUM%} - 1;
{$ImplicitExceptions on}{$POP}


function TTestFoo.GetEnumerator: TTestEnumerator;
begin
  Result := TTestEnumerator.Create;
  Result.FCur := Random(11);
end;


procedure Fail(t: string);
begin
  writeln('ERROR: ',t);
  {$IFDEF DWARF_LINE_VERBOSE}
  exit;
  {$ENDIF}
  halt(1);
end;

var // try except: the try blocks ends on the "end" too. So that is out of order => but ok
  FwrdIgnoreOnceAt, FwrdIgnoreOnceNextS, FwrdIgnoreOnceNextE: Integer;
procedure SetFwrdIgnoreOnceNext(l, n, n2: integer);
begin
  FwrdIgnoreOnceAt   := l;
  FwrdIgnoreOnceNextS := n;
  FwrdIgnoreOnceNextE := n2;
end;
procedure ClearFwrdIgnoreOnceNext;
begin
  FwrdIgnoreOnceAt   := -1;
  FwrdIgnoreOnceNextS := -1;
  FwrdIgnoreOnceNextE := -1;
end;
procedure CheckNoBackwardLines(AName: String; ALines: TLineNumArray);
var
  i,l: integer;
begin
  if Length(ALines) = 0 then exit;
  l := ALines[0];
  for i := 1 to high(ALines) do begin
    if ALines[i] = 0 then
      continue;
    if (i < High(ALines)) and (FwrdIgnoreOnceAt > 0) and
       (ALines[i] = FwrdIgnoreOnceAt) and
       (ALines[i+1] >= FwrdIgnoreOnceNextS) and (ALines[i+1] <= FwrdIgnoreOnceNextE)
    then begin
      if FwrdIgnoreOnceNextS > 0 then // only ignore once
        FwrdIgnoreOnceAt := -1;
      continue;
    end;
    if l > ALines[i] then
      Fail('all lines where incremental for '+AName);
    l := ALines[i];
  end;
end;

procedure CheckLinesBetween(AName: String; ALines: TLineNumArray; AStart, AnEnd: Integer);
var
  i: integer;
begin
  for i := 0 to high(ALines) do begin
    if ((ALines[i] < AStart) or (ALines[i] > AnEnd))
       and (ALines[i] <> 0)
    then
      Fail('Line outside range for '+AName);
  end;
end;

procedure CheckHasLine(AName: String; ALines: TLineNumArray; AExpLine: Integer);
var
  i: integer;
begin
  for i := 0 to high(ALines) do
    if (ALines[i] = AExpLine) then
      exit;
  Fail('Line missing for '+AName);
end;

function Check(AName: string; AFwrdOnly: boolean; AStart, AnEnd: Integer): TLineNumArray;
{$IFDEF DWARF_LINE_VERBOSE}
var
  i: integer;
{$ENDIF}
begin
  result := GetLinesForProc(AName);
  {$IFDEF DWARF_LINE_VERBOSE}
  write('Lines for ', AName, '(Exp: ',AStart,'..',AnEnd,'): ');
  for i:= 0 to high(result) do write(result[i],', ');
  writeln;
  {$ENDIF}
  if AFwrdOnly then
    CheckNoBackwardLines(AName, result);
  if AStart > 0 then
    CheckLinesBetween(AName, result, AStart, AnEnd);
end;

function Check(AName: string; AFwrdOnly: boolean; AStart, AnEnd: Integer; AExpLineOffss: Array of integer): TLineNumArray;
var
  i: integer;
begin
  result := Check(AName, AFwrdOnly, AStart, AnEnd);
  for i:= 0 to high(AExpLineOffss) do
    if AExpLineOffss[i] >= 0 then
      CheckHasLine(AName, result, AStart + AExpLineOffss[i])
    else
      CheckHasLine(AName, result, AnEnd + AExpLineOffss[i]);
end;

var
  nd: TDwarfTag;
  s: string;
  l: TLineNumArray;
  fincnt: integer;
begin
  if random(9) > 20 then begin
    // force into exe
    TestSimple;
    TestSimpleOpt;
    TestImplicitString;
    TestImplicitStringOFF;
    TestImplicitEnum;
    TestTryFin;
    TestTryFinLoop;
    TestTryExcept;
    TestTryExceptLoop;
    TestTryExceptOn;
    TTestFoo.FooCreate;
    TTestFoo.FooCreate1;
    TTestFoo.FooCreate2;
  end;
  ClearFwrdIgnoreOnceNext;
  PrepareForUnit(PROG_NAME);
  Check('TestSimple',           True,  S_TestSimple,         E_TestSimple,         [1, 2, -1]);
  Check('TestSimpleOpt',        True,  S_TestSimpleOpt,      E_TestSimpleOpt,      [1, 2, -1]);
  Check('TestImplicitString',   True,  S_TestImplicitString, E_TestImplicitString, [1, 2, -1]);
  Check('TestImplicitStringOFF',True,  S_TestImplicitStringOFF, E_TestImplicitStringOFF, [1, 2, -1]);
  Check('TestImplicitEnum',     True,  S_TestImplicitEnum,   E_TestImplicitEnum,   [1, 2, -1]);

  Check('TestTryFin',           True,  S_TestTryFin,         E_TestTryFin,      [1, 3 {in try}, -1]);
  // the continue/break/exit cause several statements on the END line
  SetFwrdIgnoreOnceNext(E_TestTryFinLoop_BLOCK, 0, 99999);
  Check('TestTryFinLoop',       True,  S_TestTryFinLoop,     E_TestTryFinLoop,  [1, 4 {in try}, -1]);
  ClearFwrdIgnoreOnceNext;

  // At the end of the "try" needs to be a jump over the "except" => that gets the line of the "end"
  SetFwrdIgnoreOnceNext(E_TestTryExcept_BLOCK, S_TestTryExcept_BLOCK, S_TestTryExcept_BLOCK+1);
  Check('TestTryExcept',        True,  S_TestTryExcept,   E_TestTryExcept,   [1, 3 {in try}, -1]);
  ClearFwrdIgnoreOnceNext;
  SetFwrdIgnoreOnceNext(E_TestTryExceptLoop_BLOCK, S_TestTryExceptLoop_BLOCK, S_TestTryExceptLoop_BLOCK+1);
  Check('TestTryExceptLoop',    True,  S_TestTryExceptLoop, E_TestTryExceptLoop,   [1, 4 {in try}, -1]);
  ClearFwrdIgnoreOnceNext;
  SetFwrdIgnoreOnceNext(E_TestTryExceptOn_BLOCK, 0, 99999);
  Check('TestTryExceptOn',      True,  S_TestTryExceptOn, E_TestTryExceptOn, [1, 3 {in try}, -1]);
  ClearFwrdIgnoreOnceNext;

  Check('FooCreate',            True,  S_FooCreate,       E_FooCreate,  [1, -1]);
  Check('FooCreate1',           True,  S_FooCreate1,      E_FooCreate1, [1, -1]);
  Check('FooCreate2',           True,  S_FooCreate2,      E_FooCreate2, [1, -1]);

  l := GetAllLines;
  // check finally code - may be in separate procedure, so search in all lines
  CheckHasLine('TestTryFin - finally A', l, S_TestTryFin_BLOCK + 1); // first code line in finally
  CheckHasLine('TestTryFin - finally B', l, E_TestTryFin_BLOCK - 1); // last code line in finally

  CheckHasLine('TestTryExcept - except A', l, S_TestTryExcept_BLOCK + 1); // first code line in except
  CheckHasLine('TestTryExcept - except B', l, E_TestTryExcept_BLOCK - 1); // last code line in except

  CheckHasLine('TestTryExceptOn - except A', l, S_TestTryExceptOn_E1 + 1); // first code line in except ON
  CheckHasLine('TestTryExceptOn - except A', l, S_TestTryExceptOn_E1 + 2); // 2nd  code line in except ON
  CheckHasLine('TestTryExceptOn - except B', l, S_TestTryExceptOn_E2 + 1); // first code line in except ON
  CheckHasLine('TestTryExceptOn - except B', l, S_TestTryExceptOn_E2 + 2); // 2nd  code line in except ON

  fincnt := 0;
  for nd in RootTag.Descendants do
    if (nd.TagName = 'DW_TAG_subprogram') then begin
     s :=  nd.AttrValue['DW_AT_name'];
     if pos('$fin', s) > 0 then begin
       inc(fincnt);
       l := Check(s, True,  -1, -1);
       if length(l) > 0 then begin
         if (l[0] >= S_TestImplicitString) and (l[0] <= E_TestImplicitString) then
           CheckLinesBetween('TestImplicitString fin', l, E_TestImplicitString, E_TestImplicitString);
         if (l[0] >= S_TestTryFin) and (l[0] <= E_TestTryFin) then begin
           CheckLinesBetween('TestTryFinfin', l, S_TestTryFin_BLOCK, E_TestTryFin_BLOCK);
     end;
    end;

     end;
    end;
  {$IFDEF WIN64}
  if fincnt < 2 then
    Fail('no $fin proc');
  {$ENDIF}
end.

