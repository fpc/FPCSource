{ A static array of a managed type passed by value to a cdecl routine written in Pascal: the routine works on its own
  copy, sees the caller's elements, and the caller's array and reference counts are unchanged afterwards. The default
  calling convention, with an array of 16 bytes and one larger on 64-bit targets, is the control. }
program tcdeclmanagedarr1;

{$mode objfpc}{$H+}

type
  TStrPair = array[0..1] of AnsiString;
  TStrTriple = array[0..2] of AnsiString;
  TIntfPair = array[0..1] of IInterface;
  TNamed = record
    s: AnsiString;
    n: LongInt;
  end;
  TNamedPair = array[0..1] of TNamed;
  TIntArr = array of LongInt;
  TDynPair = array[0..1] of TIntArr;

  TCounted = class(TInterfacedObject)
  end;

var
  gFailed: Integer = 0;
  gSeen: AnsiString;
  gObj0, gObj1: TCounted;

procedure Check(aOk: Boolean; const aWhat: string);
begin
  if not aOk then
    begin
      WriteLn('FAILED: ', aWhat);
      Inc(gFailed);
    end;
end;

procedure TakeStrs(a: LongInt; p: TStrPair; b: LongInt); cdecl;

  function Second: AnsiString;
  begin
    Result := p[1];
  end;

begin
  gSeen := p[0] + '/' + Second;
  Check((a = 11) and (b = 22), 'cdecl strings: the integers around the array');
  p[0] := 'changed';
end;

procedure TakeStrsDefault(a: LongInt; p: TStrPair; b: LongInt);
begin
  gSeen := p[0] + '/' + p[1];
  Check((a = 11) and (b = 22), 'default strings: the integers around the array');
  p[0] := 'changed';
end;

procedure TakeTriple(p: TStrTriple); cdecl;
begin
  gSeen := p[0] + '/' + p[1] + '/' + p[2];
  p[1] := 'changed';
end;

procedure TakeTripleDefault(p: TStrTriple);
begin
  gSeen := p[0] + '/' + p[1] + '/' + p[2];
  p[1] := 'changed';
end;

procedure TakeIntfs(p: TIntfPair); cdecl;
begin
  Check((p[0] = IInterface(gObj0)) and (p[1] = IInterface(gObj1)), 'cdecl interfaces: the elements seen by the routine');
  p[0] := nil;
end;

procedure TakeNamed(p: TNamedPair); cdecl;
begin
  gSeen := p[0].s + '/' + p[1].s;
  Check((p[0].n = 1) and (p[1].n = 2), 'cdecl records: the integer fields seen by the routine');
  p[0].s := 'changed';
end;

procedure TakeDyn(p: TDynPair); cdecl;
begin
  Check((Length(p[0]) = 3) and (p[0][2] = 30) and (Length(p[1]) = 1), 'cdecl dynamic arrays: the elements seen by the routine');
  p[0] := nil;
end;

var
  lS: TStrPair;
  lT: TStrTriple;
  lI: TIntfPair;
  lN: TNamedPair;
  lD: TDynPair;
  lRef0, lRef1, lRef2, lCount0, lCount1: LongInt;
begin
  lS[0] := 'first';
  UniqueString(lS[0]);
  lS[1] := 'second';
  UniqueString(lS[1]);
  lRef0 := StringRefCount(lS[0]);
  lRef1 := StringRefCount(lS[1]);

  gSeen := '';
  TakeStrs(11, lS, 22);
  Check(gSeen = 'first/second', 'cdecl strings: the elements seen by the routine');
  Check(lS[0] = 'first', 'cdecl strings: the caller''s element changed');
  Check((StringRefCount(lS[0]) = lRef0) and (StringRefCount(lS[1]) = lRef1), 'cdecl strings: a reference count changed');

  gSeen := '';
  TakeStrsDefault(11, lS, 22);
  Check(gSeen = 'first/second', 'default strings: the elements seen by the routine');
  Check(lS[0] = 'first', 'default strings: the caller''s element changed');
  Check((StringRefCount(lS[0]) = lRef0) and (StringRefCount(lS[1]) = lRef1), 'default strings: a reference count changed');

  lT[0] := lS[0];
  lT[1] := 'middle';
  UniqueString(lT[1]);
  lT[2] := lS[1];
  lRef0 := StringRefCount(lT[0]);
  lRef1 := StringRefCount(lT[1]);
  lRef2 := StringRefCount(lT[2]);
  gSeen := '';
  TakeTriple(lT);
  Check(gSeen = 'first/middle/second', 'cdecl triple: the elements seen by the routine');
  Check(lT[1] = 'middle', 'cdecl triple: the caller''s element changed');
  Check((StringRefCount(lT[0]) = lRef0) and (StringRefCount(lT[1]) = lRef1) and (StringRefCount(lT[2]) = lRef2),
    'cdecl triple: a reference count changed');
  gSeen := '';
  TakeTripleDefault(lT);
  Check(gSeen = 'first/middle/second', 'default triple: the elements seen by the routine');
  Check(lT[1] = 'middle', 'default triple: the caller''s element changed');
  Check((StringRefCount(lT[0]) = lRef0) and (StringRefCount(lT[1]) = lRef1) and (StringRefCount(lT[2]) = lRef2),
    'default triple: a reference count changed');

  gObj0 := TCounted.Create;
  gObj1 := TCounted.Create;
  lI[0] := gObj0;
  lI[1] := gObj1;
  lCount0 := gObj0.RefCount;
  lCount1 := gObj1.RefCount;
  TakeIntfs(lI);
  Check(lI[0] = IInterface(gObj0), 'cdecl interfaces: the caller''s element changed');
  Check((gObj0.RefCount = lCount0) and (gObj1.RefCount = lCount1), 'cdecl interfaces: a reference count changed');
  lI[0] := nil;
  lI[1] := nil;

  lN[0].s := lS[0];
  lN[0].n := 1;
  lN[1].s := lS[1];
  lN[1].n := 2;
  lRef0 := StringRefCount(lN[0].s);
  lRef1 := StringRefCount(lN[1].s);
  gSeen := '';
  TakeNamed(lN);
  Check(gSeen = 'first/second', 'cdecl records: the string fields seen by the routine');
  Check(lN[0].s = 'first', 'cdecl records: the caller''s element changed');
  Check((StringRefCount(lN[0].s) = lRef0) and (StringRefCount(lN[1].s) = lRef1), 'cdecl records: a reference count changed');

  SetLength(lD[0], 3);
  lD[0][2] := 30;
  SetLength(lD[1], 1);
  TakeDyn(lD);
  Check((Length(lD[0]) = 3) and (lD[0][2] = 30) and (Length(lD[1]) = 1), 'cdecl dynamic arrays: the caller''s elements changed');

  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
