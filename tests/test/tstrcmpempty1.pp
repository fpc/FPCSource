{ A string is not converted to another type if it is compared with an empty
  constant: this needs no memory }
program tstrcmpempty1;

{$mode delphiunicode}

var
  OldManager, NewManager: TMemoryManager;
  Allocations: LongInt;

function CountGetMem(Size: PtrUInt): Pointer;
begin
  Inc(Allocations);
  Result := OldManager.GetMem(Size);
end;

procedure Check(const Name: ShortString; IsEmpty, Equal, Unequal, Greater, GreaterEqual, Less, LessEqual, Reversed: Boolean);
begin
  if (Allocations <> 0) or (Equal <> IsEmpty) or (Unequal = IsEmpty) or (Greater = IsEmpty) or not GreaterEqual or Less or
     (LessEqual <> IsEmpty) or (Reversed <> IsEmpty) then
    begin
      SetMemoryManager(OldManager);
      WriteLn('wrong: ', Name, ', ', Allocations, ' allocations');
      Halt(1);
    end;
end;

procedure CheckShort(const S: ShortString; IsEmpty: Boolean);
begin
  Check('ShortString', IsEmpty, S = '', S <> '', S > '', S >= '', S < '', S <= '', '' = S);
end;

procedure CheckUtf8(const S: UTF8String; IsEmpty: Boolean);
begin
  Check('UTF8String', IsEmpty, S = '', S <> '', S > '', S >= '', S < '', S <= '', '' = S);
end;

procedure CheckAnsi(const S: AnsiString; IsEmpty: Boolean);
begin
  Check('AnsiString', IsEmpty, S = '', S <> '', S > '', S >= '', S < '', S <= '', '' = S);
end;

begin
  GetMemoryManager(OldManager);
  NewManager := OldManager;
  NewManager.GetMem := @CountGetMem;
  SetMemoryManager(NewManager);
  CheckShort('', True);
  CheckShort('a', False);
  CheckUtf8('', True);
  CheckUtf8('a', False);
  CheckAnsi('', True);
  CheckAnsi('a', False);
  SetMemoryManager(OldManager);
  WriteLn('ok');
end.
