{ %skipcpu=jvm }
{ The type information name of a class is its class name. }
program trttiname1;

{$mode delphi}

uses
  typinfo;

type
  TKnown = class
  end;

  TBox<T> = class
    Value: T;
  end;

  TPair<A, B> = class
    First: A;
    Second: B;
  end;

  TOuter<T> = class
  public
    type
      TInner = class
        Value: T;
      end;
  end;

  TPlainOuter = class
  public
    type
      TPlainInner = class
      end;
      TMid = class
      public
        type
          TDeep = class
          end;
      end;
  end;

  TBoxOfBox = TBox<TBox<LongInt>>;

  { past 255 characters once written out }
  TKnownClassWithALongName = class
  end;
  TP1 = TPair<TKnownClassWithALongName, TKnownClassWithALongName>;
  TP2 = TPair<TP1, TP1>;
  TP3 = TPair<TP2, TP2>;

  { 255 characters once written out, and one past that }
  TLen113xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx = class
  end;
  TLen112xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx = class
  end;
  TFits = TPair<TLen113xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx,
    TLen112xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx>;
  TOneOver = TPair<TLen113xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx,
    TLen113xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx>;

  { of a length at which the names of the symbols for the types in it differ only
    behind the last character an identifier can have }
  TLen87xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx = class
  public
    type
      TNested1 = (n1a, n1b);
      TNested2 = (n2a, n2b, n2c, n2d);
  end;

  { a managed field: the class has an initialization table }
  TStrBox = TBox<string>;

  TPlainObject = object
    Value: LongInt;
  end;

  IPlain = interface
  end;

var
  gErrors: LongInt = 0;

procedure CheckName(const aWhat: string; aInfo: PTypeInfo; const aExpected: shortstring);
begin
  if aInfo^.Name <> aExpected then
    begin
      writeln(aWhat, ': type information name "', aInfo^.Name, '", expected "', aExpected, '"');
      Inc(gErrors);
    end;
end;

procedure CheckSame(const aWhat: string; aInfo: PTypeInfo);
begin
  if GetTypeData(aInfo)^.ClassType.ClassName <> aInfo^.Name then
    begin
      writeln(aWhat, ': class name "', GetTypeData(aInfo)^.ClassType.ClassName,
        '" differs from the type information name "', aInfo^.Name, '"');
      Inc(gErrors);
    end;
end;

procedure Check(const aWhat: string; aInfo: PTypeInfo; const aExpected: shortstring);
begin
  CheckName(aWhat, aInfo, aExpected);
  CheckSame(aWhat, aInfo);
end;

var
  lSys: string;
  lStrBox: TStrBox;
  lInit: PTypeInfo;
  lFirst: TLen87xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.TNested1;
  lSecond: TLen87xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.TNested2;
begin
  { the system unit's name as this target spells it }
  lSys := TObject.UnitName;
  Check('plain class', TypeInfo(TKnown), 'TKnown');
  Check('class of this unit', TypeInfo(TBox<TKnown>), 'TBox<trttiname1.TKnown>');
  Check('class of System', TypeInfo(TBox<LongInt>), 'TBox<' + lSys + '.LongInt>');
  Check('specialization as argument', TypeInfo(TBoxOfBox), 'TBox<trttiname1.TBox<' + lSys + '.LongInt>>');
  Check('two arguments', TypeInfo(TPair<LongInt, TKnown>), 'TPair<' + lSys + '.LongInt,trttiname1.TKnown>');
  Check('nested class', TypeInfo(TPlainOuter.TPlainInner), 'TPlainOuter.TPlainInner');
  Check('class nested two deep', TypeInfo(TPlainOuter.TMid.TDeep), 'TPlainOuter.TMid.TDeep');
  { the class name of a class inside a specialization is the compiler's own form: only the agreement is checked }
  CheckSame('class inside a specialization', TypeInfo(TOuter<LongInt>.TInner));
  { too long to write out: the arguments that do not fit are shortened to "..." }
  Check('long', TypeInfo(TP3), 'TPair<trttiname1.TPair<trttiname1.TPair<trttiname1.TKnownClassWithALongName,' +
    'trttiname1.TKnownClassWithALongName>,trttiname1.TPair<trttiname1.TKnownClassWithALongName,' +
    'trttiname1.TKnownClassWithALongName>>,...>');
  Check('exactly 255', TypeInfo(TFits), 'TPair<trttiname1.' +
    TLen113xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.ClassName +
    ',trttiname1.' +
    TLen112xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.ClassName +
    '>');
  if Length(PTypeInfo(TypeInfo(TFits))^.Name) <> 255 then
    begin
      writeln('exactly 255: the name is ', Length(PTypeInfo(TypeInfo(TFits))^.Name), ' characters long');
      Inc(gErrors);
    end;
  Check('one past 255', TypeInfo(TOneOver), 'TPair<trttiname1.' +
    TLen113xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.ClassName +
    ',...>');
  { the initialization table has the same name }
  CheckSame('managed field', TypeInfo(TStrBox));
  lInit := PTypeInfo(PVmt(TStrBox)^.vInitTable);
  if lInit = nil then
    begin
      writeln('managed field: no initialization table');
      Inc(gErrors);
    end
  else
    CheckName('managed field, initialization table', lInit, TStrBox.ClassName);
  lStrBox := TStrBox.Create;
  lStrBox.Value := StringOfChar('m', 3);
  lStrBox.Free;
  CheckName('enumeration in a class with a long name', TypeInfo(TLen87xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.TNested1), 'TNested1');
  CheckName('second enumeration in it', TypeInfo(TLen87xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.TNested2), 'TNested2');
  ReadStr('n1b n2c', lFirst, lSecond);
  WriteStr(lSys, lFirst, ' ', lSecond);
  if (Ord(lFirst) <> 1) or (Ord(lSecond) <> 2) or (lSys <> 'n1b n2c') then
    begin
      writeln('names of the values: "', lSys, '", ', Ord(lFirst), ', ', Ord(lSecond));
      Inc(gErrors);
    end;
  { other kinds keep their own names }
  CheckName('object', TypeInfo(TPlainObject), 'TPlainObject');
  CheckName('interface', TypeInfo(IPlain), 'IPlain');
  if gErrors <> 0 then
    Halt(1);
  writeln('ok');
end.
