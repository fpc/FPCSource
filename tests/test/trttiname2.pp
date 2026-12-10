{ %skipcpu=jvm }
{ A type argument is written with its unit and, for a local type, its routines. }
program trttiname2;

{$mode delphi}
{$modeswitch functionreferences}
{$modeswitch anonymousfunctions}

uses
  typinfo, urttiname2;

type
  TKnown = class
  end;

  TBox<T> = class
    Value: T;
  end;

  TBoxOfUBox = TBox<TUBox<LongInt>>;

  TLocal = record
    A: LongInt;
  end;

  TCls = class
    class constructor Init;
    procedure Meth;
    class procedure Over(a: LongInt); overload;
    class procedure Over(const a: string); overload;
    procedure Gen<T>;
  end;

  TRec = record
    class operator Implicit(a: LongInt): TRec;
  end;

  TRef = reference to procedure;

var
  gErrors: LongInt = 0;
  gSys: string;

procedure Fail(const aWhat, aGot, aExpected: string);
begin
  writeln(aWhat, ': "', aGot, '", expected "', aExpected, '"');
  Inc(gErrors);
end;

procedure CheckName(const aWhat: string; aInfo: PTypeInfo; const aExpected: shortstring);
begin
  if aInfo^.Name <> aExpected then
    Fail(aWhat + ', type information name', aInfo^.Name, aExpected);
  if (aInfo^.Kind = tkClass) and
     (GetTypeData(aInfo)^.ClassType.ClassName <> aExpected) then
    Fail(aWhat + ', class name', GetTypeData(aInfo)^.ClassType.ClassName, aExpected);
end;

procedure CheckNoDollar(const aWhat: string; aInfo: PTypeInfo);
begin
  if Pos('$', aInfo^.Name) <> 0 then
    Fail(aWhat + ', internal name', aInfo^.Name, 'no "$"');
end;

procedure Show;
type
  TLocal = record
    B: LongInt;
  end;
  TLocalEnum = (leOne, leTwo);

  procedure Inner;
  type
    TDeep = record
      D: LongInt;
    end;
  begin
    CheckName('local of a nested routine', TypeInfo(TBox<TDeep>), 'TBox<trttiname2.Show.Inner.TDeep>');
  end;

var
  lRef: TRef;
begin
  CheckName('local record', TypeInfo(TBox<TLocal>), 'TBox<trttiname2.Show.TLocal>');
  CheckName('record of the program with that name', TypeInfo(TBox<trttiname2.TLocal>), 'TBox<trttiname2.TLocal>');
  CheckName('local enumeration', TypeInfo(TBox<TLocalEnum>), 'TBox<trttiname2.Show.TLocalEnum>');
  CheckName('local record for another unit''s generic', TypeInfo(TUBox<TLocal>), 'TUBox<trttiname2.Show.TLocal>');
  CheckName('local record alone', TypeInfo(TLocal), 'TLocal');
  Inner;
  lRef := procedure
    type
      TInAnon = record
        X: LongInt;
      end;
    begin
      CheckName('local of an anonymous function', TypeInfo(TBox<TInAnon>), 'TBox<trttiname2.Show.TInAnon>');
    end;
  lRef();
end;

class constructor TCls.Init;
type
  TInInit = record
    X: LongInt;
  end;
begin
  CheckNoDollar('local of a class constructor', TypeInfo(TBox<TInInit>));
end;

procedure TCls.Meth;
type
  TInMeth = record
    M: LongInt;
  end;

  procedure Inner;
  type
    TDeep = record
      D: LongInt;
    end;
  begin
    CheckName('local of a routine nested in a method', TypeInfo(TBox<TDeep>), 'TBox<trttiname2.TCls.Meth.Inner.TDeep>');
  end;

begin
  CheckName('local of a method', TypeInfo(TBox<TInMeth>), 'TBox<trttiname2.TCls.Meth.TInMeth>');
  Inner;
end;

class procedure TCls.Over(a: LongInt);
type
  TInOver = record
    O: LongInt;
  end;
begin
  CheckName('local of an overload', TypeInfo(TBox<TInOver>), 'TBox<trttiname2.TCls.Over.TInOver>');
end;

class procedure TCls.Over(const a: string);
begin
end;

procedure TCls.Gen<T>;
type
  TInGen = record
    G: T;
  end;
begin
  CheckName('local of a generic method', TypeInfo(TBox<TInGen>), 'TBox<trttiname2.TCls.Gen.TInGen>');
end;

class operator TRec.Implicit(a: LongInt): TRec;
type
  TInOp = record
    X: LongInt;
  end;
begin
  CheckNoDollar('local of an operator', TypeInfo(TBox<TInOp>));
end;

var
  lObj: TCls;
  lRec: TRec;
  lRef: TRef;
begin
  gSys := TObject.UnitName;

  CheckName('argument specialized here from another unit''s generic', TypeInfo(TBoxOfUBox),
    'TBox<trttiname2.TUBox<' + gSys + '.LongInt>>');
  CheckName('another unit''s generic of a type declared here', TypeInfo(TUBox<TKnown>), 'TUBox<trttiname2.TKnown>');
  CheckName('LongInt', TypeInfo(TBox<LongInt>), 'TBox<' + gSys + '.LongInt>');
  CheckName('Integer', TypeInfo(TBox<Integer>), 'TBox<' + gSys + '.LongInt>');
  CheckName('TObject', TypeInfo(TBox<TObject>), 'TBox<' + gSys + '.TObject>');
  CheckName('function reference', TypeInfo(TBox<TRef>), 'TBox<trttiname2.TRef>');

  Show;
  lObj := TCls.Create;
  lObj.Meth;
  lObj.Gen<LongInt>;
  lObj.Free;
  TCls.Over(1);
  TCls.Over('x');
  lRec := 1;
  lRef := procedure
    type
      TInMain = record
        X: LongInt;
      end;
    begin
      CheckName('local of an anonymous function of the main program', TypeInfo(TBox<TInMain>),
        'TBox<trttiname2.TInMain>');
    end;
  lRef();

  if gErrors <> 0 then
    Halt(1);
  writeln('ok');
end.
