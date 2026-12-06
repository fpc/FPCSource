unit ucustomattr51a;

{$mode delphi}
{$modeswitch functionreferences}

interface

uses
  TypInfo;

type
  TTagAttribute = class(TCustomAttribute)
  private
    fText: String;
  public
    constructor Create(const aText: String); overload;
    constructor Create(aNumber: LongInt); overload;
    property Text: String read fText;
  end;

{$push}
{$warn 3018 off}
  TPrivateAttribute = class(TCustomAttribute)
  private
    constructor Create;
  end;
{$pop}

  { takes its ancestor's constructors }
  TDerivedTagAttribute = class(TTagAttribute)
  end;

  { with one argument only the first is a candidate, with its default the call
    has two arguments, and with two both would be }
  TSumAttribute = class(TCustomAttribute)
  public
    Sum: LongInt;
    constructor Create(a: LongInt; b: LongInt = 20); overload;
    constructor Create(a, b: LongInt; c: LongInt = 30); overload;
  end;

  [TSum(1)]
  TDefaultBox<T> = class
  end;

  [TSum(1, 2, 3)]
  TThreeBox<T> = class
  end;

  [TDerivedTag('derived')]
  TDerivedBox<T> = class
  end;

  { the same attribute on a type that is not generic, to compare the arguments the type
    information stores with }
  [TSum(1, 2, 3)]
  TPlainThree = class
  end;


  [TTag('class'), TTag(42)]
  TBox<T> = class
    f: T;
  end;

  [TTag('record')]
  TPair<T> = record
    a, b: T;
  end;

  [TTag('interface')]
  IGet<T> = interface
    function Get: T;
  end;

  [TTag('array')]
  TArr<T> = array of T;

  [TTag('procvar')]
  TProc<T> = procedure(aValue: T);

  { a specialization of it becomes an interface }
  [TTag('reference')]
  TRef<T> = reference to procedure(aValue: T);

  TContainer = class
  public type
    [TTag('nested')]
    TNested<T> = class
    end;
  end;

  { the constructor can only be called from this unit }
  [TPrivate]
  TPrivBox<T> = class
  end;

  { specialized in this unit's interface }
  TBoxOfLongInt = TBox<LongInt>;

{ TBox<Byte>, specialized in this unit's implementation only }
function BoxOfByteInfo: PTypeInfo;

implementation

constructor TTagAttribute.Create(const aText: String);
begin
  inherited Create;
  fText := aText;
end;

constructor TTagAttribute.Create(aNumber: LongInt);
var
  s: String;
begin
  inherited Create;
  Str(aNumber, s);
  fText := 'n' + s;
end;

constructor TPrivateAttribute.Create;
begin
  inherited Create;
end;

constructor TSumAttribute.Create(a: LongInt; b: LongInt);
begin
  inherited Create;
  Sum := 1000 + a * 10 + b;
end;

constructor TSumAttribute.Create(a, b: LongInt; c: LongInt);
begin
  inherited Create;
  Sum := 2000 + a * 100 + b * 10 + c;
end;

function BoxOfByteInfo: PTypeInfo;
begin
  Result := TypeInfo(TBox<Byte>);
end;

end.
