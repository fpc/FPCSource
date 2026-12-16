{ %FAIL }
{ %SCANMESSAGES=4052,3351 }
program tcustomattr33;

{ arguments of attributes which are no constant expression (4052) and
  attributes bound to nothing (3351), each marker line must be refused }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo;

var
  gVar: LongInt;

type
  TFour = array[0..3] of Byte;

  PtrAttribute = class(TCustomAttribute)
  public
    P: Pointer;
    constructor Create(aP: Pointer);
  end;

  InfoAttribute = class(TCustomAttribute)
  public
    Info: PTypeInfo;
    constructor Create(aInfo: PTypeInfo);
  end;

  FourAttribute = class(TCustomAttribute)
  public
    F: TFour;
    constructor Create(const aF: TFour);
  end;

  TEvent = class
  end;

  { the address of a variable (Delphi refuses it too) }
  [Ptr(@gVar)] { @msg=4052 }
  TThing1 = class
  end;

  { a class reference is an attribute argument only for a class reference
    parameter, not for a pointer (Delphi refuses it too) }
  [Ptr(TEvent)] { @msg=4052 }
  TThing2 = class
  end;

  { a conversion that does not keep the address, here a truncation }
  [Ptr(Pointer(Byte(PtrUInt(TypeInfo(LongInt)))))] { @msg=4052 }
  TThing3 = class
  end;

  { a nil converted to a static array: the argument data holds a nil only as
    a pointer }
  [Four(TFour(PByte(nil)))] { @msg=4052 }
  TThing4 = class
  end;

  { TypeInfo of a type declared inside a generic: it is not known before the
    generic is specialized (Delphi refuses it too) }
  TGen1<T> = class
  public
    type
      TE = (eA, eB);
  public
    [Info(TypeInfo(TE))] { @msg=4052 }
    procedure M;
  end;

  { TypeInfo of a generic's type parameter: the type is not known before
    specialization (Delphi refuses it too) }
  TGen2<T> = class
  public
    [Info(TypeInfo(T))] { @msg=4052 }
    procedure M;
  end;

  TOuter = class
  public
    procedure G<T>;
  end;

  { an attribute in a variant part that no field follows }
  TRec = record
    case LongInt of
      0: (A: LongInt; [Info(nil)]); { @msg=3351 }
      1: (B: Single);
  end;

constructor PtrAttribute.Create(aP: Pointer);
begin
  inherited Create;
  P := aP;
end;

constructor InfoAttribute.Create(aInfo: PTypeInfo);
begin
  inherited Create;
  Info := aInfo;
end;

constructor FourAttribute.Create(const aF: TFour);
begin
  inherited Create;
  F := aF;
end;

procedure TGen1<T>.M;
begin
end;

procedure TGen2<T>.M;
begin
end;

{ TypeInfo of a type declared inside a generic routine: it is not known
  before the routine is specialized }
procedure G<T>;
type
  TE = (eA, eB);
  [Info(TypeInfo(TE))] { @msg=4052 }
  TTagged = record
    X: LongInt;
  end;
begin
end;

{ TypeInfo of a type declared in a routine nested in a generic method: it is
  not known before the method is specialized }
procedure TOuter.G<T>;

  procedure Nested;
  type
    TE = (eA, eB);
    [Info(TypeInfo(TE))] { @msg=4052 }
    TTagged = record
      X: LongInt;
    end;
  begin
  end;

begin
  Nested;
end;

begin
end.
