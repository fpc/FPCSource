{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ HasWeakRef(T) is a constant: whether the storage of T holds an interface
  reference carrying System.WeakAttribute, directly or in a record or static
  array inside it. A dynamic array, a class and an interface type hold none
  of their own. }
program tweak13;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TRec = record
    [Weak] Faint: IInterface;
  end;

  TPlain = record
    Strong: IInterface;
    Name: AnsiString;
  end;

  TNested = record
    Count: LongInt;
    Inner: TRec;
  end;

  TTriple = array[0..2] of TRec;

  TInArray = record
    Items: array[1..2] of TNested;
  end;

  TDyn = array of TRec;

  THolder = class
    [Weak] Faint: IInterface;
  end;

  TUnsafeRec = record
    [Unsafe] Loose: IInterface;
  end;

  TObj = object
    Inner: TRec;
  end;

procedure Check(aOk: Boolean; aCode: LongInt);
begin
  if not aOk then
  begin
    Writeln('failed ', aCode);
    Halt(aCode);
  end;
end;

type
  TBox<T> = record
    class function Has: Boolean; static;
  end;

class function TBox<T>.Has: Boolean;
begin
  Result := HasWeakRef(T);
end;

const
  { a constant expression }
  cHas = HasWeakRef(TRec);
  cNot = HasWeakRef(TPlain);

var
  gHas: Boolean;
begin
  Check(cHas, 14);
  Check(not cNot, 15);
  Check(HasWeakRef(TRec), 1);
  Check(HasWeakRef(TNested), 2);
  Check(HasWeakRef(TTriple), 3);
  Check(HasWeakRef(TInArray), 4);
  Check(HasWeakRef(TObj), 5);
  Check(not HasWeakRef(TPlain), 6);
  Check(not HasWeakRef(TDyn), 7);
  Check(not HasWeakRef(THolder), 8);
  Check(not HasWeakRef(IInterface), 9);
  Check(not HasWeakRef(TUnsafeRec), 10);
  Check(not HasWeakRef(LongInt), 11);
  gHas := TBox<TRec>.Has;
  Check(gHas, 12);
  gHas := TBox<TPlain>.Has;
  Check(not gHas, 13);
  Writeln('ok');
end.
