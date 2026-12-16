{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ a longint from a variant stays a longint in a TValue, and a longint or
  cardinal TValue casts to the other type whole, also where integer is a
  16-bit type }
program tvarlongrtti;

{$mode objfpc}{$H+}

uses
  sysutils, variants, typinfo, rtti;

type
  TBit = (b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15,
          b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31);
  TBits = set of TBit;
  {$M+}
  TSetHolder = class
  private
    FBits: TBits;
  published
    property Bits: TBits read FBits write FBits;
  end;
  {$M-}

var
  errors: longint = 0;

procedure check(const what, got, want: string);
begin
  if got = want then
    writeln('ok   ', what, ' = ', got)
  else
    begin
      writeln('FAIL ', what, ' = ', got, ', expected ', want);
      inc(errors);
    end;
end;

procedure checkValue(const what: string; const t: TValue; ti: PTypeInfo; want: int64);
begin
  check(what + ', type', t.TypeInfo^.Name, ti^.Name);
  check(what + ', value', IntToStr(t.AsOrdinal), IntToStr(want));
end;

procedure checkLong(value: longint);
var
  v: variant;
  t: TValue;
  name: string;
begin
  name := IntToStr(value);
  v := value;
  checkValue('FromVariant(longint ' + name + ')', TValue.FromVariant(v), TypeInfo(longint), value);

  t := TValue.specialize From<variant>(v);
  checkValue('variant TValue ' + name + ' cast to longint', t.Cast(TypeInfo(longint)), TypeInfo(longint), value);

  t := value;
  checkValue('longint TValue ' + name + ' cast to cardinal', t.Cast(TypeInfo(cardinal)), TypeInfo(cardinal), int64(cardinal(value)));

  t := cardinal(value);
  checkValue('cardinal TValue ' + name + ' cast to longint', t.Cast(TypeInfo(longint)), TypeInfo(longint), value);
end;

{ SetPropValue takes a longint number for a set as the whole mask; the mask is
  read from a set, so that the test holds for any set layout }
procedure checkSetMask(const name: string; bits: TBits);
var
  h: TSetHolder;
  v: variant;
begin
  h := TSetHolder.Create;
  v := longint(bits);
  SetPropValue(h, 'Bits', v);
  check('SetPropValue with the mask of ' + name, IntToStr(longint(h.Bits)), IntToStr(longint(bits)));
  h.Free;
end;

procedure checkError(value: HRESULT);
var
  t: TValue;
begin
  t := TValue.specialize From<HRESULT>(value);
  check('AsError of HRESULT ' + IntToStr(value), IntToStr(t.AsError), IntToStr(value));
end;

begin
  checkError(HRESULT($80004005));
  checkError(HRESULT(65536));
  checkSetMask('[b16]', [b16]);
  checkSetMask('[b0,b31]', [b0, b31]);
  checkLong(65536);
  checkLong(-70000);
  checkLong(2147483647);
  checkLong(-2147483648);
  checkLong(1);

  if errors <> 0 then
    begin
      writeln(errors, ' failure(s)');
      halt(1);
    end;
  writeln('ok');
end.
