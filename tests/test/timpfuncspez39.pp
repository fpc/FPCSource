{ As timpfuncspez38, for text: a non-generic overload is taken before an implicit
  specialization for text of the same character width in any form, the generic one
  across widths. }
program timpfuncspez39;

{$mode delphiunicode}
{$modeswitch implicitfunctionspecialization}

type
  TH = class
    class function U(const aValue: string): string; overload;
    class function U<T>(const aValue: T): string; overload;
    class function A(const aValue: AnsiString): string; overload;
    class function A<T>(const aValue: T): string; overload;
    class function W(const aValue: WideString): string; overload;
    class function W<T>(const aValue: T): string; overload;
    class function P(aValue: PChar): string; overload;
    class function P<T>(const aValue: T): string; overload;
    class function Q(aValue: PAnsiChar): string; overload;
    class function Q<T>(const aValue: T): string; overload;
    class function C(aValue: Char): string; overload;
    class function C<T>(const aValue: T): string; overload;
  end;

class function TH.U(const aValue: string): string; begin Result := 'plain'; end;
class function TH.U<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.A(const aValue: AnsiString): string; begin Result := 'plain'; end;
class function TH.A<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.W(const aValue: WideString): string; begin Result := 'plain'; end;
class function TH.W<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.P(aValue: PChar): string; begin Result := 'plain'; end;
class function TH.P<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.Q(aValue: PAnsiChar): string; begin Result := 'plain'; end;
class function TH.Q<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.C(aValue: Char): string; begin Result := 'plain'; end;
class function TH.C<T>(const aValue: T): string; begin Result := 'generic'; end;

const
  cText = 'text';
  cChar = 'x';

var
  errors: Integer = 0;

procedure Check(const aRow, aGot, aWant: string);
begin
  if aGot <> aWant then
    begin
      Writeln(aRow, ': got ', aGot, ', expected ', aWant);
      Inc(errors);
    end;
end;

var
  lStr: string;
  lAnsi: AnsiString;
  lWide: WideString;
  lUtf8: UTF8String;
  lRaw: RawByteString;
  lShort: ShortString;
  lChar: Char;
  lAChar: AnsiChar;
  lPChar: PChar;
  lPA: PAnsiChar;
  lInt: Integer;
begin
  lStr := 's'; lAnsi := 'a'; lWide := 'w'; lUtf8 := 'u'; lRaw := 'r'; lShort := 'h';
  lChar := 'c'; lAChar := 'a'; lPChar := 'p'; lPA := 'p'; lInt := 1;

  { a UnicodeString parameter }
  Check('string for string', TH.U(lStr), 'plain');
  Check('WideString for string', TH.U(lWide), 'plain');
  Check('Char for string', TH.U(lChar), 'plain');
  Check('PChar for string', TH.U(lPChar), 'plain');
  Check('a literal for string', TH.U('lit'), 'plain');
  Check('a one-character literal for string', TH.U('x'), 'plain');
  Check('an empty literal for string', TH.U(''), 'plain');
  Check('a constant for string', TH.U(cText), 'plain');
  Check('a character constant for string', TH.U(cChar), 'plain');
  Check('a concatenation for string', TH.U(lStr + 'x'), 'plain');
  Check('a constant typecast to AnsiString for string', TH.U(AnsiString('lit')), 'plain');
  Check('a constant typecast to AnsiChar for string', TH.U(AnsiChar('x')), 'plain');
  Check('a constant typecast to AnsiString for AnsiString', TH.A(AnsiString('lit')), 'plain');
  Check('AnsiString for string', TH.U(lAnsi), 'generic');
  Check('UTF8String for string', TH.U(lUtf8), 'generic');
  Check('ShortString for string', TH.U(lShort), 'generic');
  Check('AnsiChar for string', TH.U(lAChar), 'generic');
  Check('PAnsiChar for string', TH.U(lPA), 'generic');
  Check('Integer for string', TH.U(lInt), 'generic');

  { an AnsiString parameter }
  Check('AnsiString for AnsiString', TH.A(lAnsi), 'plain');
  Check('UTF8String for AnsiString', TH.A(lUtf8), 'plain');
  Check('RawByteString for AnsiString', TH.A(lRaw), 'plain');
  Check('AnsiChar for AnsiString', TH.A(lAChar), 'plain');
  Check('PAnsiChar for AnsiString', TH.A(lPA), 'plain');
  Check('string for AnsiString', TH.A(lStr), 'generic');
  Check('Char for AnsiString', TH.A(lChar), 'generic');
  Check('a literal for AnsiString', TH.A('lit'), 'generic');

  { a WideString parameter }
  Check('WideString for WideString', TH.W(lWide), 'plain');
  Check('string for WideString', TH.W(lStr), 'plain');
  Check('a literal for WideString', TH.W('lit'), 'plain');

  { pointers to characters and characters }
  Check('a literal for PChar', TH.P('lit'), 'plain');
  Check('a one-character literal for PChar', TH.P('x'), 'plain');
  Check('a typecast string for PChar', TH.P(PChar(lStr)), 'plain');
  Check('nil for PChar', TH.P(nil), 'plain');
  Check('a literal for PAnsiChar', TH.Q('lit'), 'generic');
  Check('a one-character literal for Char', TH.C('x'), 'plain');
  Check('a numbered character for Char', TH.C(#65), 'plain');
  Check('AnsiChar for Char', TH.C(lAChar), 'generic');

  if errors <> 0 then
    Halt(1);
  Writeln('ok');
end.
