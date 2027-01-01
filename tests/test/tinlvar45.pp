{ as tinlvar43, in mode objfpc, with short and long strings }
program tinlvar45;

{$mode objfpc}{$H-}
{$modeswitch inlinevars}

var
  Failed: LongInt = 0;

procedure Check(const aRow: ShortString; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('failed: ', aRow);
      Inc(Failed);
    end;
end;

function K(const v: AnsiChar): ShortString; overload; begin Result := 'AnsiChar'; end;
function K(const v: WideChar): ShortString; overload; begin Result := 'WideChar'; end;
function K(const v: ShortString): ShortString; overload; begin Result := 'ShortString'; end;
function K(const v: AnsiString): ShortString; overload; begin Result := 'AnsiString'; end;
function K(const v: UnicodeString): ShortString; overload; begin Result := 'UnicodeString'; end;

procedure ModeObjFPC;
begin
  var a1 := ['a', 'bob', 'carol'];
  Check('objfpc, first', (K(a1[0]) = 'ShortString') and (Length(a1) = 3) and
    (a1[0] = 'a') and (a1[1] = 'bob') and (a1[2] = 'carol'));
  var a2 := ['bob', 'a', 'carol'];
  Check('objfpc, middle', (K(a2[0]) = 'ShortString') and (a2[1] = 'a'));
  var a3 := ['bob', 'carol', 'a'];
  Check('objfpc, last', (K(a3[0]) = 'ShortString') and (a3[2] = 'a'));
  var AbcArr := ['a', 'b', 'c'];
  Check('objfpc, only characters', (K(AbcArr[0]) = 'AnsiChar') and (Length(AbcArr) = 3) and
    (AbcArr[0] = 'a') and (AbcArr[1] = 'b') and (AbcArr[2] = 'c'));
end;

{$H+}
procedure ModeObjFPCLongStrings;
begin
  var a1 := ['a', 'bob', 'carol'];
  Check('objfpc H+, first', (K(a1[0]) = 'AnsiString') and (a1[0] = 'a') and (a1[2] = 'carol'));
  var AbcArr := ['a', 'b', 'c'];
  Check('objfpc H+, only characters', (K(AbcArr[0]) = 'AnsiChar') and (Length(AbcArr) = 3) and
    (AbcArr[0] = 'a') and (AbcArr[1] = 'b') and (AbcArr[2] = 'c'));
end;

begin
  ModeObjFPC;
  ModeObjFPCLongStrings;
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.
