{ %KNOWNRUNERROR=1 Chr in mode delphiunicode still gives an AnsiChar }
{ ToDo: enable this test (remove the KNOWNRUNERROR) once Chr gives a WideChar in mode
  delphiunicode, and then adapt tinlvar5, which expects an AnsiChar (check 23) }
{ in mode delphiunicode Chr gives a WideChar, also for an inline variable and for a value
  above 255; System.Chr still gives an AnsiChar }
program tinlvar39;

{$mode delphiunicode}
{$modeswitch inlinevars}

const
  CEuro = Chr($20AC);

procedure Check(Cond: Boolean; Code: Integer);
begin
  if not Cond then
    Halt(Code);
end;

function Kind(C: AnsiChar): Integer; overload;
begin
  Result := 1;
end;

function Kind(C: WideChar): Integer; overload;
begin
  Result := 2;
end;

procedure Test;
var
  I: Integer;
  B: Byte;
  W: WideChar;
  U: UnicodeString;
begin
  { constant }
  var C1 := Chr(65);
  Check((SizeOf(C1) = SizeOf(WideChar)) and (Kind(C1) = 2) and (C1 = 'A'), 1);
  var C2 := Chr($20AC);
  Check((SizeOf(C2) = SizeOf(WideChar)) and (Ord(C2) = $20AC), 2);
  Check(Ord(CEuro) = $20AC, 3);
  { not constant }
  I := $20AC;
  var C3 := Chr(I);
  Check((SizeOf(C3) = SizeOf(WideChar)) and (Ord(C3) = $20AC), 4);
  B := 200;
  var C4 := Chr(B);
  Check((SizeOf(C4) = SizeOf(WideChar)) and (Ord(C4) = 200), 5);
  { outside of an inline variable }
  Check(Kind(Chr(65)) = 2, 6);
  Check(Kind(Chr(I)) = 2, 7);
  W := Chr(I);
  Check(Ord(W) = $20AC, 8);
  U := 'x' + Chr(I);
  Check((Length(U) = 2) and (Ord(U[2]) = $20AC), 9);
  case W of
    Chr($20AC): ;
  else
    Halt(10);
  end;
  { the one of the system unit }
  var C5 := System.Chr(65);
  Check((SizeOf(C5) = SizeOf(AnsiChar)) and (C5 = 'A'), 11);
end;

begin
  Test;
  Writeln('ok');
end.
