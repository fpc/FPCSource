{ %norun }
{ type casts in preprocessor expressions }
program tpreproc7;

type
  tenum = (ta,tb,tc);
  prec = ^trec;
  trec = record
    a,b : longint;
  end;

const
  ptr = nil;
  ptr5 = pointer(5);
  c = -1;

{$if ptr<>pointer(0)} {$error ptr<>pointer(0)} {$endif}
{$if ptr=pointer(5)} {$error ptr=pointer(5)} {$endif}
{$if ptr5<>pointer(2+3)} {$error ptr5<>pointer(2+3)} {$endif}
{$if ptr5<>prec( 5 )} {$error ptr5<>prec(5)} {$endif}
{$if ptr5<=ptr} {$error ptr5<=ptr} {$endif}
{$if ptruint(ptr5)+1<>6} {$error ptruint(ptr5)+1<>6} {$endif}
{$if pointer(c)<>pointer(high(ptruint))} {$error pointer(c)} {$endif}

{$if byte(c)<>255} {$error byte(c)<>255} {$endif}
{$if shortint($ff)<>-1} {$error shortint($ff)<>-1} {$endif}
{$if word(byte(c))+1<>256} {$error word(byte(c))+1<>256} {$endif}
{$if system.word($12345)<>$2345} {$error system.word} {$endif}
{$if qword(c)<>high(qword)} {$error qword(c)<>high(qword)} {$endif}
{$if tenum(1)<>tb} {$error tenum(1)<>tb} {$endif}
{$if not boolean(1)} {$error not boolean(1)} {$endif}
{$if boolean(0)} {$error boolean(0)} {$endif}
{$if ord(tenum(2))<>2} {$error ord(tenum(2))<>2} {$endif}

{ not evaluated }
{$if defined(notdefined) and (pointer(1+2)=notdeclared(3*4))} {$error short circuit} {$endif}
{$if false}
{$elseif byte(c)=255}
  {$define ok}
{$endif}
{$ifndef ok} {$error elseif} {$endif}

begin
end.
