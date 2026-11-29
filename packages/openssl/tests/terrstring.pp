{ ErrErrorString sizes the result string itself: a constant, short or empty string and a length of 0 give the
  error text, and the text has at most len-1 characters. Build with -gh to check for heap overwrites.
  Exit code is the number of failed checks. }
program terrstring;

{$mode objfpc}{$H+}

uses
  SysUtils, openssl;

const
  ErrCode = $0A000086;

var
  gFailures: Integer;


// Records the outcome of one check
procedure Check(aOK: Boolean; const aMessage: String);

begin
  if aOK then
    Writeln('ok    ',aMessage)
  else
    begin
    Writeln('FAIL  ',aMessage);
    Inc(gFailures);
    end;
end;


// Checks ErrErrorString with several buffers and lengths
procedure CheckErrorStrings;

var
  lFull, S: AnsiString;

begin
  lFull:='';
  ErrErrorString(ErrCode,lFull,256);
  Check((Pos('error:',lFull)=1) and (Length(lFull)>10) and (Length(lFull)<64),'error text "'+lFull+'"');

  S:='abc';
  ErrErrorString(ErrCode,S,64);
  Check(S=lFull,'string constant as buffer gives the error text (got "'+S+'")');

  S:='';
  SetLength(S,3);
  ErrErrorString(ErrCode,S,64);
  Check(S=lFull,'3-character string as buffer gives the error text (got "'+S+'")');

  S:='';
  ErrErrorString(ErrCode,S,64);
  Check(S=lFull,'empty string as buffer gives the error text (got "'+S+'")');

  S:='';
  ErrErrorString(ErrCode,S,16);
  Check((S<>'') and (Length(S)<=15),'len 16 shortens the text to at most 15 characters (got "'+S+'")');

  S:='';
  ErrErrorString(ErrCode,S,0);
  Check(S=lFull,'len 0 gives the whole error text (got "'+S+'")');
end;


begin
  if not InitSSLInterface then
    begin
    Writeln('OpenSSL not available');
    Halt(1);
    end;
  CheckErrorStrings;
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
