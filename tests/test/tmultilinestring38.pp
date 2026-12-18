// Multiline strings with quotes, letters, blank lines, tabs and UTF-8 text
{$mode objfpc}{$h+}
{$codepage utf8}

procedure Check(aNr : integer; const aGot, aExpected : unicodestring);

begin
  if aGot<>aExpected then
    begin
    writeln(aNr,': expected >>>',aExpected,'<<< but got >>>',aGot,'<<<');
    halt(aNr);
    end;
end;


function Q(aCount : integer) : unicodestring;

begin
  Result:=StringOfChar('''',aCount);
end;


var
  s : unicodestring;

begin
  // blank line
  s:=
  '''

  '''
;
  Check(1,s,'');
  s:=
  '''''

  '''''
;
  Check(2,s,'');
  // letters
  s:=
 '''
 a
 '''
;
  Check(3,s,'a');
  s:=
 '''''
 b
 '''''
;
  Check(4,s,'b');
s:=
  '''''''
  ab
  '''''''
;
  Check(5,s,'ab');
  // leading quotes
  s:=
 '''
 'a
 '''
;
  Check(6,s,Q(1)+'a');
  s:=
 '''''
 ''''b
 '''''
;
  Check(7,s,Q(4)+'b');
s:=
  '''''''
  '''ab
  '''''''
;
  Check(8,s,Q(3)+'ab');
  // quotes around the text
  s:=
 '''
 'a'
 '''
;
  Check(9,s,Q(1)+'a'+Q(1));
  s:=
 '''''
 ''''b''''
 '''''
;
  Check(10,s,Q(4)+'b'+Q(4));
s:=
  '''''''
  '''''ab'''''
  '''''''
;
  Check(11,s,Q(5)+'ab'+Q(5));
  // even number of quotes, fewer than the delimiter
  s:=
 '''
 ''
 '''
;
  Check(12,s,Q(2));
  s:=
 '''''
 ''
 '''''
;
  Check(13,s,Q(2));
s:=
  '''''
  ''''
  '''''
;
  Check(14,s,Q(4));
  // odd number of quotes, fewer than the delimiter
  s:=
 '''
 '
 '''
;
  Check(15,s,Q(1));
  s:=
 '''''
 '''
 '''''
;
  Check(16,s,Q(3));
s:=
  '''''''
  '''''
  '''''''
;
  Check(17,s,Q(5));
  // line with a single space after the indentation
s:=
  '''
   
  '''
;
  Check(18,s,' ');
  // indentation with tabs only
  s:=
	'''
	a
		b
	''';
  Check(19,s,'a'+sLineBreak+#9'b');
  // UTF-8 text with quotes
  s:=
  '''''
  àé
  'à'
  ''''é
  ''''';
  Check(20,s,'àé'+sLineBreak+Q(1)+'à'+Q(1)+sLineBreak+Q(4)+'é');
end.
