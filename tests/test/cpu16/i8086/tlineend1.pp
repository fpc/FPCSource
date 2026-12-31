{ %cpu=i8086 }
{ %target=embedded }

{ i8086-embedded ends a line with #10 and separates directories with '/', as
  the other embedded targets do: the line breaks of a multi-line string
  literal (which follow the compiler's target record) and the System unit's
  constants must say the same. }

unit tlineend1;

{$modeswitch multilinestrings}

interface

implementation

const
  ML = `a
b`;

type
  { each range is empty, which is an error, unless its constant is right }
  TMultiLineIsLF = 1..Ord(ML = 'a'#10'b');
  TMultiLineIsLineEnding = 1..Ord(ML = 'a' + LineEnding + 'b');
  TSLineBreakIsLF = 1..Ord(sLineBreak = #10);
  TDirectorySeparatorIsSlash = 1..Ord(DirectorySeparator = '/');

end.
