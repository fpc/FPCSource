{ %cpu=i8086 }
{ %target=embedded }

{ i8086-embedded ends a line with #13#10 and separates directories with '\',
  as the compiler's target record (which multi-line string literals follow)
  and a PC console do: the System unit's constants must say the same. }

unit tlineend1;

interface

implementation

type
  { each range is empty, which is an error, unless its constant is right }
  TLineEndingIsCRLF = 1..Ord(LineEnding = #13#10);
  TSLineBreakIsCRLF = 1..Ord(sLineBreak = #13#10);
  TDirectorySeparatorIsBackslash = 1..Ord(DirectorySeparator = '\');

end.
