unit macroinclude1_ant;

{$mode objfpc}

interface

procedure P(a: longint);
procedure P(const a: string);

implementation

{$i 'Macro a.inc'}
{$i macroinclude1_b.inc}

end.
