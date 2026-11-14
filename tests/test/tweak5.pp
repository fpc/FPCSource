{ %NORUN }
{ %OPT=-vw }
{ %EXPECTMSGS=5055 }
{ System.WeakAttribute where it is not honoured is warned about: on a
  dynamic array of interfaces (as on a record's field, a threadvar and a
  static array), whose references stay counted. }
program tweak5;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    [Weak] Many: array of IInterface;
  end;

begin
end.
