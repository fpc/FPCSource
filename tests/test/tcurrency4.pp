{ Currency combined with a real operand: the type of the real operand
  (e.g. a single constant) must not lower the precision of the operation }
program tcurrency4;

{$mode objfpc}

var
  c, r: Currency;
  d: Double;
  s: Single;
  errors: longint;

procedure check(const what: string; got, expected: Currency; code: longint);
begin
  if got <> expected then
    begin
      writeln('FAIL ', what, ': got ', got:0:4, ', expected ', expected:0:4);
      if errors = 0 then
        errors := code;
    end;
end;

begin
  errors := 0;

  { literals exactly representable as single }
  c := 1600;
  r := c + 190.00;
  check('c + 190.00', r, 1790, 1);
  r := c + 190.00 + 19.00 + 95.00;
  check('c + 190.00 + 19.00 + 95.00', r, 1904, 2);
  r := 190.00 + c;
  check('190.00 + c', r, 1790, 3);
  r := c - 5.0;
  check('c - 5.0', r, 1595, 4);
  r := c * 19.0;
  check('c * 19.0', r, 30400, 5);

  { a literal that is not exactly representable as single }
  r := c + 190.1;
  check('c + 190.1', r, 1790.1, 6);

  { variables }
  d := 190.0;
  r := c + d;
  check('c + double', r, 1790, 7);
  s := 190.0;
  r := c + s;
  check('c + single', r, 1790, 8);

  { a value that needs more than the 24 bits of a single mantissa }
  c := 123456.7891;
  r := c + 1.0;
  check('123456.7891 + 1.0', r, 123457.7891, 9);
  s := 1.0;
  r := c + s;
  check('123456.7891 + single 1.0', r, 123457.7891, 10);
  r := c * 2.0;
  check('123456.7891 * 2.0', r, 246913.5782, 11);
  r := c / 4.0;
  check('123456.7891 / 4.0', r, 30864.1973, 12);
  r := c / 0.5;
  check('123456.7891 / 0.5', r, 246913.5782, 13);

  if errors <> 0 then
    halt(errors);
  writeln('ok');
end.
