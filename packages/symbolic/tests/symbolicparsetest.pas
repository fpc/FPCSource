program symbolicparsetest;
{ Compares parsed expressions with the same formula computed by the Math unit,
  and the derivative of lnxp1 with its exact value. }
{$mode objfpc}{$H+}
{$MINFPCONSTPREC 64}
uses Symbolic, Math, Classes, SysUtils;

var
  failures: Integer = 0;

procedure Report(const f: string; x: Double; const got: string; want: Double; ok: Boolean);
begin
  if not ok then
    Inc(failures);
  WriteLn(f:16, '  X=', x:4:1, '  got=', got:12, '  expected=', want:10:6, '  ',
    BoolToStr(ok, 'ok', 'WRONG'));
end;

procedure Check(const f: string; x, want: Double; derivative: Boolean = False);
var
  e, d: TExpression;
  names: TStringList;
  ev: TEvaluator;
  got: Double;
  s: string;
begin
  s := f;
  if derivative then
    s := 'd/dX ' + f;
  try
    e := TExpression.Create(f);
    if derivative then
    begin
      d := e.Derive('X');
      e.Free;
      e := d;
    end;
    names := TStringList.Create;
    names.Add('X');
    ev := TEvaluator.Create(names, e);
    got := ev.Evaluate([x]);
    ev.Free;   { also frees names }
    e.Free;
    Report(s, x, FloatToStrF(got, ffFixed, 18, 6), want,
      Abs(got - want) < 1e-9 * Max(1, Abs(want)));
  except
    on ex: Exception do
      Report(s, x, ex.ClassName, want, False);
  end;
end;

procedure CheckInfix(const f, want: string);
var
  e: TExpression;
  got: string;
begin
  e := TExpression.Create(f);
  e.SimplifyConstants;     { marks the cached infix text as outdated }
  got := e.InfixExpr;
  e.Free;
  if got <> want then
    Inc(failures);
  WriteLn(f:16, '  InfixExpr=', got, '  expected=', want, '  ',
    BoolToStr(got = want, 'ok', 'WRONG'));
end;

begin
  { 1. function names }
  Check('cos(X)', 0.5, Cos(0.5));          { control }
  Check('sqr(X)', 0.5, Sqr(0.5));          { control }
  Check('exp(X)', 0.5, Exp(0.5));          { control }
  Check('ln(X)', 0.5, Ln(0.5));            { control }
  Check('sqrt(X)', 0.5, Sqrt(0.5));
  Check('sinh(X)', 0.5, Sinh(0.5));
  Check('cosh(X)', 0.5, Cosh(0.5));
  Check('tanh(X)', 0.5, Tanh(0.5));
  Check('cotan(X)', 0.5, Cotan(0.5));
  Check('arcsin(X)', 0.5, ArcSin(0.5));
  Check('arccos(X)', 0.5, ArcCos(0.5));
  Check('arctan(X)', 0.5, ArcTan(0.5));
  Check('arcsinh(X)', 0.5, ArcSinh(0.5));
  Check('arccosh(X)', 2.0, ArcCosh(2.0));
  Check('arctanh(X)', 0.5, ArcTanh(0.5));
  Check('log10(X)', 0.5, Log10(0.5));
  Check('log2(X)', 0.5, Log2(0.5));
  Check('lnxp1(X)', 0.5, LnXP1(0.5));
  Check('arctan2(X,2)', 0.5, ArcTan2(0.5, 2));
  Check('hypot(X,4)', 3.0, 5);
  Check('logn(2,X)', 8.0, 3);
  Check('power(X,3)', 2.0, 8);
  Check('power(X+1,3)', 2.0, 27);
  Check('power(X,-1)', 2.0, 0.5);
  { 2. unary minus }
  Check('-(X-3)^2', 1.0, -4);
  Check('-X^2', 3.0, -9);
  Check('-sin(X)', 0.5, -Sin(0.5));
  Check('(-X)^2', 3.0, 9);                 { control }
  Check('X^-2', 2.0, 0.25);                { control }
  Check('2^-X^2', 1.0, 0.5);
  Check('X*-2+1', 3.0, -5);                { control }
  Check('5--X', 3.0, 8);                   { control }
  Check('-X-3', 1.0, -4);                  { control }
  { 3. derivative of lnxp1 }
  Check('lnxp1(X)', 0.5, 1 / 1.5, True);
  Check('lnxp1(X^2)', 0.5, 1 / 1.25, True);
  { 4. conversion back to infix }
  CheckInfix('hypot(X,4)', 'hypot(X,4)');
  CheckInfix('(-X)^2', '(-X)^2');
  WriteLn(failures, ' wrong');
  if failures > 0 then
    Halt(1);
end.
