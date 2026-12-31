{ Tests for ParamStr in a mode where String is UnicodeString }
unit utparamstr;

{$mode delphiunicode}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

procedure TestParamStr;

begin
  AssertTrue('Size of a character',SizeOf(ParamStr(0)[1])=2);
  AssertTrue('Change extension',ExtractFileExt(ChangeFileExt(ParamStr(0),'.map'))='.map');
end;


begin
  SysUtilsTest('ParamStrUnicode',TestParamStr);
end.
