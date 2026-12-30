{$MODE OBJFPC}
{$M+}

{ Test disabling generation of RTTI: no extra RTTI }

unit utcrtti13;

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.TypInfo, System.SysUtils, System.PUnit, utrtl, uexrttiutil;
{$ELSE FPC_DOTTEDUNITS}
uses
  TypInfo, SysUtils, punit, utrtl, uexrttiutil;
{$ENDIF FPC_DOTTEDUNITS}

Type
  {$RTTI EXPLICIT
        PROPERTIES([])
        FIELDS([])
        METHODS([])}

  { TFieldRTTI }

  TFieldRTTI = Class
  private
    FPrivateA: Integer;
    Property PrivateA : Integer Read FPrivateA Write FPrivateA;
  strict private
    FPrivateB: Integer;
    Property PrivateB : Integer Read FPrivateB Write FPrivateB;
  Protected
    FProtectedA: Integer;
    Property ProtectedA : Integer Read FProtectedA Write FProtectedA;
  Strict Protected
    FProtectedB: Integer;
    Property ProtectedB : Integer Read FProtectedB Write FProtectedB;
  Public
    FPublicA: Integer;
    FPublicB: Integer;
    FPublishedA: Integer;
    FPublishedB: Integer;
    Property PublicA : Integer Read FPublicA Write FPublicA;
    Property PublicB : Integer Read FPublicA Write FPublicB;
  Published
    Property PublishedA : Integer Read FPublishedA Write FPublishedA;
    Property PublishedB : Integer Read FPublishedA Write FPublishedB;
  end;

  { TMethodClassRTTI }

  TMethodClassRTTI = Class (TObject)
  private
    Procedure PrivateMethodA;
  strict private
    Procedure PrivateMethodB; virtual;
  private
    Procedure PrivateMethodC; virtual; abstract;
  protected
    Procedure ProtectedMethodA;
  strict protected
    Procedure ProtectedMethodB; virtual;
  protected
    Procedure ProtectedMethodC; virtual; abstract;
  public
    Procedure PublicMethodA;
    Procedure PublicMethodB; virtual;
    Procedure PublicMethodC; virtual; abstract;
  published
    Procedure PublishedMethodA;
    Procedure PublishedMethodB; virtual;
    Procedure PublishedMethodC; virtual; abstract;
  end;

Implementation

{ TMethodClassRTTI }

procedure TMethodClassRTTI.PrivateMethodA;
begin

end;

procedure TMethodClassRTTI.PrivateMethodB;
begin

end;

procedure TMethodClassRTTI.ProtectedMethodA;
begin

end;

procedure TMethodClassRTTI.ProtectedMethodB;
begin

end;

procedure TMethodClassRTTI.PublicMethodA;
begin

end;

procedure TMethodClassRTTI.PublicMethodB;
begin

end;

procedure TMethodClassRTTI.PublishedMethodA;
begin

end;

procedure TMethodClassRTTI.PublishedMethodB;
begin

end;


Function TestProperties : TTestString;

Var
  A : PPropListEx;
  AL : PPropList;
  aCount : Integer;

begin
  Result:='';
  aCount:=GetPropListEx(TFieldRTTI,A);
  try
    AssertEquals('Property Count',0,aCount);
  finally
    Freemem(A);
  end;
  // Check that legacy property info is still there
  aCount:=GetPropList(TFieldRTTI,AL);
  try
    AssertEquals('Legacy property Count',2,aCount);
  finally
    Freemem(A);
  end;
end;

function TestClassFields : TTestString;

Var
  A : PExtendedFieldInfoTable;
  aCount : Integer;

begin
  Result:='';
  aCount:=GetFieldList(TFieldRTTI,A);
  AssertEquals('Total field Count',0,aCount);
  FreeMem(A);
end;


function TestClassMethods : TTestString;

Var
  A : PExtendedMethodInfoTable;
  aCount : Integer;

begin
  Result:='';
  aCount:=GetMethodList(TMethodClassRTTI,A,[]);
  AssertEquals('Full method Count',0,aCount);
  FreeMem(A);
end;

Procedure RegisterTests;

begin
  RTTITest('TestNoExtendedRTTIProperties',@TestProperties);
  RTTITest('TestNoExtendedRTTIFields',@TestClassFields);
  RTTITest('TestNoExtendedRTTIClassMethods',@TestClassMethods);
end;

initialization
  RegisterTests;
end.
