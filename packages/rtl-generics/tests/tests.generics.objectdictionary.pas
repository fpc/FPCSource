{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Tests of TObjectDictionary<TKey, TValue> of Generics.Collections: it is a
    TDictionary<TKey, TValue>, and it frees what it owns

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit tests.generics.objectdictionary;

{$mode delphi}

interface

uses
  fpcunit, testregistry, SysUtils,
  Generics.Defaults, Generics.Collections;

type
  TOwned = class
  public
    destructor Destroy; override;
  end;

  TOwnedDictionary = TDictionary<string, TOwned>;
  TOwningDictionary = TObjectDictionary<string, TOwned>;
  TKeyDictionary = TDictionary<TOwned, Integer>;
  TOwningKeyDictionary = TObjectDictionary<TOwned, Integer>;
  TPairDictionary = TDictionary<TOwned, TOwned>;
  TOwningPairDictionary = TObjectDictionary<TOwned, TOwned>;

  TTestObjectDictionary = class(TTestCase)
  private
    procedure CheckValues(ADictionary: TOwnedDictionary; AOwned: Boolean);
    procedure CheckKeys(ADictionary: TKeyDictionary);
    procedure CheckPairs(ADictionary: TPairDictionary);
    procedure CheckComparer(ADictionary: TOwnedDictionary);
    procedure CheckFreed(const AStep: string; AExpected: Integer);
    procedure OwnIntegerKeys;
    procedure OwnBothCapacity;
    procedure OwnIntegerValuesComparer;
    procedure OwnIntegerValuesCapacityComparer;
  protected
    procedure SetUp; override;
  published
    procedure TestOwnsValues;
    procedure TestOwnsValuesCapacity;
    procedure TestOwnsValuesComparer;
    procedure TestOwnsValuesCapacityComparer;
    procedure TestOwnsNothing;
    procedure TestInheritedConstructor;
    procedure TestOwnsKeys;
    procedure TestOwnsBoth;
    procedure TestComparer;
    procedure TestOwnsNonObjects;
    procedure TestNonObjectsNotOwned;
  end;

implementation

var
  gFreed: Integer;

destructor TOwned.Destroy;
begin
  Inc(gFreed);
  inherited;
end;

{ TTestObjectDictionary }

procedure TTestObjectDictionary.SetUp;
begin
  gFreed := 0;
end;

procedure TTestObjectDictionary.CheckFreed(const AStep: string; AExpected: Integer);
begin
  AssertEquals('freed after ' + AStep, AExpected, gFreed);
end;

procedure TTestObjectDictionary.CheckValues(ADictionary: TOwnedDictionary; AOwned: Boolean);
var
  LValues: array[0..4] of TOwned;
  LIdx, LOne: Integer;
begin
  LOne := Ord(AOwned);
  for LIdx := Low(LValues) to High(LValues) do
    LValues[LIdx] := TOwned.Create;
  try
    AssertTrue('class', ADictionary is TOwningDictionary);
    ADictionary.Add('first', LValues[0]);
    ADictionary.Add('second', LValues[1]);
    ADictionary.Add('third', LValues[2]);
    CheckFreed('Add', 0);
    ADictionary.AddOrSetValue('second', LValues[3]);
    CheckFreed('AddOrSetValue', LOne);
    ADictionary.Remove('first');
    CheckFreed('Remove', 2 * LOne);
    AssertSame('extracted', LValues[2], ADictionary.ExtractPair('third').Value);
    CheckFreed('ExtractPair', 2 * LOne);
    ADictionary.Clear;
    CheckFreed('Clear', 3 * LOne);
    ADictionary.Add('last', LValues[4]);
  finally
    ADictionary.Free;
  end;
  CheckFreed('Free', 4 * LOne);
  LValues[2].Free;
  if not AOwned then
  begin
    LValues[0].Free;
    LValues[1].Free;
    LValues[3].Free;
    LValues[4].Free;
  end;
end;

procedure TTestObjectDictionary.CheckKeys(ADictionary: TKeyDictionary);
var
  LFirst, LThird: TOwned;
begin
  LFirst := TOwned.Create;
  LThird := TOwned.Create;
  try
    ADictionary.Add(LFirst, 1);
    ADictionary.Add(TOwned.Create, 2);
    ADictionary.Add(LThird, 3);
    CheckFreed('Add', 0);
    ADictionary.AddOrSetValue(LFirst, 3);
    CheckFreed('AddOrSetValue', 0);
    ADictionary.Remove(LFirst);
    CheckFreed('Remove', 1);
    AssertSame('extracted', LThird, ADictionary.ExtractPair(LThird).Key);
    CheckFreed('ExtractPair', 1);
  finally
    ADictionary.Free;
  end;
  CheckFreed('Free', 2);
  LThird.Free;
end;

procedure TTestObjectDictionary.CheckPairs(ADictionary: TPairDictionary);
var
  LFirst: TOwned;
begin
  LFirst := TOwned.Create;
  try
    ADictionary.Add(LFirst, TOwned.Create);
    ADictionary.Add(TOwned.Create, TOwned.Create);
    ADictionary.Remove(LFirst);
    CheckFreed('Remove', 2);
  finally
    ADictionary.Free;
  end;
  CheckFreed('Free', 4);
end;

// The keys are compared without case only if the constructor takes the comparer
procedure TTestObjectDictionary.CheckComparer(ADictionary: TOwnedDictionary);
begin
  try
    ADictionary.Add('one', TOwned.Create);
    AssertTrue('comparer', ADictionary.ContainsKey('ONE'));
  finally
    ADictionary.Free;
  end;
  CheckFreed('Free', 1);
end;

procedure TTestObjectDictionary.TestOwnsValues;
begin
  CheckValues(TOwningDictionary.Create([doOwnsValues]), True);
end;

procedure TTestObjectDictionary.TestOwnsValuesCapacity;
begin
  CheckValues(TOwningDictionary.Create([doOwnsValues], 10), True);
end;

procedure TTestObjectDictionary.TestOwnsValuesComparer;
begin
  CheckValues(TOwningDictionary.Create([doOwnsValues], TEqualityComparer<string>.Default), True);
end;

procedure TTestObjectDictionary.TestOwnsValuesCapacityComparer;
begin
  CheckValues(TOwningDictionary.Create([doOwnsValues], 10, TEqualityComparer<string>.Default), True);
end;

procedure TTestObjectDictionary.TestOwnsNothing;
begin
  CheckValues(TOwningDictionary.Create([]), False);
end;

procedure TTestObjectDictionary.TestInheritedConstructor;
begin
  CheckValues(TOwningDictionary.Create, False);
end;

procedure TTestObjectDictionary.TestOwnsKeys;
begin
  CheckKeys(TOwningKeyDictionary.Create([doOwnsKeys]));
end;

procedure TTestObjectDictionary.TestOwnsBoth;
begin
  CheckPairs(TOwningPairDictionary.Create([doOwnsKeys, doOwnsValues]));
end;

procedure TTestObjectDictionary.TestComparer;
begin
  CheckComparer(TOwningDictionary.Create([doOwnsValues], TIStringComparer.Ordinal));
  gFreed := 0;
  CheckComparer(TOwningDictionary.Create([doOwnsValues], 10, TIStringComparer.Ordinal));
end;

procedure TTestObjectDictionary.OwnIntegerKeys;
begin
  TObjectDictionary<Integer, TOwned>.Create([doOwnsKeys]).Free;
end;

procedure TTestObjectDictionary.OwnBothCapacity;
begin
  TOwningDictionary.Create([doOwnsKeys, doOwnsValues], 4).Free;
end;

procedure TTestObjectDictionary.OwnIntegerValuesComparer;
begin
  TOwningKeyDictionary.Create([doOwnsValues], TEqualityComparer<TOwned>.Default).Free;
end;

procedure TTestObjectDictionary.OwnIntegerValuesCapacityComparer;
begin
  TOwningKeyDictionary.Create([doOwnsValues], 4, TEqualityComparer<TOwned>.Default).Free;
end;

procedure TTestObjectDictionary.TestOwnsNonObjects;
begin
  AssertException('keys', EInvalidCast, OwnIntegerKeys);
  AssertException('string keys and values, capacity', EInvalidCast, OwnBothCapacity);
  AssertException('values, comparer', EInvalidCast, OwnIntegerValuesComparer);
  AssertException('values, capacity and comparer', EInvalidCast, OwnIntegerValuesCapacityComparer);
end;

procedure TTestObjectDictionary.TestNonObjectsNotOwned;
var
  LDictionary: TObjectDictionary<Integer, NativeUInt>;
begin
  LDictionary := TObjectDictionary<Integer, NativeUInt>.Create([]);
  try
    LDictionary.Add(1, 2);
    LDictionary.Remove(1);
    AssertEquals('count', 0, LDictionary.Count);
  finally
    LDictionary.Free;
  end;
end;

begin
  RegisterTest(TTestObjectDictionary);
end.
