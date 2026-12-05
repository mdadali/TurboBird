unit generator_deps;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  IB,
  IBDatabase,
  IBQuery;

// Liefert eine lesbare Liste aller Objekte, die von der Sequenz abhaengen
// (eine Zeile pro Objekt, z.B. 'Trigger "X" on "T"'). Leer = keine Abhaengigkeit.
function GetGeneratorDeps(const AConn: TIBDatabase; const AGeneratorName: string): string;

// Namen der abhaengigen "echten" Trigger (ohne die internen Trigger von
// CHECK-Constraints). Der Aufrufer muss die Liste freigeben.
function GetGeneratorDepTriggerNames(const AConn: TIBDatabase; const AGeneratorName: string): TStringList;

implementation

// Der Name in RDB$DEPENDENCIES steht ohne Quotes; ein evtl. gequoteter
// Anzeigename muss dafuer abgestreift werden.
function RawGeneratorName(const AName: string): string;
var
  S: string;
begin
  S := Trim(AName);
  if (Length(S) >= 2) and (S[1] = '"') and (S[Length(S)] = '"') then
    S := Copy(S, 2, Length(S) - 2);
  Result := S;
end;

// RDB$DEPENDENT_TYPE-Werte (empirisch gegen FB 5/6 geprueft).
function DependentTypeName(AType: Integer): string;
begin
  case AType of
    0:  Result := 'Table';
    1:  Result := 'View';
    2:  Result := 'Trigger';
    3:  Result := 'Computed field';
    4:  Result := 'Check constraint';
    5:  Result := 'Procedure';
    6:  Result := 'Expression index';
    7:  Result := 'Exception';
    9:  Result := 'Field';
    10: Result := 'Index';
    11: Result := 'Package';
    12: Result := 'Package body';
    13: Result := 'UDF';
  else
    Result := 'Object(type ' + IntToStr(AType) + ')';
  end;
end;

// Gemeinsame Basisabfrage: alles, was von dieser Sequenz abhaengt.
// RDB$DEPENDENCIES ist die autoritative Quelle — ein Quelltext-Scan waere
// falsch, weil GEN_ID() dort je nach Firebird-Version gar nicht auftaucht.
const
  DepBaseSQL =
    'SELECT TRIM(d.RDB$DEPENDENT_NAME) AS OBJ_NAME, ' +
    '       d.RDB$DEPENDENT_TYPE AS OBJ_TYPE, ' +
    '       TRIM(t.RDB$RELATION_NAME) AS REL_NAME, ' +
    '       CASE WHEN EXISTS (SELECT 1 FROM RDB$CHECK_CONSTRAINTS c ' +
    '                         WHERE c.RDB$TRIGGER_NAME = d.RDB$DEPENDENT_NAME) ' +
    '            THEN 1 ELSE 0 END AS IS_CHECK_TRG ' +
    'FROM RDB$DEPENDENCIES d ' +
    'LEFT JOIN RDB$TRIGGERS t ON t.RDB$TRIGGER_NAME = d.RDB$DEPENDENT_NAME ' +
    'WHERE d.RDB$DEPENDED_ON_NAME = :GENNAME AND d.RDB$DEPENDED_ON_TYPE = 14 ' +
    'ORDER BY d.RDB$DEPENDENT_TYPE, d.RDB$DEPENDENT_NAME';

function GetGeneratorDeps(const AConn: TIBDatabase; const AGeneratorName: string): string;
var
  Q: TIBQuery;
  Lines: TStringList;
  RawName, ObjName, RelName, Line: string;
  DepType: Integer;
begin
  Result := '';
  RawName := RawGeneratorName(AGeneratorName);
  if (AConn = nil) or (RawName = '') then
    Exit;

  Lines := TStringList.Create;
  Q := TIBQuery.Create(nil);
  try
    Q.AllowAutoActivateTransaction := True;
    Q.Database := AConn;
    Q.SQL.Text := DepBaseSQL;
    Q.ParamByName('GENNAME').AsString := RawName;
    Q.Open;
    while not Q.EOF do
    begin
      ObjName := Trim(Q.FieldByName('OBJ_NAME').AsString);
      DepType := Q.FieldByName('OBJ_TYPE').AsInteger;
      RelName := Trim(Q.FieldByName('REL_NAME').AsString);

      if (DepType = 2) and (Q.FieldByName('IS_CHECK_TRG').AsInteger = 1) then
        Line := 'Check constraint (via trigger "' + ObjName + '")'
      else
        Line := DependentTypeName(DepType) + ' "' + ObjName + '"';

      if RelName <> '' then
        Line := Line + ' on "' + RelName + '"';

      Lines.Add(Line);
      Q.Next;
    end;
    Q.Close;
    Result := Trim(Lines.Text);
  finally
    Q.Free;
    Lines.Free;
  end;
end;

function GetGeneratorDepTriggerNames(const AConn: TIBDatabase; const AGeneratorName: string): TStringList;
var
  Q: TIBQuery;
  RawName: string;
begin
  Result := TStringList.Create;
  RawName := RawGeneratorName(AGeneratorName);
  if (AConn = nil) or (RawName = '') then
    Exit;

  Q := TIBQuery.Create(nil);
  try
    Q.AllowAutoActivateTransaction := True;
    Q.Database := AConn;
    Q.SQL.Text := DepBaseSQL;
    Q.ParamByName('GENNAME').AsString := RawName;
    Q.Open;
    while not Q.EOF do
    begin
      // Nur echte Trigger — die internen Trigger von CHECK-Constraints
      // duerfen NICHT einfach weggeworfen werden.
      if (Q.FieldByName('OBJ_TYPE').AsInteger = 2) and
         (Q.FieldByName('IS_CHECK_TRG').AsInteger = 0) then
        Result.Add(Trim(Q.FieldByName('OBJ_NAME').AsString));
      Q.Next;
    end;
    Q.Close;
  finally
    Q.Free;
  end;
end;

end.
