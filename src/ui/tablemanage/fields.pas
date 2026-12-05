unit fields;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs,
  Grids, Buttons, StdCtrls,

  IBDatabase, IBXScript, IBSQL,

  umessagedlg,
  SysTables,
  turbocommon,
  fbcommon,
  fbcatalog,
  fsimpleobjextractor,
  uthemeselector,
  confirm_query;


 type
  { TfmFields }

  TTableCreatedEvent = procedure(const ATableName: AnsiString) of object;

  TfmFields = class(TForm)
    bbEdit: TBitBtn;
    bbNew: TBitBtn;
    edDrop: TBitBtn;
    bbRefreshFields: TBitBtn;
    sgFields: TStringGrid;

    procedure bbEditClick(Sender: TObject);
    procedure bbNewClick(Sender: TObject);
    procedure edDropClick(Sender: TObject);
    procedure bbRefreshClick(Sender: TObject);
    procedure sgFieldsDblClick(Sender: TObject);
    procedure FormShow(Sender: TObject);

  private
    FDBIndex: Integer;
    FServerVersion: Word;   // Major*10+Minor, siehe common/fbcatalog.pas
    FTableName: string;
    FNodeInfos: TPNodeInfos;
    FExtractor: TSimpleObjExtractor;
    FConstraintName: string;
    FMode: TTableManageMode;

    { Die Felder, die die Maske gerade zeigt.
      Edit-Phase:   aus der Datenbank gelesen (FillFields).
      Create-Phase: der Entwurf des Anwenders, noch ohne Tabelle.
      In BEIDEN Phasen ist das die einzige Datenquelle des Gitters -
      das Gitter ist nie Datenspeicher, immer nur Anzeige. }
    FFields: TFBFieldDefArray;

    FOnTableCreated: TTableCreatedEvent;

    // "Create Table", die Auto-Increment-Option und der Hinweis auf die
    // weiteren Tabs liegen im Container (TfmTableManage.pnlTop).

    procedure ApplyFieldsMode;
    { Schreibt FFields ins Gitter - der einzige Pfad, der das Gitter fuellt. }
    procedure RenderFields;
    { Oeffnet den Feld-Editor. AIsNew haengt ein Feld an, sonst wird
      FFields[ARow] ersetzt. Liefert True, wenn sich etwas geaendert hat. }
    function  EditFieldInEditor(ARow: Integer; AIsNew: Boolean): Boolean;
    { Klick auf die P-Key-Spalte (nur Create-Phase). }
    procedure sgFieldsClick(Sender: TObject);
    function  ValidateCreate(ACreateGenerator: Boolean): Boolean;
    function  GenerateCreateSQL(var KeyField, GeneratorName: string): string;

    function ExtractTableNameFromCreateSQL(const ASQL: string): string;

    function ExecuteSQL(const Script: string): Boolean;
  public
    procedure Init(ADBIndex: Integer; const ATableName: string;
                   ANodeInfos: TPNodeInfos; AExtractor: TSimpleObjExtractor;
                   Mode: TTableManageMode = tmmEdit);
    procedure SetMode(AMode: TTableManageMode);
    procedure FillFields;

    { Erzeugt die Tabelle aus dem Entwurf. Wird vom Container ausgeloest
      (TfmTableManage.btnCreateTableClick). ACreateGenerator entspricht der
      Checkbox im Container - die Maske kennt sie nicht mehr selbst. }
    procedure CreateTable(ACreateGenerator: Boolean);

    procedure UpdateTableName(const AName: string);

    property OnTableCreated: TTableCreatedEvent read FOnTableCreated write FOnTableCreated;
  end;

implementation

{$R fields.lfm}

uses Main,  NewEditField;

{ TfmFields }

procedure TfmFields.Init(ADBIndex: Integer; const ATableName: string;
  ANodeInfos: TPNodeInfos; AExtractor: TSimpleObjExtractor;
  Mode: TTableManageMode);
var
  VerMajor, VerMinor: Word;
begin
  FDBIndex   := ADBIndex;

  // Serverversion des Ziels - die Typ-Liste haengt davon ab
  ParseFBVersionString(RegisteredDatabases[FDBIndex].RegRec.ServerVersionString,
                       VerMajor, VerMinor);
  FServerVersion := fbcatalog.FBVersionCode(VerMajor, VerMinor);

  FTableName := ATableName;
  FNodeInfos := ANodeInfos;
  FExtractor := AExtractor;
  FMode      := Mode;

  if FMode = tmmEdit then
    Caption := 'Fields: ' + FTableName
  else
    Caption := 'Define Fields';

  // P-Key-Spalte ist im Entwurf klickbar; das Gitter selbst bleibt read-only
  sgFields.OnClick := @sgFieldsClick;

  ApplyFieldsMode;
end;

procedure TfmFields.SetMode(AMode: TTableManageMode);
begin
  if FMode = AMode then
    Exit;

  FMode := AMode;
  ApplyFieldsMode;
end;

procedure TfmFields.ApplyFieldsMode;
begin
  // ------------------------------------------------------------------
  // Gemeinsamer Teil: die Maske sieht in BEIDEN Phasen gleich aus.
  // Das Gitter ist immer nur Anzeige (kein goEditing / goAutoAddRows),
  // Felder werden ausschliesslich im Feld-Editor bearbeitet.
  // ------------------------------------------------------------------
  sgFields.Options := sgFields.Options - [goEditing, goAlwaysShowEditor, goAutoAddRows];

  bbNew.Visible           := True;
  bbEdit.Visible          := True;
  edDrop.Visible          := True;
  bbRefreshFields.Visible := True;
  bbRefreshFields.ShowHint := True;

  // Typ-Picklist der Anzeige-Spalte (die Auswahl passiert im Editor)
  sgFields.Columns[2].PickList.Clear;
  fbcatalog.GetDataTypes(FServerVersion, sgFields.Columns[2].PickList);
  if Assigned(dmSysTables) then
    dmSysTables.GetDomainTypes(FDBIndex, sgFields.Columns[2].PickList);

  sgFields.Top    := 0;
  // "Create Table" und der Hinweis liegen jetzt im Container, unten bleibt
  // nur die Auto-Increment-Option - das Gitter kann hoeher werden.
  sgFields.Height := Self.ClientHeight - 50;

  case FMode of
    tmmCreate:
      begin
        Caption := 'Define Fields';

        // "Create Table", die Auto-Increment-Option und der Hinweis auf die
        // weiteren Tabs gehoeren dem Container und werden dort geschaltet.

        // Vor dem Speichern gibt es nichts aus der Datenbank zu holen
        bbRefreshFields.Enabled := False;
        bbRefreshFields.Hint    := 'Not available before the table is created';

        // Der Entwurf startet leer
        SetLength(FFields, 0);
        RenderFields;
      end;

    tmmEdit:
      begin
        if FTableName <> '' then
          Caption := 'Fields: ' + FTableName
        else
          Caption := 'Fields';

        bbRefreshFields.Enabled := True;
        bbRefreshFields.Hint    := 'Reload the fields from the database';

        FillFields;
      end;
  end;
end;

{ Schreibt FFields ins Gitter. Das ist der EINZIGE Pfad, der das Gitter
  fuellt - dadurch ist die Darstellung in beiden Phasen identisch. }
procedure TfmFields.RenderFields;
var
  i: Integer;
begin
  sgFields.RowCount := 1 + Length(FFields);

  for i := 0 to High(FFields) do
  begin
    // '0' = NOT NULL, '1' = NULL erlaubt (Gitter-Konvention)
    if FFields[i].NotNull then
      sgFields.Cells[8, i + 1] := '0'
    else
      sgFields.Cells[8, i + 1] := '1';

    if FFields[i].IsPrimaryKey then
      sgFields.Cells[0, i + 1] := '1'
    else
      sgFields.Cells[0, i + 1] := '0';

    sgFields.Cells[1,  i + 1] := FFields[i].FieldName;
    sgFields.Cells[2,  i + 1] := FFields[i].FieldType;

    if FFields[i].Size > 0 then
      sgFields.Cells[3, i + 1] := IntToStr(FFields[i].Size);

    if (FFields[i].BaseType = 'DECIMAL') or (FFields[i].BaseType = 'NUMERIC') then
    begin
      sgFields.Cells[4, i + 1] := IntToStr(FFields[i].Precision);
      sgFields.Cells[5, i + 1] := IntToStr(Abs(FFields[i].Scale));
    end;

    sgFields.Cells[6,  i + 1] := FFields[i].CharacterSet;
    sgFields.Cells[7,  i + 1] := FFields[i].Collation;
    sgFields.Cells[9,  i + 1] := FFields[i].DefaultValue;
    sgFields.Cells[10, i + 1] := FFields[i].Description;
  end;
end;

{ Klick auf die P-Key-Spalte. Nur im Entwurf sinnvoll - sobald die Tabelle
  existiert, wird der Primaerschluessel im Primary-Key-Tab verwaltet. }
procedure TfmFields.sgFieldsClick(Sender: TObject);
var
  Row: Integer;
begin
  if FMode <> tmmCreate then
    Exit;

  if (sgFields.Col <> 0) or (sgFields.Row < 1) or (sgFields.Row > Length(FFields)) then
    Exit;

  Row := sgFields.Row;
  FFields[Row - 1].IsPrimaryKey := not FFields[Row - 1].IsPrimaryKey;
  RenderFields;

  if Row < sgFields.RowCount then
    sgFields.Row := Row;
end;

function TfmFields.ValidateCreate(ACreateGenerator: Boolean): Boolean;
var
  i: Integer;
  HasPK: Boolean;
begin
  Result := False;

  if Trim(FTableName) = '' then
  begin
    MsgWarning('You should enter a new table name.');
    Exit;
  end;

  if Length(FFields) = 0 then
  begin
    MsgWarning('You should enter at least one field.');
    Exit;
  end;

  for i := 0 to High(FFields) do
  begin
    if Trim(FFields[i].FieldName) = '' then
    begin
      MsgWarning('You should select a field name for the column number ' +
                 IntToStr(i + 1));
      Exit;
    end;

    if Trim(FFields[i].FieldType) = '' then
    begin
      MsgWarning('You should write a field type for the column: ' +
                 FFields[i].FieldName);
      Exit;
    end;
  end;

  if ACreateGenerator then
  begin
    HasPK := False;
    for i := 0 to High(FFields) do
      if FFields[i].IsPrimaryKey then
      begin
        HasPK := True;
        Break;
      end;

    if not HasPK then
    begin
      MsgWarning('There is no primary key field selected.');
      Exit;
    end;
  end;

  Result := True;
end;

function TfmFields.GenerateCreateSQL(var KeyField, GeneratorName: string): string;
var
  i: Integer;
  FieldLine: string;
  PKey: string;
  TableName: string;
begin
  KeyField := '';
  GeneratorName := '';
  PKey := '';

  TableName := MakeCaseSensitiveAuto(FTableName);

  Result := 'CREATE TABLE ' + TableName + ' (' + LineEnding;

  for i := 0 to High(FFields) do
  begin
    if FFields[i].FieldType = 'UUID' then
      // UUID ist ein CHAR(16) CHARACTER SET OCTETS
      FieldLine := MakeCaseSensitiveAuto(FFields[i].FieldName) +
                   ' CHAR(16) CHARACTER SET OCTETS'
    else
    begin
      FieldLine := MakeCaseSensitiveAuto(FFields[i].FieldName) + ' ' +
                   FFields[i].FieldType;

      if FFields[i].CharacterSet <> '' then
        FieldLine := FieldLine + ' CHARACTER SET ' + FFields[i].CharacterSet;

      if FFields[i].Collation <> '' then
        FieldLine := FieldLine + ' COLLATE ' + FFields[i].Collation;
    end;

    if FFields[i].NotNull then
      FieldLine := FieldLine + ' NOT NULL';

    if FFields[i].DefaultValue <> '' then
      FieldLine := FieldLine + ' DEFAULT ' + FFields[i].DefaultValue;

    if FFields[i].IsPrimaryKey then
    begin
      if PKey <> '' then
        PKey := PKey + ', ';
      PKey := PKey + MakeCaseSensitiveAuto(FFields[i].FieldName);

      if KeyField = '' then
      begin
        KeyField := FFields[i].FieldName;
        GeneratorName := FTableName + '_' + KeyField + '_Gen';
      end;
    end;

    Result := Result + '  ' + FieldLine + ',' + LineEnding;
  end;

  if PKey <> '' then
  begin
    Result := Result + '  CONSTRAINT ' + MakeCaseSensitiveAuto(FTableName + '_PK') +
              ' PRIMARY KEY (' + PKey + ')' + LineEnding;
  end
  else
  begin
    if (Length(Result) > Length(LineEnding)) and
       (Result[Length(Result) - Length(LineEnding)] = ',') then
      Delete(Result, Length(Result) - Length(LineEnding), 1);
  end;

  Result := Result + ');' + LineEnding;
end;

procedure TfmFields.CreateTable(ACreateGenerator: Boolean);
var
  List: TStringList;
  KeyField, GeneratorName, TableName: string;
  FullScript: string;
  ExtractedName: string;
begin
  if not ValidateCreate(ACreateGenerator) then
    Exit;

  TableName := MakeCaseSensitiveAuto(FTableName);

  List := TStringList.Create;
  try
    List.Text := GenerateCreateSQL(KeyField, GeneratorName);

    if ACreateGenerator and (KeyField <> '') then
    begin
      KeyField := MakeCaseSensitiveAuto(KeyField);

      List.Add('');
      List.Add('-- Generator');
      List.Add('CREATE GENERATOR ' + MakeCaseSensitiveAuto(GeneratorName) + ';');
      List.Add('');
      List.Add('-- Trigger');
      List.Add('CREATE TRIGGER ' + MakeCaseSensitiveAuto(GeneratorName) + ' FOR ' + TableName);
      List.Add('ACTIVE BEFORE INSERT POSITION 0');
      List.Add('AS');
      List.Add('BEGIN');
      List.Add('  IF (NEW.' + KeyField + ' IS NULL OR NEW.' + KeyField + ' = 0) THEN');
      List.Add('    NEW.' + KeyField + ' = GEN_ID(' + MakeCaseSensitiveAuto(GeneratorName) + ', 1);');
      List.Add('END;');
    end;

    FullScript := List.Text;

    // Confirm-Query nur beim Create
    if not TfrmConfirmQuery.Execute('Create Table: ' + FTableName, FullScript) then
      Exit;

    ExtractedName := ExtractTableNameFromCreateSQL(FullScript);
    if ExtractedName <> '' then
    begin
      FTableName := ExtractedName;
      UpdateTableName(ExtractedName);
    end;

    if ExecuteSQL(FullScript) then
    begin
      turbocommon.MetaDataChanged := True;

      if Assigned(FOnTableCreated) then
        FOnTableCreated(FTableName);

      MsgBox('Table "' + FTableName + '" created successfully.', mkInfo);

      fmMain.FillObjectRoot(fmMain.tvMain.Selected);
      fmMain.tvMain.Selected.Expand(False);
    end;

  finally
    List.Free;
  end;
end;

// ============================================================
// FillFields — 1:1 übernommen aus TfmTableManage.FillFields
// ============================================================
procedure TfmFields.FillFields;
var
  RawFields: TFBFieldRawArray;
  i: Integer;
  FieldType: string;
  CleanTypeName: string;
  PKFieldsList: TStringList;
  PKIndexName: string;
  TmpConstraintName: AnsiString;
  IsUUID: boolean;
  ArraySuffix: string;
begin
  SetLength(FFields, 0);

  if (FTableName = '') or (not Assigned(FExtractor)) then
  begin
    RenderFields;
    Exit;
  end;

  try
    RawFields := FExtractor.GetTableFieldsRaw(FTableName);
    SetLength(FFields, Length(RawFields));

    for i := 0 to High(RawFields) do
    begin
      FFields[i] := Default(TFBFieldDef);

      // ---------- Field Name ----------
      FFields[i].FieldName := RawFields[i].FieldName;

      // ---------- Field Type ----------
      ArraySuffix := ArrayDimsToSuffix(RawFields[i].ArrayDims);

      if (RawFields[i].FieldSource <> '') and
         (not IsFieldDomainSystemGenerated(RawFields[i].FieldSource)) then
        FieldType := RawFields[i].FieldSource
      else
        FieldType := GetFBTypeName(
          RawFields[i].FieldType,
          RawFields[i].FieldSubType,
          RawFields[i].FieldLength,
          RawFields[i].FieldPrecision,
          RawFields[i].FieldScale,
          RawFields[i].CharacterSetName,
          RawFields[i].CharacterLength
        );

      if ArraySuffix <> '' then
        FieldType := FieldType + ArraySuffix;

      CleanTypeName := GetNameFromSizedTypeName(FieldType);

      // UUID-Erkennung (CHAR(16) OCTETS)
      IsUUID := (CleanTypeName = 'CHAR') and (RawFields[i].FieldLength = 16)
        and (Trim(UpperCase(RawFields[i].CharacterSetName)) = 'OCTETS');

      if IsUUID then
        FieldType := 'UUID';

      if RawFields[i].ComputedSource <> '' then
        FieldType := 'COMPUTED BY (' + RawFields[i].ComputedSource + ')';

      FFields[i].FieldType := FieldType;
      FFields[i].BaseType  := CleanTypeName;

      // ---------- Field Size ----------
      if RawFields[i].FieldType in [CharType, CStringType, VarCharType] then
      begin
        if RawFields[i].CharacterLength > 0 then
          FFields[i].Size := RawFields[i].CharacterLength
        else
          FFields[i].Size := RawFields[i].FieldLength;
      end
      else
        FFields[i].Size := RawFields[i].FieldLength;

      // ---------- Precision / Scale ----------
      if (CleanTypeName = 'DECIMAL') or (CleanTypeName = 'NUMERIC') then
      begin
        FFields[i].Precision := RawFields[i].FieldPrecision;
        FFields[i].Scale     := Abs(RawFields[i].FieldScale);
      end;

      // ---------- Charset ----------
      if (CleanTypeName = 'CHAR') or (CleanTypeName = 'VARCHAR') or IsUUID then
        FFields[i].CharacterSet := RawFields[i].CharacterSetName;

      // ---------- Collation ----------
      if ((CleanTypeName = 'CHAR') or (CleanTypeName = 'VARCHAR')) and (not IsUUID) then
        FFields[i].Collation := RawFields[i].CollationName;

      // ---------- Nullable ----------
      FFields[i].NotNull := RawFields[i].NotNull;

      // ---------- Default / Description ----------
      FFields[i].DefaultValue := ExtractDefaultValue(RawFields[i].DefaultSource);
      FFields[i].Description  := RawFields[i].Description;
    end;

    // ---------- Primary-Key Marker ----------
    PKFieldsList := TStringList.Create;
    try
      PKIndexName := FExtractor.GetPrimaryKeyIndexName(FTableName, TmpConstraintName);
      FConstraintName := TmpConstraintName;

      if PKIndexName <> '' then
        FExtractor.GetConstraintFields(PKIndexName, PKFieldsList);

      for i := 0 to High(FFields) do
        FFields[i].IsPrimaryKey := PKFieldsList.IndexOf(FFields[i].FieldName) <> -1;
    finally
      PKFieldsList.Free;
    end;

  except
    on E: Exception do
      MsgError('Error while reading table fields: ' + E.Message);
  end;

  RenderFields;
end;

// ============================================================
// Edit — Doppelklick oder Button
// ============================================================
{ Oeffnet den Feld-Editor.

  Create-Phase: der Editor laeuft im Offline-Modus - er fuehrt nichts aus,
                sondern liefert die fertige Felddefinition zurueck, die hier
                in FFields landet.
  Edit-Phase:   der Editor arbeitet wie bisher gegen die Tabelle und laedt
                anschliessend ueber bbRefreshFields neu.

  In beiden Phasen ist die Bedienung identisch: Grid read-only,
  Felder ausschliesslich ueber diesen Dialog. }
function TfmFields.EditFieldInEditor(ARow: Integer; AIsNew: Boolean): Boolean;
var
  Dlg: TfmNewEditField;
  Def: TFBFieldDef;
  KeepPK: Boolean;
  DlgMode: TFormMode;
begin
  Result := False;

  if AIsNew or (ARow < 0) or (ARow > High(FFields)) then
  begin
    Def    := Default(TFBFieldDef);
    AIsNew := True;
    ARow   := -1;
  end
  else
    Def := FFields[ARow];

  KeepPK := Def.IsPrimaryKey;

  // Dialogmodus:
  //   Entwurf (Create-Phase)  -> immer foNew, damit der Anwender alles
  //                              aendern darf, solange nichts gespeichert ist.
  //   Edit-Phase, neues Feld  -> foNew
  //   Edit-Phase, bestehendes -> foEdit (Typ und Name gesperrt, wie bisher)
  if (FMode = tmmCreate) or AIsNew then
    DlgMode := foNew
  else
    DlgMode := foEdit;

  Dlg := TfmNewEditField.Create(nil);
  try
    Dlg.Init(FDBIndex, FTableName, DlgMode,
      Def.FieldName, Def.FieldType, Def.CharacterSet, Def.Collation,
      Def.DefaultValue, Def.Description,
      Def.Size, Def.Precision, Def.Scale, 0,
      not Def.NotNull, bbRefreshFields, FExtractor);

    Dlg.OfflineMode := (FMode = tmmCreate);
    Dlg.ResultOK    := False;

    if AIsNew then
      Dlg.Caption := 'Add new field'
    else
      Dlg.Caption := 'Edit field: ' + Def.FieldName;

    Dlg.ShowModal;

    if FMode = tmmCreate then
    begin
      // Es gibt noch keine Tabelle - nur den Entwurf uebernehmen
      if not Dlg.ResultOK then
        Exit;

      Def := Dlg.ResultField;
      Def.IsPrimaryKey := KeepPK;

      if AIsNew then
      begin
        SetLength(FFields, Length(FFields) + 1);
        FFields[High(FFields)] := Def;
      end
      else
        FFields[ARow] := Def;

      RenderFields;
      Result := True;
    end
    else
    begin
      // Der Editor hat das DDL ausgefuehrt; der Baum und das Gitter
      // werden ueber bbRefreshFields -> FillFields nachgezogen.
      FillFields;
      Result := True;
    end;
  finally
    Dlg.Free;
  end;
end;

procedure TfmFields.bbNewClick(Sender: TObject);
begin
  EditFieldInEditor(-1, True);
end;

procedure TfmFields.bbEditClick(Sender: TObject);
begin
  if (sgFields.Row < 1) or (sgFields.Row > Length(FFields)) then
    Exit;

  EditFieldInEditor(sgFields.Row - 1, False);
end;

// ============================================================
// Drop Field
// ============================================================
procedure TfmFields.edDropClick(Sender: TObject);
var
  FieldName: string;
  SQL: string;
  Idx, i: Integer;
begin
  if (sgFields.Row < 1) or (sgFields.Row > Length(FFields)) then
    Exit;

  Idx       := sgFields.Row - 1;
  FieldName := FFields[Idx].FieldName;

  if FMode = tmmCreate then
  begin
    // Entwurf: nur aus der Liste nehmen, es gibt noch keine Tabelle
    if not MsgConfirm(
       'Do you really want to remove the field "' + FieldName + '" ' +
       'from the new table?',
       mkWarning) then
      Exit;

    for i := Idx to High(FFields) - 1 do
      FFields[i] := FFields[i + 1];
    SetLength(FFields, Length(FFields) - 1);

    RenderFields;
    Exit;
  end;

  if not MsgConfirm(
     'Do you really want to drop the field "' + FieldName + '" including its data?' +
     sLineBreak + sLineBreak +
     'This action cannot be undone.',
     mkWarning) then
    Exit;

  SQL := 'ALTER TABLE ' + MakeCaseSensitiveAuto(FTableName) +
         ' DROP ' + MakeCaseSensitiveAuto(FieldName);

  if ExecuteSQL(SQL) then
  begin
    turbocommon.MetaDataChanged := True;
    FillFields;
  end;
end;

procedure TfmFields.bbRefreshClick(Sender: TObject);
begin
  FillFields;
end;

procedure TfmFields.sgFieldsDblClick(Sender: TObject);
begin
  // Doppelklick wirkt in beiden Phasen gleich
  if (sgFields.Row < 1) or (sgFields.Row > Length(FFields)) then
    Exit;

  bbEditClick(Sender);
end;


procedure TfmFields.FormShow(Sender: TObject);
begin
  if FMode = tmmEdit then
    FillFields
  else
    RenderFields;

  frmThemeSelector.btnApplyClick(Self);
end;

procedure TfmFields.UpdateTableName(const AName: string);
begin
  FTableName := Trim(AName);
end;

function TfmFields.ExtractTableNameFromCreateSQL(const ASQL: string): string;
var
  S, Token: string;
  P, StartPos: Integer;
begin
  Result := '';
  S := UpperCase(ASQL);

  P := Pos('CREATE TABLE', S);
  if P = 0 then
    Exit;

  // hinter "CREATE TABLE" weiter
  StartPos := P + Length('CREATE TABLE');
  while (StartPos <= Length(ASQL)) and (ASQL[StartPos] in [' ', #9, #10, #13]) do
    Inc(StartPos);

  if StartPos > Length(ASQL) then
    Exit;

  // optionalen Schema-Punkt überspringen (z.B. SCHEMA.TABLENAME)
  Token := '';
  P := StartPos;
  while (P <= Length(ASQL)) and (ASQL[P] in ['A'..'Z', 'a'..'z', '0'..'9', '_', '$', '"', '.']) do
  begin
    Token := Token + ASQL[P];
    Inc(P);
  end;

  // nur den letzten Teil nach dem Punkt nehmen (Tabellenname)
  if Pos('.', Token) > 0 then
    Token := Copy(Token, LastDelimiter('.', Token) + 1, MaxInt);

  // Anführungszeichen entfernen
  Result := AnsiDequotedStr(Token, '"');
  if Result = Token then
    Result := Trim(Token);
end;

function TfmFields.ExecuteSQL(const Script: string): Boolean;
var
  Tr: TIBTransaction;
  ScriptEngine: TIBXScript;
  Lines: TStringList;
begin
  Result := False;

  if not RegisteredDatabases[FDBIndex].IBDatabase.Connected then
  begin
    MsgError('Database is not connected.');
    Exit;
  end;

  Tr := TIBTransaction.Create(nil);
  ScriptEngine := TIBXScript.Create(nil);
  Lines := TStringList.Create;
  try
    Tr.DefaultDatabase := RegisteredDatabases[FDBIndex].IBDatabase;
    Tr.Params.Clear;
    Tr.Params.Assign(RegisteredDatabases[FDBIndex].IBTransaction.Params);

    ScriptEngine.Transaction := Tr;
    ScriptEngine.Database    := RegisteredDatabases[FDBIndex].IBDatabase;

    Lines.Text := Script;

    try
      if not Tr.InTransaction then
        Tr.StartTransaction;

      ScriptEngine.ExecSQLScript(Lines.Text);

      if Tr.InTransaction then
        Tr.Commit;

      Result := True;
    except
      on E: Exception do
      begin
        if Tr.InTransaction then
          Tr.Rollback;
        MsgError('Error while executing SQL:' + sLineBreak + sLineBreak + E.Message);
        Result := False;
      end;
    end;

  finally
    Lines.Free;
    ScriptEngine.Free;
    Tr.Free;
  end;
end;

end.
