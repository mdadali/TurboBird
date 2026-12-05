unit NewEditField;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FileUtil, LResources, Forms, Controls, Graphics, Dialogs,
  StdCtrls, Spin, Buttons,

  IBSQL, IBDatabase, IBXScript,

  confirm_query,
  umessagedlg,
  turbocommon,
  fbcommon,
  fbcatalog,
  fsimpleobjextractor,
  uthemeselector;

type
  TFormMode = (foNew, foEdit);

  { TfmNewEditField }

  TfmNewEditField = class(TForm)
    bbAdd: TBitBtn;
    bbGenUUID: TBitBtn;
    bbCancel: TBitBtn;
    cbCharset: TComboBox;
    cbCollation: TComboBox;
    cbType: TComboBox;
    cxAllowNull: TCheckBox;
    edDefault: TEdit;
    memoDescription: TMemo;
    edFieldName: TEdit;
    GroupBoxMain: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    lblCharset: TLabel;
    lblCollation: TLabel;
    seOrder: TSpinEdit;
    sePrecision: TSpinEdit;
    seScale: TSpinEdit;
    seSize: TSpinEdit;
    procedure bbAddClick(Sender: TObject);
    procedure bbCancelClick(Sender: TObject);
    procedure bbGenUUIDClick(Sender: TObject);
    procedure cbCharsetEditingDone(Sender: TObject);
    procedure cbTypeChange(Sender: TObject);
    procedure cbTypeEditingDone(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FDBIndex: Integer;
    FServerVersion: Word;   // Major*10+Minor, siehe common/fbcatalog.pas
    FTableName: string;
    FFormMode: TFormMode;
    FExtractor: TSimpleObjExtractor;
    FRefreshButton: TBitBtn;
    function NeedsFieldAlter: Boolean;
    function HasFieldTypeChanged: Boolean;
    function HasCharsetChanged: Boolean;
    function HasCollationChanged: Boolean;
    function RequiresFieldRecreation: Boolean;
    function FieldHasNullValues(const AFieldName: string): Boolean;

    function ExecuteSQL(const ASQL: string): Boolean;

    { Baut aus den Steuerelementen eine Felddefinition. Liefert False, wenn
      eine Eingabe ungueltig ist (dann hat die Routine bereits gemeldet). }
    function BuildFieldDef(out AField: TFBFieldDef): Boolean;
  public
    OldFieldName: string;
    OldFieldType: string;
    OldFieldSize: integer;
    OldFieldPrecision: integer;
    OldFieldScale: integer;
    OldAllowNull: Boolean;
    OldOrder: integer;
    OldDefault: string;
    OldCharacterSet: string;
    OldCollation: string;
    OldDescription: string;

    { Offline-Modus: nichts ausfuehren, nur ResultField fuellen.
      Wird beim Anlegen einer Tabelle benutzt (siehe TfmFields). }
    OfflineMode: Boolean;
    ResultOK:    Boolean;
    ResultField: TFBFieldDef;

    procedure Init(dbIndex: Integer; TableName: string; FormMode: TFormMode; FieldName, FieldType, CharacterSet, Collation,
                   DefaultValue, Description: string; Size, Precision, Scale, Order: Integer;
                   AllowNull: Boolean;RefreshButton: TBitBtn; AExtractor: TSimpleObjExtractor);
    procedure EnableDisableControls;
    { public declarations }
  end; 

var
  fmNewEditField: TfmNewEditField;

implementation

{ TfmNewEditField }

uses Main;

function TfmNewEditField.NeedsFieldAlter: Boolean;
begin
  Result :=
    (UpperCase(Trim(edFieldName.Text)) <> OldFieldName) or
    (cbType.Text <> GetNameFromSizedTypeName(OldFieldType)) or
    (seSize.Value <> OldFieldSize) or
    (sePrecision.Value <> OldFieldPrecision) or
    (seScale.Value <> OldFieldScale) or
    (cbCharset.Text <> OldCharacterSet) or
    (cbCollation.Text <> OldCollation) or
    (seOrder.Value <> OldOrder) or
    (cxAllowNull.Checked <> OldAllowNull) or
    (edDefault.Text <> OldDefault) or
    (memoDescription.Text <> OldDescription);
end;

function TfmNewEditField.HasFieldTypeChanged: Boolean;
begin
  if cbType.Text <> GetNameFromSizedTypeName(OldFieldType) then
    Exit(True);

  if (cbType.Text = 'NUMERIC') or (cbType.Text = 'DECIMAL') then
  begin
    Result := (sePrecision.Value <> OldFieldPrecision) or (seScale.Value <> OldFieldScale);
    Exit;
  end;

  if (cbType.Text = 'CHAR') or (cbType.Text = 'VARCHAR') or (cbType.Text = 'CSTRING') then
  begin
    Result := seSize.Value <> OldFieldSize;
    Exit;
  end;

  // UUID is handled separately
  Result := False;
end;

function TfmNewEditField.HasCharsetChanged: Boolean;
begin
  Result := (cbCharset.Text <> OldCharacterSet);
end;

function TfmNewEditField.HasCollationChanged: Boolean;
begin
  Result := (cbCollation.Text <> OldCollation);
end;

function TfmNewEditField.RequiresFieldRecreation: Boolean;
begin
  // Charset oder Collation Änderung → außer bei UUID
  Result := ((HasCharsetChanged or HasCollationChanged) and not (cbType.Text = 'UUID'));
end;

// ============================================================
// Prüft, ob ein Feld NULL-Werte enthält.
// Wird bei NOT NULL-Setzung auf FB 1.5/2.x benötigt, weil der
// Server dort keine automatische Prüfung durchführt.
// ============================================================
function TfmNewEditField.FieldHasNullValues(const AFieldName: string): Boolean;
var
  Qry: TIBSQL;
begin
  Result := False;
  if not Assigned(FExtractor) then
    Exit;

  Qry := TIBSQL.Create(FExtractor.FIBDatabase);
  try
    Qry.Transaction := FExtractor.FIBTransaction;
    if not Qry.Transaction.InTransaction then
      Qry.Transaction.StartTransaction;

    Qry.SQL.Text :=
      'SELECT COUNT(*) FROM ' + MakeCaseSensitiveAuto(FTableName) + ' ' +
      'WHERE ' + MakeCaseSensitiveAuto(AFieldName) + ' IS NULL';
    Qry.ExecQuery;

    if not Qry.EOF then
      Result := Qry.Fields[0].AsInteger > 0;
  finally
    Qry.Free;
  end;
end;

{ Baut aus den Steuerelementen eine vollstaendige Felddefinition.
  Spiegelt genau die Logik, die frueher direkt in bbAddClick stand - nur
  ohne SQL und ohne Dialog, damit derselbe Editor auch beim Anlegen einer
  Tabelle benutzt werden kann. }
function TfmNewEditField.BuildFieldDef(out AField: TFBFieldDef): Boolean;
var
  BaseType, SizedType: string;
begin
  Result := False;
  AField := Default(TFBFieldDef);

  BaseType := Trim(cbType.Text);
  if BaseType = '' then
  begin
    MsgError('Please select a data type.');
    Exit;
  end;

  if Trim(edFieldName.Text) = '' then
  begin
    MsgError('Please enter a field name.');
    Exit;
  end;

  AField.FieldName   := Trim(edFieldName.Text);
  AField.BaseType    := BaseType;
  AField.NotNull     := not cxAllowNull.Checked;
  AField.Description := memoDescription.Text;

  if BaseType = 'UUID' then
  begin
    // UUID ist ein CHAR(16) CHARACTER SET OCTETS - fest verdrahtet
    AField.FieldType    := 'UUID';
    AField.CharacterSet := '';
    AField.Collation    := '';
  end
  else
  begin
    SizedType := BaseType;

    if (BaseType = 'CHAR') or (BaseType = 'CSTRING') or (BaseType = 'VARCHAR') then
    begin
      SizedType     := SizedType + '(' + IntToStr(seSize.Value) + ')';
      AField.Size   := seSize.Value;
    end
    else if (BaseType = 'DECIMAL') or (BaseType = 'NUMERIC') then
    begin
      SizedType       := SizedType + '(' + IntToStr(sePrecision.Value) + ',' +
                                    IntToStr(seScale.Value) + ')';
      AField.Precision := sePrecision.Value;
      AField.Scale     := seScale.Value;
    end;

    AField.FieldType    := SizedType;
    AField.CharacterSet := Trim(cbCharset.Text);
    AField.Collation    := Trim(cbCollation.Text);
  end;

  // Default-Wert typgerecht formatieren (gleiche Regeln wie bisher)
  if Trim(edDefault.Text) <> '' then
  begin
    try
      if (BaseType = 'INTEGER') or (BaseType = 'SMALLINT') or (BaseType = 'BIGINT') then
        AField.DefaultValue := IntToStr(StrToInt(edDefault.Text))
      else if (BaseType = 'NUMERIC') or (BaseType = 'DECIMAL') or
              (BaseType = 'FLOAT') or (BaseType = 'DOUBLE PRECISION') or
              (BaseType = 'REAL') then
        AField.DefaultValue := StringReplace(
          FloatToStrF(StrToFloat(edDefault.Text), ffGeneral, 15, 0),
          ',', '.', [rfReplaceAll])
      else if (BaseType = 'CHAR') or (BaseType = 'VARCHAR') or (BaseType = 'CSTRING') then
        AField.DefaultValue := QuotedStr(edDefault.Text)
      else
        AField.DefaultValue := Trim(edDefault.Text);
    except
      on E: Exception do
      begin
        MsgError('Invalid default value for field type "' + BaseType + '": ' + E.Message);
        Exit;
      end;
    end;
  end;

  Result := True;
end;

procedure TfmNewEditField.bbAddClick(Sender: TObject);
var
  Line, NewCharset, NewCollation, FieldDef, TempFieldName, BaseType: string;
  Clk: TNotifyEvent;
  TmpFloat: Double;
  TmpInt: Int64;
  TableName, FieldName: string;
  ServerVersionMajor: Word;
  DlgCaption: string;
begin
  // ------------------------------------------------------------------
  // Offline-Modus (Tabelle wird gerade angelegt): nur die Definition
  // bauen und zurueckgeben. Kein Confirm-Dialog, kein SQL - das CREATE
  // TABLE bestaetigt und fuehrt der Aufrufer aus.
  // ------------------------------------------------------------------
  if OfflineMode then
  begin
    ResultOK := False;
    if not BuildFieldDef(ResultField) then
      Exit;

    ResultOK    := True;
    ModalResult := mrOK;
    Exit;
  end;

  if not Assigned(FExtractor) then
  begin
    MsgError('Extractor not initialized.');
    Exit;
  end;

  ServerVersionMajor := RegisteredDatabases[FDBIndex].RegRec.ServerVersionMajor;

  TableName := MakeCaseSensitiveAuto(Trim(FTableName));
  FieldName := MakeCaseSensitiveAuto(Trim(edFieldName.Text));

  if FRefreshButton = nil then
    Clk := nil
  else
    Clk := FRefreshButton.OnClick;

  NewCharset   := cbCharset.Text;
  NewCollation := cbCollation.Text;

  // ============================================================
  // NEW FIELD
  // ============================================================
  if FFormMode = foNew then
  begin
    BaseType := cbType.Text;
    bbGenUUID.Visible := cbType.Text = 'UUID';

    if BaseType = 'UUID' then
      FieldDef := 'CHAR(16) CHARACTER SET OCTETS'
    else
    begin
      FieldDef := BaseType;

      if (FieldDef = 'CHAR') or (FieldDef = 'CSTRING') or (FieldDef = 'VARCHAR') then
        FieldDef := FieldDef + '(' + IntToStr(seSize.Value) + ')';

      if (FieldDef = 'DECIMAL') or (FieldDef = 'NUMERIC') then
        FieldDef := FieldDef + '(' + IntToStr(sePrecision.Value) + ',' +
                    IntToStr(seScale.Value) + ')';

      if NewCharset <> '' then
        FieldDef := FieldDef + ' CHARACTER SET ' + NewCharset;

      if NewCollation <> '' then
        FieldDef := FieldDef + ' COLLATE ' + NewCollation;
    end;

    if Trim(edDefault.Text) <> '' then
    begin
      try
        if (BaseType = 'INTEGER') or (BaseType = 'SMALLINT') or (BaseType = 'BIGINT') then
        begin
          TmpInt := StrToInt(edDefault.Text);
          FieldDef := FieldDef + ' DEFAULT ' + IntToStr(TmpInt);
        end
        else if (BaseType = 'NUMERIC') or (BaseType = 'DECIMAL') or
                (BaseType = 'FLOAT') or (BaseType = 'DOUBLE PRECISION') or
                (BaseType = 'REAL') then
        begin
          TmpFloat := StrToFloat(edDefault.Text);
          FieldDef := FieldDef + ' DEFAULT ' +
            StringReplace(FloatToStrF(TmpFloat, ffGeneral, 15, 0),
                          ',', '.', [rfReplaceAll]);
        end
        else if (BaseType = 'CHAR') or (BaseType = 'VARCHAR') or (BaseType = 'CSTRING') then
          FieldDef := FieldDef + ' DEFAULT ' + QuotedStr(edDefault.Text)
        else
          FieldDef := FieldDef + ' DEFAULT ' + edDefault.Text;
      except
        on E: Exception do
        begin
          MsgError('Invalid default value for field type "' + BaseType + '": ' + E.Message);
          Exit;
        end;
      end;
    end;

    if not cxAllowNull.Checked then
      FieldDef := FieldDef + ' NOT NULL';

    Line := 'ALTER TABLE ' + TableName + ' ADD ' + FieldName + ' ' + FieldDef + ';';

    // Description beim Neuanlegen
    if Trim(memoDescription.Text) <> '' then
    begin
      if ServerVersionMajor >= 2 then
        Line := Line + LineEnding +
                'COMMENT ON COLUMN ' + TableName + '.' + FieldName +
                ' IS ' + LineEnding + FormatMultilineSQLText(memoDescription.Text) + ';'
      else
        Line := Line + LineEnding +
                'UPDATE RDB$RELATION_FIELDS SET RDB$DESCRIPTION = ' +
                FormatMultilineSQLText(memoDescription.Text) + LineEnding +
                'WHERE RDB$RELATION_NAME = ' + QuotedStr(StripQuotes(FTableName)) + LineEnding +
                '  AND RDB$FIELD_NAME = ' + QuotedStr(StripQuotes(edFieldName.Text)) + ';';
    end;

    DlgCaption := 'Add new field to Table: ' + FTableName;

    if not TfrmConfirmQuery.Execute(DlgCaption, Line) then
      Exit;

    if ExecuteSQL(Line) then
    begin
      turbocommon.MetaDataChanged := True;
      if Assigned(Clk) then
        Clk(FRefreshButton);
      Close;
    end;
    Exit;
  end;

  // ============================================================
  // EDIT EXISTING FIELD
  // ============================================================
  bbGenUUID.Visible := cbType.Text = 'UUID';
  BaseType := cbType.Text;

  if not NeedsFieldAlter then
  begin
    Close;
    Exit;
  end;

  if (not cxAllowNull.Checked) and OldAllowNull and (ServerVersionMajor < 3) then
  begin
    if FieldHasNullValues(OldFieldName) then
    begin
      MsgError(
        'Field "' + OldFieldName + '" contains NULL values.' + sLineBreak +
        sLineBreak +
        'On Firebird ' + IntToStr(ServerVersionMajor) + '.x, setting NOT NULL ' +
        'would succeed silently but leave the database inconsistent. ' +
        'Please fill the NULL values first.');
      Exit;
    end;
  end;

  Line := '';

  // 1. Rename
  if Trim(edFieldName.Text) <> OldFieldName then
    Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' +
            MakeCaseSensitiveAuto(OldFieldName) + ' TO ' + FieldName + ';' + LineEnding;

  // 2. Type change
  if HasFieldTypeChanged then
  begin
    if BaseType <> 'UUID' then
    begin
      Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
              ' TYPE ' + cbType.Text;

      if (cbType.Text = 'NUMERIC') or (cbType.Text = 'DECIMAL') then
        Line := Line + '(' + IntToStr(sePrecision.Value) + ',' +
                IntToStr(seScale.Value) + ')'
      else if (cbType.Text = 'CHAR') or (cbType.Text = 'CSTRING') or
              (cbType.Text = 'VARCHAR') then
        Line := Line + '(' + IntToStr(seSize.Value) + ')';

      if (NewCharset <> '') and (NewCharset = OldCharacterSet) then
        Line := Line + ' CHARACTER SET ' + NewCharset;

      Line := Line + ';' + LineEnding;
    end;
  end;

  // 3. Charset / Collation → Recreation
  if ((NewCharset <> OldCharacterSet) or (NewCollation <> OldCollation)) and
     (BaseType <> 'UUID') then
  begin
    TempFieldName := MakeCaseSensitiveAuto(edFieldName.Text + '_NEW');

    FieldDef := cbType.Text;
    if (FieldDef = 'CHAR') or (FieldDef = 'CSTRING') or (FieldDef = 'VARCHAR') then
      FieldDef := FieldDef + '(' + IntToStr(seSize.Value) + ')';

    if NewCharset <> '' then
      FieldDef := FieldDef + ' CHARACTER SET ' + NewCharset;

    if NewCollation <> '' then
      FieldDef := FieldDef + ' COLLATE ' + NewCollation;

    Line := Line + '-- Charset or Collation change requires field recreation:' + LineEnding;
    Line := Line + 'ALTER TABLE ' + TableName + ' ADD ' + TempFieldName + ' ' + FieldDef + ';' + LineEnding;
    Line := Line + 'UPDATE ' + TableName + ' SET ' + TempFieldName + ' = ' + FieldName + ';' + LineEnding;
    Line := Line + 'ALTER TABLE ' + TableName + ' DROP ' + FieldName + ';' + LineEnding;
    Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + TempFieldName +
            ' TO ' + FieldName + ';' + LineEnding;
  end;

  // 4. Position
  if seOrder.Value <> OldOrder then
    Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
            ' POSITION ' + IntToStr(seOrder.Value) + ';' + LineEnding;

  // 5. NOT NULL
  if cxAllowNull.Checked <> OldAllowNull then
  begin
    if ServerVersionMajor >= 3 then
    begin
      if cxAllowNull.Checked then
        Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
                ' DROP NOT NULL;' + LineEnding
      else
        Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
                ' SET NOT NULL;' + LineEnding;
    end
    else
    begin
      if cxAllowNull.Checked then
        Line := Line + 'UPDATE RDB$RELATION_FIELDS SET RDB$NULL_FLAG = NULL' + LineEnding +
                'WHERE RDB$RELATION_NAME = ' + QuotedStr(StripQuotes(FTableName)) + LineEnding +
                '  AND RDB$FIELD_NAME = ' + QuotedStr(StripQuotes(edFieldName.Text)) + ';' + LineEnding
      else
        Line := Line + 'UPDATE RDB$RELATION_FIELDS SET RDB$NULL_FLAG = 1' + LineEnding +
                'WHERE RDB$RELATION_NAME = ' + QuotedStr(StripQuotes(FTableName)) + LineEnding +
                '  AND RDB$FIELD_NAME = ' + QuotedStr(StripQuotes(edFieldName.Text)) + ';' + LineEnding;
    end;
  end;

  // 6. Default
  if edDefault.Text <> OldDefault then
  begin
    if Trim(edDefault.Text) <> '' then
    begin
      try
        if (cbType.Text = 'INTEGER') or (cbType.Text = 'SMALLINT') or
           (cbType.Text = 'BIGINT') then
          Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
                  ' SET DEFAULT ' + IntToStr(StrToInt(edDefault.Text)) + ';' + LineEnding
        else if (cbType.Text = 'NUMERIC') or (cbType.Text = 'DECIMAL') or
                (cbType.Text = 'FLOAT') or (cbType.Text = 'DOUBLE PRECISION') or
                (cbType.Text = 'REAL') then
          Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
                  ' SET DEFAULT ' +
                  StringReplace(FloatToStrF(StrToFloat(edDefault.Text), ffGeneral, 15, 0),
                                ',', '.', [rfReplaceAll]) + ';' + LineEnding
        else
          Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
                  ' SET DEFAULT ' + QuotedStr(edDefault.Text) + ';' + LineEnding;
      except
        on E: Exception do
        begin
          MsgError('Invalid default value: ' + E.Message);
          Exit;
        end;
      end;
    end
    else
      Line := Line + 'ALTER TABLE ' + TableName + ' ALTER ' + FieldName +
              ' DROP DEFAULT;' + LineEnding;
  end;

  // 7. Description
  if memoDescription.Text <> OldDescription then
  begin
    if ServerVersionMajor >= 2 then
      Line := Line + 'COMMENT ON COLUMN ' + TableName + '.' + FieldName +
              ' IS ' + LineEnding + FormatMultilineSQLText(memoDescription.Text) + ';' + LineEnding
    else
    begin
      if Trim(memoDescription.Text) <> '' then
        Line := Line + 'UPDATE RDB$RELATION_FIELDS SET RDB$DESCRIPTION = ' +
                FormatMultilineSQLText(memoDescription.Text) + LineEnding +
                'WHERE RDB$RELATION_NAME = ' + QuotedStr(StripQuotes(FTableName)) + LineEnding +
                '  AND RDB$FIELD_NAME = ' + QuotedStr(StripQuotes(edFieldName.Text)) + ';' + LineEnding
      else
        Line := Line + 'UPDATE RDB$RELATION_FIELDS SET RDB$DESCRIPTION = NULL' + LineEnding +
                'WHERE RDB$RELATION_NAME = ' + QuotedStr(StripQuotes(FTableName)) + LineEnding +
                '  AND RDB$FIELD_NAME = ' + QuotedStr(StripQuotes(edFieldName.Text)) + ';' + LineEnding;
    end;
  end;

  if Line = '' then
  begin
    Close;
    Exit;
  end;

  DlgCaption := 'Edit field: ' + OldFieldName;

  if not TfrmConfirmQuery.Execute(DlgCaption, Line) then
    Exit;

  if ExecuteSQL(Line) then
  begin
    turbocommon.MetaDataChanged := True;
    if Assigned(Clk) then
      Clk(FRefreshButton);
    Close;
  end;
end;

procedure TfmNewEditField.bbCancelClick(Sender: TObject);
begin
  Close;
end;

// Neue UUID generieren
procedure TfmNewEditField.bbGenUUIDClick(Sender: TObject);
var
  UUIDStr: string;
begin
  UUIDStr := Trim(edDefault.Text);
  if IsValidUUIDHex(UUIDStr) then
  begin
    if not MsgConfirm('The current UUID value is valid. Do you really want to replace it?',
                      mkQuestion) then
      Exit;
  end;

  edDefault.Text := CreateUUIDHexLiteral;
end;

procedure TfmNewEditField.cbCharsetEditingDone(Sender: TObject);
var
  Collations: TStringList;
begin
  // Available collations depend on the chosen character set,
  // so update that whenever user changes character set
  Collations:= TStringList.Create;
  try
    fbcatalog.GetCollations(cbCharSet.Text, FServerVersion, Collations);
    cbCollation.Items.Assign(Collations);
    cbCollation.ItemIndex := 0;

  finally
    Collations.Free;
  end;
end;

procedure TfmNewEditField.cbTypeChange(Sender: TObject);
begin
  if Assigned(FExtractor) then
    seSize.Value := FExtractor.GetFieldTypeSize(cbType.Text);
  EnableDisableControls;
end;

procedure TfmNewEditField.cbTypeEditingDone(Sender: TObject);
begin
  if Assigned(FExtractor) then
    seSize.Value := FExtractor.GetFieldTypeSize(cbType.Text);
end;

procedure TfmNewEditField.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction:= caFree;
end;

procedure TfmNewEditField.FormCreate(Sender: TObject);
begin
  // Vorlaeufig alle bekannten Character Sets; Init() schraenkt die Liste auf
  // die tatsaechliche Serverversion des Ziels ein.
  fbcatalog.GetCharacterSets(fbcatalog.FB_6_0, CbCharSet.Items);
  // Do not set a default value, but leave it empty, because specifying a charset
  // is not mandatory - it should only be done if the charset differs from the
  // db charset
end;

procedure TfmNewEditField.FormShow(Sender: TObject);
begin
  frmThemeSelector.btnApplyClick(self);
  EnableDisableControls;
end;

procedure TfmNewEditField.EnableDisableControls;
var
  FieldType: string;
  FieldSize: integer;
  FieldCharSet: string;
  IsTextType,
  IsNumericType,
  IsScaledType,
  IsUUID: boolean;
begin
  // Bestimme den aktuell gewählten Datentyp (Großbuchstaben für Vergleich)
  FieldType := Trim(UpperCase(cbType.Text));

  IsTextType := (FieldType = 'CHAR') or (FieldType = 'VARCHAR');

  edDefault.Enabled := (FieldType <> 'UUID');

  // Reihenfolge evtl. fix, aber meist bearbeitbar
  seOrder.Enabled := True; // oder abhängig von Logik

  // Field name darf nur im Neuanlage-Modus geändert werden
  edFieldName.Enabled := FFormMode = foNew;
  // Beschreibung und Default-Wert sind immer editierbar

  memoDescription.Enabled := true;
  cxAllowNull.Enabled := True;

  // Größe nur bei CHAR, VARCHAR und evtl. bei BLOB subtypes sinnvoll
  seSize.Enabled := IsTextType;

  // Charset und Collation nur bei TEXT-Typen
  IsUUID := (FieldType = 'UUID'); // ((FieldType = 'CHAR') and (FieldSize = 16) and (FieldCharSet = 'OCTETS'));
  bbGenUUID.Visible := (FieldType = 'UUID');
  if IsUUID then
  begin
  end;
  //IsTextType :=  true;
  cbCharset.Enabled := (IsTextType or (IsUUID and (FFormMode = foNew)));
  if cbCharset.Enabled and IsUUID then
  begin
    cbCharSet.ItemIndex := cbCharSet.Items.IndexOf('OCTETS');
    cbCharSet.Enabled := false;
    cbCollation.Items.Clear;
    cbCollation.Enabled := false;
  end;

  cbCollation.Enabled := IsTextType;

  // Typgruppen bestimmen
  //IsNumericType := (FieldType = 'INTEGER') or (FieldType = 'BIGINT') or (FieldType = 'SMALLINT');
  IsScaledType := ((FieldType = 'NUMERIC') or (FieldType = 'DECIMAL'));

  // Scale nur bei NUMERIC, DECIMAL, FLOAT, DOUBLE
  sePrecision.Enabled := IsScaledType;
  seScale.Enabled := IsScaledType;

  FieldSize    := seSize.Value;
  FieldCharSet := cbCharSet.Text;

  cbCollation.Enabled := ((cbCharSet.Enabled) and  (not IsUUID));
end;


procedure TfmNewEditField.Init(dbIndex: Integer; TableName: string;
  FormMode: TFormMode;
  FieldName, FieldType,
  CharacterSet, Collation,
  DefaultValue, Description: string;
  Size, Precision, Scale, Order: integer;
  AllowNull: Boolean;
  RefreshButton: TBitBtn;
  AExtractor: TSimpleObjExtractor);

var
 DomainsList: TStringList;
i: Integer;
VerMajor, VerMinor: Word;
begin
  fFormMode:= FormMode;
  seScale.MaxValue := Abs(Scale);
  cbType.Clear;

  FExtractor := AExtractor;
  FDBIndex := dbIndex;
  FTableName := TableName;

  // Serverversion des Ziels ermitteln - Typ- und Charset-Listen haengen davon ab
  ParseFBVersionString(RegisteredDatabases[FDBIndex].RegRec.ServerVersionString,
                       VerMajor, VerMinor);
  FServerVersion := fbcatalog.FBVersionCode(VerMajor, VerMinor);

  // Character-Set-Liste auf diese Version einschraenken
  CbCharSet.Items.Clear;
  fbcatalog.GetCharacterSets(FServerVersion, CbCharSet.Items);

  // Typen laden - zentrale Quelle, danach die Domains des Servers anhaengen
  if Assigned(FExtractor) then
  begin
    cbType.Items.Clear;
    fbcatalog.GetDataTypes(FServerVersion, cbType.Items);

    // var-Parameter brauchen echte Variable, keine Property
    DomainsList := TStringList.Create;
    try
      FExtractor.ExtractObjectNames(dbIndex, otDomains, false,
        TStrings(DomainsList), '');

      // Domains in die ComboBox übernehmen (mit Duplikat-Schutz)
      for i := 0 to DomainsList.Count - 1 do
        if cbType.Items.IndexOf(DomainsList[i]) < 0 then
          cbType.Items.Add(DomainsList[i]);
    finally
      DomainsList.Free;
    end;
  end;

  FRefreshButton:= RefreshButton;

  OldFieldName:= FieldName;
  OldFieldSize:= Size;
  OldFieldPrecision := Precision;
  OldFieldScale:= Scale;
  OldFieldType:= FieldType;
  OldAllowNull:= AllowNull;
  cxAllowNull.Checked:= OldAllowNull;
  OldOrder:= Order;
  seOrder.Value:= OldOrder;
  OldDefault:= StripQuotes(DefaultValue);
  edDefault.Text:= OldDefault;
  OldCharacterSet:= Trim(CharacterSet);
  cbCharset.ItemIndex := cbCharset.items.IndexOf(OldCharacterSet);

  cbCharsetEditingDone(nil); // collation combobox füllen
  OldCollation:= Trim(Collation);
  if OldCharacterSet <> 'OCTETS' then
    cbCollation.ItemIndex := cbCollation.items.IndexOf(OldCollation)
  else
    cbCollation.ItemIndex := -1;
  OldDescription:= Description;
  memoDescription.Text := OldDescription;
  edFieldName.Text:= OldFieldName;
  seSize.Value:= OldFieldSize;
  sePrecision.Value := Precision;
  seScale.Value := Abs(Scale);

  if IsSizedTypeName(OldFieldType) then
    cbType.ItemIndex := cbType.Items.IndexOf(GetNameFromSizedTypeName(OldFieldType))
  else
    cbType.ItemIndex := cbType.Items.IndexOf(OldFieldType);

  if FFormMode = foEdit then
  begin
    cbType.Enabled := false;
    if cbType.Text = 'UUID' then
      cbCharSet.Enabled := false;
  end
  else
    cbType.Enabled := true;

  if FormMode = foEdit then
  begin
    bbAdd.Caption := 'Update';
    Caption := 'Edit field: ' + FieldName + ' on : ' + TableName;
  end
  else
  begin
    bbAdd.Caption := 'Add';
    Caption := 'Add new field in : ' + TableName;
  end;

  EnableDisableControls;
end;


function TfmNewEditField.ExecuteSQL(const ASQL: string): Boolean;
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

    Lines.Text := ASQL;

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

initialization
  {$I neweditfield.lrs}

end.

