unit fbcatalog;

{$mode objfpc}{$H+}

{ ===========================================================================
  fbcatalog - zentrale Firebird-Katalogdaten fuer TurboBird

  EINE Quelle fuer:
    * Datentypen        je Serverversion
    * Character Sets    je Serverversion
    * Collations        je Serverversion (und je Character Set)

  Version-Kodierung (projektweit einheitlich, Major * 10 + Minor):
      10 = FB 1.0    15 = FB 1.5    20 = FB 2.0    25 = FB 2.5
      30 = FB 3.0    40 = FB 4.0    50 = FB 5.0    60 = FB 6.0

  Die Daten sind STATISCH hinterlegt (keine Serverabfrage). Damit stehen sie
  auch ohne bestehende Verbindung zur Verfuegung - z.B. im "Create Database"-
  Dialog, der laut eigenem Kommentar gar nicht verbunden sein kann.

  Herkunft der Daten (nachgemessen, nicht abgeschrieben):
    * Datentypen : empirisch gegen FB 3/4/5/6 geprueft (je Typ ein
                   CREATE TABLE, Erfolg/Fehler protokolliert);
                   FB 1.0-2.5 aus den Firebird-Release-Notes
    * Charsets   : RDB$CHARACTER_SETS auf FB 3/4/5/6 (52 Eintraege);
                   FB <= 2.0 abgeleitet aus intl/fbintl.conf von FB 2.0 (43)
                   plus den in den Release Notes genannten Zugaengen je Version
    * Collations : RDB$COLLATIONS auf FB 3/4/5/6 (149 Eintraege);
                   FB <= 2.0 aus intl/fbintl.conf von FB 2.0 (130), ohne die ICU-*
                   _UNICODE-Varianten

  Bewusst NICHT enthalten:
    * Die ICU-abhaengigen "*_UNICODE"-Collations der Legacy-Charsets. Sie
      stehen in fbintl.conf, sind aber nur auf Servern mit geladener ICU-
      Bibliothek tatsaechlich registriert. Eine Auswahlliste, die sie
      anbietet, erzeugt auf einem Server ohne ICU fehlschlagende DDL.
    * CSTRING, QUAD, D_FLOAT, BLOB_ID, UUID: gegen FB 3/4/5/6 geprueft,
      NICHT als Spaltentyp anlegbar.
    * ODS-basierte Sonderfaelle (z.B. FB5-DB unter FB6-Server).
  =========================================================================== }

interface

uses
  Classes, SysUtils;

const
  FB_1_0          = 10;
  FB_1_5          = 15;
  FB_2_0          = 20;
  FB_2_5          = 25;
  FB_3_0          = 30;
  FB_4_0          = 40;
  FB_5_0          = 50;
  FB_6_0          = 60;

  FBVersionUnknown = 0;

  { Hoechste Version, fuer die Katalogdaten hinterlegt sind. }
  FBVersionMax     = FB_6_0;

  { Standard-Charset fuer GUI-Steuerelemente. }
  FBDefaultCharset = 'UTF8';

type
  TFBNameRec = record
    Name: string;
    MinVersion: Word;
  end;

  TFBCollationRec = record
    Name: string;
    Charset: string;
    MinVersion: Word;
  end;

{ ---------------------------------------------------------------------------
  Versions-Helfer
  --------------------------------------------------------------------------- }

{ Baut den Versionscode aus Major und Minor. }
function FBVersionCode(AMajor, AMinor: Word): Word;

{ Zerlegt einen Versionscode wieder in Major und Minor. }
procedure FBVersionParts(AVersion: Word; out AMajor, AMinor: Word);

{ Liefert TRUE, wenn AVersion mindestens AMinVersion entspricht. }
function FBVersionAtLeast(AVersion, AMinVersion: Word): Boolean;

{ Lesbare Beschriftung, z.B. 'Firebird 2.5'. }
function FBVersionCaption(AVersion: Word): string;

{ TRUE, wenn fuer diese Version Katalogdaten hinterlegt sind. }
function IsKnownFBVersion(AVersion: Word): Boolean;

{ ---------------------------------------------------------------------------
  Katalogabfragen - schreiben in eine vom Aufrufer bereitgestellte TStrings.
  Die Liste wird VORHER geleert. Der Aufrufer gibt sie frei.
  --------------------------------------------------------------------------- }

{ Datentypen, die die angegebene Serverversion unterstuetzt. }
procedure GetDataTypes(AVersion: Word; AList: TStrings);

{ Character Sets, die die angegebene Serverversion unterstuetzt. }
procedure GetCharacterSets(AVersion: Word; AList: TStrings);

{ Collations eines Character Sets, die die Serverversion unterstuetzt. }
procedure GetCollations(const ACharset: string; AVersion: Word; AList: TStrings);

{ Alle Collations einer Serverversion, Name fuer Name. }
procedure GetAllCollations(AVersion: Word; AList: TStrings);

{ Maximal zulaessige Precision fuer NUMERIC/DECIMAL. }
function GetMaxNumericPrecision(AVersion: Word): Integer;

{ Existiert der Name in der jeweiligen Tabelle (versionsunabhaengig geprueft)? }
function IsKnownCharset(const AName: string): Boolean;
function IsKnownCollation(const AName: string): Boolean;

{ Ist ACharset ein Charset, das AVersion kennt? }
function IsCharsetAvailable(const ACharset: string; AVersion: Word): Boolean;

implementation

{ ===========================================================================
  Datentypen je Serverversion
  =========================================================================== }

const
  FBDataTypeTable: array[0..19] of TFBNameRec = (
    (Name: 'SMALLINT';                 MinVersion: FB_1_0),
    (Name: 'INTEGER';                  MinVersion: FB_1_0),
    (Name: 'BIGINT';                   MinVersion: FB_1_5),
    (Name: 'INT128';                   MinVersion: FB_4_0),
    (Name: 'FLOAT';                    MinVersion: FB_1_0),
    (Name: 'DOUBLE PRECISION';         MinVersion: FB_1_0),
    (Name: 'NUMERIC';                  MinVersion: FB_1_0),
    (Name: 'DECIMAL';                  MinVersion: FB_1_0),
    (Name: 'DECFLOAT(16)';             MinVersion: FB_4_0),
    (Name: 'DECFLOAT(34)';             MinVersion: FB_4_0),
    (Name: 'CHAR';                     MinVersion: FB_1_0),
    (Name: 'VARCHAR';                  MinVersion: FB_1_0),
    (Name: 'DATE';                     MinVersion: FB_1_0),
    (Name: 'TIME';                     MinVersion: FB_1_0),
    (Name: 'TIME WITH TIME ZONE';      MinVersion: FB_4_0),
    (Name: 'TIMESTAMP';                MinVersion: FB_1_0),
    (Name: 'TIMESTAMP WITH TIME ZONE'; MinVersion: FB_4_0),
    (Name: 'BOOLEAN';                  MinVersion: FB_3_0),
    (Name: 'BLOB SUB_TYPE TEXT';       MinVersion: FB_1_0),
    (Name: 'BLOB SUB_TYPE BINARY';     MinVersion: FB_1_0)
  );

{ ===========================================================================
  Character Sets je Serverversion
  =========================================================================== }

const
  FBCharsetTable: array[0..51] of TFBNameRec = (
    (Name: 'ASCII';          MinVersion: FB_1_0),
    (Name: 'BIG_5';          MinVersion: FB_1_0),
    (Name: 'CP943C';         MinVersion: FB_2_5),
    (Name: 'CYRL';           MinVersion: FB_1_0),
    (Name: 'DOS437';         MinVersion: FB_1_0),
    (Name: 'DOS737';         MinVersion: FB_1_5),
    (Name: 'DOS775';         MinVersion: FB_1_5),
    (Name: 'DOS850';         MinVersion: FB_1_0),
    (Name: 'DOS852';         MinVersion: FB_1_0),
    (Name: 'DOS857';         MinVersion: FB_1_0),
    (Name: 'DOS858';         MinVersion: FB_1_5),
    (Name: 'DOS860';         MinVersion: FB_1_0),
    (Name: 'DOS861';         MinVersion: FB_1_0),
    (Name: 'DOS862';         MinVersion: FB_1_5),
    (Name: 'DOS863';         MinVersion: FB_1_0),
    (Name: 'DOS864';         MinVersion: FB_1_5),
    (Name: 'DOS865';         MinVersion: FB_1_0),
    (Name: 'DOS866';         MinVersion: FB_1_5),
    (Name: 'DOS869';         MinVersion: FB_1_5),
    (Name: 'EUCJ_0208';      MinVersion: FB_1_0),
    (Name: 'GB18030';        MinVersion: FB_2_5),
    (Name: 'GBK';            MinVersion: FB_2_5),
    (Name: 'GB_2312';        MinVersion: FB_1_0),
    (Name: 'ISO8859_1';      MinVersion: FB_1_0),
    (Name: 'ISO8859_13';     MinVersion: FB_1_5),
    (Name: 'ISO8859_2';      MinVersion: FB_1_0),
    (Name: 'ISO8859_3';      MinVersion: FB_1_5),
    (Name: 'ISO8859_4';      MinVersion: FB_1_5),
    (Name: 'ISO8859_5';      MinVersion: FB_1_5),
    (Name: 'ISO8859_6';      MinVersion: FB_1_5),
    (Name: 'ISO8859_7';      MinVersion: FB_1_5),
    (Name: 'ISO8859_8';      MinVersion: FB_1_5),
    (Name: 'ISO8859_9';      MinVersion: FB_1_5),
    (Name: 'KOI8R';          MinVersion: FB_2_0),
    (Name: 'KOI8U';          MinVersion: FB_2_0),
    (Name: 'KSC_5601';       MinVersion: FB_1_0),
    (Name: 'NEXT';           MinVersion: FB_1_0),
    (Name: 'NONE';           MinVersion: FB_1_0),
    (Name: 'OCTETS';         MinVersion: FB_1_0),
    (Name: 'SJIS_0208';      MinVersion: FB_1_0),
    (Name: 'TIS620';         MinVersion: FB_2_5),
    (Name: 'UNICODE_FSS';    MinVersion: FB_1_0),
    (Name: 'UTF8';           MinVersion: FB_1_5),
    (Name: 'WIN1250';        MinVersion: FB_1_0),
    (Name: 'WIN1251';        MinVersion: FB_1_0),
    (Name: 'WIN1252';        MinVersion: FB_1_0),
    (Name: 'WIN1253';        MinVersion: FB_1_0),
    (Name: 'WIN1254';        MinVersion: FB_1_0),
    (Name: 'WIN1255';        MinVersion: FB_1_5),
    (Name: 'WIN1256';        MinVersion: FB_1_5),
    (Name: 'WIN1257';        MinVersion: FB_1_5),
    (Name: 'WIN1258';        MinVersion: FB_2_0)
  );

{ ===========================================================================
  Collations je Serverversion (Paar: Collation-Name + zugehoeriges Charset)
  =========================================================================== }

const
  FBCollationTable: array[0..148] of TFBCollationRec = (
    (Name: 'ASCII';                    Charset: 'ASCII';         MinVersion: FB_1_0),
    (Name: 'BIG_5';                    Charset: 'BIG_5';         MinVersion: FB_1_0),
    (Name: 'CP943C';                   Charset: 'CP943C';        MinVersion: FB_2_5),
    (Name: 'CP943C_UNICODE';           Charset: 'CP943C';        MinVersion: FB_2_5),
    (Name: 'CYRL';                     Charset: 'CYRL';          MinVersion: FB_1_0),
    (Name: 'DB_RUS';                   Charset: 'CYRL';          MinVersion: FB_1_0),
    (Name: 'PDOX_CYRL';                Charset: 'CYRL';          MinVersion: FB_1_0),
    (Name: 'DB_DEU437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_ESP437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_FIN437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_FRA437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_ITA437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_NLD437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_SVE437';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_UK437';                 Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DB_US437';                 Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DOS437';                   Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'PDOX_ASCII';               Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'PDOX_INTL';                Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'PDOX_SWEDFIN';             Charset: 'DOS437';        MinVersion: FB_1_0),
    (Name: 'DOS737';                   Charset: 'DOS737';        MinVersion: FB_1_5),
    (Name: 'DOS775';                   Charset: 'DOS775';        MinVersion: FB_1_5),
    (Name: 'DB_DEU850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_ESP850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_FRA850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_FRC850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_ITA850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_NLD850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_PTB850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_SVE850';                Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_UK850';                 Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_US850';                 Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DOS850';                   Charset: 'DOS850';        MinVersion: FB_1_0),
    (Name: 'DB_CSY';                   Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'DB_PLK';                   Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'DB_SLO';                   Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'DOS852';                   Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'PDOX_CSY';                 Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'PDOX_HUN';                 Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'PDOX_PLK';                 Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'PDOX_SLO';                 Charset: 'DOS852';        MinVersion: FB_1_0),
    (Name: 'DB_TRK';                   Charset: 'DOS857';        MinVersion: FB_1_0),
    (Name: 'DOS857';                   Charset: 'DOS857';        MinVersion: FB_1_0),
    (Name: 'DOS858';                   Charset: 'DOS858';        MinVersion: FB_1_5),
    (Name: 'DB_PTG860';                Charset: 'DOS860';        MinVersion: FB_1_0),
    (Name: 'DOS860';                   Charset: 'DOS860';        MinVersion: FB_1_0),
    (Name: 'DOS861';                   Charset: 'DOS861';        MinVersion: FB_1_0),
    (Name: 'PDOX_ISL';                 Charset: 'DOS861';        MinVersion: FB_1_0),
    (Name: 'DOS862';                   Charset: 'DOS862';        MinVersion: FB_1_5),
    (Name: 'DB_FRC863';                Charset: 'DOS863';        MinVersion: FB_1_0),
    (Name: 'DOS863';                   Charset: 'DOS863';        MinVersion: FB_1_0),
    (Name: 'DOS864';                   Charset: 'DOS864';        MinVersion: FB_1_5),
    (Name: 'DB_DAN865';                Charset: 'DOS865';        MinVersion: FB_1_0),
    (Name: 'DB_NOR865';                Charset: 'DOS865';        MinVersion: FB_1_0),
    (Name: 'DOS865';                   Charset: 'DOS865';        MinVersion: FB_1_0),
    (Name: 'PDOX_NORDAN4';             Charset: 'DOS865';        MinVersion: FB_1_0),
    (Name: 'DOS866';                   Charset: 'DOS866';        MinVersion: FB_1_5),
    (Name: 'DOS869';                   Charset: 'DOS869';        MinVersion: FB_1_5),
    (Name: 'EUCJ_0208';                Charset: 'EUCJ_0208';     MinVersion: FB_1_0),
    (Name: 'GB18030';                  Charset: 'GB18030';       MinVersion: FB_2_5),
    (Name: 'GB18030_UNICODE';          Charset: 'GB18030';       MinVersion: FB_2_5),
    (Name: 'GBK';                      Charset: 'GBK';           MinVersion: FB_2_5),
    (Name: 'GBK_UNICODE';              Charset: 'GBK';           MinVersion: FB_2_5),
    (Name: 'GB_2312';                  Charset: 'GB_2312';       MinVersion: FB_1_0),
    (Name: 'DA_DA';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'DE_DE';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'DU_NL';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'EN_UK';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'EN_US';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'ES_ES';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'ES_ES_CI_AI';              Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'FI_FI';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'FR_CA';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'FR_CA_CI_AI';              Charset: 'ISO8859_1';     MinVersion: FB_2_5),
    (Name: 'FR_FR';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'FR_FR_CI_AI';              Charset: 'ISO8859_1';     MinVersion: FB_2_5),
    (Name: 'ISO8859_1';                Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'IS_IS';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'IT_IT';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'NO_NO';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'PT_BR';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'PT_PT';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'SV_SV';                    Charset: 'ISO8859_1';     MinVersion: FB_1_0),
    (Name: 'ISO8859_13';               Charset: 'ISO8859_13';    MinVersion: FB_1_5),
    (Name: 'LT_LT';                    Charset: 'ISO8859_13';    MinVersion: FB_1_5),
    (Name: 'CS_CZ';                    Charset: 'ISO8859_2';     MinVersion: FB_1_0),
    (Name: 'ISO8859_2';                Charset: 'ISO8859_2';     MinVersion: FB_1_0),
    (Name: 'ISO_HUN';                  Charset: 'ISO8859_2';     MinVersion: FB_1_0),
    (Name: 'ISO_PLK';                  Charset: 'ISO8859_2';     MinVersion: FB_1_0),
    (Name: 'ISO8859_3';                Charset: 'ISO8859_3';     MinVersion: FB_1_5),
    (Name: 'ISO8859_4';                Charset: 'ISO8859_4';     MinVersion: FB_1_5),
    (Name: 'ISO8859_5';                Charset: 'ISO8859_5';     MinVersion: FB_1_5),
    (Name: 'ISO8859_6';                Charset: 'ISO8859_6';     MinVersion: FB_1_5),
    (Name: 'ISO8859_7';                Charset: 'ISO8859_7';     MinVersion: FB_1_5),
    (Name: 'ISO8859_8';                Charset: 'ISO8859_8';     MinVersion: FB_1_5),
    (Name: 'ISO8859_9';                Charset: 'ISO8859_9';     MinVersion: FB_1_5),
    (Name: 'KOI8R';                    Charset: 'KOI8R';         MinVersion: FB_2_0),
    (Name: 'KOI8R_RU';                 Charset: 'KOI8R';         MinVersion: FB_2_0),
    (Name: 'KOI8U';                    Charset: 'KOI8U';         MinVersion: FB_2_0),
    (Name: 'KOI8U_UA';                 Charset: 'KOI8U';         MinVersion: FB_2_0),
    (Name: 'KSC_5601';                 Charset: 'KSC_5601';      MinVersion: FB_1_0),
    (Name: 'KSC_DICTIONARY';           Charset: 'KSC_5601';      MinVersion: FB_1_0),
    (Name: 'NEXT';                     Charset: 'NEXT';          MinVersion: FB_1_0),
    (Name: 'NXT_DEU';                  Charset: 'NEXT';          MinVersion: FB_1_0),
    (Name: 'NXT_ESP';                  Charset: 'NEXT';          MinVersion: FB_1_0),
    (Name: 'NXT_FRA';                  Charset: 'NEXT';          MinVersion: FB_1_0),
    (Name: 'NXT_ITA';                  Charset: 'NEXT';          MinVersion: FB_1_0),
    (Name: 'NXT_US';                   Charset: 'NEXT';          MinVersion: FB_1_0),
    (Name: 'NONE';                     Charset: 'NONE';          MinVersion: FB_1_0),
    (Name: 'OCTETS';                   Charset: 'OCTETS';        MinVersion: FB_1_0),
    (Name: 'SJIS_0208';                Charset: 'SJIS_0208';     MinVersion: FB_1_0),
    (Name: 'TIS620';                   Charset: 'TIS620';        MinVersion: FB_2_5),
    (Name: 'TIS620_UNICODE';           Charset: 'TIS620';        MinVersion: FB_2_5),
    (Name: 'UNICODE_FSS';              Charset: 'UNICODE_FSS';   MinVersion: FB_1_0),
    (Name: 'UCS_BASIC';                Charset: 'UTF8';          MinVersion: FB_2_0),
    (Name: 'UNICODE';                  Charset: 'UTF8';          MinVersion: FB_2_0),
    (Name: 'UNICODE_CI';               Charset: 'UTF8';          MinVersion: FB_4_0),
    (Name: 'UNICODE_CI_AI';            Charset: 'UTF8';          MinVersion: FB_4_0),
    (Name: 'UTF8';                     Charset: 'UTF8';          MinVersion: FB_1_5),
    (Name: 'BS_BA';                    Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'PXW_CSY';                  Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'PXW_HUN';                  Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'PXW_HUNDC';                Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'PXW_PLK';                  Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'PXW_SLOV';                 Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'WIN1250';                  Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'WIN_CZ';                   Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'WIN_CZ_CI_AI';             Charset: 'WIN1250';       MinVersion: FB_1_0),
    (Name: 'PXW_CYRL';                 Charset: 'WIN1251';       MinVersion: FB_1_0),
    (Name: 'WIN1251';                  Charset: 'WIN1251';       MinVersion: FB_1_0),
    (Name: 'WIN1251_UA';               Charset: 'WIN1251';       MinVersion: FB_1_0),
    (Name: 'PXW_INTL';                 Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'PXW_INTL850';              Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'PXW_NORDAN4';              Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'PXW_SPAN';                 Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'PXW_SWEDFIN';              Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'WIN1252';                  Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'WIN_PTBR';                 Charset: 'WIN1252';       MinVersion: FB_1_0),
    (Name: 'PXW_GREEK';                Charset: 'WIN1253';       MinVersion: FB_1_0),
    (Name: 'WIN1253';                  Charset: 'WIN1253';       MinVersion: FB_1_0),
    (Name: 'PXW_TURK';                 Charset: 'WIN1254';       MinVersion: FB_1_0),
    (Name: 'WIN1254';                  Charset: 'WIN1254';       MinVersion: FB_1_0),
    (Name: 'WIN1255';                  Charset: 'WIN1255';       MinVersion: FB_1_5),
    (Name: 'WIN1256';                  Charset: 'WIN1256';       MinVersion: FB_1_5),
    (Name: 'WIN1257';                  Charset: 'WIN1257';       MinVersion: FB_1_5),
    (Name: 'WIN1257_EE';               Charset: 'WIN1257';       MinVersion: FB_1_5),
    (Name: 'WIN1257_LT';               Charset: 'WIN1257';       MinVersion: FB_1_5),
    (Name: 'WIN1257_LV';               Charset: 'WIN1257';       MinVersion: FB_1_5),
    (Name: 'WIN1258';                  Charset: 'WIN1258';       MinVersion: FB_2_0)
  );

{ ---------------------------------------------------------------------------
  Versions-Helfer
  --------------------------------------------------------------------------- }

function FBVersionCode(AMajor, AMinor: Word): Word;
begin
  if AMajor = 0 then
    Exit(FBVersionUnknown);

  Result := AMajor * 10 + AMinor;
end;

procedure FBVersionParts(AVersion: Word; out AMajor, AMinor: Word);
begin
  AMajor := AVersion div 10;
  AMinor := AVersion mod 10;
end;

function FBVersionAtLeast(AVersion, AMinVersion: Word): Boolean;
begin
  if AVersion = FBVersionUnknown then
    Exit(False);

  Result := AVersion >= AMinVersion;
end;

function FBVersionCaption(AVersion: Word): string;
var
  Major, Minor: Word;
begin
  if AVersion = FBVersionUnknown then
    Exit('unknown');

  FBVersionParts(AVersion, Major, Minor);
  Result := Format('Firebird %d.%d', [Major, Minor]);
end;

function IsKnownFBVersion(AVersion: Word): Boolean;
begin
  Result := AVersion in [FB_1_0, FB_1_5, FB_2_0, FB_2_5,
                         FB_3_0, FB_4_0, FB_5_0, FB_6_0];
end;

{ ---------------------------------------------------------------------------
  Katalogabfragen
  --------------------------------------------------------------------------- }

procedure GetDataTypes(AVersion: Word; AList: TStrings);
var
  i: Integer;
begin
  if AList = nil then Exit;
  AList.Clear;

  if not IsKnownFBVersion(AVersion) then Exit;

  for i := Low(FBDataTypeTable) to High(FBDataTypeTable) do
    if FBVersionAtLeast(AVersion, FBDataTypeTable[i].MinVersion) then
      AList.Add(FBDataTypeTable[i].Name);
end;

procedure GetCharacterSets(AVersion: Word; AList: TStrings);
var
  i: Integer;
begin
  if AList = nil then Exit;
  AList.Clear;

  if not IsKnownFBVersion(AVersion) then Exit;

  for i := Low(FBCharsetTable) to High(FBCharsetTable) do
    if FBVersionAtLeast(AVersion, FBCharsetTable[i].MinVersion) then
      AList.Add(FBCharsetTable[i].Name);
end;

procedure GetCollations(const ACharset: string; AVersion: Word; AList: TStrings);
var
  i: Integer;
  CS: string;
begin
  if AList = nil then Exit;
  AList.Clear;

  if not IsKnownFBVersion(AVersion) then Exit;

  CS := UpperCase(Trim(ACharset));
  if CS = '' then Exit;

  for i := Low(FBCollationTable) to High(FBCollationTable) do
    if (FBCollationTable[i].Charset = CS) and
       FBVersionAtLeast(AVersion, FBCollationTable[i].MinVersion) then
      AList.Add(FBCollationTable[i].Name);
end;

procedure GetAllCollations(AVersion: Word; AList: TStrings);
var
  i: Integer;
begin
  if AList = nil then Exit;
  AList.Clear;

  if not IsKnownFBVersion(AVersion) then Exit;

  for i := Low(FBCollationTable) to High(FBCollationTable) do
    if FBVersionAtLeast(AVersion, FBCollationTable[i].MinVersion) then
      AList.Add(FBCollationTable[i].Name);
end;

function GetMaxNumericPrecision(AVersion: Word): Integer;
begin
  if FBVersionAtLeast(AVersion, FB_4_0) then
    Result := 38
  else if FBVersionAtLeast(AVersion, FB_1_5) then
    Result := 18
  else if AVersion = FB_1_0 then
    Result := 9
  else
    Result := 0;
end;

function IsKnownCharset(const AName: string): Boolean;
var
  i: Integer;
  S: string;
begin
  Result := False;
  S := UpperCase(Trim(AName));
  if S = '' then Exit;

  for i := Low(FBCharsetTable) to High(FBCharsetTable) do
    if FBCharsetTable[i].Name = S then
      Exit(True);
end;

function IsKnownCollation(const AName: string): Boolean;
var
  i: Integer;
  S: string;
begin
  Result := False;
  S := UpperCase(Trim(AName));
  if S = '' then Exit;

  for i := Low(FBCollationTable) to High(FBCollationTable) do
    if FBCollationTable[i].Name = S then
      Exit(True);
end;

function IsCharsetAvailable(const ACharset: string; AVersion: Word): Boolean;
var
  i: Integer;
  S: string;
begin
  Result := False;
  S := UpperCase(Trim(ACharset));
  if S = '' then Exit;

  for i := Low(FBCharsetTable) to High(FBCharsetTable) do
    if (FBCharsetTable[i].Name = S) and
       FBVersionAtLeast(AVersion, FBCharsetTable[i].MinVersion) then
      Exit(True);
end;

end.
