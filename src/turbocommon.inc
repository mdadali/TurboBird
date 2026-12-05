// Common definitions for TurboBird
const
  {$IFDEF LINUX}
  Target = 'Linux';
  {$ENDIF}

  {$IFDEF WINDOWS}
  Target = 'Win';
  {$ENDIF}

  {$IFDEF BSD}
  {$IFDEF DARWIN}
  Target = 'Mac'; //Mac OSX
  {$ELSE}
  Target = 'BSD'; //FreeBSD, OpenBSD, NetBSD,...
  {$ENDIF}
  {$ENDIF}

  {$ifDEF CPU32}
  Arch = '32';
  {$ENDIF}

  {$ifDEF CPU64}
  Arch = '64';
  {$ENDIF}


const

  CompileDate = {$I %DATE%};  // z. B. '2025/07/25'
  CompileTime = {$I %TIME%};  // z. B. '17:42:33'

  // Some field types used in e.g. RDB$FIELDS
  // todo: (low priority) perhaps move to enumeration with fixed constant values
  BlobType = 261;
  CharType = 14;
  CStringType = 40; // probably null-terminated string used for UDFs
  VarCharType = 37;

  // Character Sets und Collations stehen NICHT mehr hier, sondern in der
  // zentralen Unit common/fbcatalog.pas - versionsabhaengig und an einer
  // einzigen Stelle gepflegt.
  //   fbcatalog.GetCharacterSets(AVersion, AList)
  //   fbcatalog.GetCollations(Charset, AVersion, AList)
  //   fbcatalog.FBDefaultCharset  ('UTF8')
