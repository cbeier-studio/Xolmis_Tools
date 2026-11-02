unit data_getvalue;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, DateUtils, data_types;

  function GetKey(aTable, aKeyField, aNameField, aNameValue: String): Integer;
  function GetName(aTable, aNameField, aKeyField: String; aKeyValue: Integer): String;
  function GetPrimaryKey(aDataSet: TDataSet): String;
  function GetValidTaxon(aName: String): Integer;
  function GetLanguageCode(aLanguageId: Integer): String;

  function GetLastInsertedKey(aTableType: TTableType): Integer;

  procedure GetTimeStamp(aField: TField; aTimeStampField: TDateTime);

implementation

uses
  udm_taxa;

function GetKey(aTable, aKeyField, aNameField, aNameValue: String): Integer;
var
  Qry: TSQLQuery;
begin
  Result := 0;

  if aNameValue = '' then
    Exit;

  Qry := TSQLQuery.Create(dmTaxa.sqlCon);
  with Qry, SQL do
  try
    MacroCheck := True;
    DataBase := dmTaxa.sqlCon;
    Clear;
    Add('SELECT %keyf FROM %tabname WHERE %uniquef = :uniquev');
    MacroByName('TABNAME').Value := aTable;
    MacroByName('KEYF').Value := aKeyField;
    MacroByName('UNIQUEF').Value := aNameField;
    ParamByName('UNIQUEV').AsString := aNameValue;
    // GravaLogSQL(SQL);
    Open;
    First;
    if not(IsEmpty) then
      Result := FieldByName(aKeyField).AsInteger;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

function GetName(aTable, aNameField, aKeyField: String; aKeyValue: Integer): String;
var
  Qry: TSQLQuery;
begin
  if aKeyValue > 0 then
  begin
    Qry := TSQLQuery.Create(dmTaxa.sqlCon);
    with Qry, SQL do
    try
      MacroCheck := True;
      DataBase := dmTaxa.sqlCon;
      Clear;
      Add('SELECT %uniquef FROM %tabname WHERE %keyf = :keyv');
      MacroByName('UNIQUEF').Value := aNameField;
      MacroByName('TABNAME').Value := aTable;
      MacroByName('KEYF').Value := aKeyField;
      ParamByName('KEYV').AsInteger := aKeyValue;
      // GravaLogSQL(SQL);
      Open;
      First;
      if not(IsEmpty) then
      begin
        Result := FieldByName(aNameField).AsString;
      end;
      Close;
    finally
      FreeAndNil(Qry);
    end;
  end;
end;

function GetPrimaryKey(aDataSet: TDataSet): String;
var
  i: Integer;
begin
  Result := EmptyStr;

  for i := 0 to aDataSet.FieldCount - 1 do
  begin
    if pfInKey in aDataSet.Fields[i].ProviderFlags then
      Result := aDataSet.Fields[i].FieldName;
    Break;
  end;
end;

function GetLastInsertedKey(aTableType: TTableType): Integer;
var
  Qry: TSQLQuery;
begin
  Result := 0;

  Qry := TSQLQuery.Create(dmTaxa.sqlCon);
  with Qry, SQL do
  try
    MacroCheck := True;
    DataBase := dmTaxa.sqlCon;
    Transaction := dmTaxa.sqlTrans;
    Clear;
    { SQLite }
    Add('SELECT DISTINCT last_insert_rowid() FROM %tabname');
    MacroByName('TABNAME').Value := TABLE_NAMES[aTableType];
    Open;
    Result := Fields[0].AsInteger;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure GetTimeStamp(aField: TField; aTimeStampField: TDateTime);
var
  vTimeStamp: TDateTime;
begin
  if not (aField.IsNull) then
    if TryISOStrToDateTime(aField.AsString, vTimeStamp) then
      aTimeStampField := vTimeStamp
    else
      aTimeStampField := aField.AsDateTime;
end;

function GetValidTaxon(aName: String): Integer;
var
  Qry: TSQLQuery;
begin
  Result := 0;

  if aName = '' then
    Exit;

  Qry := TSQLQuery.Create(dmTaxa.sqlCon);
  with Qry, SQL do
  try
    MacroCheck := True;
    DataBase := dmTaxa.sqlCon;
    Clear;
    Add('SELECT taxon_id FROM zoo_taxa_synonyms WHERE full_name = :aname COLLATE NOCASE');
    ParamByName('aname').AsString := aName;
    // GravaLogSQL(SQL);
    Open;
    if not(IsEmpty) then
      Result := FieldByName('taxon_id').AsInteger;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

function GetLanguageCode(aLanguageId: Integer): String;
var
  Qry: TSQLQuery;
  aMacro, aCountry, aVariation: String;
begin
  Result := '';
  aMacro := '';
  aCountry := '';
  aVariation := '';

  if aLanguageId = 0 then
    Exit;

  Qry := TSQLQuery.Create(dmTaxa.sqlCon);
  with Qry, SQL do
  try
    MacroCheck := True;
    DataBase := dmTaxa.sqlCon;
    Clear;
    Add('SELECT macrolanguage_code, country_code, variation_code FROM languages WHERE language_id = :aid');
    ParamByName('aid').AsInteger := aLanguageId;
    // GravaLogSQL(SQL);
    Open;
    if not(IsEmpty) then
    begin
      aMacro := FieldByName('macrolanguage_code').AsString;
      aCountry := FieldByName('country_code').AsString;
      aVariation := FieldByName('variation_code').AsString;
    end;
    Close;
  finally
    FreeAndNil(Qry);
  end;

  if (aMacro <> '') and (aCountry = '') and (aVariation = '') then
    Result := aMacro
  else
  if (aMacro <> '') and (aCountry <> '') and (aVariation = '') then
    Result := Format('%s-%s', [aMacro, aCountry])
  else
  if (aMacro <> '') and (aCountry <> '') and (aVariation <> '') then
    Result := Format('%s-%s-%s', [aMacro, aCountry, aVariation]);
end;

end.

