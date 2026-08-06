unit io_clements;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Dialogs, DB, SQLDB, SdfData, StrUtils;

  procedure ImportClementsData(aFilename: String);

implementation

uses
  utils_global, utils_dialogs, utils_taxonomy, data_getvalue, models_taxon, udm_taxa, udlg_loading;

procedure ImportClementsData(aFilename: String);
var
  CSV: TSdfDataSet;
  nRank: TZooRank;
  Repo: TTaxonRepository;
  FTaxon, FGenus: TTaxon;
  SynRepo: TSynonymRepository;
  FSynonym: TSynonym;
  VernRepo: TVernacularRepository;
  FVernacular: TVernacularName;
  Qry: TSQLQuery;
  FGenusId: Integer;
  EnglishFS: TFormatSettings;
  dummyFloat: Double;
  FChecklistVersion: String;
begin
  if not FileExists(aFilename) then
  begin
    MsgDlg(rsTitleImportFile, Format(rsErrorFileNotFound, [aFilename]), mtError);
    Exit;
  end;

  Parar := False;
  dlgLoading.Show;
  dlgLoading.UpdateProgress('Importing Clements/eBird checklist...', 0);

  GetLocaleFormatSettings(1033, EnglishFS);
  Repo := TTaxonRepository.Create(dmTaxa.sqlCon);
  SynRepo := TSynonymRepository.Create(dmTaxa.sqlCon);
  VernRepo := TVernacularRepository.Create(dmTaxa.sqlCon);
  FTaxon := TTaxon.Create();
  FSynonym := TSynonym.Create();
  FVernacular := TVernacularName.Create();
  CSV := TSdfDataSet.Create(nil);
  try
    { Define CSV format settings }
    with CSV do
    begin
      CSV.AllowMultiLine := True;
      Delimiter := ';';
      FirstLineAsSchema := True;
      CodePage := 'Windows-1252';    // ToDo: try to detect the file codepage
      //Schema.AddDelimitedText(BandingSchema, ';', True);
      FileName := aFilename;
      Open;
      Last;
    end;

    dlgLoading.Max := CSV.RecordCount;

    if CSV.RecordCount > 0 then
    begin
      if not dmTaxa.sqlTrans.Active then
        dmTaxa.sqlTrans.StartTransaction;
      try
        Qry := TSQLQuery.Create(nil);
        with Qry, SQL do
        try
          DataBase := dmTaxa.sqlCon;
          Add('UPDATE zoo_taxa SET accepted_status = 0 WHERE (rank_id > :rank_id)');
          ParamByName('rank_id').AsInteger := GetRankKey(trSuperspecies);
          ExecSQL;
        finally
          FreeAndNil(Qry);
        end;

        CSV.First;
        repeat
          FTaxon.Clear;
          FSynonym.Clear;
          FVernacular.Clear;
          Repo.FindBy('full_name', CSV.FieldByName('scientific name').AsString, FTaxon);

          if not FTaxon.IsNew then
          begin
            // If taxon exists, update it
            case CSV.FieldByName('category').AsString of
              'order':              FTaxon.RankId := trOrder;
              'family':             FTaxon.RankId := trFamily;
              'species':            FTaxon.RankId := trSpecies;
              'subspecies':         FTaxon.RankId := trSubspecies;
              'group (monotypic)':  FTaxon.RankId := trMonotypicGroup;
              'group (polytypic)':  FTaxon.RankId := trPolitypicGroup;
              'domestic':           FTaxon.RankId := trDomestic;
              'form':               FTaxon.RankId := trForm;
              'spuh':               FTaxon.RankId := trSpuh;
              'slash':              FTaxon.RankId := trSlash;
              'hybrid':             FTaxon.RankId := trHybrid;
              'intergrade':         FTaxon.RankId := trIntergrade;
            end;
            if CSV.FindField('authority') <> nil then
              FTaxon.Authorship := CSV.FieldByName('authority').AsString;
            // sort v0000
            if CSV.Fields[0].AsString <> EmptyStr then
            begin
              if TryStrToFloat(CSV.Fields[0].AsString, dummyFloat) then
                FTaxon.SortNum := dummyFloat
              else
                FTaxon.SortNum := StrToFloat(CSV.Fields[0].AsString, EnglishFS);
            end;
            if CSV.FindField('species_code') <> nil then
              FTaxon.EbirdCode := CSV.FieldByName('species_code').AsString;
            if CSV.FindField('taxon concept ID') <> nil then
              FTaxon.ConceptId := CSV.FieldByName('taxon concept ID').AsString;
            if CSV.FieldByName('range').AsString <> EmptyStr then
              FTaxon.Distribution := CSV.FieldByName('range').AsString;
            FTaxon.Extinct := CSV.FieldByName('extinct').AsString = '1';
            if CSV.FieldByName('extinct year').AsString <> EmptyStr then
              FTaxon.ExtinctionYear := CSV.FieldByName('extinct year').AsString;
            FTaxon.Accepted := True;

            Repo.Update(FTaxon);

            SynRepo.FindByTaxon(FTaxon.Id, FTaxon.FullName, FSynonym);
            if not FSynonym.IsNew then
            begin
              FSynonym.Valid := True;
              SynRepo.Update(FSynonym);
            end
            else
            begin
              FSynonym.FullName := FTaxon.FullName;
              FSynonym.TaxonId := FTaxon.Id;
              FSynonym.Valid := True;
              SynRepo.Insert(FSynonym);
            end;

            VernRepo.FindByTaxon(FTaxon.Id, CSV.FieldByName('English name').AsString, FVernacular);
            SetNotPreferredVernaculars(FTaxon.Id, GetKey('languages', 'language_id', 'macrolanguage_code', 'en'));
            if not FVernacular.IsNew then
            begin
              FVernacular.Active := True;
              FVernacular.Preferred := True;
              VernRepo.Update(FVernacular);
            end
            else
            begin
              FVernacular.TaxonId := FTaxon.Id;
              FVernacular.LanguageId := GetKey('languages', 'language_id', 'macrolanguage_code', 'en');
              FVernacular.VernacularName := CSV.FieldByName('English name').AsString;
              FVernacular.Preferred := True;
              VernRepo.Insert(FVernacular);
            end;
          end
          else
          begin
            // If taxon does not exist, insert it
            case CSV.FieldByName('category').AsString of
              'order':              FTaxon.RankId := trOrder;
              'family':             FTaxon.RankId := trFamily;
              'species':            FTaxon.RankId := trSpecies;
              'subspecies':         FTaxon.RankId := trSubspecies;
              'group (monotypic)':  FTaxon.RankId := trMonotypicGroup;
              'group (polytypic)':  FTaxon.RankId := trPolitypicGroup;
              'domestic':           FTaxon.RankId := trDomestic;
              'form':               FTaxon.RankId := trForm;
              'spuh':               FTaxon.RankId := trSpuh;
              'slash':              FTaxon.RankId := trSlash;
              'hybrid':             FTaxon.RankId := trHybrid;
              'intergrade':         FTaxon.RankId := trIntergrade;
            end;

            FTaxon.FullName := CSV.FieldByName('scientific name').AsString;
            FTaxon.FormattedName := FormattedBirdName(CSV.FieldByName('scientific name').AsString, GetRankKey(FTaxon.RankId));

            if (FTaxon.RankId = trFamily) then
            begin
              FTaxon.ParentTaxonId := GetKey('zoo_taxa', 'taxon_id', 'full_name', CSV.FieldByName('order').AsString);
            end
            else
            if (FTaxon.RankId = trSpecies) or (FTaxon.RankId = trSpuh) then
            begin
              if (Pos('/', CSV.FieldByName('scientific name').AsString) > 0) then
              begin
                FGenusId := GetKey('zoo_taxa', 'taxon_id', 'full_name',
                    ExtractWord(1, CSV.FieldByName('family').AsString, [' ']));
              end
              else
              if not (Repo.Exists(GetKey('zoo_taxa', 'taxon_id', 'full_name',
                  ExtractWord(1, CSV.FieldByName('scientific name').AsString, [' '])))) then
              begin
                FGenus := TTaxon.Create();
                try
                  FGenus.FullName := ExtractWord(1, CSV.FieldByName('scientific name').AsString, [' ']);
                  FGenus.RankId := trGenus;
                  FGenus.FormattedName := FormattedBirdName(FGenus.FullName, GetRankKey(FGenus.RankId));
                  FGenus.ParentTaxonId := GetKey('zoo_taxa', 'taxon_id', 'full_name',
                    ExtractWord(1, CSV.FieldByName('family').AsString, [' ']));
                  FGenus.Extinct := False;
                  FGenus.Accepted := True;

                  Repo.Insert(FGenus);

                  FGenusId := FGenus.Id;
                finally
                  FreeAndNil(FGenus);
                end;
              end
              else
                FGenusId := GetKey('zoo_taxa', 'taxon_id', 'full_name',
                  ExtractWord(1, CSV.FieldByName('scientific name').AsString, [' ']));

              FTaxon.ParentTaxonId := FGenusId;
            end
            else
            if (FTaxon.RankId = trSubspecies) or (FTaxon.RankId = trMonotypicGroup) or
              (FTaxon.RankId = trPolitypicGroup) then
              FTaxon.ParentTaxonId := GetKey('zoo_taxa', 'taxon_id', 'full_name',
                  ExtractWord(1, CSV.FieldByName('scientific name').AsString, [' ']) + ' ' +
                  ExtractWord(2, CSV.FieldByName('scientific name').AsString, [' ']));

            FTaxon.Extinct := CSV.FieldByName('extinct').AsString = '1';
            if CSV.FieldByName('extinct year').AsString <> EmptyStr then
              FTaxon.ExtinctionYear := CSV.FieldByName('extinct year').AsString;
            // sort v0000
            if CSV.Fields[0].AsString <> EmptyStr then
            begin
              if TryStrToFloat(CSV.Fields[0].AsString, dummyFloat) then
                FTaxon.SortNum := dummyFloat
              else
                FTaxon.SortNum := StrToFloat(CSV.Fields[0].AsString, EnglishFS);
            end;
            if CSV.FindField('species_code') <> nil then
              FTaxon.EbirdCode := CSV.FieldByName('species_code').AsString;
            if CSV.FindField('taxon concept ID') <> nil then
              FTaxon.ConceptId := CSV.FieldByName('taxon concept ID').AsString;

            if CSV.FindField('authority') <> nil then
              FTaxon.Authorship := CSV.FieldByName('authority').AsString;

            if CSV.FieldByName('range').AsString <> EmptyStr then
              FTaxon.Distribution := CSV.FieldByName('range').AsString;
            FTaxon.Accepted := True;

            Repo.Insert(FTaxon);

            FSynonym.FullName := FTaxon.FullName;
            FSynonym.TaxonId := FTaxon.Id;
            FSynonym.Valid := True;
            SynRepo.Insert(FSynonym);

            FVernacular.TaxonId := FTaxon.Id;
            FVernacular.LanguageId := GetKey('languages', 'language_id', 'macrolanguage_code', 'en');
            FVernacular.VernacularName := CSV.FieldByName('English name').AsString;
            FVernacular.Preferred := True;
            VernRepo.Insert(FVernacular);
          end;

          dlgLoading.Progress := CSV.RecNo;
          Application.ProcessMessages;
          CSV.Next;
        until CSV.Eof or Parar;

        dlgLoading.Hide;
        if Parar then
        begin
          dmTaxa.sqlTrans.RollbackRetaining;
          MsgDlg(rsTitleImportFile, rsImportCanceledByUser, mtWarning);
        end
        else
        begin
          dmTaxa.sqlTrans.CommitRetaining;
          MsgDlg(rsTitleImportFile, rsSuccessfulImport, mtInformation);
        end;
      except
        dmTaxa.sqlTrans.RollbackRetaining;
        raise;
      end;

    end
    else
      MsgDlg(rsTitleImportFile, rsErrorFileIsEmpty, mtError);
  finally
    if dlgLoading.Visible then
      dlgLoading.Hide;
    dlgLoading.Max := 100;
    CSV.Close;
    FreeAndNil(CSV);
    FreeAndNil(FVernacular);
    FreeAndNil(FSynonym);
    FreeAndNil(FTaxon);
    VernRepo.Free;
    Repo.Free;
  end;
end;

end.

