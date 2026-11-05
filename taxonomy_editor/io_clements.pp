unit io_clements;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Dialogs, DB, SQLDB, SdfData, StrUtils;

  procedure ImportClementsData(const aFilename: String; const aReleaseVersion: String);

implementation

uses
  utils_global, utils_dialogs, utils_taxonomy, data_getvalue, models_taxon, udm_taxa, udlg_loading;

function CategoryToZooRank(const aCategory: String): TZooRank;
begin
  case LowerCase(Trim(aCategory)) of
    'order':              Result := trOrder;
    'family':             Result := trFamily;
    'species':            Result := trSpecies;
    'subspecies':         Result := trSubspecies;
    'group (monotypic)':  Result := trMonotypicGroup;
    'group (polytypic)':  Result := trPolitypicGroup;
    'domestic':           Result := trDomestic;
    'form':               Result := trForm;
    'spuh':               Result := trSpuh;
    'slash':              Result := trSlash;
    'hybrid':             Result := trHybrid;
    'intergrade':         Result := trIntergrade;
  else
    Result := trNone;
  end;
end;

{ Resolve o ParentTaxonId para qualquer linha do CSV (tanto no Insert quanto no Update),
  criando o Gênero automaticamente caso ainda não exista }
function ResolveParentTaxonId(CSV: TSdfDataSet; aRank: TZooRank; Repo: TTaxonRepository;
  aActivePolytypicGroupId: Integer): Integer;
var
  SciName, FamName, GenusName, SpeciesBinomial: String;
  FGenus: TTaxon;
begin
  Result := 0;
  SciName := Trim(CSV.FieldByName('scientific name').AsString);
  FamName := ExtractWord(1, Trim(CSV.FieldByName('family').AsString), [' ', '(']);

  case aRank of
    trFamily:
      Result := GetKey('zoo_taxa', 'taxon_id', 'full_name', Trim(CSV.FieldByName('order').AsString));

    trSpecies, trSpuh, trSlash, trHybrid, trDomestic:
      begin
        // Se for um spuh/slash de nível de família (ex: "Trochilidae sp.") ou intergenérico com barra
        if (Pos('/', SciName) > 0) or (SameText(ExtractWord(1, SciName, [' ']), FamName)) then
          Result := GetKey('zoo_taxa', 'taxon_id', 'full_name', FamName)
        else
        begin
          GenusName := ExtractWord(1, SciName, [' ']);
          Result := GetKey('zoo_taxa', 'taxon_id', 'full_name', GenusName);
          if not Repo.Exists(Result) then
          begin
            FGenus := TTaxon.Create();
            try
              FGenus.FullName := GenusName;
              FGenus.RankId := trGenus;
              FGenus.FormattedName := FormattedBirdName(FGenus.FullName, GetRankKey(FGenus.RankId));
              FGenus.ParentTaxonId := GetKey('zoo_taxa', 'taxon_id', 'full_name', FamName);
              FGenus.Extinct := False;
              FGenus.Accepted := True;
              Repo.Insert(FGenus);
              // Garante que o gênero recém-inserido fique com accepted_status = 1
              Repo.Update(FGenus);
              Result := FGenus.Id;
            finally
              FreeAndNil(FGenus);
            end;
          end;
        end;
      end;

    trSubspecies, trMonotypicGroup, trPolitypicGroup, trForm, trIntergrade:
      begin
        SpeciesBinomial := ExtractWord(1, SciName, [' ']) + ' ' + ExtractWord(2, SciName, [' ']);
        // O CSV lista cada grupo politípico imediatamente antes das subespécies
        // que pertencem a ele. Nesse caso, a subespécie deve herdar a hierarquia
        // do grupo, não diretamente da espécie.
        if (aRank = trSubspecies) and (aActivePolytypicGroupId > 0) then
          Result := aActivePolytypicGroupId
        else
          Result := GetKey('zoo_taxa', 'taxon_id', 'full_name', SpeciesBinomial);
      end;
  end;
end;

procedure ImportClementsData(const aFilename: String; const aReleaseVersion: String);
var
  CSV: TSdfDataSet;
  NewRank, OldRank: TZooRank;
  Repo: TTaxonRepository;
  FTaxon: TTaxon;
  SynRepo: TSynonymRepository;
  FSynonym: TSynonym;
  VernRepo: TVernacularRepository;
  FVernacular: TVernacularName;
  LinkRepo: TLineageLinkRepository;
  FLink: TLineageLink;
  Qry: TSQLQuery;
  EnglishFS: TFormatSettings;
  dummyFloat: Double;
  EngLangId, OldSpeciesParentId: Integer;
  ActivePolytypicGroupId: Integer;
  SciName, EbirdCode, OldFullName: String;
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
  // Faz cache do ID do idioma Inglês uma única vez fora do loop!
  EngLangId := GetKey('languages', 'language_id', 'macrolanguage_code', 'en');

  Repo := TTaxonRepository.Create(dmTaxa.sqlCon);
  SynRepo := TSynonymRepository.Create(dmTaxa.sqlCon);
  VernRepo := TVernacularRepository.Create(dmTaxa.sqlCon);
  LinkRepo := TLineageLinkRepository.Create(dmTaxa.sqlCon);
  FTaxon := TTaxon.Create();
  FSynonym := TSynonym.Create();
  FVernacular := TVernacularName.Create();
  FLink := TLineageLink.Create();
  CSV := TSdfDataSet.Create(nil);
  try
    with CSV do
    begin
      AllowMultiLine := True;
      Delimiter := ',';
      FirstLineAsSchema := True;
      CodePage := 'UTF-8';
      FileName := aFilename;
      Open;
      Last;
    end;

    dlgLoading.Max := CSV.RecordCount;

    if CSV.RecordCount > 0 then
    begin
      ActivePolytypicGroupId := 0;
      if not dmTaxa.sqlTrans.Active then
        dmTaxa.sqlTrans.StartTransaction;
      try
        // 1. Desmarca accepted_status de todos os táxons exceto Gêneros e Superespécies
        Qry := TSQLQuery.Create(nil);
        try
          Qry.DataBase := dmTaxa.sqlCon;
          Qry.SQL.Text := 'UPDATE zoo_taxa SET accepted_status = 0 WHERE (rank_id > :rank_id)';
          Qry.ParamByName('rank_id').AsInteger := GetRankKey(trSuperspecies);
          Qry.ExecSQL;
        finally
          FreeAndNil(Qry);
        end;

        CSV.First;
        repeat
          FTaxon.Clear;
          FSynonym.Clear;
          FVernacular.Clear;

          SciName := Trim(CSV.FieldByName('scientific name').AsString);
          NewRank := CategoryToZooRank(CSV.FieldByName('category').AsString);
          // A lista é ordenada por espécie e agrupa as subespécies sob o grupo
          // politípico que aparece imediatamente antes delas.
          if NewRank = trSpecies then
            ActivePolytypicGroupId := 0;
          if CSV.FindField('species_code') <> nil then
            EbirdCode := Trim(CSV.FieldByName('species_code').AsString)
          else
            EbirdCode := EmptyStr;

          // Tenta localizar primeiro pelo full_name exato
          Repo.FindBy('full_name', SciName, FTaxon);

          // Se não achou pelo nome, tenta pelo ebird_code (captura mudanças de gênero/ortografia!)
          if FTaxon.IsNew and (EbirdCode <> EmptyStr) then
            Repo.FindBy('ebird_code', EbirdCode, FTaxon);

          if not FTaxon.IsNew then
          begin
            // Guarda estado anterior para detectar mudanças automáticas (ex: elevação de subespécie)
            OldFullName := FTaxon.FullName;
            OldRank := FTaxon.RankId;
            OldSpeciesParentId := FTaxon.SpeciesId;

            FTaxon.RankId := NewRank;
            FTaxon.FullName := SciName;
            FTaxon.FormattedName := FormattedBirdName(SciName, GetRankKey(FTaxon.RankId));
            FTaxon.ParentTaxonId := ResolveParentTaxonId(CSV, FTaxon.RankId, Repo,
              ActivePolytypicGroupId);

            if CSV.FindField('authority') <> nil then
              FTaxon.Authorship := CSV.FieldByName('authority').AsString;

            if CSV.Fields[0].AsString <> EmptyStr then
            begin
              if TryStrToFloat(CSV.Fields[0].AsString, dummyFloat) then
                FTaxon.SortNum := dummyFloat
              else
                FTaxon.SortNum := StrToFloat(CSV.Fields[0].AsString, EnglishFS);
            end;

            if EbirdCode <> EmptyStr then
              FTaxon.EbirdCode := EbirdCode;
            if CSV.FindField('taxon concept ID') <> nil then
              FTaxon.ConceptId := CSV.FieldByName('taxon concept ID').AsString;
            if CSV.FieldByName('range').AsString <> EmptyStr then
              FTaxon.Distribution := CSV.FieldByName('range').AsString;

            FTaxon.Extinct := CSV.FieldByName('extinct').AsString = '1';
            if CSV.FieldByName('extinct year').AsString <> EmptyStr then
              FTaxon.ExtinctionYear := CSV.FieldByName('extinct year').AsString;
            FTaxon.Accepted := True;

            Repo.Update(FTaxon);

            // Se o nome científico mudou (ex: mudança de gênero), desvalida o sinônimo antigo
            if not SameText(OldFullName, FTaxon.FullName) then
            begin
              SynRepo.FindByTaxon(FTaxon.Id, OldFullName, FSynonym);
              if not FSynonym.IsNew then
              begin
                FSynonym.Valid := False;
                SynRepo.Update(FSynonym);
              end;
              FSynonym.Clear;
            end;

            // Se era uma subespécie/grupo e virou espécie na planilha (SPLIT automático detectado!)
            if (OldRank in [trSubspecies, trMonotypicGroup, trPolitypicGroup]) and
               (NewRank = trSpecies) and (OldSpeciesParentId > 0) and (aReleaseVersion <> EmptyStr) then
            begin
              FLink.Clear;
              FLink.ReleaseVersion := aReleaseVersion;
              FLink.LinkType := 'SPLIT';
              FLink.SourceTaxonId := OldSpeciesParentId;
              FLink.TargetTaxonId := FTaxon.Id;
              FLink.ResolutionMode := 'GEO_BBOX';
              LinkRepo.UpsertLink(FLink);
            end;
          end
          else
          begin
            // Táxon inédito na base: Insere
            FTaxon.RankId := NewRank;
            FTaxon.FullName := SciName;
            FTaxon.FormattedName := FormattedBirdName(SciName, GetRankKey(FTaxon.RankId));
            FTaxon.ParentTaxonId := ResolveParentTaxonId(CSV, FTaxon.RankId, Repo,
              ActivePolytypicGroupId);

            FTaxon.Extinct := CSV.FieldByName('extinct').AsString = '1';
            if CSV.FieldByName('extinct year').AsString <> EmptyStr then
              FTaxon.ExtinctionYear := CSV.FieldByName('extinct year').AsString;

            if CSV.Fields[0].AsString <> EmptyStr then
            begin
              if TryStrToFloat(CSV.Fields[0].AsString, dummyFloat) then
                FTaxon.SortNum := dummyFloat
              else
                FTaxon.SortNum := StrToFloat(CSV.Fields[0].AsString, EnglishFS);
            end;

            FTaxon.EbirdCode := EbirdCode;
            if CSV.FindField('taxon concept ID') <> nil then
              FTaxon.ConceptId := CSV.FieldByName('taxon concept ID').AsString;
            if CSV.FindField('authority') <> nil then
              FTaxon.Authorship := CSV.FieldByName('authority').AsString;
            if CSV.FieldByName('range').AsString <> EmptyStr then
              FTaxon.Distribution := CSV.FieldByName('range').AsString;
            FTaxon.Accepted := True;

            Repo.Insert(FTaxon);
            // Como TTaxonRepository.Insert não inclui accepted_status no SQL, chamamos Update
            Repo.Update(FTaxon);
          end;

          // Guarda o grupo atual para as linhas de subespécies seguintes.
          if NewRank = trPolitypicGroup then
            ActivePolytypicGroupId := FTaxon.Id;

          // Atualiza ou insere o sinônimo válido atual
          FSynonym.Clear;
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

          // Atualiza ou insere o nome vernacular em Inglês
          if (EngLangId > 0) and (Trim(CSV.FieldByName('English name').AsString) <> EmptyStr) then
          begin
            FVernacular.Clear;
            VernRepo.FindByTaxon(FTaxon.Id, CSV.FieldByName('English name').AsString, FVernacular);
            SetNotPreferredVernaculars(FTaxon.Id, EngLangId);
            if not FVernacular.IsNew then
            begin
              FVernacular.Active := True;
              FVernacular.Preferred := True;
              VernRepo.Update(FVernacular);
            end
            else
            begin
              FVernacular.TaxonId := FTaxon.Id;
              FVernacular.LanguageId := EngLangId;
              FVernacular.VernacularName := CSV.FieldByName('English name').AsString;
              FVernacular.Preferred := True;
              VernRepo.Insert(FVernacular);
            end;
          end;

          dlgLoading.Progress := CSV.RecNo;
          if (CSV.RecNo mod 250) = 0 then
            Application.ProcessMessages;
          CSV.Next;
        until CSV.Eof or Parar;

        // 2. Desativa Gêneros que ficaram sem nenhuma espécie aceita após a importação
        Qry := TSQLQuery.Create(nil);
        try
          Qry.DataBase := dmTaxa.sqlCon;
          Qry.SQL.Text :=
            'UPDATE zoo_taxa SET accepted_status = 0 ' +
            'WHERE rank_id = :genus_rank ' +
            '  AND NOT EXISTS (' +
            '    SELECT 1 FROM zoo_taxa child ' +
            '    WHERE child.parent_taxon_id = zoo_taxa.taxon_id AND child.accepted_status = 1' +
            '  )';
          Qry.ParamByName('genus_rank').AsInteger := GetRankKey(trGenus);
          Qry.ExecSQL;
        finally
          FreeAndNil(Qry);
        end;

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
    FreeAndNil(FLink);
    FreeAndNil(FVernacular);
    FreeAndNil(FSynonym);
    FreeAndNil(FTaxon);
    FreeAndNil(LinkRepo);
    FreeAndNil(VernRepo);
    FreeAndNil(SynRepo);
    FreeAndNil(Repo);
  end;
end;

end.

