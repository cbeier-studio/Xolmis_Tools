unit io_ioc;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Dialogs, DB, SQLDB, SdfData, StrUtils;

  procedure ImportIocData(aFilename: String);

implementation

uses
  utils_global, utils_dialogs, utils_taxonomy, models_taxon, data_getvalue, udm_taxa, udlg_loading;

procedure ImportIocData(aFilename: String);
var
  CSV: TSdfDataSet;
  Repo: TTaxonRepository;
  FTaxon: TTaxon;
  FTaxonId: Integer;
  FVern: TVernacularName;
  FVernRepo: TVernacularRepository;
  Qry: TSQLQuery;
  LNotFound: TStringList;
  FEnglish, FSpanish, FPortuguese: String;
begin
  if not FileExists(aFilename) then
  begin
    MsgDlg(rsTitleImportFile, Format(rsErrorFileNotFound, [aFilename]), mtError);
    Exit;
  end;

  FTaxonId := 0;
  Parar := False;
  dlgLoading.Show;
  dlgLoading.UpdateProgress('Importing IOC data...', 0);

  Repo := TTaxonRepository.Create(dmTaxa.sqlCon);
  FTaxon := TTaxon.Create();
  FVernRepo := TVernacularRepository.Create(dmTaxa.sqlCon);
  FVern := TVernacularName.Create();
  CSV := TSdfDataSet.Create(nil);
  LNotFound := TStringList.Create;
  try
    { Define CSV format settings }
    with CSV do
    begin
      CSV.AllowMultiLine := True;
      Delimiter := ';';
      FirstLineAsSchema := True;
      CodePage := 'UTF-8';    // ToDo: try to detect the file codepage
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
        CSV.First;
        repeat
          FEnglish := '';
          FSpanish := '';
          FPortuguese := '';

          FEnglish := CSV.FieldByName('English').AsString;
          FSpanish := CSV.FieldByName('Spanish').AsString;
          FPortuguese := CSV.FieldByName('Portuguese (Lusophone)').AsString;

          FTaxon.Clear;
          FTaxonId := GetValidTaxon(CSV.FieldByName('IOC_15.2').AsString);
          if FTaxonId > 0 then
            Repo.GetById(FTaxonId, FTaxon);

          if not FTaxon.IsNew then
          begin
            // If taxon exists
            if FEnglish <> '' then
            begin
              FVern.Clear;
              FVernRepo.FindByTaxon(FTaxonId, FEnglish, FVern);
              if FVern.IsNew then
              begin
                FVern.LanguageId := GetKey('languages', 'language_id', 'language_name', 'English');
                FVern.TaxonId := FTaxonId;
                FVern.VernacularName := FEnglish;
                FVern.Preferred := False;

                FVernRepo.Insert(FVern);
              end;
            end;

            if FSpanish <> '' then
            begin
              FVern.Clear;
              FVernRepo.FindByTaxon(FTaxonId, FSpanish, FVern);
              if FVern.IsNew then
              begin
                FVern.LanguageId := GetKey('languages', 'language_id', 'language_name', 'Spanish');
                FVern.TaxonId := FTaxonId;
                FVern.VernacularName := FSpanish;
                FVern.Preferred := False;

                FVernRepo.Insert(FVern);
              end;
            end;

            if FPortuguese <> '' then
            begin
              FVern.Clear;
              FVernRepo.FindByTaxon(FTaxonId, FPortuguese, FVern);
              if FVern.IsNew then
              begin
                FVern.LanguageId := GetKey('languages', 'language_id', 'language_name', 'Portuguese');
                FVern.TaxonId := FTaxonId;
                FVern.VernacularName := FPortuguese;
                FVern.Preferred := False;

                FVernRepo.Insert(FVern);
              end;
            end;
          end
          else
          begin
            // If taxon does not exist, add to list
            LNotFound.AddPair(CSV.FieldByName('IOC_15.2').AsString, FEnglish + ';' + FSpanish + ';' + FPortuguese);
          end;

          dlgLoading.Progress := CSV.RecNo;
          Application.ProcessMessages;
          CSV.Next;
        until CSV.Eof or Parar;

        if LNotFound.Count > 0 then
          LNotFound.SaveToFile(IncludeTrailingPathDelimiter(ExtractFileDir(aFilename)) + 'ioc_taxa_not_found.txt');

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
    FreeAndNil(LNotFound);
    CSV.Close;
    FreeAndNil(CSV);
    FreeAndNil(FVern);
    FVernRepo.Free;
    FreeAndNil(FTaxon);
    Repo.Free;
  end;
end;

end.

