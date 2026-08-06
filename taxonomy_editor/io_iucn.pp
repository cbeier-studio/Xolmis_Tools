unit io_iucn;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Dialogs, DB, SQLDB, SdfData, StrUtils;

  procedure ImportIucnData(aFilename: String);

implementation

uses
  utils_global, utils_dialogs, utils_taxonomy, data_getvalue, models_taxon, udm_taxa, udlg_loading;

procedure ImportIucnData(aFilename: String);
var
  CSV: TSdfDataSet;
  Repo: TTaxonRepository;
  FTaxon: TTaxon;
  FTaxonId: Integer;
  Qry: TSQLQuery;
  LNotFound: TStringList;
begin
  if not FileExists(aFilename) then
  begin
    MsgDlg(rsTitleImportFile, Format(rsErrorFileNotFound, [aFilename]), mtError);
    Exit;
  end;

  FTaxonId := 0;
  Parar := False;
  dlgLoading.Show;
  dlgLoading.UpdateProgress('Importing IUCN data...', 0);

  Repo := TTaxonRepository.Create(dmTaxa.sqlCon);
  FTaxon := TTaxon.Create();
  CSV := TSdfDataSet.Create(nil);
  LNotFound := TStringList.Create;
  try
    { Define CSV format settings }
    with CSV do
    begin
      CSV.AllowMultiLine := True;
      Delimiter := ',';
      FirstLineAsSchema := True;
      //CodePage := 'Windows-1252';    // ToDo: try to detect the file codepage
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
          FTaxon.Clear;
          FTaxonId := GetValidTaxon(CSV.FieldByName('scientificName').AsString);
          if FTaxonId > 0 then
            Repo.GetById(FTaxonId, FTaxon);

          if not FTaxon.IsNew then
          begin
            // If taxon exists, update it
            case CSV.FieldByName('redlistCategory').AsString of
              'Least Concern':         FTaxon.IucnStatus := 'LC';
              'Near Threatened':       FTaxon.IucnStatus := 'NT';
              'Vulnerable':            FTaxon.IucnStatus := 'VU';
              'Endangered':            FTaxon.IucnStatus := 'EN';
              'Critically Endangered': FTaxon.IucnStatus := 'CR';
              'Extinct in the Wild':   FTaxon.IucnStatus := 'EW';
              'Extinct':               FTaxon.IucnStatus := 'EX';
              'Data Deficient':        FTaxon.IucnStatus := 'DD';
            end;
            FTaxon.Extinct := FTaxon.IucnStatus = 'EX';

            Repo.Update(FTaxon);
          end
          else
          begin
            // If taxon does not exist, add to list
            LNotFound.AddPair(CSV.FieldByName('scientificName').AsString, CSV.FieldByName('redlistCategory').AsString);
          end;

          dlgLoading.Progress := CSV.RecNo;
          Application.ProcessMessages;
          CSV.Next;
        until CSV.Eof or Parar;

        if LNotFound.Count > 0 then
          LNotFound.SaveToFile(IncludeTrailingPathDelimiter(ExtractFileDir(aFilename)) + 'taxa_not_found.txt');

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
    FreeAndNil(FTaxon);
    Repo.Free;
  end;
end;

end.

