unit udlg_lineage_links;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, Forms, Controls, Graphics, Dialogs, ExtCtrls,
  StdCtrls, Spin, DBGrids, Buttons, models_taxon;

type

  { TdlgLineageLinks }

  TdlgLineageLinks = class(TForm)
    btnAdd: TBitBtn;
    btnClose: TBitBtn;
    btnDelete: TBitBtn;
    btnSaveLink: TBitBtn;
    cbLinkType: TComboBox;
    cbResolutionMode: TComboBox;
    chkDefaultTarget: TCheckBox;
     chkUseBBox: TCheckBox;
    dsLinks: TDataSource;
    grdLinks: TDBGrid;
    edtFilterVersion: TEdit;
    edtHintEN: TEdit;
    edtHintES: TEdit;
    edtHintPT: TEdit;
    edtSourceTaxonId: TSpinEdit;
    edtTargetTaxonId: TSpinEdit;
    fseMaxLat: TFloatSpinEdit;
    fseMaxLon: TFloatSpinEdit;
    fseMinLat: TFloatSpinEdit;
    fseMinLon: TFloatSpinEdit;
    gbBBox: TGroupBox;
    gbDetails: TGroupBox;
    gbHints: TGroupBox;
    lblFilterVer: TLabel;
    lblHintEN: TLabel;
    lblHintES: TLabel;
    lblHintPT: TLabel;
    lblLinkType: TLabel;
    lblMaxLat: TLabel;
    lblMaxLon: TLabel;
    lblMinLat: TLabel;
    lblMinLon: TLabel;
    lblResMode: TLabel;
    lblSourceId: TLabel;
    lblSourceName: TLabel;
    lblTargetId: TLabel;
    lblTargetName: TLabel;
    pnlBottom: TPanel;
    pnlEditor: TPanel;
    pnlTop: TPanel;
    qryLinks: TSQLQuery;
    procedure btnAddClick(Sender: TObject);
    procedure btnDeleteClick(Sender: TObject);
    procedure btnSaveLinkClick(Sender: TObject);
    procedure chkUseBBoxChange(Sender: TObject);
    procedure dsLinksDataChange(Sender: TObject; Field: TField);
    procedure edtFilterVersionChange(Sender: TObject);
    procedure edtSourceTaxonIdChange(Sender: TObject);
    procedure edtTargetTaxonIdChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FRepo: TLineageLinkRepository;
    FCurrentLink: TLineageLink;
    FUpdatingUI: Boolean;
    procedure RefreshGrid;
    procedure LoadSelectedIntoEditor;
    procedure ClearEditorForNew;
    function LookupTaxonName(const aTaxonId: Integer): String;
  public
  end;

var
  dlgLineageLinks: TdlgLineageLinks;

implementation

{$R *.lfm}

uses
  udm_taxa, utils_dialogs;

{ TdlgLineageLinks }

procedure TdlgLineageLinks.FormCreate(Sender: TObject);
begin
  FRepo := TLineageLinkRepository.Create(dmTaxa.sqlCon);
  FCurrentLink := TLineageLink.Create;

  qryLinks.DataBase := dmTaxa.sqlCon;
  qryLinks.Transaction := dmTaxa.sqlTrans;
  dsLinks.DataSet := qryLinks;

  edtFilterVersion.Text := '2026';
  RefreshGrid;
end;

procedure TdlgLineageLinks.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FCurrentLink);
  FreeAndNil(FRepo);
end;

function TdlgLineageLinks.LookupTaxonName(const aTaxonId: Integer): String;
var
  Q: TSQLQuery;
begin
  Result := '(Não encontrado)';
  if aTaxonId <= 0 then Exit;
  Q := TSQLQuery.Create(nil);
  try
    Q.DataBase := dmTaxa.sqlCon;
    Q.SQL.Text := 'SELECT full_name, ebird_code, accepted_status FROM zoo_taxa WHERE taxon_id = :id';
    Q.ParamByName('id').AsInteger := aTaxonId;
    Q.Open;
    if not Q.EOF then
      Result := Format('%s [%s] (Aceito: %s)', [
        Q.FieldByName('full_name').AsString,
        Q.FieldByName('ebird_code').AsString,
        BoolToStr(Q.FieldByName('accepted_status').AsBoolean, 'Sim', 'Não')
      ]);
  finally
    Q.Free;
  end;
end;

procedure TdlgLineageLinks.RefreshGrid;
begin
  qryLinks.Close;
  qryLinks.SQL.Text :=
    'SELECT ' +
    '  l.link_id, ' +
    '  l.release_version, ' +
    '  l.link_type, ' +
    '  l.source_taxon_id, ' +
    '  s.full_name AS source_name, ' +
    '  l.target_taxon_id, ' +
    '  t.full_name AS target_name, ' +
    '  t.ebird_code AS target_code, ' +
    '  l.resolution_mode, ' +
    '  l.is_default_target ' +
    'FROM taxon_lineage_links l ' +
    'LEFT JOIN zoo_taxa s ON s.taxon_id = l.source_taxon_id ' +
    'LEFT JOIN zoo_taxa t ON t.taxon_id = l.target_taxon_id ' +
    'WHERE l.release_version = :ver ' +
    'ORDER BY l.link_type, s.full_name, t.sort_num';
  qryLinks.ParamByName('ver').AsString := Trim(edtFilterVersion.Text);
  qryLinks.Open;
  LoadSelectedIntoEditor;
end;

procedure TdlgLineageLinks.LoadSelectedIntoEditor;
var
  MinLat, MaxLat, MinLon, MaxLon: Double;
begin
  if FUpdatingUI then Exit;
  FUpdatingUI := True;
  try
    FCurrentLink.Clear;
    if qryLinks.IsEmpty or (qryLinks.FieldByName('link_id').IsNull) then
    begin
      ClearEditorForNew;
      Exit;
    end;

    FRepo.GetById(qryLinks.FieldByName('link_id').AsInteger, FCurrentLink);

    cbLinkType.ItemIndex := cbLinkType.Items.IndexOf(FCurrentLink.LinkType);
    if cbLinkType.ItemIndex < 0 then cbLinkType.ItemIndex := 0;

    cbResolutionMode.ItemIndex := cbResolutionMode.Items.IndexOf(FCurrentLink.ResolutionMode);
    if cbResolutionMode.ItemIndex < 0 then cbResolutionMode.ItemIndex := 0;

    edtSourceTaxonId.Value := FCurrentLink.SourceTaxonId;
    lblSourceName.Caption := LookupTaxonName(FCurrentLink.SourceTaxonId);

    edtTargetTaxonId.Value := FCurrentLink.TargetTaxonId;
    lblTargetName.Caption := LookupTaxonName(FCurrentLink.TargetTaxonId);

    chkDefaultTarget.Checked := FCurrentLink.IsDefaultTarget;

    if FCurrentLink.GetBBoxBounds(MinLat, MaxLat, MinLon, MaxLon) then
    begin
      chkUseBBox.Checked := True;
      fseMinLat.Value := MinLat;
      fseMaxLat.Value := MaxLat;
      fseMinLon.Value := MinLon;
      fseMaxLon.Value := MaxLon;
    end
    else
    begin
      chkUseBBox.Checked := False;
      fseMinLat.Value := -35.0;
      fseMaxLat.Value := 5.5;
      fseMinLon.Value := -75.0;
      fseMaxLon.Value := -34.0;
    end;
    gbBBox.Enabled := chkUseBBox.Checked;

    edtHintPT.Text := FCurrentLink.GetHint('pt_BR');
    edtHintEN.Text := FCurrentLink.GetHint('en');
    edtHintES.Text := FCurrentLink.GetHint('es');
  finally
    FUpdatingUI := False;
  end;
end;

procedure TdlgLineageLinks.ClearEditorForNew;
begin
  FCurrentLink.Clear;
  FCurrentLink.ReleaseVersion := Trim(edtFilterVersion.Text);
  cbLinkType.ItemIndex := 0; // SPLIT
  cbResolutionMode.ItemIndex := 1; // GEO_BBOX
  edtSourceTaxonId.Value := 0;
  edtTargetTaxonId.Value := 0;
  lblSourceName.Caption := '(Informe o ID de origem)';
  lblTargetName.Caption := '(Informe o ID de destino)';
  chkDefaultTarget.Checked := False;
  chkUseBBox.Checked := False;
  gbBBox.Enabled := False;
  edtHintPT.Clear;
  edtHintEN.Clear;
  edtHintES.Clear;
end;

procedure TdlgLineageLinks.dsLinksDataChange(Sender: TObject; Field: TField);
begin
  if Field = nil then
    LoadSelectedIntoEditor;
end;

procedure TdlgLineageLinks.edtFilterVersionChange(Sender: TObject);
begin
  RefreshGrid;
end;

procedure TdlgLineageLinks.edtSourceTaxonIdChange(Sender: TObject);
begin
  lblSourceName.Caption := LookupTaxonName(edtSourceTaxonId.Value);
end;

procedure TdlgLineageLinks.edtTargetTaxonIdChange(Sender: TObject);
begin
  lblTargetName.Caption := LookupTaxonName(edtTargetTaxonId.Value);
end;

procedure TdlgLineageLinks.chkUseBBoxChange(Sender: TObject);
begin
  gbBBox.Enabled := chkUseBBox.Checked;
  if chkUseBBox.Checked and (cbResolutionMode.ItemIndex = 0) then
    cbResolutionMode.ItemIndex := 1; // Muda automaticamente para GEO_BBOX
end;

procedure TdlgLineageLinks.btnAddClick(Sender: TObject);
begin
  FUpdatingUI := True;
  try
    ClearEditorForNew;
    edtSourceTaxonId.SetFocus;
  finally
    FUpdatingUI := False;
  end;
end;

procedure TdlgLineageLinks.btnSaveLinkClick(Sender: TObject);
var
  Msg: String;
begin
  FCurrentLink.ReleaseVersion := Trim(edtFilterVersion.Text);
  FCurrentLink.LinkType := cbLinkType.Text;
  FCurrentLink.ResolutionMode := cbResolutionMode.Text;
  FCurrentLink.SourceTaxonId := edtSourceTaxonId.Value;
  FCurrentLink.TargetTaxonId := edtTargetTaxonId.Value;
  FCurrentLink.IsDefaultTarget := chkDefaultTarget.Checked;

  if chkUseBBox.Checked then
    FCurrentLink.SetBBoxBounds(fseMinLat.Value, fseMaxLat.Value, fseMinLon.Value, fseMaxLon.Value)
  else
    FCurrentLink.SafeBBoxJson := EmptyStr;

  FCurrentLink.SetHint('pt_BR', edtHintPT.Text);
  FCurrentLink.SetHint('en', edtHintEN.Text);
  FCurrentLink.SetHint('es', edtHintES.Text);

  if not FCurrentLink.Validate(Msg) then
  begin
    MessageDlg('Validação', Msg, mtWarning, [mbOK], 0);
    Exit;
  end;

  if not dmTaxa.sqlTrans.Active then
    dmTaxa.sqlTrans.StartTransaction;
  try
    FRepo.UpsertLink(FCurrentLink);
    dmTaxa.sqlTrans.CommitRetaining;
    RefreshGrid;
    qryLinks.Locate('link_id', FCurrentLink.Id, []);
  except
    on E: Exception do
    begin
      dmTaxa.sqlTrans.RollbackRetaining;
      MessageDlg('Erro ao salvar vínculo', E.Message, mtError, [mbOK], 0);
    end;
  end;
end;

procedure TdlgLineageLinks.btnDeleteClick(Sender: TObject);
begin
  if FCurrentLink.IsNew then Exit;
  if MessageDlg('Confirmar exclusão', 'Deseja remover este vínculo taxonômico?',
     mtConfirmation, [mbYes, mbNo], 0) = mrYes then
  begin
    if not dmTaxa.sqlTrans.Active then
      dmTaxa.sqlTrans.StartTransaction;
    try
      FRepo.Delete(FCurrentLink);
      dmTaxa.sqlTrans.CommitRetaining;
      RefreshGrid;
    except
      dmTaxa.sqlTrans.RollbackRetaining;
      raise;
    end;
  end;
end;

end.