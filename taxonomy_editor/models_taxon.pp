unit models_taxon;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, fpjson, models_base, utils_taxonomy;

type

  { Metadados espaciais e dicas para orientar a resolução no Desktop/Mobile }
  TSplitTargetInfo = record
    TargetTaxonID: Integer;       // ID do táxon resultante (novo ou elevado)
    NewGenusTaxonID: Integer;     // Se vazio, mantém o gênero atual
    NewSciName: string;          // Ex: 'Turdus phaeopygus' ou 'Bubo nacurutu'
    NewEbirdCode: string;        // Ex: 'gyfthr1'
    NewConceptID: string;        // Ex: 'avibase-...'
    PromoteFromSubspeciesID: Integer; // Se o alvo já existia como subespécie/grupo no banco
    IsDefaultTarget: Boolean;    // Sugestão padrão caso simpátrico
    SafeBBoxJSON: string;        // Ex: '{"min_lat":-10.0,"max_lat":5.5,"min_lon":-74.0,"max_lon":-44.0}'
    HintJSON: string;            // Ex: '{"pt_BR":"Bacia Amazônica (flancos cinzentos)."}'
  end;

  TSplitTargetArray = array of TSplitTargetInfo;

  { Parâmetros para executar um SPLIT completo }
  TTaxonSplitCommand = record
    ReleaseVersion: string;      // Ex: '2026'
    SourceTaxonID: Integer;       // ID da espécie sendo dividida
    KeepSourceTaxonForNominal: Boolean; // True = o táxon nominal mantém o SourceTaxonID; False = desativa o antigo e cria novos
    ResolutionMode: string;      // 'AUTO', 'GEO_BBOX', 'MANUAL_SYMPATRIC'
    Targets: TSplitTargetArray;
  end;

  { Parâmetros para executar um LUMP (Agrupamento) completo }
  TTaxonLumpCommand = record
    ReleaseVersion: string;      // Ex: '2026'
    SourceTaxonIDs: TIntegerArray;// IDs das espécies que estão sendo absorvidas/rebaixadas
    TargetSpeciesID: Integer;     // ID da espécie válida que vai recebê-las
    TargetRankID: Integer;       // Nível de destino: Subespécie, Grupo monotípico ou politípico
    DemoteToSubspecies: Boolean; // True = rebaixa o táxon antigo para subespécie; False = apenas sinonimiza direto
  end;

  { TCustomTaxon }

  TCustomTaxon = class(TXolmisRecord)
    protected
      FFullName: String;
      FFormattedName: String;
      FConceptId: String;
      FAuthorship: String;
      FRankId: TZooRank;
      FParentTaxonId: Integer;
      FOrderId: Integer;
      FFamilyId: Integer;
      FGenusId: Integer;
      FSpeciesId: Integer;
    public
      procedure Clear; override;
      procedure Assign(Source: TPersistent); override;
    published
      property FullName: String read FFullName write FFullName;
      property FormattedName: String read FFormattedName write FFormattedName;
      property ConceptId: String read FConceptId write FConceptId;
      property Authorship: String read FAuthorship write FAuthorship;
      property RankId: TZooRank read FRankId write FRankId;
      property ParentTaxonId: Integer read FParentTaxonId write FParentTaxonId;
      property OrderId: Integer read FOrderId write FOrderId;
      property FamilyId: Integer read FFamilyId write FFamilyId;
      property GenusId: Integer read FGenusId write FGenusId;
      property SpeciesId: Integer read FSpeciesId write FSpeciesId;
    end;

  { TTaxon }

  TTaxon = class(TCustomTaxon)
  protected
    FSortNum: Double;
    FQuickCode: String;
    FIucnStatus: String;
    FExtinct: Boolean;
    FExtinctionYear: String;
    FDistribution: String;
    FEbirdCode: String;
    FSubfamilyId: Integer;
    FSubspeciesGroupId: Integer;
    FIncertaeSedis: Integer;
    FAccepted: Boolean;
  public
    constructor Create(aValue: Integer = 0); reintroduce; virtual;
    procedure Clear; override;
    procedure Assign(Source: TPersistent); override;
    function Clone: TXolmisRecord; reintroduce;
    function Diff(const aOld: TTaxon; var Changes: TStrings): Boolean; virtual;
    function EqualsTo(const Other: TTaxon): Boolean;
    procedure FromJSON(const aJSONString: String); virtual;
    function ToJSON: String;
    function ToString: String; override;
    function Validate(out Msg: string): Boolean; virtual;
  published
    property SortNum: Double read FSortNum write FSortNum;
    property QuickCode: String read FQuickCode write FQuickCode;
    property IucnStatus: String read FIucnStatus write FIucnStatus;
    property Extinct: Boolean read FExtinct write FExtinct;
    property ExtinctionYear: String read FExtinctionYear write FExtinctionYear;
    property Distribution: String read FDistribution write FDistribution;
    property EbirdCode: String read FEbirdCode write FEbirdCode;
    property SubfamilyId: Integer read FSubfamilyId write FSubfamilyId;
    property SubspeciesGroupId: Integer read FSubspeciesGroupId write FSubspeciesGroupId;
    property IncertaeSedis: Integer read FIncertaeSedis write FIncertaeSedis;
    property Accepted: Boolean read FAccepted write FAccepted;
  end;

  { TTaxonRepository }

  TTaxonRepository = class(TXolmisRepository)
  protected
    function TableName: string; override;
    procedure CopySynonymsToNewSplitTarget(const aSourceTaxonId, aTargetTaxonId: Integer;
      const aOldSpeciesName, aNewSpeciesName: String);
  public
    function Exists(const Id: Integer): Boolean; override;
    procedure FindBy(const FieldName: String; const Value: Variant; E: TXolmisRecord); override;
    procedure GetById(const Id: Integer; E: TXolmisRecord); override;
    procedure Hydrate(aDataSet: TDataSet; E: TXolmisRecord); override;
    procedure Insert(E: TXolmisRecord); override;
    procedure Update(E: TXolmisRecord); override;
    procedure Delete(E: TXolmisRecord); override;

    procedure RegisterLineageLink(const AReleaseVer, ALinkType, AResMode, ABBoxJSON, AHintJSON: string;
      ASourceID, ATargetID: Integer; AIsDefault: Boolean);
    procedure ExecuteSplit(const ACmd: TTaxonSplitCommand; ASpeciesRankID: Integer);
    procedure ExecuteLump(const ACmd: TTaxonLumpCommand);
  end;

  { TSynonym }

  TSynonym = class(TXolmisRecord)
  protected
    FTaxonId: Integer;
    FFullName: String;
    FValid: Boolean;
  public
    constructor Create(aValue: Integer = 0); reintroduce; virtual;
    procedure Clear; override;
    procedure Assign(Source: TPersistent); override;
    function Clone: TXolmisRecord; reintroduce;
    function Diff(const aOld: TSynonym; var Changes: TStrings): Boolean; virtual;
    function EqualsTo(const Other: TSynonym): Boolean;
    procedure FromJSON(const aJSONString: String); virtual;
    function ToJSON: String;
    function ToString: String; override;
    function Validate(out Msg: string): Boolean; virtual;
  published
    property TaxonId: Integer read FTaxonId write FTaxonId;
    property FullName: String read FFullName write FFullName;
    property Valid: Boolean read FValid write FValid;
  end;

  { TSynonymRepository }

  TSynonymRepository = class(TXolmisRepository)
  protected
    function TableName: string; override;
  public
    function Exists(const Id: Integer): Boolean; override;
    procedure FindBy(const FieldName: String; const Value: Variant; E: TXolmisRecord); override;
    procedure FindByTaxon(const aTaxonId: Integer; const aSynonym: String; E: TSynonym);
    procedure GetById(const Id: Integer; E: TXolmisRecord); override;
    procedure Hydrate(aDataSet: TDataSet; E: TXolmisRecord); override;
    procedure Insert(E: TXolmisRecord); override;
    procedure Update(E: TXolmisRecord); override;
    procedure Delete(E: TXolmisRecord); override;
  end;

  { TVernacularName }

  TVernacularName = class(TXolmisRecord)
  protected
    FTaxonId: Integer;
    FLanguageId: Integer;
    FVernacularName: String;
    FPreferred: Boolean;
  public
    constructor Create(aValue: Integer = 0); reintroduce; virtual;
    procedure Clear; override;
    procedure Assign(Source: TPersistent); override;
    function Clone: TXolmisRecord; reintroduce;
    function Diff(const aOld: TVernacularName; var Changes: TStrings): Boolean; virtual;
    function EqualsTo(const Other: TVernacularName): Boolean;
    procedure FromJSON(const aJSONString: String); virtual;
    function ToJSON: String;
    function ToString: String; override;
    function Validate(out Msg: string): Boolean; virtual;
  published
    property TaxonId: Integer read FTaxonId write FTaxonId;
    property LanguageId: Integer read FLanguageId write FLanguageId;
    property VernacularName: String read FVernacularName write FVernacularName;
    property Preferred: Boolean read FPreferred write FPreferred;
  end;

  { TVernacularRepository }

  TVernacularRepository = class(TXolmisRepository)
  protected
    function TableName: string; override;
  public
    function Exists(const Id: Integer): Boolean; override;
    procedure FindBy(const FieldName: String; const Value: Variant; E: TXolmisRecord); override;
    procedure FindByLanguage(const aTaxonId, aLanguageId: Integer; E: TVernacularName);
    procedure FindByTaxon(const aTaxonId: Integer; const aVernacularName: String; E: TVernacularName);
    procedure GetById(const Id: Integer; E: TXolmisRecord); override;
    procedure Hydrate(aDataSet: TDataSet; E: TXolmisRecord); override;
    procedure Insert(E: TXolmisRecord); override;
    procedure Update(E: TXolmisRecord); override;
    procedure Delete(E: TXolmisRecord); override;
  end;

  { TLineageLink }

  TLineageLink = class(TXolmisRecord)
  protected
    FReleaseVersion: String;
    FLinkType: String;
    FSourceTaxonId: Integer;
    FTargetTaxonId: Integer;
    FResolutionMode: String;
    FSafeBBoxJson: String;
    FHintJson: String;
    FIsDefaultTarget: Boolean;
  public
    constructor Create(aValue: Integer = 0); reintroduce; virtual;
    procedure Clear; override;
    procedure Assign(Source: TPersistent); override;
    function Validate(out Msg: string): Boolean; virtual;
    // Helpers para ler/gravar coordenadas do SafeBBoxJson via fpjson
    function GetBBoxBounds(out aMinLat, aMaxLat, aMinLon, aMaxLon: Double): Boolean;
    procedure SetBBoxBounds(const aMinLat, aMaxLat, aMinLon, aMaxLon: Double);
    function GetHint(const aLangCode: String): String;
    procedure SetHint(const aLangCode, aText: String);
  published
    property ReleaseVersion: String read FReleaseVersion write FReleaseVersion;
    property LinkType: String read FLinkType write FLinkType;
    property SourceTaxonId: Integer read FSourceTaxonId write FSourceTaxonId;
    property TargetTaxonId: Integer read FTargetTaxonId write FTargetTaxonId;
    property ResolutionMode: String read FResolutionMode write FResolutionMode;
    property SafeBBoxJson: String read FSafeBBoxJson write FSafeBBoxJson;
    property HintJson: String read FHintJson write FHintJson;
    property IsDefaultTarget: Boolean read FIsDefaultTarget write FIsDefaultTarget;
  end;

  { TLineageLinkRepository }

  TLineageLinkRepository = class(TXolmisRepository)
  protected
    function TableName: string; override;
  public
    function Exists(const Id: Integer): Boolean; override;
    procedure GetById(const Id: Integer; E: TXolmisRecord); override;
    procedure Hydrate(aDataSet: TDataSet; E: TXolmisRecord); override;
    procedure Insert(E: TXolmisRecord); override;
    procedure Update(E: TXolmisRecord); override;
    procedure Delete(E: TXolmisRecord); override;
    procedure UpsertLink(E: TLineageLink);
  end;

implementation

uses
  data_getvalue, data_setparam, udm_taxa;

{ TCustomTaxon }

procedure TCustomTaxon.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TCustomTaxon then
  begin
    FFullName := TCustomTaxon(Source).FullName;
    FFormattedName := TCustomTaxon(Source).FormattedName;
    FConceptId := TCustomTaxon(Source).ConceptId;
    FAuthorship := TCustomTaxon(Source).Authorship;
    FRankId := TCustomTaxon(Source).RankId;
    FParentTaxonId := TCustomTaxon(Source).ParentTaxonId;
    FOrderId := TCustomTaxon(Source).OrderId;
    FFamilyId := TCustomTaxon(Source).FamilyId;
    FGenusId := TCustomTaxon(Source).GenusId;
    FSpeciesId := TCustomTaxon(Source).SpeciesId;
  end;
end;

procedure TCustomTaxon.Clear;
begin
  inherited Clear;
  FFullName := EmptyStr;
  FFormattedName := EmptyStr;
  FConceptId := EmptyStr;
  FAuthorship := EmptyStr;
  FRankId := trNone;
  FParentTaxonId := 0;
  FOrderId := 0;
  FFamilyId := 0;
  FGenusId := 0;
  FSpeciesId := 0;
end;

{ TTaxon }

constructor TTaxon.Create(aValue: Integer);
begin
  inherited Create;
  if aValue <> 0 then
    FId := aValue;
end;

procedure TTaxon.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TTaxon then
  begin
    FSortNum := TTaxon(Source).SortNum;
    FQuickCode := TTaxon(Source).QuickCode;
    FExtinct := TTaxon(Source).Extinct;
    FExtinctionYear := TTaxon(Source).ExtinctionYear;
    FDistribution := TTaxon(Source).Distribution;
    FEbirdCode := TTaxon(Source).EbirdCode;
    FSubfamilyId := TTaxon(Source).SubfamilyId;
    FSubspeciesGroupId := TTaxon(Source).SubspeciesGroupId;
    FIncertaeSedis := TTaxon(Source).IncertaeSedis;
  end;
end;

procedure TTaxon.Clear;
begin
  inherited Clear;
  FSortNum := 0.0;
  FQuickCode := EmptyStr;
  FIucnStatus := EmptyStr;
  FExtinct := False;
  FExtinctionYear := EmptyStr;
  FDistribution := EmptyStr;
  FEbirdCode := EmptyStr;
  FSubfamilyId := 0;
  FSubspeciesGroupId := 0;
  FIncertaeSedis := 0;
  FAccepted := False;
end;

function TTaxon.Clone: TXolmisRecord;
begin
  Result := TTaxon(inherited Clone);
end;

function TTaxon.Diff(const aOld: TTaxon; var Changes: TStrings): Boolean;
var
  R: String;
begin
  Result := False;
  R := EmptyStr;
  if Assigned(Changes) then
    Changes.Clear;
  if aOld = nil then
    Exit(False);

  //if FieldValuesDiff(rscName, aOld.Name, FName, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscAbbreviation, aOld.Abbreviation, FAbbreviation, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscCategory, aOld.Category, FCategory, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscEBirdName, aOld.EbirdName, FEbirdName, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscDescription, aOld.Description, FDescription, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscRecommendedUses, aOld.RecommendedUses, FRecommendedUses, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscNotes, aOld.Notes, FNotes, R) then
  //  Changes.Add(R);

  Result := Changes.Count > 0;
end;

function TTaxon.EqualsTo(const Other: TTaxon): Boolean;
begin
  Result := Assigned(Other) and (FId = Other.Id);
end;

procedure TTaxon.FromJSON(const aJSONString: String);
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject(GetJSON(AJSONString));
  try
    FFullName           := Obj.Get('full_name', '');
    FFormattedName      := Obj.Get('formatted_name', '');
    FConceptId          := Obj.Get('concept_id', '');
    FAuthorship         := Obj.Get('authorship', '');
    FRankId             := TZooRank(Obj.Get('rank_id', 0));
    FParentTaxonId      := Obj.Get('parent_taxon_id', 0);
    FSortNum            := Obj.Get('sort_num', 0.0);
    FQuickCode          := Obj.Get('quick_code', '');
    FIucnStatus         := Obj.Get('iucn_status', '');
    FExtinct            := Obj.Get('extinct', False);
    FExtinctionYear     := Obj.Get('extinction_year', '');
    FDistribution       := Obj.Get('distribution', '');
    FEbirdCode          := Obj.Get('ebird_code', '');
    FOrderId            := Obj.Get('order_id', 0);
    FFamilyId           := Obj.Get('family_id', 0);
    FSubfamilyId        := Obj.Get('subfamily_id', 0);
    FGenusId            := Obj.Get('genus_id', 0);
    FSpeciesId          := Obj.Get('species_id', 0);
    FSubspeciesGroupId  := Obj.Get('subspecies_group_id', 0);
    FIncertaeSedis      := Obj.Get('incertae_sedis', 0);
    FAccepted           := Obj.Get('accepted', False);
  finally
    Obj.Free;
  end;
end;

function TTaxon.ToJSON: String;
var
  JSONObject: TJSONObject;
begin
  JSONObject := TJSONObject.Create;
  try
    JSONObject.Add('full_name', FFullName);
    JSONObject.Add('formatted_name', FFormattedName);
    JSONObject.Add('concept_id', FConceptId);
    JSONObject.Add('authorship', FAuthorship);
    JSONObject.Add('rank_id', Ord(FRankId));
    JSONObject.Add('parent_taxon_id', FParentTaxonId);
    JSONObject.Add('sort_num', FSortNum);
    JSONObject.Add('quick_code', FQuickCode);
    JSONObject.Add('iucn_status', FIucnStatus);
    JSONObject.Add('extinct', FExtinct);
    JSONObject.Add('extinction_year', FExtinctionYear);
    JSONObject.Add('distribution', FDistribution);
    JSONObject.Add('ebird_code', FEbirdCode);
    JSONObject.Add('order_id', FOrderId);
    JSONObject.Add('family_id', FFamilyId);
    JSONObject.Add('subfamily_id', FSubfamilyId);
    JSONObject.Add('genus_id', FGenusId);
    JSONObject.Add('species_id', FSpeciesId);
    JSONObject.Add('subspecies_group_id', FSubspeciesGroupId);
    JSONObject.Add('incertae_sedis', FIncertaeSedis);
    JSONObject.Add('accepted', FAccepted);

    Result := JSONObject.AsJSON;
  finally
    JSONObject.Free;
  end;
end;

function TTaxon.ToString: String;
begin
  Result := Format('Taxon(Id=%d, FullName=%s, FormattedName=%s, ConceptId=%s, Authorship=%s, RankId=%d, ParentTaxonId=%d, ' +
    'SortNum=%f, QuickCode=%s, IucnStatus=%s, Extinct=%s, ExtinctionYear=%s, Distribution=%s, EbirdCode=%s, ' +
    'OrderId=%d, FamilyId=%d, SubfamilyId=%d, GenusId=%d, SpeciesId=%d, SubspeciesGroupId=%d, IncertaeSedis=%d, ' +
    'Accepted=%s, ' +
    'InsertDate=%s, UpdateDate=%s, Marked=%s, Active=%s)',
    [FId, FFullName, FFormattedName, FConceptId, FAuthorship, Ord(FRankId), FParentTaxonId, FSortNum, FQuickCode, FIucnStatus,
    BoolToStr(FExtinct, 'True', 'False'), FExtinctionYear, FDistribution, FEbirdCode, FOrderId, FFamilyId,
    FSubfamilyId, FGenusId, FSpeciesId, FSubspeciesGroupId, FIncertaeSedis,
    BoolToStr(FAccepted, 'True', 'False'),
    DateTimeToStr(FInsertDate), DateTimeToStr(FUpdateDate), BoolToStr(FMarked, 'True', 'False'),
    BoolToStr(FActive, 'True', 'False')]);
end;

function TTaxon.Validate(out Msg: string): Boolean;
begin
  if FFullName = EmptyStr then
  begin
    Msg := 'FullName required.';
    Exit(False);
  end;
  if FRankId = trNone then
  begin
    Msg := 'RankId required.';
    Exit(False);
  end;

  Msg := '';
  Result := True;
end;

{ TTaxonRepository }

procedure TTaxonRepository.CopySynonymsToNewSplitTarget(const aSourceTaxonId, aTargetTaxonId: Integer;
  const aOldSpeciesName, aNewSpeciesName: String);
var
  Qry: TSQLQuery;
begin
  if (aSourceTaxonId <= 0) or (aTargetTaxonId <= 0) then
    Exit;

  Qry := NewQuery;
  try
    // 1. Se for o próprio táxon sendo elevado/renomeado no mesmo ID, desmarca a validade dos sinônimos antigos
    if aSourceTaxonId = aTargetTaxonId then
    begin
      Qry.SQL.Text :=
        'UPDATE zoo_taxa_synonyms SET ' +
        '  valid_status = 0, ' +
        '  update_date = datetime(''now'', ''subsec'') ' +
        'WHERE taxon_id = :tgt_id AND full_name <> :new_name';
      Qry.ParamByName('tgt_id').AsInteger := aTargetTaxonId;
      Qry.ParamByName('new_name').AsString := aNewSpeciesName;
      Qry.ExecSQL;
    end
    else
    begin
      // 2. Copia todos os sinônimos existentes da espécie-mãe para a nova espécie (como não-válidos / históricos)
      Qry.SQL.Text :=
        'INSERT INTO zoo_taxa_synonyms (taxon_id, full_name, valid_status, insert_date) ' +
        'SELECT :tgt_id, s.full_name, 0, datetime(''now'', ''subsec'') ' +
        'FROM zoo_taxa_synonyms s ' +
        'WHERE s.taxon_id = :src_id ' +
        '  AND NOT EXISTS (' +
        '    SELECT 1 FROM zoo_taxa_synonyms existing ' +
        '    WHERE existing.taxon_id = :tgt_id ' +
        '      AND existing.full_name = s.full_name COLLATE NOCASE' +
        '  )';
      Qry.ParamByName('tgt_id').AsInteger := aTargetTaxonId;
      Qry.ParamByName('src_id').AsInteger := aSourceTaxonId;
      Qry.ExecSQL;

      // 3. Garante que o nome científico antigo da espécie-mãe conste como sinônimo histórico no novo táxon
      if (Trim(aOldSpeciesName) <> EmptyStr) and (not SameText(aOldSpeciesName, aNewSpeciesName)) then
      begin
        Qry.SQL.Text :=
          'INSERT INTO zoo_taxa_synonyms (taxon_id, full_name, valid_status, insert_date) ' +
          'SELECT :tgt_id, :old_name, 0, datetime(''now'', ''subsec'') ' +
          'WHERE NOT EXISTS (' +
          '  SELECT 1 FROM zoo_taxa_synonyms ' +
          '  WHERE taxon_id = :tgt_id AND full_name = :old_name COLLATE NOCASE' +
          ')';
        Qry.ParamByName('tgt_id').AsInteger := aTargetTaxonId;
        Qry.ParamByName('old_name').AsString := aOldSpeciesName;
        Qry.ExecSQL;
      end;
    end;

    // 4. Garante que o novo nome científico válido esteja registrado com valid_status = 1
    Qry.SQL.Text :=
      'UPDATE zoo_taxa_synonyms SET ' +
      '  valid_status = 1, ' +
      '  active_status = 1, ' +
      '  update_date = datetime(''now'', ''subsec'') ' +
      'WHERE taxon_id = :tgt_id AND full_name = :new_name COLLATE NOCASE';
    Qry.ParamByName('tgt_id').AsInteger := aTargetTaxonId;
    Qry.ParamByName('new_name').AsString := aNewSpeciesName;
    Qry.ExecSQL;

    if Qry.RowsAffected = 0 then
    begin
      Qry.SQL.Text :=
        'INSERT INTO zoo_taxa_synonyms (taxon_id, full_name, valid_status, insert_date) ' +
        'VALUES (:tgt_id, :new_name, 1, datetime(''now'', ''subsec''))';
      Qry.ParamByName('tgt_id').AsInteger := aTargetTaxonId;
      Qry.ParamByName('new_name').AsString := aNewSpeciesName;
      Qry.ExecSQL;
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TTaxonRepository.Delete(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TTaxon;
begin
  if not (E is TTaxon) then
    raise Exception.Create('Delete: Expected TTaxon');

  R := TTaxon(E);
  if R.Id = 0 then
    raise Exception.CreateFmt('TTaxonRepository.Delete: %s.', ['ID is empty']);

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    if not FTrans.Active then
      FTrans.StartTransaction;
    try
      Clear;
      Add('DELETE FROM %tablename');
      Add('WHERE (%idname = :aid)');

      MacroByName('tablename').Value := TableName;
      MacroByName('idname').Value := 'taxon_id';
      ParamByName('aid').AsInteger := R.Id;

      ExecSQL;

      FTrans.CommitRetaining;
    except
      FTrans.RollbackRetaining;
      raise;
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TTaxonRepository.ExecuteLump(const ACmd: TTaxonLumpCommand);
var
  OldSciName, TargetGenusName, Epithet, NewSubspName: string;
  Q: TSQLQuery;
  SrcID, SpacePos: Integer;
begin
  if Length(ACmd.SourceTaxonIDs) = 0 then
    raise Exception.Create('Informe ao menos um táxon de origem para o LUMP.');

  Q := TSQLQuery.Create(nil);
  try
    Q.DataBase := dmTaxa.sqlCon;
    Q.Transaction := dmTaxa.sqlTrans;

    try
      // Busca o nome científico da espécie receptora (TargetSpeciesID)
      Q.SQL.Text := 'SELECT sci_name FROM zoo_taxa WHERE taxon_id = :tgt_id;';
      Q.ParamByName('tgt_id').AsInteger := ACmd.TargetSpeciesID;
      Q.Open;
      if Q.EOF then
        raise Exception.CreateFmt('Espécie de destino (%s) não encontrada.', [ACmd.TargetSpeciesID]);
      TargetGenusName := Q.FieldByName('sci_name').AsString; // Ex: 'Turdus albicollis'
      Q.Close;

      for SrcID in ACmd.SourceTaxonIDs do
      begin
        if SrcID = ACmd.TargetSpeciesID then
          Continue;

        // Obtém o nome antigo do táxon que será agrupado
        Q.SQL.Text := 'SELECT sci_name FROM zoo_taxa WHERE taxon_id = :src_id;';
        Q.ParamByName('src_id').AsInteger := SrcID;
        Q.Open;
        if Q.EOF then
        begin
          Q.Close;
          Continue;
        end;
        OldSciName := Q.FieldByName('sci_name').AsString;
        Q.Close;

        // 1. Insere o nome antigo como sinônimo na espécie de destino (Regra 5.6)
        Q.SQL.Text :=
          'INSERT OR IGNORE INTO zoo_synonyms (taxon_id, synonym_name) ' +
          'VALUES (:tgt_id, :syn_name);';
        Q.ParamByName('tgt_id').AsInteger := ACmd.TargetSpeciesID;
        Q.ParamByName('syn_name').AsString := OldSciName;
        Q.ExecSQL;

        // 2. Mescla ocorrências de países da espécie absorvida para a espécie destino
        Q.SQL.Text :=
          'INSERT OR IGNORE INTO zoo_countries (taxon_id, country_id, status) ' +
          'SELECT :tgt_id, country_id, status FROM zoo_countries WHERE taxon_id = :src_id;';
        Q.ParamByName('tgt_id').AsInteger := ACmd.TargetSpeciesID;
        Q.ParamByName('src_id').AsInteger := SrcID;
        Q.ExecSQL;

        // 3. Rebaixa para subespécie/grupo ou desativa como sinônimo puro
        if ACmd.DemoteToSubspecies then
        begin
          // Extrai o epíteto específico antigo para formar o trinômio
          SpacePos := Pos(' ', OldSciName);
          if SpacePos > 0 then
            Epithet := Copy(OldSciName, SpacePos + 1, MaxInt)
          else
            Epithet := OldSciName;
          NewSubspName := TargetGenusName + ' ' + Epithet;

          Q.SQL.Text :=
            'UPDATE zoo_taxa SET ' +
            '  parent_taxon_id = :tgt_id, ' +
            '  rank_id = :new_rank, ' +
            '  sci_name = :new_trinomial ' +
            'WHERE taxon_id = :src_id;';
          Q.ParamByName('tgt_id').AsInteger := ACmd.TargetSpeciesID;
          Q.ParamByName('new_rank').AsInteger := ACmd.TargetRankID;
          Q.ParamByName('new_trinomial').AsString := NewSubspName;
          Q.ParamByName('src_id').AsInteger := SrcID;
          Q.ExecSQL;

          // Caso a espécie absorvida já tivesse subespécies filhas, re-aponta para a espécie destino
          Q.SQL.Text :=
            'UPDATE zoo_taxa SET parent_taxon_id = :tgt_id WHERE parent_taxon_id = :src_id;';
          Q.ParamByName('tgt_id').AsInteger := ACmd.TargetSpeciesID;
          Q.ParamByName('src_id').AsInteger := SrcID;
          Q.ExecSQL;
        end
        else
        begin
          // Apenas desativa o táxon antigo da lista de aceitos
          Q.SQL.Text := 'UPDATE zoo_taxa SET accepted = 0 WHERE taxon_id = :src_id;';
          Q.ParamByName('src_id').AsInteger := SrcID;
          Q.ExecSQL;
        end;

        // 4. Registra o ponteiro genealógico para o Diff futuro!
        RegisterLineageLink(ACmd.ReleaseVersion, 'LUMP', 'AUTO', '', '', SrcID, ACmd.TargetSpeciesID, True);
      end;

      dmTaxa.sqlTrans.CommitRetaining;
    except
      on E: Exception do
      begin
        dmTaxa.sqlTrans.RollbackRetaining;
        raise;
      end;
    end;
  finally
    Q.Free;
  end;
end;

procedure TTaxonRepository.ExecuteSplit(const ACmd: TTaxonSplitCommand; ASpeciesRankID: Integer);
var
  Target: TSplitTargetInfo;
  Q: TSQLQuery;
  OldSciName: string;
  ParentGenusID: Integer;
begin
  if Length(ACmd.Targets) < 2 then
    raise Exception.Create('Uma operação de SPLIT exige pelo menos 2 táxons resultantes.');

  Q := TSQLQuery.Create(nil);
  try
    Q.DataBase := dmTaxa.sqlCon;
    Q.Transaction := dmTaxa.sqlTrans;

    try
      // 1. Obtém os metadados básicos da espécie original
      Q.SQL.Text := 'SELECT sci_name, parent_taxon_id FROM zoo_taxa WHERE taxon_id = :id';
      Q.ParamByName('id').AsInteger := ACmd.SourceTaxonID;
      Q.Open;
      if Q.EOF then
        raise Exception.CreateFmt('Táxon original (%s) não encontrado.', [ACmd.SourceTaxonID]);
      OldSciName := Q.FieldByName('sci_name').AsString;
      ParentGenusID := Q.FieldByName('parent_taxon_id').AsInteger;
      Q.Close;

      // 2. Processa cada táxon resultante do Split
      for Target in ACmd.Targets do
      begin
        // Caso A: É uma subespécie existente sendo promovida a espécie (Regra 5.5 do XTS)
        if (Target.PromoteFromSubspeciesID > 0) then
        begin
          // Promove a subespécie para espécie e atualiza o binômio/gênero
          Q.SQL.Text :=
            'UPDATE zoo_taxa SET ' +
            '  rank_id = :rank_sp, ' +
            '  parent_taxon_id = COALESCE(NULLIF(:new_genus, ''''), :default_genus), ' +
            '  sci_name = :new_name, ' +
            '  ebird_code = :new_code, ' +
            '  concept_id = COALESCE(NULLIF(:new_concept, ''''), concept_id) ' +
            'WHERE taxon_id = :sub_id;';
          Q.ParamByName('rank_sp').AsInteger := ASpeciesRankID;
          Q.ParamByName('new_genus').AsInteger := Target.NewGenusTaxonID;
          Q.ParamByName('default_genus').AsInteger := ParentGenusID;
          Q.ParamByName('new_name').AsString := Target.NewSciName;
          Q.ParamByName('new_code').AsString := Target.NewEbirdCode;
          Q.ParamByName('new_concept').AsString := Target.NewConceptID;
          Q.ParamByName('sub_id').AsInteger := Target.PromoteFromSubspeciesID;
          Q.ExecSQL;

          // Registra o vínculo da subespécie promovida E da espécie mãe dividida
          RegisterLineageLink(
            ACmd.ReleaseVersion, 'SPLIT', ACmd.ResolutionMode,
            Target.SafeBBoxJSON, Target.HintJSON, ACmd.SourceTaxonID,
            Target.PromoteFromSubspeciesID, Target.IsDefaultTarget
          );
        end
        // Caso B: É o próprio táxon nominal mantendo o ID original (ex: Turdus albicollis s.s.)
        else if (Target.TargetTaxonID = ACmd.SourceTaxonID) and ACmd.KeepSourceTaxonForNominal then
        begin
          Q.SQL.Text :=
            'UPDATE zoo_taxa SET ' +
            '  parent_taxon_id = COALESCE(NULLIF(:new_genus, ''''), parent_taxon_id), ' +
            '  sci_name = :new_name, ' +
            '  ebird_code = :new_code ' +
            'WHERE taxon_id = :id;';
          Q.ParamByName('new_genus').AsInteger := Target.NewGenusTaxonID;
          Q.ParamByName('new_name').AsString := Target.NewSciName;
          Q.ParamByName('new_code').AsString := Target.NewEbirdCode;
          Q.ParamByName('id').AsInteger := ACmd.SourceTaxonID;
          Q.ExecSQL;

          RegisterLineageLink(
            ACmd.ReleaseVersion, 'SPLIT', ACmd.ResolutionMode,
            Target.SafeBBoxJSON, Target.HintJSON, ACmd.SourceTaxonID,
            ACmd.SourceTaxonID, Target.IsDefaultTarget
          );
        end
        // Caso C: Novo registro em zoo_taxa clonando os metadados da espécie mãe (Regra 5.5)
        else
        begin
          Q.SQL.Text :=
            'INSERT INTO zoo_taxa ' +
            '  (taxon_id, parent_taxon_id, rank_id, sci_name, author, ebird_code, ' +
            '   concept_id, iucn_status, distribution, sort_number, extinct, accepted) ' +
            'SELECT ' +
            '  :new_id, COALESCE(NULLIF(:new_genus, ''''), parent_taxon_id), :rank_sp, ' +
            '  :new_name, author, :new_code, :new_concept, iucn_status, ' +
            '  distribution, sort_number, extinct, 1 ' +
            'FROM zoo_taxa WHERE taxon_id = :src_id;';
          Q.ParamByName('new_id').AsInteger := Target.TargetTaxonID;
          Q.ParamByName('new_genus').AsInteger := Target.NewGenusTaxonID;
          Q.ParamByName('rank_sp').AsInteger := ASpeciesRankID;
          Q.ParamByName('new_name').AsString := Target.NewSciName;
          Q.ParamByName('new_code').AsString := Target.NewEbirdCode;
          Q.ParamByName('new_concept').AsString := Target.NewConceptID;
          Q.ParamByName('src_id').AsInteger := ACmd.SourceTaxonID;
          Q.ExecSQL;

          // Transfere o nome antigo e sinônimos como sinônimos do novo táxon (Regra 5.5)
          //CopySynonymsToNewSplitTarget(ACmd.SourceTaxonID, Target.TargetTaxonID, OldSciName);
          CopySynonymsToNewSplitTarget(ACmd.SourceTaxonID, Target.TargetTaxonID, OldSciName, Target.NewSciName);

          RegisterLineageLink(
            ACmd.ReleaseVersion, 'SPLIT', ACmd.ResolutionMode,
            Target.SafeBBoxJSON, Target.HintJSON, ACmd.SourceTaxonID,
            Target.TargetTaxonID, Target.IsDefaultTarget
          );
        end;
      end;

      // 3. Se o táxon original não foi reaproveitado como nominal, desativa/remove dos aceitos
      if not ACmd.KeepSourceTaxonForNominal then
      begin
        Q.SQL.Text := 'UPDATE zoo_taxa SET accepted = 0 WHERE taxon_id = :src_id;';
        Q.ParamByName('src_id').AsInteger := ACmd.SourceTaxonID;
        Q.ExecSQL;
      end;

      dmTaxa.sqlTrans.CommitRetaining;
    except
      on E: Exception do
      begin
        dmTaxa.sqlTrans.RollbackRetaining;
        raise;
      end;
    end;
  finally
    Q.Free;
  end;
end;

function TTaxonRepository.Exists(const Id: Integer): Boolean;
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  with Qry do
  try
    MacroCheck := True;
    SQL.Text := 'SELECT 1 AS x FROM %tablename WHERE %idname=:id LIMIT 1';
    MacroByName('tablename').Value := TableName;
    MacroByName('idname').Value := 'taxon_id';
    ParamByName('id').AsInteger := Id;
    Open;
    Result := not EOF;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TTaxonRepository.FindBy(const FieldName: String; const Value: Variant; E: TXolmisRecord);
const
  ALLOWED: array[0..3] of string = ('taxon_id', 'full_name', 'quick_code', 'ebird_code'); // whitelist
var
  Qry: TSQLQuery;
  I: Integer;
  Ok: Boolean;
begin
  if not (E is TTaxon) then
    raise Exception.Create('FindBy: Expected TTaxon');

  // Avoid FieldName injection: check in whitelist
  Ok := False;
  for I := Low(ALLOWED) to High(ALLOWED) do
    if SameText(FieldName, ALLOWED[I]) then
    begin
      Ok := True;
      Break;
    end;
  if not Ok then
    raise Exception.CreateFmt('Field %s not allowed in FindBy', [FieldName]);

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    Add('SELECT * FROM %tablename');
    Add('WHERE %afield = :avalue');
    MacroByName('tablename').Value := TableName;
    MacroByName('afield').Value := FieldName;
    ParamByName('avalue').Value := Value;
    Open;

    if not EOF then
    begin
      Hydrate(Qry, TTaxon(E));
    end;

    Close;
  finally
    Qry.Free;
  end;
end;

procedure TTaxonRepository.GetById(const Id: Integer; E: TXolmisRecord);
var
  Qry: TSQLQuery;
begin
  if not (E is TTaxon) then
    raise Exception.Create('GetById: Expected TTaxon');

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    Clear;
    Add('SELECT * FROM %tablename');
    Add('WHERE %idname = :id');
    MacroByName('tablename').Value := TableName;
    MacroByName('idname').Value := 'taxon_id';
    ParamByName('id').AsInteger := Id;
    Open;
    if not EOF then
    begin
      Hydrate(Qry, TTaxon(E));
    end;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TTaxonRepository.Hydrate(aDataSet: TDataSet; E: TXolmisRecord);
var
  R: TTaxon;
begin
  if (aDataSet = nil) or (E = nil) or aDataSet.EOF then
    Exit;
  if not (E is TTaxon) then
    raise Exception.Create('Hydrate: Expected TTaxon');

  R := TTaxon(E);
  with aDataSet do
  begin
    R.Id := FieldByName('taxon_id').AsInteger;
    R.FullName := FieldByName('full_name').AsString;
    R.FormattedName := FieldByName('formatted_name').AsString;
    R.ConceptId := FieldByName('taxon_concept_id').AsString;
    R.ParentTaxonId := FieldByName('parent_taxon_id').AsInteger;
    R.RankId := GetRankType(FieldByName('rank_id').AsInteger);
    R.Authorship := FieldByName('authorship').AsString;
    R.SortNum := FieldByName('sort_num').AsFloat;
    R.QuickCode := FieldByName('quick_code').AsString;
    R.IucnStatus := FieldByName('iucn_status').AsString;
    R.Extinct := FieldByName('extinct').AsBoolean;
    R.ExtinctionYear := FieldByName('extinction_year').AsString;
    R.Distribution := FieldByName('distribution').AsString;
    R.EbirdCode := FieldByName('ebird_code').AsString;
    R.OrderId := FieldByName('order_id').AsInteger;
    R.FamilyId := FieldByName('family_id').AsInteger;
    R.SubfamilyId := FieldByName('subfamily_id').AsInteger;
    R.GenusId := FieldByName('genus_id').AsInteger;
    R.SpeciesId := FieldByName('species_id').AsInteger;
    R.SubspeciesGroupId := FieldByName('subspecies_group_id').AsInteger;
    R.IncertaeSedis := FieldByName('incertae_sedis').AsInteger;
    R.Accepted := FieldByName('accepted_status').AsBoolean;
    // SQLite may store date and time data as ISO8601 string or Julian date real formats
    // so it checks in which format it is stored before load the value
    GetTimeStamp(FieldByName('insert_date'), R.InsertDate);
    GetTimeStamp(FieldByName('update_date'), R.UpdateDate);
    R.Marked := FieldByName('marked_status').AsBoolean;
    R.Active := FieldByName('active_status').AsBoolean;
  end;
end;

procedure TTaxonRepository.Insert(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TTaxon;
begin
  if not (E is TTaxon) then
    raise Exception.Create('Insert: Expected TTaxon');

  R := TTaxon(E);
  Qry := NewQuery;
  with Qry, SQL do
  try
    Clear;
    Add('INSERT INTO zoo_taxa (' +
      'full_name, ' +
      'authorship, ' +
      'formatted_name, ' +
      'taxon_concept_id, ' +
      'quick_code, ' +
      'rank_id, ' +
      'parent_taxon_id, ' +
      'iucn_status, ' +
      'extinct, ' +
      'extinction_year, ' +
      'sort_num, ' +
      'incertae_sedis, ' +
      'ebird_code, ' +
      'distribution, ' +
      'insert_date) ');
    Add('VALUES (' +
      ':full_name, ' +
      ':authorship, ' +
      ':formatted_name, ' +
      ':taxon_concept_id, ' +
      ':quick_code, ' +
      ':rank_id, ' +
      ':parent_taxon_id, ' +
      ':iucn_status, ' +
      ':extinct, ' +
      ':extinction_year, ' +
      ':sort_num, ' +
      ':incertae_sedis, ' +
      ':ebird_code, ' +
      ':distribution, ' +
      'datetime(''now'', ''subsec''))');

    ParamByName('full_name').AsString := R.FullName;
    SetStrParam(ParamByName('authorship'), R.Authorship);
    ParamByName('formatted_name').AsString := R.FormattedName;
    SetStrParam(ParamByName('taxon_concept_id'), R.ConceptId);
    SetStrParam(ParamByName('quick_code'), R.QuickCode);
    ParamByName('rank_id').AsInteger := GetKey('taxon_ranks', 'rank_id', 'rank_acronym', ZOOLOGICAL_RANKS[R.RankId]);
    SetForeignParam(ParamByName('parent_taxon_id'), R.ParentTaxonId);
    SetStrParam(ParamByName('iucn_status'), R.IucnStatus);
    ParamByName('extinct').AsBoolean := R.Extinct;
    SetStrParam(ParamByName('extinction_year'), R.ExtinctionYear);
    SetFloatParam(ParamByName('sort_num'), R.SortNum);
    SetForeignParam(ParamByName('incertae_sedis'), R.IncertaeSedis);
    SetStrParam(ParamByName('ebird_code'), R.EbirdCode);
    SetStrParam(ParamByName('distribution'), R.Distribution);

    ExecSQL;

    // Get the record ID
    Clear;
    Add('SELECT last_insert_rowid()');
    Open;
    R.Id := Fields[0].AsInteger;
    Close;

    // Get the taxon hierarchy
    if (R.ParentTaxonId > 0) then
    begin
      Clear;
      Add('SELECT order_id, family_id, subfamily_id, genus_id, species_id, subspecies_group_id FROM zoo_taxa');
      Add('WHERE taxon_id = :ataxon');
      ParamByName('ataxon').AsInteger := R.ParentTaxonId;
      Open;
      R.OrderId := FieldByName('order_id').AsInteger;
      R.FamilyId := FieldByName('family_id').AsInteger;
      R.SubfamilyId := FieldByName('subfamily_id').AsInteger;
      R.GenusId := FieldByName('genus_id').AsInteger;
      R.SpeciesId := FieldByName('species_id').AsInteger;
      R.SubspeciesGroupId := FieldByName('subspecies_group_id').AsInteger;
      Close;
    end;
    case R.RankId of
      trOrder:          R.OrderId := R.Id;
      trFamily:         R.FamilyId := R.Id;
      trSubfamily:      R.SubfamilyId := R.Id;
      trGenus:          R.GenusId := R.Id;
      trSpecies:        R.SpeciesId := R.Id;
      trMonotypicGroup,
      trPolitypicGroup: R.SubspeciesGroupId := R.Id;
    end;
    // Save the taxon hierarchy
    Clear;
    Add('UPDATE zoo_taxa SET');
    Add('  order_id = :order_id,');
    Add('  family_id = :family_id,');
    Add('  subfamily_id = :subfamily_id,');
    Add('  genus_id = :genus_id,');
    Add('  species_id = :species_id,');
    Add('  subspecies_group_id = :subspecies_group_id');
    Add('WHERE taxon_id = :aid');
    SetForeignParam(ParamByName('order_id'), R.OrderId);
    SetForeignParam(ParamByName('family_id'), R.FamilyId);
    SetForeignParam(ParamByName('subfamily_id'), R.SubfamilyId);
    SetForeignParam(ParamByName('genus_id'), R.GenusId);
    SetForeignParam(ParamByName('species_id'), R.SpeciesId);
    SetForeignParam(ParamByName('subspecies_group_id'), R.SubspeciesGroupId);
    ParamByName('aid').AsInteger := R.Id;
    ExecSQL;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TTaxonRepository.RegisterLineageLink(const AReleaseVer, ALinkType, AResMode, ABBoxJSON, AHintJSON: string;
  ASourceID, ATargetID: Integer; AIsDefault: Boolean);
const
  SQL_UPSERT_LINK =
    'INSERT INTO taxon_lineage_links ' +
    '  (release_version, link_type, source_taxon_id, target_taxon_id, ' +
    '   resolution_mode, safe_bbox_json, hint_json, is_default_target) ' +
    'VALUES ' +
    '  (:ver, :ltype, :src_id, :tgt_id, :rmode, :bbox, :hint, :def) ' +
    'ON CONFLICT(release_version, link_type, source_taxon_id, target_taxon_id) ' +
    'DO UPDATE SET ' +
    '  resolution_mode = excluded.resolution_mode, ' +
    '  safe_bbox_json = excluded.safe_bbox_json, ' +
    '  hint_json = excluded.hint_json, ' +
    '  is_default_target = excluded.is_default_target;';
var
  Q: TSQLQuery;
begin
  Q := TSQLQuery.Create(nil);
  try
    Q.DataBase := dmTaxa.sqlCon;
    Q.Transaction := dmTaxa.sqlTrans;
    Q.SQL.Text := SQL_UPSERT_LINK;
    Q.ParamByName('ver').AsString := AReleaseVer;
    Q.ParamByName('ltype').AsString := ALinkType;
    Q.ParamByName('src_id').AsInteger := ASourceID;
    Q.ParamByName('tgt_id').AsInteger := ATargetID;
    Q.ParamByName('rmode').AsString := AResMode;

    if Trim(ABBoxJSON) <> '' then
      Q.ParamByName('bbox').AsString := ABBoxJSON
    else
      Q.ParamByName('bbox').Clear;

    if Trim(AHintJSON) <> '' then
      Q.ParamByName('hint').AsString := AHintJSON
    else
      Q.ParamByName('hint').Clear;

    Q.ParamByName('def').AsInteger := Ord(AIsDefault);
    Q.ExecSQL;
  finally
    Q.Free;
  end;
end;

function TTaxonRepository.TableName: string;
begin
  Result := 'zoo_taxa';
end;

procedure TTaxonRepository.Update(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TTaxon;
begin
  if not (E is TTaxon) then
    raise Exception.Create('Update: Expected TTaxon');

  R := TTaxon(E);
  if R.Id = 0 then
    raise Exception.CreateFmt('TTaxonRepository.Update: %s.', ['ID is empty']);

  Qry := NewQuery;
  with Qry, SQL do
  try
    Clear;
    Add('UPDATE zoo_taxa SET ' +
      'full_name = :full_name, ' +
      'authorship = :authorship, ' +
      'formatted_name = :formatted_name, ' +
      'taxon_concept_id = :taxon_concept_id, ' +
      'quick_code = :quick_code, ' +
      'rank_id = :rank_id, ' +
      'parent_taxon_id = :parent_taxon_id, ' +
      'iucn_status = :iucn_status, ' +
      'extinct = :extinct, ' +
      'extinction_year = :extinction_year, ' +
      'sort_num = :sort_num, ' +
      'incertae_sedis = :incertae_sedis, ' +
      'ebird_code = :ebird_code, ' +
      'distribution = :distribution, ' +
      'accepted_status = :accepted_status, ' +
      'marked_status = :marked_status, ' +
      'active_status = :active_status, ' +
      'update_date = datetime(''now'',''subsec'') ');
    Add('WHERE (taxon_id = :taxon_id)');

    ParamByName('full_name').AsString := R.FullName;
    SetStrParam(ParamByName('authorship'), R.Authorship);
    ParamByName('formatted_name').AsString := R.FormattedName;
    SetStrParam(ParamByName('taxon_concept_id'), R.ConceptId);
    SetStrParam(ParamByName('quick_code'), R.QuickCode);
    ParamByName('rank_id').AsInteger := GetKey('taxon_ranks', 'rank_id', 'rank_acronym', ZOOLOGICAL_RANKS[R.RankId]);
    SetForeignParam(ParamByName('parent_taxon_id'), R.ParentTaxonId);
    SetStrParam(ParamByName('iucn_status'), R.IucnStatus);
    ParamByName('extinct').AsBoolean := R.Extinct;
    SetStrParam(ParamByName('extinction_year'), R.ExtinctionYear);
    SetFloatParam(ParamByName('sort_num'), R.SortNum);
    SetForeignParam(ParamByName('incertae_sedis'), R.IncertaeSedis);
    SetStrParam(ParamByName('ebird_code'), R.EbirdCode);
    SetStrParam(ParamByName('distribution'), R.Distribution);
    ParamByName('accepted_status').AsBoolean := R.Accepted;
    ParamByName('marked_status').AsBoolean := R.Marked;
    ParamByName('active_status').AsBoolean := R.Active;
    ParamByName('taxon_id').AsInteger := R.Id;

    ExecSQL;

    // Get the taxon hierarchy
    if (R.ParentTaxonId > 0) then
    begin
      Clear;
      Add('SELECT order_id, family_id, subfamily_id, genus_id, species_id, subspecies_group_id FROM zoo_taxa');
      Add('WHERE taxon_id = :ataxon');
      ParamByName('ataxon').AsInteger := R.ParentTaxonId;
      Open;
      R.OrderId := FieldByName('order_id').AsInteger;
      R.FamilyId := FieldByName('family_id').AsInteger;
      R.SubfamilyId := FieldByName('subfamily_id').AsInteger;
      R.GenusId := FieldByName('genus_id').AsInteger;
      R.SpeciesId := FieldByName('species_id').AsInteger;
      R.SubspeciesGroupId := FieldByName('subspecies_group_id').AsInteger;
      Close;
    end;
    case R.RankId of
      trOrder:          R.OrderId := R.Id;
      trFamily:         R.FamilyId := R.Id;
      trSubfamily:      R.SubfamilyId := R.Id;
      trGenus:          R.GenusId := R.Id;
      trSpecies:        R.SpeciesId := R.Id;
      trMonotypicGroup,
      trPolitypicGroup: R.SubspeciesGroupId := R.Id;
    end;
    // Save the taxon hierarchy
    Clear;
    Add('UPDATE zoo_taxa SET');
    Add('  order_id = :order_id,');
    Add('  family_id = :family_id,');
    Add('  subfamily_id = :subfamily_id,');
    Add('  genus_id = :genus_id,');
    Add('  species_id = :species_id,');
    Add('  subspecies_group_id = :subspecies_group_id');
    Add('WHERE taxon_id = :aid');
    SetForeignParam(ParamByName('order_id'), R.OrderId);
    SetForeignParam(ParamByName('family_id'), R.FamilyId);
    SetForeignParam(ParamByName('subfamily_id'), R.SubfamilyId);
    SetForeignParam(ParamByName('genus_id'), R.GenusId);
    SetForeignParam(ParamByName('species_id'), R.SpeciesId);
    SetForeignParam(ParamByName('subspecies_group_id'), R.SubspeciesGroupId);
    ParamByName('aid').AsInteger := R.Id;
    ExecSQL;
  finally
    FreeAndNil(Qry);
  end;
end;

{ TSynonym }

constructor TSynonym.Create(aValue: Integer);
begin
  inherited Create;
  if aValue <> 0 then
    FId := aValue;
end;

procedure TSynonym.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TSynonym then
  begin
    FTaxonId := TSynonym(Source).TaxonId;
    FFullName := TSynonym(Source).FullName;
    FValid := TSynonym(Source).Valid;
  end;
end;

procedure TSynonym.Clear;
begin
  inherited Clear;
  FTaxonId := 0;
  FFullName := EmptyStr;
  FValid := False;
end;

function TSynonym.Clone: TXolmisRecord;
begin
  Result := TSynonym(inherited Clone);
end;

function TSynonym.Diff(const aOld: TSynonym; var Changes: TStrings): Boolean;
var
  R: String;
begin
  Result := False;
  R := EmptyStr;
  if Assigned(Changes) then
    Changes.Clear;
  if aOld = nil then
    Exit(False);

  //if FieldValuesDiff(rscName, aOld.Name, FName, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscAbbreviation, aOld.Abbreviation, FAbbreviation, R) then
  //  Changes.Add(R);

  Result := Changes.Count > 0;
end;

function TSynonym.EqualsTo(const Other: TSynonym): Boolean;
begin
  Result := Assigned(Other) and (FId = Other.Id);
end;

procedure TSynonym.FromJSON(const aJSONString: String);
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject(GetJSON(AJSONString));
  try
    FTaxonId  := Obj.Get('taxon_id', 0);
    FFullName := Obj.Get('full_name', '');
    FValid := Obj.Get('valid', False);
  finally
    Obj.Free;
  end;
end;

function TSynonym.ToJSON: String;
var
  JSONObject: TJSONObject;
begin
  JSONObject := TJSONObject.Create;
  try
    JSONObject.Add('taxon_id', FTaxonId);
    JSONObject.Add('full_name', FFullName);
    JSONObject.Add('valid', FValid);

    Result := JSONObject.AsJSON;
  finally
    JSONObject.Free;
  end;
end;

function TSynonym.ToString: String;
begin
  Result := Format('Synonym(Id=%d, TaxonId=%d, FullName=%s, Valid=%s, ' +
    'InsertDate=%s, UpdateDate=%s, Marked=%s, Active=%s)',
    [FId, FTaxonId, FFullName, BoolToStr(FValid, 'True', 'False'),
    DateTimeToStr(FInsertDate), DateTimeToStr(FUpdateDate), BoolToStr(FMarked, 'True', 'False'),
    BoolToStr(FActive, 'True', 'False')]);
end;

function TSynonym.Validate(out Msg: string): Boolean;
begin
  if FTaxonId = 0 then
  begin
    Msg := 'TaxonId required.';
    Exit(False);
  end;
  if FFullName = EmptyStr then
  begin
    Msg := 'FullName required.';
    Exit(False);
  end;

  Msg := '';
  Result := True;
end;

{ TSynonymRepository }

procedure TSynonymRepository.Delete(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TSynonym;
begin
  if not (E is TSynonym) then
    raise Exception.Create('Delete: Expected TSynonym');

  R := TSynonym(E);
  if R.Id = 0 then
    raise Exception.CreateFmt('TSynonymRepository.Delete: %s.', ['ID is empty']);

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    if not FTrans.Active then
      FTrans.StartTransaction;
    try
      Clear;
      Add('DELETE FROM %tablename');
      Add('WHERE (%idname = :aid)');

      MacroByName('tablename').Value := TableName;
      MacroByName('idname').Value := 'synonym_id';
      ParamByName('aid').AsInteger := R.Id;

      ExecSQL;

      FTrans.CommitRetaining;
    except
      FTrans.RollbackRetaining;
      raise;
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

function TSynonymRepository.Exists(const Id: Integer): Boolean;
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  with Qry do
  try
    MacroCheck := True;
    SQL.Text := 'SELECT 1 AS x FROM %tablename WHERE %idname=:id LIMIT 1';
    MacroByName('tablename').Value := TableName;
    MacroByName('idname').Value := 'synonym_id';
    ParamByName('id').AsInteger := Id;
    Open;
    Result := not EOF;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TSynonymRepository.FindBy(const FieldName: String; const Value: Variant; E: TXolmisRecord);
const
  ALLOWED: array[0..2] of string = ('synonym_id', 'full_name', 'taxon_id'); // whitelist
var
  Qry: TSQLQuery;
  I: Integer;
  Ok: Boolean;
begin
  if not (E is TSynonym) then
    raise Exception.Create('FindBy: Expected TSynonym');

  // Avoid FieldName injection: check in whitelist
  Ok := False;
  for I := Low(ALLOWED) to High(ALLOWED) do
    if SameText(FieldName, ALLOWED[I]) then
    begin
      Ok := True;
      Break;
    end;
  if not Ok then
    raise Exception.CreateFmt('Field %s not allowed in FindBy', [FieldName]);

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    Add('SELECT * FROM %tablename');
    Add('WHERE %afield = :avalue');
    MacroByName('tablename').Value := TableName;
    MacroByName('afield').Value := FieldName;
    ParamByName('avalue').Value := Value;
    Open;

    if not EOF then
    begin
      Hydrate(Qry, TSynonym(E));
    end;

    Close;
  finally
    Qry.Free;
  end;
end;

procedure TSynonymRepository.FindByTaxon(const aTaxonId: Integer; const aSynonym: String; E: TSynonym);
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  with Qry do
  try
    MacroCheck := True;
    SQL.Text := 'SELECT * FROM %tablename WHERE (taxon_id=:taxon_id) AND (full_name=:full_name)';
    MacroByName('tablename').Value := TableName;
    ParamByName('taxon_id').AsInteger := aTaxonId;
    ParamByName('full_name').AsString := aSynonym;
    Open;

    if not EOF then
    begin
      Hydrate(Qry, E);
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TSynonymRepository.GetById(const Id: Integer; E: TXolmisRecord);
var
  Qry: TSQLQuery;
begin
  if not (E is TSynonym) then
    raise Exception.Create('GetById: Expected TSynonym');

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    Clear;
    Add('SELECT * FROM %tablename');
    Add('WHERE %idname = :id');
    MacroByName('tablename').Value := TableName;
    MacroByName('idname').Value := 'synonym_id';
    ParamByName('id').AsInteger := Id;
    Open;
    if not EOF then
    begin
      Hydrate(Qry, TSynonym(E));
    end;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TSynonymRepository.Hydrate(aDataSet: TDataSet; E: TXolmisRecord);
var
  R: TSynonym;
begin
  if (aDataSet = nil) or (E = nil) or aDataSet.EOF then
    Exit;
  if not (E is TSynonym) then
    raise Exception.Create('Hydrate: Expected TSynonym');

  R := TSynonym(E);
  with aDataSet do
  begin
    R.Id := FieldByName('synonym_id').AsInteger;
    R.TaxonId := FieldByName('taxon_id').AsInteger;
    R.FullName := FieldByName('full_name').AsString;
    R.Valid := FieldByName('valid_status').AsBoolean;
    // SQLite may store date and time data as ISO8601 string or Julian date real formats
    // so it checks in which format it is stored before load the value
    GetTimeStamp(FieldByName('insert_date'), R.InsertDate);
    GetTimeStamp(FieldByName('update_date'), R.UpdateDate);
    R.Marked := FieldByName('marked_status').AsBoolean;
    R.Active := FieldByName('active_status').AsBoolean;
  end;
end;

procedure TSynonymRepository.Insert(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TSynonym;
begin
  if not (E is TSynonym) then
    raise Exception.Create('Insert: Expected TSynonym');

  R := TSynonym(E);
  Qry := NewQuery;
  with Qry, SQL do
  try
    Clear;
    Add('INSERT INTO zoo_taxa_synonyms (' +
      'taxon_id, ' +
      'full_name, ' +
      'valid_status, ' +
      'insert_date) ');
    Add('VALUES (' +
      ':taxon_id, ' +
      ':full_name, ' +
      ':valid_status, ' +
      'datetime(''now'', ''subsec''))');

    ParamByName('taxon_id').AsInteger := R.TaxonId;
    ParamByName('full_name').AsString := R.FullName;
    ParamByName('valid_status').AsBoolean := R.Valid;

    ExecSQL;

    // Get the record ID
    Clear;
    Add('SELECT last_insert_rowid()');
    Open;
    R.Id := Fields[0].AsInteger;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

function TSynonymRepository.TableName: string;
begin
  Result := 'zoo_taxa_synonyms';
end;

procedure TSynonymRepository.Update(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TSynonym;
begin
  if not (E is TSynonym) then
    raise Exception.Create('Update: Expected TSynonym');

  R := TSynonym(E);
  if R.Id = 0 then
    raise Exception.CreateFmt('TSynonymRepository.Update: %s.', ['ID is empty']);

  Qry := NewQuery;
  with Qry, SQL do
  try
    Clear;
    Add('UPDATE zoo_taxa_synonyms SET ' +
      'taxon_id = :taxon_id, ' +
      'full_name = :full_name, ' +
      'valid_status = :valid_status, ' +
      'update_date = datetime(''now'', ''subsec''), ' +
      'marked_status = :marked_status, ' +
      'active_status = :active_status');
    Add('WHERE (synonym_id = :synonym_id)');

    ParamByName('taxon_id').AsInteger := R.TaxonId;
    ParamByName('full_name').AsString := R.FullName;
    ParamByName('valid_status').AsBoolean := R.Valid;
    ParamByName('marked_status').AsBoolean := R.Marked;
    ParamByName('active_status').AsBoolean := R.Active;
    ParamByName('synonym_id').AsInteger := R.Id;

    ExecSQL;
  finally
    FreeAndNil(Qry);
  end;
end;

{ TVernacularName }

constructor TVernacularName.Create(aValue: Integer);
begin
  inherited Create;
  if aValue <> 0 then
    FId := aValue;
end;

procedure TVernacularName.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TVernacularName then
  begin
    FTaxonId := TVernacularName(Source).TaxonId;
    FLanguageId := TVernacularName(Source).LanguageId;
    FVernacularName := TVernacularName(Source).VernacularName;
    FPreferred := TVernacularName(Source).Preferred;
  end;
end;

procedure TVernacularName.Clear;
begin
  inherited Clear;
  FTaxonId := 0;
  FLanguageId := 0;
  FVernacularName := EmptyStr;
  FPreferred := False;
end;

function TVernacularName.Clone: TXolmisRecord;
begin
  Result := TVernacularName(inherited Clone);
end;

function TVernacularName.Diff(const aOld: TVernacularName; var Changes: TStrings): Boolean;
var
  R: String;
begin
  Result := False;
  R := EmptyStr;
  if Assigned(Changes) then
    Changes.Clear;
  if aOld = nil then
    Exit(False);

  //if FieldValuesDiff(rscName, aOld.Name, FName, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscAbbreviation, aOld.Abbreviation, FAbbreviation, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscCategory, aOld.Category, FCategory, R) then
  //  Changes.Add(R);
  //if FieldValuesDiff(rscEBirdName, aOld.EbirdName, FEbirdName, R) then
  //  Changes.Add(R);

  Result := Changes.Count > 0;
end;

function TVernacularName.EqualsTo(const Other: TVernacularName): Boolean;
begin
  Result := Assigned(Other) and (FId = Other.Id);
end;

procedure TVernacularName.FromJSON(const aJSONString: String);
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject(GetJSON(AJSONString));
  try
    FTaxonId        := Obj.Get('taxon_id', 0);
    FLanguageId     := Obj.Get('language_id', 0);
    FVernacularName := Obj.Get('vernacular_name', '');
    FPreferred      := Obj.Get('preferred', False);
  finally
    Obj.Free;
  end;
end;

function TVernacularName.ToJSON: String;
var
  JSONObject: TJSONObject;
begin
  JSONObject := TJSONObject.Create;
  try
    JSONObject.Add('taxon_id', FTaxonId);
    JSONObject.Add('language_id', FLanguageId);
    JSONObject.Add('vernacular_name', FVernacularName);
    JSONObject.Add('preferred', FPreferred);

    Result := JSONObject.AsJSON;
  finally
    JSONObject.Free;
  end;
end;

function TVernacularName.ToString: String;
begin
  Result := Format('VernacularName(Id=%d, TaxonId=%d, LanguageId=%d, VernacularName=%s, Preferred=%s, ' +
    'InsertDate=%s, UpdateDate=%s, Marked=%s, Active=%s)',
    [FId, FTaxonId, FLanguageId, FVernacularName, BoolToStr(FPreferred, 'True', 'False'),
    DateTimeToStr(FInsertDate), DateTimeToStr(FUpdateDate), BoolToStr(FMarked, 'True', 'False'),
    BoolToStr(FActive, 'True', 'False')]);
end;

function TVernacularName.Validate(out Msg: string): Boolean;
begin
  if FTaxonId = 0 then
  begin
    Msg := 'TaxonId required.';
    Exit(False);
  end;
  if FLanguageId = 0 then
  begin
    Msg := 'LanguageId required.';
    Exit(False);
  end;
  if FVernacularName = EmptyStr then
  begin
    Msg := 'VernacularName required.';
    Exit(False);
  end;

  Msg := '';
  Result := True;
end;

{ TVernacularRepository }

procedure TVernacularRepository.Delete(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TVernacularName;
begin
  if not (E is TVernacularName) then
    raise Exception.Create('Delete: Expected TVernacularName');

  R := TVernacularName(E);
  if R.Id = 0 then
    raise Exception.CreateFmt('TVernacularRepository.Delete: %s.', ['ID is empty']);

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    if not FTrans.Active then
      FTrans.StartTransaction;
    try
      Clear;
      Add('DELETE FROM %tablename');
      Add('WHERE (%idname = :aid)');

      MacroByName('tablename').Value := TableName;
      MacroByName('idname').Value := 'vernacular_id';
      ParamByName('aid').AsInteger := R.Id;

      ExecSQL;

      FTrans.CommitRetaining;
    except
      FTrans.RollbackRetaining;
      raise;
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

function TVernacularRepository.Exists(const Id: Integer): Boolean;
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  with Qry do
  try
    MacroCheck := True;
    SQL.Text := 'SELECT 1 AS x FROM %tablename WHERE %idname=:id LIMIT 1';
    MacroByName('tablename').Value := TableName;
    MacroByName('idname').Value := 'vernacular_id';
    ParamByName('id').AsInteger := Id;
    Open;
    Result := not EOF;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TVernacularRepository.FindBy(const FieldName: String; const Value: Variant; E: TXolmisRecord);
const
  ALLOWED: array[0..1] of string = ('vernacular_id', 'vernacular_name'); // whitelist
var
  Qry: TSQLQuery;
  I: Integer;
  Ok: Boolean;
begin
  if not (E is TVernacularName) then
    raise Exception.Create('FindBy: Expected TVernacularName');

  // Avoid FieldName injection: check in whitelist
  Ok := False;
  for I := Low(ALLOWED) to High(ALLOWED) do
    if SameText(FieldName, ALLOWED[I]) then
    begin
      Ok := True;
      Break;
    end;
  if not Ok then
    raise Exception.CreateFmt('Field %s not allowed in FindBy', [FieldName]);

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    Add('SELECT * FROM %tablename');
    Add('WHERE %afield = :avalue');
    MacroByName('tablename').Value := TableName;
    MacroByName('afield').Value := FieldName;
    ParamByName('avalue').Value := Value;
    Open;

    if not EOF then
    begin
      Hydrate(Qry, TVernacularName(E));
    end;

    Close;
  finally
    Qry.Free;
  end;
end;

procedure TVernacularRepository.FindByLanguage(const aTaxonId, aLanguageId: Integer; E: TVernacularName);
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  with Qry do
  try
    MacroCheck := True;
    SQL.Text := 'SELECT * FROM %tablename WHERE (taxon_id=:taxon_id) AND (language_id=:language_id) AND (preferred=1)';
    MacroByName('tablename').Value := TableName;
    ParamByName('taxon_id').AsInteger := aTaxonId;
    ParamByName('language_id').AsInteger := aLanguageId;
    Open;
    if not IsEmpty then
    begin
      First;
      Hydrate(Qry, E);
    end else
    begin
      Close;
      SQL.Text := 'SELECT * FROM %tablename WHERE (taxon_id=:taxon_id) AND (language_id=:language_id) AND (preferred=0)';
      MacroByName('tablename').Value := TableName;
      ParamByName('taxon_id').AsInteger := aTaxonId;
      ParamByName('language_id').AsInteger := aLanguageId;
      Open;

      if not IsEmpty then
      begin
        First;
        Hydrate(Qry, E);
      end;
    end;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TVernacularRepository.FindByTaxon(const aTaxonId: Integer; const aVernacularName: String;
  E: TVernacularName);
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  with Qry do
  try
    MacroCheck := True;
    SQL.Text := 'SELECT * FROM %tablename WHERE (taxon_id=:taxon_id) AND (vernacular_name=:vernacular_name COLLATE NOCASE)';
    MacroByName('tablename').Value := TableName;
    ParamByName('taxon_id').AsInteger := aTaxonId;
    ParamByName('vernacular_name').AsString := aVernacularName;
    Open;

    if not EOF then
    begin
      Hydrate(Qry, E);
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TVernacularRepository.GetById(const Id: Integer; E: TXolmisRecord);
var
  Qry: TSQLQuery;
begin
  if not (E is TVernacularName) then
    raise Exception.Create('GetById: Expected TVernacularName');

  Qry := NewQuery;
  with Qry, SQL do
  try
    MacroCheck := True;

    Clear;
    Add('SELECT * FROM %tablename');
    Add('WHERE %idname = :id');
    MacroByName('tablename').Value := TableName;
    MacroByName('idname').Value := 'vernacular_id';
    ParamByName('id').AsInteger := Id;
    Open;
    if not EOF then
    begin
      Hydrate(Qry, TVernacularName(E));
    end;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TVernacularRepository.Hydrate(aDataSet: TDataSet; E: TXolmisRecord);
var
  R: TVernacularName;
begin
  if (aDataSet = nil) or (E = nil) or aDataSet.EOF then
    Exit;
  if not (E is TVernacularName) then
    raise Exception.Create('Hydrate: Expected TVernacularName');

  R := TVernacularName(E);
  with aDataSet do
  begin
    R.Id := FieldByName('vernacular_id').AsInteger;
    R.TaxonId := FieldByName('taxon_id').AsInteger;
    R.LanguageId := FieldByName('language_id').AsInteger;
    R.VernacularName := FieldByName('vernacular_name').AsString;
    R.Preferred := FieldByName('preferred').AsBoolean;
    // SQLite may store date and time data as ISO8601 string or Julian date real formats
    // so it checks in which format it is stored before load the value
    GetTimeStamp(FieldByName('insert_date'), R.InsertDate);
    GetTimeStamp(FieldByName('update_date'), R.UpdateDate);
    R.Marked := FieldByName('marked_status').AsBoolean;
    R.Active := FieldByName('active_status').AsBoolean;
  end;
end;

procedure TVernacularRepository.Insert(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TVernacularName;
begin
  if not (E is TVernacularName) then
    raise Exception.Create('Insert: Expected TVernacularName');

  R := TVernacularName(E);
  Qry := NewQuery;
  with Qry, SQL do
  try
    Clear;
    Add('INSERT INTO vernacular_names (' +
      'taxon_id, ' +
      'language_id, ' +
      'vernacular_name, ' +
      'preferred, ' +
      'insert_date) ');
    Add('VALUES (' +
      ':taxon_id, ' +
      ':language_id, ' +
      ':vernacular_name, ' +
      ':preferred, ' +
      'datetime(''now'', ''subsec''))');

    ParamByName('taxon_id').AsInteger := R.TaxonId;
    ParamByName('language_id').AsInteger := R.LanguageId;
    ParamByName('vernacular_name').AsString := R.VernacularName;
    ParamByName('preferred').AsBoolean := R.Preferred;

    ExecSQL;

    // Get the record ID
    Clear;
    Add('SELECT last_insert_rowid()');
    Open;
    R.Id := Fields[0].AsInteger;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

function TVernacularRepository.TableName: string;
begin
  Result := 'vernacular_names';
end;

procedure TVernacularRepository.Update(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TVernacularName;
begin
  if not (E is TVernacularName) then
    raise Exception.Create('Update: Expected TVernacularName');

  R := TVernacularName(E);
  if R.Id = 0 then
    raise Exception.CreateFmt('TVernacularRepository.Update: %s.', ['ID is empty']);

  Qry := NewQuery;
  with Qry, SQL do
  try
    Clear;
    Add('UPDATE vernacular_names SET ' +
      'taxon_id = :taxon_id, ' +
      'language_id = :language_id, ' +
      'vernacular_name = :vernacular_name, ' +
      'preferred = :preferred, ' +
      'update_date = datetime(''now'', ''subsec''), ' +
      'marked_status = :marked_status, ' +
      'active_status = :active_status');
    Add('WHERE (vernacular_id = :vernacular_id)');

    ParamByName('taxon_id').AsInteger := R.TaxonId;
    ParamByName('language_id').AsInteger := R.LanguageId;
    ParamByName('vernacular_name').AsString := R.VernacularName;
    ParamByName('preferred').AsBoolean := R.Preferred;
    ParamByName('marked_status').AsBoolean := R.Marked;
    ParamByName('active_status').AsBoolean := R.Active;
    ParamByName('vernacular_id').AsInteger := R.Id;

    ExecSQL;
  finally
    FreeAndNil(Qry);
  end;
end;

{ TLineageLink }

constructor TLineageLink.Create(aValue: Integer);
begin
  inherited Create;
  if aValue <> 0 then
    FId := aValue;
end;

procedure TLineageLink.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TLineageLink then
  begin
    FReleaseVersion := TLineageLink(Source).ReleaseVersion;
    FLinkType := TLineageLink(Source).LinkType;
    FSourceTaxonId := TLineageLink(Source).SourceTaxonId;
    FTargetTaxonId := TLineageLink(Source).TargetTaxonId;
    FResolutionMode := TLineageLink(Source).ResolutionMode;
    FSafeBBoxJson := TLineageLink(Source).SafeBBoxJson;
    FHintJson := TLineageLink(Source).HintJson;
    FIsDefaultTarget := TLineageLink(Source).IsDefaultTarget;
  end;
end;

procedure TLineageLink.Clear;
begin
  inherited Clear;
  FReleaseVersion := EmptyStr;
  FLinkType := 'SPLIT';
  FSourceTaxonId := 0;
  FTargetTaxonId := 0;
  FResolutionMode := 'AUTO';
  FSafeBBoxJson := EmptyStr;
  FHintJson := EmptyStr;
  FIsDefaultTarget := False;
end;

function TLineageLink.GetBBoxBounds(out aMinLat, aMaxLat, aMinLon, aMaxLon: Double): Boolean;
var
  Data: TJSONData;
  Obj: TJSONObject;
begin
  Result := False;
  aMinLat := 0; aMaxLat := 0; aMinLon := 0; aMaxLon := 0;
  if Trim(FSafeBBoxJson) = EmptyStr then Exit;
  try
    Data := GetJSON(FSafeBBoxJson);
    try
      if Data is TJSONObject then
      begin
        Obj := TJSONObject(Data);
        aMinLat := Obj.Get('min_lat', 0.0);
        aMaxLat := Obj.Get('max_lat', 0.0);
        aMinLon := Obj.Get('min_lon', 0.0);
        aMaxLon := Obj.Get('max_lon', 0.0);
        Result := True;
      end;
    finally
      Data.Free;
    end;
  except
    Result := False;
  end;
end;

function TLineageLink.GetHint(const aLangCode: String): String;
var
  Data: TJSONData;
begin
  Result := EmptyStr;
  if Trim(FHintJson) = EmptyStr then Exit;
  try
    Data := GetJSON(FHintJson);
    try
      if Data is TJSONObject then
        Result := TJSONObject(Data).Get(aLangCode, '');
    finally
      Data.Free;
    end;
  except
    Result := EmptyStr;
  end;
end;

procedure TLineageLink.SetBBoxBounds(const aMinLat, aMaxLat, aMinLon, aMaxLon: Double);
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject.Create;
  try
    Obj.Add('min_lat', aMinLat);
    Obj.Add('max_lat', aMaxLat);
    Obj.Add('min_lon', aMinLon);
    Obj.Add('max_lon', aMaxLon);
    FSafeBBoxJson := Obj.AsJSON;
  finally
    Obj.Free;
  end;
end;

procedure TLineageLink.SetHint(const aLangCode, aText: String);
var
  Data: TJSONData;
  Obj: TJSONObject;
begin
  Obj := nil;
  if Trim(FHintJson) <> EmptyStr then
  begin
    try
      Data := GetJSON(FHintJson);
      if Data is TJSONObject then
        Obj := TJSONObject(Data)
      else
        Data.Free;
    except
      Obj := nil;
    end;
  end;
  if Obj = nil then
    Obj := TJSONObject.Create;
  try
    if Trim(aText) = EmptyStr then
      Obj.Delete(aLangCode)
    else
      Obj.Strings[aLangCode] := Trim(aText);

    if Obj.Count > 0 then
      FHintJson := Obj.AsJSON
    else
      FHintJson := EmptyStr;
  finally
    Obj.Free;
  end;
end;

function TLineageLink.Validate(out Msg: string): Boolean;
begin
  if Trim(FReleaseVersion) = EmptyStr then
    Exit(False);
  if (FSourceTaxonId <= 0) or (FTargetTaxonId <= 0) then
  begin
    Msg := 'Source and Target Taxon IDs are required.';
    Exit(False);
  end;
  Msg := '';
  Result := True;
end;

{ TLineageLinkRepository }

procedure TLineageLinkRepository.Delete(E: TXolmisRecord);
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  try
    Qry.SQL.Text := 'DELETE FROM taxon_lineage_links WHERE link_id = :id';
    Qry.ParamByName('id').AsInteger := E.Id;
    Qry.ExecSQL;
  finally
    FreeAndNil(Qry);
  end;
end;

function TLineageLinkRepository.Exists(const Id: Integer): Boolean;
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  try
    Qry.SQL.Text := 'SELECT 1 FROM taxon_lineage_links WHERE link_id = :id LIMIT 1';
    Qry.ParamByName('id').AsInteger := Id;
    Qry.Open;
    Result := not Qry.EOF;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TLineageLinkRepository.GetById(const Id: Integer; E: TXolmisRecord);
var
  Qry: TSQLQuery;
begin
  if not (E is TLineageLink) then
    raise Exception.Create('GetById: Expected TLineageLink');
  Qry := NewQuery;
  try
    Qry.SQL.Text := 'SELECT * FROM taxon_lineage_links WHERE link_id = :id';
    Qry.ParamByName('id').AsInteger := Id;
    Qry.Open;
    if not Qry.EOF then
      Hydrate(Qry, E);
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TLineageLinkRepository.Hydrate(aDataSet: TDataSet; E: TXolmisRecord);
var
  R: TLineageLink;
begin
  if (aDataSet = nil) or (E = nil) or aDataSet.EOF then Exit;
  R := TLineageLink(E);
  with aDataSet do
  begin
    R.Id := FieldByName('link_id').AsInteger;
    R.ReleaseVersion := FieldByName('release_version').AsString;
    R.LinkType := FieldByName('link_type').AsString;
    R.SourceTaxonId := FieldByName('source_taxon_id').AsInteger;
    R.TargetTaxonId := FieldByName('target_taxon_id').AsInteger;
    R.ResolutionMode := FieldByName('resolution_mode').AsString;
    R.SafeBBoxJson := FieldByName('safe_bbox_json').AsString;
    R.HintJson := FieldByName('hint_json').AsString;
    R.IsDefaultTarget := FieldByName('is_default_target').AsBoolean;
  end;
end;

procedure TLineageLinkRepository.Insert(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TLineageLink;
begin
  if not (E is TLineageLink) then
    raise Exception.Create('Insert: Expected TLineageLink');
  R := TLineageLink(E);
  Qry := NewQuery;
  try
    Qry.SQL.Text :=
      'INSERT INTO taxon_lineage_links (' +
      '  release_version, link_type, source_taxon_id, target_taxon_id, ' +
      '  resolution_mode, safe_bbox_json, hint_json, is_default_target, insert_date) ' +
      'VALUES (' +
      '  :ver, :ltype, :src_id, :tgt_id, :rmode, :bbox, :hint, :def, datetime(''now'', ''subsec''))';
    Qry.ParamByName('ver').AsString := R.ReleaseVersion;
    Qry.ParamByName('ltype').AsString := R.LinkType;
    Qry.ParamByName('src_id').AsInteger := R.SourceTaxonId;
    Qry.ParamByName('tgt_id').AsInteger := R.TargetTaxonId;
    Qry.ParamByName('rmode').AsString := R.ResolutionMode;
    SetStrParam(Qry.ParamByName('bbox'), R.SafeBBoxJson);
    SetStrParam(Qry.ParamByName('hint'), R.HintJson);
    Qry.ParamByName('def').AsBoolean := R.IsDefaultTarget;
    Qry.ExecSQL;

    Qry.SQL.Text := 'SELECT last_insert_rowid()';
    Qry.Open;
    R.Id := Qry.Fields[0].AsInteger;
    Qry.Close;
  finally
    FreeAndNil(Qry);
  end;
end;

function TLineageLinkRepository.TableName: string;
begin
  Result := 'taxon_lineage_links';
end;

procedure TLineageLinkRepository.Update(E: TXolmisRecord);
var
  Qry: TSQLQuery;
  R: TLineageLink;
begin
  if not (E is TLineageLink) then
    raise Exception.Create('Update: Expected TLineageLink');
  R := TLineageLink(E);
  Qry := NewQuery;
  try
    Qry.SQL.Text :=
      'UPDATE taxon_lineage_links SET ' +
      '  release_version = :ver, ' +
      '  link_type = :ltype, ' +
      '  source_taxon_id = :src_id, ' +
      '  target_taxon_id = :tgt_id, ' +
      '  resolution_mode = :rmode, ' +
      '  safe_bbox_json = :bbox, ' +
      '  hint_json = :hint, ' +
      '  is_default_target = :def, ' +
      '  update_date = datetime(''now'', ''subsec'') ' +
      'WHERE link_id = :id';
    Qry.ParamByName('ver').AsString := R.ReleaseVersion;
    Qry.ParamByName('ltype').AsString := R.LinkType;
    Qry.ParamByName('src_id').AsInteger := R.SourceTaxonId;
    Qry.ParamByName('tgt_id').AsInteger := R.TargetTaxonId;
    Qry.ParamByName('rmode').AsString := R.ResolutionMode;
    SetStrParam(Qry.ParamByName('bbox'), R.SafeBBoxJson);
    SetStrParam(Qry.ParamByName('hint'), R.HintJson);
    Qry.ParamByName('def').AsBoolean := R.IsDefaultTarget;
    Qry.ParamByName('id').AsInteger := R.Id;
    Qry.ExecSQL;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TLineageLinkRepository.UpsertLink(E: TLineageLink);
var
  Qry: TSQLQuery;
begin
  Qry := NewQuery;
  try
    Qry.SQL.Text :=
      'SELECT link_id FROM taxon_lineage_links ' +
      'WHERE release_version = :ver AND link_type = :ltype ' +
      '  AND source_taxon_id = :src_id AND target_taxon_id = :tgt_id';
    Qry.ParamByName('ver').AsString := E.ReleaseVersion;
    Qry.ParamByName('ltype').AsString := E.LinkType;
    Qry.ParamByName('src_id').AsInteger := E.SourceTaxonId;
    Qry.ParamByName('tgt_id').AsInteger := E.TargetTaxonId;
    Qry.Open;
    if not Qry.EOF then
    begin
      E.Id := Qry.Fields[0].AsInteger;
      Qry.Close;
      Update(E);
    end
    else
    begin
      Qry.Close;
      Insert(E);
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

end.

