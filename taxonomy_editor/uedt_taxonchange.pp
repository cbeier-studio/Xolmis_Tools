unit uedt_taxonchange;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls, Buttons, DBCtrls, SynEdit,
  ATShapeLineBGRA, BCPanel,
  SynHighlighterJSON;

type

  { TedtTaxonChange }

  TedtTaxonChange = class(TForm)
    cbAction: TDBComboBox;
    eNewTaxonName: TDBEdit;
    eTaxonName: TDBEdit;
    lblNewTaxonName: TLabel;
    lblAction: TLabel;
    lblTaxonName: TLabel;
    lineBottom: TShapeLineBGRA;
    pBottom: TPanel;
    pContent: TPanel;
    pNewTaxonName: TBCPanel;
    pAction: TBCPanel;
    pTaxonName: TBCPanel;
    sbClose: TButton;
    sbSave: TBitBtn;
    sePayload: TSynEdit;
    SynJSONSyn1: TSynJSONSyn;
    procedure FormShow(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private

  public

  end;

var
  edtTaxonChange: TedtTaxonChange;

implementation

uses
  udm_taxa;

{$R *.lfm}

{ TedtTaxonChange }

procedure TedtTaxonChange.FormShow(Sender: TObject);
begin
  sePayload.Text := dmTaxa.qTaxaChanges.FieldByName('payload_json').AsString;
end;

procedure TedtTaxonChange.sbSaveClick(Sender: TObject);
begin
  dmTaxa.qTaxaChanges.FieldByName('payload_json').AsString := sePayload.Text;

  ModalResult := mrOK;
end;

end.

