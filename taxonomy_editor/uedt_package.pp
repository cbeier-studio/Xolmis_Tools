unit uedt_package;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls, Buttons, DBCtrls, BCPanel, ATShapeLineBGRA;

type

  { TedtPackage }

  TedtPackage = class(TForm)
    cbPending: TDBCheckBox;
    eName: TDBEdit;
    eYear: TDBEdit;
    eMonth: TDBEdit;
    eVersion: TDBEdit;
    lblYear: TLabel;
    lblMonth: TLabel;
    lblVersion: TLabel;
    lblName: TLabel;
    lineBottom: TShapeLineBGRA;
    pYear: TBCPanel;
    pBottom: TPanel;
    pMonth: TBCPanel;
    pContent: TPanel;
    pPending: TBCPanel;
    pVersion: TBCPanel;
    pName: TBCPanel;
    sbClose: TButton;
    sbSave: TBitBtn;
    procedure sbSaveClick(Sender: TObject);
  private

  public

  end;

var
  edtPackage: TedtPackage;

implementation

uses
  udm_taxa;

{$R *.lfm}

{ TedtPackage }

procedure TedtPackage.sbSaveClick(Sender: TObject);
begin
  ModalResult := mrOK;
end;

end.

