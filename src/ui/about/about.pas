unit About;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FileUtil, LResources, Forms, Controls, Graphics, Dialogs,
  ExtCtrls, StdCtrls, Buttons, LCLIntf, ComCtrls, rxctrls,
  turbocommon,
  uthemeselector;


{$i turbocommon.inc}

type

  { TfmAbout }

  TfmAbout = class(TForm)
    bbtnClose: TBitBtn;
    btnCredits: TButton;
    chip1: TLabel;
    chip2: TLabel;
    chip3: TLabel;
    Image2: TImage;
    Label1: TLabel;
    Label10: TLabel;
    Label11: TLabel;
    Label12: TLabel;
    Label13: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    laWebSite: TLabel;
    lbFPCVersion: TLabel;
    lbLazarus: TLabel;
    lbLicense: TLabel;
    lbOSInfo: TLabel;
    lbPgmVersion: TLabel;
    lbPowered: TLabel;
    lbVerBadge: TLabel;
    lbVersionDate: TLabel;
    lbVersionTime: TLabel;
    lbWidgetSet: TLabel;
    Panel1: TPanel;
    pnlInfo: TPanel;
    pnlTitle: TPanel;
    ProgressBar1: TProgressBar;
    SecretPanel1: TSecretPanel;
    procedure bbtnCloseClick(Sender: TObject);
    procedure btnCreditsClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure laWebSiteClick(Sender: TObject);
  private
    { private declarations }
  public
    procedure Init;
    { public declarations }
  end;

var
  fmAbout: TfmAbout;

implementation

{ TfmAbout }

uses Main;

procedure TfmAbout.laWebSiteClick(Sender: TObject);
begin
  OpenURL(laWebSite.Caption);
end;

procedure TfmAbout.btnCreditsClick(Sender: TObject);
begin
  SecretPanel1.Visible := not SecretPanel1.Visible;
  SecretPanel1.Active  := SecretPanel1.Visible;
  if SecretPanel1.Visible then
    SecretPanel1.BringToFront;
end;

procedure TfmAbout.Init;
begin
  lbPgmVersion.Caption  := VERSION;          //from version.inc
  lbVerBadge.Caption    := 'v' + VERSION;
  lbLazarus.Caption     := GetLazarusVersion;
  lbFPCVersion.Caption  := GetFPCVersion;
  lbOSInfo.Caption      := GetOSInfo;
  lbWidgetSet.Caption   := GetLCLWidgetSet;
  lbVersionDate.Caption := GetProgramBuildDate;
  lbVersionTime.Caption := GetProgramBuildTime;
end;

procedure TfmAbout.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  SecretPanel1.Visible := False;
  SecretPanel1.Active  := False;
end;

procedure TfmAbout.FormCreate(Sender: TObject);
begin
  Init;
end;

procedure TfmAbout.FormShow(Sender: TObject);
begin
  SecretPanel1.Visible := False;
  SecretPanel1.Active  := False;
  // On the startup splash lpr hides bbtnClose; hide Credits there too,
  // so the splash shows no buttons and the About dialog shows both.
  btnCredits.Visible   := bbtnClose.Visible;
end;

procedure TfmAbout.bbtnCloseClick(Sender: TObject);
begin
  Close;
end;

initialization
  {$I about.lrs}

end.
