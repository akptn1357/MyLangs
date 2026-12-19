program Demo;

uses
  Vcl.Forms,
  uMain in 'uMain.pas' {frmDilDemo};

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TfrmDilDemo, frmDilDemo);
  Application.Run;
end.
