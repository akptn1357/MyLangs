program DemoTests;

{$APPTYPE CONSOLE}
{$R+}
{$Q+}

uses
  System.SysUtils, Vcl.Forms, uMain;

var
  I: Integer;
begin
  try
    Application.Initialize;
    Application.CreateForm(TfrmDilDemo, frmDilDemo);
    try
      if (frmDilDemo.MyLangs1.CompressedData = '') or
         (frmDilDemo.MyLangs1.Languages.Count = 0) then
        raise Exception.Create('The original demo DFM data did not load.');
      for I := 0 to frmDilDemo.MyLangs1.Languages.Count - 1 do
        if not frmDilDemo.MyLangs1.ChangeLanguage(frmDilDemo.MyLangs1.Languages[I]) then
          raise Exception.Create('Demo language failed.');
      if not frmDilDemo.MyLangs1.ChangeLanguage('DefaultValue') then
        raise Exception.Create('Demo original values failed.');
      frmDilDemo.ComboBox2.ItemIndex := -1;
      frmDilDemo.ComboBox2Change(nil);
      frmDilDemo.ListBox1.ItemIndex := -1;
      frmDilDemo.ListBox1Click(nil);
    finally
      frmDilDemo.Free;
    end;
    Writeln('PASS: Original demo DFM data, every language and empty selection events.');
  except
    on E: Exception do
    begin
      Writeln(E.ClassName + ': ' + E.Message);
      Halt(1);
    end;
  end;
end.
