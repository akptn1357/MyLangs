program RuntimeTests;

{$APPTYPE CONSOLE}

{$R+}
{$Q+}

uses
  System.SysUtils, System.Classes, System.ZLib,
  Vcl.Forms, Vcl.StdCtrls, Vcl.ComCtrls, MyLangsRT;

type
  TAccessMyLangs = class(TMyLangs);

procedure Check(Condition: Boolean; const Message: string);
begin
  if not Condition then raise Exception.Create(Message);
end;

procedure Run;
var
  Form: TForm;
  Button: TButton;
  Combo: TComboBox;
  Bar: TStatusBar;
  Lang, Restored, Empty: TMyLangs;
  Data: string;
  Stream, Legacy: TMemoryStream;
  Compression: TCompressionStream;
  Encoded, HexBytes: TBytes;
  Hex: string;
  I: Integer;
begin
  Form := TForm.CreateNew(nil);
  try
    Form.Name := 'TestForm';
    Button := TButton.Create(Form);
    Button.Parent := Form;
    Button.Name := 'Button1';
    Combo := TComboBox.Create(Form);
    Combo.Parent := Form;
    Combo.Name := 'Combo1';
    Combo.Items.Add('original');
    Bar := TStatusBar.Create(Form);
    Bar.Parent := Form;
    Bar.Name := 'Bar1';
    Bar.Panels.Add.Text := 'original';
    Lang := TMyLangs.Create(Form);
    Lang.Languages.Add('Turkish');
    Lang.Languages := Lang.Languages;
    Check(Lang.Languages.Count = 1, 'Languages self-assignment lost data');
    Data := 'Property^@~DefaultValue^@~Turkish' + sLineBreak +
      'TestForm.Caption^@~Original form^@~Türkçe başlık' + sLineBreak +
      'TestForm.Button1.Caption^@~Original button^@~Düğme' + sLineBreak +
      'Combo1.Items[0]^@~Original item^@~İstanbul' + sLineBreak +
      'Bar1.Panels[0].Text^@~Original panel^@~Hazır';
    Lang.CompressedData := Data;
    Check(Lang.CompressedData = Data, 'Unicode compression round trip');
    Check(Lang.ChangeLanguage('Turkish'), 'Language application failed');
    Check(Form.Caption = 'Türkçe başlık', 'Owner form root resolution');
    Check(Button.Caption = 'Düğme', 'Nested owned component resolution');
    Check(Combo.Items[0] = 'İstanbul', 'Indexed strings translation');
    Check(Bar.Panels[0].Text = 'Hazır', 'Collection translation');
    Check(not Lang.ChangeLanguage('Missing'), 'Unknown language accepted');
    Check(Button.Caption = 'Düğme', 'Unknown language changed controls');
    Check(Lang.ChangeLanguage('DefaultValue'), 'DefaultValue compatibility');
    Check(Button.Caption = 'Original button', 'Original values not restored');

    Lang.CompressedData := 'header' + sLineBreak +
      'Button1.Caption^@~original^@~must not apply' + sLineBreak + 'short';
    Check(not Lang.ChangeLanguage('Turkish'), 'Malformed row accepted');
    Check(Button.Caption = 'Original button', 'Partial update on malformed rows');

    // The old SmallInt loop overflowed on real tables over 32767 rows.
    with TStringList.Create do
    try
      Add('Property^@~DefaultValue^@~Turkish');
      for I := 1 to 33000 do Add('Button1.Caption^@~original^@~large table');
      Lang.CompressedData := Text;
    finally
      Free;
    end;
    Check(Lang.ChangeLanguage('Turkish'), 'Large translation table failed');
    Check(Button.Caption = 'large table', 'Large table did not finish');

    Lang.CompressedData := Data;
    Stream := TMemoryStream.Create;
    try
      Lang.Name := 'Language1';
      Stream.WriteComponent(Lang);
      Stream.Position := 0;
      Restored := TMyLangs(Stream.ReadComponent(nil));
      try
        Check(Restored.CompressedData = Data, 'DFM binary round trip');
        Check(Restored.Languages.Text = Lang.Languages.Text, 'DFM language list');
      finally
        Restored.Free;
      end;
    finally
      Stream.Free;
    end;

    // Independently reproduce the original double-zlib binary Data format.
    Legacy := TMemoryStream.Create;
    Stream := TMemoryStream.Create;
    try
      Encoded := TEncoding.UTF8.GetBytes(Data);
      Compression := TCompressionStream.Create(clDefault, Stream);
      try
        Compression.WriteBuffer(Encoded[0], Length(Encoded));
      finally
        Compression.Free;
      end;
      SetLength(HexBytes, Stream.Size);
      Stream.Position := 0;
      Stream.ReadBuffer(HexBytes[0], Length(HexBytes));
      SetLength(Hex, Length(HexBytes) * 2);
      BinToHex(@HexBytes[0], PChar(Hex), Length(HexBytes));
      Encoded := TEncoding.UTF8.GetBytes(Hex);
      Compression := TCompressionStream.Create(clDefault, Legacy);
      try
        Compression.WriteBuffer(Encoded[0], Length(Encoded));
      finally
        Compression.Free;
      end;
      Legacy.Position := 0;
      TAccessMyLangs(Lang).ReadData(Legacy);
      Check(Lang.CompressedData = Data, 'Legacy DFM Data compatibility');
      Stream.Clear;
      TAccessMyLangs(Lang).ReadData(Stream);
      Check(Lang.CompressedData = '', 'Empty binary Data');
    finally
      Stream.Free;
      Legacy.Free;
    end;

    Lang.CompressedData := '';
    Check(Lang.CompressedData = '', 'Empty compression round trip');
    Empty := TMyLangs.Create(nil);
    try
      Empty.Languages.Add('Turkish');
      Empty.CompressedData := Data;
      Check(Empty.ChangeLanguage('Turkish'), 'Ownerless component crashed');
    finally
      Empty.Free;
    end;
  finally
    Form.Free;
  end;
end;

begin
  try
    Application.Initialize;
    RegisterClass(TMyLangs);
    Run;
    Writeln('PASS: Unicode, property paths, strings, collections, invalid rows,');
    Writeln('33000 rows, self-assignment, empty data and legacy/DFM round trips.');
  except
    on E: Exception do
    begin
      Writeln(E.ClassName + ': ' + E.Message);
      Halt(1);
    end;
  end;
end.
