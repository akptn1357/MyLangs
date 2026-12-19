unit MyLangsRT;

interface

uses
  System.Classes, System.SysUtils, System.RTTI, System.Zlib,
  VCL.Dialogs, VCl.Controls, System.TypInfo, Vcl.Forms,
  System.StrUtils;

{$R TMyLangs.res}
type
  TMyLangs = class;
  TMyLangsPrepareStream = procedure(Lang: TMyLangs);
  TMyLangsBinding = class(TCollectionItem)
  private
    FComponent: TComponent;
    FLastName: string;
    procedure SetComponent(Value: TComponent);
  published
    property Component: TComponent read FComponent write SetComponent;
    property LastName: string read FLastName write FLastName;
  end;

  TMyLangs = class(TComponent)
  private
    FBindings: TOwnedCollection;
    procedure ReadBindings(Reader: TReader);
    procedure WriteBindings(Writer: TWriter);
    procedure ReadTable(Reader: TReader);
    procedure WriteTable(Writer: TWriter);
  private
    FLanguages: TStringList;
    FDefaultLanguage: string;
    FData: string;
    FDelimiter: string;
    FMemTableData: string;
    FChanged: Boolean;
    procedure SetProperty(const PropPath: string; const Value: Variant);
    procedure SetCompressedData(const Value: string);
    function GetCompressedData: string;
    procedure SetLanguages(const Value: TStringList);
    procedure SetDelimiter(const Value: string);
    function GetLanguages: TStringList;
    procedure SetDefaultLanguage(const Value: string);
    function DecompressHexToString(const HexData: string): string;
    function CompressStringToHex(const s: string): string;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property ComponentBindings: TOwnedCollection read FBindings;
    procedure CaptureComponentBindings;
    property CompressedData: string read GetCompressedData write SetCompressedData;
    property MemTableData: string read FMemTableData write FMemTableData;
    property Changed: Boolean read FChanged write FChanged default False;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure DefineProperties(Filer: TFiler); override;
    procedure ReadData(Stream: TStream);
    procedure WriteData(Stream: TStream);
    procedure Loaded; override;
  published
    property Languages: TStringList read GetLanguages write SetLanguages;
    property DefaultLanguage: string read FDefaultLanguage write SetDefaultLanguage;
    property Delimiter: string read FDelimiter write SetDelimiter;
    function ChangeLanguage(NewLanguage: String): Boolean;
    procedure ChangeToDefaultLanguage;
  end;


var
  MyLangsPrepareStream: TMyLangsPrepareStream;

implementation

procedure TMyLangsBinding.SetComponent(Value: TComponent);
var
  Lang: TMyLangs;
begin
  if FComponent = Value then Exit;
  Lang := TMyLangs(TOwnedCollection(Collection).Owner);
  if Assigned(FComponent) then FComponent.RemoveFreeNotification(Lang);
  FComponent := Value;
  if Assigned(FComponent) then FComponent.FreeNotification(Lang);
end;

procedure TMyLangs.ReadBindings(Reader: TReader);
begin
  if Reader.ReadValue <> vaCollection then
    raise EReadError.Create('Invalid MyLangs component bindings.');
  Reader.ReadCollection(FBindings);
end;

procedure TMyLangs.WriteBindings(Writer: TWriter);
begin
  Writer.WriteCollection(FBindings);
end;

procedure TMyLangs.ReadTable(Reader: TReader);
begin
  FMemTableData := Reader.ReadString;
end;

procedure TMyLangs.WriteTable(Writer: TWriter);
begin
  Writer.WriteString(FMemTableData);
end;

procedure TMyLangs.CaptureComponentBindings;
var
  I, J: Integer;
  C: TComponent;
  Binding: TMyLangsBinding;
begin
  // Preserve reference identity. Never rebuild this list by matching names.
  for I := FBindings.Count - 1 downto 0 do
    if TMyLangsBinding(FBindings.Items[I]).Component = nil then
      FBindings.Items[I].Free;
  if not Assigned(Owner) then Exit;
  for I := -1 to Owner.ComponentCount - 1 do
  begin
    if I = -1 then C := Owner else C := Owner.Components[I];
    if (C is TMyLangs) or (C.Name = '') or (csDestroying in C.ComponentState) then Continue;
    Binding := nil;
    for J := 0 to FBindings.Count - 1 do
      if TMyLangsBinding(FBindings.Items[J]).Component = C then
      begin
        Binding := TMyLangsBinding(FBindings.Items[J]);
        Break;
      end;
    if Binding = nil then Binding := TMyLangsBinding(FBindings.Add);
    Binding.Component := C;
    Binding.LastName := C.Name;
  end;
end;

{ TMyLangs}
procedure TMyLangs.ChangeToDefaultLanguage;
begin
if FDefaultLanguage <> '' then
ChangeLanguage(FDefaultLanguage)
else
ShowMessage('The active language hasn''t been set');
end;

procedure TMyLangs.Loaded;

begin
  inherited;
  if  not (csDesigning in ComponentState) then
  if FDefaultLanguage <> '' then ChangeLanguage(FDefaultLanguage);
end;

procedure TMyLangs.SetDelimiter(const Value: string);
begin
  if FDelimiter <> Value then
  begin
    FDelimiter := Value;
  end;
end;

function TMyLangs.ChangeLanguage(NewLanguage: string): Boolean;
var
  SL: TStringList;
  LangIndex, I: Integer;
  Parts: TArray<string>;
begin
  Result := False;
  if (FData = '') or (FDelimiter = '') then Exit;
  LangIndex := FLanguages.IndexOf(NewLanguage);
  // The demo and existing applications use this name to restore originals.
  if (LangIndex < 0) and not SameText(NewLanguage, 'DefaultValue') then Exit;

  SL := TStringList.Create;
  try
    SL.Text := DecompressHexToString(FData);
    if SL.Count = 0 then Exit;
    // Validate the whole table before changing any component.
    for I := 1 to SL.Count - 1 do
    begin
      Parts := SL[I].Split([FDelimiter], TStringSplitOptions.None);
      if (Length(Parts) <= LangIndex + 2) or (Parts[0] = '') then Exit;
    end;
    for I := 1 to SL.Count - 1 do
    begin
      Parts := SL[I].Split([FDelimiter], TStringSplitOptions.None);
      if Parts[LangIndex + 2] <> '' then
        SetProperty(Parts[0], Parts[LangIndex + 2]);
    end;
    Result := True;
  finally
    SL.Free;
  end;
end;

constructor TMyLangs.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FBindings := TOwnedCollection.Create(Self, TMyLangsBinding);

  if not Assigned(FLanguages) then
  begin
    FLanguages := TStringList.Create;
  end;

  FDefaultLanguage := '';
  FData := '';
  FDelimiter := '^@~';

end;

destructor TMyLangs.Destroy;
begin

  if (csDesigning in ComponentState) then
  begin
  //..
  end;
  FreeAndNil(FBindings);
  FLanguages.Free;
  inherited Destroy;

end;


procedure TMyLangs.Notification(AComponent: TComponent;
  Operation: TOperation);
var
  I: Integer;
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and Assigned(FBindings) then
    for I := 0 to FBindings.Count - 1 do
      if TMyLangsBinding(FBindings.Items[I]).FComponent = AComponent then
        TMyLangsBinding(FBindings.Items[I]).FComponent := nil;
end;

procedure TMyLangs.SetLanguages(const Value: TStringList);
var
  I: Integer;
begin
  if not Assigned(Value) or (Value = FLanguages) then Exit;

  if not Assigned(FLanguages) then
    FLanguages := TStringList.Create;

  FLanguages.Clear;
  for I := 0 to Value.Count - 1 do
    FLanguages.Add(Trim(Value[I]));
end;


function TMyLangs.GetLanguages: TStringList;
begin
  Result := FLanguages;
end;


procedure TMyLangs.SetDefaultLanguage(const Value: string);
begin
  if (FLanguages.IndexOf(Value) <> -1) Or (Value = '') then
  begin
    FDefaultLanguage := Value;
  end
  else if Value <> '' then
  begin
    raise Exception.CreateFmt(
    'Language "%s" is not defined in the list.', [Value]);
  end;
end;



procedure TMyLangs.DefineProperties(Filer: TFiler);
begin
  inherited;
  if (Filer is TWriter) and Assigned(MyLangsPrepareStream) then
    MyLangsPrepareStream(Self);
  Filer.DefineProperty('ComponentBindings', ReadBindings, WriteBindings, FBindings.Count > 0);
  Filer.DefineProperty('TranslationTable', ReadTable, WriteTable, FMemTableData <> '');
  Filer.DefineBinaryProperty('Data', ReadData, WriteData, FData <> '');
end;


procedure TMyLangs.ReadData(Stream: TStream);
var
  L: Integer;
  Bytes: TBytes;
  HexStr: string;
begin
  if Stream.Size - Stream.Position > MaxInt then
    raise EReadError.Create('Translation data is too large.');
  L := Stream.Size - Stream.Position;
  if L <= 0 then
  begin
    FData := '';
    Exit;
  end;
  SetLength(Bytes, L);
  Stream.ReadBuffer(Bytes[0], L);

  SetLength(HexStr, L * 2);
  BinToHex(@Bytes[0], PChar(HexStr), L);

  FData := DecompressHexToString(HexStr);
end;


procedure TMyLangs.WriteData(Stream: TStream);
var
  HexStr: string;
  L, I: Integer;
  Bytes: TBytes;
begin

  HexStr := CompressStringToHex(FData);
  L := Length(HexStr) div 2;
  SetLength(Bytes, L);
  for I := 0 to L - 1 do
    Bytes[I] := StrToInt('$' + Copy(HexStr, I * 2 + 1, 2));

  if L > 0 then
    Stream.WriteBuffer(Bytes[0], L);
end;



function TMyLangs.CompressStringToHex(const s: string): string;
var
  InStream, OutStream: TMemoryStream;
  CompressionStream: TCompressionStream;
  InputBytes, CompressedBytes: TBytes;
  HexStr: string;
begin
  InStream := TMemoryStream.Create;
  OutStream := TMemoryStream.Create;
  try

    InputBytes := TEncoding.UTF8.GetBytes(s);
    if Length(InputBytes) > 0 then
      InStream.WriteBuffer(InputBytes[0], Length(InputBytes));
    InStream.Position := 0;

    CompressionStream := TCompressionStream.Create(clDefault, OutStream);
    try
      if InStream.Size > 0 then
        CompressionStream.CopyFrom(InStream, InStream.Size);
    finally
      CompressionStream.Free;
    end;

    OutStream.Position := 0;
    SetLength(CompressedBytes, OutStream.Size);
    OutStream.ReadBuffer(CompressedBytes[0], OutStream.Size);

    SetLength(HexStr, Length(CompressedBytes) * 2);
    if Length(CompressedBytes) > 0 then
      BinToHex(@CompressedBytes[0], PChar(HexStr), Length(CompressedBytes));
    Result := HexStr;
  finally
    InStream.Free;
    OutStream.Free;
  end;
end;



function TMyLangs.DecompressHexToString(const HexData: string): string;
var
  i, ByteCount: Integer;
  Bytes: TBytes;
  InputStream, OutputStream: TMemoryStream;
  DecompressionStream: TDecompressionStream;
  Buffer: array[0..4095] of Byte;
  Count: Integer;
  DecompressedStr: string;
  StringStream: TStringStream;
begin

  if HexData = '' then Exit('');
  if Odd(Length(HexData)) then
    raise EConvertError.Create('Invalid hexadecimal translation data.');
  ByteCount := Length(HexData) div 2;
  SetLength(Bytes, ByteCount);
  for i := 0 to ByteCount - 1 do
    Bytes[i] := StrToInt('$' + Copy(HexData, i * 2 + 1, 2));


  InputStream := TMemoryStream.Create;
  OutputStream := TMemoryStream.Create;
  try
    InputStream.WriteBuffer(Bytes[0], ByteCount);
    InputStream.Position := 0;


    DecompressionStream := TDecompressionStream.Create(InputStream);
    try

      repeat
        Count := DecompressionStream.Read(Buffer, SizeOf(Buffer));
        if Count > 0 then
          OutputStream.WriteBuffer(Buffer, Count);
      until Count = 0;
    finally
      DecompressionStream.Free;
    end;


    OutputStream.Position := 0;
    StringStream := TStringStream.Create('', TEncoding.UTF8);
    try
      StringStream.CopyFrom(OutputStream, OutputStream.Size);
      DecompressedStr := StringStream.DataString;
    finally
      StringStream.Free;
    end;

    Result := DecompressedStr;

  finally
    InputStream.Free;
    OutputStream.Free;
  end;
end;


procedure TMyLangs.SetProperty(
  const PropPath: string; const Value: Variant);
var
  Context: TRttiContext;
  CurrentObj: TObject;
  RootObj: TObject;
  InstanceType: TRttiType;
  Prop: TRttiProperty;
  PropName: string;
  SubPath: string;
  BracketPos1, BracketPos2: Integer;
  Index: Integer;
begin
  Context := TRttiContext.Create;
  RootObj := nil;
  try

    PropName := Copy(PropPath, 1, Pos('.', PropPath + '.') - 1);
    SubPath := Copy(PropPath, Pos('.', PropPath + '.') + 1,
    Length(PropPath));

    CurrentObj := nil;
    if Assigned(Owner) then
    begin
      if SameText(Owner.Name, PropName) then CurrentObj := Owner
      else CurrentObj := Owner.FindComponent(PropName);
    end;
    if not Assigned(CurrentObj) then
      CurrentObj := Application.FindComponent(PropName);
    if not Assigned(CurrentObj) then Exit;

    RootObj := CurrentObj;


    while SubPath <> '' do
    begin

      if Pos('.', SubPath) > 0 then
      begin
        PropName := Copy(SubPath, 1, Pos('.', SubPath) - 1);
        SubPath := Copy(SubPath, Pos('.', SubPath) + 1, Length(SubPath));
      end
      else
      begin
        PropName := SubPath;
        SubPath := '';
      end;


      // A component name may be followed by another owned component.
      if (CurrentObj is TComponent) and (SubPath <> '') and
         Assigned(TComponent(CurrentObj).FindComponent(PropName)) then
      begin
        CurrentObj := TComponent(CurrentObj).FindComponent(PropName);
        Continue;
      end;

      BracketPos1 := Pos('[', PropName);
      BracketPos2 := Pos(']', PropName);

      if (BracketPos1 > 0) and (BracketPos2 > BracketPos1) then
      begin
        if (BracketPos2 <> Length(PropName)) or
           not TryStrToInt(Copy(PropName, BracketPos1 + 1,
             BracketPos2 - BracketPos1 - 1), Index) then
          raise EConvertError.CreateFmt('Invalid indexed property: %s', [PropName]);
        PropName := Copy(PropName, 1, BracketPos1 - 1);

        InstanceType := Context.GetType(CurrentObj.ClassType);
        Prop := InstanceType.GetProperty(PropName);

        if not Assigned(Prop) then
          raise Exception.CreateFmt('Property not found: %s', [PropName]);

        if Prop.PropertyType.TypeKind = tkClass then
        begin
        CurrentObj := Prop.GetValue(CurrentObj).AsObject;
        if not Assigned(CurrentObj) then
          raise Exception.CreateFmt('Sub-object is nil: %s', [PropName]);

        if CurrentObj is TCollection then
        begin
          if (Index < 0) or (Index >= TCollection(CurrentObj).Count) then
            raise Exception.CreateFmt('Index %d is out of bounds.', [Index]);

          CurrentObj := (CurrentObj as TCollection).Items[Index];
        end

        else if CurrentObj is TStrings then
        begin
          if (Index < 0) or (Index >= TStrings(CurrentObj).Count) then
            raise
            Exception.CreateFmt('Index %d is out of bounds.', [Index]);


          TStrings(CurrentObj)[Index] := Value;
          Exit;
        end
        else
        raise Exception.CreateFmt(
        'Unexpected object type: %s. '+
        'Only TCollection and TStrings are supported.',
        [CurrentObj.ClassName]);
        end;
      end
      else
      begin

        InstanceType := Context.GetType(CurrentObj.ClassType);
        Prop := InstanceType.GetProperty(PropName);

        if not Assigned(Prop) then
          raise Exception.CreateFmt('Property not found: %s', [PropName]);


        if SubPath = '' then
        begin
          if Prop.IsWritable then
          begin
            if Prop.PropertyType.TypeKind in [tkString, tkLString, tkWString, tkUString] then
              SetStrProp(CurrentObj, PropName, string(Value))
            else
              Prop.SetValue(CurrentObj, TValue.From<Variant>(Value));
            Exit;
          end
          else
            raise Exception.CreateFmt('Property is read-only: %s', [PropName]);
        end;


        if Prop.PropertyType.TypeKind = tkClass then
        begin
          CurrentObj := Prop.GetValue(CurrentObj).AsObject;

          if not Assigned(CurrentObj) then
            raise Exception.CreateFmt('Sub-object is nil: %s', [PropName]);
        end
        else
          raise Exception.CreateFmt('Property is not an object: %s', [PropName]);
      end;
    end;
  finally
    if RootObj is TWinControl then
      TWinControl(RootObj).Invalidate;
    Context.Free;
  end;
end;


procedure TMyLangs.SetCompressedData(const Value: string);
begin
  FData := CompressStringToHex(Value);
end;

function TMyLangs.GetCompressedData: string;
begin
  if FData <> '' then
    Result := DecompressHexToString(FData)
  else
    Result := '';
end;



end.

