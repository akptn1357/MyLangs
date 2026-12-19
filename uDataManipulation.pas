unit uDataManipulation;

interface
uses
  System.Classes, System.SysUtils, System.RTTI,System.ZLib,
  System.TypInfo, System.Generics.Collections,
  ToolsAPI,
  VCl.GraphUtil, Vcl.Forms, Vcl.Controls, Vcl.StdCtrls,
  Vcl.Dialogs,  Vcl.DBGrids,
  Vcl.ExtCtrls, Vcl.ComCtrls, Vcl.Graphics, Vcl.Buttons,

  FireDAC.Stan.Intf, FireDAC.Stan.Option,
  FireDAC.Stan.Param, FireDAC.Stan.Error, FireDAC.DatS,
  FireDAC.Phys.Intf, FireDAC.Stan.Def,FireDAC.DApt.Intf,
  FireDAC.Stan.StorageBin, FireDAC.Stan.StorageJSON, FireDAC.UI.Intf,
  FireDAC.Stan.Pool, FireDAC.Stan.Async, FireDAC.Phys,
  FireDAC.Phys.SQLite, FireDAC.Phys.SQLiteDef,
  FireDAC.Stan.ExprFuncs,FireDAC.Phys.SQLiteWrapper.Stat,
  FireDAC.VCLUI.Wait, FireDAC.DApt, Data.DB,
  FireDAC.Comp.Client, FireDAC.Phys.SQLiteVDataSet,
  FireDAC.Comp.DataSet;

type
  TDataManipulation = class
    public
    constructor Create;
    destructor Destroy; override;
    function ChangeLanguageName(OldName, NewName, MemStr: string): string;
    function DeleteLanguage(FieldName, MemStr: string): string;
    function HexToBytes(const HexStr: string): TBytes;
    function BytesToHex(const Buffer: TBytes): string;
    function AddNewLanguage(NewField: string; MemStr: string;
                            SL: TstringList = nil): string;
    function MemTableToStr(Memtable: TFDMemTable): string;
    procedure StrToMemTable(Str: string; Memtable: TFDMemTable);
    function GetCurrentUnitPath(out UnitName: String): String;
  end;


procedure ValidateMyLangsTable(Table: TDataSet);
procedure ValidateLanguageName(const Name: string);


implementation


procedure ValidateLanguageName(const Name: string);
var
  C: Char;
begin
  if Trim(Name) = '' then raise EArgumentException.Create('A language name is required.');
  for C in Name do
    if (Ord(C) < 32) or (C = '"') or (C = ':') then
      raise EArgumentException.Create('Language names cannot contain control characters, double quotes or colons.');
  if SameText(Name, 'rID') or SameText(Name, 'Active') or SameText(Name, 'Property') or
     SameText(Name, 'DefaultValue') or SameText(Name, 'PropName') or
     SameText(Name, 'PropType') or SameText(Name, 'PropTypeKind') then
    raise EArgumentException.Create('This name is reserved for MyLangs metadata.');
end;

procedure ValidateMyLangsTable(Table: TDataSet);
const
  Names: array[0..6] of string = ('rID', 'Active', 'Property', 'DefaultValue',
    'PropName', 'PropType', 'PropTypeKind');
var
  I: Integer;
begin
  if not Assigned(Table) or not Table.Active or (Table.FieldCount < Length(Names)) then
    raise EArgumentException.Create('Invalid MyLangs table.');
  for I := 0 to High(Names) do
    if not SameText(Table.Fields[I].FieldName, Names[I]) then
      raise EArgumentException.CreateFmt('Invalid MyLangs metadata field: %s.', [Names[I]]);
  for I := 7 to Table.FieldCount - 1 do ValidateLanguageName(Table.Fields[I].FieldName);
end;


constructor TDataManipulation.Create;
begin
  inherited Create;
end;

destructor TDataManipulation.Destroy;
begin
  inherited Destroy;
end;

function TDataManipulation.GetCurrentUnitPath(out UnitName: String): String;
var
  ModuleServices: IOTAModuleServices;
  Module: IOTAModule;
  SourceEditor: IOTASourceEditor;
  idx: integer;

begin
  Result := '';
  UnitName := '';
  SourceEditor := nil;

  if System.SysUtils.Supports(BorlandIDEServices, IOTAModuleServices,
    ModuleServices) then
  begin
    Module := ModuleServices.CurrentModule;
    if System.Assigned(Module) then
    begin
      UnitName := Module.FileName;
      idx := Module.GetModuleFileCount - 1;


      while (idx >= 0) and not
      System.SysUtils.Supports(Module.GetModuleFileEditor(idx),
      IOTASourceEditor, SourceEditor) do
        System.Dec(idx);


      if idx >= 0 then
        Result := ExtractFilePath(SourceEditor.FileName);
    end;

  end;

end;



// Work on independent datasets. An open LocalSQL query must never read from
// the same table whose structure or records are being replaced.
function TransformLanguages(Helper: TDataManipulation;
  const MemStr, OldName, NewName: string; DeleteField: Boolean;
  NewFields: TStrings): string;
var
  Source, Dest: TFDMemTable;
  I, ChangedIndex: Integer;
  FieldName, SourceName: string;
  Field: TField;
begin
  Source := TFDMemTable.Create(nil);
  try
    Dest := TFDMemTable.Create(nil);
    try
      Helper.StrToMemTable(MemStr, Source);
      Source.FieldDefs.Update;
      Dest.FieldDefs.Assign(Source.FieldDefs);
      ChangedIndex := -1;
      if OldName <> '' then
      begin
        ChangedIndex := Source.FieldByName(OldName).Index;
        if ChangedIndex < 7 then
          raise EArgumentException.Create('A metadata field cannot be changed.');
        if DeleteField then Dest.FieldDefs.Delete(ChangedIndex)
        else
        begin
          if (Trim(NewName) = '') or
             ((Dest.FieldDefs.IndexOf(NewName) >= 0) and
              (Dest.FieldDefs.IndexOf(NewName) <> ChangedIndex)) then
            raise EArgumentException.Create('The language name is empty or already exists.');
          Dest.FieldDefs[ChangedIndex].Name := NewName;
        end;
      end;
      if Assigned(NewFields) then
        for I := 0 to NewFields.Count - 1 do
        begin
          FieldName := Trim(NewFields[I]);
          if (FieldName = '') or (Dest.FieldDefs.IndexOf(FieldName) >= 0) then
            raise EArgumentException.Create('The language name is empty or already exists.');
          Dest.FieldDefs.Add(FieldName, ftWideString, 100);
        end;
      Dest.CreateDataSet;
      for Field in Dest.Fields do
      begin
        Field.ReadOnly := False;
        if Field is TFDAutoIncField then
          TFDAutoIncField(Field).IdentityInsert := True;
      end;
      Source.First;
      while not Source.Eof do
      begin
        Dest.Append;
        for Field in Dest.Fields do
        begin
          SourceName := Field.FieldName;
          if (ChangedIndex >= 0) and not DeleteField and
             SameText(SourceName, NewName) then SourceName := OldName;
          if Assigned(Source.FindField(SourceName)) then
            Field.Value := Source.FieldByName(SourceName).Value;
        end;
        Dest.Post;
        Source.Next;
      end;
      // Explicit identity insertion is only needed while copying existing IDs.
      for Field in Dest.Fields do
        if Field is TFDAutoIncField then
          TFDAutoIncField(Field).IdentityInsert := False;
      Result := Helper.MemTableToStr(Dest);
    finally
      Dest.Free;
    end;
  finally
    Source.Free;
  end;
end;

function TDataManipulation.ChangeLanguageName(
  OldName, NewName, MemStr: string): string;
begin
  if OldName = '' then raise EArgumentException.Create('A language name is required.');
  Result := TransformLanguages(Self, MemStr, OldName, Trim(NewName), False, nil);
end;

function TDataManipulation.DeleteLanguage(FieldName, MemStr: string): string;
begin
  if FieldName = '' then raise EArgumentException.Create('A language name is required.');
  Result := TransformLanguages(Self, MemStr, FieldName, '', True, nil);
end;

function TDataManipulation.HexToBytes(const HexStr: string): TBytes;
var
  Len: Integer;
begin
  Len := Length(HexStr);


  if (Len = 0) or (Len mod 2 <> 0) then
    raise Exception.Create(
    'Invalid string length, it must be even number');


  SetLength(Result, Len div 2);


  if HexToBin(PChar(HexStr), @Result[0], Len div 2) <> Len div 2 then
    raise EConvertError.Create('Invalid hexadecimal data.');
end;


function TDataManipulation.BytesToHex(const Buffer: TBytes): string;
begin
  if Length(Buffer) = 0 then Exit('');

  SetLength(Result, Length(Buffer) * 2);
  BinToHex(@Buffer[0], PChar(Result), Length(Buffer));
end;



function TDataManipulation.MemTableToStr(Memtable: TFDMemTable): string;
var
  Stream: TStringStream;
begin
  Stream := TStringStream.Create('', TEncoding.UTF8);
  try
    Memtable.SaveToStream(Stream, sfJSON);
    Result := Stream.DataString;
  finally
    Stream.Free;
  end;
end;

procedure TDataManipulation.StrToMemTable(Str: string; Memtable: TFDMemTable);
var
  Stream: TStringStream;
begin
  Stream := TStringStream.Create(Str, TEncoding.UTF8);
  try
    Memtable.LoadFromStream(Stream, sfJSON);
  finally
    Stream.Free;
  end;
end;

function TDataManipulation.AddNewLanguage(NewField: string; MemStr: string;
  SL: TStringList = nil): string;
var
  Fields: TStringList;
begin
  if Assigned(SL) then
    Exit(TransformLanguages(Self, MemStr, '', '', False, SL));
  Fields := TStringList.Create;
  try
    Fields.Add(NewField);
    Result := TransformLanguages(Self, MemStr, '', '', False, Fields);
  finally
    Fields.Free;
  end;
end;


end.
