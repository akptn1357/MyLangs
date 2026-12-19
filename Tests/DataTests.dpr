program DataTests;

{$APPTYPE CONSOLE}

{$R+}
{$Q+}

uses
  System.Classes, System.SysUtils, System.Variants, Data.DB, Vcl.Forms,
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Intf,
  ToolsAPI, uDataManipulation;

type
  TNoModule = class(TInterfacedObject, IOTAModuleServices)
    function GetCurrentModule: IOTAModule;
  end;

function TNoModule.GetCurrentModule: IOTAModule;
begin
  Result := nil;
end;

procedure Check(Condition: Boolean; const Message: string);
begin
  if not Condition then raise Exception.Create(Message);
end;

procedure Run;
var
  Helper: TDataManipulation;
  Table, ResultTable: TFDMemTable;
  Names: TStringList;
  Data, Renamed, Deleted, Added, UnitName: string;
  I: Integer;
  Failed: Boolean;

  procedure VerifyRows(const Language: string);
  begin
    Check(ResultTable.RecordCount = 2, 'Row count changed');
    ResultTable.First;
    Check(ResultTable.FieldByName('rID').AsInteger = 42, 'First ID changed');
    Check(ResultTable.FieldByName('Property').AsString = 'Button1.Caption', 'Metadata changed');
    Check(ResultTable.FieldByName(Language).AsString = 'Türkçe: İstanbul 日本語', 'Unicode value lost');
    ResultTable.Next;
    Check(ResultTable.FieldByName('rID').AsInteger = 80, 'Second ID changed');
    Check(ResultTable.FieldByName(Language).IsNull, 'NULL changed');
  end;

begin
  Helper := TDataManipulation.Create;
  try
    Table := TFDMemTable.Create(nil);
    try
      ResultTable := TFDMemTable.Create(nil);
      try
        Names := TStringList.Create;
        try
          Table.FieldDefs.Add('rID', ftAutoInc);
          Table.FieldDefs.Add('Active', ftByte);
          Table.FieldDefs.Add('Property', ftWideString, 300);
          Table.FieldDefs.Add('DefaultValue', ftWideString, 300);
          Table.FieldDefs.Add('PropName', ftWideString, 100);
          Table.FieldDefs.Add('PropType', ftWideString, 100);
          Table.FieldDefs.Add('PropTypeKind', ftWideString, 100);
          Table.FieldDefs.Add('Türkçe', ftWideString, 100);
          Table.CreateDataSet;
          TFDAutoIncField(Table.FieldByName('rID')).IdentityInsert := True;
          Table.FieldByName('rID').ReadOnly := False;
          Table.AppendRecord([42, 1, 'Button1.Caption', 'Original', 'Caption',
            'TCaption', 'tkUString', 'Türkçe: İstanbul 日本語']);
          Table.AppendRecord([80, 0, 'Button2.Caption', 'Other', 'Caption',
            'TCaption', 'tkUString', Null]);
          Data := Helper.MemTableToStr(Table);
          Renamed := Helper.ChangeLanguageName('Türkçe', 'select " new name', Data);
          Helper.StrToMemTable(Renamed, ResultTable);
          Check(ResultTable.FindField('Türkçe') = nil, 'Old field still exists');
          VerifyRows('select " new name');

          Added := Helper.AddNewLanguage('English UK', Renamed);
          Helper.StrToMemTable(Added, ResultTable);
          VerifyRows('select " new name');
          Check(ResultTable.FieldByName('English UK').IsNull, 'New field is not NULL');
          Deleted := Helper.DeleteLanguage('English UK', Added);
          Helper.StrToMemTable(Deleted, ResultTable);
          VerifyRows('select " new name');
          Check(ResultTable.FindField('English UK') = nil, 'Delete failed');

          for I := 1 to 300 do Names.Add('Language ' + I.ToString);
          Added := Helper.AddNewLanguage('', Data, Names);
          Helper.StrToMemTable(Added, ResultTable);
          VerifyRows('Türkçe');
          Check(ResultTable.FieldCount = 308, 'Batch over 255 languages failed');
          Names.Clear;
          Added := Helper.AddNewLanguage('', Data, Names);
          Helper.StrToMemTable(Added, ResultTable);
          VerifyRows('Türkçe');
          Check(ResultTable.FieldCount = 8, 'Empty batch changed schema');

          Failed := False;
          try Helper.ChangeLanguageName('Türkçe', 'Property', Data);
          except on E: EArgumentException do Failed := True; end;
          Check(Failed, 'Metadata collision accepted');
          Failed := False;
          try Helper.DeleteLanguage('rID', Data);
          except on E: EArgumentException do Failed := True; end;
          Check(Failed, 'Metadata deletion accepted');
          Failed := False;
          try Helper.AddNewLanguage('Türkçe', Data);
          except on E: EArgumentException do Failed := True; end;
          Check(Failed, 'Duplicate language accepted');
          Failed := False;
          try Helper.HexToBytes('GG');
          except on E: EConvertError do Failed := True; end;
          Check(Failed, 'Invalid hex accepted');
          Check(Helper.BytesToHex(Helper.HexToBytes('0001FEFF')) = '0001FEFF', 'Hex round trip');

          // A failed operation must not poison the helper for the next one.
          Added := Helper.AddNewLanguage('English', Data);
          Helper.StrToMemTable(Added, ResultTable);
          VerifyRows('Türkçe');
          Check(Helper.GetCurrentUnitPath(UnitName) = '', 'Absent IDE service');
          Check(UnitName = '', 'Uninitialized unit name');
          BorlandIDEServices := TNoModule.Create;
          Check(Helper.GetCurrentUnitPath(UnitName) = '', 'Nil current IDE module');
          Check(UnitName = '', 'Nil module unit name');
          BorlandIDEServices := nil;
        finally
          Names.Free;
        end;
      finally
        ResultTable.Free;
      end;
    finally
      Table.Free;
    end;
  finally
    Helper.Free;
  end;
end;

begin
  try
    Application.Initialize;
    Run;
    Writeln('PASS: FireDAC add/rename/delete, Unicode, NULLs, IDs, 300 languages,');
    Writeln('empty batch, invalid names/hex, repeated operations and nil IDE module.');
  except
    on E: Exception do
    begin
      Writeln(E.ClassName + ': ' + E.Message);
      Halt(1);
    end;
  end;
end.
