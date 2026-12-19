program NotificationTests;
{$APPTYPE CONSOLE}
{$R+}
{$Q+}
uses System.Classes, System.SysUtils, Vcl.Forms, Vcl.StdCtrls, Data.DB,
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Intf,
  DesignIntf, MyLangsRT, uDataManipulation, uMyLangsDesignSync;
type
  TDesigner = class(TInterfacedObject, IDesigner)
    RootComponent: TComponent;
    Calls: Integer;
    RootBlocked: Boolean;
    procedure Modified;
    function GetRoot: TComponent;
  end;
procedure TDesigner.Modified;
begin
  Inc(Calls);
  if Calls > 20 then raise Exception.Create('Recursive notification loop');
  RegisteredNotification.ItemsModified(Self);
end;
function TDesigner.GetRoot: TComponent;
begin
  if RootBlocked then raise EAccessViolation.Create('Root accessed during designer callback');
  Result := RootComponent;
end;
procedure Check(Value: Boolean; const Msg: string);
begin if not Value then raise Exception.Create(Msg); end;
procedure Run;
var Root, Loaded: TForm; Button: TButton; Lang: TMyLangs;
  D: TDesigner; Designer: IDesigner; Table: TFDMemTable;
  Helper: TDataManipulation; Stream: TMemoryStream; I: Integer;
begin
  Root := TForm.CreateNew(nil);
  try
    Root.Name := 'OwnerForm';
    Button := TButton.Create(Root);
    Button.Parent := Root;
    Button.Name := 'Button1';
    Lang := TMyLangs.Create(Root);
    Lang.Name := 'MyLangs1';
    Lang.Languages.Add('English');
    Lang.Languages.Add('French');
    Lang.CompressedData := 'Property^@~DefaultValue^@~English^@~French' + sLineBreak +
      'Button1.Caption^@~Original^@~Save^@~Sauver' + sLineBreak +
      'Button1.Hint^@~Hint^@~Save hint^@~Aide';
    Helper := TDataManipulation.Create;
    Table := TFDMemTable.Create(nil);
    try
      Table.FieldDefs.Add('rID', ftInteger);
      Table.FieldDefs.Add('Active', ftInteger);
      Table.FieldDefs.Add('Property', ftWideString, 300);
      Table.FieldDefs.Add('DefaultValue', ftWideString, 300);
      Table.FieldDefs.Add('PropName', ftWideString, 100);
      Table.FieldDefs.Add('PropType', ftWideString, 100);
      Table.FieldDefs.Add('PropTypeKind', ftWideString, 100);
      Table.FieldDefs.Add('English', ftWideString, 100);
      Table.FieldDefs.Add('French', ftWideString, 100);
      Table.CreateDataSet;
      Table.AppendRecord([1, 1, 'Button1.Caption', 'Original', 'Caption', 'TCaption', 'tkUString', 'Save', 'Sauver']);
      Table.AppendRecord([2, 0, 'Button1.Hint', 'Hint', 'Hint', 'string', 'tkUString', 'Save hint', 'Aide']);
      Lang.MemTableData := Helper.MemTableToStr(Table);
      D := TDesigner.Create;
      Designer := D;
      D.RootComponent := Root;
      Check(RegisteredNotification <> nil, 'Observer was not registered');
      RegisteredNotification.DesignerOpened(Designer, False);
      FlushMyLangsDesignNotifications;
      Button.Name := 'btnSave';
      D.RootBlocked := True;
      RegisteredNotification.ItemsModified(Designer);
      D.RootBlocked := False;
      FlushMyLangsDesignNotifications;
      Check(Pos('btnSave.Caption', Lang.CompressedData) > 0, 'Runtime path not updated');
      Check(Pos('Button1.', Lang.CompressedData) = 0, 'Old runtime path remained');
      Check(Lang.ChangeLanguage('French'), 'French application failed');
      Check(Button.Caption = 'Sauver', 'Translation did not reach renamed control');
      Helper.StrToMemTable(Lang.MemTableData, Table);
      Check(Table.Locate('Property', 'btnSave.Hint', []), 'Inactive editable row lost');
      Check(Table.FieldByName('Active').AsInteger = 0, 'Active changed');
      Check(Table.FieldByName('English').AsString = 'Save hint', 'English lost');
      Check(Table.FieldByName('French').AsString = 'Aide', 'French lost');
      I := D.Calls;
      RegisteredNotification.ItemsModified(Designer);
      FlushMyLangsDesignNotifications;
      Check(D.Calls = I, 'Unchanged notification dirtied form');
      RegisterClass(TForm); RegisterClass(TButton); RegisterClass(TMyLangs);
      Stream := TMemoryStream.Create;
      try
        Button.Name := 'BeforeImmediateSave';
        RegisteredNotification.ItemsModified(Designer);
        // Save before the queued timer runs: the stream hook must synchronize.
        Stream.WriteComponent(Root);
        Stream.Position := 0;
        Loaded := TForm(Stream.ReadComponent(nil));
        try
          Check(Pos('BeforeImmediateSave.Caption', TMyLangs(Loaded.FindComponent('MyLangs1')).CompressedData) > 0, 'Immediate save retained old path');
        finally Loaded.Free; end;
      finally Stream.Free; end;
      Button.Name := 'btnSave';
      RegisteredNotification.ItemsModified(Designer);
      FlushMyLangsDesignNotifications;
      RegisteredNotification.ItemDeleted(Designer, Button);
      Button.Free;
      RegisteredNotification.ItemsModified(Designer);
      FlushMyLangsDesignNotifications;
      Check(Pos('btnSave.', Lang.CompressedData) = 0, 'Deleted runtime rows remained');
      Helper.StrToMemTable(Lang.MemTableData, Table);
      Check(Table.IsEmpty, 'Deleted editable rows remained');
      Button := TButton.Create(Root); Button.Name := 'btnSave';
      RegisteredNotification.ItemInserted(Designer, Button);
      FlushMyLangsDesignNotifications;
      Button.Name := 'AnotherName';
      RegisteredNotification.ItemsModified(Designer);
      FlushMyLangsDesignNotifications;
      Check(Pos('AnotherName.', Lang.CompressedData) = 0, 'Replacement inherited translations');
      RegisteredNotification.ItemsModified(Designer);
      RegisteredNotification.DesignerClosed(Designer, False);
      D.RootBlocked := True;
      FlushMyLangsDesignNotifications; // A closing designer must not remain queued.
      Designer := nil;
    finally Table.Free; Helper.Free; end;
  finally Root.Free; end;
end;
begin
  try
    Application.Initialize; Run;
    Writeln('PASS: No MyLangs window; designer notifications update both payloads,');
    Writeln('two languages, inactive rows, DFM save, deletion/reuse, reentrancy and idempotence.');
  except on E: Exception do begin Writeln(E.ClassName + ': ' + E.Message); Halt(1); end; end;
end.
