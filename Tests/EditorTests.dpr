program EditorTests;

{$APPTYPE CONSOLE}
{$R+}
{$Q+}

uses
  System.Classes, System.SysUtils, System.IOUtils, Data.DB, ToolsAPI,
  Vcl.Forms, Vcl.StdCtrls, Vcl.ComCtrls,
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Intf,
  MyLangsRT, uSettings, uLanguages, DesignIntf, uMyLangsDesignSync;

type
  TReentrantDesigner = class(TInterfacedObject, IDesigner)
    RootComponent: TComponent;
    RootBlocked: Boolean;
    procedure Modified;
    function GetRoot: TComponent;
  end;
  TSourceEditor = class(TInterfacedObject, IOTAEditor, IOTASourceEditor)
    function GetFileName: string;
  end;
  TModule = class(TInterfacedObject, IOTAModule)
    function GetFileName: string;
    function GetModuleFileCount: Integer;
    function GetModuleFileEditor(Index: Integer): IOTAEditor;
  end;
  TModuleServices = class(TInterfacedObject, IOTAModuleServices)
    function GetCurrentModule: IOTAModule;
  end;

procedure TReentrantDesigner.Modified;
begin
  RegisteredNotification.ItemsModified(Self);
  // Model IDE message pumping while the editor is rebuilding its datasets.
  FlushMyLangsDesignNotifications;
end;
function TReentrantDesigner.GetRoot: TComponent;
begin
  if RootBlocked then raise EAccessViolation.Create('Designer reentered during editor initialization');
  Result := RootComponent;
end;

function TSourceEditor.GetFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'TestOwner.pas';
end;

function TModule.GetFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'TestOwner.pas';
end;

function TModule.GetModuleFileCount: Integer;
begin
  Result := 1;
end;

function TModule.GetModuleFileEditor(Index: Integer): IOTAEditor;
begin
  Result := TSourceEditor.Create;
end;

function TModuleServices.GetCurrentModule: IOTAModule;
begin
  Result := TModule.Create;
end;

procedure Check(Condition: Boolean; const Message: string);
begin
  if not Condition then raise Exception.Create(Message);
end;

procedure MakeUniquelyOwnedLargeTable(Lang: TMyLangs);
var
  Data: string;
begin
  // Leave the component as the sole owner; a const argument is only borrowed.
  Data := StringOfChar(' ', 4 * 1024 * 1024) + Lang.MemTableData;
  Lang.MemTableData := Data;
end;

procedure Run;
var
  Owner: TForm;
  Button: TButton;
  Memo: TMemo;
  Bar: TStatusBar;
  Lang, OtherLang: TMyLangs;
  Editor, OtherEditor: TfrmSettings;
  LanguagesEditor: TfrmLanguages;
  Names: TStringList;
  SavedData, OutputFile, CSVData: string;
  SavedTable: TFDMemTable;
  Failed: Boolean;
  Stream: TMemoryStream;
  LoadedOwner: TForm;
  LoadedLang: TMyLangs;
  LoadedEditor: TfrmSettings;
  NewButton: TButton;
  OtherButton: TComponent;
  Reentrant: TReentrantDesigner;
  Designer: IDesigner;
  Node: TTreeNode;
  QueryFieldCount: Integer;
  QuerySQL: string;
  ActiveFieldBeforeExport: TField;
  SourcePathBeforeExport: string;
  ExportPass: Integer;
begin
  Owner := TForm.CreateNew(nil);
  try
    Owner.Name := 'TestOwner';
    Owner.Caption := 'Original form';
    Button := TButton.Create(Owner);
    Button.Parent := Owner;
    Button.Name := 'Button1';
    Button.Caption := 'Original button';
    Memo := TMemo.Create(Owner);
    Memo.Parent := Owner;
    Memo.Name := 'Memo1';
    Memo.Lines.Add('Original line');
    Bar := TStatusBar.Create(Owner);
    Bar.Parent := Owner;
    Bar.Name := 'Bar1';
    Bar.Panels.Add.Text := 'Original panel';
    Lang := TMyLangs.Create(Owner);
    Lang.Name := 'Language1';
    Lang.Languages.Add('English UK');
    Reentrant := TReentrantDesigner.Create;
    Reentrant.RootComponent := Owner;
    Designer := Reentrant;
    Editor := TfrmSettings.Create(nil, Lang, Designer);
    try
      Writeln('Editor: scan');
      Reentrant.RootBlocked := True;
      Editor.FormShow(nil);
      Reentrant.RootBlocked := False;
      FlushMyLangsDesignNotifications;
      Check(Editor.tvCompCategories.Items.Count > 2, 'Navigation tree missing after opening');
      Editor.tvCompCategories.FullExpand;
      Editor.tvCompCategories.Selected := Editor.tvCompCategories.Items[0].GetFirstChild;
      Editor.tvCompCategoriesClick(nil);
      Node := Editor.tvCompCategories.Items.GetFirstNode;
      while Assigned(Node) and (Node.Text <> 'ALL COMPONENTS') do Node := Node.GetNextSibling;
      Check(Assigned(Node), 'Component category missing');
      Node.Expand(False);
      Editor.tvCompCategories.Selected := Node.GetFirstChild;
      Editor.tvCompCategoriesClick(nil);
      Check(Editor.trvCompProps.Items.Count > 0, 'Component property tree did not populate');
      Check(Editor.memTblLang.Locate('Property', 'Button1.Caption', []), 'Button missing');
      Check(Editor.memTblLang.FieldByName('DefaultValue').AsString = 'Original button', 'Original value');
      Check(Editor.memTblLang.Locate('Property', 'Memo1.Lines[0]', []), 'Memo lines missing');
      Check(Editor.memTblLang.Locate('Property', 'Bar1.Panels[0].Text', []), 'Collection missing');

      Check(Editor.qryLang.Locate('Property', 'Button1.Caption', []), 'Editable row missing');
      Writeln('Editor: edit');
      Editor.qryLang.Edit;
      Editor.qryLang.FieldByName('English UK').AsString := 'Translated button';
      Editor.qryLang.Post;
      Button.Caption := 'Updated "original"';
      Writeln('Editor: reload');
      MakeUniquelyOwnedLargeTable(Lang);
      Check(StringRefCount(Lang.MemTableData) = 1, 'Lifetime regression requires a uniquely owned input');
      Editor.ReloadAllComponentsProperties;
      Check(Editor.grdCompProps.DataSource = Editor.dsComps, 'Reload left grid disconnected');
      Check(Editor.dsComps.DataSet = Editor.qryLang, 'Reload left grid bound to the wrong dataset');
      Check(Editor.qryLang.Active and not Editor.qryLang.IsEmpty, 'Reload left grid without rows');
      Check(Editor.grdCompProps.Columns.Count = Editor.qryLang.FieldCount, 'Grid columns missing after reload');
      Check(Editor.memTblLang.Locate('Property', 'Button1.Caption', []), 'Reload lost button');
      Check(Editor.memTblLang.FieldByName('DefaultValue').AsString = 'Updated "original"', 'Default not refreshed');
      Check(Editor.memTblLang.FieldByName('English UK').AsString = 'Translated button', 'Reload lost translation');
      Check(not Editor.memTblControl.ControlsDisabled, 'Controls remained disabled');

      OtherLang := TMyLangs.Create(Owner);
      OtherLang.Name := 'Language2';
      Writeln('Editor: second editor');
      OtherEditor := TfrmSettings.Create(nil, OtherLang, nil);
      try
        OtherEditor.FormShow(nil);
      finally
        OtherEditor.Free;
      end;
      // Destroying another editor must not free this editor's helper/path.
      Editor.ReloadAllComponentsProperties;
      Writeln('Editor: export');
      Editor.Position := poDesigned;
      Editor.SetBounds(-10000, -10000, 735, 462);
      Editor.Show;
      Application.ProcessMessages;
      QueryFieldCount := Editor.qryLang.FieldCount;
      QuerySQL := Editor.qryLang.SQL.Text;
      ActiveFieldBeforeExport := Editor.qryLang.FieldByName('Active');
      SourcePathBeforeExport := Editor.memTblLang.FieldByName('Property').AsString;
      Editor.ExportMemTableToStringList(Editor.memTblLang);
      Check(Editor.qryLang.FieldCount = QueryFieldCount, 'Export changed the grid query field count');
      Check(Editor.qryLang.SQL.Text = QuerySQL, 'Export changed the grid query SQL');
      Check(Editor.qryLang.FieldByName('Active') = ActiveFieldBeforeExport, 'Export replaced live grid fields');
      Check(Editor.memTblLang.FieldByName('Property').AsString = SourcePathBeforeExport, 'Export moved source cursor');
      for ExportPass := 1 to 5 do
      begin
        Editor.ExportMemTableToStringList(Editor.memTblLang);
        Editor.grdCompProps.Repaint;
        Application.ProcessMessages;
        Check(Editor.qryLang.FieldByName('Active') = ActiveFieldBeforeExport, 'Paint/export replaced grid fields');
      end;
      Editor.Hide;
      Check(Lang.ChangeLanguage('English UK'), 'Exported data could not be applied');
      Check(Button.Caption = 'Translated button', 'Export lost translation');
      Check(Pos('Memo1.Lines[0]', Lang.CompressedData) > 0, 'Lines missing from export');

      // Inactive and empty-original rows must remain in the editable MYL file.
      Editor.qryLang.Open('SELECT * FROM memTblLang');
      Check(Editor.qryLang.FieldByName('Property').ReadOnly, 'Reopened query permits metadata edits');
      Check(not Editor.qryLang.FieldByName('English UK').ReadOnly, 'Translation became read-only');
      Check(Editor.qryLang.Locate('Property', 'Bar1.Panels[0].Text', []), 'Panel row');
      Editor.qryLang.Edit;
      Editor.qryLang.FieldByName('Active').AsInteger := 0;
      Editor.qryLang.Post;
      OutputFile := ExtractFilePath(ParamStr(0)) + Owner.UnitName + '_' + Lang.Name + '.MYL';
      TFile.WriteAllText(OutputFile, 'test placeholder');
      BorlandIDEServices := TModuleServices.Create;
      try
        Editor.btnSaveClick(nil);
      finally
        BorlandIDEServices := nil;
      end;
      Check(not Editor.qryLang.ControlsDisabled, 'Save left controls disabled');
      SavedTable := TFDMemTable.Create(nil);
      try
        SavedTable.LoadFromFile(OutputFile, sfJSON);
        Check(SavedTable.RecordCount = Editor.memTblLang.RecordCount, 'Save filtered out rows');
        Check(SavedTable.Locate('Property', 'Bar1.Panels[0].Text', []), 'Inactive row missing');
        Check(SavedTable.FieldByName('Active').AsInteger = 0, 'Inactive flag changed');
        Check(SavedTable.Locate('Property', 'Button1.Hint', []), 'Empty original row missing');
      finally
        SavedTable.Free;
      end;
      CSVData := TFile.ReadAllText(ChangeFileExt(OutputFile, '.CSV'));
      Check(Pos('Updated ""original""', CSVData) > 0, 'CSV quotes not escaped');

      Editor.qryLang.Open('SELECT * FROM memTblLang');
      Editor.qryLang.Locate('Property', 'Button1.Caption', []);
      Editor.qryLang.Edit;
      Editor.qryLang.FieldByName('English UK').AsString := 'ambiguous^@~value';
      Editor.qryLang.Post;
      SavedData := Lang.CompressedData;
      Failed := False;
      try Editor.ExportMemTableToStringList(Editor.memTblLang);
      except on E: EConvertError do Failed := True; end;
      Check(Failed, 'Ambiguous delimiter accepted');
      Check(Lang.CompressedData = SavedData, 'Failed export changed runtime Data');
      Check(not Editor.memTblLang.ControlsDisabled, 'Failed export left controls disabled');
      Check(Editor.qryLang.FindField('Active') <> nil, 'Failed export removed grid fields');
      Editor.qryLang.Open('SELECT * FROM memTblLang');
      Editor.qryLang.Locate('Property', 'Button1.Caption', []);
      Editor.qryLang.Edit;
      Editor.qryLang.FieldByName('English UK').AsString := 'Translated button';
      Editor.qryLang.Post;

      LanguagesEditor := TfrmLanguages.Create(nil, Lang, nil);
      try
        Names := TStringList.Create;
        try
          Names.Add('English');
          LanguagesEditor.AddBatchLangs(Names);
          Check(Lang.Languages.IndexOf('English') >= 0, 'New language missing');
          SavedData := Lang.MemTableData;
          try
            LanguagesEditor.AddBatchLangs(Names);
            raise Exception.Create('Duplicate language accepted');
          except
            on E: EArgumentException do ;
          end;
          Check(Lang.Languages.Count = 2, 'Failed operation changed language list');
          Check(Lang.MemTableData = SavedData, 'Failed operation changed table');
          LanguagesEditor.DeleteLanguage('', -1); // No modal dialog for invalid selection.
        finally
          Names.Free;
        end;
      finally
        LanguagesEditor.Free;
      end;

      // Rename scenarios start from a newly opened editor, as in normal use.
      Editor.Free;
      Editor := nil;
      Editor := TfrmSettings.Create(nil, Lang, nil);
      Editor.FormShow(nil);
      Editor.qryLang.Locate('Property', 'Button1.Caption', []);
      Editor.qryLang.Edit;
      Editor.qryLang.FieldByName('English UK').AsString := 'Keep first language';
      Editor.qryLang.FieldByName('English').AsString := 'Keep second language';
      Editor.qryLang.FieldByName('Active').AsInteger := 0;
      Editor.qryLang.Post;
      Editor.qryLang.Locate('Property', 'Bar1.Panels[0].Text', []);
      Editor.qryLang.Edit;
      Editor.qryLang.FieldByName('English UK').AsString := 'Translated panel';
      Editor.qryLang.FieldByName('English').AsString := 'Second panel';
      Editor.qryLang.FieldByName('Active').AsInteger := 1;
      Editor.qryLang.Post;
      Button.Name := 'btnSave';
      Bar.Name := 'RenamedBar';
      Owner.Name := 'RenamedForm';
      NewButton := TButton.Create(Owner);
      NewButton.Parent := Owner;
      NewButton.Name := 'Button1';
      NewButton.Caption := 'New object with old name';

      // Save BEFORE opening the editor again: reference fixups must survive DFM.
      RegisterClass(TForm);
      RegisterClass(TButton);
      RegisterClass(TMemo);
      RegisterClass(TStatusBar);
      RegisterClass(TMyLangs);
      Stream := TMemoryStream.Create;
      try
        Stream.WriteComponent(Owner);
        Stream.Position := 0;
        LoadedOwner := TForm(Stream.ReadComponent(nil));
        try
          LoadedLang := TMyLangs(LoadedOwner.FindComponent('Language1'));
          Check(Assigned(LoadedLang), 'DFM lost language component');
          Check(LoadedLang.MemTableData <> '', 'DFM lost editable translation table');
          LoadedEditor := TfrmSettings.Create(nil, LoadedLang, nil);
          try
            LoadedEditor.FormShow(nil);
            Check(LoadedEditor.memTblLang.Locate('Property', 'btnSave.Caption', []), 'Rename path missing after DFM');
            Check(LoadedEditor.memTblLang.FieldByName('English UK').AsString = 'Keep first language', 'First language lost on rename');
            Check(LoadedEditor.memTblLang.FieldByName('English').AsString = 'Keep second language', 'Second language lost on rename');
            Check(LoadedEditor.memTblLang.FieldByName('Active').AsInteger = 0, 'Rename lost Active');
            Check(LoadedEditor.memTblLang.Locate('Property', 'Button1.Caption', []), 'New object not found');
            Check(LoadedEditor.memTblLang.FieldByName('English UK').IsNull, 'Reused old name inherited translations');
            Check(LoadedEditor.memTblLang.Locate('Property', 'RenamedForm.Caption', []), 'Owner rename lost root');
            Check(LoadedEditor.memTblLang.Locate('Property', 'RenamedBar.Panels[0].Text', []), 'Collection rename missing');
            Check(LoadedEditor.memTblLang.FieldByName('English UK').AsString = 'Translated panel', 'Collection translation lost');
            Check(LoadedEditor.memTblLang.FieldByName('English').AsString = 'Second panel', 'Second collection translation lost');
            Check(Pos('RenamedBar.Panels[0].Text', LoadedLang.CompressedData) > 0, 'Runtime path was not updated');
            OtherButton := LoadedOwner.FindComponent('Button1');
            LoadedOwner.FindComponent('btnSave').Name := 'TemporaryName';
            OtherButton.Name := 'btnSave';
            LoadedOwner.FindComponent('TemporaryName').Name := 'Button1';
            LoadedEditor.ReloadAllComponentsProperties;
            LoadedEditor.memTblLang.Locate('Property', 'Button1.Caption', []);
            Check(LoadedEditor.memTblLang.FieldByName('English').AsString = 'Keep second language', 'Name swap lost identity');
            LoadedOwner.FindComponent('Button1').Name := 'TemporaryName';
            OtherButton.Name := 'Button1';
            LoadedOwner.FindComponent('TemporaryName').Name := 'btnSave';
            LoadedEditor.ReloadAllComponentsProperties;
            LoadedOwner.FindComponent('btnSave').Free;
            NewButton := TButton.Create(LoadedOwner);
            NewButton.Parent := LoadedOwner;
            NewButton.Name := 'btnSave';
            NewButton.Caption := 'Replacement';
            LoadedEditor.ReloadAllComponentsProperties;
            Check(LoadedEditor.memTblLang.Locate('Property', 'btnSave.Caption', []), 'Replacement missing');
            Check(LoadedEditor.memTblLang.FieldByName('English UK').IsNull, 'Deleted object translations assigned to replacement');
            NewButton.Free;
            LoadedEditor.ReloadAllComponentsProperties;
            Check(not LoadedEditor.memTblLang.Locate('Property', 'btnSave.Caption', []), 'Deleted object remained in list');
          finally
            LoadedEditor.Free;
          end;
        finally
          LoadedOwner.Free;
        end;
      finally
        Stream.Free;
      end;
    finally
      Editor.Free;
    end;
  finally
    RegisteredNotification.DesignerClosed(Designer, False);
    Designer := nil;
    Owner.Free;
  end;
end;

begin
  try
    Application.Initialize;
    Run;
    Writeln('PASS: Real editor forms, property scan, reload preserving translations,');
    Writeln('Lines/collections, spaced names, full MYL save, CSV and failed changes.');
    Writeln('PASS: Persistent rename identity, both languages, owner/collection paths,');
    Writeln('DFM reload, name reuse, swaps, delete/recreate and runtime synchronization.');
  except
    on E: Exception do
    begin
      Writeln(E.ClassName + ': ' + E.Message);
      Halt(1);
    end;
  end;
end.
