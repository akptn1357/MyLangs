unit uSettings;

interface

uses
  Winapi.Windows, Winapi.Messages, System.RTTI,
  System.IOUtils,
  System.Classes, System.SysUtils, System.ZLib,
  System.TypInfo, System.Generics.Collections,
  System.ImageList, System.UITypes, StrUtils,
  ToolsAPI, DesignIntf,

  VCl.GraphUtil, Vcl.Clipbrd, Vcl.ImgList,
  Vcl.Forms, Vcl.Controls, Vcl.StdCtrls, Vcl.Dialogs,
  Vcl.ExtCtrls, Vcl.ComCtrls, Vcl.Graphics,
  Vcl.Buttons, Vcl.DBCtrls, Vcl.Grids, Vcl.DBGrids,
  FireDAC.Stan.Intf, FireDAC.Stan.Option,
  FireDAC.Stan.Param, FireDAC.Stan.Error, FireDAC.DatS,
  FireDAC.Phys.Intf, FireDAC.Stan.Def,
  FireDAC.DApt.Intf, FireDAC.Stan.StorageBin, FireDAC.UI.Intf,
  FireDAC.Stan.Pool, FireDAC.Stan.Async, FireDAC.Phys,
  FireDAC.Phys.SQLite, FireDAC.Phys.SQLiteDef,
  FireDAC.Stan.ExprFuncs,FireDAC.Phys.SQLiteWrapper.Stat,
  FireDAC.VCLUI.Wait, FireDAC.DApt, Data.DB,
  FireDAC.Comp.Client, FireDAC.Phys.SQLiteVDataSet,
  FireDAC.Comp.DataSet, MyLangsRT, udataManipulation;

type  {Winapi.Messages}
  TDBGrid = class(Vcl.DBGrids.TDBGrid)
  private
    procedure WmVScroll(var Message: TWMVScroll); message WM_VSCROLL;
    procedure WmHScroll(var Message: TWMHScroll); message WM_HSCROLL;
  protected
    procedure WndProc(var Message: TMessage); override;
  end;


type
  TfrmSettings = class(TForm)
    tvCompCategories: TTreeView;
    Panel1: TPanel;
    btnReadMYLFile: TButton;
    btnSave: TButton;
    btnLanguages: TButton;
    trvCompProps: TTreeView;
    memTblLang: TFDMemTable;
    memTblControl: TFDMemTable;
    conLang: TFDConnection;
    qryLang: TFDQuery;
    locSQL: TFDLocalSQL;
    dsComps: TDataSource;
    btnSetValues: TButton;
    PhysSQLiteDrv: TFDPhysSQLiteDriverLink;
    pnlGrid: TPanel;
    DBNavigator1: TDBNavigator;

    grdCompProps: TDBGrid;
    ImageList: TImageList;
    ImageList1: TImageList;

    procedure btnSaveClick(Sender: TObject);
    procedure btnLanguagesClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure AddNewField(NewField: string);
    procedure FormShow(Sender: TObject);
    procedure ReloadAllComponentsProperties;
    procedure GetComponentsDatasFirstTime;
    procedure LoadFromFile;
    procedure ListComponents;
    procedure HideColumns;

    procedure AllPropertiesToMemTable(
              AComponent: TObject; AStringList: TStringList;
              AVisited: TList<TObject>; MaxDepth: Integer = 5;
              CurrentDepth: Integer = 0; AParentName: string = '');
    procedure PropertiesToTreeView(
              AComponent: TObject; ATreeView: TTreeView;
              AVisited: TList<TObject>; MaxDepth: Integer = 5;
              CurrentDepth: Integer = 0;
              AParentNode: TTreeNode = nil);
    procedure tvCompCategoriesCustomDrawItem(Sender: TCustomTreeView;
      Node: TTreeNode; State: TCustomDrawState; var DefaultValueDraw: Boolean);
    procedure tvCompCategoriesClick(Sender: TObject);
    procedure GetComponentAllDetails(AComponent: TComponent);
    procedure QueryAComponentsDetails(AProperty: string);
    procedure ListLanguages;
    procedure grdCompPropsTitleClick(Column: TColumn);
    procedure btnSetValuesClick(Sender: TObject);
    procedure DeleteFieldAndRefresh(MemTable: TFDMemTable;
              const FieldName: string);
    procedure DeleteColumnFromDBGrid(DBGrid: TDBGrid;
              const ColumnName: string);
    procedure ChangeColumnNameofDBGrid(DBGrid: TDBGrid;
              const ColumnName, NewColumnName: string);
    procedure FormDestroy(Sender: TObject);
    procedure memTblLangNewRecord(DataSet: TDataSet);
    procedure grdCompPropsDrawColumnCell(Sender: TObject; const Rect: TRect;
              DataCol: Integer; Column: TColumn; State: TGridDrawState);
    procedure btnReadMYLFileClick(Sender: TObject);
    procedure grdCompPropsCellClick(Column: TColumn);
    procedure ChangeColumnName(OldName, NewName: string);
    procedure  ExportMemTableToStringList(
              AMemTable: TDataSet);
    function  CompressStringListToHex(const SL: TStringList): string;
    procedure qryLangAfterDelete(DataSet: TDataSet);
    procedure qryLangAfterPost(DataSet: TDataSet);
    procedure qryLangAfterOpen(DataSet: TDataSet);
    procedure memTblLangAfterOpen(DataSet: TDataSet);
    procedure tvCompCategoriesMouseDown(Sender: TObject; Button: TMouseButton;
              Shift: TShiftState; X, Y: Integer);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);


  private
    FComponent: TMyLangs;
    FDesigner: IDesigner;
    DataManip: TDataManipulation;
    F, UN: string;
    FUpdating: Boolean;
    FStage: string;
    procedure RebuildProperties(const PreviousData: string; RestoreDefaults: Boolean = False);

  public
    property Designer: IDesigner read FDesigner write FDesigner;

    procedure NotifyChange;
    constructor Create(AOwner: TComponent; AComponent: TMyLangs;
    ADesigner: IDesigner); reintroduce;

  end;

  function String2Hex(const Buffer: AnsiString): string;
  function Hex2String(const Buffer: string): AnsiString;

  function HexToBytes(const HexStr: string): TBytes;
  function BytesToHex(const Buffer: TBytes): string;

  procedure PasteClipboardToGrid(AGrid: TDBGrid; AMemTable: TFDQuery);
  procedure SaveDBGridToCSV(DBGrid: TDBGrid; const FileName: string);

  function GetCurrentUnitPath(out UnitName: String): String;
  function GetCurrentUnitPath2: String;

  procedure UpdateFieldsFromControl(
  SourceTable, TargetTable: TFDMemTable; StartIndex: Integer);
var
  x: integer;
  frmSettings: TfrmSettings;
implementation

{$R *.dfm}


uses
  uLanguages, uTDBGrid_Helper, uMyLangsDesignSync;


procedure TfrmSettings.NotifyChange;
begin
  if Assigned(FDesigner) then
  FDesigner.Modified;
end;

{ TfrmSettings }

procedure TDBGrid.WndProc(var Message: TMessage);
begin
  inherited WndProc(Message);
end;

procedure TDBGrid.WmVScroll(var Message: TWMVScroll);
begin
  if Message.ScrollCode = SB_THUMBTRACK then
     Message.ScrollCode := SB_THUMBPOSITION;
  inherited;
end;

procedure TDBGrid.WmHScroll(var Message: TWMHScroll);
begin
  if Message.ScrollCode = SB_THUMBTRACK then
     Message.ScrollCode := SB_THUMBPOSITION;
  inherited;
end;



procedure DFMToQryLang(const DfmString: string; MemTable: TFDMemTable);
var
  MemStream: TMemoryStream;
  DecompressedStream: TMemoryStream;
  DecompressionStream: TDecompressionStream;
  Bytes: TBytes;
begin


  Bytes := HexToBytes(DfmString);


  MemStream := TMemoryStream.Create;
  DecompressedStream := TMemoryStream.Create;

  try

    MemStream.WriteBuffer(Bytes[0], Length(Bytes));
    MemStream.Position := 0;


    DecompressionStream := TDecompressionStream.Create(MemStream);
    try
      DecompressedStream.CopyFrom(
      DecompressionStream, DecompressionStream.Size);
    finally
      DecompressionStream.Free;
    end;


    DecompressedStream.Position := 0;

    MemTable.LoadFromStream(DecompressedStream, sfJSon);

  finally
    MemStream.Free;
    DecompressedStream.Free;
  end;
end;

procedure SaveDBGridToCSV(
          DBGrid: TDBGrid; const FileName: string);
var
  SL: TStringList;
  i: Integer;
  sLine: string;
  DS: TDataSet;
  Field: TField;
  Bookmark: TBookmark;
begin
  if not Assigned(DBGrid) or not Assigned(DBGrid.DataSource) or
     not Assigned(DBGrid.DataSource.DataSet) then Exit;
  DS := DBGrid.DataSource.DataSet;
  if not DS.Active then Exit;
  Bookmark := DS.GetBookmark;
  SL := TStringList.Create;
  try
    DS := DBGrid.DataSource.DataSet;
    DS.DisableControls;
    try
      // Başlık satırı
      sLine := '';
      for i := 0 to DS.FieldCount - 1 do
      begin
        Field := DS.Fields[i];
        sLine := sLine + '"' + StringReplace(Field.DisplayLabel, '"', '""', [rfReplaceAll]) + '"';
        if i < DS.FieldCount - 1 then
          sLine := sLine + ';';
      end;
      SL.Add(sLine);

      // Veri satırları
      DS.First;
      while not DS.Eof do
      begin
        sLine := '';
        for i := 0 to DS.FieldCount - 1 do
        begin
          Field := DS.Fields[i];
          sLine := sLine + '"' + StringReplace(Field.AsString, '"', '""', [rfReplaceAll]) + '"';
          if i < DS.FieldCount - 1 then
            sLine := sLine + ';';
        end;
        SL.Add(sLine);
        DS.Next;
      end;

      // UTF-8 olarak kaydet
      SL.SaveToFile(FileName, TEncoding.UTF8);
    finally
      try
        if DS.Active and DS.BookmarkValid(Bookmark) then DS.GotoBookmark(Bookmark);
      finally
        DS.EnableControls;
      end;
    end;
  finally
    DS.FreeBookmark(Bookmark);
    SL.Free;
  end;
end;

procedure TfrmSettings.ExportMemTableToStringList(AMemTable: TDataSet);
var
  SL: TStringList;
  Fields: TArray<TField>;
  ActiveField: TField;
  Bookmark: TBookmark;
  I: Integer;
  RowData, Cell, Separator: string;
begin
  FStage := 'Export: validate source fields';
  if not Assigned(AMemTable) or not AMemTable.Active then
    raise EArgumentException.Create('The translation table is not active.');
  Separator := FComponent.Delimiter;
  if Separator = '' then raise EArgumentException.Create('The delimiter cannot be empty.');
  AMemTable.CheckBrowseMode;
  SetLength(Fields, FComponent.Languages.Count + 2);
  Fields[0] := AMemTable.FieldByName('Property');
  Fields[1] := AMemTable.FieldByName('DefaultValue');
  for I := 0 to FComponent.Languages.Count - 1 do
    Fields[I + 2] := AMemTable.FieldByName(FComponent.Languages[I]);
  ActiveField := AMemTable.FieldByName('Active');

  // Never close/reopen the query bound to the grid or replace its TField objects.
  SL := TStringList.Create;
  try
    RowData := '';
    for I := 0 to High(Fields) do
    begin
      if I > 0 then RowData := RowData + Separator;
      RowData := RowData + Fields[I].FieldName;
    end;
    SL.Add(RowData);
    AMemTable.DisableControls;
    try
      Bookmark := AMemTable.GetBookmark;
      try
        AMemTable.First;
        while not AMemTable.Eof do
        begin
          if not ActiveField.IsNull and (ActiveField.AsInteger = 1) then
          begin
            FStage := 'Export row: ' + Fields[0].AsString;
            RowData := '';
            for I := 0 to High(Fields) do
            begin
              Cell := Fields[I].AsString;
              if (Pos(Separator, Cell) > 0) or (Pos(#13, Cell) > 0) or (Pos(#10, Cell) > 0) then
                raise EConvertError.CreateFmt('Property %s contains a line break or the translation delimiter.',
                  [Fields[0].AsString]);
              if I > 0 then RowData := RowData + Separator;
              RowData := RowData + Cell;
            end;
            SL.Add(RowData);
          end;
          AMemTable.Next;
        end;
      finally
        try
          if AMemTable.Active and AMemTable.BookmarkValid(Bookmark) then
            AMemTable.GotoBookmark(Bookmark);
        finally
          AMemTable.FreeBookmark(Bookmark);
        end;
      end;
    finally
      AMemTable.EnableControls;
    end;
    FStage := 'Export: compress validated runtime table';
    FComponent.CompressedData := SL.Text;
  finally
    SL.Free;
  end;
end;

procedure TfrmSettings.LoadFromFile;
var
  Source: TFDMemTable;
  Names: TStringList;
  I: Integer;
begin
  if not FileExists(F) then Exit;
  Source := TFDMemTable.Create(nil);
  try
    Source.LoadFromFile(F, sfJSON);
    ValidateMyLangsTable(Source);
    Names := TStringList.Create;
    try
      for I := 7 to Source.FieldCount - 1 do Names.Add(Source.Fields[I].FieldName);
      FComponent.Languages.Assign(Names);
      if Names.IndexOf(FComponent.DefaultLanguage) < 0 then FComponent.DefaultLanguage := '';
      FComponent.MemTableData := DataManip.MemTableToStr(Source);
    finally
      Names.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TfrmSettings.GetComponentsDatasFirstTime;
begin
  RebuildProperties('');
end;

procedure TfrmSettings.FormDestroy(Sender: TObject);
begin
if Assigned(DataManip) then FreeAndNil(DataManip);
end;

constructor TfrmSettings.Create(AOwner: TComponent;
            AComponent: TMyLangs; ADesigner: IDesigner);
begin

  inherited Create(AOwner);

  FComponent := AComponent;
  FDesigner := ADesigner;

  if Assigned(FComponent) and Assigned(FComponent.Owner) then
  begin
  F := GetCurrentUnitPath(UN);
  if F <> '' then F := F +
    FComponent.Owner.UnitName + '_' + FComponent.Name + '.MYL';

  end
  else
  raise Exception.Create('FComponent or its Owner is not assigned!');


  if (FComponent.MemTableData = '') and FileExists(F) then
  LoadFromFile;
end;


procedure TfrmSettings.FormCloseQuery(Sender: TObject;
var CanClose: Boolean);
begin
if Assigned(FComponent) and FComponent.Changed then
 if MessageDlg(
 'If you don''t save your changes, your data may be lost. ' +
 #13#10 +  'And may crash your app at Runtime!!!' +
 #13#10 + 'DO YOU STILL WANT TO EXIT WITHOUT SAVING?',
 mtConfirmation, [mbYes, mbNo], 0) = mrNo then
 CanClose:= False;
end;

procedure TfrmSettings.FormCreate(Sender: TObject);
begin
if not Assigned(DataManip) then
DataManip := TDataManipulation.Create;
//if  FComponent.MemTableData <> '' then Exit;

end;

procedure TfrmSettings.FormShow(Sender: TObject);
begin
   ListComponents;
   if FComponent.MemTableData = '' then
   GetComponentsDatasFirstTime
   else
   ReloadAllComponentsProperties;
end;




procedure TfrmSettings.ReloadAllComponentsProperties;
begin
  RebuildProperties(FComponent.MemTableData);
end;

procedure TfrmSettings.RebuildProperties(const PreviousData: string;
  RestoreDefaults: Boolean);
var
  Snapshot: TFDMemTable;
  PropertiesList: TStringList;
  Visited: TList<TObject>;
  I, FirstField: Integer;
  Field: TField;
  Binding: TMyLangsBinding;
  OldPath, NewPath, Head, Tail, OldRoot: string;
  J, DotPos: Integer;
  RemoveRow, TrackingChanged: Boolean;
  PreviousSnapshot: string;
begin
  // PreviousData can borrow FComponent.MemTableData. Retain an owned snapshot
  // before replacing that property; never compare the borrowed string afterward.
  PreviousSnapshot := Copy(PreviousData, 1, Length(PreviousData));
  TrackingChanged := FComponent.ComponentBindings.Count = 0;
  BeginMyLangsEditorUpdate;
  FUpdating := True;
  try
    try
    FStage := 'Prepare datasets';
    qryLang.Close;
    qryLang.Disconnect;
    locSQL.Active := False;
    grdCompProps.DataSource := nil;
    grdCompProps.Columns.Clear;
    if PreviousSnapshot <> '' then
    begin
      DataManip.StrToMemTable(PreviousSnapshot, memTblControl);
      ValidateMyLangsTable(memTblControl);
      OldRoot := FComponent.Owner.Name;
      for J := 0 to FComponent.ComponentBindings.Count - 1 do
      begin
        Binding := TMyLangsBinding(FComponent.ComponentBindings.Items[J]);
        if Binding.Component = FComponent.Owner then OldRoot := Binding.LastName;
        if (Binding.Component = nil) or (Binding.LastName <> Binding.Component.Name) then
          TrackingChanged := True;
      end;
      memTblControl.First;
      while not memTblControl.Eof do
      begin
        OldPath := memTblControl.FieldByName('Property').AsString;
        NewPath := OldPath;
        RemoveRow := False;
        // Simultaneous prefix substitution supports name swaps without chaining.
        for J := 0 to FComponent.ComponentBindings.Count - 1 do
        begin
          Binding := TMyLangsBinding(FComponent.ComponentBindings.Items[J]);
          Head := Binding.LastName + '.';
          if (Binding.LastName <> '') and SameText(Copy(OldPath, 1, Length(Head)), Head) then
          begin
            if Binding.Component = nil then RemoveRow := True
            else NewPath := Binding.Component.Name + Copy(OldPath, Length(Head), MaxInt);
            Break;
          end;
        end;
        // Also support legacy paths qualified by the owner form name.
        Head := OldRoot + '.';
        if SameText(Copy(OldPath, 1, Length(Head)), Head) then
        begin
          Tail := Copy(OldPath, Length(Head) + 1, MaxInt);
          DotPos := Pos('.', Tail);
          if DotPos > 0 then
            for J := 0 to FComponent.ComponentBindings.Count - 1 do
            begin
              Binding := TMyLangsBinding(FComponent.ComponentBindings.Items[J]);
              if (Binding.Component <> FComponent.Owner) and
                 SameText(Copy(Tail, 1, DotPos - 1), Binding.LastName) then
              begin
                if Binding.Component = nil then RemoveRow := True
                else Tail := Binding.Component.Name + Copy(Tail, DotPos, MaxInt);
                Break;
              end;
            end;
          NewPath := FComponent.Owner.Name + '.' + Tail;
        end;
        if RemoveRow then memTblControl.Delete
        else
        begin
          if NewPath <> OldPath then
          begin
            memTblControl.Edit;
            memTblControl.FieldByName('Property').AsString := NewPath;
            memTblControl.Post;
          end;
          memTblControl.Next;
        end;
      end;
    end
    else memTblControl.Close;

    memTblLang.Close;
    memTblLang.Fields.Clear;
    memTblLang.FieldDefs.Clear;
    memTblLang.FieldDefs.Add('rID', ftAutoInc);
    memTblLang.FieldDefs.Add('Active', ftByte);
    memTblLang.FieldDefs.Add('Property', ftWideString, 300);
    memTblLang.FieldDefs.Add('DefaultValue', ftWideString, 300);
    memTblLang.FieldDefs.Add('PropName', ftWideString, 100);
    memTblLang.FieldDefs.Add('PropType', ftWideString, 100);
    memTblLang.FieldDefs.Add('PropTypeKind', ftWideString, 100);
    for I := 0 to FComponent.Languages.Count - 1 do
      memTblLang.FieldDefs.Add(FComponent.Languages[I], ftWideString, 100);
    memTblLang.CreateDataSet;

    FStage := 'Scan component properties';
    PropertiesList := TStringList.Create;
    try
      Visited := TList<TObject>.Create;
      try
        AllPropertiesToMemTable(FComponent.Owner, PropertiesList, Visited);
        for I := 0 to FComponent.Owner.ComponentCount - 1 do
          AllPropertiesToMemTable(FComponent.Owner.Components[I], PropertiesList, Visited);
      finally
        Visited.Free;
      end;
    finally
      PropertiesList.Free;
    end;

    FStage := 'Query scanned properties';
    conLang.Connected := True;
    locSQL.Connection := conLang;
    locSQL.DataSets.Clear;
    locSQL.DataSets.Add(memTblLang);
    locSQL.Active := True;
    qryLang.ExecSQL('DELETE FROM memTblLang WHERE rID NOT IN ' +
      '(SELECT MIN(rID) FROM memTblLang GROUP BY Property)');
    qryLang.Open('SELECT * FROM memTblLang ORDER BY rID');
    Snapshot := TFDMemTable.Create(nil);
    try
      // Fetch every row before replacing the table behind LocalSQL.
      Snapshot.CopyDataSet(qryLang, [coStructure, coRestart, coAppend]);
      qryLang.Close;
      locSQL.Active := False;
      memTblLang.CopyDataSet(Snapshot, [coStructure, coRestart, coAppend]);
    finally
      Snapshot.Free;
    end;

    FStage := 'Restore translations';
    if memTblControl.Active then
    begin
      memTblControl.DisableControls;
      try
        memTblControl.First;
        while not memTblControl.Eof do
        begin
          if memTblLang.Locate('Property', memTblControl.FieldByName('Property').Value, []) then
          begin
            memTblLang.Edit;
            try
              memTblLang.FieldByName('Active').Value := memTblControl.FieldByName('Active').Value;
              if RestoreDefaults then FirstField := 3 else FirstField := 7;
              for I := FirstField to memTblControl.FieldCount - 1 do
              begin
                Field := memTblLang.FindField(memTblControl.Fields[I].FieldName);
                if Assigned(Field) then Field.Value := memTblControl.Fields[I].Value;
              end;
              memTblLang.Post;
            except
              memTblLang.Cancel;
              raise;
            end;
          end;
          memTblControl.Next;
        end;
      finally
        memTblControl.EnableControls;
      end;
    end;
    locSQL.Active := True;
    qryLang.Open('SELECT * FROM memTblLang ORDER BY rID');
    dsComps.DataSet := qryLang;
    for I := 0 to 6 do qryLang.Fields[I].ReadOnly := True;
    // Active is an editable selection flag, not a translation string.
    qryLang.FieldByName('Active').ReadOnly := False;
    FComponent.MemTableData := DataManip.MemTableToStr(memTblLang);
    FComponent.CaptureComponentBindings;
    // Synchronize the runtime payload too; saving the form must not retain old paths.
    FStage := 'Export translations';
    ExportMemTableToStringList(memTblLang);
    FStage := 'Compare previous and refreshed tables';
    if TrackingChanged or (PreviousSnapshot <> FComponent.MemTableData) then
    begin
      FComponent.Changed := True;
      NotifyChange;
    end;
    FStage := 'Initialize navigation';
    grdCompProps.DataSource := dsComps;
    HideColumns;
    grdCompProps.ReSizeAllColumnsToFit;
    ListComponents;
    except
      on E: Exception do
      begin
        try
          TFile.AppendAllText(TPath.Combine(TPath.GetTempPath, 'MyLangs-Editor-error.log'),
            DateTimeToStr(Now) + ' | ' + FStage + ' | ' + E.ClassName + ': ' + E.Message + sLineBreak);
        except
          // Preserve the original exception if diagnostic output is unavailable.
        end;
        raise;
      end;
    end;
  finally
    FUpdating := False;
    EndMyLangsEditorUpdate;
  end;
end;

procedure UpdateFieldsFromControl(SourceTable, TargetTable: TFDMemTable;
                                  StartIndex: Integer);
var
  i: Integer;
begin

  TargetTable.Edit;
  try
    for i := StartIndex to SourceTable.FieldCount - 1 do
    begin

      TargetTable.FieldByName(SourceTable.Fields[i].FieldName).Value :=
        SourceTable.Fields[i].Value;


      TargetTable.Fields[1].Value := SourceTable.Fields[1].Value;
    end;
    TargetTable.Post;
  except
    TargetTable.Cancel;
    raise;
  end;
end;

procedure TfrmSettings.ListComponents;
var
  Node: TTreeNode;

begin

  tvCompCategories.Items.BeginUpdate;
  try
  tvCompCategories.Items.Clear;

  Node := tvCompCategories.Items.Add(nil, 'GENERAL PROPERTIES');
  tvCompCategories.Items.AddChild(Node, 'Caption');
  tvCompCategories.Items.AddChild(Node, 'Hint');
  tvCompCategories.Items.AddChild(Node, 'Items');
  tvCompCategories.Items.AddChild(Node, 'Lines');
  tvCompCategories.Items.AddChild(Node, 'Text');
  tvCompCategories.Items.AddChild(Node, 'Others');


  Node := tvCompCategories.Items.Add(nil, 'ALL COMPONENTS');
  for var i := 0 to FComponent.Owner.ComponentCount -1 do
  begin
    tvCompCategories.Items.AddChild(Node,
    FComponent.Owner.Components[i].Name);
  end;

  tvCompCategories.Items[0].Expand(True);
  tvCompCategories.TopItem := tvCompCategories.Items[0];
  finally
    tvCompCategories.Items.EndUpdate;
  end;
end;


procedure TfrmSettings.btnSaveClick(Sender: TObject);
var
F, UnitName: string;
SQLString: string;

begin


    if FComponent.Delimiter = '' then
    if MessageDlg('The "Delimiter" property has not been set.'+
    'This property cannot be left empty.' +
    'Would you like to use the default value: "^@~"?',
    mtConfirmation, [mbYes, mbNo],  0) = mrYes then
    begin
    FComponent.Delimiter := '^@~';
    if Assigned(FDesigner) then FDesigner.Modified;
    end
    else
    Exit;


    F := GetCurrentUnitPath(UnitName);
    if F = '' then
      raise Exception.Create('Open and save the owner form unit before saving translations.');
    F := F + FComponent.Owner.UnitName + '_' + FComponent.Name + '.MYL';
    if Not FileExists(F) then
    if MessageDlg(
    'The file that will store all your translation data will '+
    'be saved at the following location:' + #13#10 + #13#10 +
    GetCurrentUnitPath(UnitName) +
    FComponent.Owner.UnitName + '_' + FComponent.Name + '.MYL' +
    #13#10 +  #13#10 +
    'This file must be located in the same directory as the ' +
    'unit file of the component''s owner form. ' +
    'And you must NOT change the name or location of it. ' +
    'If you change the unit name, you must also change  ' +
    'the beginning part of this file''s name. ' +  #13#10 +
    'i.e: if you change  "Unit1.pas" -> "uMain.pas"' + #13#10 +
    ' you must also change ' + #13#10 +
    '"Unit1_Maylangs1.MYL" -> "uMain_Mylangs1.MYL" ' + #13#10 +
    'Otherwise, the component will not be able to locate this file.' +
    #13#10 +  #13#10 +
    'If you delete this component, you should also delete '+
    'the associated language file!'  +  #13#10 +
    'If you haven''t saved the project to its final directory yet, ' +
    'it''s recommended to do that first!'  + #13#10 +
    'Would you like to continue with the saving at this location? ',
    mtConfirmation, [mbYes, mbNo],  0) = mrNo then Exit;

    SQLString := 'SELECT * FROM memTblLang ORDER BY rID';

    qryLang.DisableControls;
    try
    qryLang.Open(SQLString);
    ExportMemTableToStringList(memTblLang);
    qryLang.Open(SQLString);

    memTblLang.SaveToFile( GetCurrentUnitPath(UnitName) +
                        FComponent.Owner.UnitName + '_' +
                        FComponent.Name + '.MYL', sfJSON);


    SaveDBGridToCSV(
                    grdCompProps,
                    GetCurrentUnitPath(UnitName) +
                    FComponent.Owner.UnitName + '_' +
                    FComponent.Name + '.CSV');



    {Geçerli memTBlLang tablosunu SL olarak al ve stream
    olarak HEX formatında FComponent.Data özelline ata}
    // Runtime data was validated before writing files.


    qryLang.Open(SQLString);
    finally
      qryLang.EnableControls;
    end;


    FComponent.MemTableData:=
    DataManip.MemTableToStr(memTblLang);


    NotifyChange;
    FComponent.Changed := False;

    grdCompProps.ReSizeAllColumnsToFit;
    HideColumns;

end;

procedure TfrmSettings.btnSetValuesClick(Sender: TObject);
begin
PasteClipboardToGrid(grdCompProps, qryLang);
qryLang.Refresh;
end;


procedure TfrmSettings.HideColumns;
begin
  grdCompProps.Columns[0].Visible:= False;
  grdCompProps.Columns[4].Visible:= False;
  grdCompProps.Columns[5].Visible:= False;
  grdCompProps.Columns[6].Visible:= False;
end;




procedure TfrmSettings.AllPropertiesToMemTable(AComponent: TObject;
  AStringList: TStringList; AVisited: TList<TObject>; MaxDepth: Integer = 5;
  CurrentDepth: Integer = 0; AParentName: string = '');
var
  Ctx: TRttiContext;
  Prop: TRttiProperty;
  Value: TValue;
  FullName: string;
  Obj: TObject;
  I: Integer;

  procedure AddText(const Path, Text, Kind: string);
  begin
    memTblLang.Append;
    try
      memTblLang.FieldByName('Property').AsString := Path;
      memTblLang.FieldByName('DefaultValue').AsString := Text;
      memTblLang.FieldByName('PropName').AsString := Prop.Name;
      memTblLang.FieldByName('PropType').AsString := Prop.PropertyType.Name;
      memTblLang.FieldByName('PropTypeKind').AsString := Kind;
      memTblLang.Post;
    except
      memTblLang.Cancel;
      raise;
    end;
  end;

begin
  if not Assigned(AComponent) or (AComponent is TMyLangs) or
     (CurrentDepth > MaxDepth) or AVisited.Contains(AComponent) then Exit;
  AVisited.Add(AComponent);
  Ctx := TRttiContext.Create;
  try
    for Prop in Ctx.GetType(AComponent.ClassType).GetProperties do
    begin
      if (Prop.Visibility <> mvPublished) or not Prop.IsReadable then Continue;
      if AParentName <> '' then FullName := AParentName + '.' + Prop.Name
      else if AComponent is TComponent then FullName := TComponent(AComponent).Name + '.' + Prop.Name
      else Continue;
      if Prop.PropertyType.TypeKind in [tkString, tkLString, tkWString, tkUString] then
      begin
        if not Prop.IsWritable then Continue;
        if (Prop.Name <> 'Caption') and (Prop.Name <> 'Hint') and
           (RightStr(Prop.Name, 4) <> 'Text') then Continue;
        FStage := 'Read property: ' + FullName;
        Value := Prop.GetValue(AComponent);
        AddText(FullName, Value.AsString, 'tkUString');
      end
      else if Prop.PropertyType.TypeKind = tkClass then
      begin
        FStage := 'Read object property: ' + FullName;
        Obj := Prop.GetValue(AComponent).AsObject;
        if not Assigned(Obj) then Continue;
        if Obj is TStrings then
        begin
          for I := 0 to TStrings(Obj).Count - 1 do
            AddText(FullName + '[' + IntToStr(I) + ']', TStrings(Obj)[I], 'tkClass');
        end
        else if Obj is TCollection then
        begin
          for I := 0 to TCollection(Obj).Count - 1 do
            AllPropertiesToMemTable(TCollection(Obj).Items[I], AStringList,
              AVisited, MaxDepth, CurrentDepth + 1, FullName + '[' + IntToStr(I) + ']');
        end
        else if not (Obj is TComponent) then
          AllPropertiesToMemTable(Obj, AStringList, AVisited, MaxDepth,
            CurrentDepth + 1, FullName);
      end;
    end;
  finally
    Ctx.Free;
    AVisited.Remove(AComponent);
  end;
end;

procedure TfrmSettings.btnReadMYLFileClick(Sender: TObject);
var
  OpenDialog: TOpenDialog;
  Imported: TFDMemTable;
  I: Integer;
  Data, OldDefault, OldData: string;
  OldLanguages: TStringList;
begin
  OpenDialog := TOpenDialog.Create(nil);
  try
    OpenDialog.Filter := 'MYL Files (*.myl)|*.myl|All Files (*.*)|*.*';
    if not OpenDialog.Execute then Exit;
    Imported := TFDMemTable.Create(nil);
    try
      Imported.LoadFromFile(OpenDialog.FileName, sfJSON);
      ValidateMyLangsTable(Imported);
      Data := DataManip.MemTableToStr(Imported);
      OldLanguages := TStringList.Create;
      try
        OldLanguages.Assign(FComponent.Languages);
        OldDefault := FComponent.DefaultLanguage;
        OldData := FComponent.MemTableData;
        try
          FComponent.DefaultLanguage := '';
          FComponent.Languages.Clear;
          for I := 7 to Imported.FieldCount - 1 do
            FComponent.Languages.Add(Imported.Fields[I].FieldName);
          RebuildProperties(Data, True);
        except
          FComponent.Languages.Assign(OldLanguages);
          FComponent.DefaultLanguage := OldDefault;
          FComponent.MemTableData := OldData;
          raise;
        end;
      finally
        OldLanguages.Free;
      end;
      FComponent.Changed := True;
      NotifyChange;
    finally
      Imported.Free;
    end;
  finally
    OpenDialog.Free;
  end;
end;

procedure TfrmSettings.btnLanguagesClick(Sender: TObject);
  var
  LanguagesForm: TfrmLanguages;
begin

  LanguagesForm :=
  TfrmLanguages.Create(nil, FComponent as TMyLangs, Self.Designer);


  try

      LanguagesForm.ShowModal;
   finally
      LanguagesForm.Free;

 end;




  if FComponent.MemTableData <> '' then
  begin
        qryLang.Close;
        locSQL.Active := False;
        if Assigned(DataManip) Then
        DataManip.StrToMemTable(FComponent.memTableData, memTblLang);

        grdCompProps.DataSource:=nil;
        qryLang.Close;
        grdCompProps.Columns.Clear;
        locSQL.Connection := conLang;
        locSQL.DataSets.Clear;
        memTblLang.Name:= 'memTblLang';
        locSQL.DataSets.Add(memTblLang);
        locSQL.Active := True;

        dsComps.DataSet := qryLang;

        qryLang.SQL.Text := 'Select * From memTblLang';
        qryLang.Active := True;
        grdCompProps.DataSource:= dsComps;
        HideColumns;
        grdCompProps.ReSizeAllColumnsToFit;
        ListComponents;
  end;



end;


procedure TfrmSettings.AddNewField(NewField: string);
var
  Data: string;
begin
  Data := DataManip.AddNewLanguage(NewField, DataManip.MemTableToStr(memTblLang));
  qryLang.Close;
  locSQL.Active := False;
  DataManip.StrToMemTable(Data, memTblLang);
  locSQL.Active := True;
  qryLang.Open('SELECT * FROM memTblLang');
end;

function String2Hex(const Buffer: AnsiString): string;
begin
  SetLength(Result, Length(Buffer) * 2);
  BinToHex(PAnsiChar(Buffer), PChar(Result), Length(Buffer));
end;

function Hex2String(const Buffer: string): AnsiString;
begin
  SetLength(Result, Length(Buffer) div 2);
  HexToBin(PChar(Buffer), PAnsiChar(Result), Length(Result));
end;



function BytesToHex(const Buffer: TBytes): string;
begin
  if Length(Buffer) = 0 then Exit('');

  SetLength(Result, Length(Buffer) * 2);
  BinToHex(@Buffer[0], PChar(Result), Length(Buffer));
end;


function HexToBytes(const HexStr: string): TBytes;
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


procedure TfrmSettings.PropertiesToTreeView(
                        AComponent: TObject; ATreeView: TTreeView;
                        AVisited: TList<TObject>; MaxDepth: Integer = 5;
                        CurrentDepth: Integer = 0;
                        AParentNode: TTreeNode = nil);
var
  Ctx: TRttiContext;
  Typ: TRttiType;
  Prop: TRttiProperty;
  Value: TValue;
  PropNode: TTreeNode;
begin



  if not Assigned(AComponent) or (CurrentDepth > MaxDepth) then Exit;

  if AVisited.Contains(AComponent) then Exit;

  if not AVisited.Contains(AComponent) then
  AVisited.Add(AComponent);

  Ctx := TRttiContext.Create;
  try
    Typ := Ctx.GetType(AComponent.ClassType);

    for Prop in Typ.GetProperties do
    begin

      if Prop.PropertyType.TypeKind = tkMethod then continue;
      if Prop.Visibility <> mvPublished then continue;

      try

        Value := Prop.GetValue(AComponent);


        if Prop.IsReadable then
        begin

          if Assigned(AParentNode) then
          begin
            PropNode := ATreeView.Items.AddChild(
            AParentNode, Prop.Name + '=>' + Value.ToString);
          end
          else
          begin
            PropNode := ATreeView.Items.Add(
            nil, Prop.Name + '=>>' + Value.ToString);
          end;


          if Value.IsObject and (Value.AsObject <> nil) then
          begin

            if Value.AsObject is TStrings then
            begin
              var Items := TStrings(Value.AsObject);
              for var j := 0 to Items.Count - 1 do
              begin
                ATreeView.Items.AddChild(PropNode,
                Format('Items[%d] =>>> %s', [j, Items[j]]));
              end;
            end
            else
            begin

              PropertiesToTreeView(
              Value.AsObject, ATreeView, AVisited,
              MaxDepth, CurrentDepth + 1, PropNode);
            end;
          end;


          if Prop.PropertyType is TRttiSetType then
          begin
            var SetType := TRttiSetType(Prop.PropertyType);
            var BaseType := SetType.ElementType.Handle;
            var SetValue := Prop.GetValue(AComponent);


            for var i := 0 to GetTypeData(BaseType)^.MaxValue do
            begin
              var SetEnumName := GetEnumName(BaseType, i);

              ATreeView.Items.AddChild(PropNode, SetEnumName);
            end;
          end;
        end;
      except
        on E: Exception do
        begin
          ATreeView.Items.AddChild(
          AParentNode, 'ERROR: ' + Prop.Name + ': ' + E.Message);
        end;
      end;
    end;
  finally
    Ctx.Free;

  end;
end;

procedure TfrmSettings.qryLangAfterDelete(DataSet: TDataSet);
begin
  if FUpdating or not Assigned(FComponent) then Exit;
  FComponent.MemTableData:= DataManip.MemTableToStr(memTblLang);
  FComponent.Changed := True;
end;

procedure TfrmSettings.qryLangAfterPost(DataSet: TDataSet);
begin
  if FUpdating or not Assigned(FComponent) then Exit;
  FComponent.MemTableData:= DataManip.MemTableToStr(memTblLang);
  FComponent.Changed := True;
end;

procedure TfrmSettings.qryLangAfterOpen(DataSet: TDataSet);
var
  Field: TField;
begin
  // Reopening a filter or sort creates new fields; keep metadata protected.
  for Field in DataSet.Fields do
    Field.ReadOnly := IndexText(Field.FieldName,
      ['rID', 'Property', 'DefaultValue', 'PropName', 'PropType', 'PropTypeKind']) >= 0;
end;

procedure TfrmSettings.tvCompCategoriesClick(Sender: TObject);
 var VisitedList: TList<TObject>;
begin
  if not Assigned(tvCompCategories.Selected) then Exit;

  if (TTreeNode(tvCompCategories.Selected).Level = 0)
   AND (tvCompCategories.Selected.Text =  'GENERAL PROPERTIES') then
   begin
   qryLang.Open('SELECT * FROM memTblLang');
   HideColumns;
   grdCompProps.ReSizeAllColumnsToFit;

   Exit;
   end;

  if TTreeNode(tvCompCategories.Selected).Level = 0 then Exit;

  if tvCompCategories.Selected.Parent.Text = 'GENERAL PROPERTIES' then
  begin

  trvCompProps.Visible:= False;


  qryLang.SQL.Text:=
  'SELECT * FROM memTblLang Where PropName=' +
  QuotedStr(tvCompCategories.Selected.Text);


  if tvCompCategories.Selected.Text = 'Others' then
  qryLang.SQL.Text:=
  'SELECT * FROM memTblLang Where '+
  'PropTypeKind= ''tkUString'' AND '+
  'PropName NOT IN (''Caption'', ''Hint'', '+
  '''Items'', ''Text'', ''Name'')'
  ;
  qryLang.Open;

  HideColumns;
  grdCompProps.ReSizeAllColumnsToFit;

  Exit;
  end;


    if tvCompCategories.Selected.Parent.Text = 'ALL COMPONENTS' then
    begin
     VisitedList := nil;
    trvCompProps.Visible:= True;
    try

    VisitedList := TList<TObject>.Create;
    trvCompProps.Items.Clear;
    trvCompProps.Items.BeginUpdate;

    PropertiesToTreeView(
    FComponent.Owner.FindComponent(tvCompCategories.Selected.Text),
    trvCompProps, VisitedList);
    finally
      trvCompProps.Items.EndUpdate;
      VisitedList.Free;
    end;

  end;
end;

procedure TfrmSettings.tvCompCategoriesCustomDrawItem(Sender: TCustomTreeView;
  Node: TTreeNode; State: TCustomDrawState; var DefaultValueDraw: Boolean);

begin

  if Node.Level = 0 then
    tvCompCategories.Canvas.Font.Style := [fsBold]
  else if Node.Level = 1 then
    tvCompCategories.Canvas.Font.Color := clBlue
  else
    tvCompCategories.Canvas.Font.Color := clGray;

    if (cdsSelected in State) and
        not tvCompCategories.Focused then
    begin

    tvCompCategories.Canvas.Brush.Color := clYellow;
    tvCompCategories.Canvas.Font.Color := clBlack;


    tvCompCategories.Canvas.FillRect(Node.DisplayRect(False));
    DefaultValueDraw := False;
    end;



  DefaultValueDraw := True;

end;

procedure TfrmSettings.tvCompCategoriesMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Node: TTreeNode;
begin
  Node := tvCompCategories.GetNodeAt(X, Y);
  if Node = nil then
    Exit;
end;

procedure TfrmSettings.ListLanguages;
begin
  ReloadAllComponentsProperties;
end;

procedure TfrmSettings.memTblLangAfterOpen(DataSet: TDataSet);
begin
if FUpdating or not Assigned(FComponent) then Exit;
FComponent.MemTableData:= DataManip.MemTableToStr(memTblLang);
end;

procedure TfrmSettings.memTblLangNewRecord(DataSet: TDataSet);
begin
DataSet.FieldByName('Active').AsInteger := 1;
end;

procedure TfrmSettings.GetComponentAllDetails(AComponent: TComponent);
begin
  if not Assigned(AComponent) then Exit;
  qryLang.Close;
  qryLang.SQL.Text := 'SELECT * FROM memTblLang WHERE Property LIKE :Path';
  qryLang.ParamByName('Path').AsString := AComponent.Name + '.%';
  qryLang.Open;
end;

procedure TfrmSettings.grdCompPropsCellClick(Column: TColumn);
begin
    if not Assigned(grdCompProps.SelectedField) then Exit;
    if grdCompProps.SelectedField.FieldNo = 2  then
    begin
    qryLang.Edit;
    grdCompProps.Fields[1].ReadOnly := False;
        if grdCompProps.SelectedField.Value = 0 then
        grdCompProps.SelectedField.Value := 1 else
        grdCompProps.SelectedField.Value := 0;

    qryLang.Post;

    for var a := 0 to 6 do
    grdCompProps.Fields[a].ReadOnly := True;
    grdCompProps.Fields[2].ReadOnly := True;

    end
    else if grdCompProps.SelectedField.FieldNo > 7  then
    grdCompProps.Options := grdCompProps.Options + [dgEditing];


end;

procedure TfrmSettings.grdCompPropsDrawColumnCell(Sender: TObject;
  const Rect: TRect; DataCol: Integer;
  Column: TColumn; State: TGridDrawState);
begin

     if not Assigned(Column.Field) or not Assigned(grdCompProps.DataSource) or
        not Assigned(grdCompProps.DataSource.DataSet) then Exit;
     if not grdCompProps.DataSource.DataSet.Active or
        grdCompProps.DataSource.DataSet.IsEmpty then Exit;

      if (Column.Field.DataSet.RecNo mod 2 = 0) then
      grdCompProps.Canvas.Brush.Color := $D2F5FF
    else
      grdCompProps.Canvas.Brush.Color := $F5F5EA;


     grdCompProps.DefaultDrawColumnCell(Rect, DataCol, Column, State);


  if (Column.FieldName = 'Active') then
  begin

      grdCompProps.Canvas.FillRect(Rect);
      ImageList.Draw(
        grdCompProps.Canvas,
        Rect.Left + (Rect.Width - 16) div 2,
        Rect.Top + (Rect.Height - 16) div 2,
        Column.Field.AsInteger);
  end;

end;


procedure TfrmSettings.grdCompPropsTitleClick(Column: TColumn);
var
  SortField: string;
begin
  if Assigned(grdCompProps.DataSource) and
      Assigned(grdCompProps.DataSource.DataSet) then
  begin
    SortField := Column.FieldName;

    with TFDQuery(grdCompProps.DataSource.DataSet) do
    begin

      SQL.Text := Format(
      'SELECT * FROM memTblLang ORDER BY %s COLLATE NOCASE ASC',
      ['"' + StringReplace(SortField, '"', '""', [rfReplaceAll]) + '"']);
      Open;
    end;

    grdCompProps.ReSizeAllColumnsToFit;
    HideColumns;
  end;

end;

procedure TfrmSettings.QueryAComponentsDetails(AProperty: string);
begin
  qryLang.Close;
  qryLang.SQL.Text := 'SELECT * FROM memTblLang WHERE PropName = :PropName';
  qryLang.ParamByName('PropName').AsString := AProperty;
  qryLang.Open;
end;

function GetCurrentUnitPath(out UnitName: String): String;
var
  ModuleServices: IOTAModuleServices;
  Module: IOTAModule;
  SourceEditor: IOTASourceEditor;
  idx: integer;

begin
  Result := '';
  UnitName := '';
  SourceEditor := nil;

  if System.SysUtils.Supports(
  BorlandIDEServices, IOTAModuleServices, ModuleServices) then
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


procedure PasteClipboardToGrid(AGrid: TDBGrid; AMemTable: TFDQuery);
var
  Rows, Cols: TArray<string>;
  StartCol, I, J: Integer;
  Field: TField;
begin
  if not Assigned(AGrid) or not Assigned(AMemTable) then Exit;
  if not AMemTable.Active or AMemTable.IsEmpty then Exit;
  if not Assigned(AGrid.SelectedField) or (AGrid.SelectedField.Index < 7) then
    raise EArgumentException.Create('Select a translation cell before pasting.');
  Rows := Clipboard.AsText.Split([sLineBreak, #10, #13], TStringSplitOptions.None);
  StartCol := AGrid.SelectedIndex;
  AMemTable.DisableControls;
  try
    for I := 0 to High(Rows) do
    begin
      if AMemTable.Eof or ((I = High(Rows)) and (Rows[I] = '')) then Break;
      Cols := Rows[I].Split([#9], TStringSplitOptions.None);
      AMemTable.Edit;
      try
        for J := 0 to High(Cols) do
        begin
          if StartCol + J >= AGrid.Columns.Count then Break;
          Field := AGrid.Columns[StartCol + J].Field;
          if Assigned(Field) and (Field.Index >= 7) and not Field.ReadOnly then
            Field.AsString := Cols[J];
        end;
        AMemTable.Post;
      except
        AMemTable.Cancel;
        raise;
      end;
      AMemTable.Next;
    end;
  finally
    AMemTable.EnableControls;
  end;
end;

procedure TfrmSettings.DeleteColumnFromDBGrid(DBGrid: TDBGrid;
          const ColumnName: string);
var
  I: Integer;
begin

  for I := DBGrid.Columns.Count - 1 downto 0 do
  begin

    if SameText(DBGrid.Columns[I].FieldName, ColumnName) then
    begin

      DBGrid.Columns[I].Free;

      Exit;
    end;
  end;

end;



procedure TfrmSettings.ChangeColumnNameofDBGrid(DBGrid: TDBGrid;
          const ColumnName, NewColumnName: string);
var
  I: Integer;
begin

  for I := DBGrid.Columns.Count - 1 downto 0 do
  begin

    if SameText(DBGrid.Columns[I].FieldName, ColumnName) then
    begin

      DBGrid.Columns[I].Title.Caption:= NewColumnName ;

      Exit;
    end;
  end;

end;



procedure TfrmSettings.DeleteFieldAndRefresh(MemTable: TFDMemTable; const FieldName: string);
var
  Data: string;
begin
  Data := DataManip.DeleteLanguage(FieldName, DataManip.MemTableToStr(MemTable));
  qryLang.Close;
  locSQL.Active := False;
  DataManip.StrToMemTable(Data, MemTable);
  locSQL.Active := True;
  qryLang.Open('SELECT * FROM memTblLang');
end;

function GetCurrentUnitPath2: String;
var
  ModuleServices: IOTAModuleServices;
  Module: IOTAModule;
  SourceEditor: IOTASourceEditor;
  idx: integer;

begin
  Result := '';
  SourceEditor := nil;

  if Supports(BorlandIDEServices, IOTAModuleServices,
    ModuleServices) then
  begin
    Module := ModuleServices.CurrentModule;

    if System.Assigned(Module) then
    begin
      idx := Module.GetModuleFileCount - 1;


      while (idx >= 0) and not Supports(Module.GetModuleFileEditor(idx), IOTASourceEditor, SourceEditor) do
        System.Dec(idx);


      if idx >= 0 then
        Result := ExtractFilePath(SourceEditor.FileName);
    end;

  end;

end;



procedure TfrmSettings.ChangeColumnName(OldName, NewName: string);
var
  Data: string;
begin
  Data := DataManip.ChangeLanguageName(OldName, NewName, DataManip.MemTableToStr(memTblLang));
  qryLang.Close;
  locSQL.Active := False;
  DataManip.StrToMemTable(Data, memTblLang);
  locSQL.Active := True;
  qryLang.Open('SELECT * FROM memTblLang');
  grdCompProps.DataSource := dsComps;
  grdCompProps.Columns.Clear;
  grdCompProps.ReSizeAllColumnsToFit;
  HideColumns;
end;

function TfrmSettings.CompressStringListToHex(
          const SL: TStringList): string;
var
  StringStream: TStringStream;
  InputStream, OutputStream: TMemoryStream;
  CompressionStream: TCompressionStream;
  Buffer: TBytes;
  i: Integer;
begin

  StringStream := TStringStream.Create(SL.Text, TEncoding.UTF8);
  try

    InputStream := TMemoryStream.Create;
    OutputStream := TMemoryStream.Create;
    try
      InputStream.CopyFrom(StringStream, StringStream.Size);
      InputStream.Position := 0;


      CompressionStream :=
      TCompressionStream.Create(clMax, OutputStream);
      try
        CompressionStream.CopyFrom(InputStream, InputStream.Size);
      finally
        CompressionStream.Free;
      end;


      OutputStream.Position := 0;
      SetLength(Buffer, OutputStream.Size);
      OutputStream.ReadBuffer(Buffer[0], OutputStream.Size);
      Result := '';
      for i := 0 to Length(Buffer) - 1 do
        Result := Result + IntToHex(Buffer[i], 2);
    finally
      InputStream.Free;
      OutputStream.Free;
    end;
  finally
    StringStream.Free;
  end;
end;


end.


