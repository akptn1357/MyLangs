unit uLanguages;

interface

uses
    Winapi.Windows,System.Classes, System.SysUtils,
    Vcl.Forms, Vcl.Controls, Vcl.Graphics, System.IOUtils,
    Vcl.StdCtrls, Vcl.Dialogs, MyLangsRT,
    ToolsAPI, DesignIntf,
    uSettings, uDataManipulation,
    FireDAC.Stan.Intf, FireDAC.Stan.Option,
    FireDAC.Stan.Param, FireDAC.Stan.Error,
    FireDAC.DatS, FireDAC.Phys.Intf, Data.DB,
    FireDAC.DApt.Intf, FireDAC.Comp.DataSet,
    FireDAC.Comp.Client;


type
  TfrmLanguages = class(TForm)
    lstLanguages: TListBox;
    btnAddLang: TButton;
    edtNewLang: TEdit;
    FDMemTable1: TFDMemTable;
    procedure btnAddLangClick(Sender: TObject);
    procedure lstLanguagesDrawItem(Control: TWinControl; Index: Integer;
      Rect: TRect; State: TOwnerDrawState);
    procedure lstLanguagesMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure DeleteLanguage(DLanguage: string; AIndex: Integer);
    procedure EditLanguage(ELanguage: string; AIndex: Integer);
    procedure edtNewLangKeyPress(Sender: TObject; var Key: Char);
    procedure FormShow(Sender: TObject);
    procedure AddBatchLangs(SL: TStringList);


  private
    FComponent: TMyLangs;
    FDesigner: IDesigner;

  public
    property Designer: IDesigner read FDesigner write FDesigner;
    procedure NotifyChange;
    constructor Create(AOwner: TComponent; AComponent: TMyLangs;
    ADesigner: IDesigner); reintroduce;
  end;

  procedure ListMylFiles(const AFolder: string; AList: TStrings);
  function GetCurrentUnitPath: String;

implementation

{$R *.dfm}





procedure TfrmLanguages.NotifyChange;
begin
  if Assigned(FDesigner) then
  FDesigner.Modified;
end;

{ TfrmLanguages }


constructor TfrmLanguages.Create(AOwner: TComponent;
            AComponent: TMyLangs; ADesigner: IDesigner);
begin
  if not Assigned(AComponent) then
    raise EArgumentNilException.Create('AComponent');
  inherited Create(AOwner);

  FComponent := AComponent;
  FDesigner := ADesigner;


  lstLanguages.Items.Assign(FComponent.Languages);


  lstLanguages.ItemHeight := 30;




end;


procedure ListMylFiles(const AFolder: string; AList: TStrings);
var
  Files: TArray<string>;
  FileName: string;
begin
  if not Assigned(AList) or not DirectoryExists(AFolder) then Exit;
  Files := TDirectory.GetFiles(AFolder, '*.myl',
  TSearchOption.soAllDirectories);
  for FileName in Files do
    AList.Add(FileName);
end;


procedure TfrmLanguages.FormShow(Sender: TObject);
var SL1,SL2: TStringList; I, A: Integer;
begin
if FComponent.Languages.Count > 0 then Exit;

SL1:= TStringList.Create;
SL2:= TStringList.Create;

try
 ListMylFiles(GetCurrentUnitPath, SL1);

  if  SL1.Count > 0 then
  begin
    for I := 0 to SL1.Count-1 do
    begin
     FDMemTable1.LoadFromFile(SL1[I], sfJSON);

     SL2.Assign(FDMemTable1.FieldDefList);

     if SL2.Count <= 7 then Continue;

     for A := 0 to 6 do SL2.Delete(0);

     if MessageDlg(
     'A language file has been found. '+  SLineBreak +
     'Would you like to use the languages in this file as a template? ' +
     SLineBreak + SLineBreak + SL2.Text,
     mtConfirmation, [mbYes, mbNo], 0) = mrYes then
     begin
     AddBatchLangs(SL2);
     Break;
     end;
    end;
  end;

 finally
    SL1.Free;
    SL2.Free;
 end;

end;

function GetCurrentUnitPath: String;
var
  ModuleServices: IOTAModuleServices;
  Module: IOTAModule;
  SourceEditor: IOTASourceEditor;
  idx: integer;

begin
  Result := '';
  SourceEditor := nil;

  if System.SysUtils.Supports(BorlandIDEServices, IOTAModuleServices,
    ModuleServices) then
  begin
    Module := ModuleServices.CurrentModule;

    if System.Assigned(Module) then
    begin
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

procedure TfrmLanguages.AddBatchLangs(SL: TStringList);
var
  DataManip: TDataManipulation;
  Names: TStringList;
  I: Integer;
begin
  if not Assigned(SL) then raise EArgumentNilException.Create('SL');
  Names := TStringList.Create;
  try
    Names.Assign(FComponent.Languages);
    for I := 0 to SL.Count - 1 do
    begin
      ValidateLanguageName(SL[I]);
      if SL[I] <> Trim(SL[I]) then
        raise EArgumentException.Create('Remove leading or trailing spaces from the language name.');
      if (Pos(FComponent.Delimiter, SL[I]) > 0) and (FComponent.Delimiter <> '') then
        raise EArgumentException.Create('Language names cannot contain the translation delimiter.');
      if Names.IndexOf(SL[I]) >= 0 then
        raise EArgumentException.Create('This language already exists.');
      Names.Add(SL[I]);
    end;
  finally
    Names.Free;
  end;
  if FComponent.MemTableData <> '' then
  begin
    DataManip := TDataManipulation.Create;
    try
      FComponent.MemTableData := DataManip.AddNewLanguage('', FComponent.MemTableData, SL);
    finally
      DataManip.Free;
    end;
  end;
  FComponent.Languages.AddStrings(SL);
  lstLanguages.Items.Assign(FComponent.Languages);
  FComponent.Changed := True;
  NotifyChange;
end;

procedure TfrmLanguages.btnAddLangClick(Sender: TObject);
var
  NewLanguage: string;
  Names: TStringList;
begin
  if not edtNewLang.Visible then
  begin
    edtNewLang.Visible := True;
    edtNewLang.SetFocus;
    btnAddLang.Caption := 'ADD & SAVE';
    Exit;
  end;
  NewLanguage := Trim(edtNewLang.Text);
  if NewLanguage = '' then
  begin
    ShowMessage('Please enter a language name.');
    Exit;
  end;
  if FComponent.Languages.IndexOf(NewLanguage) >= 0 then
  begin
    ShowMessage('This language already exists.');
    Exit;
  end;
  Names := TStringList.Create;
  try
    Names.Add(NewLanguage);
    AddBatchLangs(Names);
  finally
    Names.Free;
  end;
  edtNewLang.Clear;
  edtNewLang.SetFocus;
end;

procedure TfrmLanguages.lstLanguagesDrawItem(
Control: TWinControl; Index: Integer;
Rect: TRect; State: TOwnerDrawState);
var
  EditRect, DeleteRect: TRect;
  LBox: TListBox;
begin
  LBox := Control as TListBox;


  if odSelected in State then
    LBox.Canvas.Brush.Color := clHighlight
  else
    LBox.Canvas.Brush.Color := clWindow;
  LBox.Canvas.FillRect(Rect);


  LBox.Canvas.TextOut(Rect.Left + 5, Rect.Top, LBox.Items[Index]);


  EditRect := Rect;
  EditRect.Left := Rect.Right - 120;
  EditRect.Right := Rect.Right - 70;
  EditRect.Top := Rect.Top + 4;
  EditRect.Bottom := Rect.Bottom - 4;


  LBox.Canvas.Brush.Color := clLime;
  LBox.Canvas.FillRect(EditRect);
  LBox.Canvas.Pen.Color := clBlack;
  LBox.Canvas.Rectangle(EditRect);
  LBox.Canvas.TextOut(EditRect.Left + 10, EditRect.Top + 2, 'Edit');


  DeleteRect := Rect;
  DeleteRect.Left := Rect.Right - 60;
  DeleteRect.Right := Rect.Right - 10;
  DeleteRect.Top := Rect.Top + 4;
  DeleteRect.Bottom := Rect.Bottom - 4;


  LBox.Canvas.Brush.Color := clRed;
  LBox.Canvas.FillRect(DeleteRect);
  LBox.Canvas.Pen.Color := clBlack;
  LBox.Canvas.Rectangle(DeleteRect);
  LBox.Canvas.TextOut(DeleteRect.Left + 10, DeleteRect.Top + 2, 'Delete');

end;

procedure TfrmLanguages.lstLanguagesMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Index: Integer;
  ItemRect, EditRect, DeleteRect: TRect;
  LBox: TListBox;
begin
  if Button <> mbLeft then Exit;
  LBox := Sender as TListBox;

  Index := LBox.ItemAtPos(Point(X, Y), True);
  if Index < 0 then Exit;
  LBox.ItemIndex := Index;


  ItemRect := LBox.ItemRect(Index);


  EditRect := ItemRect;
  EditRect.Left := ItemRect.Right - 120;
  EditRect.Right := ItemRect.Right - 70;
  EditRect.Top := ItemRect.Top + 4;
  EditRect.Bottom := ItemRect.Bottom - 4;


  DeleteRect := ItemRect;
  DeleteRect.Left := ItemRect.Right - 60;
  DeleteRect.Right := ItemRect.Right - 10;
  DeleteRect.Top := ItemRect.Top + 4;
  DeleteRect.Bottom := ItemRect.Bottom - 4;


  if PtInRect(EditRect, Point(X, Y)) then
  begin

    EditLanguage(LBox.Items[Index], Index);

  end

  else if PtInRect(DeleteRect, Point(X, Y)) then
  begin

    DeleteLanguage(LBox.Items[Index], Index);
  end;
end;


procedure TfrmLanguages.DeleteLanguage(DLanguage: string; AIndex: Integer);
var
  DataManip: TDataManipulation;
  LanguageIndex: Integer;
begin
  if (AIndex < 0) or (AIndex >= lstLanguages.Items.Count) then Exit;
  LanguageIndex := FComponent.Languages.IndexOf(DLanguage);
  if LanguageIndex < 0 then Exit;
  if MessageDlg('Delete language "' + DLanguage + '"?',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  if FComponent.MemTableData <> '' then
  begin
    DataManip := TDataManipulation.Create;
    try
      FComponent.MemTableData := DataManip.DeleteLanguage(DLanguage, FComponent.MemTableData);
    finally
      DataManip.Free;
    end;
  end;
  if SameText(FComponent.DefaultLanguage, DLanguage) then
    FComponent.DefaultLanguage := '';
  FComponent.Languages.Delete(LanguageIndex);
  lstLanguages.Items.Assign(FComponent.Languages);
  FComponent.Changed := True;
  NotifyChange;
end;

procedure TfrmLanguages.EditLanguage(ELanguage: string; AIndex: Integer);
var
  DataManip: TDataManipulation;
  NewLanguage: string;
  LanguageIndex, ExistingIndex: Integer;
begin
  if (AIndex < 0) or (AIndex >= lstLanguages.Items.Count) then Exit;
  LanguageIndex := FComponent.Languages.IndexOf(ELanguage);
  if LanguageIndex < 0 then Exit;
  if not InputQuery('Edit language', 'New language name:', NewLanguage) then Exit;
  NewLanguage := Trim(NewLanguage);
  if (NewLanguage = '') or (NewLanguage = ELanguage) then Exit;
  ValidateLanguageName(NewLanguage);
  if (FComponent.Delimiter <> '') and (Pos(FComponent.Delimiter, NewLanguage) > 0) then
    raise EArgumentException.Create('Language names cannot contain the translation delimiter.');
  ExistingIndex := FComponent.Languages.IndexOf(NewLanguage);
  if (ExistingIndex >= 0) and (ExistingIndex <> LanguageIndex) then
    raise EArgumentException.Create('This language already exists.');
  if FComponent.MemTableData <> '' then
  begin
    DataManip := TDataManipulation.Create;
    try
      FComponent.MemTableData := DataManip.ChangeLanguageName(ELanguage, NewLanguage, FComponent.MemTableData);
    finally
      DataManip.Free;
    end;
  end;
  FComponent.Languages[LanguageIndex] := NewLanguage;
  if SameText(FComponent.DefaultLanguage, ELanguage) then
    FComponent.DefaultLanguage := NewLanguage;
  lstLanguages.Items.Assign(FComponent.Languages);
  FComponent.Changed := True;
  NotifyChange;
end;

procedure TfrmLanguages.edtNewLangKeyPress(Sender: TObject; var Key: Char);
begin
if Key = #13 then
  begin
    Key := #0;
    btnAddLang.Click;
  end;
end;





end.

