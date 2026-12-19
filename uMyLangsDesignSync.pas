unit uMyLangsDesignSync;

interface

uses System.Classes, System.SysUtils, DesignIntf, MyLangsRT, Vcl.ExtCtrls;

type
  TMyLangsDesignObserver = class(TInterfacedObject, IDesignNotification)
  private
    FBusy: Boolean;
    FPending: TInterfaceList;
    FTimer: TTimer;
    procedure Enqueue(const Designer: IDesigner);
    procedure TimerTick(Sender: TObject);
    procedure Synchronize(const Designer: IDesigner);
  public
    constructor Create;
    destructor Destroy; override;
    procedure FlushPending;
    procedure Cancel(const Designer: IDesigner);
    procedure ItemDeleted(const ADesigner: IDesigner; AItem: TPersistent);
    procedure ItemInserted(const ADesigner: IDesigner; AItem: TPersistent);
    procedure ItemsModified(const ADesigner: IDesigner);
    procedure SelectionChanged(const ADesigner: IDesigner; const ASelection: IDesignerSelections);
    procedure DesignerOpened(const ADesigner: IDesigner; AResurrecting: Boolean);
    procedure DesignerClosed(const ADesigner: IDesigner; AGoingDormant: Boolean);
  end;

function SynchronizeMyLangs(Lang: TMyLangs): Boolean;
procedure BeginMyLangsEditorUpdate;
procedure EndMyLangsEditorUpdate;
procedure FlushMyLangsDesignNotifications;

implementation

uses FireDAC.Comp.Client, FireDAC.Stan.Intf, Data.DB, uDataManipulation;

var
  Observer: IDesignNotification;
  ObserverObject: TMyLangsDesignObserver;
  EditorUpdateDepth: Integer;

procedure BeginMyLangsEditorUpdate;
begin Inc(EditorUpdateDepth); end;
procedure EndMyLangsEditorUpdate;
begin
  if EditorUpdateDepth > 0 then Dec(EditorUpdateDepth);
end;
procedure FlushMyLangsDesignNotifications;
begin
  if Assigned(ObserverObject) then ObserverObject.FlushPending;
end;

constructor TMyLangsDesignObserver.Create;
begin
  inherited Create;
  FPending := TInterfaceList.Create;
  FTimer := TTimer.Create(nil);
  FTimer.Enabled := False;
  FTimer.Interval := 50;
  FTimer.OnTimer := TimerTick;
end;

destructor TMyLangsDesignObserver.Destroy;
begin
  FTimer.Free;
  FPending.Free;
  inherited;
end;

procedure TMyLangsDesignObserver.Enqueue(const Designer: IDesigner);
begin
  if FBusy or (Designer = nil) then Exit;
  // Never inspect Root/Components on a designer notification's call stack.
  if FPending.IndexOf(Designer) < 0 then FPending.Add(Designer);
  FTimer.Enabled := True;
end;

procedure TMyLangsDesignObserver.Cancel(const Designer: IDesigner);
begin
  FPending.Remove(Designer);
  if FPending.Count = 0 then FTimer.Enabled := False;
end;

procedure TMyLangsDesignObserver.TimerTick(Sender: TObject);
begin
  FlushPending;
end;

procedure TMyLangsDesignObserver.FlushPending;
var Designer: IDesigner;
begin
  if FBusy or (EditorUpdateDepth > 0) then Exit;
  FTimer.Enabled := False;
  while FPending.Count > 0 do
  begin
    Designer := FPending[0] as IDesigner;
    FPending.Delete(0);
    Synchronize(Designer);
    Designer := nil;
  end;
end;

function SynchronizeMyLangs(Lang: TMyLangs): Boolean;
var
  I, J, P: Integer;
  B: TMyLangsBinding;
  OldRoot, OldPath, NewPath, Head, Tail, NewTable, NewRuntime: string;
  Changed, Deleted: Boolean;
  Table: TFDMemTable;
  Helper: TDataManipulation;
  Lines: TStringList;

  function MapPath(const Path: string; out Mapped: string): Boolean;
  var K, Dot: Integer; Binding: TMyLangsBinding; Prefix, Rest: string;
  begin
    Result := True;
    Mapped := Path;
    for K := 0 to Lang.ComponentBindings.Count - 1 do
    begin
      Binding := TMyLangsBinding(Lang.ComponentBindings.Items[K]);
      Prefix := Binding.LastName + '.';
      if (Binding.LastName <> '') and SameText(Copy(Path, 1, Length(Prefix)), Prefix) then
      begin
        if Binding.Component = nil then Exit(False);
        Mapped := Binding.Component.Name + Copy(Path, Length(Prefix), MaxInt);
        Break;
      end;
    end;
    Prefix := OldRoot + '.';
    if SameText(Copy(Path, 1, Length(Prefix)), Prefix) then
    begin
      Rest := Copy(Path, Length(Prefix) + 1, MaxInt);
      Dot := Pos('.', Rest);
      if Dot > 0 then
        for K := 0 to Lang.ComponentBindings.Count - 1 do
        begin
          Binding := TMyLangsBinding(Lang.ComponentBindings.Items[K]);
          if (Binding.Component <> Lang.Owner) and
             SameText(Copy(Rest, 1, Dot - 1), Binding.LastName) then
          begin
            if Binding.Component = nil then Exit(False);
            Rest := Binding.Component.Name + Copy(Rest, Dot, MaxInt);
            Break;
          end;
        end;
      Mapped := Lang.Owner.Name + '.' + Rest;
    end;
  end;

begin
  Result := False;
  if not Assigned(Lang) or not Assigned(Lang.Owner) or
     not Assigned(Lang.ComponentBindings) then Exit;
  if (csLoading in Lang.ComponentState) or (csDestroying in Lang.ComponentState) or
     (csLoading in Lang.Owner.ComponentState) or (csDestroying in Lang.Owner.ComponentState) then Exit;
  Changed := Lang.ComponentBindings.Count = 0;
  OldRoot := Lang.Owner.Name;
  for I := 0 to Lang.ComponentBindings.Count - 1 do
  begin
    B := TMyLangsBinding(Lang.ComponentBindings.Items[I]);
    if B.Component = Lang.Owner then OldRoot := B.LastName;
    if B.Component = nil then Changed := True
    else if B.LastName <> B.Component.Name then Changed := True;
  end;
  // Capture newly inserted objects before their first subsequent rename.
  for I := -1 to Lang.Owner.ComponentCount - 1 do
  begin
    if I = -1 then B := nil else
      if (Lang.Owner.Components[I] is TMyLangs) or
         (Lang.Owner.Components[I].Name = '') or
         (csDestroying in Lang.Owner.Components[I].ComponentState) then Continue;
    Deleted := True;
    for J := 0 to Lang.ComponentBindings.Count - 1 do
    begin
      B := TMyLangsBinding(Lang.ComponentBindings.Items[J]);
      if ((I = -1) and (B.Component = Lang.Owner)) or
         ((I >= 0) and (B.Component = Lang.Owner.Components[I])) then Deleted := False;
    end;
    if Deleted then Changed := True;
  end;
  if not Changed then Exit;

  NewTable := Lang.MemTableData;
  if NewTable <> '' then
  begin
    Helper := TDataManipulation.Create;
    try
      Table := TFDMemTable.Create(nil);
      try
        Helper.StrToMemTable(NewTable, Table);
        ValidateMyLangsTable(Table);
        Table.First;
        while not Table.Eof do
        begin
          OldPath := Table.FieldByName('Property').AsString;
          if not MapPath(OldPath, NewPath) then Table.Delete
          else
          begin
            if OldPath <> NewPath then
            begin
              Table.Edit;
              Table.FieldByName('Property').AsString := NewPath;
              Table.Post;
            end;
            Table.Next;
          end;
        end;
        NewTable := Helper.MemTableToStr(Table);
      finally Table.Free; end;
    finally Helper.Free; end;
  end;
  Lines := TStringList.Create;
  try
    Lines.Text := Lang.CompressedData;
    for I := Lines.Count - 1 downto 1 do
    begin
      if Lang.Delimiter = '' then raise EArgumentException.Create('MyLangs delimiter is empty.');
      P := Pos(Lang.Delimiter, Lines[I]);
      if P = 0 then raise EConvertError.Create('Invalid MyLangs translation row.');
      OldPath := Copy(Lines[I], 1, P - 1);
      if not MapPath(OldPath, NewPath) then Lines.Delete(I)
      else Lines[I] := NewPath + Copy(Lines[I], P, MaxInt);
    end;
    NewRuntime := Lines.Text;
  finally Lines.Free; end;
  // Decode/validate both representations before committing either one.
  if NewRuntime <> Lang.CompressedData then Lang.CompressedData := NewRuntime;
  Lang.MemTableData := NewTable;
  Lang.CaptureComponentBindings;
  Lang.Changed := True;
  Result := True;
end;

procedure TMyLangsDesignObserver.Synchronize(const Designer: IDesigner);
var I: Integer; Root: TComponent; Modified: Boolean;
begin
  if FBusy or (Designer = nil) then Exit;
  Root := Designer.Root;
  if not Assigned(Root) or (csLoading in Root.ComponentState) or
     (csDestroying in Root.ComponentState) then Exit;
  FBusy := True;
  try
    Modified := False;
    for I := 0 to Root.ComponentCount - 1 do
      if Root.Components[I] is TMyLangs then
        if SynchronizeMyLangs(TMyLangs(Root.Components[I])) then Modified := True;
    if Modified then Designer.Modified;
  finally FBusy := False; end;
end;

procedure TMyLangsDesignObserver.ItemDeleted(const ADesigner: IDesigner; AItem: TPersistent);
begin
  // TMyLangs.Notification marks deleted references. Do not touch a dying item.
  Enqueue(ADesigner);
end;
procedure TMyLangsDesignObserver.ItemInserted(const ADesigner: IDesigner; AItem: TPersistent);
begin Enqueue(ADesigner); end;
procedure TMyLangsDesignObserver.ItemsModified(const ADesigner: IDesigner);
begin Enqueue(ADesigner); end;
procedure TMyLangsDesignObserver.SelectionChanged(const ADesigner: IDesigner; const ASelection: IDesignerSelections);
begin Enqueue(ADesigner); end;
procedure TMyLangsDesignObserver.DesignerOpened(const ADesigner: IDesigner; AResurrecting: Boolean);
begin Enqueue(ADesigner); end;
procedure TMyLangsDesignObserver.DesignerClosed(const ADesigner: IDesigner; AGoingDormant: Boolean);
begin Cancel(ADesigner); end;

procedure PrepareStream(Lang: TMyLangs);
begin
  if EditorUpdateDepth = 0 then SynchronizeMyLangs(Lang);
end;

initialization
  ObserverObject := TMyLangsDesignObserver.Create;
  Observer := ObserverObject;
  RegisterDesignNotification(Observer);
  MyLangsPrepareStream := PrepareStream;
finalization
  MyLangsPrepareStream := nil;
  UnregisterDesignNotification(Observer);
  Observer := nil;
  ObserverObject := nil;
end.
