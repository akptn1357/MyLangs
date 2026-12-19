unit DesignIntf;

// Test-only notification interface. Production uses the real IDE interface.
interface
uses System.Classes;

type
  IDesigner = interface
    ['{BDCD4DD7-5787-414A-8FC1-828E981F0305}']
    procedure Modified;
    function GetRoot: TComponent;
    property Root: TComponent read GetRoot;
  end;
  IDesignerSelections = interface
    ['{CC4CBEA4-0310-4CAB-AC99-0BA5328355E7}']
  end;
  IDesignNotification = interface
    ['{E8C9F739-5601-4ADD-9D95-594132D4CEFD}']
    procedure ItemDeleted(const ADesigner: IDesigner; AItem: TPersistent);
    procedure ItemInserted(const ADesigner: IDesigner; AItem: TPersistent);
    procedure ItemsModified(const ADesigner: IDesigner);
    procedure SelectionChanged(const ADesigner: IDesigner; const ASelection: IDesignerSelections);
    procedure DesignerOpened(const ADesigner: IDesigner; AResurrecting: Boolean);
    procedure DesignerClosed(const ADesigner: IDesigner; AGoingDormant: Boolean);
  end;

var RegisteredNotification: IDesignNotification;
procedure RegisterDesignNotification(const Value: IDesignNotification);
procedure UnregisterDesignNotification(const Value: IDesignNotification);

implementation
procedure RegisterDesignNotification(const Value: IDesignNotification);
begin RegisteredNotification := Value; end;
procedure UnregisterDesignNotification(const Value: IDesignNotification);
begin if RegisteredNotification = Value then RegisteredNotification := nil; end;
end.
