unit ToolsAPI;

// Test-only stand-in for IDE lookup. Never add this directory to Library Path.
// Production packages continue to compile against Embarcadero's real ToolsAPI.
interface

type
  IOTAEditor = interface
    ['{70EA2352-45A3-4578-AD73-38C3CD95AC85}']
  end;
  IOTASourceEditor = interface(IOTAEditor)
    ['{CBEE0E70-EC8F-456B-8EF2-B81B88C91238}']
    function GetFileName: string;
    property FileName: string read GetFileName;
  end;
  IOTAModule = interface
    ['{652EF124-B3E9-460B-BA45-D76CDDB60ABD}']
    function GetFileName: string;
    function GetModuleFileCount: Integer;
    function GetModuleFileEditor(Index: Integer): IOTAEditor;
    property FileName: string read GetFileName;
  end;
  IOTAModuleServices = interface
    ['{963871EF-1E93-4AA8-9FA9-2765E7AF3F73}']
    function GetCurrentModule: IOTAModule;
    property CurrentModule: IOTAModule read GetCurrentModule;
  end;

var
  BorlandIDEServices: IInterface;

implementation
end.
