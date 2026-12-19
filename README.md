# MyLangs — Multilingual localization for Delphi VCL applications

MyLangs provides the `TMyLangs` component for managing user-facing text in Delphi VCL forms from a single editor and switching languages at runtime. Define translations for captions, hints, text properties, string-list entries, and collection items while keeping one form design for all languages.

Developers supply the translations. The component discovers text properties, stores their translations, applies the selected language, and preserves translations when a component is renamed in the designer. For example, translations entered for `Button1.Caption` remain associated with that button after it is renamed to `btnSave`. Deleting the button and creating a different one with the same name does not transfer the old translations to the new object.

**Target environment:** Windows VCL, Delphi 12 and Delphi 13. Component palette: **MyComponents → TMyLangs**. License: [MIT](LICENSE).

## Features

- Discovers translatable properties through RTTI on the owner form and components directly owned by that form.
- Displays languages as columns and property paths as rows, with an Active selection for each row.
- Preserves other languages when adding, renaming, or deleting language columns.
- Refreshes the property list whenever the editor opens, adding new components, removing deleted ones, and retaining existing translations.
- Tracks component renames through IDE design notifications even when the MyLangs editor is closed.
- Stores translation and tracking data in the DFM, with optional MYL and CSV copies produced by the editor.
- Separates DCU/DCP/BPL output by Delphi SDK, target platform, and build configuration.

## Installation

### Using the CMD scripts

Place the project in a permanent directory. Before updating an existing installation, back up your DFM/MYL files and update all package files and subdirectories together. Close the Delphi IDE windows, then run:

```bat
_Install.cmd
```

The script builds the packages, validates the output files and BPL architecture, installs the appropriate packages, and configures the IDE Library Path and Browsing Path. The command window stays open when the operation finishes.

A single supported SDK is selected automatically. The scripts can also use the current `BDS` environment from a RAD Studio command prompt. To choose explicitly between multiple installations:

```bat
_Install.cmd -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\23.0"
_Install.cmd -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\37.0"
```

The first example selects Delphi 12; the second selects Delphi 13. Adjust the paths to match your installation. Administrator privileges may be required if you cannot write to the shared BPL directory. IDE settings are registered for the Windows user running the script.

The following command scripts are available:

| Script | Purpose |
|---|---|
| `_Install.cmd` | Builds, validates, deploys BPL files, and registers the design package in the IDE. |
| `_Build.cmd` | Builds packages and DCU/DCP output without changing IDE package registration. |
| `_Add-Paths.cmd` | Configures library and source browsing paths for the selected SDK and platform. |

All three scripts accept `-BdsRoot`, `-Platform All/Win32/Win64`, and `-Config Release/Debug`. The defaults are both Win32 and Win64 with the Release configuration. To preview path changes only, use `_Add-Paths.cmd -WhatIf`. Do not use `-SkipBuild` when installing updated source files: the packages need to be rebuilt.

### Using the IDE

1. Open [MyLangs.groupproj](MyLangs.groupproj) in the Delphi IDE you want to use.
2. Select Release or Debug and a package architecture that the IDE can load.
3. Build `MyLangs_RT` first, followed by `MyLangs_DT`.
4. Install only `MyLangs_DT`. The runtime package is loaded as a dependency and is not separately installed as a design package.

A 32-bit IDE loads a Win32 design BPL; a 64-bit IDE loads a Win64 design BPL. The application's target architecture is a separate choice: a 32-bit Delphi IDE can also produce Win64 runtime output for a 64-bit application. If the selected SDK does not provide Win64 `designide.dcp`, the CMD scripts build the Win64 runtime package without attempting an unsupported Win64 design package. When design support is available, the corresponding DT package is built as well.

There is no Delphi 13-only `VER370` compilation restriction. Package projects use the compiler of the IDE in which they are opened; automatic SDK detection and CMD installation support are provided for Delphi 12 and 13.

## Getting started

1. Drop a `TMyLangs` component onto your form. Using a separate MyLangs component for each form keeps its translations together.
2. Double-click the component to open the Settings editor.
3. Add language names in the Languages section, such as `Turkish` and `English`.
4. Enter translations in the language columns next to each property. The Active selection determines whether a row is included in the runtime translation data.
5. Optionally select `DefaultLanguage` in the Object Inspector. Its name must already exist in the Languages list.
6. Choose Save Data in the MyLangs editor, then Save All in Delphi.

When producing MYL/CSV copies with Save Data, keep the relevant form's source unit open and saved. The output location is obtained from the IDE's current source editor. Normal runtime translation does not require deploying the external MYL file to the user's machine: the data is stored in the DFM.

### Switching languages at runtime

```delphi
// Define the language and its translation column in the MyLangs editor first.
if not MyLangs1.ChangeLanguage('English') then
  ShowMessage('Could not apply the language. Check its definition and translation data.');
```

```delphi
// Selecting a default language does not immediately switch the current language.
MyLangs1.DefaultLanguage := 'Turkish';
MyLangs1.ChangeToDefaultLanguage;

// Reapply the original text captured from the form:
MyLangs1.ChangeLanguage('DefaultValue');
```

`DefaultValue` is a special name for selecting the original-text column; do not add it as a language. When a default language is configured, it is applied automatically during the component's runtime `Loaded` stage. Calling `ChangeLanguage` does not change the `DefaultLanguage` property.

If a ComboBox is used for language selection, handle the case where nothing is selected:

```delphi
procedure TForm1.ComboBox1Change(Sender: TObject);
begin
  if ComboBox1.ItemIndex < 0 then
    Exit;
  MyLangs1.ChangeLanguage(ComboBox1.Items[ComboBox1.ItemIndex]);
end;
```

You can populate the ComboBox from `MyLangs1.Languages`. An empty translation cell skips assignment for that property and leaves its current text unchanged. It does not automatically restore the original text.

## Technical architecture

### Runtime and design packages

| Unit/package | Responsibility |
|---|---|
| [MyLangsRT.pas](MyLangsRT.pas), `MyLangs_RT` | Component implementation, streaming, compression, language selection, and property assignment. The runtime package depends on `rtl` and `vcl`. |
| [uSettings.pas](uSettings.pas) | Property discovery, translation grid, reconciliation, MYL/CSV output, and runtime table generation. |
| [uLanguages.pas](uLanguages.pas), [uDataManipulation.pas](uDataManipulation.pas) | Language-column management and FireDAC JSON table transformations. |
| [uMyLangsDesignSync.pas](uMyLangsDesignSync.pas) | IDE notifications, rename tracking, deferred synchronization, and synchronization before saving. |
| [uMyLangsDTRegister.pas](uMyLangsDTRegister.pas), `MyLangs_DT` | Palette registration, component/property editors, and design-time integration. |

FireDAC, SQLite LocalSQL, and DesignIntf/ToolsAPI belong to the design package. Applying translations at runtime does not execute FireDAC queries or IDE services. If your application uses runtime packages, deploy the appropriate MyLangs_RT BPL and its dependencies built with the same Delphi version and architecture. Static linking is a separate deployment option.

### Property discovery and table structure

The editor uses `TRttiContext` to inspect readable published properties. It collects writable text properties named Caption or Hint, and properties whose names end in Text. `TStrings` entries and suitable properties of `TCollection` items become indexed property paths. A depth limit and a visited-object list prevent unbounded traversal of cyclic object relationships.

Example paths:

```text
Form1.Caption
btnSave.Caption
Memo1.Lines[0]
ComboBox1.Items[0]
StatusBar1.Panels[0].Text
```

The editable data is held in a FireDAC `TFDMemTable`:

| Field | Meaning |
|---|---|
| `rID` | Row identifier. |
| `Active` | Runtime export selection; rows with value `1` are included. |
| `Property` | Component/property path. |
| `DefaultValue` | Original text captured from the form. |
| `PropName`, `PropType`, `PropTypeKind` | Property name and RTTI type metadata. |
| One additional column per language | Translation for that language. |

Each time the editor opens, it rebuilds the current property list and matches old rows by property path to preserve translations and Active selections. Deleted properties disappear from the new list. Paths for renamed components are first reconciled using their component references. Language-schema transformations use separate datasets rather than emptying a table while an open query is reading it.

Runtime export reads directly from the supplied dataset. It does not change the SQL or field objects of the query bound to the grid, and it restores the source record position. During refresh, the previous JSON text is retained in an owned local snapshot so that replacing the component's data cannot leave a dangling string reference for the final comparison.

### DFM storage and external files

| Storage | Content |
|---|---|
| DFM `ComponentBindings` | Tracked component references and their last known names. |
| DFM `TranslationTable` | JSON text of the editable table, including inactive rows. |
| DFM `Data` | Compressed runtime translation table. |
| `*.MYL` | Editable table copy in FireDAC JSON format. |
| `*.CSV` | Text copy for inspecting or exporting the table. |

The runtime table header contains `Property`, `DefaultValue`, and the language names. Cells are separated by `Delimiter`, whose default value is `^@~`. The text is encoded as UTF-8, compressed with zlib, and held internally as hexadecimal text. To preserve compatibility with the original DFM format, writing `Data` compresses that hexadecimal text again and stores it as a binary property. Reading reverses these operations to recover the runtime table.

The public `CompressedData` property's getter and setter expose the **uncompressed table text**; compression is handled internally. `MemTableData` contains the editable JSON. Neither property needs to be changed directly for ordinary language selection.

MYL/CSV filenames are derived from the owner form class's unit name and the MyLangs component name, for example `uMain_MyLangs1.MYL`. Keep these copies with the form's sources. Automatic rename synchronization updates the DFM data but does not overwrite external MYL/CSV files. Use Save Data to refresh those copies. Changes to a unit's filename or location must also be reflected in the external files.

### Automatic component rename tracking

Tracking uses component identity rather than matching captions or guessing relationships between old and new names. `TMyLangsBinding` stores the component reference and its `LastName`. When a DFM is read again, Delphi resolves those references, so changes in process-local object addresses do not by themselves lose the tracking information.

1. An `IDesignNotification` observer in the design package receives designer-open and modification notifications.
2. It queues work instead of traversing component lists within the notification callback. A VCL timer with an approximately 50 ms interval processes the queue on the main thread.
3. If the reference is unchanged but the name differs, the relevant path prefixes are updated in both the runtime data and the editable table. Translation cells and Active values are preserved.
4. On deletion, `TComponent.Notification(opRemove)` clears the reference. A different object with the same name therefore does not inherit the deleted object's translations.
5. Reentrancy protection and an editor-update counter prevent synchronization from restarting during property discovery. Pending work for a closing designer is cancelled.
6. If the form is saved before the timer runs, the preparation hook used by `DefineProperties` completes synchronization before the custom data is written. Normal Delphi Save/Save All is sufficient.

You do not need to open the MyLangs editor after every rename. Open it to discover properties of newly added components and enter their translations. When migrating a very old form that stores its editable data only in a MYL file, load and save it once in the editor, then save the form. Renames performed before tracking was initialized cannot be inferred reliably.

### Applying a language at runtime

`ChangeLanguage` finds the language's column in the Languages list, decompresses the table, and validates the number of cells in each row before assigning values. It resolves the first path element against the owner form and its component list, with Application as a fallback. RTTI is used to traverse nested objects, resolve indexed `TStrings` and `TCollection` paths, and assign text to writable targets.

An unknown language, empty data/delimiter, or a row with missing columns can return `False`. Invalid properties, indexes, or read-only targets can raise exceptions. A `True` result does not guarantee that every target in the application was found: missing root components are skipped. There is no transaction-wide rollback for all property assignments.

## Output directories and project layout

```text
MyLangs/
  _Install.cmd, _Build.cmd, _Add-Paths.cmd
  MyLangs.groupproj
  MyLangs_RT.dpk / .dproj
  MyLangs_DT.dpk / .dproj
  *.pas, *.dfm, *.res             Component and editor sources
  Setup/Delphi/                  Shared build and installation scripts
  Lib/Studio23.0/Win32|Win64/Release|Debug/
  Lib/Studio37.0/Win32|Win64/Release|Debug/
  Bin/Studio23.0/Win32|Win64/Release|Debug/
  Bin/Studio37.0/Win32|Win64/Release|Debug/
  Demo/                          Sample application
  Tests/                         Regression programs
  Build/                         Generated logs, test output, and backups
```

`Studio23.0` identifies the Delphi 12 SDK; `Studio37.0` identifies Delphi 13. DCU and DCP files are written under Lib, while CMD builds stage BPL files under Bin. IDE builds use the selected SDK's shared BPL directory. Selecting Base in the IDE can create a Base output subdirectory; use Release/Debug for normal builds.

Do not share DCU/BPL files between Delphi versions or Win32/Win64 targets. Old DCUs are not needed in the source root. The scripts recreate required Build directories. Deleting Build also removes any installation rollback backups stored there.

## Scope and current limitations

- Property discovery and identity tracking cover the MyLangs owner form and components directly owned by it. Independent frame changes, copying components to other forms, and editing DFM files outside the IDE are outside this guarantee.
- Design notifications do not provide a runtime service for tracking Name changes made by application code.
- Collection and string-list paths contain indexes. Reordering entries is not guaranteed to preserve their semantic identity.
- New language fields are defined as `ftWideString(100)`; original-text and property-path fields are defined with a length of 300 characters. Review the table schema separately if longer text is required.
- The current table format does not support a cell containing the delimiter itself or a line break; export raises an explicit error. Memo content can be managed through separate `Lines[n]` rows.
- Empty language names, metadata names, control characters, double quotes, and colons are rejected. The editor also checks for delimiter use and duplicate language names.
- Manually importing an external MYL file replaces data. Back up the current form/data before importing an older copy.

## Tests and troubleshooting

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File .\Tests\Run-Tests.ps1 -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\23.0"
```

Five programs are built and run for each selected architecture: RuntimeTests, DataTests, EditorTests, DemoTests, and NotificationTests. Output is stored under `Build\Tests`. `Tests\Stubs` contains controlled IDE interfaces for the tests only; do not add it to the production Library Path.

Verified coverage includes Delphi 12 Win32 runtime/design package builds, Win64 runtime package builds, and ten successful runs of the five programs across both architectures. Tests cover Unicode, large data, 300 languages, DFM/MYL storage, name swaps, deletion/recreation, notification reentrancy, immediate saving, string lifetime, and painting a live grid. The user also confirmed rename preservation and isolation of a newly created component with a reused name in their own environment.

Delphi 13 support is retained in the same projects; a Delphi 13 IDE build/load was not separately verified on the development machine. Controlled notification tests do not represent every real IDE interaction.

| Location | Content |
|---|---|
| `Build\Setup\Logs` | Log of the most recent CMD build or installation task. |
| `Build\Studio23.0\Logs` or `Build\Studio37.0\Logs` | Per-package build logs. |
| `InstallBackup` / `PathBackup` under the corresponding SDK's Build directory | Previous BPL/registry state and library-path backups. |
| `%TEMP%\MyLangs-Editor-error.log` | Last editor stage and relevant property path when an error occurs. |

When reporting a problem, include the Delphi version, IDE architecture, target platform/configuration, the operation performed, and the newest relevant log entries.

## License and development note

The project is distributed under the [MIT license](LICENSE). The author and copyright notice in the license file are retained. The original development note states that AI tools and Stack Overflow answers were used during development.

## Screenshots

![image](https://github.com/user-attachments/assets/6df11289-d430-42b7-93b7-a4301343bce0)

![image](https://github.com/user-attachments/assets/235d4fc0-9530-4b35-b490-00607545899a)

![image](https://github.com/user-attachments/assets/e546bacc-eae7-4000-8c88-3f8d9e6e8a64)

![image](https://github.com/user-attachments/assets/b470bab1-2e7d-486b-881e-f1d3c6d453ee)

![image](https://github.com/user-attachments/assets/1589ab5a-17fe-4247-9995-be4dd0bf8ce8)

![image](https://github.com/user-attachments/assets/ef207279-e84f-4548-86f3-9ec6cdb7996c)
