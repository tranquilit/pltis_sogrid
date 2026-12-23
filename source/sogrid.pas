{**********************************************************************
 Package pltis_sogrid.pkg
 This unit is based on package virtualtreesextra work from CodeTyphon Studio  (http://www.pilotlogic.com/)
***********************************************************************}

unit sogrid;

{$mode objfpc}{$H+}


interface

uses
  {$IFDEF windows}
  Windows,
  {$ENDIF}
  Classes,
  Controls,
  ComCtrls,
  VirtualTrees,
  math,
  SysUtils,
  SuperObject,
  Menus,
  Graphics,
  Clipbrd,
  LCLType,
  Dialogs,
  LMessages,
  StdCtrls,
  Types,
  TAGraph,
  TASources,
  TAChartUtils,
  mormot.core.base,
  mormot.core.variants,
  mormot.core.unicode,
  mormot.core.rtti,
  mormot.core.search,
  mormot.core.os,
  mormot.core.text,
  ugridchart,
  sogridcommon,
  ImgList;

type

  TSOGrid = class;

  TSONodesEvent = procedure(Sender: TSOGrid; Rows: ISuperObject) of object;

  TSOCompareNodesEvent = procedure(Sender: TSOGrid; Node1, Node2: ISuperObject; const Columns: Array of String;
    var Result: Integer) of object;

  TSOCanPasteEvent = function(Sender: TSOGrid;Row:ISuperObject):boolean of object;

  { TSOGridPopupMenuOptions }

  TSOGridPopupMenuOptions = class(TPersistent)
  private
    FGrid: TSOGrid;
    FImages: TCustomImageList;
    FAllowChart: Boolean;
    FAllowDataExport: Boolean;
    FShowAdvancedColumnsCustomize: Boolean;
    FAllowChartImageIndex: TImageIndex;
    FAllowDataExportImageIndex: TImageIndex;
    FShowAdvancedColumnsCustomizeImageIndex: TImageIndex;
    FFindTextImageIndex: TImageIndex;
    FFindNextImageIndex: TImageIndex;
    FCutToClipBoardImageIndex: TImageIndex;
    FCopyToClipBoardImageIndex: TImageIndex;
    FCopyCellToClipBoardImageIndex: TImageIndex;
    FCopySpecialToClipboardImageIndex: TImageIndex;
    FPasteImageIndex: TImageIndex;
    FDeleteRowsImageIndex: TImageIndex;
    FSelectAllRowsImageIndex: TImageIndex;
    FCustomizeColumnsImageIndex: TImageIndex;
    procedure SetImages(AValue: TCustomImageList);
  protected const
    DefaultImages = nil;
    DefaultAllowChart = False;
    DefaultAllowDataExport = False;
    DefaultShowAdvancedColumnsCustomize = False;
    DefaultAllowChartImageIndex = -1;
    DefaultAllowDataExportImageIndex = -1;
    DefaultShowAdvancedColumnsCustomizeImageIndex = -1;
    DefaultFindTextImageIndex = -1;
    DefaultFindNextImageIndex = -1;
    DefaultCutToClipBoardImageIndex = -1;
    DefaultCopyToClipBoardImageIndex = -1;
    DefaultCopyCellToClipBoardImageIndex = -1;
    DefaultCopySpecialToClipboardImageIndex = -1;
    DefaultPasteImageIndex = -1;
    DefaultDeleteRowsImageIndex = -1;
    DefaultSelectAllRowsImageIndex = -1;
    DefaultCustomizeColumnsImageIndex = -1;
  public
    constructor Create(aGrid: TSOGrid); reintroduce;
  published
    property Images: TCustomImageList read FImages write SetImages default DefaultImages;
    property AllowChart: Boolean read FAllowChart write FAllowChart default DefaultAllowChart;
    property AllowDataExport: Boolean read FAllowDataExport write FAllowDataExport default DefaultAllowDataExport;
    property ShowAdvancedColumnsCustomize: Boolean read FShowAdvancedColumnsCustomize write FShowAdvancedColumnsCustomize default DefaultShowAdvancedColumnsCustomize;
    property AllowChartImageIndex: TImageIndex read FAllowChartImageIndex write FAllowChartImageIndex default DefaultAllowChartImageIndex;
    property AllowDataExportImageIndex: TImageIndex read FAllowDataExportImageIndex write FAllowDataExportImageIndex default DefaultAllowDataExportImageIndex;
    property ShowAdvancedColumnsCustomizeImageIndex: TImageIndex read FShowAdvancedColumnsCustomizeImageIndex write FShowAdvancedColumnsCustomizeImageIndex default DefaultShowAdvancedColumnsCustomizeImageIndex;
    property FindTextImageIndex: TImageIndex read FFindTextImageIndex write FFindTextImageIndex default DefaultFindTextImageIndex;
    property FindNextImageIndex: TImageIndex read FFindNextImageIndex write FFindNextImageIndex default DefaultFindNextImageIndex;
    property CutToClipBoardImageIndex: TImageIndex read FCutToClipBoardImageIndex write FCutToClipBoardImageIndex default DefaultCutToClipBoardImageIndex;
    property CopyToClipBoardImageIndex: TImageIndex read FCopyToClipBoardImageIndex write FCopyToClipBoardImageIndex default DefaultCopyToClipBoardImageIndex;
    property CopyCellToClipBoardImageIndex: TImageIndex read FCopyCellToClipBoardImageIndex write FCopyCellToClipBoardImageIndex default DefaultCopyCellToClipBoardImageIndex;
    property CopySpecialToClipboardImageIndex: TImageIndex read FCopySpecialToClipboardImageIndex write FCopySpecialToClipboardImageIndex default DefaultCopySpecialToClipboardImageIndex;
    property PasteImageIndex: TImageIndex read FPasteImageIndex write FPasteImageIndex default DefaultPasteImageIndex;
    property DeleteRowsImageIndex: TImageIndex read FDeleteRowsImageIndex write FDeleteRowsImageIndex default DefaultDeleteRowsImageIndex;
    property SelectAllRowsImageIndex: TImageIndex read FSelectAllRowsImageIndex write FSelectAllRowsImageIndex default DefaultSelectAllRowsImageIndex;
    property CustomizeColumnsImageIndex: TImageIndex read FCustomizeColumnsImageIndex write FCustomizeColumnsImageIndex default DefaultCustomizeColumnsImageIndex;
  end;

  /// most used values on a chart
  TSOGridChartMostUsedValues = class(TPersistent)
  private
    fCount: Integer;
    fEnabled: Boolean;
  protected const
    DefaultCount = 10;
    DefaultEnabled = True;
  public
    constructor Create; reintroduce;
  published
    /// how many values will be used as the most used ones
    property Count: Integer read fCount write fCount default DefaultCount;
    /// enable/disable the use of it
    property Enabled: Boolean read fEnabled write fEnabled default DefaultEnabled;
  end;

  /// grid chart options for column chart
  TSOGridChartOptions = class(TPersistent)
  private
    fGrid: TSOGrid;
    fMaxLabelLength: Integer;
    fMostUsedValues: TSOGridChartMostUsedValues;
  protected const
    DefaultMaxLabelLength = 30;
  public
    constructor Create(aGrid: TSOGrid); reintroduce;
    destructor Destroy; override;
  published
    /// it determines the max length that a label can have
    property MaxLabelLength: Integer read fMaxLabelLength write fMaxLabelLength default DefaultMaxLabelLength;
    /// most used values on a chart source
    property MostUsedValues: TSOGridChartMostUsedValues read fMostUsedValues write fMostUsedValues;
  end;

  TSOGridFilterSort = (
    gfsMostUsedValues,
    gfsFirstValues
  );

  /// filter options for header popup menu
  TSOGridFilterOptions = class(TPersistent)
  private
    fGrid: TSOGrid;
    fFilters: TDocVariantData;
    fCaseInsensitive: Boolean;
    fClearAfterLoadingData: Boolean;
    fDisplayedCount: Integer;
    fEnabled: Boolean;
    fMaxCaptionLength: Integer;
    fSort: TSOGridFilterSort;
    fShowAutoFilters: Boolean;
  protected const
    DefaultDisplayedCount = 10;
    DefaultEnabled = False;
    DefaultCaseInsensitive = False;
    DefaultClearAfterLoadingData = False;
    DefaultMaxCaptionLength = 45;
    DefaultSort = gfsMostUsedValues;
    DownArrow = ' ↓';
  protected
    fMruFilters: TDocVariantData;
    /// clear DownArrow mark of all header columns
    procedure ClearHeaderArrows;
  public
    constructor Create(aGrid: TSOGrid); reintroduce;
    procedure AssignTo(aDest: TPersistent); override;
    /// it will add a new filter to the list of filters values and trigger it,
    // filtering the grid nodes by calling ApplyFilters
    // - use aCustom to add to the MRU list filters as well
    // - it returns the new item added
    function AddFilter(const aFieldName, aValue: RawUtf8; aCustom: Boolean = False): Variant;
    /// check if a filter exists
    function FilterExists(const aFieldName: RawUtf8; const aValue: string): Boolean;
    /// apply all filters
    // - it is allowed more than one filter for the first column that user started filtering;
    // the filter system will use an "OR" clause for all values chosen by the user
    // - for the second column filtered onwards, it will use an "AND" clause, combining to values from the first column
    procedure ApplyFilters;
    /// clear all filters
    procedure ClearFilters;
    procedure AddMruFilter(const aFieldName, aValue: RawUtf8);
    procedure RemoveMruFilter(const aFieldName, aValue: RawUtf8);
    function GetMruFiltersAsArrayOfString(const aFieldName: RawUtf8): TStringArray;
    /// filter table
    property Filters: TDocVariantData read fFilters;
    /// enable and show auto filters for user
    property ShowAutoFilters: Boolean read fShowAutoFilters write fShowAutoFilters;
  published
    property CaseInsensitive: Boolean read fCaseInsensitive write fCaseInsensitive default DefaultCaseInsensitive;
    /// used after call Grid.LoadData
    // - if it is TRUE, it will call ClearFilters, otherwise it will call ApplyFilters
    property ClearAfterLoadingData: Boolean read fClearAfterLoadingData write fClearAfterLoadingData default DefaultClearAfterLoadingData;
    /// how many menu items will be used to show filters
    property DisplayedCount: Integer read fDisplayedCount write fDisplayedCount default DefaultDisplayedCount;
    /// enable the use of filters
    property Enabled: Boolean read fEnabled write fEnabled default DefaultEnabled;
    /// it determines the max length a menu item caption can have
    property MaxCaptionLength: Integer read fMaxCaptionLength write fMaxCaptionLength default DefaultMaxCaptionLength;
    /// which order it will show the menu items
    property Sort: TSOGridFilterSort read fSort write fSort default DefaultSort;
  end;

  { TSOGridColumn }
  TSOGridColumn = class(TVirtualTreeColumn)
  private
    fAllowChart: Boolean;
    fAllowFilter: Boolean;
    FPropertyName: string;
    fChartSettings: RawUtf8;
    procedure SetPropertyName(const Value: string);
    function GetTitle: TCaption;
    procedure SetTitle(AValue: TCaption);
    function GetVisible: Boolean;
    procedure SetVisible(AValue: Boolean);
  protected const
    DefaultAllowChart = True;
    DefaultAllowFilter = True;
  protected
    fOriginal: Boolean; // from designtime
    property ChartSettings: RawUtf8 read fChartSettings write fChartSettings;
  public
    constructor Create(aCollection: TCollection); override;
    procedure Assign(Source: TPersistent); override;
  published
    /// allow to show a chart for this column
    property AllowChart: Boolean read fAllowChart write fAllowChart default DefaultAllowChart;
    /// allow use filter for this column, if Grid.FilterOptions.Enable is TRUE
    property AllowFilter: Boolean read fAllowFilter write fAllowFilter default DefaultAllowFilter;
    property Text: TCaption read GetTitle write SetTitle;
    property PropertyName: string read FPropertyName write SetPropertyName;
    property Visible: Boolean read GetVisible write SetVisible stored False;
  end;

  TSOHeaderPopupOption = (
    poOriginalOrder, // Show menu items in original column order as they were added to the tree.
    poAllowHideAll   // Allows to hide all columns, including the last one.
  );
  TSOHeaderPopupOptions = set of TSOHeaderPopupOption;

  TAddPopupItemType = (
    apNormal,
    apDisabled,
    apHidden
  );

  TAddHeaderPopupItemEvent = procedure(const Sender: TBaseVirtualTree; const Column: TColumnIndex;
    var Cmd: TAddPopupItemType) of object;
  TColumnChangeEvent = procedure(const Sender: TBaseVirtualTree; const Column: TColumnIndex; Visible: Boolean) of object;

  TSOMenuItem = TMenuItem;

  { TSOHeaderPopupMenu }

  TSOHeaderPopupMenu = class(TPopupMenu)
  private
    FOptions: TSOHeaderPopupOptions;
    FOnAddHeaderPopupItem: TAddHeaderPopupItemEvent;
    FOnColumnChange: TColumnChangeEvent;
  protected
    procedure DoAddHeaderPopupItem(const Column: TColumnIndex; out Cmd: TAddPopupItemType); virtual;
    procedure DoColumnChange(Column: TColumnIndex; Visible: Boolean); virtual;
    procedure OnMenuItemClick(Sender: TObject);
    procedure OnMenuShowAllClick(Sender: TObject);
    procedure OnMenuHideAllClick(Sender: TObject);
    procedure OnMenuRestoreClick(Sender: TObject);
    procedure OnMenuRemoveCustomColumnClick(aSender: TObject);
    procedure OnMenuFilterEnableClick(aSender: TObject);
    procedure OnMenuFilterClick(aSender: TObject);
    procedure OnMenuFilterClearClick(aSender: TObject);
    procedure OnMenuFilterCustomClick(aSender: TObject);
    procedure OnMenuFilterRemoveCustomClick(aSender: TObject);
  public
    procedure FillPopupMenu;
  published
    property Options: TSOHeaderPopupOptions read FOptions write FOptions default [];
    property OnAddHeaderPopupItem: TAddHeaderPopupItemEvent read FOnAddHeaderPopupItem write FOnAddHeaderPopupItem;
    property OnColumnChange: TColumnChangeEvent read FOnColumnChange write FOnColumnChange;
  end;

  { TSOStringEditLink }

  // Edit support classes.
  TSOStringEditLink = class;

  /// this class implements the base for an in-place edit control
  // - use it if you want to implement your own controls

  { TSOGridControl }

  TSOGridControl = class(TObject)
  private
  protected
    fInternal: TWinControl;
    fOwner: TWinControl;
    fIsReadOnly: Boolean;
    procedure SetIsReadOnly(AValue: Boolean); Virtual;
  public
    constructor Create(aOwner: TWinControl); reintroduce; virtual;
    destructor Destroy; override;
    /// access to the internal (generic) WinControl instance
    function Internal: TWinControl;
    /// set OnKeyDown event allowing grid to be in control
    procedure SetOnKeyDown(aEvent: TKeyEvent); virtual;
    /// set OnExit event allowing grid to be in control
    procedure SetOnExit(aEvent: TNotifyEvent); virtual;
    /// it returns the value edited by user
    function GetValue: Variant; virtual;
    /// it set the value from grid to the control
    procedure SetValue(const aValue: Variant); virtual;

    property IsReadOnly: Boolean read fIsReadOnly write SetIsReadOnly;
  end;

  /// control used for all String data type

  { TSOGridEditControl }

  TSOGridEditControl = class(TSOGridControl)
  protected
    procedure SetIsReadOnly(AValue: Boolean); override;
  public
    constructor Create(aOwner: TWinControl); override;
    function GetValue: Variant; override;
    procedure SetValue(const aValue: Variant); override;
    function Edit: TEdit;
  end;

  TSOStringEditLink = class(TInterfacedObject, IVTEditLink)
  private
    fControl: TSOGridControl;
    fGrid: TSOGrid;
    fNode: PVirtualNode;
    fColumn: Integer;
    fInitialValue: Variant;          // control value before any user change
    FTextBounds: TRect;              // Smallest rectangle around the text.
  protected
    procedure EditKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState); virtual;
    procedure EditExit(Sender: TObject); virtual;
    function NewControl: TSOGridControl; virtual;
  public
    destructor Destroy; override;
    property Grid: TSOGrid read fGrid;
    function BeginEdit: Boolean; stdcall;
    function CancelEdit: Boolean; stdcall;
    function EndEdit: Boolean; stdcall;
    function GetBounds: TRect; stdcall;
    function PrepareEdit(aTree: TBaseVirtualTree; aNode: PVirtualNode; aColumn: TColumnIndex): Boolean; stdcall;
    procedure ProcessMessage(var aMessage: TLMessage); stdcall;
    procedure SetBounds(R: TRect); stdcall;
  end;

  TSOGridExportFormatOption = (
    /// inherited types
    efoRtf,  // by ContentToRTF
    efoHtml, // by ContentToHTML
    efoText, // by ContentToText
    /// our custom types
    efoCsv,  // by ContentToCsv
    efoJson // by ContentToJson
  );

  TSOGridExportFormatOptions = set of TSOGridExportFormatOption;

  /// adapter for TSOGridExportFormatOption
  TSOGridExportFormatOptionAdapter = object
    /// convert enum to caption
    function EnumToCaption(const aValue: TSOGridExportFormatOption): string;
    /// convert caption to enum
    // - if aValue not found, it will return the first element
    function CaptionToEnum(const aValue: string): TSOGridExportFormatOption;
    /// convert all enums to strings
    // - you can customize elements using aCustom
    procedure EnumsToStrings(aDest: TStrings; const aCustom: TSOGridExportFormatOptions = [
      low(TSOGridExportFormatOption)..high(TSOGridExportFormatOption)]);
    /// convert file extension to enum
    // - if aValue not found, it will return the first element
    function ExtensionToEnum(const aValue: TFileName): TSOGridExportFormatOption;
    /// convert enum to save dialog filter
    function EnumToFilter(const aValue: TSOGridExportFormatOption): string;
  end;

  TSOGridTextSourceTypes = set of TVSTTextSourceType;

  /// adapter for TVSTTextSourceType
  TSOGridTextSourceTypeAdapter = object
    /// convert enum to caption
    function EnumToCaption(const aValue: TVSTTextSourceType): string;
    /// convert caption to enum
    // - if aValue not found, it will return the first element
    function CaptionToEnum(const aValue: string): TVSTTextSourceType;
    /// convert all enums to strings
    // - you can customize elements using aCustom
    procedure EnumsToStrings(aDest: TStrings; const aCustom: TSOGridTextSourceTypes = [tstAll, tstSelected]);
  end;

  TSOGridGetText = procedure(Sender: TBaseVirtualTree; Node: PVirtualNode;
    RowData, CellData: ISuperObject; Column: TColumnIndex; TextType: TVSTTextType;
    var CellText: string) of object;

  /// event that allow to validate the new value from user input
  // - aCurValue is the current value for the aColumn
  // - use it for check/change the aNewValue argument, before assign it, and/or abort the process
  TOnGridEditValidated = procedure(aSender: TSOGrid; aColumn: TSOGridColumn;
    const aCurValue: Variant; var aNewValue: Variant; var aAbort: Boolean) of object;

  /// event that allows change aNode.States after it was changed
  // - use it to force showing (or not) some node by seting aHandled=TRUE
  TOnGridNodeFiltering = procedure(aSender: TSOGrid; aNode: PVirtualNode; var aHandled: Boolean) of object;

  /// event that allows changing the chart's source values before sending to it
  TOnGridBeforeAddingChartSource = procedure(aSender: TSOGrid; aColumn: TSOGridColumn;
    var aX, aY: Double; var aLabel: string; var aColor: TColor) of object;

  /// event that allows naming the chart's title
  /// event that allows naming the chart's title
  TOnGridChartTitle = procedure(aSender: TSOGrid; aChart: TChart;
    aColumn: TSOGridColumn; var aFlags: TTisChartChangeFlags; var aChartTitle: string) of object;

  /// event that will fired if user changes something on the chart
  TOnGridChartChange = procedure(aSender: TSOGrid; aChart: TChart;
    aColumn: TSOGridColumn; var aFlags: TTisChartChangeFlags) of object;

  { TSOGrid }
  TSOGrid = class(TCustomVirtualStringTree,ISODataView)
  private
    FKeyFieldsList: Array of String;
    FOnBeforePaste: TSOCanPasteEvent;
    FOnCutToClipBoard: TNotifyEvent;
    FOnNodesDelete: TSONodesEvent;
    FOnSOCompareNodes: TSOCompareNodesEvent;
    FParentProperty: String;
    FSelectedAndTotalLabel: TLabel;
    FTextFound: boolean;
    FindDlg: TFindDialog;
    FZebraPaint: Boolean;
    fZebraLightness: Byte;
    ReplaceDialog: TReplaceDialog;

    FColumnToFind: integer;
    FStartSearchNode: PVirtualNode;
    FTextToFind: string;

    FData: ISuperObject;
    FItemDataOffset: integer;
    FOnGetText: TSOGridGetText;

    FPendingAppendObject:ISuperObject;

    fExportFormatOptions: TSOGridExportFormatOptions;
    fChartOptions: TSOGridChartOptions;
    fFilterOptions: TSOGridFilterOptions;
    fDefaultSettings: ISuperObject; // all default settings after load component
    fOnEditValidated: TOnGridEditValidated;
    fOnNodeFiltering: TOnGridNodeFiltering;
    fOnBeforeAddingChartSource: TOnGridBeforeAddingChartSource;
    fOnChartTitle: TOnGridChartTitle;
    fOnChartChange: TOnGridChartChange;
    FPopupMenuOptions: TSOGridPopupMenuOptions;
    function FocusedPropertyName: String;
    function GetData: ISuperObject;
    function GetFocusedColumnObject: TSOGridColumn;
    function GetFocusedRow: ISuperObject;
    function GetGridSettings: String;
    function GetKeyFieldsNames: String;
    function GetSettings: ISuperObject;

    procedure SetColumnToFind(AValue: integer);
    procedure SetData(const Value: ISuperObject);
    procedure SetFocusedColumnObject(AValue: TSOGridColumn);
    procedure SetFocusedRow(AValue: ISuperObject);
    procedure SetGridSettings(AValue: String);
    procedure SetKeyFieldsNames(AValue: String);
    procedure SetOnCutToClipBoard(AValue: TNotifyEvent);
    procedure SetOptions(const Value: TStringTreeOptions);
    function GetOptions: TStringTreeOptions;
    procedure SetParentProperty(AValue: String);
    procedure SetSelectedRows(AValue: ISuperObject);
    procedure SetSelectedAndTotalLabel(AValue: TLabel);
    procedure SetSettings(AValue: ISuperObject);

    procedure WMKeyDown(var Message: TLMKeyDown); message LM_KEYDOWN;


  protected
    const DefaultExportFormatOptions = [efoCsv, efoJson];
    procedure Loaded; override;

    property RootNodeCount stored False;
    property NodeDataSize;

    procedure WndProc(var Message: TLMessage); override;

    // after cell editing to set data in Superobject
    procedure DoNewText(Node: PVirtualNode; Column: TColumnIndex;
      const AText: string); override;

    procedure DoGetText(Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType; var CellText: string); override;
    procedure DoInitNode(ParentNode, Node: PVirtualNode;
      var InitStates: TVirtualNodeInitStates); override;
    function GetColumnClass: TVirtualTreeColumnClass; override;
    function GetOptionsClass: TTreeOptionsClass; override;
    function GetItemData(Node: PVirtualNode): Pointer;
    function DataLength: Integer;
    function IniSection: string;
    procedure DoFreeNode(Node: PVirtualNode); override;
    function DoCompare(Node1, Node2: PVirtualNode; Column: TColumnIndex): integer;
      override;

    /// fill the popup menu with items in runtime when grid gets focus, for deal with the data and grid itself
    // - each item will use the POPUP_ITEM_TAG public constant as its Tag value
    // - it is called in DoEnter
    procedure FillPopupMenu; virtual;
    /// clean the popup when lost focus, removing items inserted before
    // - each item that has the POPUP_ITEM_TAG public constant as its Tag value, will be removed
    // - it is called in DoExit
    procedure CleanPopupMenu; virtual;
    /// rows used by ContentToCsv and ContentToJson
    // - tstVisible returns only the rows not hidden by filters, in the display order
    function RowsForExport(aSource: TVSTTextSourceType): ISuperObject;

    //gestion affichage multiselection
    procedure DoBeforeCellPaint(aCanvas: TCanvas; aNode: PVirtualNode;
      aColumn: TColumnIndex; aCellPaintMode: TVTCellPaintMode;
  aCellRect: TRect; var aContentRect: TRect); override;
    procedure DoTextDrawing(var aPaintInfo: TVTPaintInfo; const aText: string;
      aCellRect: TRect; aDrawFormat: cardinal); override;

    procedure DoBeforeItemErase(aCanvas: TCanvas; aNode: PVirtualNode;
      const aItemRect: TRect; var aColor: TColor; var aEraseAction: TItemEraseAction); override;

    function FindText(Txt: string): PVirtualNode;
    procedure FindDlgFind(Sender: TObject);

    procedure DoFindText(Sender: TObject);
    procedure DoFindNext(Sender: TObject);
    procedure DoFindReplace(Sender: TObject);

    procedure DoUndoLastUpdate(Sender: TObject); virtual;
    procedure DoRevertRecord(Sender: TObject); virtual;
    procedure DoExport(Sender: TObject); virtual;
    procedure DoCopyToClipBoard(Sender: TObject); virtual;
    procedure DoCopyCellToClipBoard(Sender: TObject); virtual;
    procedure DoCopySpecialToClipboard({%H-}aSender: TObject); virtual;
    procedure DoCutToClipBoard(Sender: TObject); virtual;
    procedure DoDeleteRows(Sender: TObject); virtual;
    procedure DoPaste(Sender: TObject); virtual;
    procedure DoSelectAllRows(Sender: TObject); virtual;
    procedure DoPrint(Sender: TObject); virtual;
    procedure DoCustomizeColumns(Sender: TObject); virtual;
    procedure DoAdvancedCustomizeColumns(Sender: TObject); virtual;
    procedure DoShowChart(aSender: TObject); virtual;

    procedure DoExpandAll(Sender: TObject); virtual;
    procedure DoCollapseAll(Sender: TObject); virtual;


    property ColumnToFind: integer read FColumnToFind write SetColumnToFind;
    property TextToFind: string read FTextToFind write FTextToFind;
    property TextFound: boolean read FTextFound write FTextFound;

    procedure Notification(AComponent: TComponent; Operation: TOperation); override;

    function GetSelectedRows: ISuperObject;


    procedure DoAutoAdjustLayout(const AMode: TLayoutAdjustmentPolicy;
      const AXProportion, AYProportion: Double); override;

    procedure DoChange(Node: PVirtualNode); override;
    procedure DoEnter; override;
    procedure DoExit; override;
    /// called before open a context menu
    // - it will call Clean/FillPopupMenu, as some Captions translation should be done before show up
    procedure DoContextPopup(aMousePos: TPoint; var aHandled: Boolean); override;
    procedure DoHeaderMouseDown(aButton: TMouseButton; aShift: TShiftState; aX, aY: Integer); override;
    procedure DoEditValidated(const aColumn: TSOGridColumn; const aCurValue: Variant;
      var aNewValue: Variant; var aAbort: Boolean); virtual;
    function DoNodeFiltering(aNode: PVirtualNode): Boolean; virtual;
    procedure DoBeforeAddingChartSource(aColumn: TSOGridColumn; var aX, aY: Double;
      var aLabel: string; var aColor: TColor); virtual;
    procedure DoChartTitle(aChart: TChart; aColumn: TSOGridColumn; var aFlags: TTisChartChangeFlags); virtual;
    procedure DoChartFillSource(aChart: TChart; aSource: TListChartSource; var aFlags: TTisChartFillSourceFlags); virtual;
    procedure DoChartChange(aChart: TChart; var aFlags: TTisChartChangeFlags); virtual;
  public
    const POPUP_ITEM_TAG = 250;
  public
    /// default callback for naming all charts' title
    // - use this callback to set a global algorithm for all grids and its charts
    class var OnDefaultChartTitle: TOnGridChartTitle;
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure FixDesignFontsPPI(const ADesignTimePPI: Integer); override;
    procedure ScaleFontsPPI(const AToPPI: Integer; const AProportion: Double); override;

    function GetNodeSOData(Node: PVirtualNode): ISuperObject;
    procedure LoadData;
    property Data: ISuperObject read GetData write SetData;
    property ParentProperty: String read FParentProperty write SetParentProperty;
    property SelectedRows: ISuperObject read GetSelectedRows write SetSelectedRows;
    property FocusedRow:ISuperObject read GetFocusedRow write SetFocusedRow;
    function CheckedRows: ISuperObject;

    procedure SetFocusedRowNoClearSelection(AValue: ISuperObject; EnsureScrollIntoView: Boolean=False);

    function GetCellData(N: PVirtualNode; FieldName: string;
      Default: ISuperObject = nil): ISuperObject;
    function GetCellStrValue(N: PVirtualNode; FieldName: string;
      Default: string = ''): string;


    // returns list of nodes matching exactly this record pointer
    function NodesForData(sodata: ISuperObject): TNodeArray;
    // returns list of nodes matching the key fields (from grid's KeyFieldsNames property) of sodata
    function NodesForKey(sodata: ISuperObject): TNodeArray;
    function NodesForKeyStr(Keyname,Keyvalue: String): TNodeArray;

    // Append a list of rows to the Grid
    procedure AddRows(SOArray: ISuperObject;AllowDuplicates:Boolean=False);
    // Append rows, calling OnBeforePaste for each (to filter row or remove some properties...)
    procedure PasteRows(Rows: ISuperObject);

    // Delete a list of rows from the Grid
    procedure DeleteRows(SOArray: ISuperObject);

    // ask to delete the semected rows
    procedure DeleteSelectedRows;

    // Handle the default sort behavious
    procedure DoHeaderClickSort(HitInfo: TVTHeaderHitInfo);

    function DoCreateEditor(Node: PVirtualNode; Column: TColumnIndex
      ): IVTEditLink; override;

    // redraw the rows matching this record
    procedure InvalidateFordata(sodata: ISuperObject);
    procedure Clear; override;

    // sort columns headers collection based on manual positioning
    procedure ReorderColumns;

    procedure Customize;

    // SODatasource events handling
    procedure NotifyChange(EventType:TSODataEvent;Row:ISuperObject;OldValues,NewValues:ISuperObject);
    property FocusedColumnObject:TSOGridColumn read GetFocusedColumnObject write SetFocusedColumnObject;

    // sauvegarde et restauration des customisations utilisateurs
    property Settings: ISuperObject read GetSettings write SetSettings;
    procedure SaveSettingsToIni(inifilename: string);
    procedure LoadSettingsFromIni(inifilename: string);

    function FindColumnByPropertyName(propertyname: string): TSOGridColumn;
    function FindColumnByIndex(const aIndex: TColumnIndex): TSOGridColumn;

    function IsVisibleColumnByPropertyName(const aPropertyName: String): Boolean;

    //Ajouter les colonnes en s'inspirant du contenu Data
    procedure CreateColumnsFromData(FitWidth,AppendMissingAsHidden: Boolean);

    /// export Data to CSV format
    function ContentToCsv(aSource: TVSTTextSourceType; const aSeparator: string = ';';
      aColumnsVisibleOnly: Boolean = True; aColumnsTranslated: Boolean = True): RawUtf8;
    /// export Data to JSON format
    function ContentToJson(aSource: TVSTTextSourceType; aColumnsVisibleOnly: Boolean = True): RawUtf8;
    /// export data
    // - it will export using the format that matchs to aFileName extension
    // - if extension do not exist in ExportFormatOptions, it will use OnExportCustomContent event to get the content
    // - use aSelection as tstAll to export all nodes - default
    // - use aSelection as tstSelected to export only selected nodes
    procedure ExportData(const aFileName: TFileName; const aSelection: TVSTTextSourceType = tstAll);
    // Creates a temporary CSV file and open it in the default app
    procedure ExportExcel(Prefix:String='';Selection: TVSTTextSourceType=tstAll; Separator:Char=',');

    // Force refresh the "Selected / Total : %d/%d" label
    procedure UpdateSelectedAndTotalLabel;

    /// it returns the filter for the Save Dialog, when user wants to export data
    // - it will add file filters based on ExportFormatOptions property values
    // - you can override this method to customize default filters
    function GetExportDialogFilter: string; virtual;
    /// it restore original settings from original design
    procedure RestoreSettings;
  published
    property OnGetText: TSOGridGetText read FOnGetText write FOnGetText;

    property OnCutToClipBoard: TNotifyEvent read FOnCutToClipBoard write SetOnCutToClipBoard;
    property OnBeforePaste: TSOCanPasteEvent read FOnBeforePaste write FOnBeforePaste;
    property OnNodesDelete: TSONodesEvent read FOnNodesDelete write FOnNodesDelete;

    property PopupMenuOptions: TSOGridPopupMenuOptions read FPopupMenuOptions write FPopupMenuOptions;

    property KeyFieldsList: TStringDynArray read FKeyFieldsList;
    property KeyFieldsNames: String read GetKeyFieldsNames write SetKeyFieldsNames;

    property OnSOCompareNodes: TSOCompareNodesEvent read FOnSOCompareNodes write FOnSOCompareNodes;

    property GridSettings: String read GetGridSettings write SetGridSettings stored False;
    property ExportFormatOptions: TSOGridExportFormatOptions
      read fExportFormatOptions write fExportFormatOptions default DefaultExportFormatOptions;
    property ChartOptions: TSOGridChartOptions read fChartOptions write fChartOptions;
    property FilterOptions: TSOGridFilterOptions read fFilterOptions write fFilterOptions;
    property OnEditValidated: TOnGridEditValidated
      read fOnEditValidated write fOnEditValidated;
    /// event that allows change aNode.States after it was changed
    // - use it to force showing (or not) some node
    property OnNodeFiltering: TOnGridNodeFiltering read fOnNodeFiltering write fOnNodeFiltering;
    /// event that allows changing the chart's source values before sending to it
    property OnBeforeAddingChartSource: TOnGridBeforeAddingChartSource read fOnBeforeAddingChartSource write fOnBeforeAddingChartSource;
    /// event that allows naming the chart's name
    property OnChartTitle: TOnGridChartTitle read fOnChartTitle write fOnChartTitle;
    /// event that will fired if user changes something on the chart
    property OnChartChange: TOnGridChartChange read fOnChartChange write fOnChartChange;
    //inherited properties
    property Action;
    property Align;
    property Alignment;
    property Anchors;
    property AnimationDuration;
    property AutoExpandDelay;
    property AutoScrollDelay;
    property AutoScrollInterval;
    property Background;
    property BackgroundOffsetX;
    property BackgroundOffsetY;
    property BiDiMode;
    property BorderSpacing;
    property BorderStyle default bsSingle;
    property BottomSpace;
    property ButtonFillMode;
    property ButtonStyle;
    property BorderWidth;
    property ChangeDelay;
    property CheckImageKind;
    property ClipboardFormats;
    property Color;
    property Colors;
    property Constraints;
    property DefaultNodeHeight;
    property DefaultPasteMode;
    //property DefaultText;
    property DragCursor;
    property DragHeight;
    property DragKind;
    property DragImageKind;
    property DragMode;
    property DragOperations;
    property DragType default dtVCL;
    property DragWidth;
    property DrawSelectionMode;
    property EditDelay;
    property Enabled;
    property Font;
    property Header;
    property HintMode;
    property HotCursor;
    property Images;
    property IncrementalSearch;
    property IncrementalSearchDirection;
    property IncrementalSearchStart;
    property IncrementalSearchTimeout;
    property Indent;
    property LineMode;
    property LineStyle;
    property Margin;
    property NodeAlignment;
    property ParentBiDiMode;
    property ParentColor default False;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ScrollBarOptions;
    property SelectedAndTotalLabel: TLabel read FSelectedAndTotalLabel write SetSelectedAndTotalLabel;
    property SelectionBlendFactor;
    property SelectionCurveRadius;
    property ShowHint;
    property StateImages;
    property TabOrder;
    property TabStop default True;
    property TextMargin;
    property TreeOptions: TStringTreeOptions read GetOptions write SetOptions;
    property Visible;
    property WantTabs;

    property OnAdvancedHeaderDraw;
    property OnAfterAutoFitColumns;
    property OnAfterCellPaint;
    property OnAfterGetMaxColumnWidth;
    property OnAfterItemErase;
    property OnAfterItemPaint;
    property OnAfterPaint;
    property OnBeforeAutoFitColumns;
    property OnBeforeCellPaint;
    property OnBeforeGetMaxColumnWidth;
    property OnBeforeItemErase;
    property OnBeforeItemPaint;
    property OnBeforePaint;
    property OnCanSplitterResizeColumn;
    property OnChange;
    property OnChecked;
    property OnChecking;
    property OnClick;
    property OnCollapsed;
    property OnCollapsing;
    property OnColumnClick;
    property OnColumnDblClick;
    property OnColumnResize;
    property OnCompareNodes;
    property OnContextPopup;
    property OnCreateDataObject;
    property OnCreateDragManager;
    property OnCreateEditor;
    property OnDblClick;
    property OnDragAllowed;
    property OnDragOver;
    property OnDragDrop;
    property OnDrawText;
    property OnEditCancelled;
    property OnEdited;
    property OnEditing;
    property OnEndDock;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnExpanded;
    property OnExpanding;
    property OnFocusChanged;
    property OnFocusChanging;
    property OnFreeNode;
    property OnGetCellIsEmpty;
    property OnGetCursor;
    property OnGetHeaderCursor;
    property OnPaintText;
    property OnGetHelpContext;
    property OnGetImageIndex;
    property OnGetImageIndexEx;
    property OnGetImageText;
    property OnGetHint;
    property OnGetLineStyle;
    property OnGetPopupMenu;
    property OnGetUserClipboardFormats;
    property OnHeaderClick;
    property OnHeaderDblClick;
    property OnHeaderDragged;
    property OnHeaderDraggedOut;
    property OnHeaderDragging;
    property OnHeaderDraw;
    property OnHeaderDrawQueryElements;
    property OnHeaderMouseDown;
    property OnHeaderMouseMove;
    property OnHeaderMouseUp;
    property OnHotChange;
    property OnIncrementalSearch;
    property OnInitChildren;
    property OnInitNode;
    property OnKeyAction;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnLoadNode;
    property OnMeasureItem;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnNewText;
    property OnNodeCopied;
    property OnNodeCopying;
    property OnNodeMoved;
    property OnNodeMoving;
    property OnPaintBackground;
    property OnRenderOLEData;
    property OnResetNode;
    property OnResize;
    property OnSaveNode;
    property OnScroll;
    property OnShortenString;
    property OnShowScrollbar;
    property OnStartDock;
    property OnStartDrag;
    property OnStateChange;
    property OnStructureChange;
    property OnUpdating;

    property ZebraPaint:Boolean read FZebraPaint write FZebraPaint stored True default False ;
  end;

  TWidgetHelper = class helper for TWinControl
  public
    procedure SetFocusSafe;
  end;

  resourcestring
    GSConst_NoRecordFind = 'No more record found for "%s"';
    GSConst_PrintOn = 'Printed on';
    GSConst_Page = 'Page';
    GSConst_Confirmation = 'Confirm';
    GSConst_UndoLastUpdate = 'Undo last change';
    GSConst_RevertRecord = 'Revert to initial record';
    GSConst_Find = 'Search...';
    GSConst_FindNext = 'Find next';
    GSConst_FindReplace = 'Find and replace...';
    GSConst_Copy = 'Copy';
    GSConst_CopyCell = 'Copy cell';
    GSConst_CopySpecial = 'Copy special...';
    GSConst_Cut = 'Cut';
    GSConst_Paste = 'Paste';
    GSConst_Insert = 'Insert';
    GSConst_Delete = 'Delete';
    GSConst_DeleteRows = 'Delete selected rows';
    GSConst_ConfDeleteRow = 'Confirm the deletion of the %d selected rows ?';
    GSConst_SelectAll = 'Select all rows';
    GSConst_ExportSelected = 'Export selected rows to file...';
    GSConst_ExportAll = 'Export all rows to file...';
    GSConst_Print = 'Print...';
    GSConst_ExpandAll = 'Expand all';
    GSConst_CollapseAll = 'Collapse all';
    GSConst_CustomizeColumns = 'Customize columns...';
    GSConst_AdvancedCustomizeColumns = 'Advanced customize of table...';
    GSConst_ShowHideColumns = 'Show/hide columns';
    GSConst_ShowAllColumns = 'Show all columns';
    GSConst_HideAllColumns = 'Hide all columns';
    GSConst_RestoreDefaultColumns = 'Restore default columns';
    GSConst_RemoveCustomColumn = 'Remove custom column';
    GSConst_GridFilterClear = 'Clear filter';
    GSConst_GridFilterCustomExpression = 'Custom expression';
    GSConst_GridFilterCustomExpressionCaption = 'Type a custom expression:'#13'(you can add "*" at the beginning and/or end for partial match)';
    GSConst_GridFilterCustomExpressionRemove = 'Remove custom expression';
    GSConst_GridFilterClearAll = 'Clear all filters';
    GSConst_GridFilterEnabled = 'Enable AutoFilter';
    GSConst_GridChartShow = 'Show chart';
    GSConst_GridChartOthersLabel = 'Others';


procedure Translate(const aDirectory, aLang: string);

implementation

uses soutils, soclipbrd, base64, IniFiles, LCLIntf, messages, forms,
  LCLTranslator, GraphUtil, variants, tisstrings, sogrideditor, ucopyspecial;

// appel "inline" non integre : information du compilateur, sans action possible
// - a laisser apres ce "uses" : la reference circulaire avec sogrideditor annule une directive placee avant
{$warn 6058 off}
{$warn 5089 off}

type
  TSOItemData = record
    JSONData: ISuperObject;
  end;
  PSOItemData = ^TSOItemData;

procedure Translate(const aDirectory, aLang: string);
var
  vDir: TFileName;
begin
  vDir := IncludeTrailingPathDelimiter(aDirectory);
  TranslateUnitResourceStringsEx(
    aLang, vDir, 'sogrid.po', 'sogrid');
end;

// PropertyName is a path (e.g. 'host.name')
// - if the path leads to nothing, it is used as a plain key: superobject can't
// parse some names, such as those having spaces
function RowField(const aRow: ISuperObject; const aName: string): ISuperObject;
var
  vName: UnicodeString;
begin
  result := nil;
  if (aRow = nil) or (aRow.AsObject = nil) then
    Exit;
  vName := UTF8Decode(aName);
  result := aRow.O[vName];
  if result = nil then
    result := aRow.AsObject[vName];
end;

function RowFieldText(const aRow: ISuperObject; const aName: string): string;
var
  vField: ISuperObject;
begin
  vField := RowField(aRow, aName);
  if vField <> nil then
    result := UTF8Encode(vField.AsString)
  else
    result := '';
end;

// write the value at the same place where RowField() reads it
procedure SetRowField(const aRow: ISuperObject; const aName: string; const aValue: ISuperObject);
var
  vName, vPath: UnicodeString;
  vParent: ISuperObject;
  i: Integer;
begin
  if (aRow = nil) or (aRow.AsObject = nil) then
    Exit;
  vName := UTF8Decode(aName);
  if (aRow.O[vName] = nil) and (aRow.AsObject[vName] <> nil) then
    aRow.AsObject[vName] := aValue
  else
  begin
    // superobject can't write below a null value: turn it into an object
    for i := 2 to Length(vName) - 1 do
      if vName[i] = '.' then
      begin
        vPath := Copy(vName, 1, i - 1);
        vParent := aRow.O[vPath];
        if (vParent <> nil) and (vParent.DataType = stNull) then
          aRow.O[vPath] := TSuperObject.Create(stObject);
      end;
    aRow.O[vName] := aValue;
  end;
end;

{ TSOGridChartMostUsedValues }

constructor TSOGridChartMostUsedValues.Create;
begin
  inherited Create;
  fCount := DefaultCount;
  fEnabled := DefaultEnabled;
end;

{ TSOGridChartOptions }

constructor TSOGridChartOptions.Create(aGrid: TSOGrid);
begin
  inherited Create;
  fGrid := aGrid;
  fMaxLabelLength := DefaultMaxLabelLength;
  fMostUsedValues := TSOGridChartMostUsedValues.Create;
end;

destructor TSOGridChartOptions.Destroy;
begin
  fMostUsedValues.Free;
  inherited Destroy;
end;

{ TSOGridFilterOptions }

procedure TSOGridFilterOptions.ClearHeaderArrows;
var
  v1: Integer;
  vColumn: TVirtualTreeColumn;
begin
  for v1 := 0 to fGrid.Header.Columns.Count-1 do
  begin
    vColumn := fGrid.Header.Columns[v1];
    vColumn.Text := StringReplace(vColumn.Text, DownArrow, '', [rfReplaceAll]);
  end;
end;

constructor TSOGridFilterOptions.Create(aGrid: TSOGrid);
begin
  inherited Create;
  fGrid := aGrid;
  fFilters.InitArray([], JSON_FAST_FLOAT);
  fMruFilters.InitArray([], JSON_FAST_FLOAT);
  fCaseInsensitive := DefaultCaseInsensitive;
  fDisplayedCount := DefaultDisplayedCount;
  fEnabled := DefaultEnabled;
  fMaxCaptionLength := DefaultMaxCaptionLength;
  fSort := DefaultSort;
end;

procedure TSOGridFilterOptions.AssignTo(aDest: TPersistent);
begin
  if aDest is TSOGridFilterOptions then
  begin
    with TSOGridFilterOptions(aDest) do
    begin
      fFilters.Reset;
      if not self.fFilters.IsVoid then
        fFilters.InitCopy(Variant(self.fFilters), JSON_[mDefault]);
      fMruFilters.Reset;
      if not self.fMruFilters.IsVoid then
        fMruFilters.InitCopy(Variant(self.fMruFilters), JSON_[mDefault]);
      CaseInsensitive := self.CaseInsensitive;
      DisplayedCount := self.DisplayedCount;
      Enabled := self.Enabled;
      Sort := self.Sort;
    end;
  end
  else
    inherited AssignTo(aDest);
end;

function TSOGridFilterOptions.AddFilter(const aFieldName, aValue: RawUtf8;
  aCustom: Boolean): Variant;
begin
  result := _ObjFast(['field', aFieldName, 'value', aValue]);
  fFilters.AddItem(result);
  if aCustom then
    fGrid.FilterOptions.AddMruFilter(aFieldName, aValue);
  fGrid.FilterOptions.ApplyFilters;
end;

function TSOGridFilterOptions.FilterExists(const aFieldName: RawUtf8;
  const aValue: string): Boolean;
var
  vObj: PDocVariantData;
  vTest: TDocVariantData;
begin
  result := False;
  vTest.InitFast(dvObject);
  vTest.U['field'] := aFieldName;
  vTest.S['value'] := aValue;
  for vObj in fFilters.Objects do
  begin
    if vObj^.Equals(vTest) then
    begin
      result := True;
      break;
    end;
  end;
end;

procedure TSOGridFilterOptions.ApplyFilters;

  function IsMatching(const aPattern, aText: RawUtf8): Boolean;
  var
    vJson: TDocVariantData;
    vItem: PVariant;
  begin
    result := False;
    if vJson.InitJson(aText, JSON_FAST_FLOAT) and (vJson.Kind = dvArray) then
    begin
      for vItem in vJson.Items do
      begin
        if IsMatch(aPattern, VariantToUtf8(vItem^), fGrid.FilterOptions.CaseInsensitive) then
        begin
          result := True;
          Break;
        end;
      end;
    end
    else if IsMatch(aPattern, aText, fGrid.FilterOptions.CaseInsensitive) then
      result := True;
  end;

  // values of a same column are combined with OR
  function IsColumnMatching(const aField: RawUtf8; const aData: ISuperObject): Boolean;
  var
    vObj: PDocVariantData;
    vText: RawUtf8;
  begin
    result := False;
    vText := RowFieldText(aData, aField);
    for vObj in fFilters.Objects do
      if (vObj^.U['field'] = aField) and IsMatching(vObj^.U['value'], vText) then
        Exit(True);
  end;

  // columns are combined with AND
  function IsRowMatching(const aData: ISuperObject): Boolean;
  var
    vObj: PDocVariantData;
  begin
    result := True;
    for vObj in fFilters.Objects do
      if (fGrid.FindColumnByPropertyName(vObj^.U['field']) <> nil) and
        not IsColumnMatching(vObj^.U['field'], aData) then
        Exit(False);
  end;

  // add an DownArrow in header column text, if there are filters for this column
  procedure AddHeaderArrows;
  var
    vObj: PDocVariantData;
    vColumn: TSOGridColumn;
  begin
    for vObj in fFilters.Objects do
    begin
      vColumn := fGrid.FindColumnByPropertyName(vObj^.U['field']);
      if (vColumn <> nil) and (Pos(DownArrow, vColumn.Text) = 0) then
      begin
        vColumn.Text := vColumn.Text + DownArrow;
        fShowAutoFilters := True;
      end;
    end;
  end;

var
  vData: ISuperObject;
  vNode: PVirtualNode;
  vAutoOptions: TVTAutoOptions;
begin
  ClearHeaderArrows;
  vNode := fGrid.GetFirst;
  if vNode <> nil then
    AddHeaderArrows;
  // filtering doesn't change the order, so avoid a useless sort in EndUpdate
  vAutoOptions := fGrid.TreeOptions.AutoOptions;
  fGrid.TreeOptions.AutoOptions := vAutoOptions - [toAutoSort];
  fGrid.BeginUpdate;
  try
    while vNode <> nil do
    begin
      vData := fGrid.GetNodeSOData(vNode);
      if Assigned(vData) and not fGrid.DoNodeFiltering(vNode) then
        fGrid.IsVisible[vNode] := IsRowMatching(vData);
      // hidden rows must not be deleted, copied or exported with the selection
      if not fGrid.IsVisible[vNode] then
        fGrid.Selected[vNode] := False;
      vNode := fGrid.GetNext(vNode);
    end;
  finally
    fGrid.EndUpdate;
    fGrid.TreeOptions.AutoOptions := vAutoOptions;
  end;
  fGrid.Invalidate;
  if (fGrid.FocusedNode = nil) or not (vsVisible in fGrid.FocusedNode^.States) then
  begin
    fGrid.ClearSelection;
    fGrid.FocusedNode := fGrid.GetFirstVisible;
    fGrid.Selected[fGrid.FocusedNode] := True;
  end;
end;

procedure TSOGridFilterOptions.ClearFilters;
begin
  fFilters.Clear;
  ApplyFilters;
end;

procedure TSOGridFilterOptions.AddMruFilter(const aFieldName, aValue: RawUtf8);
var
  vObj: PDocVariantData;
  vNewObj: Variant;
  vStr: string;
begin
  vStr := Utf8ToString(aValue);
  for vObj in fMruFilters.Objects do
  begin
    if vObj^.U['field'] = aFieldName then
    begin
      if (fCaseInsensitive and SameText(vObj^.S['value'], vStr))
        or (not fCaseInsensitive and SameStr(vObj^.S['value'], vStr)) then
        Exit;
    end;
  end;
  vNewObj := _ObjFast(['field', aFieldName, 'value', aValue]);
  fMruFilters.AddItem(vNewObj);
end;

procedure TSOGridFilterOptions.RemoveMruFilter(const aFieldName, aValue: RawUtf8);
begin
  fMruFilters.DeleteByValue(_ObjFast(['field', aFieldName, 'value', aValue]), fCaseInsensitive);
end;

function TSOGridFilterOptions.GetMruFiltersAsArrayOfString(
  const aFieldName: RawUtf8): TStringArray;
var
  vObj: PDocVariantData;
begin
  SetLength(result, 0);
  for vObj in fMruFilters.Objects do
  begin
    if vObj^.U['field'] = aFieldName then
    begin
      SetLength(result, Length(result) + 1);
      result[Length(result)-1] := vObj^.S['value'];
    end;
  end;
end;

{ TSOGridColumn }

procedure TSOGridColumn.SetPropertyName(const Value: string);
begin
  if FPropertyName = Value then
    exit;
  if (Text = '') or (Text = FPropertyName) then
    Text := Value;
  FPropertyName := Value;
end;

function TSOGridColumn.GetTitle: TCaption;
begin
  Result := GetText();
end;

procedure TSOGridColumn.SetTitle(AValue: TCaption);
begin
  SetText(AValue);
end;

function TSOGridColumn.GetVisible: Boolean;
begin
  Result := coVisible in Self.Options;
end;

procedure TSOGridColumn.SetVisible(AValue: Boolean);
begin
  if  AValue = (coVisible in Self.Options) then
    Exit;

  if AValue then
    Self.Options := Self.Options + [coVisible]
  else
    Self.Options := Self.Options - [coVisible];
end;

constructor TSOGridColumn.Create(aCollection: TCollection);
begin
  inherited Create(aCollection);
  Options := Options + [coWrapCaption];
  fAllowChart := DefaultAllowChart;
  fAllowFilter := DefaultAllowFilter;
end;

procedure TSOGridColumn.Assign(Source: TPersistent);
begin
  if Source is TSOGridColumn then
  begin
    inherited Assign(Source);
    PropertyName:=TSOGridColumn(Source).PropertyName;
  end
  else
    inherited Assign(Source);
end;

type
  TVirtualTreeCast = class(TBaseVirtualTree); // Necessary to make the header accessible.

//----------------- TSOHeaderPopupMenu. ---------------------------------------------------------------------------------

procedure TSOHeaderPopupMenu.DoAddHeaderPopupItem(const Column: TColumnIndex; out Cmd: TAddPopupItemType);

begin
  Cmd := apNormal;
  if Assigned(FOnAddHeaderPopupItem) then
    FOnAddHeaderPopupItem(TVirtualTreeCast(PopupComponent), Column, Cmd);
end;


procedure TSOHeaderPopupMenu.DoColumnChange(Column: TColumnIndex; Visible: Boolean);

begin
  if Assigned(FOnColumnChange) then
    FOnColumnChange(TVirtualTreeCast(PopupComponent), Column, Visible);
end;


procedure TSOHeaderPopupMenu.OnMenuItemClick(Sender: TObject);
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
    with TSOMenuItem(Sender),
      TVirtualTreeCast(PopupComponent).Header.Columns.Items[Tag] do
    begin
      if Checked then
        Options := Options - [coVisible]
      else
        Options := Options + [coVisible];

       DoColumnChange(TSOMenuItem(Sender).Tag, not Checked);
    end;
end;

procedure TSOHeaderPopupMenu.OnMenuShowAllClick(Sender: TObject);
var
  i: Integer;
  vGrid: TSOGrid;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    vGrid := PopupComponent as TSOGrid;
    with vGrid.Header.Columns do
    begin
      for i := 0 to Count-1 do
      if not (coVisible in Items[i].Options) then
      begin
        Items[i].Options := Items[i].Options + [coVisible];
        DoColumnChange(i, True);
      end;
    end;
    vGrid.Invalidate; // needed it, at least for MacOS
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuHideAllClick(Sender: TObject);
var
  i: Integer;
  vGrid: TSOGrid;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vGrid := PopupComponent as TSOGrid;
      with vGrid.Header.Columns do
      begin
        for i := 0 to Count-1 do
        if coVisible in Items[i].Options then
        begin
          Items[i].Options := Items[i].Options - [coVisible];
          DoColumnChange(i, False);
        end;
      end;
      vGrid.Invalidate; // needed it, at least for MacOS
    end;
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuRestoreClick(Sender: TObject);
begin
  TSOGrid(PopupComponent).RestoreSettings;
end;

procedure TSOHeaderPopupMenu.OnMenuRemoveCustomColumnClick(aSender: TObject);
var
  vGrid: TSOGrid;
  vItem: TMenuItem;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vGrid := PopupComponent as TSOGrid;
      vItem := aSender as TMenuItem;
      vGrid.Header.Columns.Delete(vItem.Tag);
      if vGrid.Header.Columns.IsValidColumn(vItem.Tag) then
        vGrid.FocusedColumn := vItem.Tag
      else if vGrid.Header.Columns.GetLastVisibleColumn >= 0 then
        vGrid.FocusedColumn := vGrid.Header.Columns.GetLastVisibleColumn;
    end;
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuFilterEnableClick(aSender: TObject);
var
  vGrid: TSOGrid;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vGrid := PopupComponent as TSOGrid;
      vGrid.FilterOptions.ShowAutoFilters := not vGrid.FilterOptions.ShowAutoFilters;
      if not vGrid.FilterOptions.ShowAutoFilters then
        vGrid.FilterOptions.ClearFilters;
    end;
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuFilterClick(aSender: TObject);
var
  vGrid: TSOGrid;
  vItem: TMenuItem;
  vColumn: TSOGridColumn;
  vObj: Variant;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vItem := aSender as TMenuItem;
      vItem.Checked := not vItem.Checked;
      vGrid := PopupComponent as TSOGrid;
      vColumn := vGrid.FindColumnByIndex(vItem.Tag);
      vObj := _ObjFast([
        'field', vColumn.PropertyName,
        'value', StringToUtf8(vItem.Caption)
      ]);
      if vItem.Checked then
        vGrid.FilterOptions.Filters.AddItem(vObj)
      else
        vGrid.FilterOptions.Filters.DeleteByValue(vObj, vGrid.FilterOptions.CaseInsensitive);
      vGrid.FilterOptions.ApplyFilters;
    end;
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuFilterClearClick(aSender: TObject);
var
  vGrid: TSOGrid;
  vItem: TMenuItem;
  vColumn: TSOGridColumn;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vGrid := PopupComponent as TSOGrid;
      vItem := aSender as TMenuItem;
      vColumn := vGrid.FindColumnByIndex(vItem.Tag);
      if Assigned(vColumn) then
      begin
        // clear all filters for the same propertyname
        with vGrid.FilterOptions do
          while Filters.DeleteByProp('field', vColumn.PropertyName, not CaseInsensitive) do ;
        vGrid.FilterOptions.ApplyFilters;
      end
      else
        // if not found vColumn, it should clear all filters in the grid
        vGrid.FilterOptions.ClearFilters;
    end;
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuFilterCustomClick(aSender: TObject);
var
  vGrid: TSOGrid;
  vItem: TMenuItem;
  vColumn: TSOGridColumn;
  vObj: Variant;
  vValue: string;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vItem := aSender as TMenuItem;
      vItem.Checked := not vItem.Checked;
      vGrid := PopupComponent as TSOGrid;
      vColumn := vGrid.FindColumnByIndex(vItem.Tag);
      vValue := Dialogs.InputComboEx(
        GSConst_GridFilterCustomExpression, GSConst_GridFilterCustomExpressionCaption,
        vGrid.FilterOptions.GetMruFiltersAsArrayOfString(vColumn.PropertyName), True);
      if Trim(vValue) <> '' then
      begin
        vGrid.FilterOptions.AddMruFilter(vColumn.PropertyName, vValue);
        vObj := _ObjFast(['field', vColumn.PropertyName, 'value', StringToUtf8(vValue)]);
        if vItem.Checked then
          vGrid.FilterOptions.Filters.AddItem(vObj)
        else
        vGrid.FilterOptions.Filters.DeleteByValue(vObj, vGrid.FilterOptions.CaseInsensitive);
        vGrid.FilterOptions.ApplyFilters;
      end;
    end;
  end;
end;

procedure TSOHeaderPopupMenu.OnMenuFilterRemoveCustomClick(aSender: TObject);
var
  vGrid: TSOGrid;
  vItem: TMenuItem;
  vColumn: TSOGridColumn;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    if PopupComponent is TSOGrid then
    begin
      vItem := aSender as TMenuItem;
      vItem.Checked := not vItem.Checked;
      vGrid := PopupComponent as TSOGrid;
      vColumn := vGrid.FindColumnByIndex(vItem.Tag);
      vGrid.FilterOptions.RemoveMruFilter(vColumn.PropertyName, StringToUtf8(vItem.Caption));
      OnMenuFilterClick(aSender); // should remove it from filters too
    end;
  end;
end;

procedure TSOHeaderPopupMenu.FillPopupMenu;

  procedure AddAutoFiltersItems(aGrid: TSOGrid; aColIdx: TColumnIndex);
  var
    vNewMenuItem: TMenuItem;
    vCount, vIndex: Integer;
    vNode: PVirtualNode;
    vData: ISuperObject;
    vObj: PDocVariantData;
    vValue: RawUtf8;
    vColumn: TSOGridColumn;
    vJson, vFilters: TDocVariantData;
    vItem: PVariant;
  begin
    vCount := 0;
    vValue := '';
    vColumn := aGrid.FindColumnByIndex(aColIdx);
    vNode := aGrid.GetFirst;
    vFilters.InitFast;
    vJson.InitFast;
    while vNode <> nil do
    begin
      vData := aGrid.GetNodeSOData(vNode);
      if Assigned(vData) then
      begin
        vValue := StringToUtf8(RowFieldText(vData, vColumn.PropertyName));
        vJson.Clear;
        if vJson.InitJson(vValue, JSON_FAST_FLOAT) and (vJson.Kind = dvArray) then
        begin
          for vItem in vJson.Items do
          begin
            vValue := VariantToUtf8(vItem^);
            vIndex := vFilters.SearchItemByProp(vColumn.PropertyName, vValue, not aGrid.FilterOptions.CaseInsensitive);
            if vIndex >= 0 then
              with _Safe(vFilters.Value[vIndex])^ do
                I['count'] := I['count'] + 1
            else
              vFilters.AddItem(_ObjFast([vColumn.PropertyName, vValue, 'count', 1, 'is_array', True]));
          end;
        end
        else
        begin
          if Length(vValue) > aGrid.FilterOptions.MaxCaptionLength then
            vValue := Copy(vValue, 1, aGrid.FilterOptions.MaxCaptionLength) + '*';
          vIndex := vFilters.SearchItemByProp(vColumn.PropertyName, vValue, not aGrid.FilterOptions.CaseInsensitive);
          if vIndex >= 0 then
            with _Safe(vFilters.Value[vIndex])^ do
              I['count'] := I['count'] + 1
          else
            vFilters.AddItem(_ObjFast([vColumn.PropertyName, vValue, 'count', 1]));
        end;
      end;
      vNode := aGrid.GetNext(vNode);
    end;
    if aGrid.FilterOptions.Sort = gfsMostUsedValues then
      vFilters.SortArrayByFields(['is_array', 'count', vColumn.PropertyName], nil, nil, True)
    else
      vFilters.SortArrayByFields(['is_array', vColumn.PropertyName], nil, nil, True);
    // add non-custom filters
    for vObj in vFilters.Objects do
    begin
      vNewMenuItem := TSOMenuItem.Create(self);
      vNewMenuItem.Tag := aColIdx; // it will be use to locate the column by its index
      vNewMenuItem.Caption := vObj^.S[vColumn.PropertyName];
      vNewMenuItem.OnClick := @OnMenuFilterClick;
      vNewMenuItem.Checked := aGrid.FilterOptions.FilterExists(vColumn.PropertyName, vObj^.S[vColumn.PropertyName]);
      Items.Add(vNewMenuItem);
      Inc(vCount);
      if vCount >= aGrid.FilterOptions.DisplayedCount then
        Break;
    end;
    // add custom filters
    for vObj in aGrid.FilterOptions.fMruFilters.Objects do
    begin
      if vObj^.U['field'] <> vColumn.PropertyName then
        Continue;
      vNewMenuItem := TSOMenuItem.Create(self);
      vNewMenuItem.Tag := aColIdx; // it will be use to locate the column by its index
      vNewMenuItem.Caption := vObj^.U['value'];
      vNewMenuItem.OnClick := @OnMenuFilterClick;
      vNewMenuItem.Checked := aGrid.FilterOptions.FilterExists(vColumn.PropertyName, vObj^.U['value']);
      Items.Add(vNewMenuItem);
    end;
  end;

  procedure AddCustomExpressionsToRemoveItems(aGrid: TSOGrid; aColIdx: TColumnIndex);
  var
    vColumn: TSOGridColumn;
    vObj: PDocVariantData;
    vParentMenuItem, vNewMenuItem: TMenuItem;
  begin
    if aGrid.FilterOptions.fMruFilters.IsVoid then
      Exit;
    vParentMenuItem := nil;
    vColumn := aGrid.FindColumnByIndex(aColIdx);
    for vObj in aGrid.FilterOptions.fMruFilters.Objects do
    begin
      if vObj^.U['field'] = vColumn.PropertyName then
      begin
        if not Assigned(vParentMenuItem) then
        begin
          vParentMenuItem := TSOMenuItem.Create(Self);
          vParentMenuItem.Tag := NoColumn;
          vParentMenuItem.Caption := GSConst_GridFilterCustomExpressionRemove;
          Items.Add(vParentMenuItem);
        end;
        vNewMenuItem := TSOMenuItem.Create(self);
        vNewMenuItem.Tag := aColIdx; // it will be use to locate the column by its index
        vNewMenuItem.Caption := vObj^.U['value'];
        vNewMenuItem.OnClick := @OnMenuFilterRemoveCustomClick;
        vParentMenuItem.Add(vNewMenuItem);
      end;
    end;
  end;

  procedure AddCustomColumns(aGrid: TSOGrid);
  var
    vColumn: TSOGridColumn;
    vParentMenuItem, vNewMenuItem: TMenuItem;
    v1: Integer;
  begin
    vParentMenuItem := nil;
    for v1 := 0 to aGrid.Header.Columns.Count-1 do
    begin
      vColumn := aGrid.Header.Columns[v1] as TSOGridColumn;
      if not vColumn.fOriginal then
      begin
        if not Assigned(vParentMenuItem) then
        begin
          vParentMenuItem := TSOMenuItem.Create(Self);
          vParentMenuItem.Tag := NoColumn;
          vParentMenuItem.Caption := GSConst_RemoveCustomColumn;
          Items.Add(vParentMenuItem);
        end;
        vNewMenuItem := TSOMenuItem.Create(self);
        vNewMenuItem.Tag := vColumn.Index; // it will be use to locate the column by its index
        vNewMenuItem.Caption := vColumn.Text + ' (' + Utf8ToString(vColumn.PropertyName) + ')';
        vNewMenuItem.OnClick := @OnMenuRemoveCustomColumnClick;
        vParentMenuItem.Add(vNewMenuItem);
      end;
    end;
  end;

var
  I: Integer;
  ColPos: TColumnPosition;
  ColIdx: TColumnIndex;
  NewMenuItem, vShowHideMenuItem: TSOMenuItem;
  Cmd: TAddPopupItemType;
  VisibleCounter: Cardinal;
  VisibleItem: TSOMenuItem;
  vMousePos: TPoint;
  vGrid: TSOGrid;
  vColumn: TSOGridColumn;
begin
  if Assigned(PopupComponent) and (PopupComponent is TBaseVirtualTree) then
  begin
    // Delete existing menu items.
    I := Items.Count;
    while I > 0 do
    begin
      Dec(I);
      Items[I].Free;
    end;
    with TVirtualTreeCast(PopupComponent).Header do
    begin
      // enable/disable filterS
      if PopupComponent is TSOGrid then
      begin
        vGrid := PopupComponent as TSOGrid;
        if vGrid.FilterOptions.Enabled then
        begin
          // add a divisor
          NewMenuItem := TSOMenuItem.Create(Self);
          NewMenuItem.Caption := GSConst_GridFilterEnabled;
          NewMenuItem.OnClick := @OnMenuFilterEnableClick;
          NewMenuItem.Checked := vGrid.FilterOptions.ShowAutoFilters;
          Items.Add(NewMenuItem);
          // add a divisor
          NewMenuItem := TSOMenuItem.Create(Self);
          NewMenuItem.Caption := '-';
          Items.Add(NewMenuItem);
        end;
        RecordZero(@vMousePos, TypeInfo(TPoint));
        GetCursorPos(vMousePos);
        ColIdx := Columns.ColumnFromPosition(vGrid.ScreenToClient(vMousePos));
        vColumn := vGrid.FindColumnByIndex(ColIdx);
        if Assigned(vColumn)
          and (vGrid.DataLength > 0)
          and vGrid.FilterOptions.Enabled
          and vGrid.FilterOptions.ShowAutoFilters
          and vColumn.AllowFilter then
        begin
          // add a item for delete filters for the column, if it has filter(s) already
          if Pos(vGrid.FilterOptions.DownArrow, vColumn.Text) > 0 then
          begin
            NewMenuItem := TSOMenuItem.Create(Self);
            NewMenuItem.Tag := ColIdx; // it will be use to locate the column by its index
            NewMenuItem.Caption := GSConst_GridFilterClear;
            NewMenuItem.OnClick := @OnMenuFilterClearClick;
            Items.Add(NewMenuItem);
            NewMenuItem := TSOMenuItem.Create(Self);
            NewMenuItem.Caption := '-';
            Items.Add(NewMenuItem);
          end;
          AddAutoFiltersItems(vGrid, ColIdx);
          // add a divisor
          NewMenuItem := TSOMenuItem.Create(Self);
          NewMenuItem.Caption := '-';
          Items.Add(NewMenuItem);
          // add the custom expression menu item
          NewMenuItem := TSOMenuItem.Create(Self);
          NewMenuItem.Tag := ColIdx; // it will be use to locate the column by its index
          NewMenuItem.Caption := GSConst_GridFilterCustomExpression + '...';
          NewMenuItem.OnClick := @OnMenuFilterCustomClick;
          Items.Add(NewMenuItem);
          // add a remove custom expression menu items
          AddCustomExpressionsToRemoveItems(vGrid, ColIdx);
          // add an item to delete all filters
          NewMenuItem := TSOMenuItem.Create(Self);
          NewMenuItem.Tag := NoColumn;
          NewMenuItem.Caption := GSConst_GridFilterClearAll;
          NewMenuItem.OnClick := @OnMenuFilterClearClick;
          Items.Add(NewMenuItem);
          // add a divisor
          NewMenuItem := TSOMenuItem.Create(Self);
          NewMenuItem.Caption := '-';
          Items.Add(NewMenuItem);
        end;
        // add subitem "show/hide columns"
        vShowHideMenuItem := TSOMenuItem.Create(Self);
        vShowHideMenuItem.Caption := GSConst_ShowHideColumns;
        Items.Add(vShowHideMenuItem);
        if hoShowImages in Options then
          Self.Images := Images
        else
          // Remove a possible reference to image list of another tree previously assigned.
          Self.Images := nil;
        VisibleItem := nil;
        VisibleCounter := 0;
        for ColPos := 0 to Columns.Count - 1 do
        begin
          if poOriginalOrder in FOptions then
            ColIdx := ColPos
          else
            ColIdx := Columns.ColumnFromPosition(ColPos);
          if ColIdx = NoColumn then
            break;
          with Columns[ColIdx] as TSOGridColumn do
          begin
            if coVisible in Options then
              Inc(VisibleCounter);
            DoAddHeaderPopupItem(ColIdx, Cmd);
            if Cmd <> apHidden then
            begin
              NewMenuItem := TSOMenuItem.Create(Self);
              NewMenuItem.Tag := ColIdx; // it will be use to locate the column by its index
              NewMenuItem.Caption := Text+' ('+PropertyName+')';
              NewMenuItem.Hint := Hint;
              NewMenuItem.ImageIndex := ImageIndex;
              NewMenuItem.Checked := coVisible in Options;
              NewMenuItem.OnClick := @OnMenuItemClick;
              if Cmd = apDisabled then
                NewMenuItem.Enabled := False
              else
                if coVisible in Options then
                  VisibleItem := NewMenuItem;
              vShowHideMenuItem.Add(NewMenuItem);
            end;
          end;
        end;
        // show all columns
        NewMenuItem := TSOMenuItem.Create(Self);
        NewMenuItem.Tag := -1;
        NewMenuItem.Caption := GSConst_ShowAllColumns;
        NewMenuItem.OnClick := @OnMenuShowAllClick;
        Items.Add(NewMenuItem);
        // hide all columns
        NewMenuItem := TSOMenuItem.Create(Self);
        NewMenuItem.Tag := -2;
        NewMenuItem.Caption := GSConst_HideAllColumns;
        NewMenuItem.OnClick := @OnMenuHideAllClick;
        Items.Add(NewMenuItem);
        // restore default columns
        NewMenuItem := TSOMenuItem.Create(Self);
        NewMenuItem.Tag := -3;
        NewMenuItem.Caption := GSConst_RestoreDefaultColumns;
        NewMenuItem.OnClick := @OnMenuRestoreClick;
        Items.Add(NewMenuItem);
        // custom columns
        AddCustomColumns(vGrid);
        // Conditionally disable menu item of last enabled column.
        if (VisibleCounter = 1) and (VisibleItem <> nil) and not (poAllowHideAll in FOptions) then
          VisibleItem.Enabled := False;
      end;
    end;
  end;
end;

{ TSOGridControl }

procedure TSOGridControl.SetIsReadOnly(AValue: Boolean);
begin
  if fIsReadOnly = AValue then Exit;
  fIsReadOnly := AValue;
end;

constructor TSOGridControl.Create(aOwner: TWinControl);
begin
  inherited Create;
  fOwner := aOwner;
end;

destructor TSOGridControl.Destroy;
begin
  fInternal.OnExit := Nil;
  fInternal.OnKeyDown := Nil;
  Application.ReleaseComponent(fInternal);
  inherited Destroy;
end;

function TSOGridControl.Internal: TWinControl;
begin
  result := fInternal;
end;

procedure TSOGridControl.SetOnKeyDown(aEvent: TKeyEvent);
begin
  fInternal.OnKeyDown := aEvent;
end;

procedure TSOGridControl.SetOnExit(aEvent: TNotifyEvent);
begin
  fInternal.OnExit := aEvent;
end;

function TSOGridControl.GetValue: Variant;
begin
  if fInternal.Caption = '' then
    result := NULL
  else
    result := Trim(fInternal.Caption);
end;

procedure TSOGridControl.SetValue(const aValue: Variant);
begin
  fInternal.Caption := VarToStr(aValue);
end;

{ TSOGridEditControl }

procedure TSOGridEditControl.SetIsReadOnly(AValue: Boolean);
begin
  inherited SetIsReadOnly(AValue);
  Edit.ReadOnly := fIsReadOnly;
end;

constructor TSOGridEditControl.Create(aOwner: TWinControl);
begin
  inherited Create(aOwner);
  fInternal := TEdit.Create(nil);
  Edit.Clear;
end;

function TSOGridEditControl.GetValue: Variant;
begin
  result := Trim(Edit.Text);
end;

procedure TSOGridEditControl.SetValue(const aValue: Variant);
begin
  Edit.Text := VarToStr(aValue);
end;

function TSOGridEditControl.Edit: TEdit;
begin
  result := fInternal as TEdit;
end;

{ TSOGrid }

procedure ClipAdd(aFormat: TClipboardFormat; const aText: RawByteString);
var
  z: RawByteString;
begin
  z := aText + #0;
  Clipboard.AddFormat(aFormat, z[1], Length(z));
end;

function TSOGrid.DataLength: Integer;
begin
  if (FData <> nil) and (FData.AsArray <> nil) then
    result := FData.AsArray.Length
  else
    result := 0;
end;

function TSOGrid.IniSection: string;
begin
  if Owner <> nil then
    result := Owner.Name
  else
    result := 'TSOGrid';
end;

function TSOGrid.GetItemData(Node: PVirtualNode): Pointer;
begin
  if (Node = nil) or (FItemDataOffset <= 0) then
    Result := nil
  else
    Result := PByte(Node) + FItemDataOffset;
end;

procedure TSOGrid.DoFreeNode(Node: PVirtualNode);
var
  idata: PSOItemData;
begin
  if Node = FStartSearchNode then
    FStartSearchNode := nil;
  idata := GetItemData(Node);
  //Be sure to release the interface ...
  if idata <> nil then
  begin
    idata^.JSONData := nil;

  end;
  inherited DoFreeNode(Node);
end;

function TSOGrid.GetOptions: TStringTreeOptions;
begin
  Result := TStringTreeOptions(inherited TreeOptions);
end;

procedure TSOGrid.SetParentProperty(AValue: String);
begin
  if FParentProperty=AValue then Exit;
  FParentProperty:=AValue;
  LoadData;
end;

// select all the nodes matching the AValue Array list of ISuperObject
// if
type
  // find rows by their key fields, or by reference if there is no key field
  // - same result as SOCompareByKeys() on all rows, without browsing all of them
  TSORowIndex = class
  private
    fKeys: TStringDynArray;
    fHeads: array of Integer; // hash -> last item added, or -1
    fItems: array of record
      Row: ISuperObject;
      Node: PVirtualNode;
      Hash: Cardinal;
      Next: Integer;
    end;
    fCount: Integer;
    function HashOf(const aRow: ISuperObject): Cardinal;
    // index of the next matching item, or -1
    function Search(const aRow: ISuperObject; aHash: Cardinal; aItem: Integer): Integer;
  public
    constructor Create(const aKeys: TStringDynArray; aCapacity: Integer);
    procedure Add(const aRow: ISuperObject; aNode: PVirtualNode = nil);
    procedure AddNodes(aGrid: TSOGrid);
    function Contains(const aRow: ISuperObject): Boolean;
    function NodesOf(const aRow: ISuperObject): TNodeArray;
    // True if all the key fields are missing or null
    function IsVoidKey(const aRow: ISuperObject): Boolean;
  end;

constructor TSORowIndex.Create(const aKeys: TStringDynArray; aCapacity: Integer);
var
  i, vSize: Integer;
begin
  inherited Create;
  fKeys := aKeys;
  SetLength(fItems, aCapacity);
  vSize := 16;
  while vSize < aCapacity do
    vSize := vSize * 2;
  SetLength(fHeads, vSize);
  for i := 0 to vSize - 1 do
    fHeads[i] := -1;
end;

// two rows considered as equal by SOCompareByKeys() must have the same hash
function TSORowIndex.HashOf(const aRow: ISuperObject): Cardinal;
var
  vKey, vText: RawUtf8;
  vField: ISuperObject;
  vPointer: Pointer;
begin
  if fKeys = nil then
  begin
    vPointer := Pointer(aRow);
    Exit(crc32c(0, @vPointer, SizeOf(vPointer)));
  end;
  result := 0;
  for vKey in fKeys do
  begin
    vText := '';
    vField := aRow.O[UTF8Decode(vKey)];
    if vField <> nil then
      case vField.DataType of
        stBoolean:
          vText := IntToStr(Ord(vField.AsBoolean));
        stDouble, stCurrency:
          if (Frac(vField.AsDouble) = 0) and (Abs(vField.AsDouble) < 1E15) then
            vText := IntToStr(Trunc(vField.AsDouble))
          else
            vText := UTF8Encode(vField.AsString);
        stInt, stString:
          begin
            vText := UTF8Encode(vField.AsString);
            // a boolean is equal to both 1 and 'true'
            if vText = 'true' then
              vText := '1'
            else if vText = 'false' then
              vText := '0';
          end;
      end;
    vText := vText + #1;
    result := crc32c(result, Pointer(vText), Length(vText));
  end;
end;

function TSORowIndex.Search(const aRow: ISuperObject; aHash: Cardinal; aItem: Integer): Integer;
begin
  result := aItem;
  while result >= 0 do
  begin
    if fItems[result].Hash = aHash then
      if fKeys = nil then
      begin
        if fItems[result].Row = aRow then
          Exit;
      end
      else if SOCompareByKeys(fItems[result].Row, aRow, fKeys) = cpEqu then
        Exit;
    result := fItems[result].Next;
  end;
end;

procedure TSORowIndex.Add(const aRow: ISuperObject; aNode: PVirtualNode);
var
  vHead: Integer;
begin
  if (aRow = nil) or (aRow.AsObject = nil) then
    Exit;
  if fCount = Length(fItems) then
    SetLength(fItems, fCount * 2 + 16);
  with fItems[fCount] do
  begin
    Row := aRow;
    Node := aNode;
    Hash := HashOf(aRow);
    vHead := Hash and Cardinal(High(fHeads));
    Next := fHeads[vHead];
  end;
  fHeads[vHead] := fCount;
  Inc(fCount);
end;

procedure TSORowIndex.AddNodes(aGrid: TSOGrid);
var
  vNode: PVirtualNode;
begin
  vNode := aGrid.GetFirst(True);
  while vNode <> nil do
  begin
    Add(aGrid.GetNodeSOData(vNode), vNode);
    vNode := aGrid.GetNext(vNode, True);
  end;
end;

function TSORowIndex.Contains(const aRow: ISuperObject): Boolean;
var
  vHash: Cardinal;
begin
  if (aRow = nil) or (aRow.AsObject = nil) then
    Exit(False);
  vHash := HashOf(aRow);
  result := Search(aRow, vHash, fHeads[vHash and Cardinal(High(fHeads))]) >= 0;
end;

function TSORowIndex.NodesOf(const aRow: ISuperObject): TNodeArray;
var
  vHash: Cardinal;
  i: Integer;
begin
  SetLength(result, 0);
  if (aRow = nil) or (aRow.AsObject = nil) then
    Exit;
  vHash := HashOf(aRow);
  i := Search(aRow, vHash, fHeads[vHash and Cardinal(High(fHeads))]);
  while i >= 0 do
  begin
    Insert(fItems[i].Node, result, 0); // items are chained from last to first
    i := Search(aRow, vHash, fItems[i].Next);
  end;
end;

function TSORowIndex.IsVoidKey(const aRow: ISuperObject): Boolean;
var
  vKey: string;
begin
  result := fKeys <> nil;
  for vKey in fKeys do
    if not ObjectIsNull(aRow.O[UTF8Decode(vKey)]) then
      Exit(False);
end;

procedure TSOGrid.SetSelectedRows(AValue: ISuperObject);
var
  ANodes:TNodeArray;
  ANode,NewFocusedNode: PVirtualNode;
  OldFocused,ARec: ISuperObject;
  vIndex: TSORowIndex;
begin
  If AValue = Nil then
  begin
    ClearSelection;
    FocusedNode:=Nil;
  end
  else
  begin
    OldFocused := FocusedRow;

    ClearSelection;
    ANode := Nil;

    NewFocusedNode:=Nil;

    BeginUpdate;
    vIndex := TSORowIndex.Create(KeyFieldsList, RootNodeCount);
    try
      vIndex.AddNodes(Self);
      for ARec in AValue do
      begin
        ANodes := vIndex.NodesOf(ARec);

        for ANode in ANodes do begin
          if ARec = OldFocused then
            NewFocusedNode := ANode;
          Selected[ANode] := True;
        end;
      end;

    finally
      vIndex.Free;
      EndUpdate;
    end;

    // Focused the last selected node.
    if NewFocusedNode <> Nil then
      FocusedNode := NewFocusedNode
    else if (ANode <> Nil) then
      FocusedNode := ANode;
  end;
end;

procedure TSOGrid.SetSelectedAndTotalLabel(AValue: TLabel);
begin
  if FSelectedAndTotalLabel <> AValue then
  begin
    if FSelectedAndTotalLabel <> nil then
      FSelectedAndTotalLabel.RemoveFreeNotification(Self);
    FSelectedAndTotalLabel := AValue;
    if AValue <> nil then
      AValue.FreeNotification(Self);
  end;
  UpdateSelectedAndTotalLabel;
end;

procedure TSOGrid.UpdateSelectedAndTotalLabel;
var
  nbrTotal, nbrSelected: integer;
begin
  if not Assigned(FSelectedAndTotalLabel) then
    Exit;

  if (self.Data <> nil) and Assigned(self.Data) and Assigned(self.Data.AsArray) then
    nbrTotal := self.Data.AsArray.Length
  else
    nbrTotal := 0;

  nbrSelected := self.SelectedCount;

  if nbrSelected > 0 then
    FSelectedAndTotalLabel.Caption := Format('Selected / Total : %d / %d', [nbrSelected, nbrTotal])
  else
    FSelectedAndTotalLabel.Caption := Format('Total : %d elements', [nbrTotal]);
end;

function TSOGrid.GetExportDialogFilter: string;
var
  efo: TSOGridExportFormatOptionAdapter;
  i: TSOGridExportFormatOption;
begin
  result := '';
  for i := high(TSOGridExportFormatOption) downto low(TSOGridExportFormatOption) do
  begin
    if i in fExportFormatOptions then
    begin
      if result <> '' then
        result += '|';
      result += efo.EnumToFilter(i);
    end;
  end;
end;

procedure TSOGrid.RestoreSettings;
begin
  Settings := fDefaultSettings;
end;

function TSOGrid.FindColumnByPropertyName(propertyname: string): TSOGridColumn;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to Header.Columns.Count - 1 do
  begin
    if TSOGridColumn(Header.Columns[i]).PropertyName = propertyname then
    begin
      Result := TSOGridColumn(Header.Columns[i]);
      Break;
    end;
  end;
end;

function TSOGrid.FindColumnByIndex(const aIndex: TColumnIndex): TSOGridColumn;
begin
  if Header.Columns.IsValidColumn(aIndex) then
    result := TSOGridColumn(Header.Columns[aIndex])
  else
    result := nil;
end;

function TSOGrid.IsVisibleColumnByPropertyName(const aPropertyName: String): Boolean;
var
  Col: TVirtualTreeColumn;
begin
  Result := False;
  for Col in Header.Columns.GetVisibleColumns do
    if TSOGridColumn(Col).PropertyName = aPropertyName then
      Exit(True);
end;

procedure TSOGrid.CreateColumnsFromData(FitWidth,AppendMissingAsHidden: Boolean);
var
  prop,Row,propname:ISuperObject;
  col : TSOGridColumn;
  NewColStartIdx:Integer;
  NewCol : Boolean;
begin
  NewColStartIdx := NoColumn;
  if DataLength = 0 then
    Exit;
  BeginUpdate;
  try
    NewCol := False;
    for row in data do
    begin
      if (row = nil) or (row.AsObject = nil) then
        Continue;
      for propname in row.AsObject.GetNames do
      begin
        col := FindColumnByPropertyName(UTF8Encode(propname.AsString));
        if col = Nil then
        begin
          begin
            NewCol := True;
            col :=Header.Columns.Add as TSOGridColumn;
            NewColStartIdx:=col.Index;
            col.Text:=UTF8Encode(propname.AsString);
            col.PropertyName:=UTF8Encode(propname.AsString);
            col.Width:= 100;
            if AppendMissingAsHidden then
              col.Options:=col.Options - [coVisible];
            prop := row[propname.AsString];
            if (prop <> Nil) and (prop.DataType in [stDouble,stCurrency,stInt]) then
              col.Alignment:=taRightJustify;
          end;
        end;
      end;
    end;
  finally
    if FitWidth and (NewColStartIdx<>NoColumn) then
        Header.AutoFitColumns(False,smaUseColumnOption,NewColStartIdx);
    if NewCol and (Header.Columns.Count = 1) then
      Header.Columns[0].Width := 100;
    EndUpdate;
  end;
end;

procedure TSOGrid.SetSettings(AValue: ISuperObject);
var
  gridcol: TSOGridColumn;
  prop, column, columns, vFilter: ISuperObject;
  propname : String;
  i: Integer;
begin
  if (AValue <> nil) and (AValue.AsObject <> Nil)  then
  begin
    if AValue.AsObject.Find('columns', columns) then
    begin
      for column in Columns do
      begin
        propname := UTF8Encode(column.S['propertyname']);
        gridcol := FindColumnByPropertyName(propname);
        if gridcol = nil then
        begin
          gridcol := Header.Columns.Add as TSOGridColumn;
          gridcol.Text:=UTF8Encode(column.S['text']);
          gridcol.PropertyName:=propname;
          gridcol.Width:= 100;
        end;

        if gridcol <> nil then
        begin
          if column.AsObject.Find('position', prop) then
            gridcol.Position := prop.AsInteger;
          if column.AsObject.Find('width', prop) then
            gridcol.Width := prop.AsInteger;
          if AValue.AsObject.Find('last_fixed_colunm_pos', prop)
            and (gridcol.Position <= prop.AsInteger)
            and (not (coFixed in gridcol.Options)) then
            gridcol.Options := gridcol.Options + [coFixed];
          if column.AsObject.Find('visible', prop) then
            if prop.AsBoolean then
              gridcol.Options := gridcol.Options + [coVisible]
            else
              gridcol.Options := gridcol.Options - [coVisible];
          if column.AsObject.Find('chartsettings', prop) then
            gridcol.ChartSettings := UTF8Encode(prop.AsString);
        end;
      end;
    end;
    if Assigned(AValue.A['filters']) then
    begin
      FilterOptions.Filters.Reset;
      for i := 0 to AValue.A['filters'].Length-1 do
      begin
        vFilter := AValue.A['filters'].O[i];
        FilterOptions.Filters.AddItem(_ObjFast(['field', vFilter.S['field'], 'value', vFilter.S['value']]));
      end;
      FilterOptions.ApplyFilters;
    end;
    if Assigned(AValue.A['mrufilters']) then
    begin
      FilterOptions.fMruFilters.Reset;
      for i := 0 to AValue.A['mrufilters'].Length-1 do
      begin
        vFilter := AValue.A['mrufilters'].O[i];
        FilterOptions.fMruFilters.AddItem(_ObjFast(['field', vFilter.S['field'], 'value', vFilter.S['value']]));
      end;
    end;
    if AValue.AsObject.Find('sortcolumn', prop) then
      Header.SortColumn := prop.AsInteger;

    if AValue.AsObject.Find('sortdirection', prop) then
      Header.SortDirection := VirtualTrees.TSortDirection(prop.AsInteger);


  end;
end;

{$IFNDEF windows}
procedure GetKeyboardState(var ks: TKeyBoardState);
var
  i : integer;
begin
  for i := 0 to 255 do
      ks[i] := GetKeyState(i);
end;

function ToASCII( vk :  integer; san_code :  integer; const key_state : TKeyboardState; output_buffer : PChar; flags : integer ) : integer;
begin

    if( (vk >= VK_NUMPAD0) and (vk <= VK_NUMPAD9) ) then
    begin
         output_buffer^ := char(vk - 48) ;
         result := 1;
         exit;
    end;

     if (vk >= VK_0) and (vk <= VK_9 ) then
     begin
       output_buffer^ := char(vk);
       result := 1;
       exit;
     end;

     if( (vk >= VK_A) and (vk <= VK_Z) ) then
     begin
       output_buffer^ := char(vk + 32);
       result := 1;
       exit;
     end;

     result := 0;
end;
{$ENDIF}

procedure TSOGrid.WMKeyDown(var Message: TLMKeyDown);

var
  Shift: TShiftState;
  KeyState: TKeyboardState;
  Buffer: array[0..1] of Char;
  amsg:TLMessage;

begin
  // manage immediate editor
    with Message do
    begin
      Shift := KeyDataToShiftState(KeyData);
      KeyState := Default(TKeyboardState);
      GetKeyboardState(KeyState);
      // Avoid conversion to control characters. We have captured the control key state already in Shift.
      KeyState[VK_CONTROL] := 0;
      if (
        (ToASCII(Message.CharCode, (Message.KeyData shr 16) and 7, KeyState, @Buffer, 0) > 0) or
        (Message.CharCode = VK_F2)
        )
        and (Shift * [ssCtrl, ssAlt] = []) and (CharCode >= 32) then
      begin
        EditColumn := FocusedColumn;
        DoEdit;
        //send first key which triggered the editor to newly created editor
        If (EditLink <> nil) and CanEdit(FocusedNode,EditColumn) and (Message.CharCode<>VK_F2) then
        begin
          amsg.msg:=WM_CHAR;
          amsg.wParam:=ord(Buffer[0]);
          amsg.lParam:=0;
          EditLink.ProcessMessage( amsg);
        end;
      end
      else
        inherited WMKeyDown(Message);
    end
end;

procedure TSOGrid.Loaded;
var
  v1: Integer;
  vCol: TSOGridColumn;
begin
  inherited Loaded;
  fDefaultSettings := GetSettings;
  for v1 := 0 to Header.Columns.Count-1 do
  begin
    vCol := Header.Columns[v1] as TSOGridColumn;
    vCol.fOriginal := True; // set all original columns
  end;
end;


procedure TSOGrid.LoadData;
var
  AFocused,ASelected: ISuperObject;
  ANodes:TNodeArray;
  ANode: PVirtualNode;
  TopRec: ISuperObject;
  PrevReadOnly: Boolean;
begin
  if (Data = nil) or (Data.AsArray = nil) then
  begin
    PrevReadOnly := toReadOnly in TreeOptions.MiscOptions;
    TreeOptions.MiscOptions := TreeOptions.MiscOptions - [toReadOnly];
    inherited Clear;
    if PrevReadOnly then
      TreeOptions.MiscOptions := TreeOptions.MiscOptions + [toReadOnly];
  end
  else
  begin
    //Stores previous focused and selected rows
    BeginUpdate;
    try
      if Length(FKeyFieldsList) > 0 then
        ASelected := SOReduce(SelectedRows,FKeyFieldsList)
      else
        ASelected := Nil;
      AFocused := FocusedRow;
      TopRec := GetNodeSOData(TopNode);
      SetLength(ANodes,0);
      PrevReadOnly := toReadOnly in TreeOptions.MiscOptions;
      TreeOptions.MiscOptions := TreeOptions.MiscOptions - [toReadOnly];
      try
        inherited Clear;
        if ParentProperty='' then
          RootNodeCount := Data.AsArray.Length
        else
        begin
          // find root nodes (Parent value is Nil or not found in current data array)
          // RootData := GetSORootNodes(Data,ParentRow);
          // RootNodeCount := RootData.AsArray.Length;
          // For each root node, set SOChildren recursively
        end;
      finally
        if PrevReadOnly then
          TreeOptions.MiscOptions := TreeOptions.MiscOptions + [toReadOnly];
      end;
    finally
      try
        // restore selected nodes
        if (ASelected <>Nil) and (ASelected.AsArray<>Nil) and (ASelected.AsArray.Length>0) then begin
          SelectedRows := ASelected;
        end;

        // Restore focused node
        if AFocused <> Nil then
          SetFocusedRowNoClearSelection(AFocused);

        // Restore top visible node
        if (TopRec <> Nil) and not (tsScrolling in TreeStates) then
        begin
          if KeyFieldsNames<>'' then
            ANodes := NodesForKey(TopRec)
          else
            ANodes := NodesForData(TopRec);
        end;

      finally
        EndUpdate;
        for ANode in ANodes do begin
          TopNode := ANode;
          break;
        end;
        // restore visible focused column
        ScrollIntoView(FocusedColumn, False);
      end;

      // clear all filters after loading
      if fFilterOptions.ClearAfterLoadingData then
        fFilterOptions.ClearFilters
      else
        fFilterOptions.ApplyFilters;
    end;
  end;
end;

function TSOGrid.GetCellData(N: PVirtualNode; FieldName: string;
  Default: ISuperObject=Nil): ISuperObject;
var
  pdata: PSOItemData;
  idata: ISuperObject;
begin
  if N<>Nil then
  begin
      pdata := GetItemData(N);
      if pdata <> nil then
      begin
        idata := RowField(pdata^.JSONData, FieldName);
        if idata <> nil then
          Result := idata
        else
          Result := Default;
      end
      else
        Result := Default;
  end
  else
    Result := Default;
end;

procedure TSOGrid.SetData(const Value: ISuperObject);
begin
  if FData = Value then
    exit;
  FData := Value;
  LoadData;

  UpdateSelectedAndTotalLabel;
end;

procedure TSOGrid.SetFocusedColumnObject(AValue: TSOGridColumn);
begin
  if (AValue<>Nil) and Header.Columns.IsValidColumn(AValue.Index) then
    FocusedColumn:=AValue.Index;
end;

procedure TSOGrid.SetFocusedRow(AValue: ISuperObject);
begin
  ClearSelection;
  SetFocusedRowNoClearSelection(AValue);
end;

procedure TSOGrid.SetGridSettings(AValue: String);
begin
  if AValue <> '' then
    Settings := SO(UTF8Decode(DecodeStringBase64(AValue)));
end;

procedure TSOGrid.SetFocusedRowNoClearSelection(AValue: ISuperObject; EnsureScrollIntoView: Boolean);
var
  ANodes:TNodeArray;
begin
  If AValue = Nil then
    FocusedNode:=Nil
  else
  begin
    ANodes := NodesForKey(AValue);
    if length(ANodes)>0 then
    begin
      FocusedNode:=ANodes[0];
      Selected[ANodes[0]] := True;
      // This is slow when there are many rows
      if EnsureScrollIntoView then
        ScrollIntoView(FocusedNode,False);
    end;
  end;
end;

procedure TSOGrid.SetKeyFieldsNames(AValue: String);
begin
  FKeyFieldsList := StrSplit(AValue,';',True);
end;

procedure TSOGrid.SetOnCutToClipBoard(AValue: TNotifyEvent);
begin
  FOnCutToClipBoard:=AValue;
end;

function TSOGrid.GetSettings: ISuperObject;
var
  i: integer;
  col: ISuperObject;
  vObj: PDocVariantData;
begin
  Result := TSuperObject.Create;
  Result.I['sortcolumn'] := Header.SortColumn;
  Result.I['sortdirection'] := integer(Header.SortDirection);

  Result.I['last_fixed_colunm_pos'] := -1;
  Result['columns'] := TSuperObject.Create(stArray);
  for i := 0 to Header.Columns.Count - 1 do
  begin
    col := TSuperObject.Create;
    Result['columns'].AsArray.Add(col);
    col.S['propertyname'] := UTF8Decode(TSOGridColumn(Header.Columns[i]).PropertyName);
    col.S['text'] := UTF8Decode(Header.Columns[i].Text);
    col.I['position'] := Header.Columns[i].Position;
    col.I['width'] := Header.Columns[i].Width;
    col.B['visible'] := (coVisible in Header.Columns[i].Options);
    col.S['chartsettings'] := UTF8Decode(TSOGridColumn(Header.Columns[i]).ChartSettings);
    if (coFixed in Header.Columns[i].Options) and (Result.I['last_fixed_colunm_pos'] < Header.Columns[i].Position) then
      Result.I['last_fixed_colunm_pos'] := Header.Columns[i].Position;
  end;
  // always written, even if empty, otherwise SetSettings would keep the current ones
  Result['filters'] := TSuperObject.Create(stArray);
  for vObj in FilterOptions.Filters.Objects do
    Result.A['filters'].Add(SO(['field', vObj^.S['field'], 'value', vObj^.S['value']]));
  Result['mrufilters'] := TSuperObject.Create(stArray);
  for vObj in FilterOptions.fMruFilters.Objects do
    Result.A['mrufilters'].Add(SO(['field', vObj^.S['field'], 'value', vObj^.S['value']]));
end;

procedure TSOGrid.SetColumnToFind(AValue: integer);
begin
  if FColumnToFind = AValue then
    Exit;
  FColumnToFind := AValue;
end;

procedure TSOGrid.SetOptions(const Value: TStringTreeOptions);
begin
  TreeOptions.Assign(Value);
end;

procedure TSOGrid.DoGetText(Node: PVirtualNode; Column: TColumnIndex;
  TextType: TVSTTextType; var CellText: string);
var
  ItemData: PSOItemData;
  RowData, CellData: ISuperObject;
  propertyName: String;
begin
  RowData := nil;
  CellData := nil;
  if Node <> nil then
  begin
    ItemData := GetItemData(Node);
    if (Column >= 0) and Header.Columns.IsValidColumn(Column) then
      propertyName := TSOGridColumn(Header.Columns.Items[Column]).PropertyName
    else
      propertyName := DefaultText;
    if ItemData <> nil then
    begin
      RowData := ItemData^.JSONData;
      if RowData <> nil then
      begin
        CellData := RowField(RowData, propertyName);
        if CellData <> nil then
          CellText := UTF8Encode(CellData.AsString)
        else
          CellText := DefaultText;
      end;
    end
    else
      CellText := 'uninitialized';
  end
  else
    CellText := '';

  // called only if not in edit mode
  if Assigned(FOnGetText) and (Column >= 0) and Header.Columns.IsValidColumn(Column) and
      (not Assigned(EditLink) or (Column<>FocusedColumn) or (Node <> FocusedNode) )  then
    FOnGetText(Self, Node, RowData, CellData, Column, TextType, CellText);
end;

function TSOGrid.GetColumnClass: TVirtualTreeColumnClass;
begin
  Result := TSOGridColumn;
end;

function TSOGrid.GetOptionsClass: TTreeOptionsClass;
begin
  Result := TStringTreeOptions;
end;

constructor TSOGrid.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  fZebraLightness := 250;
  DefaultText := '';
  SetLength(FKeyFieldsList,0);

  FItemDataOffset := AllocateInternalDataArea(SizeOf(TSOItemData));
  fExportFormatOptions := DefaultExportFormatOptions;
  fChartOptions := TSOGridChartOptions.Create(self);
  fFilterOptions := TSOGridFilterOptions.Create(self);
  FPopupMenuOptions := TSOGridPopupMenuOptions.Create(Self);
  WantTabs:=True;
  TabStop:=True;
  DragType := dtVCL;

  with TreeOptions do
  begin
    PaintOptions := PaintOptions - [toShowRoot] +
      [toAlwaysHideSelection, toShowHorzGridLines, toShowVertGridLines, toHideFocusRect];
    SelectionOptions := SelectionOptions + [toExtendedFocus, toSimpleDrawSelection, toRightClickSelect, toDisableDrawSelection];
    MiscOptions := MiscOptions + [toGridExtensions, toFullRowDrag] -
      [toWheelPanning,toEditOnClick,toEditOnDblClick,toToggleOnDblClick,toAcceptOLEDrop];

    AutoOptions := AutoOptions + [toAutoSort,toAutoChangeScale];
  end;

  Header.Options := [hoColumnResize, hoDblClickResize, hoDrag,
    hoShowSortGlyphs, hoVisible,hoHeaderClickAutoSort];
  Header.Style := hsFlatButtons;
  Header.DefaultHeight:=18;
  Header.MinHeight:=18;
  Header.Height:=18;
  Header.MaxHeight:=100;

  DefaultNodeHeight:=18;

  // Initialisation de la boite de dialogue de recherche
  FindDlg := TFindDialog.Create(Self);
  FindDlg.OnFind := @FindDlgFind;
  FindDlg.Options := FindDlg.Options + [frHideMatchCase,frHideEntireScope,frEntireScope,frHideUpDown];

  Header.PopupMenu :=  TSOHeaderPopupMenu.Create(Self);
  Header.PopupMenu.PopupComponent := Self;

end;

procedure TSOGrid.FillPopupMenu;
const
  cDIVIDER = '-';

  procedure _AddItem(ACaption: string; AShortcut: TShortCut; AEvent: TNotifyEvent; aImageIndex: TImageIndex = -1);
  var
    vMenuItem: TMenuItem;
  begin
    vMenuItem := PopupMenu.Items.Find(ACaption);
    if (vMenuItem = nil) or (aCaption = cDIVIDER) then
    begin
      vMenuItem := TMenuItem.Create(PopupMenu);
      with vMenuItem do
      begin
        Caption := ACaption;
        ShortCut := AShortcut;
        OnClick := AEvent;
        Tag := POPUP_ITEM_TAG;
        ImageIndex := aImageIndex;
      end;
      PopupMenu.Items.Add(vMenuItem);
    end;
  end;

begin
  if not Assigned(PopupMenu) then
    PopupMenu := TPopupMenu.Create(self);
  if (PopupMenu.Images = nil) and (FPopupMenuOptions.Images <> nil) then
    PopupMenu.Images := FPopupMenuOptions.Images;
  // fire the original user event, if it exists, for customize its items
  // HT: don't do that as it has side effects when we actually want to lock refreshing grid when popup menu actually popup.
  //if Assigned(PopupMenu.OnPopup) then
  //  PopupMenu.OnPopup(PopupMenu);
  if PopupMenu.Items.Count > 0 then
    _AddItem('-', 0, nil);
  if (DataLength > 0) and FPopupMenuOptions.AllowChart then
  begin
    _AddItem(GSConst_GridChartShow, 0, @DoShowChart, FPopupMenuOptions.AllowChartImageIndex);
    _AddItem('-', 0, nil);
  end;
  _AddItem(GSConst_Find, ShortCut(Ord('F'), [ssCtrl]), @DoFindText, FPopupMenuOptions.FindTextImageIndex);
  _AddItem(GSConst_FindNext, VK_F3, @DoFindNext, FPopupMenuOptions.FindNextImageIndex);
  _AddItem('-', 0, nil);
  if (not (toReadOnly in TreeOptions.MiscOptions)) and Assigned(FOnCutToClipBoard) then
    _AddItem(GSConst_Cut, ShortCut(Ord('X'), [ssCtrl]), @DoCutToClipBoard, FPopupMenuOptions.CutToClipBoardImageIndex);
  _AddItem(GSConst_Copy, ShortCut(Ord('C'), [ssCtrl]), @DoCopyToClipBoard, FPopupMenuOptions.CopyToClipBoardImageIndex);
  _AddItem(GSConst_CopyCell, ShortCut(Ord('C'), [ssCtrl,ssShift]), @DoCopyCellToClipBoard, FPopupMenuOptions.CopyCellToClipBoardImageIndex);
  if FPopupMenuOptions.AllowDataExport then
    _AddItem(GSConst_CopySpecial, ShortCut(Ord('S'), [ssCtrl,ssShift]), @DoCopySpecialToClipboard, FPopupMenuOptions.CopySpecialToClipboardImageIndex);
  if not (toReadOnly in TreeOptions.MiscOptions) and ((toEditable in TreeOptions.MiscOptions) or Assigned(FOnBeforePaste))  then
    _AddItem(GSConst_Paste, ShortCut(Ord('V'), [ssCtrl]), @DoPaste, FPopupMenuOptions.PasteImageIndex);
  _AddItem('-', 0, nil);
  if not (toReadOnly in TreeOptions.MiscOptions) or Assigned(FOnNodesDelete) then
    _AddItem(GSConst_DeleteRows, ShortCut(VK_DELETE, [ssCtrl]), @DoDeleteRows, FPopupMenuOptions.DeleteRowsImageIndex);
  if toMultiSelect in TreeOptions.SelectionOptions then
    _AddItem(GSConst_SelectAll, ShortCut(Ord('A'), [ssCtrl]), @DoSelectAllRows, FPopupMenuOptions.SelectAllRowsImageIndex);
  _AddItem('-', 0, nil);
  if FPopupMenuOptions.AllowDataExport then
  begin
    if (toMultiSelect in TreeOptions.SelectionOptions) then
      _AddItem(GSConst_ExportSelected, 0, @DoExport, FPopupMenuOptions.AllowDataExportImageIndex)
    else
      _AddItem(GSConst_ExportAll, 0, @DoExport, FPopupMenuOptions.AllowDataExportImageIndex);
  end;
  _AddItem('-', 0, nil);
  _AddItem(GSConst_CustomizeColumns, 0, @DoCustomizeColumns, FPopupMenuOptions.CustomizeColumnsImageIndex);
  if (csDesigning in ComponentState) or FPopupMenuOptions.ShowAdvancedColumnsCustomize then
    _AddItem(GSConst_AdvancedCustomizeColumns, 0, @DoAdvancedCustomizeColumns, FPopupMenuOptions.ShowAdvancedColumnsCustomizeImageIndex);
end;

procedure TSOGrid.CleanPopupMenu;
var
  i: Integer;
  vItem: TMenuItem;
begin
  if Assigned(PopupMenu) then
    for i := PopupMenu.Items.Count-1 downto 0 do
      if PopupMenu.Items[i].Tag = POPUP_ITEM_TAG then
      begin
        vItem := PopupMenu.Items[i];
        PopupMenu.Items.Delete(i);
        // the item may be the one being clicked, so it can't be freed right now
        Application.ReleaseComponent(vItem);
      end;
end;

destructor TSOGrid.Destroy;
begin
  FData := Nil;
  if Assigned(FindDlg) then
    FreeAndNil(FindDlg);
  FreeAndNil(FPopupMenuOptions);
  fChartOptions.Free;
  fFilterOptions.Free;
  inherited Destroy;
end;

function TSOGrid.GetNodeSOData(Node: PVirtualNode): ISuperObject;
var
  ItemData: PSOItemData;
begin
  if Node <> nil then
  begin
    ItemData := GetItemData(Node);
    if ItemData <> nil then
      Result := ItemData^.JSONData
    else
      Result := nil;
  end
  else
    Result := nil;
end;

procedure TSOGrid.DoInitNode(ParentNode, Node: PVirtualNode;
  var InitStates: TVirtualNodeInitStates);
var
  ItemData: PSOItemData;
begin
  ItemData := GetItemData(Node);
  if (ItemData <> nil) and (Data<>Nil) and (Node^.Index < Data.AsArray.Length) then
  begin
    //This increment the refcount of the interface
    ItemData^.JSONData := Data.AsArray[Node^.Index];
    Node^.CheckType := ctCheckBox;
  end;
  inherited DoInitNode(ParentNode, Node, InitStates);
end;

function TSOGrid.GetCellStrValue(N: PVirtualNode; FieldName: string;
  Default: string = ''): string;
var
  idata: ISuperObject;
begin
  idata := GetCellData(N, FieldName);
  if iData = nil then
    Result := Default
  else if iData.DataType = stArray then
    Result := join(',', idata)
  else
    Result := UTF8Encode(idata.AsString);
end;

function TSOGrid.GetSelectedRows: ISuperObject;
var
  N: PVirtualNode;
begin
  N := GetFirstSelected;
  Result := TSuperObject.Create(stArray);
  while (N <> nil) do
  begin
    Result.AsArray.Add(GetNodeSOData(N));
    N := GetNextSelected(N,True);
  end;
end;

procedure TSOGrid.DoAutoAdjustLayout(const AMode: TLayoutAdjustmentPolicy;
  const AXProportion, AYProportion: Double);
var
  i: Integer;
begin
  if (AMode in [lapAutoAdjustForDPI]) then
  begin
    Header.MinHeight := max(18,round(Header.MinHeight * AYProportion));
    Header.MaxHeight := max(18,round(Header.MaxHeight * AYProportion));
    Header.DefaultHeight := max(18,round(Header.DefaultHeight * AYProportion));
    Header.Height := max(18,round(Header.Height * AYProportion));

    for i := 0 to header.Columns.Count-1 do
    begin
      header.Columns[i].MaxWidth:=round(header.Columns[i].MaxWidth * AXProportion);
      header.Columns[i].Width:=round(header.Columns[i].Width * AXProportion);
      header.Columns[i].MinWidth:=round(header.Columns[i].MinWidth * AXProportion);
    end;
  end;
end;

procedure TSOGrid.DoChange(Node: PVirtualNode);
begin
  inherited DoChange(Node);
  if Assigned(FSelectedAndTotalLabel) then
    SetSelectedAndTotalLabel(FSelectedAndTotalLabel);
end;

procedure TSOGrid.DoEnter;
begin
  inherited DoEnter;
  FillPopupMenu;
end;

procedure TSOGrid.DoExit;
begin
  CleanPopupMenu;
  inherited DoExit;
end;

procedure TSOGrid.DoContextPopup(aMousePos: TPoint; var aHandled: Boolean);
begin
  // on MacOS and Linux DoContextPopup is called even when user clicks on Header
  // - this will prevent not call PopupMenu from grid, instead using Header.PopupMenu
  if Header.InHeader(aMousePos) then
  begin
    aHandled := True;
    exit;
  end;
  CleanPopupMenu;
  FillPopupMenu;
  inherited DoContextPopup(aMousePos, aHandled);
end;

procedure TSOGrid.DoHeaderMouseDown(aButton: TMouseButton; aShift: TShiftState;
  aX, aY: Integer);
begin
  if not Assigned(Header.PopupMenu) then
    Header.PopupMenu := TSOHeaderPopupMenu.Create(self);
  if Header.PopupMenu is TSOHeaderPopupMenu then
    with Header.PopupMenu as TSOHeaderPopupMenu do
    begin
      Header.PopupMenu.PopupComponent := self;
      FillPopupMenu;
    end;
  inherited DoHeaderMouseUp(aButton, aShift, aX, aY);
end;

procedure TSOGrid.DoEditValidated(const aColumn: TSOGridColumn;
  const aCurValue: Variant; var aNewValue: Variant; var aAbort: Boolean);
begin
  if Assigned(fOnEditValidated) then
    fOnEditValidated(self, aColumn, aCurValue, aNewValue, aAbort);
end;

function TSOGrid.DoNodeFiltering(aNode: PVirtualNode): Boolean;
begin
  result := False;
  if Assigned(fOnNodeFiltering) then
    fOnNodeFiltering(self, aNode, result);
end;

procedure TSOGrid.DoBeforeAddingChartSource(aColumn: TSOGridColumn;
  var aX, aY: Double; var aLabel: string; var aColor: TColor);
begin
  if Assigned(fOnBeforeAddingChartSource) then
    fOnBeforeAddingChartSource(self, aColumn, aX, aY, aLabel, aColor);
end;

procedure TSOGrid.DoChartTitle(aChart: TChart; aColumn: TSOGridColumn;
  var aFlags: TTisChartChangeFlags);
var
  vTitle: string;
begin
  if Assigned(OnDefaultChartTitle) then
  begin
    vTitle := '';
    OnDefaultChartTitle(self, aChart, aColumn, aFlags, vTitle);
  end
  else
    vTitle := 'Chart per ' + aColumn.Text;
  if Assigned(fOnChartTitle) then
    fOnChartTitle(self, aChart, aColumn, aFlags, vTitle);
  aChart.Title.Text.Text := vTitle;
end;

procedure TSOGrid.DoChartFillSource(aChart: TChart; aSource: TListChartSource;
  var aFlags: TTisChartFillSourceFlags);

  function Darkened(aValue: TColor): TColor;
  var
    r, g, b: Byte;
  begin
    r := GetRValue(aValue);
    g := GetGValue(aValue);
    b := GetBValue(aValue);
    result := RGB(
      r - MulDiv(r, 15, 100),
      g - MulDiv(g, 15, 100),
      b - MulDiv(b, 15, 100)
    );
  end;

  function Compute(aRow: ISuperObject): Double;
  var
    vField: ISuperObject;
  begin
    result := 1;
    if (aRow <> nil) and Header.Columns.IsValidColumn(aFlags.ValueColumnIndex) then
    begin
      vField := RowField(aRow, FindColumnByIndex(aFlags.ValueColumnIndex).PropertyName);
      if (vField <> nil) and (vField.AsDouble <> 0) then
        result := vField.AsDouble;
    end;
  end;

  procedure AddSource(aColumn: TSOGridColumn; aDefX, aDefY: Double; const aDefLabel: string);
  var
    vDefX, vDefY: Double;
    vDefLabel: string;
    vDefColor: TColor;
  begin
    vDefX := aDefX;
    vDefY := aDefY;
    vDefLabel := aDefLabel;
    vDefColor := Darkened(RGBToColor(Random(256), Random(256), Random(256)));
    DoBeforeAddingChartSource(aColumn, vDefX, vDefY, vDefLabel, vDefColor);
    if Length(vDefLabel) > ChartOptions.MaxLabelLength then
      vDefLabel := Copy(vDefLabel, 1, ChartOptions.MaxLabelLength) + '...';
    aSource.Add(vDefX, vDefY, vDefLabel, vDefColor);
  end;

var
  vColumn: TSOGridColumn;
  vObj: PDocVariantData;
  vLabels: TDocVariantData;
  vIndex, vMostUsedCount: Integer;
  vOthersCount: Double;
  vValue: RawUtf8;
  vNodes: TVTVirtualNodeEnumeration;
  vNode: PVirtualNode;
begin
  vLabels.InitFast;
  vColumn := FocusedColumnObject;
  // if one or none rows selected, assume that all (visible) rows have to be shown in the chart
  if Self.SelectedCount > 1 then
    vNodes := SelectedNodes
  else
    vNodes := Self.VisibleNodes;

  for vNode in vNodes do
  begin
    vValue := self.StaticText[vNode, vColumn.Index];
    vIndex := vLabels.SearchItemByProp('field', vValue, not FilterOptions.CaseInsensitive);
    if vIndex >= 0 then
    begin
      with _Safe(vLabels.Value[vIndex{%H-}])^ do
        D['count'] := D['count'] + Compute(Self.GetNodeSOData(vNode));
    end
    else
      vLabels.AddItem(_ObjFast(['field', vValue, 'count', Compute(Self.GetNodeSOData(vNode))]));
  end;

  vMostUsedCount := 0;
  vOthersCount := 0;
  if aFlags.MostUsedValues.Enabled then
    vLabels.SortArrayByFields(['count', vColumn.PropertyName], nil, nil, True);
  Randomize;
  for vObj in vLabels.Objects do
  begin
    if aFlags.MostUsedValues.Enabled then
    begin
      Inc(vMostUsedCount);
      if vMostUsedCount <= aFlags.MostUsedValues.Count then
        AddSource(vColumn, 0, vObj^.D['count'], vObj^.S['field'])
      else
        vOthersCount := vOthersCount + vObj^.D['count'];
    end
    else
      AddSource(vColumn, 0, vObj^.D['count'], vObj^.S['field']);
  end;
  if vOthersCount > 0 then
    AddSource(vColumn, 0, vOthersCount, GSConst_GridChartOthersLabel);
end;

procedure TSOGrid.DoChartChange(aChart: TChart; var aFlags: TTisChartChangeFlags);
var
  vColumn: TSOGridColumn;
begin
  vColumn := FocusedColumnObject;
  if not aFlags.Title.Customized then
    DoChartTitle(aChart, vColumn, aFlags);
  if Assigned(fOnChartChange) then
    fOnChartChange(self, aChart, vColumn, aFlags);
end;

procedure TSOGrid.FixDesignFontsPPI(const ADesignTimePPI: Integer);
begin
  inherited FixDesignFontsPPI(ADesignTimePPI);
  DoFixDesignFontPPI(Header.Font, ADesignTimePPI);
end;

procedure TSOGrid.ScaleFontsPPI(const AToPPI: Integer; const AProportion: Double
  );
begin
  inherited ScaleFontsPPI(AToPPI, AProportion);
  DoScaleFontPPI(Header.Font, AToPPI, AProportion);
end;

function TSOGrid.CheckedRows: ISuperObject;
var
  N: PVirtualNode;
begin
  N := GetFirstChecked;
  Result := TSuperObject.Create(stArray);
  while (N <> nil) do
  begin
    Result.AsArray.Add(GetNodeSOData(N));
    N := GetNextChecked(N,csCheckedNormal,True);
  end;
end;

function TSOGrid.DoCreateEditor(Node: PVirtualNode; Column: TColumnIndex): IVTEditLink;
begin
  Result := TSOStringEditLink.Create;
end;

function TSOGrid.DoCompare(Node1, Node2: PVirtualNode; Column: TColumnIndex): integer;
var
  n1, n2, d1, d2: ISuperObject;
  propname: string;
  compresult : TSuperCompareResult;
begin
  Result := inherited DoCompare(Node1, Node2,Column);

  n1 := Nil;
  n2 := Nil;

  // pending appended node appears at the end
  if FPendingAppendObject<>Nil then
  begin
    n1 := GetNodeSOData(Node1);
    if (n1<>Nil) and (n1 = FPendingAppendObject) then
      result := 1
    else
    begin
      n2 := GetNodeSOData(Node2);
      if (n2<>Nil) and (n2 = FPendingAppendObject) then
        result := -1;
    end;
  end;

  if (result = 0) and (Column >= 0) then
  begin
    propname := TSOGridColumn(Header.Columns[column]).PropertyName;
    if n1 = Nil then
      n1 := GetNodeSOData(Node1);
    if n2 = Nil then
      n2 := GetNodeSOData(Node2);

    if Assigned(OnSOCompareNodes) then
    begin
      if propname <> '' then
        OnSOCompareNodes(Self, n1, n2,[propname], Result)
      else
        OnSOCompareNodes(Self, n1, n2, FKeyFieldsList, Result)
    end
    else
    begin
      if (propname<>'') and (n1 <> nil) and (n2 <> nil) then
      begin
        d1 := RowField(n1, propname);
        d2 := RowField(n2, propname);
        if d1=nil then d1:=SO('""');
        if d2=nil then d2:=SO('""');
        if (d1 <> nil) and (d2 <> nil) then
        begin
          CompResult := d1.Compare(d2);
          case compresult of
            cpLess : Result := -1;
            cpEqu  : Result := 0;
            cpGreat : Result := 1;
            cpError :  Result := strcompare(RowFieldText(n1, propname), RowFieldText(n2, propname));
          end;
        end
        else
          Result := -1;
      end
      else
        Result := 0;
    end;
  end;
end;

procedure TSOGrid.DoHeaderClickSort(HitInfo: TVTHeaderHitInfo);
begin
  if (HitInfo.Shift=[]) and (HitInfo.Button = mbLeft) then
  begin
    if Header.SortColumn = HitInfo.Column then
    begin
      if Header.SortDirection = sdAscending then
        Header.SortDirection := sdDescending
      else if Header.SortDirection = sdDescending then
      begin
        Header.SortColumn := -1;
        Header.SortDirection := sdAscending;
      end;
    end
    else
    begin
      Header.SortColumn := HitInfo.Column;
      Header.SortDirection := sdAscending;
    end;
  end;
end;

// Return list of nodes which match the sodata key (multiple fields)
// If FKeyFieldsList is not empty, only fields from FKeyFieldsList are taken n account from sodata
function TSOGrid.NodesForKey(sodata: ISuperObject): TNodeArray;
var
  ASO: ISuperObject;
  p: PVirtualNode;
  key: ISuperObject;
begin
  SetLength(Result, 0);
  if sodata= Nil then
    Exit;
  if sodata.AsObject = Nil then
    exit;
  key := SOExtractFields(sodata,FKeyFieldsList);
  p := GetFirst(True);
  while (p <> nil) do
  begin
    ASO := GetNodeSOData(p);
    if (ASO <> nil) and ((ASO = key) or (SOCompareByKeys(ASO,key,FKeyFieldsList)=cpEqu)) then
    begin
      SetLength(Result, length(Result) + 1);
      Result[length(Result) - 1] := p;
    end;
    p := GetNext(p,True);
  end;
end;

function TSOGrid.NodesForKeyStr(Keyname,Keyvalue: String): TNodeArray;
var
  ASO: ISuperObject;
  p: PVirtualNode;
begin
  SetLength(Result, 0);
  p := GetFirst(True);
  while (p <> nil) do
  begin
    ASO := GetNodeSOData(p);
    if (ASO <> nil) and (ASO.S[UTF8Decode(Keyname)] = UTF8Decode(KeyValue)) then
    begin
      SetLength(Result, length(Result) + 1);
      Result[length(Result) - 1] := p;
    end;
    p := GetNext(p,True);
  end;
end;


procedure TSOGrid.AddRows(SOArray: ISuperObject;AllowDuplicates:Boolean=False);
var
  ToAdd, vRow: ISuperObject;
  vIndex: TSORowIndex;
begin
  if not Assigned(SOArray) then
    Exit;

  BeginUpdate;
  if (Data = nil) or (Data.AsArray = nil) then
    Data := TSuperObject.Create(stArray);
  try
    if AllowDuplicates then
      for ToAdd in SOArray do
        Data.AsArray.Add(ToAdd)
    else
    begin
      vIndex := TSORowIndex.Create(KeyFieldsList, DataLength);
      try
        for vRow in Data do
          vIndex.Add(vRow);
        for ToAdd in SOArray do
          // don't add if already in grid...
          if not vIndex.Contains(ToAdd) then
          begin
            Data.AsArray.Add(ToAdd);
            // new rows without key are not duplicates of each other
            if (ToAdd <> nil) and not vIndex.IsVoidKey(ToAdd) then
              vIndex.Add(ToAdd);
          end;
      finally
        vIndex.Free;
      end;
    end;
  finally
    EndUpdate;
    // Load all nodes
    LoadData;
  end;
end;

procedure TSOGrid.DeleteRows(SOArray: ISuperObject);
var
  ToDelete: ISuperObject;
  i: integer;
  ANode: PVirtualNode;
  ANodesArray: TNodeArray;
  PrevReadOnly: Boolean;
  vIndex: TSORowIndex;
begin
  if not Assigned(SOArray) or (Data = nil) or (Data.AsArray = nil) then
    Exit;
  // DeleteNode does nothing if the tree is read only
  PrevReadOnly := toReadOnly in TreeOptions.MiscOptions;
  TreeOptions.MiscOptions := TreeOptions.MiscOptions - [toReadOnly];
  BeginUpdate;
  vIndex := TSORowIndex.Create(nil, 0); // rows are compared by reference
  try
    for ToDelete in SOArray do
      vIndex.Add(ToDelete);

    //Remove from SO backend
    for i := Data.AsArray.Length-1 downto 0 do
      if vIndex.Contains(Data.AsArray[i]) then
        Data.AsArray.Delete(i);

    //Remove from node array
    SetLength(ANodesArray, 0);
    ANode := GetFirst(True);
    while ANode <> nil do
    begin
      if vIndex.Contains(GetNodeSOData(ANode)) then
        Insert(ANode, ANodesArray, Length(ANodesArray));
      ANode := GetNext(ANode, True);
    end;
    // from last to first, so only the last deletion has to reindex the nodes
    for i := High(ANodesArray) downto 0 do
      DeleteNode(ANodesArray[i], i = 0);
  finally
    vIndex.Free;
    EndUpdate;
    if PrevReadOnly then
      TreeOptions.MiscOptions := TreeOptions.MiscOptions + [toReadOnly];
  end;
end;

procedure TSOGrid.DeleteSelectedRows;
begin
  DoDeleteRows(Self);
end;

function TSOGrid.NodesForData(sodata: ISuperObject): TNodeArray;
var
  ASO: ISuperObject;
  p: PVirtualNode;
begin
  SetLength(Result, 0);
  if sodata= Nil then
    Exit;
  if sodata.AsObject = Nil then
    exit;
  p := GetFirst(True);
  while (p <> nil) do
  begin
    ASO := GetNodeSOData(p);
    if (ASO <> nil) and (ASO = sodata) then
    begin
      SetLength(Result, length(Result) + 1);
      Result[length(Result) - 1] := p;
    end;
    p := GetNext(p,True);

  end;
end;

procedure TSOGrid.InvalidateFordata(sodata: ISuperObject);
var
  p: PVirtualNode;
begin
  if not Assigned(sodata) then
    Exit;
  p := GetFirst(True);
  while (p <> nil) do
  begin
    if GetNodeSOData(p) = sodata then
      InvalidateNode(p);
    p := GetNext(p,True);
  end;
end;

function TSOGrid.GetFocusedColumnObject: TSOGridColumn;
begin
  if (FocusedColumn>=0) and Header.Columns.IsValidColumn(FocusedColumn) then
    result := TSOGridColumn(Header.Columns[FocusedColumn])
  else
    result := Nil;
end;

procedure TSOGrid.SaveSettingsToIni(inifilename: string);
var
  b64: string;
  inifile: TIniFile;
begin
  b64 := EncodeStringBase64(UTF8Encode(Settings.AsJSon));
  IniFile := TIniFile.Create(inifilename);
  try
    inifile.WriteString(IniSection, Name, b64);
  finally
    FreeAndNil(iniFile);
  end;
end;

procedure TSOGrid.LoadSettingsFromIni(inifilename: string);
var
  b64: string;
  inifile: TIniFile;
begin
  IniFile := TIniFile.Create(inifilename);
  try
    b64 := inifile.readString(IniSection, Name, '');
    if b64 <> '' then
    begin
      Settings := SO(UTF8Decode(DecodeStringBase64(b64)));
    end;
  finally
    FreeAndNil(iniFile);
  end;
end;

procedure TSOGrid.DoCopyToClipBoard(Sender: TObject);
var
  st: string;
begin
  Clipboard.Open;
  try
    Clipboard.Clear;
    st := ContentToUTF8(tstSelected, ';');
    ClipAdd(CF_Text, st);

    st := UTF8Encode(SelectedRows.AsJSon(True));
    Clipboard.AddFormat(ClipbrdJson, st[1], Length(st));

  finally
    Clipboard.Close;
  end;
end;

procedure TSOGrid.DoCopyCellToClipBoard(Sender: TObject);
var
  focusedField,st: ansistring;
  row,cells : ISuperObject;
begin
  if (FocusedColumnObject<>Nil) and (FocusedRow<>Nil) then
  begin
    Clipboard.Open;
    try
      Clipboard.Clear;
      focusedField:=FocusedColumnObject.PropertyName;
      cells := TSuperObject.Create(stArray);
      for row in SelectedRows do
        cells.AsArray.Add(UTF8Decode(RowFieldText(row, focusedField)));
      st := Join(#13#10,cells);
      ClipAdd(CF_Text, st);

      st := UTF8Encode(cells.AsJSon(True));
      Clipboard.AddFormat(ClipbrdJson, st[1], Length(st));

    finally
      Clipboard.Close;
    end;
  end;
end;

procedure TSOGrid.DoCopySpecialToClipboard(aSender: TObject);
var
  buf: RawByteString;
  efo: TSOGridExportFormatOptionAdapter;
  tst: TSOGridTextSourceTypeAdapter;
  params: record
    Selection: TVSTTextSourceType;
    Format: TSOGridExportFormatOption;
    Columns: record
      VisibleOnly: Boolean;
      Translated: Boolean;
    end;
  end;
  form: TVisCopySpecial;
begin
  form := TVisCopySpecial.Create(self.Owner);
  try
    Clipboard.Open;
    efo.EnumsToStrings(form.FormatCombo.Items, [efoCsv, efoJson]);
    form.FormatCombo.ItemIndex := 0;
    tst.EnumsToStrings(form.SelectionCombo.Items);
    form.SelectionCombo.ItemIndex := 0;
    if form.ShowModal <> mrOK then
      exit;
    Clipboard.Clear;
    params.Selection := tst.CaptionToEnum(form.SelectionCombo.Text);
    params.Format := efo.CaptionToEnum(form.FormatCombo.Text);
    params.Columns.VisibleOnly := form.ColumnsVisibleOnlyCheckBox.Checked;
    params.Columns.Translated := form.TranslatedColumnsCheckBox.Checked;
    case params.Format of
      efoCsv:
      begin
        buf := ContentToCsv(params.Selection, ',', params.Columns.VisibleOnly, params.Columns.Translated);
        ClipAdd(CF_Text, buf);
      end;
      efoJson:
      begin
        buf := ContentToJson(params.Selection, params.Columns.VisibleOnly);
        ClipAdd(CF_Text, buf);
        Clipboard.AddFormat(ClipbrdJson, buf[1], Length(buf)+1);
      end;
    else
      raise Exception.Create('Format not enabled to copy from it.');
    end;
  finally
    Clipboard.Close;
    form.Free;
  end;
end;

procedure TSOGrid.DoCutToClipBoard(Sender: TObject);
begin
  if Assigned(FOnCutToClipBoard) then
    FOnCutToClipBoard(Sender);
end;

procedure TSOGrid.DoDeleteRows(Sender: TObject);
var
  todelete: ISuperObject;
  newFocusedNode:PVirtualNode;
  ANodes:TNodeArray;

begin
  if not assigned(Data) or (SelectedCount=0) then
    Exit;
  if Assigned(FOnNodesDelete) then
  begin
    todelete := SelectedRows;
    FOnNodesDelete(self,todelete);
  end
  else
  begin
    if Assigned(Data) 
      and (Dialogs.MessageDlg(GSConst_Confirmation, Format(GSConst_ConfDeleteRow,[SelectedCount]), mtConfirmation, mbYesNoCancel, 0) = mrYes) then
    begin
      todelete := SelectedRows;
      newFocusedNode := Nil;
      if todelete.AsArray.Length>0 then
      begin
        ANodes := NodesForData(todelete.AsArray[0]);
        if length(ANodes)>0 then
          newFocusedNode := ANodes[0];
        if newFocusedNode <> Nil then
          newFocusedNode:=GetPreviousVisible(newFocusedNode);
        DeleteRows(todelete);
      end;
      if newFocusedNode<>Nil then
      begin
        FocusedNode:= newFocusedNode;
        Selected[FocusedNode] := True;
      end;
    end;
  end;
end;

procedure TSOGrid.PasteRows(Rows: ISuperObject);
var
  row: ISuperObject;
  canpaste: Boolean;
begin
  if Rows = nil then
    Exit;
  if (Data = Nil) or (Data.AsArray = nil) then
    Data := TSuperObject.Create(stArray);
  for row in Rows do
  begin
    if Assigned(FOnBeforePaste) then
      canpaste := FOnBeforePaste(Self,row)
    else
      canpaste := True;
    if canpaste then
      Data.AsArray.Add(row);
  end;
  LoadData;
end;

procedure TSOGrid.DoPaste(Sender: TObject);
begin
  PasteRows(ClipboardSOData);
end;

procedure TSOGrid.DoSelectAllRows(Sender: TObject);
begin
  SelectAll(True);
end;

procedure TSOGrid.DoPrint(Sender: TObject);
begin
  raise Exception.Create('Not implemented');
end;

procedure TSOGrid.DoCustomizeColumns(Sender: TObject);
begin
  Header.PopupMenu.PopUp;
end;

procedure TSOGrid.DoAdvancedCustomizeColumns(Sender: TObject);
begin
  Customize;
end;

procedure TSOGrid.DoShowChart(aSender: TObject);
var
  vColumn: TSOGridColumn;
  vIndex: Integer;
  vChartForm: TVisGridChartForm;
  vFlags: TTisChartChangeFlags;
begin
  vColumn := FocusedColumnObject;
  if Assigned(vColumn) and vColumn.AllowChart then
  begin
    vChartForm := TVisGridChartForm.Create(Owner);
    try
      vFlags.Init;
      for vIndex := 0 to vChartForm.ComponentCount-1 do
        if vChartForm.Components[vIndex] is TChart then
          with vChartForm.Components[vIndex] as TChart do
            DoChartTitle(vChartForm.Components[vIndex] as TChart, vColumn, vFlags);
      vChartForm.OnChartChange := @DoChartChange;
      vChartForm.OnChartFillSource := @DoChartFillSource;
      // add columns
      for vIndex := 0 to Header.Columns.Count - 1 do
      begin
        with Header.Columns[vIndex] as TSOGridColumn do
        begin
          if coVisible in Options then
            vChartForm.PieValuesCombo.Items.AddObject(Text + ' (' + Utf8ToString(PropertyName) + ')',
              TObject(PtrInt(vIndex))); // see PieValuesIndexAsColumnIndex
        end;
      end;
      vChartForm.MostUsedCheckbox.Checked := ChartOptions.MostUsedValues.Enabled;
      vChartForm.TopMostUsedEdit.Value := ChartOptions.MostUsedValues.Count;
      vChartForm.Settings := vColumn.ChartSettings;
      vChartForm.ShowModal;
      vColumn.ChartSettings := vChartForm.Settings;
    finally
      vChartForm.Free;
    end;
  end;
end;

procedure TSOGrid.DoExpandAll(Sender: TObject);
begin
  FullExpand;
end;

procedure TSOGrid.DoCollapseAll(Sender: TObject);
begin
  FullCollapse;
end;

procedure TSOGrid.Notification(AComponent: TComponent; Operation: TOperation);
begin
  Inherited Notification(AComponent,Operation);
  if Operation = opRemove then
  begin
    if AComponent = FSelectedAndTotalLabel then
      FSelectedAndTotalLabel := nil;
    if (FPopupMenuOptions <> nil) and (AComponent = FPopupMenuOptions.FImages) then
      FPopupMenuOptions.FImages := nil;
  end;
end;

procedure TSOGrid.Clear;
var
  PrevReadOnly: Boolean;
begin
  PrevReadOnly := toReadOnly in TreeOptions.MiscOptions;
  TreeOptions.MiscOptions := TreeOptions.MiscOptions - [toReadOnly];
  inherited Clear;
  if PrevReadOnly then
    TreeOptions.MiscOptions := TreeOptions.MiscOptions + [toReadOnly];
  FData := nil;
end;

function SortColumnsPosition(c1,c2:TCollectionItem):integer;
begin
  Result := CompareValue(TSOGridColumn(c1).Tag, TSOGridColumn(c2).Tag);
end;

procedure TSOGrid.ReorderColumns;
var
  i:TColumnIndex;
  FocColumn:TSOGridColumn;
begin
  try
    FocColumn:=FocusedColumnObject;
    for i:=0 to Header.Columns.Count-1 do
      Header.Columns[i].Tag:=Header.Columns[i].Position;
    Header.Columns.Sort(@SortColumnsPosition);
    for i:=0 to Header.Columns.count-1 do
      Header.Columns[i].Position :=  TSOGridColumn(Header.Columns[i]).Index ;
  finally
    FocusedColumnObject := FocColumn;
  end;
end;

procedure TSOGrid.Customize;
var
  i:Integer;
  col : TSOGridColumn;
  target : TSOGrid;
begin
  BeginUpdate;
  try
    With TSOGridEditor.Create(Application) do
    try
        target := self;
        asogrid.Header.Height:=target.Height;
        for i:=0 to target.Header.Columns.count-1 do
        begin
           col := ASOGrid.Header.Columns.Add as TSOGridColumn;
           col.Assign(target.Header.Columns[i]);
           col.Options:=target.Header.Columns[i].Options;
        end;
        asogrid.Settings := target.Settings;
        asogrid.FilterOptions.Assign(target.FilterOptions);
        if ASOGrid.data = Nil then
          ASOGrid.Data := TSuperObject.Create(stArray);
        if ASOGrid.Data.AsArray.Length=0 then
        begin
          ASOGrid.Data.AsArray.Add(TSuperObject.Create);
          ASOGrid.LoadData;
        end;
        if ShowModal = mrOK then
        begin
          target.Header.Columns.Clear;
          for i:=0 to asogrid.Header.Columns.count-1 do
          begin
             col := target.Header.Columns.Add as TSOGridColumn;
             col.Assign(asogrid.Header.Columns[i]);
          end;
          target.Settings := asogrid.Settings;
          target.FilterOptions.Assign(asogrid.FilterOptions);
        end;
    finally
      Free;
    end;

  finally
    EndUpdate;
  end;
end;

procedure TSOGrid.NotifyChange(EventType:TSODataEvent;Row:ISuperObject;OldValues,NewValues:ISuperObject);
begin
  //deFieldChange, deDataSetChange,deUpdateRecord, deUpdateState,deFieldListChange
  if not (csDestroying in ComponentState) then
  begin
    if (EventType in [deUpdateRecord]) and (Row<>Nil) then
      InvalidateFordata(Row)
    else if EventType in [deUpdateState,deDataSetChange,deAddrecord,deDeleteRecord] then
      LoadData
    else
      Invalidate;
  end;
end;

procedure TSOGrid.DoBeforeCellPaint(aCanvas: TCanvas; aNode: PVirtualNode;
  aColumn: TColumnIndex; aCellPaintMode: TVTCellPaintMode; aCellRect: TRect;
  var aContentRect: TRect);
begin
  //Pour affichage lignes multiselect en gris clair avec cellule focused en bleu
  if (aCellPaintMode = cpmPaint) and (toMultiSelect in TreeOptions.SelectionOptions) and
    (vsSelected in aNode^.States) then
  begin
    if not Focused or (aColumn <> FocusedColumn) or (aNode <> FocusedNode) then
    begin
      aCanvas.Brush.Color := clLtGray;
      aCanvas.FillRect(aCellRect);
    end
    else
    if (aColumn = FocusedColumn) and (aNode = FocusedNode) and Focused then
    begin
      aCanvas.Brush.Color := Colors.SelectionRectangleBlendColor;
      aCanvas.FillRect(aCellRect);
    end;
  end
  else
  if (aCellPaintMode = cpmPaint) and not (toMultiSelect in TreeOptions.SelectionOptions) and
     (aNode = FocusedNode) then
  begin
    if (aColumn <> FocusedColumn) then
    begin
      aCanvas.Brush.Color := clLtGray;
      aCanvas.FillRect(aCellRect);
    end
    else
    begin
      aCanvas.Brush.Color := Colors.SelectionRectangleBlendColor;
      aCanvas.FillRect(aCellRect);
    end;
  end;
  inherited DoBeforeCellPaint(aCanvas, aNode, aColumn, aCellPaintMode, aCellRect, aContentRect);
end;

procedure TSOGrid.DoTextDrawing(var aPaintInfo: TVTPaintInfo;
  const aText: string; aCellRect: TRect; aDrawFormat: cardinal);
var
  vHue, vSaturation, vLightness: Byte;
begin
  // to display multiselect rows in light gray with focused cell in blue
  if (Focused or not (toHideSelection in TreeOptions.PaintOptions) or (toPopupMode in TreeOptions.PaintOptions))  and
        (vsSelected in aPaintInfo.Node^.States) and
        (aPaintInfo.Node = FocusedNode) and
        (aPaintInfo.Column = FocusedColumn) then
    aPaintInfo.Canvas.Font.Color := Colors.SelectionTextColor
  else
  begin
    ColorToHLS(aPaintInfo.Canvas.Brush.Color, vHue, vLightness, vSaturation);
    if vLightness>128 then
      aPaintInfo.Canvas.Font.Color := clBlack
    else
      aPaintInfo.Canvas.Font.Color := clWhite;
  end;
  inherited DoTextDrawing(aPaintInfo, aText, aCellRect, aDrawFormat);
end;

procedure TSOGrid.DoBeforeItemErase(aCanvas: TCanvas; aNode: PVirtualNode;
  const aItemRect: TRect; var aColor: TColor; var aEraseAction: TItemEraseAction);
var
  vHue, vSaturation, vLightness: Byte;
begin
  if fZebraPaint and (aNode <> nil) and Odd(aNode^.Index) then
  begin
    ColorToHLS(aColor, vHue, vLightness, vSaturation);
    if vLightness < fZebraLightness then
      aColor := HLStoColor(vHue, Byte((UInt16(vLightness) - UInt16(fZebraLightness)) and High(UInt8)), vSaturation)
    else
      aColor := HLStoColor(vHue, Byte((UInt16(vLightness) + UInt16(fZebraLightness)) and High(UInt8)), vSaturation);
    aEraseAction := eaColor;
  end;
  inherited DoBeforeItemErase(aCanvas, aNode, aItemRect, aColor, aEraseAction);
end;

function TSOGrid.FindText(Txt: string): PVirtualNode;
begin
  Result := Nil;
  TextToFind := Txt;
  FStartSearchNode := nil;
  TextFound := False;
  DoFindNext(Self);
  if TextFound then
    Result := FocusedNode;
end;

procedure TSOGrid.FindDlgFind(Sender: TObject);
begin
  if (FindDlg.FindText <> TextToFind) then
  begin
    if toFullRowSelect in TreeOptions.SelectionOptions then
      ColumnToFind := -1
    else
      ColumnToFind := FocusedColumn;

    TextToFind := FindDlg.FindText;
    DoFindNext(Sender);
    if TextFound then
      FindDlg.CloseDialog;
  end
  else
    DoFindNext(Sender);
end;

procedure TSOGrid.DoFindText(Sender: TObject);
begin
  FStartSearchNode := nil;
  TextFound := False;
  TextToFind:='';
  DoFindNext(Sender);
end;

procedure TSOGrid.DoFindNext(Sender: TObject);
var
  col: integer;
  p: PVirtualNode;

  function match(node: PVirtualNode; Txt: string): integer;
  var
    i: integer;
    cellTxt: string;
  begin
    txt := LowerCase(txt);
    Result := -1;
    cellTxt := '';
    if FColumnToFind >= 0 then
    begin
      DoGetText(node, FColumnToFind, ttNormal, cellTxt);
      if (not (frWholeWord in FindDlg.Options) and (pos(txt, LowerCase(cellTxt)) > 0)) or
        (txt = LowerCase(cellTxt)) then
      begin
        Result := FColumnToFind;
        TextFound := True;
        exit;
      end;
    end
    else
      for i := 0 to Header.Columns.Count - 1 do
      begin
        if not (coVisible in Header.Columns[i].Options) then
          Continue;
        DoGetText(node, i, ttNormal, cellTxt);
        if not (frWholeWord in FindDlg.Options) and (pos(txt, LowerCase(cellTxt)) > 0) or
          (txt = LowerCase(cellTxt)) then
        begin
          TextFound := True;
          Result := i;
          exit;
        end;
      end;
  end;

begin
  //On part de la ligne en cours
    if (TextToFind = '') then
        FindDlg.Execute
    else
    try
    p := FocusedNode;
    TextFound := False;

    // hidden (filtered) nodes are never reached, so they can't be a start point
    if (FStartSearchNode <> nil) and not FullyVisible[FStartSearchNode] then
      FStartSearchNode := nil;
    if (p <> nil) and not FullyVisible[p] then
    begin
      p := GetFirstVisible;
      FocusedNode := p;
    end;

    if p <> nil then
    begin
      //depart de recherche. teste la ligne en cours
      if (FStartSearchNode = nil) then
      begin
        FStartSearchNode := P;
        col := match(p, FTextToFind);
        if col >= 0 then
        begin
          FocusedColumn := col;
          Exit;
        end;
      end;

      //on teste a partir du suivant
      if (FindDlg <> Nil) and not (frDown in FindDlg.Options) then
        P := GetPreviousVisible(P)
      else
        P := GetNextVisible(P);

      while (p <> nil) and (p <> FStartSearchNode) do
      begin
        col := match(p, FTextToFind);
        if col >= 0 then
        begin
          SelectNodes(p,p,False);
          FocusedNode := p;
          FocusedColumn := col;
          SetFocusSafe;
          Exit;
        end;

        //on teste a partir du suivant
        if (FindDlg <> Nil) and not (frDown in FindDlg.Options) then
          P := GetPreviousVisible(P)
        else
          P := GetNextVisible(P);

        // on reboucle sur le debut
        if p = nil then
          if (FindDlg <> Nil) and not (frDown in FindDlg.Options) then
            P := GetLastVisible
          else
            P := GetFirstVisible;
      end;
    end;
    FStartSearchNode := nil;
    ShowMessageFmt(GSConst_NoRecordFind,[TextToFind]);
  finally
  end;
end;

procedure TSOGrid.DoFindReplace(Sender: TObject);
begin
  if ReplaceDialog = nil then
    ReplaceDialog := TReplaceDialog.Create(Self);
  try
    ReplaceDialog.Options := [frDown, frDisableUpDown, frReplace, frReplaceAll,frEntireScope];
    if EditLink<>Nil  then
      ReplaceDialog.FindText :=  (EditLink as TStringEditLink).Edit.Text
    else
      ReplaceDialog.FindText :=  GetCellStrValue(FocusedNode,FocusedPropertyName);
    ReplaceDialog.Execute;
  finally
  end;

end;

function TSOGrid.FocusedPropertyName:String;
begin
  Result := TSOGridColumn(Header.Columns[FocusedColumn]).PropertyName;
end;

function TSOGrid.GetData: ISuperObject;
begin
  // Side effect if we use Data = Nil as an indicator of lazy loading.
  //if not Assigned(FData) then
  //  FData := TSuperObject.Create(stArray);
  Result := FData;
end;

function TSOGrid.GetFocusedRow: ISuperObject;
var
  N: PVirtualNode;
begin
  N := FocusedNode;
  if N<>Nil then
    Result := GetNodeSOData(N)
  else
    Result := Nil;
end;

function TSOGrid.GetGridSettings: String;
begin
  Result := EncodeStringBase64(UTF8Encode(Settings.AsJSon));
end;

function TSOGrid.GetKeyFieldsNames: String;
begin
  result := StrJoin(';',FKeyFieldsList);
end;

procedure TSOGrid.DoUndoLastUpdate(Sender: TObject);
begin
end;

procedure TSOGrid.DoRevertRecord(Sender: TObject);
begin
end;

Function GetTempFileName(Const Prefix,ext : String) : String;
Var
  I : Integer;
  Start : String;
  Disc  : String;

begin
  Start:=GetTempDir;
  I:=0;
  Disc := '';
  Repeat
    Result:=Format('%s%s%s%s',[Start,Prefix,Disc,ext]);
    Disc := Format('%.5d',[i]);
    Inc(I);
  Until not FileExists(Result);
end;

function TSOGrid.RowsForExport(aSource: TVSTTextSourceType): ISuperObject;
var
  vNode: PVirtualNode;
begin
  case aSource of
    tstAll, tstInitialized:
      result := Data;
    tstVisible:
      begin
        result := TSuperObject.Create(stArray);
        vNode := GetFirstVisible;
        while vNode <> nil do
        begin
          result.AsArray.Add(GetNodeSOData(vNode));
          vNode := GetNextVisible(vNode);
        end;
      end;
  else
    result := SelectedRows;
  end;
end;

function TSOGrid.ContentToCsv(aSource: TVSTTextSourceType;
  const aSeparator: string; aColumnsVisibleOnly: Boolean;
  aColumnsTranslated: Boolean): RawUtf8;
var
  values,Row,Rows,value:ISuperObject;
  i:Integer;
begin
  Rows := RowsForExport(aSource);

  result :='';

  values := TSuperObject.Create(stArray);

  for i:=0 to Header.Columns.Count-1 do
  begin
    if (coVisible in Header.Columns[i].Options) or (not aColumnsVisibleOnly) then
    begin
      if aColumnsTranslated then
        values.AsArray.Add(UTF8Decode(AnsiQuotedStr(StringReplace(TSOGridColumn(Header.Columns[i]).Text,
          TSOGridFilterOptions.DownArrow, '', [rfReplaceAll]), '"')))
      else
        values.AsArray.Add(UTF8Decode(AnsiQuotedStr(TSOGridColumn(Header.Columns[i]).PropertyName, '"')));
    end;
  end;
  Result := Result+Join(aSeparator,values)+LineEnding;
  if Rows <> nil then
  for row in rows do
  begin
    if row = nil then
      Continue;
    values := TSuperObject.Create(stArray);
    for i:=0 to Header.Columns.Count-1 do
    begin
      if (coVisible in Header.Columns[i].Options) or (not aColumnsVisibleOnly) then
      begin
        value := RowField(Row, TSOGridColumn(Header.Columns[i]).PropertyName);
        if (value<>Nil) and not ObjectIsNull((value)) then
        begin
          if value.DataType in [stInt,stDouble,stCurrency] then
            values.AsArray.Add(value.AsString)
          else
            values.AsArray.Add(UTF8Decode(AnsiQuotedStr(UTF8Encode(value.AsString),'"')))
        end
        else
          values.AsArray.Add('""');
      end;
    end;
    Result := Result+Join(aSeparator,values)+LineEnding;
  end;
end;

function TSOGrid.ContentToJson(aSource: TVSTTextSourceType;
  aColumnsVisibleOnly: Boolean): RawUtf8;
var
  exported: ISuperObject;
  json: RawUtf8;
  rows, row: PDocVariantData;
  cols, reduced, res: TDocVariantData;
  colname: RawUtf8;
  value: Variant;
  col: TSOGridColumn;
  c: Integer;
begin
  exported := RowsForExport(aSource);
  if exported = nil then
    Exit('[]');
  json := SynUnicodeToUtf8(exported.AsJSon);
  rows := _Safe(_JsonFastFloat(json));
  cols.InitArray([], JSON_FAST_FLOAT);
  for c := 0 to Header.Columns.Count-1 do
  begin
    col := TSOGridColumn(Header.Columns[c]);
    if ((coVisible in col.Options) or not aColumnsVisibleOnly) then
      cols.AddItemText(col.PropertyName);
  end;
  res.InitArray([], JSON_FAST_FLOAT);
  for row in rows^.Objects do
  begin
    reduced.InitFast(dvObject);
    for colname in cols.ToRawUtf8DynArray do
      // same rule as RowField(): path first, then plain key
      if row^.GetValueByPath(colname, value) then
        reduced.SetValueByPath(colname, value, True)
      else if row^.GetValueIndex(colname) >= 0 then
        reduced.AddValue(colname, row^.Value[colname]);
    if reduced.Count > 0 then
      res.AddItem(Variant(reduced));
    reduced.Clear;
  end;
  result := res.ToJson;
end;

procedure TSOGrid.ExportData(const aFileName: TFileName;
  const aSelection: TVSTTextSourceType);

  procedure _SaveToFile(const aBuffer: RawUtf8);
  var
    buf: PUtf8Char;
    l: LongInt;
    st: File;
  begin
    AssignFile(st, aFileName);
    Rewrite(st,1);
    try
      buf := PUtf8Char(aBuffer + #0);
      l := StrLen(buf);
      BlockWrite(st, buf^, l);
    finally
      CloseFile(st);
    end;
  end;

var
  buf: RawUtf8;
begin
  buf := '';
  case SysUtils.LowerCase(ExtractFileExt(aFileName)) of
    '.csv':
      buf := ContentToCsv(aSelection, ',');
    '.json':
      buf := ContentToJson(aSelection);
    '.html', '.htm':
      buf := StringToUtf8(ContentToHTML(aSelection));
    '.rtf':
      buf := StringToUtf8(ContentToRTF(aSelection));
    '.txt':
      buf := StringToUtf8(ContentToText(aSelection, ','));
  else
    raise Exception.CreateFmt('File extension "%s" is not valid to export.', [ExtractFileExt(aFileName)]);
  end;
  _SaveToFile(buf);
end;

procedure TSOGrid.ExportExcel(Prefix:String='';Selection:TVSTTextSourceType=tstAll;Separator:Char=',');
var
  tempfn:Utf8String;
  txt:Utf8String;
  txtbuf:PChar;
  l:LongInt;
  st:File;
begin
  tempfn:=GetTempFileName(Prefix,'.csv');
  AssignFile(st,tempfn);
  Rewrite(st,1);
  try
    txt := ContentToCsv(Selection,Separator)+#0;
    txtbuf := pchar(txt);
    l := strlen(txtbuf);
    BlockWrite(st,txtbuf^,l);
  finally
    CloseFile(st);
    OpenDocument(tempfn);
  end;
end;

procedure TSOGrid.DoExport(Sender: TObject);

  function _GetSelectionType: TVSTTextSourceType;
  begin
    if (toMultiSelect in TreeOptions.SelectionOptions) then
      result := tstSelected
    else
      result := tstAll;
  end;

var
  dlg: TSaveDialog;
begin
  dlg := TSaveDialog.Create(nil);
  try
    dlg.Title := Application.Title;
    dlg.Filter := GetExportDialogFilter;
    dlg.FileName := 'data';
    dlg.Options := dlg.Options + [ofOverwritePrompt];
    if dlg.Execute then
      ExportData(dlg.FileName, _GetSelectionType);
  finally
    dlg.Free;
  end;
end;


// returns aText using the same JSON type as aCurrent, or a string if it is not possible
function TextToCellData(const aText: string; const aCurrent: ISuperObject): ISuperObject;
const
  NUMBERS = [stInt, stDouble, stCurrency];
var
  vText: UnicodeString;
  vInt: Int64;
begin
  vText := UTF8Decode(aText);
  if (aCurrent <> nil) and not (aCurrent.DataType in [stNull, stString]) then
  begin
    result := TSuperObject.ParseString(PWideChar(vText), True, False);
    if (result <> nil) and
      ((result.DataType = aCurrent.DataType) or
       ((result.DataType in NUMBERS) and (aCurrent.DataType in NUMBERS))) and
      // the parser does not detect integer overflows
      ((result.DataType <> stInt) or TryStrToInt64(aText, vInt)) then
      Exit;
  end;
  result := TSuperObject.Create(vText);
end;

procedure TSOGrid.DoNewText(Node: PVirtualNode; Column: TColumnIndex;
  const AText: string);
var
  ItemData: PSOItemData;
  RowData, NewCellData: ISuperObject;
  PropertyName:String;
begin
  RowData := nil;
  NewCellData := nil;

  if Node <> nil then
  begin
    ItemData := GetItemData(Node);
    if ItemData <> nil then
    begin
      RowData := ItemData^.JSONData;
      if RowData <> nil then
      begin
        if Column >= 0 then
        begin
          PropertyName:=TSOGridColumn(Header.Columns.Items[Column]).PropertyName;
          //standalone grid
          NewCellData := TextToCellData(AText, RowField(RowData, PropertyName));
          SetRowField(RowData, PropertyName, NewCellData);
        end
        else
        begin
          PropertyName:=DefaultText;
          NewCellData := TSuperObject.Create(UTF8Decode(AText));
          RowData[UTF8Decode(DefaultText)] := NewCellData;
        end;
      end;
    end;
  end;
  //reset to allow append
  FPendingAppendObject:=Nil;
  inherited DoNewText(Node, Column, AText);
end;

// hack to allow right click menu on header popup menu  and different popup menu on rows
//   set message.msg to 0 if handled to stop message processing.
type
  TVTHeaderHack = class(TVTHeader);

//Bugfix :
procedure TSOGrid.WndProc(var Message: TLMessage);
var
  Handled: Boolean;

begin
  Handled := False;

  // Try the header whether it needs to take this message.
  if Assigned(Header) and (Header.States <> []) then
    Handled := TVTHeaderHack(Header).HandleMessage(Message);
  if not Handled then
  begin
    // For auto drag mode, let tree handle itself, instead of TControl.
    if not (csDesigning in ComponentState) and
       ((Message.Msg = LM_LBUTTONDOWN) or (Message.Msg = LM_LBUTTONDBLCLK)) then
    begin
      //lclheader
      //when FHeader.FStates = [] it comes until here unlike Delphi (uses NC messages)
      //skip this code when is clicked inside the header
      if (DragMode = dmAutomatic) and (DragKind = dkDrag) and
        not Header.InHeader(SmallPointToPoint(TLMMouse(Message).Pos)) then
      begin
        if IsControlMouseMsg(TLMMouse(Message)) then
          Handled := True;
        if not Handled then
        begin
          ControlState := ControlState + [csLButtonDown];
          Dispatch(Message);  // overrides TControl's BeginDrag
          Handled := True;
        end;
      end;
    end;

    if not Handled and Assigned(Header) then
      Handled := TVTHeaderHack(Header).HandleMessage(Message);

    if not Handled then
    begin
      //lcl: probably  necessary
      {$IFNDEF UNIX}
      if (Message.Msg in [WM_NCLBUTTONDOWN, WM_NCRBUTTONDOWN, WM_NCMBUTTONDOWN]) and not Focused and CanFocus then
        SetFocus;
      {$ENDIF}
      inherited;
    end
    //// BUGFIX Tranquil IT Systems.
    else
       Message.Msg := 0;
    //// end BUGFIX
  end;
end;

{ TSOGridPopupMenuOptions }

procedure TSOGridPopupMenuOptions.SetImages(AValue: TCustomImageList);
begin
  if FImages = AValue then
    Exit;
  if FImages <> nil then
    FImages.RemoveFreeNotification(FGrid);
  FImages := AValue;
  if AValue <> nil then
    AValue.FreeNotification(FGrid);
end;

constructor TSOGridPopupMenuOptions.Create(aGrid: TSOGrid);
begin
  FGrid := aGrid;

  FImages := DefaultImages;
  FAllowChart := DefaultAllowChart;
  FAllowDataExport := DefaultAllowDataExport;
  FShowAdvancedColumnsCustomize := DefaultShowAdvancedColumnsCustomize;
  FAllowChartImageIndex := DefaultAllowChartImageIndex;
  FAllowDataExportImageIndex := DefaultAllowDataExportImageIndex;
  FShowAdvancedColumnsCustomizeImageIndex := DefaultShowAdvancedColumnsCustomizeImageIndex;
  FFindTextImageIndex := DefaultFindTextImageIndex;
  FFindNextImageIndex := DefaultFindNextImageIndex;
  FCutToClipBoardImageIndex := DefaultCutToClipBoardImageIndex;
  FCopyToClipBoardImageIndex := DefaultCopyToClipBoardImageIndex;
  FCopyCellToClipBoardImageIndex := DefaultCopyCellToClipBoardImageIndex;
  FCopySpecialToClipboardImageIndex := DefaultCopySpecialToClipboardImageIndex;
  FPasteImageIndex := DefaultPasteImageIndex;
  FDeleteRowsImageIndex := DefaultDeleteRowsImageIndex;
  FSelectAllRowsImageIndex := DefaultSelectAllRowsImageIndex;
  FCustomizeColumnsImageIndex := DefaultCustomizeColumnsImageIndex;
end;

//----------------- TSOStringEditLink ------------------------------------------------------------------------------------

procedure TSOStringEditLink.EditKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  CanAdvance: Boolean;
  vGrid: TSOGrid;
  vColumn: TColumnIndex;
begin
  CanAdvance := True;
  case Key of
    VK_ESCAPE:
      if CanAdvance then
      begin
        fControl.Internal.OnExit := nil; // prevents an Access Violation
        fGrid.SetFocusSafe; // needed if grid.parent is a Frame
        fGrid.CancelEditNode;
        Key := 0;
      end;
    VK_RETURN:
      if CanAdvance then
      begin
        fGrid.EndEditNode;
        Key := 0;
      end;
    VK_TAB:
      begin
        // changing FocusedColumn cancels the edition, so validate it before
        vGrid := fGrid; // EndEditNode may free Self
        if ((Shift = []) or (Shift = [ssShift])) and vGrid.EndEditNode then
        begin
          // next column as displayed, which is not always the next index
          if Shift = [] then
            vColumn := vGrid.Header.Columns.GetNextVisibleColumn(vGrid.FocusedColumn, True)
          else
            vColumn := vGrid.Header.Columns.GetPreviousVisibleColumn(vGrid.FocusedColumn, True);
          if vColumn <> InvalidColumn then
            vGrid.FocusedColumn := vColumn;
        end;
        Key := 0;
      end;
    VK_UP,
    VK_DOWN:
      begin
        // Consider special cases before finishing edit mode.
        CanAdvance := Shift = [];
        if fControl.Internal is TCustomComboBox then
          CanAdvance := CanAdvance and not TCustomComboBox(fControl.Internal).DroppedDown;
        if CanAdvance then
        begin
          // Forward the keypress to the tree. It will asynchronously change the focused node.
          PostMessage(fGrid.Handle, LM_KEYDOWN, Key, 0);
          Key := 0;
        end;
      end;
  end;
end;

procedure TSOStringEditLink.EditExit(Sender: TObject);
begin
  if Assigned(fControl) then
  begin
    if (toAutoAcceptEditChange in fGrid.TreeOptions.StringOptions) then
      fGrid.EndEditNode
    else
      fGrid.CancelEditNode;
  end;
end;

function TSOStringEditLink.NewControl: TSOGridControl;
begin
  result := TSOGridEditControl.Create(fGrid);
  result.SetOnKeyDown(@EditKeyDown);
  result.SetOnExit(@EditExit);
  result.Internal.Visible := False;
  result.Internal.Parent := fGrid;
end;

destructor TSOStringEditLink.Destroy;
begin
  fControl.Free;
  inherited Destroy;
end;

function TSOStringEditLink.BeginEdit: Boolean; stdcall;
begin
  result := True;
  fControl.Internal.Show;
  fControl.Internal.SetFocus;
end;

function TSOStringEditLink.CancelEdit: Boolean; stdcall;
begin
  result := True;
  if Assigned(fControl) then
    fControl.Internal.Hide;
end;

function TSOStringEditLink.EndEdit: Boolean; stdcall;
var
  vKeepAlive: IVTEditLink;
  vCol: TSOGridColumn;
  vDoc: ISuperObject;
  vCur, vNew: Variant;
  vAborted, vReadOnly: Boolean;

  function StillCurrent: Boolean;
  begin
    result := fGrid.EditLink = vKeepAlive;
  end;

begin
  result := True;
  vKeepAlive := Self;
  if not Assigned(fControl) then
    Exit;
  vNew := fControl.GetValue;
  vReadOnly := fControl.IsReadOnly;
  FreeAndNil(fControl);
  try
    if vReadOnly then
      Exit;
    vCol := fGrid.FindColumnByIndex(fColumn);
    vDoc := fGrid.GetNodeSOData(fNode);
    if (vCol = nil) or (vDoc = nil) or (vDoc.AsObject = nil) then
      Exit;
    vCur := UTF8Decode(RowFieldText(vDoc, vCol.PropertyName));
    vAborted := False;
    fGrid.DoEditValidated(vCol, vCur, vNew, vAborted);
    if vAborted or not StillCurrent then
      Exit;
    // nothing changed: keep the original data
    if (VarIsNull(vNew) = VarIsNull(fInitialValue)) and
      (VarToStr(vNew) = VarToStr(fInitialValue)) then
      Exit;
    if VarIsNull(vNew) then
      SetRowField(vDoc, vCol.PropertyName, nil)
    else
      fGrid.Text[fNode, fColumn] := VarToStr(vNew);
  finally
    if StillCurrent then
      fGrid.InvalidateNode(fNode);
    fGrid.SetFocusSafe;
  end;
end;

function TSOStringEditLink.GetBounds: TRect; stdcall;
begin
  if Assigned(fControl) then
    result := fControl.Internal.BoundsRect
  else
    result := Rect(0,0,0,0);
end;

function TSOStringEditLink.PrepareEdit(aTree: TBaseVirtualTree; aNode: PVirtualNode;
  aColumn: TColumnIndex): Boolean; stdcall;
var
  text: string;
begin
  result := True;
  fGrid := aTree as TSOGrid;
  fNode := aNode;
  fColumn := aColumn;
  FreeAndNil(fControl);
  fControl := NewControl;
  fGrid.GetTextInfo(fNode, fColumn, fControl.Internal.Font, FTextBounds, text);
  fControl.SetValue(text);
  fInitialValue := fControl.GetValue;
  fControl.IsReadOnly := not aTree.CanEdit(aNode,aColumn);
end;

procedure TSOStringEditLink.ProcessMessage(var aMessage: TLMessage); stdcall;
begin
  if Assigned(fControl) then
    PostMessage(fControl.Internal.Handle, aMessage.Msg, aMessage.wParam, aMessage.lParam);
end;

procedure TSOStringEditLink.SetBounds(R: TRect); stdcall;
var
  dummy: Integer;
begin
  // Since we don't want to activate grid extensions in the tree (this would
  // influence how the selection is drawn)
  // we have to set the edit's width explicitly to the width of the column.
  fGrid.Header.Columns.GetColumnBounds(fColumn, dummy, R.Right);
  if assigned(fControl) then
    fControl.Internal.BoundsRect := R;
end;

{ TSOGridExportFormatOptionAdapter }

const
  GRID_EXPORT_FORMAT_OPTIONS: array[TSOGridExportFormatOption] of record
    Caption: string;
    Extension: string;
    Filter: string;
  end = (
    (Caption: 'RTF'; Extension: '.rtf'; Filter: 'RTF (*.rtf)|*.rtf'),
    (Caption: 'HTML'; Extension: '.html'; Filter: 'HTML (*.html)|*.html'),
    (Caption: 'Text'; Extension: '.text'; Filter: 'Text (*.txt)|*.txt'),
    (Caption: 'CSV'; Extension: '.csv'; Filter: 'CSV (*.csv)|*.csv'),
    (Caption: 'JSON'; Extension: '.json'; Filter: 'JSON (*.json)|*.json')
  );

function TSOGridExportFormatOptionAdapter.EnumToCaption(
  const aValue: TSOGridExportFormatOption): string;
begin
  result := GRID_EXPORT_FORMAT_OPTIONS[aValue].Caption;
end;

function TSOGridExportFormatOptionAdapter.CaptionToEnum(const aValue: string): TSOGridExportFormatOption;
var
  i: TSOGridExportFormatOption;
begin
  result := low(TSOGridExportFormatOption);
  for i := low(GRID_EXPORT_FORMAT_OPTIONS) to high(GRID_EXPORT_FORMAT_OPTIONS) do
    if GRID_EXPORT_FORMAT_OPTIONS[i].Caption = aValue then
    begin
      result := i;
      exit;
    end;
end;

procedure TSOGridExportFormatOptionAdapter.EnumsToStrings(aDest: TStrings;
  const aCustom: TSOGridExportFormatOptions);
var
  i: TSOGridExportFormatOption;
begin
  for i := low(TSOGridExportFormatOption) to high(TSOGridExportFormatOption) do
    if i in aCustom then
      aDest.Append(EnumToCaption(i));
end;

function TSOGridExportFormatOptionAdapter.ExtensionToEnum(
  const aValue: TFileName): TSOGridExportFormatOption;
var
  i: TSOGridExportFormatOption;
begin
  result := low(TSOGridExportFormatOption);
  for i := low(GRID_EXPORT_FORMAT_OPTIONS) to high(GRID_EXPORT_FORMAT_OPTIONS) do
    if GRID_EXPORT_FORMAT_OPTIONS[i].Extension = aValue then
    begin
      result := i;
      exit;
    end;
end;

function TSOGridExportFormatOptionAdapter.EnumToFilter(
  const aValue: TSOGridExportFormatOption): string;
begin
  result := GRID_EXPORT_FORMAT_OPTIONS[aValue].Filter;
end;

{ TSOGridTextSourceTypeAdapter }

const
  GRID_TEXT_SOURCE_TYPES: array[TVSTTextSourceType] of record
    Caption: string;
  end = (
    (Caption: 'All'),
    (Caption: 'Initialized'),
    (Caption: 'Selected'),
    (Caption: 'CutCopySet'),
    (Caption: 'Visible'),
    (Caption: 'Checked')
  );

function TSOGridTextSourceTypeAdapter.EnumToCaption(
  const aValue: TVSTTextSourceType): string;
begin
  result := GRID_TEXT_SOURCE_TYPES[aValue].Caption;
end;

function TSOGridTextSourceTypeAdapter.CaptionToEnum(const aValue: string): TVSTTextSourceType;
var
  i: TVSTTextSourceType;
begin
  result := low(TVSTTextSourceType);
  for i := low(GRID_TEXT_SOURCE_TYPES) to high(GRID_TEXT_SOURCE_TYPES) do
    if GRID_TEXT_SOURCE_TYPES[i].Caption = aValue then
    begin
      result := i;
      exit;
    end;
end;

procedure TSOGridTextSourceTypeAdapter.EnumsToStrings(aDest: TStrings;
  const aCustom: TSOGridTextSourceTypes);
var
  i: TVSTTextSourceType;
begin
  for i := low(TVSTTextSourceType) to high(TVSTTextSourceType) do
    if i in aCustom then
      aDest.Append(EnumToCaption(i));
end;

{ TWidgetHelper }

procedure TWidgetHelper.SetFocusSafe;
var
  p: TWinControl;
begin
  try
    if Visible and Enabled then
    begin
      p := Parent;
      if p.InheritsFrom(TFrame) then
        p.SetFocusSafe;
      while Assigned(p) and p.Enabled do
      begin
        if p.InheritsFrom(TTabSheet) then
          TPageControl(p.Parent).ActivePage := TTabSheet(p);
        p := p.Parent;
      end;
      SetFocus;
    end;
  except
  end;
end;

end.
