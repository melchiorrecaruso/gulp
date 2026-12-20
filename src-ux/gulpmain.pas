{ Description: Main form unit.

  Copyright (C) 2014-2026 Melchiorre Caruso <melchiorrecaruso@gmail.com>

  This source is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 2 of the License, or (at your option)
  any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  A copy of the GNU General Public License is available on the World Wide Web
  at <http://www.gnu.org/copyleft/gpl.html>. You can also obtain it by writing
  to the Free Software Foundation, Inc., 59 Temple Place - Suite 330, Boston,
  MA 02111-1307, USA.
}

unit GulpMain;

{$mode objfpc} {$H+}

interface

uses
  classes, sysutils, fileutil, dividerbevel, forms, controls, graphics, dialogs,
  comctrls, stdctrls, buttons, extctrls, menus, editbtn, gulplibrary,
  gulplist, gulpcommon;

type
  { tliteitem }

  tliteitem = class
  private
    name    : rawbytestring;
    path    : rawbytestring;
    timeutc : tdatetime;
    attr    : tgulpattributes;
    mode    : tgulppermissions;
    size    : int64;
    version : longint;
    visible : boolean;
  end;

  tliteitemlist = specialize tgenericlist<tliteitem>;

  { tappthread }

  tappthread = class(tthread)
  private
    fmessage: string;
    FWarning: Boolean;
    fprogress: longint;
    FPhase: String;
    FCompleted: Boolean;
    procedure ShowProgressStatus;
    function CancelRequested: Boolean;
    procedure showstatus;
    procedure showitem(p: pointer);
    procedure showmessage(const message: rawbytestring);
    procedure ShowProgress(const Phase: String; Current, Total: Int64);
    procedure ShowWarning(const Message: RawByteString);
  protected
    procedure execute; override;
  public
    constructor create(createsuspended: boolean);
  end;

type
  tfomcomponent = (
    fchomebtn, fcsyncbtn, fcrestbtn, fcfindbtn,
    fcopenpnl, fcrevcbox, fclogmemo, fcopenlview);

  tformcomponents = set of tfomcomponent;

type
  tappcommand = (acwelcome, accreate, acsync, acrestore, accheck, acfix, acpurge, aclist, acview, aclog);

  TConfirmFunction = function(const ATitle, AMessage: String): Boolean;

type
  { Tmainform }

  tmainform = class(tform)
    CancelButton: TButton;
    ProgressLabel: TLabel;
    RestoreSelectionOnly: TCheckBox;
    revisionbox: tcombobox;
    RevisionImage: timage;
    openpath: tcombobox;
    PopupMenu1: TPopupMenu;
    progressbar: tprogressbar;
    restorepath: tdirectoryedit;
    PurgeBtn: tspeedbutton;
    SyncOk: tbitbtn;
    restoreok: tbitbtn;
    buttonspanel: tpanel;
    FindBtn: tspeedbutton;
    restorebevel1: tdividerbevel;
    HomeBtn: tspeedbutton;
    logmemo: tmemo;
    restoremodelabel: tlabel;
    MoreBtn: tspeedbutton;
    restorebevel2: tdividerbevel;
    logpage: tpage;
    restorepanel2: tpanel;
    restorepanel4: tpanel;
    RestoreBtn: tspeedbutton;
    restoremode: tcombobox;
    restorerevision: tcombobox;
    restorerevisionlabel: tlabel;
    CheckBtn: tspeedbutton;
    FixBtn: tspeedbutton;
    SyncBtn: tspeedbutton;
    SyncRoot: tcombobox;
    syncbevel2: tdividerbevel;
    syncbevel3: tdividerbevel;
    SyncRootLabel: tlabel;
    SyncExcludeFile: tspeedbutton;
    SyncListView: tlistview;
    syncpanel1: tpanel;
    syncpanel3: tpanel;
    open2btn: tspeedbutton;
    openup: tspeedbutton;
    SyncExcludeDir: tspeedbutton;
    SyncAddFile: tspeedbutton;
    SyncAddDir: tspeedbutton;
    SyncDelete: tspeedbutton;
    MoreCheckItem: TMenuItem;
    MoreFixItem: TMenuItem;
    MorePurgeItem: TMenuItem;
    MoreLogItem: TMenuItem;
    menuitem13: tmenuitem;
    aboutmenuitem: tmenuitem;
    restorepage: tpage;
    syncpage: tpage;
    MoreMenu: tpopupmenu;
    openpnl1: tpanel;
    openlview: tlistview;
    menuitem4: tmenuitem;
    notebook: tnotebook;
    openfind: tcombobox;
    NewBtn: tspeedbutton;
    welcomenoopenlabel: tlabel;
    welcomeopenlabel: tlabel;
    OpenBtn: tspeedbutton;
    openpage: tpage;
    openpnl2: tpanel;
    openshape1: tshape;
    SyncMode: tcombobox;
    SyncModeLabel: tlabel;
    topshape: tshape;
    welcomepage: tpage;
    mi_open: tmenuitem;
    RestoreSelectedItem: TMenuItem;
    SortMenuItem: TMenuItem;
    SortByNameItem: TMenuItem;
    SortBySizeItem: TMenuItem;
    SortByTimeItem: TMenuItem;
    SortByAttributesItem: TMenuItem;
    SortByModeItem: TMenuItem;
    SortByPathItem: TMenuItem;
    SortSeparatorItem: TMenuItem;
    SortDescendingItem: TMenuItem;
    SaveDialog: tsavedialog;
    bottomshape: tshape;
    Images: timagelist;
    OpenDialog: topendialog;
    welcomepanel1: tpanel;

    procedure AboutMenuItemClick(Sender: TObject);
    procedure BitBtn2Click(Sender: TObject);
    procedure MoreMenuPopup(Sender: TObject);
    procedure MoreCheckItemClick(Sender: TObject);
    procedure MoreFixItemClick(Sender: TObject);
    procedure MorePurgeItemClick(Sender: TObject);
    procedure MoreLogItemClick(Sender: TObject);
    procedure PopupMenu1Popup(Sender: TObject);
    procedure SortMenuItemClick(Sender: TObject);
    procedure SortDescendingItemClick(Sender: TObject);
    procedure RestoreSelectedItemClick(Sender: TObject);
    procedure openfindKeyPress(Sender: TObject; var Key: char);
    procedure openfindChange(Sender: TObject);
    procedure openpathEditingDone(Sender: TObject);
    procedure PositionBitBtnClick(Sender: TObject);
    procedure FindBtnClick(Sender: TObject);
    procedure CancelClick(Sender: TObject);
    procedure OpenListColumnClick(Sender: TObject; Column: TListColumn);
    procedure openlviewData(Sender: TObject; Item: TListItem);
    procedure openlviewDblClick(Sender: TObject);
    procedure mi_openClick(Sender: TObject);
    procedure restoreokClick(Sender: TObject);

    procedure restorepathAcceptDirectory(Sender: TObject; var Value: String);

    procedure FixBtnClick(Sender: TObject);

    procedure NewBtnClick(Sender: TObject);
    procedure OpenBtnClick(Sender: TObject);
    procedure HomeBtnClick(Sender: TObject);
    procedure PathComboBoxCloseUp(Sender: TObject);
    procedure PathComboBoxKeyPress(Sender: TObject; var Key: char);

    procedure revisionboxchange(Sender: TObject);
    procedure CheckBtnClick(Sender: TObject);

    procedure SyncAddDirClick(Sender: TObject);
    procedure SyncDeleteClick(Sender: TObject);
    procedure SyncAddFileClick(Sender: TObject);

    procedure PurgeBtnClick(Sender: TObject);
    procedure RestoreBtnClick(Sender: TObject);
    procedure SyncBtnClick(Sender: TObject);

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);

    procedure SyncExcludeDirClick(Sender: TObject);
    procedure SyncExcludeFileClick(Sender: TObject);
    procedure SyncListViewEdited(Sender: TObject; Item: TListItem; var AValue: string);
    procedure SyncOkClick(Sender: TObject);

    procedure SyncRootChangeBounds(Sender: TObject);

  private
    { private declarations }
    FSavedWorkingDirectory: String;
    FRestoreSelection: TRawByteStringList;
    FRestoreSelectionRevision: Integer;
    FOperationPanel: TPanel;
    FCloseRequested: Boolean;
    FReopenArchive: Boolean;
    FLogReturnCommand: TAppCommand;
    FSyncLog: String;
    FShowSyncLog: Boolean;
    procedure Clear;
    procedure Launch;
    procedure ReopenArchive;
    procedure ShowBrowser;
    procedure ShowLog;
    procedure SetSort(Column: Integer; Descending: Boolean);
    function ArchiveIsOpen: Boolean;
    function ChooseArchive(out FileName: String): Boolean;
    procedure RunMaintenance(Command: TAppCommand; const FileName: String; Reopen: Boolean);
    procedure WorkerTerminated(Sender: TObject);
    procedure Start;
    procedure Stop;

    procedure SyncListViewUpdate;
    procedure UpdateCaption(const aValue: rawbytestring);
    procedure Updatebuttons(value: tformcomponents);
  public
    { public declarations }
  end;

var
  mainform: Tmainform;

  appthread:   tappthread;

  app:         tgulpapplication;
  appcommand:  tappcommand;
  appfilename: rawbytestring;
  applist1:    tliteitemlist;
  applist2:    tliteitemlist;
  appfolders:  trawbytestringlist;
  appfolder:   rawbytestring;
  historypage: longint;
  SortColumn: Integer = 0;
  SortDescending: Boolean = False;
  // Replaceable for automated tests; the default shows a native dialog.
  ConfirmAction: TConfirmFunction = nil;
  WarningCount: Integer = 0;

implementation

{$r gulpmain.lfm}

uses
  gulpabout,
  GulpUXUtils,
  gulpfixes,
  gulpscanner,
  inifiles;

{ compare items routine }

function compare(item1, item2: tliteitem): longint;
begin
  if ((gadirectory in item1.attr) = (gadirectory in item2.attr)) then
    result := ansicomparefilename(item1.path + item1.name, item2.path + item2.name)
  else
    if (gadirectory in item1.attr) then
      result := -1
    else
      result :=  1;
end;

function CompareVisible(Item1, Item2: TLiteItem): LongInt;
begin
  if (gaDirectory in Item1.attr) <> (gaDirectory in Item2.attr) then
    Exit(Compare(Item1, Item2));
  Result := 0;
  case SortColumn of
    1: if Item1.size < Item2.size then Result := -1
       else if Item1.size > Item2.size then Result := 1;
    2: if Item1.timeutc < Item2.timeutc then Result := -1
       else if Item1.timeutc > Item2.timeutc then Result := 1;
    3: Result := CompareStr(attr2str(l2sattr(Item1.attr)), attr2str(l2sattr(Item2.attr)));
    4: if l2smode(Item1.mode) < l2smode(Item2.mode) then Result := -1
       else if l2smode(Item1.mode) > l2smode(Item2.mode) then Result := 1;
    5: Result := AnsiCompareFileName(Item1.path, Item2.path);
  end;
  if Result = 0 then Result := Compare(Item1, Item2);
  if SortDescending then Result := -Result;
end;

{ tappthread }

constructor TAppThread.Create(CreateSuspended: boolean);
begin
  inherited Create(CreateSuspended);
  FreeOnTerminate := True;
end;

procedure tappthread.showitem(p: pointer);
var
  item: tliteitem;
begin
  if Terminated then raise EGulpCancelled.Create('Operation cancelled.');
  item := tliteitem.create;
  with tgulpitem(p^) do
  begin
    item.name    := extractfilename(name);
    item.path    := extractfilepath(name);
    item.timeutc := gulpfixes.universaltime2local(mtime);
    item.attr    := attr;
    item.mode    := mode;
    item.size    := size;
    item.version := version;
    item.visible := false;
  end;
  applist1.add(item);
end;

procedure tappthread.showmessage(const message: rawbytestring);
begin
  fmessage := message;
  FWarning := False;
  synchronize(@showstatus);
end;

procedure TAppThread.ShowWarning(const Message: RawByteString);
begin
  FMessage := 'Warning: ' + Message;
  FWarning := True;
  Synchronize(@ShowStatus);
end;

function TAppThread.CancelRequested: Boolean;
begin
  Result := Terminated;
end;

procedure TAppThread.ShowProgress(const Phase: String; Current, Total: Int64);
var
  Percent: Integer;
begin
  if Total > 0 then Percent := Round(Current / Total * 100) else Percent := 0;
  if (Phase = FPhase) and (Percent = FProgress) then Exit;
  FPhase := Phase;
  FProgress := Percent;
  Synchronize(@ShowProgressStatus);
end;

procedure TAppThread.ShowProgressStatus;
begin
  MainForm.ProgressBar.Style := pbstNormal;
  MainForm.ProgressBar.Position := FProgress;
  MainForm.ProgressLabel.Caption := FPhase + ': ' + IntToStr(FProgress) + '%';
end;

procedure tappthread.showstatus;
begin
  if FWarning then Inc(WarningCount);
  mainform.logmemo.lines.add(fmessage);
end;

procedure tappthread.execute;
begin
  App.OnCancel := @CancelRequested;
  App.OnProgress := @ShowProgress;
  App.OnShowWarning := @ShowWarning;
  App.OnShowItem     := @showitem;
  App.OnShowMessage1 := @showmessage;
  App.OnShowMessage2 := @showmessage;

  if Terminated then raise EGulpCancelled.Create('Operation cancelled.');
  case appcommand of
    acwelcome: ;
    acsync   : App.sync   (AppFileName);
    acrestore: App.restore(AppFileName);
    accheck  : App.check  (AppFileName);
    acfix    : App.fix    (AppFileName);
    acpurge  : App.purge  (AppFileName);
    aclist   : App.list   (AppFileName);
    acview   : App.view   (AppFileName);
  end;
  FCompleted := True;
end;

{ Tmainform }

procedure tmainform.formcreate(sender: tobject);
var
  ini: tinifile;
begin
  // load settings
  ini              := tinifile.create(getappconfigfile(false));
  self.top         :=              ini.readinteger('mainform', 'top',        200);
  self.height      :=              ini.readinteger('mainform', 'height',     400);
  self.left        :=              ini.readinteger('mainform', 'left',       400);
  self.width       :=              ini.readinteger('mainform', 'width',      600);
  self.windowstate := twindowstate(ini.readinteger('mainform', 'windowstate', 0));

  openlview.columns[0].width := ini.readinteger('listview', 'columns[0].width', 100);
  openlview.columns[1].width := ini.readinteger('listview', 'columns[1].width', 100);
  openlview.columns[2].width := ini.readinteger('listview', 'columns[2].width', 100);
  openlview.columns[3].width := ini.readinteger('listview', 'columns[3].width', 100);
  openlview.columns[4].width := ini.readinteger('listview', 'columns[4].width', 100);
  openlview.columns[5].width := ini.readinteger('listview', 'columns[5].width', 100);

  SaveDialog .initialdir := ini.readstring('savedialog', 'initialdir', '');
  OpenDialog .initialdir := ini.readstring('opendialog',  'initialdir', '');
  restorepath.rootdir    := ini.readstring('restorepath', 'rootdir',    '');

  ini.destroy;
  // gulp application core
  app               := tgulpapplication.create;
  app.pipe          := tmemorystream.create;
  applist1          := tliteitemlist.create(@compare);
  applist2          := tliteitemlist.create(@CompareVisible);
  FRestoreSelection := TRawByteStringList.Create;
  appfolders        := trawbytestringlist.create;

  FOperationPanel := TPanel.Create(Self);
  FOperationPanel.Parent := Self;
  FOperationPanel.Align := alBottom;
  FOperationPanel.BevelOuter := bvNone;
  FOperationPanel.Height := 0;
  FOperationPanel.Visible := False;
  Notebook.AnchorSideBottom.Control := FOperationPanel;
  Notebook.AnchorSideBottom.Side := asrTop;
  ProgressBar.AnchorSideLeft.Control := nil;
  ProgressBar.AnchorSideRight.Control := nil;
  ProgressBar.AnchorSideBottom.Control := nil;
  ProgressBar.Parent := FOperationPanel;
  ProgressBar.Align := alBottom;
  ProgressBar.Enabled := True;
  CancelButton := TButton.Create(Self);
  CancelButton.Parent := FOperationPanel;
  CancelButton.Align := alRight;
  CancelButton.Width := 150;
  CancelButton.Caption := 'Cancel operation';
  CancelButton.OnClick := @CancelClick;
  CancelButton.Visible := False;
  ProgressLabel := TLabel.Create(Self);
  ProgressLabel.Parent := FOperationPanel;
  ProgressLabel.Align := alClient;
  ProgressLabel.WordWrap := True;
  ProgressLabel.Visible := False;
  RestoreSelectionOnly := TCheckBox.Create(Self);
  RestoreSelectionOnly.Parent := RestorePage;
  RestoreSelectionOnly.AnchorSideTop.Control := RestorePanel4;
  RestoreSelectionOnly.AnchorSideTop.Side := asrBottom;
  RestoreSelectionOnly.BorderSpacing.Top := 12;
  RestoreSelectionOnly.Left := 12;
  RestoreSelectionOnly.AutoSize := True;
  RestoreSelectionOnly.Caption := 'Restore selected items only';

  // form style
  {$IFDEF LINUX}
  font.name         := 'Droid Sans';
  logmemo.font.name := 'Droid Sans Mono';
  {$ELSE}
  {$IFDEF MSWINDOWS}
  font.name         := 'Default';
  logmemo.font.name := 'Courier New';
  logmemo.font.size := 10;
  {$ELSE}
  font.name := 'Default';
  logmemo.font.name := 'Monospace';
  {$ENDIF}
  {$ENDIF}

  welcomenoopenlabel.font.size  := 20;
  welcomenoopenlabel.font.style := [fsbold];
  welcomeopenlabel.font.size    := 12;
  welcomeopenlabel.font.style   := [];

  openpnl2.autosize := true;
  openpnl1.autosize := false;
  openpnl1.height   := 1;

  homebtnclick(sender);
  updatebuttons([]);
end;

procedure tmainform.formdestroy(sender: tobject);
var
  ini: tinifile;
begin
  clear;
  // save settings
  ini := tinifile.create(getappconfigfile(false));
  if self.windowstate = wsnormal then
  begin
    ini.writeinteger('mainform', 'top',    self.top);
    ini.writeinteger('mainform', 'height', self.height);
    ini.writeinteger('mainform', 'left',   self.left);
    ini.writeinteger('mainform', 'width',  self.width);
  end;
  ini.writeinteger  ('mainform', 'windowstate', longint(self.windowstate));

  ini.writeinteger('listview', 'columns[0].width', openlview.columns[0].width);
  ini.writeinteger('listview', 'columns[1].width', openlview.columns[1].width);
  ini.writeinteger('listview', 'columns[2].width', openlview.columns[2].width);
  ini.writeinteger('listview', 'columns[3].width', openlview.columns[3].width);
  ini.writeinteger('listview', 'columns[4].width', openlview.columns[4].width);
  ini.writeinteger('listview', 'columns[5].width', openlview.columns[5].width);

  ini.writestring('savedialog',  'initialdir', SaveDialog .initialdir);
  ini.writestring('opendialog',  'initialdir', OpenDialog .initialdir);
  ini.writestring('restorepath', 'rootdir',    restorepath.rootdir);

  ini.destroy;
  // destroy
  FRestoreSelection.Free;
  appfolders.destroy;
  applist1.destroy;
  applist2.destroy;
  app.pipe.destroy;
  app.pipe := nil;
  app.destroy;
end;

procedure tmainform.clear;
begin
  AppList2.Clear;
  while AppList1.Count > 0 do
  begin
    applist1[0].destroy;
    applist1.delete(0);
  end;
  logmemo.clear;
  openpath.clear;
  openlview.clear;
end;

function DefaultConfirm(const ATitle, AMessage: String): Boolean;
begin
  Result := MessageDlg(ATitle, AMessage, mtWarning, [mbYes, mbNo], 0, mbNo) = mrYes;
end;

function Confirm(const ATitle, AMessage: String): Boolean;
begin
  if Assigned(ConfirmAction) then
    Result := ConfirmAction(ATitle, AMessage)
  else
    Result := DefaultConfirm(ATitle, AMessage);
end;

procedure TMainForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // Cancellation is cooperative: wait for the worker's cleanup before closing.
  CanClose := not Assigned(AppThread);
  if CanClose or FCloseRequested then Exit;
  if Confirm('Operation in progress',
    'An archive operation is running. Cancel it and close Gulp UX when it stops?') then
  begin
    FCloseRequested := True;
    CancelClick(Sender);
  end;
end;

procedure TMainForm.Launch;
begin
  if Assigned(AppThread) then Exit;
  WarningCount := 0;
  AppThread := TAppThread.Create(True);
  AppThread.OnTerminate := @WorkerTerminated;
  Start;
  AppThread.Start;
end;

procedure TMainForm.WorkerTerminated(Sender: TObject);
var
  Worker: TAppThread;
  Failed: Boolean;
begin
  // OnTerminate runs on the main thread, including after an unhandled exception.
  Worker := TAppThread(Sender);
  AppThread := nil;
  App.OnShowItem := nil;
  App.OnShowMessage1 := nil;
  App.OnShowMessage2 := nil;
  App.OnShowWarning := nil;
  App.OnCancel := nil;
  App.OnProgress := nil;
  CancelButton.Visible := False;
  ProgressLabel.Visible := False;
  FOperationPanel.Visible := False;
  FOperationPanel.Height := 0;
  if FSavedWorkingDirectory <> '' then
  begin
    if not SetCurrentDir(FSavedWorkingDirectory) then
      LogMemo.Lines.Add('Warning: cannot return to directory ' + FSavedWorkingDirectory);
    FSavedWorkingDirectory := '';
  end;

  if FCloseRequested then
  begin
    // The user asked to close the window: do not chain further operations.
    ProgressBar.Visible := False;
    Close;
    Exit;
  end;

  Failed := Assigned(Worker.FatalException) or
    (Worker.CancelRequested and not Worker.FCompleted);
  if not Failed then
  begin
    Stop;
    Exit;
  end;

  if (Worker.FatalException is EGulpCancelled) or
     not Assigned(Worker.FatalException) then
  begin
    LogMemo.Lines.Add('Operation cancelled.');
    if AppCommand = acRestore then
      LogMemo.Lines.Add('Files already restored or deleted are not rolled back.');
  end
  else if Worker.FatalException is Exception then
    LogMemo.Lines.Add('Error: ' + Exception(Worker.FatalException).Message)
  else
    LogMemo.Lines.Add('Error: archive operation failed.');
  if FSyncLog <> '' then
  begin
    // The listing that follows a sync failed: keep the sync messages too.
    LogMemo.Text := FSyncLog + LogMemo.Text;
    FSyncLog := '';
  end;
  // Do not run success actions (such as reloading after a failed sync).
  // Previews and restores leave the loaded listing intact, so Home can
  // return to the browser; maintenance on the open archive reopens it.
  if not ((AppCommand in [acView, acRestore]) or
          ((AppCommand in [acCheck, acFix, acPurge]) and FReopenArchive)) then
  begin
    AppCommand := acWelcome;
    FReopenArchive := False;
  end;
  Notebook.PageIndex := 4;
  ProgressBar.Style := pbstNormal;
  ProgressBar.Visible := False;
  UpdateButtons([fcHomeBtn, fcLogMemo]);
end;

procedure TMainForm.CancelClick(Sender: TObject);
begin
  if Assigned(AppThread) then
  begin
    AppThread.Terminate;
    CancelButton.Enabled := False;
    ProgressLabel.Caption := 'Cancellation requested; waiting for a safe checkpoint...';
  end;
end;

procedure TMainForm.SetSort(Column: Integer; Descending: Boolean);
begin
  if Assigned(AppThread) then Exit;
  SortColumn := Column;
  SortDescending := Descending;
  OpenPathEditingDone(nil);
end;

procedure TMainForm.OpenListColumnClick(Sender: TObject; Column: TListColumn);
begin
  if SortColumn = Column.Index then
    SetSort(SortColumn, not SortDescending)
  else
    SetSort(Column.Index, False);
end;

procedure tmainform.start;
begin
  FOperationPanel.Height := 64;
  FOperationPanel.Visible := True;
  CancelButton.Enabled := True;
  CancelButton.Visible := True;
  ProgressLabel.Caption := 'Reading archive / preparing operation...';
  ProgressLabel.Visible := True;
  updatebuttons([]);
  progressbar.style   := pbstmarquee;
  progressbar.visible := true;

  if appcommand = aclist then
    notebook.pageindex := 1
  else if appcommand <> acwelcome then
    notebook.pageindex := 4;
end;

procedure tmainform.Stop;
var
  i: longint;
  v: longint;
begin
  if AppCommand = acSync then
  begin
    // The listing below reuses the log memo: keep the sync messages.
    FSyncLog := LogMemo.Text;
    FShowSyncLog := WarningCount > 0;
    Clear;
    App.Reset;
    AppCommand := acList;
    App.UntilVersion := $ffffffff;
    Launch;
    Exit;
  end;

  progressbar.style   := pbstnormal;
  progressbar.visible := false;

  case appcommand of
    aclist:
      begin
        if app.untilversion = $ffffffff then
        begin
          appfolder := '';
          v := app.lastversion;
          revisionbox.items.clear;
          for i := 0 to v - 1 do
            revisionbox.items.add(' Revision ' + inttostr(i + 1));
          revisionbox.itemindex := revisionbox.items.count - 1;
        end;

        appfolders.clear;
        for i := 0 to applist1.count - 1 do
          appfolders.add(applist1[i].path);

        openpath.clear;
        for i := 0 to appfolders.count - 1 do
          openpath.additem(appfolders[i], nil);

        if appfolders.find(appfolder) = -1 then
        begin
          if appfolders.count > 0 then
            appfolder := appfolders[0]
          else
            appfolder := '';
        end;
        openpath.text := appfolder;
        openpath.editingdone;
        ShowBrowser;

        if FSyncLog <> '' then
        begin
          LogMemo.Text := FSyncLog;
          FSyncLog := '';
          // Warnings (such as unreadable files) must not go unnoticed.
          if FShowSyncLog then ShowLog;
        end;
      end;
    acview:
      begin
        app.pipe.seek(0, sobeginning);
        if IsTextPreview(app.pipe) then
          logmemo.lines.loadfromstream(app.pipe)
        else
          logmemo.Text := 'Binary data cannot be previewed as text. Restore the file to open it.';
        updatecaption('Gulp UX shows - ' + app.include[0]);
        updatebuttons([fchomebtn, fclogmemo]);
      end;
    accheck, acrestore, acfix, acpurge:
      updatebuttons([fchomebtn, fclogmemo]);
  end;
  FShowSyncLog := False;
end;

procedure TMainForm.ShowBrowser;
begin
  AppCommand := acList;
  Notebook.PageIndex := 1;
  UpdateCaption('Gulp UX shows - ' + AppFileName);
  UpdateButtons([fchomebtn, fcsyncbtn, fcrestbtn, fcfindbtn,
                 fcrevcbox, fcopenpnl, fclogmemo, fcopenlview]);
end;

procedure TMainForm.ShowLog;
begin
  if Assigned(AppThread) or (AppCommand = acLog) then Exit;
  FLogReturnCommand := AppCommand;
  AppCommand := acLog;
  Notebook.PageIndex := 4;
  UpdateButtons([fcHomeBtn, fcLogMemo]);
end;

procedure TMainForm.ReopenArchive;
begin
  FReopenArchive := False;
  Clear;
  App.Reset;
  AppCommand := acList;
  App.UntilVersion := $ffffffff;
  Launch;
end;

function TMainForm.ArchiveIsOpen: Boolean;
var
  Command: TAppCommand;
begin
  Command := AppCommand;
  if Command = acLog then Command := FLogReturnCommand;
  Result := not Assigned(AppThread) and (AppFileName <> '') and
    (Command in [acList, acView, acRestore, acSync]);
end;

function TMainForm.ChooseArchive(out FileName: String): Boolean;
begin
  FileName := '';
  OpenDialog.Filter := 'Gulp Files (*.gulp)|*.gulp';
  Result := OpenDialog.Execute;
  if Result then
  begin
    OpenDialog.InitialDir := ExtractFileDir(OpenDialog.FileName);
    FileName := OpenDialog.FileName;
  end;
end;

procedure TMainForm.RunMaintenance(Command: TAppCommand; const FileName: String;
  Reopen: Boolean);
begin
  if Assigned(AppThread) then Exit;
  case Command of
    acFix:
      if not Confirm('Repair archive',
        'Repair truncates incomplete or damaged data at the end of ' + FileName +
        '. Keep a backup copy of valuable archives. Continue?') then Exit;
    acPurge:
      if not Confirm('Purge archive history',
        'Purging keeps only the latest snapshot of ' + FileName +
        ' and permanently discards all earlier revisions. Continue?') then Exit;
  end;
  case Command of
    acCheck: Caption := 'Checking ' + FileName;
    acFix:   Caption := 'Fixing ' + FileName;
    acPurge: Caption := 'Purging ' + FileName;
  end;
  Clear;
  App.Reset;
  AppCommand := Command;
  AppFileName := ExpandFileName(FileName);
  FReopenArchive := Reopen;
  Launch;
end;

procedure TMainForm.UpdateCaption(const aValue: rawbytestring);
begin
  Caption := aValue;
end;

procedure Tmainform.updatebuttons(value: tformcomponents);
begin
  HomeBtn .enabled := fchomebtn in value;
  SyncBtn .enabled := fcsyncbtn in value;
  RestoreBtn.enabled := fcrestbtn in value;
  FindBtn .enabled := fcfindbtn in value;
  openpnl1.enabled := fcopenpnl in value;
  openpnl2.enabled := fcopenpnl in value;
  revisionbox.enabled := fcrevcbox in value;
  // The More menu starts archive operations: never while a worker is active.
  MoreBtn.Enabled := not Assigned(AppThread);

  logmemo .enabled  := true;
  logmemo .readonly := true;

  openlview.enabled           := fcopenlview in value;
  openlview.showcolumnheaders := fcopenlview in value;
end;

procedure tmainform.openlviewdata(sender: tobject; item: tlistitem);
var
  t: tliteitem;
begin
  item.SubItems.Clear;
  t := applist2[item.index];
  if t.visible = true then
  begin;
    item.caption := t.name;
    if gadirectory in t.attr then
    begin
      item.imageindex := 3;
      item.subitems.add('-');
    end else
    begin
      item.imageindex := 5;
      item.subitems.add(size2str(t.size));
    end;
    item.subitems.add(time2str(t.timeutc));
    item.subitems.add(attr2str(l2sattr(t.attr)));
    item.subitems.add(mode2str(l2smode(t.mode)));
    item.subitems.add(t.path);
  end;
end;

procedure tmainform.openlviewdblclick(sender: tobject);
begin
  mi_openclick(sender);
end;

procedure tmainform.mi_openclick(sender: tobject);
var
  t: tliteitem;
begin
  if Assigned(AppThread) then Exit;
  if openlview.selcount = 1 then
  begin
    t := applist2[openlview.selected.index];
    if gadirectory in t.attr then
    begin
      openpath.text := t.path + includetrailingpathdelimiter(t.name);
      openpath.editingdone;
    end else
    begin
      app.reset;
      appcommand   := acview;
      app.ViewLimit := 4 * 1024 * 1024;
      app.nodelete := true;
      app.include.add(t.path + t.name);
      app.untilversion := revisionbox.itemindex + 1;
      Launch;
    end;
  end;
end;

procedure tmainform.restoreokclick(Sender: TObject);
var
  Destination: String;
  I: Integer;
begin
  if Assigned(AppThread) then Exit;
  if RestoreSelectionOnly.Checked and (FRestoreSelection.Count = 0) then
  begin
    ShowMessage('Select at least one item in the archive browser first.');
    Exit;
  end;
  if (RestoreRevision.ItemIndex < 0) or
     (RestoreMode.ItemIndex < 0) or (RestoreMode.ItemIndex > 1) then
  begin
    ShowMessage('Select a revision and a restore mode.');
    Exit;
  end;
  if (RestorePath.Text = '') or not DirectoryExists(RestorePath.Text) then
  begin
    ShowMessage('Select an existing destination directory.');
    Exit;
  end;
  Destination := ExpandFileName(RestorePath.Text);
  if RestoreMode.ItemIndex = 0 then
    if not Confirm('Restore archive',
      'This mode can delete files not present in the selected revision from ' +
      Destination + '. Continue?') then
      Exit;

  AppFileName := ExpandFileName(AppFileName);
  FSavedWorkingDirectory := GetCurrentDir;
  if not SetCurrentDir(Destination) then
  begin
    FSavedWorkingDirectory := '';
    ShowMessage('Cannot access destination directory: ' + Destination);
    Exit;
  end;
  LogMemo.Clear;
  App.Reset;
  App.NoDelete := RestoreMode.ItemIndex = 1;
  if RestoreSelectionOnly.Checked then
  begin
    for I := 0 to FRestoreSelection.Count - 1 do
      App.RestoreSelection.Add(FRestoreSelection[I]);
    if RestoreRevision.ItemIndex <> FRestoreSelectionRevision then
      LogMemo.Lines.Add(Format('Note: items were selected in revision %d; ' +
        'those missing from revision %d are skipped.',
        [FRestoreSelectionRevision + 1, RestoreRevision.ItemIndex + 1]));
  end;
  App.UntilVersion := RestoreRevision.ItemIndex + 1;
  AppCommand := acRestore;
  Launch;
end;

// filter panel routines

procedure tmainform.aboutmenuitemclick(sender: tobject);
begin
  aboutform := taboutform.create(nil);
  aboutform.showmodal;
  freeandnil(aboutform);
end;

procedure tmainform.bitbtn2click(sender: tobject);
var
  P: TPoint;
begin
  P := MoreBtn.ClientToScreen(Point(0, MoreBtn.Height));
  MoreMenu.PopUp(P.X, P.Y);
end;

procedure TMainForm.MoreMenuPopup(Sender: TObject);
var
  Idle, Open: Boolean;
begin
  Idle := not Assigned(AppThread);
  Open := ArchiveIsOpen;
  MoreCheckItem.Enabled := Idle;
  MoreFixItem.Enabled := Idle;
  MorePurgeItem.Enabled := Idle;
  MoreLogItem.Enabled := Idle and (AppCommand <> acLog);
  if Open then
  begin
    MoreCheckItem.Caption := 'Check this archive';
    MoreFixItem.Caption := 'Repair this archive...';
    MorePurgeItem.Caption := 'Purge history of this archive...';
  end else
  begin
    MoreCheckItem.Caption := 'Check archive...';
    MoreFixItem.Caption := 'Repair archive...';
    MorePurgeItem.Caption := 'Purge archive history...';
  end;
end;

procedure TMainForm.MoreCheckItemClick(Sender: TObject);
var
  FileName: String;
begin
  if Assigned(AppThread) then Exit;
  if ArchiveIsOpen then
    RunMaintenance(acCheck, AppFileName, True)
  else if ChooseArchive(FileName) then
    RunMaintenance(acCheck, FileName, False);
end;

procedure TMainForm.MoreFixItemClick(Sender: TObject);
var
  FileName: String;
begin
  if Assigned(AppThread) then Exit;
  if ArchiveIsOpen then
    RunMaintenance(acFix, AppFileName, True)
  else if ChooseArchive(FileName) then
    RunMaintenance(acFix, FileName, False);
end;

procedure TMainForm.MorePurgeItemClick(Sender: TObject);
var
  FileName: String;
begin
  if Assigned(AppThread) then Exit;
  if ArchiveIsOpen then
    RunMaintenance(acPurge, AppFileName, True)
  else if ChooseArchive(FileName) then
    RunMaintenance(acPurge, FileName, False);
end;

procedure TMainForm.MoreLogItemClick(Sender: TObject);
begin
  ShowLog;
end;

procedure TMainForm.PopupMenu1Popup(Sender: TObject);
var
  I: Integer;
begin
  mi_open.Enabled := OpenLView.Enabled and (OpenLView.SelCount = 1);
  RestoreSelectedItem.Enabled := RestoreBtn.Enabled and (OpenLView.SelCount > 0);
  SortMenuItem.Enabled := OpenLView.Enabled;
  for I := 0 to SortMenuItem.Count - 1 do
    if SortMenuItem.Items[I].RadioItem then
      SortMenuItem.Items[I].Checked := SortMenuItem.Items[I].Tag = SortColumn;
  SortDescendingItem.Checked := SortDescending;
end;

procedure TMainForm.SortMenuItemClick(Sender: TObject);
begin
  SetSort(TMenuItem(Sender).Tag, SortDescending);
end;

procedure TMainForm.SortDescendingItemClick(Sender: TObject);
begin
  SetSort(SortColumn, not SortDescending);
end;

procedure TMainForm.RestoreSelectedItemClick(Sender: TObject);
begin
  if Assigned(AppThread) or not RestoreBtn.Enabled then Exit;
  RestoreBtnClick(Sender);
  RestoreSelectionOnly.Checked := RestoreSelectionOnly.Enabled;
end;

procedure TMainForm.openfindChange(Sender: TObject);
begin
  if not Assigned(AppThread) and (Notebook.PageIndex = 1) then
    openpathEditingDone(Sender);
end;

procedure tmainform.openfindkeypress(sender: tobject; var key: char);
begin
  if key = #13 then
  begin
    openfindChange(Sender);
    key := #0;
  end;
end;

procedure tmainform.openpatheditingdone(sender: tobject);
var
  i: longint;
  t: tliteitem;
begin
  appfolder := openpath.text;
  openlview.items.beginupdate;
  openlview.items.clear;
  applist2.clear;
  for i := 0 to applist1.count - 1 do
  begin
    t := applist1[i];
    if filenamematch(t.path, appfolder) = true then
    begin
      if openfind.text <> '' then
        t.visible := filenamematch(t.name, openfind.text)
      else
        t.visible := true;
    end else
      t.visible := false;

    if t.visible = true then
      applist2.add(t);
  end;
  openlview.items.count := applist2.count;
  openlview.items.endupdate;
end;

procedure tmainform.positionbitbtnclick(sender: tobject);
begin
  openpath.text := extractfilepath(excludetrailingpathdelimiter(openpath.text));
  openpath.editingdone;
end;

procedure Tmainform.pathcomboboxkeypress(sender: tobject; var key: char);
begin
  if key = #13 then
    openpath.editingdone;
end;

procedure Tmainform.pathcomboboxcloseup(sender: tobject);
begin
  openpath.editingdone;
end;

// buttons panel routines

procedure tmainform.SyncBtnClick(sender: tobject);
begin
  if sender = NewBtn  then appcommand := accreate;
  if sender = SyncBtn then appcommand := acsync;

  SyncMode.itemindex := 1;
  SyncListView.clear;
  SyncRoot.clear;
  updatebuttons([fchomebtn]);
  notebook.pageindex := 2;
end;

procedure tmainform.RestoreBtnClick(sender: tobject);
var
  i: longint;
begin
  if Assigned(AppThread) then Exit;
  FRestoreSelection.Clear;
  // Stop as soon as every selected entry of the virtual list has been found.
  if OpenLView.SelCount > 0 then
    for I := 0 to OpenLView.Items.Count - 1 do
    begin
      if OpenLView.Items[I].Selected then
        FRestoreSelection.Add(AppList2[I].path + AppList2[I].name);
      if FRestoreSelection.Count >= OpenLView.SelCount then Break;
    end;
  FRestoreSelectionRevision := RevisionBox.ItemIndex;
  RestoreSelectionOnly.Checked := False;
  RestoreSelectionOnly.Enabled := FRestoreSelection.Count > 0;
  RestoreSelectionOnly.Caption := 'Restore selected items only (' +
    IntToStr(FRestoreSelection.Count) + ')';
  appcommand := acrestore;
  restorepath.text := '';
  restoremode.itemindex := 1;
  restorerevision.clear;
  for i := 0 to revisionbox.items.count - 1 do
    restorerevision.additem(revisionbox.items[i], nil);

  restorerevision.itemindex := revisionbox.itemindex;
  updatebuttons([fchomebtn]);
  notebook.pageindex := 3;
end;

procedure tmainform.FindBtnClick(sender: tobject);
begin
  if openpnl1.height < 10 then
  begin
    FindBtn.flat        := true;
    openpnl1.autosize := true;
    openpnl2.autosize := false;
    openpnl2.height   := 1;
  end else
  begin
    FindBtn.flat        := false;
    openpnl2.autosize := true;
    openpnl1.autosize := false;
    openpnl1.height   := 1;
  end;
end;

procedure tmainform.revisionboxchange(sender: tobject);
begin
  if Assigned(AppThread) then Exit;
  clear;
  app.reset;
  appcommand := aclist;
  app.untilversion := revisionbox.itemindex + 1;
  Launch;
end;

// welcome panel routines

procedure tmainform.NewBtnClick(sender: tobject);
begin
  SaveDialog.filter := 'Gulp Files (*.gulp)|*.gulp';
  if SaveDialog.Execute then
  begin
    SaveDialog.initialdir := extractfiledir(SaveDialog.filename);
    caption := 'Creating ' + SaveDialog.filename;
    begin
      clear;
      app.reset;
      appfilename := SaveDialog.filename;
      syncbtnclick(sender);
    end;
  end;
end;

procedure tmainform.OpenBtnClick(sender: tobject);
begin
  OpenDialog.filter := 'Gulp Files (*.gulp)|*.gulp';
  if OpenDialog.Execute then
  begin
    OpenDialog.initialdir := extractfiledir(OpenDialog.filename);
    caption := 'Opening ' + OpenDialog.filename;
    begin
      clear;
      app.reset;
      appcommand := aclist;
      appfilename := OpenDialog.filename;
      app.untilversion := $ffffffff;
      Launch;
    end;
  end;
end;

procedure tmainform.CheckBtnClick(sender: tobject);
var
  FileName: String;
begin
  if ChooseArchive(FileName) then
    RunMaintenance(acCheck, FileName, False);
end;

procedure tmainform.FixBtnClick(sender: tobject);
var
  FileName: String;
begin
  if ChooseArchive(FileName) then
    RunMaintenance(acFix, FileName, False);
end;

procedure tmainform.PurgeBtnClick(sender: tobject);
var
  FileName: String;
begin
  if ChooseArchive(FileName) then
    RunMaintenance(acPurge, FileName, False);
end;

// Sync Panel Routines

procedure TMainForm.SyncAddDirClick(Sender: TObject);
var
  DirName: string;
  Item: TListItem;
begin
  if SelectDirectory('Select directory', GetCurrentDir, DirName) then
  begin
    Item := SyncListView.Items.Add;
    Item.Caption := (DirName);
    Item.SubItems.Add(DirName);
    Item.ImageIndex := 0;
    SyncListViewUpdate;
    SyncRootChangeBounds(Sender);
  end;
end;

procedure TMainForm.SyncExcludeDirClick(Sender: TObject);
var
  DirName: string;
  Item: TListItem;
begin
  if SelectDirectory('Select directory', GetCurrentDir, DirName) then
  begin
    Item := SyncListView.Items.Add;
    Item.Caption := (DirName);
    Item.SubItems.Add(DirName);
    Item.ImageIndex := 1;
    SyncListViewUpdate;
    SyncRootChangeBounds(Sender);
  end;
end;

procedure TMainForm.SyncAddFileClick(Sender: TObject);
var
  Item: TListItem;
begin
  OpenDialog.Filter := 'All files (*)|*';
  OpenDialog.FilterIndex := 1;
  if OpenDialog.Execute then
  begin
    Item := SyncListView.Items.Add;
    Item.Caption:= OpenDialog.FileName;
    Item.SubItems.Add(OpenDialog.FileName);
    Item.ImageIndex := 0;
    SyncListViewUpdate;
    SyncRootChangeBounds(Sender);
  end;
end;

procedure TMainForm.SyncExcludeFileClick(Sender: TObject);
var
  Item: TListItem;
begin
  OpenDialog.Filter := 'All files (*)|*';
  OpenDialog.FilterIndex := 1;
  if OpenDialog.Execute then
  begin
    Item := SyncListView.Items.Add;
    Item.Caption:= OpenDialog.FileName;
    Item.SubItems.Add(OpenDialog.FileName);
    Item.ImageIndex := 1;
    SyncListViewUpdate;
    SyncRootChangeBounds(Sender);
  end;
end;

procedure TMainForm.SyncListViewEdited(Sender: TObject; Item: TListItem; var aValue: String);
var
  AbsolutePath, RelativePath: String;
begin
  if not NormalizeSyncInput(SyncRoot.Text, aValue, AbsolutePath, RelativePath) then
  begin
    aValue := Item.Caption;
    ShowMessage('Enter a path inside the selected root. Wildcards are allowed only in the last component.');
    Exit;
  end;
  Item.SubItems[0] := AbsolutePath;
  aValue := RelativePath;
end;

procedure TMainForm.SyncDeleteClick(Sender: TObject);
var
  I: LongInt;
begin
  for I := SyncListView.Items.Count - 1 downto 0 do
    if SyncListView.Items[I].Selected then
      SyncListView.Items.Delete(I);
  SyncListViewUpdate;
  SyncRootChangeBounds(Sender);
end;

procedure TMainForm.SyncOkClick(Sender: TObject);
var
  I: LongInt;
  HasInclude: Boolean;
  AbsolutePath, RelativePath: String;
begin
  if Assigned(AppThread) then Exit;
  HasInclude := False;
  for I := 0 to SyncListView.Items.Count - 1 do
    if SyncListView.Items[I].ImageIndex = 0 then
    begin
      HasInclude := True;
      Break;
    end;
  if not HasInclude then
  begin
    ShowMessage('Add at least one file or directory to synchronize.');
    Exit;
  end;
  if (SyncRoot.Text = '') or not DirectoryExists(SyncRoot.Text) then
  begin
    ShowMessage('Select an existing synchronization root directory.');
    Exit;
  end;
  for I := 0 to SyncListView.Items.Count - 1 do
  begin
    if not NormalizeSyncInput(SyncRoot.Text, SyncListView.Items[I].SubItems[0],
      AbsolutePath, RelativePath) then
    begin
      ShowMessage('Choose a root containing every included/excluded path: ' +
        SyncListView.Items[I].SubItems[0]);
      Exit;
    end;
    SyncListView.Items[I].Caption := RelativePath;
  end;
  AppFileName := ExpandFileName(AppFileName);
  // Sync paths are relative to the root; WorkerTerminated restores the cwd.
  FSavedWorkingDirectory := GetCurrentDir;
  if not SetCurrentDir(SyncRoot.Text) then
  begin
    FSavedWorkingDirectory := '';
    ShowMessage('Cannot access synchronization root: ' + SyncRoot.Text);
    Exit;
  end;

  Clear;
  App.Reset;
  AppCommand := acSync;
  case SyncMode.ItemIndex of
    0: App.NoDelete := False;
    1: App.NoDelete := True;
  end;

  for I := 0 to SyncListView.Items.Count -1 do
  begin
    case SyncListView.Items[I].ImageIndex of
      0: App.Include.Add(SyncListView.Items[I].Caption);
      1: App.Exclude.Add(SyncListView.Items[I].Caption);
    end;
  end;
  Launch;
end;

procedure tmainform.synclistviewupdate;
var
  i: longint;
  s: rawbytestring;
  list: trawbytestringlist;
begin
  list := trawbytestringlist.create;
  for i := 0 to SyncListView.items.count - 1 do
    if SyncListView.items[i].imageindex = 0 then
    begin
      s := extractfiledir(SyncListView.items[i].subitems[0]);
      list.add(includetrailingbackslash(s));
      while s <> extractfiledir(s) do
      begin
        s := extractfiledir(s);
        list.add(includetrailingbackslash(s));
      end;
    end;

  s := SyncRoot.caption;
  SyncRoot.clear;
  for i := 0 to list.count - 1 do
    SyncRoot.items.add(list[i]);
  SyncRoot.enabled := SyncRoot.items.count <> 0;

  if list.find(s) <> -1 then
    SyncRoot.itemindex := list.find(s);
  list.destroy;
end;

procedure TMainForm.SyncRootChangeBounds(Sender: TObject);
var
  I: LongInt;
  Root: String;
  SubItem, AbsolutePath, RelativePath: String;
begin
  if (SyncRoot.Text = '') and (SyncRoot.Items.Count > 0) then
    SyncRoot.ItemIndex := 0;

  Root := SyncRoot.Text;
  for I := 0 to SyncListView.Items.Count - 1 do
  begin
    SubItem := SyncListView.Items[I].SubItems[0];
    if NormalizeSyncInput(Root, SubItem, AbsolutePath, RelativePath) then
      SyncListView.Items[I].Caption := RelativePath
    else
      SyncListView.Items[i].Caption := SubItem;
  end;
end;

// restore panel routines

procedure tmainform.restorepathacceptdirectory(sender: tobject; var value: string);
begin
  restorepath.rootdir:= extractfilepath(value);
end;

procedure Tmainform.HomeBtnClick(sender: tobject);
begin
  case AppCommand of
    // Pages opened from the browser return to the loaded listing.
    acSync, acRestore, acView:
      ShowBrowser;
    acLog:
      begin
        AppCommand := FLogReturnCommand;
        if AppCommand = acList then
          ShowBrowser
        else
          HomeBtnClick(Sender);
      end;
    acCheck, acFix, acPurge:
      if FReopenArchive then
        ReopenArchive
      else
      begin
        AppCommand := acWelcome;
        HomeBtnClick(Sender);
      end;
    acList:
      begin
        // Leaving the browser closes the archive.
        AppCommand := acWelcome;
        HomeBtnClick(Sender);
      end;
  else
    // acWelcome, acCreate
    Caption := 'Gulp UX - A simple journaling archiver';
    FReopenArchive := False;
    Notebook.PageIndex := 0;
    UpdateButtons([fchomebtn]);
    Clear;
  end;
end;

end.
