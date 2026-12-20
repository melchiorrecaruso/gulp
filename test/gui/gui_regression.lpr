program GUIRegression;
{$mode objfpc}{$H+}

uses
  {$ifdef unix}CThreads, BaseUnix,{$endif}
  Interfaces, Forms, Classes, SysUtils, ComCtrls, GulpMain, GulpUXUtils;

var
  ConfirmAnswer: Boolean = False;
  ConfirmCount: Integer = 0;

// Replaces the native confirmation dialog so that the logic can be automated.
function TestConfirm(const ATitle, AMessage: String): Boolean;
begin
  Inc(ConfirmCount);
  Result := ConfirmAnswer;
end;

procedure Check(Value: Boolean; const MessageText: String);
begin
  if not Value then
  begin
    WriteLn(StdErr, 'FAIL: ', MessageText);
    Halt(1);
  end;
end;

procedure WriteText(const Name, Value: String);
var
  S: TStringStream;
begin
  S := TStringStream.Create(Value);
  try
    S.SaveToFile(Name);
  finally
    S.Free;
  end;
end;

function ReadText(const Name: String): String;
var
  S: TStringStream;
begin
  S := TStringStream.Create('');
  try
    S.LoadFromFile(Name);
    Result := S.DataString;
  finally
    S.Free;
  end;
end;

procedure WaitForWorker;
var
  Started: QWord;
begin
  Started := GetTickCount64;
  while Assigned(AppThread) do
  begin
    Application.ProcessMessages;
    CheckSynchronize(1);
    if GetTickCount64 - Started > 15000 then
    begin
      WriteLn(StdErr, 'Worker timed out');
      Halt(1);
    end;
    Sleep(1);
  end;
end;

procedure AddInput(const Name: String);
var
  Item: TListItem;
begin
  Item := MainForm.SyncListView.Items.Add;
  Item.Caption := Name;
  Item.SubItems.Add(ExpandFileName(Name));
  Item.ImageIndex := 0;
end;

procedure Sync;
var
  CanClose: Boolean;
begin
  MainForm.SyncOkClick(MainForm.SyncOk);
  Check(Assigned(AppThread), 'Sync worker did not start');
  ConfirmAnswer := False;
  ConfirmCount := 0;
  MainForm.FormCloseQuery(nil, CanClose);
  Check(not CanClose, 'Window can close while worker is active');
  Check(ConfirmCount = 1, 'Closing during an operation did not ask for confirmation');
  Check(MainForm.CancelButton.Enabled, 'Declined close cancelled the operation');
  Check(not MainForm.HomeBtn.Enabled, 'Navigation enabled during worker operation');
  WaitForWorker;
  Check(MainForm.Notebook.PageIndex = 1, 'Sync did not reload the browser');
  Check(Pos('Syncing the content', MainForm.LogMemo.Text) > 0, 'Sync log was discarded');
  Check(not MainForm.ProgressBar.Visible, 'Progress remains visible after completion');
  MainForm.FormCloseQuery(nil, CanClose);
  Check(CanClose, 'Window cannot close after completion');
end;

var
  WorkDir, Destination, AbsolutePath, RelativePath, EditedValue, OtherDir: String;
  ArchiveSize: Int64;
  Preview: TMemoryStream;
  ByteValue: Byte;
begin
  Application.Initialize;
  // Run only in a newly created directory, never in the user's data directory.
  WorkDir := GetTempFileName(GetTempDir(False), 'gulp-gui-');
  DeleteFile(WorkDir);
  Check(CreateDir(WorkDir), 'Cannot create test directory');
  Check(SetCurrentDir(WorkDir), 'Cannot enter test directory');
  WriteLn('GUI test data: ', WorkDir);
  Flush(Output);
  Application.CreateForm(TMainForm, MainForm);
  MainForm.Show;
  Application.ProcessMessages;
  ConfirmAction := @TestConfirm;
  try
    Check(NormalizeSyncInput(WorkDir, 'nested/file.txt', AbsolutePath, RelativePath), 'Relative input rejected');
    Check(AbsolutePath = IncludeTrailingPathDelimiter(WorkDir) + 'nested' + PathDelim + 'file.txt', 'Relative path not normalized');
    Check(not NormalizeSyncInput(WorkDir, '../outside.txt', AbsolutePath, RelativePath), 'Parent escape accepted');
    Check(not NormalizeSyncInput(WorkDir, '', AbsolutePath, RelativePath), 'Empty input accepted');
    Check(NormalizeSyncInput(WorkDir, '*.txt', AbsolutePath, RelativePath), 'Leaf wildcard rejected');
    Check(not NormalizeSyncInput(WorkDir, '*/file.txt', AbsolutePath, RelativePath), 'Directory wildcard accepted');
    Preview := TMemoryStream.Create;
    try
      Check(IsTextPreview(Preview), 'Empty text rejected');
      ByteValue := 65;
      Preview.WriteBuffer(ByteValue, 1);
      Check(IsTextPreview(Preview), 'Plain text rejected');
      ByteValue := 0;
      Preview.WriteBuffer(ByteValue, 1);
      Check(not IsTextPreview(Preview), 'Binary preview accepted');
    finally
      Preview.Free;
    end;
    AppFileName := ExpandFileName('history.gulp');
    WriteText('sample.txt', 'old');
    WriteText('second.txt', 'second');
    MainForm.SyncRoot.Text := WorkDir;
    MainForm.SyncMode.ItemIndex := 0;
    AddInput('sample.txt');
    AddInput('second.txt');
    EditedValue := ExpandFileName('sample.txt');
    MainForm.SyncListViewEdited(nil, MainForm.SyncListView.Items[0], EditedValue);
    Check(EditedValue = 'sample.txt', 'Absolute edit was not normalized');
    Sync;
    Check(MainForm.RevisionBox.Items.Count = 1, 'First revision missing');
    Check(Pos('%', MainForm.ProgressLabel.Caption) > 0, 'No phase progress reported');
    Check(Assigned(MainForm.OpenLView.OnColumnClick), 'Column sorting is not wired');
    MainForm.OpenLView.OnColumnClick(nil, MainForm.OpenLView.Columns[1]);
    MainForm.OpenLView.OnData(nil, MainForm.OpenLView.Items[0]);
    Check(MainForm.OpenLView.Items[0].Caption = 'sample.txt', 'Ascending size sort failed');
    MainForm.OpenLView.OnColumnClick(nil, MainForm.OpenLView.Columns[1]);
    MainForm.OpenLView.OnData(nil, MainForm.OpenLView.Items[0]);
    Check(MainForm.OpenLView.Items[0].Caption = 'second.txt', 'Descending size sort failed');
    MainForm.OpenLView.OnColumnClick(nil, MainForm.OpenLView.Columns[0]);
    Check((SortColumn = 0) and not SortDescending, 'Name sort not restored');

    // Context menu sorting.
    MainForm.SortBySizeItem.Click;
    MainForm.OpenLView.OnData(nil, MainForm.OpenLView.Items[0]);
    Check(MainForm.OpenLView.Items[0].Caption = 'sample.txt', 'Menu size sort failed');
    MainForm.SortDescendingItem.Click;
    MainForm.OpenLView.OnData(nil, MainForm.OpenLView.Items[0]);
    Check(MainForm.OpenLView.Items[0].Caption = 'second.txt', 'Menu descending sort failed');
    MainForm.PopupMenu1Popup(nil);
    Check(MainForm.SortBySizeItem.Checked and MainForm.SortDescendingItem.Checked,
      'Sort menu does not reflect the current order');
    Check(not MainForm.SortByNameItem.Checked, 'Several sort columns checked');
    MainForm.SortByNameItem.Click;
    MainForm.SortDescendingItem.Click;
    Check((SortColumn = 0) and not SortDescending, 'Menu did not restore name sort');

    WriteText('sample.txt', 'new content with a different size');
    // The sync must restore the working directory it started from.
    OtherDir := IncludeTrailingPathDelimiter(WorkDir) + 'other';
    Check(CreateDir(OtherDir), 'Cannot create other directory');
    Check(SetCurrentDir(OtherDir), 'Cannot enter other directory');
    Sync;
    Check(GetCurrentDir = OtherDir, 'Sync did not restore the working directory');
    Check(SetCurrentDir(WorkDir), 'Cannot return to test directory');
    Check(MainForm.RevisionBox.Items.Count = 2, 'Second revision missing');
    MainForm.RevisionBox.ItemIndex := 0;
    MainForm.RevisionBoxChange(nil);
    WaitForWorker;
    Check(Assigned(MainForm.OpenFind.OnChange), 'Search OnChange is not connected');
    MainForm.OpenFind.Text := 'sample*';
    MainForm.OpenFind.OnChange(MainForm.OpenFind);
    Check(MainForm.OpenLView.Items.Count = 1, 'Search did not filter the list');
    MainForm.OpenLView.Items[0].Selected := True;
    MainForm.mi_openClick(nil);
    WaitForWorker;
    Check(Trim(MainForm.LogMemo.Text) = 'old', 'Preview ignored the selected revision');
    MainForm.HomeBtnClick(nil);
    // A failed or cancelled preview must keep the archive open.
    MainForm.OpenLView.Items[0].Selected := True;
    MainForm.mi_openClick(nil);
    MainForm.CancelClick(nil);
    WaitForWorker;
    Check(Pos('Operation cancelled.', MainForm.LogMemo.Text) > 0, 'Preview cancellation not reported');
    MainForm.HomeBtnClick(nil);
    Check(MainForm.Notebook.PageIndex = 1, 'Cancelled preview closed the archive');
    Check(MainForm.OpenLView.Items.Count = 1, 'Cancelled preview lost the listing');
    MainForm.OpenFind.Text := '';
    MainForm.OpenFind.OnChange(MainForm.OpenFind);
    Check(MainForm.OpenLView.Items.Count = 2, 'Clearing search did not restore the list');

    Destination := IncludeTrailingPathDelimiter(WorkDir) + 'restored';
    Check(CreateDir(Destination), 'Cannot create restore destination');
    WriteText(Destination + PathDelim + 'unrelated.txt', 'keep');
    MainForm.RestoreBtnClick(MainForm.RestoreBtn);
    MainForm.RestorePath.Text := Destination;
    MainForm.RestoreRevision.ItemIndex := 0;
    MainForm.RestoreMode.ItemIndex := 1;
    MainForm.RestoreOkClick(MainForm.RestoreOk);
    Check(Assigned(AppThread), 'Restore worker did not start');
    WaitForWorker;
    Check(ReadText(Destination + PathDelim + 'sample.txt') = 'old', 'Restore ignored revision');
    Check(ReadText(Destination + PathDelim + 'second.txt') = 'second', 'Restore omitted file');
    Check(FileExists(Destination + PathDelim + 'unrelated.txt'), 'Safe restore deleted unrelated file');
    Check(GetCurrentDir = WorkDir, 'Restore did not restore working directory');
    Check(MainForm.HomeBtn.Enabled, 'Navigation disabled after restore');
    Check(not MainForm.ProgressBar.Visible, 'Progress remains visible after restore');
    MainForm.HomeBtnClick(nil);
    Check(MainForm.Notebook.PageIndex = 1, 'Cannot return to browser after restore');
    MainForm.OpenLView.Items[0].Selected := True;
    MainForm.OpenLView.Items[1].Selected := False;
    Destination := IncludeTrailingPathDelimiter(WorkDir) + 'selected';
    Check(CreateDir(Destination), 'Cannot create selective restore destination');
    MainForm.RestoreBtnClick(MainForm.RestoreBtn);
    Check(MainForm.RestoreSelectionOnly.Enabled, 'Selected restore is unavailable');
    MainForm.RestoreSelectionOnly.Checked := True;
    MainForm.RestoreRevision.ItemIndex := 0;
    MainForm.RestorePath.Text := Destination;
    MainForm.RestoreOkClick(MainForm.RestoreOk);
    WaitForWorker;
    Check(FileExists(Destination + PathDelim + 'sample.txt'), 'Selected file not restored');
    Check(not FileExists(Destination + PathDelim + 'second.txt'), 'Unselected file was restored');
    MainForm.HomeBtnClick(nil);

    Check(DeleteFile('second.txt'), 'Cannot delete second input');
    Sync;
    Check(MainForm.RevisionBox.Items.Count = 3, 'Deletion-only revision missing');
    Check(DeleteFile('sample.txt'), 'Cannot delete first input');
    Sync;
    Check(MainForm.RevisionBox.Items.Count = 4, 'Empty snapshot lost revision history');

    // Select a real entry in revision 1, but restore from the empty revision.
    MainForm.RevisionBox.ItemIndex := 0;
    MainForm.RevisionBoxChange(nil);
    WaitForWorker;
    MainForm.OpenLView.Items[0].Selected := True;
    MainForm.RestoreBtnClick(MainForm.RestoreBtn);
    MainForm.RestoreSelectionOnly.Checked := True;
    MainForm.RestoreRevision.ItemIndex := 3;
    MainForm.RestorePath.Text := Destination;
    MainForm.RestoreMode.ItemIndex := 0;
    WriteText(Destination + PathDelim + 'unrelated.txt', 'keep');
    ConfirmAnswer := True;
    MainForm.RestoreOkClick(MainForm.RestoreOk);
    WaitForWorker;
    Check(Pos('Error:', MainForm.LogMemo.Text) = 0, 'Selective restore failed');
    Check(ReadText(Destination + PathDelim + 'sample.txt') = 'old', 'Missing selection deleted');
    Check(ReadText(Destination + PathDelim + 'unrelated.txt') = 'keep', 'Empty selection restored everything');
    MainForm.HomeBtnClick(nil);

    // Maintenance from the More menu acts on the open archive.
    MainForm.MoreMenuPopup(nil);
    Check(MainForm.MorePurgeItem.Caption = 'Purge history of this archive...',
      'More menu does not target the open archive');
    ArchiveSize := Length(ReadText(AppFileName));
    ConfirmAnswer := False;
    ConfirmCount := 0;
    MainForm.MorePurgeItemClick(nil);
    Check(ConfirmCount = 1, 'Purge did not ask for confirmation');
    Check(not Assigned(AppThread), 'Declined purge started a worker');
    Check(Length(ReadText(AppFileName)) = ArchiveSize, 'Declined purge changed the archive');
    MainForm.MoreCheckItemClick(nil);
    Check(Assigned(AppThread), 'Check worker did not start');
    Check(not MainForm.MoreBtn.Enabled, 'More menu enabled during an operation');
    WaitForWorker;
    Check(Pos('Error:', MainForm.LogMemo.Text) = 0, 'Archive check failed');
    MainForm.HomeBtnClick(nil);
    WaitForWorker;
    Check(MainForm.Notebook.PageIndex = 1, 'Check did not reopen the archive');
    Check(MainForm.RevisionBox.Items.Count = 4, 'Reopened archive lost revisions');
    ConfirmAnswer := True;
    MainForm.MorePurgeItemClick(nil);
    Check(Assigned(AppThread), 'Confirmed purge did not start');
    WaitForWorker;
    Check(Pos('Error:', MainForm.LogMemo.Text) = 0, 'Purge failed: ' + MainForm.LogMemo.Text);
    MainForm.HomeBtnClick(nil);
    WaitForWorker;
    Check(MainForm.Notebook.PageIndex = 1, 'Purge did not reopen the archive');
    Check(MainForm.RevisionBox.Items.Count = 1, 'Purge kept old revisions');
    MainForm.MoreLogItemClick(nil);
    Check(MainForm.Notebook.PageIndex = 4, 'Log page not shown');
    MainForm.HomeBtnClick(nil);
    Check(MainForm.Notebook.PageIndex = 1, 'Log page did not return to the browser');
    ConfirmAnswer := False;

    MainForm.RevisionBox.ItemIndex := 0;
    MainForm.RevisionBoxChange(nil);
    MainForm.CancelClick(nil);
    WaitForWorker;
    Check(Pos('Operation cancelled.', MainForm.LogMemo.Text) > 0, 'Cancellation was not reported');
    Check(MainForm.HomeBtn.Enabled, 'Cancellation left navigation disabled');
    Check(not MainForm.CancelButton.Visible, 'Cancel button remains visible after completion');
    MainForm.HomeBtnClick(nil);

    {$ifdef unix}
    // Sync warnings (unreadable files) are shown instead of being discarded.
    if fpGetEUID <> 0 then
    begin
      AppFileName := ExpandFileName('warnings.gulp');
      WriteText('readable.txt', 'ok');
      WriteText('locked.txt', 'secret');
      Check(fpChmod('locked.txt', 0) = 0, 'Cannot lock file');
      MainForm.SyncListView.Clear;
      AddInput('readable.txt');
      AddInput('locked.txt');
      MainForm.SyncOkClick(MainForm.SyncOk);
      WaitForWorker;
      fpChmod('locked.txt', &644);
      Check(MainForm.Notebook.PageIndex = 4, 'Sync warnings were not shown');
      Check(Pos('Warning:', MainForm.LogMemo.Text) > 0, 'Sync warning missing from the log');
      MainForm.HomeBtnClick(nil);
      Check(MainForm.Notebook.PageIndex = 1, 'Warning log did not return to the browser');
      MainForm.HomeBtnClick(nil);
    end;
    {$endif}

    AppFileName := ExpandFileName('missing.gulp');
    MainForm.RevisionBox.ItemIndex := 0;
    MainForm.RevisionBoxChange(nil);
    WaitForWorker;
    Check(Pos('Error:', MainForm.LogMemo.Text) > 0, 'Worker error was not reported');
    Check(MainForm.HomeBtn.Enabled, 'Worker failure left navigation disabled');
    Check(not MainForm.ProgressBar.Visible, 'Worker failure left progress visible');
    MainForm.HomeBtnClick(nil);
    Check(MainForm.Notebook.PageIndex = 0, 'Cannot return home after worker failure');
    MainForm.RestoreBtnClick(MainForm.RestoreBtn);
    MainForm.RestorePath.Text := Destination;
    MainForm.RestoreRevision.ItemIndex := 0;
    MainForm.RestoreMode.ItemIndex := 1;
    MainForm.RestoreOkClick(MainForm.RestoreOk);
    WaitForWorker;
    Check(Pos('Error:', MainForm.LogMemo.Text) > 0, 'Restore failure was not reported');
    Check(GetCurrentDir = WorkDir, 'Restore failure did not restore working directory');
    WriteLn('PASS: worker lifecycle, history, preview, search and restore');
  finally
    WaitForWorker;
    MainForm.Free;
  end;
end.
