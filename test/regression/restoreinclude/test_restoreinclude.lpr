program TestRestoreInclude;
{$mode objfpc}{$H+}

uses
  SysUtils, RegressionUtils, GulpLibrary;

{$ifdef unix}
procedure TestLiteralSelection;
var
  App: TGulpApplication;
  Archive: String;
begin
  Archive := ExpandFileName('../literal.gulp');
  EnterNewDir('literal-source');
  WriteTextFile('doc?.txt', 'selected');
  WriteTextFile('doc1.txt', 'not selected');
  WriteTextFile('d*' + PathDelim + 'child', 'inside');
  WriteTextFile('d1' + PathDelim + 'child', 'outside');
  GulpOk(['-s', Archive]);
  EnterNewDir('destination');
  WriteTextFile('doc2.txt', 'keep');
  WriteTextFile('d1' + PathDelim + 'extra', 'keep');
  WriteTextFile('d*' + PathDelim + 'extra', 'remove');
  App := TGulpApplication.Create;
  try
    App.RestoreSelection.Add('doc?.txt');
    App.RestoreSelection.Add('d*');
    App.Restore(Archive);
  finally
    App.Free;
  end;
  Check(ReadTextFile('doc?.txt') = 'selected', 'literal file not restored');
  Check(not FileExists('doc1.txt'), 'unselected file restored');
  Check(ReadTextFile('doc2.txt') = 'keep', 'unselected file deleted');
  Check(ReadTextFile('d*' + PathDelim + 'child') = 'inside', 'selected child not restored');
  Check(not FileExists('d*' + PathDelim + 'extra'), 'selected subtree not cleaned');
  Check(not FileExists('d1' + PathDelim + 'child'), 'unselected child restored');
  Check(ReadTextFile('d1' + PathDelim + 'extra') = 'keep', 'unselected child deleted');
end;
{$endif}

begin
  EnterNewDir('work');
  WriteTextFile('a.txt', 'a');
  WriteTextFile('b.txt', 'b');
  WriteTextFile('d' + PathDelim + 'x', 'x');
  GulpOk(['-s', '../arc.gulp']);

  WriteTextFile('a.txt', 'changed');
  FileSetDate('a.txt', DateTimeToFileDate(EncodeDate(2020, 1, 1)));
  GulpOk(['-r', '../arc.gulp', 'a.txt']);
  Check(ReadTextFile('a.txt') = 'a', 'requested file is restored');
  Check(TreeNames = 'a.txt b.txt d d/x', 'restoring a file keeps the other items');

  WriteTextFile('d' + PathDelim + 'extra', 'e');
  WriteTextFile('other', 'o');
  GulpOk(['-r', '../arc.gulp', 'd']);
  Check(not FileExists('d' + PathDelim + 'extra'), 'item not in the archive inside the requested directory is deleted');
  Check(FileExists('other'), 'item outside the requested directory is kept');

  GulpOk(['-r', '../arc.gulp']);
  Check(TreeNames = 'a.txt b.txt d d/x', 'full restore deletes the items not in the archive');

  {$ifdef unix}TestLiteralSelection;{$endif}
  WriteLn('PASS: restore respects patterns and literal selections');
end.
