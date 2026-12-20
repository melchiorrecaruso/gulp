program TestCancellation;
{$mode objfpc}{$H+}

uses Classes, SysUtils, GulpLibrary;

type
  TObserver = class
    Requested: Boolean;
    PhaseToCancel: String;
    ProgressSeen: Boolean;
    function Cancelled: Boolean;
    procedure Progress(const Phase: String; Current, Total: Int64);
  end;

function TObserver.Cancelled: Boolean;
begin
  Result := Requested;
end;

procedure TObserver.Progress(const Phase: String; Current, Total: Int64);
begin
  if (Current < 0) or (Total < Current) then raise Exception.Create('Invalid progress');
  ProgressSeen := True;
  if (Phase = PhaseToCancel) and
     ((Phase <> 'Processing file data') or (Current > 0)) then Requested := True;
end;

procedure WriteText(const Name, Value: String);
var S: TStringStream;
begin
  S := TStringStream.Create(Value);
  try S.SaveToFile(Name); finally S.Free; end;
end;

function ReadText(const Name: String): String;
var S: TStringStream;
begin
  S := TStringStream.Create('');
  try S.LoadFromFile(Name); Result := S.DataString; finally S.Free; end;
end;

var
  App: TGulpApplication;
  Observer: TObserver;
  OriginalArchive: String;
  Operation: Integer;
  Cancelled: Boolean;
  Pipe: TMemoryStream;
begin
  App := TGulpApplication.Create;
  Observer := TObserver.Create;
  Pipe := TMemoryStream.Create;
  try
    WriteText('source.txt', StringOfChar('a', 150000));
    App.Include.Add('source.txt');
    App.Sync('archive.gulp');
    OriginalArchive := ReadText('archive.gulp');
    App.OnCancel := @Observer.Cancelled;
    App.OnProgress := @Observer.Progress;
    for Operation := 0 to 3 do
    begin
      App.Reset;
      App.Include.Add('source.txt');
      App.NoDelete := True;
      Observer.Requested := False;
      Observer.ProgressSeen := False;
      Observer.PhaseToCancel := 'Processing file data';
      if Operation = 3 then Observer.PhaseToCancel := 'Repairing archive';
      WriteText('source.txt', 'keep this existing file');
      Cancelled := False;
      try
        case Operation of
          0: App.Sync('archive.gulp');
          1: App.Purge('archive.gulp');
          2: App.Restore('archive.gulp');
          3: App.Fix('archive.gulp');
        end;
      except
        on EGulpCancelled do Cancelled := True;
      end;
      if not Cancelled then raise Exception.CreateFmt('Operation %d was not cancelled', [Operation]);
      if not Observer.ProgressSeen then raise Exception.Create('No progress reported');
      if ReadText('archive.gulp') <> OriginalArchive then raise Exception.Create('Cancellation changed archive');
      if ReadText('source.txt') <> 'keep this existing file' then raise Exception.Create('Cancelled restore replaced existing file');
    end;
    Observer.Requested := False;
    Observer.PhaseToCancel := '';
    App.Reset;
    App.Pipe := Pipe;
    App.ViewLimit := 1024;
    App.Include.Add('source.txt');
    Cancelled := False;
    try App.View('archive.gulp');
    except on E: Exception do
      Cancelled := Pos('size limit', E.Message) > 0;
    end;
    if not Cancelled then raise Exception.Create('Preview limit was ignored');
    if Pipe.Size > 1024 then raise Exception.Create('Preview allocated beyond limit');
    App.Check('archive.gulp');
  finally
    App.OnCancel := nil;
    App.OnProgress := nil;
    App.Pipe := nil;
    App.Free;
    Observer.Free;
    Pipe.Free;
  end;
  WriteLn('PASS: cancellation preserves archives and existing files; bounded preview');
end.
