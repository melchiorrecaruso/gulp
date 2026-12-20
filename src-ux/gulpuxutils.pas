unit GulpUXUtils;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, GulpCommon;

function NormalizeSyncInput(const Root, Input: String;
  out AbsolutePath, RelativePath: String): Boolean;
function IsTextPreview(Stream: TMemoryStream): Boolean;

implementation

function NormalizeSyncInput(const Root, Input: String;
  out AbsolutePath, RelativePath: String): Boolean;
var
  Base, Parent: String;
begin
  Result := False;
  AbsolutePath := '';
  RelativePath := '';
  if (Root = '') or (Trim(Input) = '') or (Pos(#0, Input) <> 0) then Exit;
  Base := IncludeTrailingPathDelimiter(ExpandFileName(Root));
  if IsAbsolutePath(Input) then AbsolutePath := ExpandFileName(Input)
  else AbsolutePath := ExpandFileName(Base + Input);
  Parent := ExtractFileDir(AbsolutePath);
  // Scanner patterns are supported only in the last path component.
  if (Pos('*', Parent) > 0) or (Pos('?', Parent) > 0) then Exit;
  if AnsiCompareFileName(ExcludeTrailingPathDelimiter(AbsolutePath),
     ExcludeTrailingPathDelimiter(Base)) = 0 then
    RelativePath := '.'
  else
  begin
    if AnsiCompareFileName(Copy(AbsolutePath, 1, Length(Base)), Base) <> 0 then Exit;
    RelativePath := Copy(AbsolutePath, Length(Base) + 1, MaxInt);
  end;
  Result := RelativePath <> '';
end;

function IsTextPreview(Stream: TMemoryStream): Boolean;
var
  I: PtrInt;
  Data: PByte;
begin
  Data := Stream.Memory;
  for I := 0 to Stream.Size - 1 do
    if (Data[I] < 32) and not (Data[I] in [9, 10, 13]) then Exit(False);
  Result := True;
end;

end.
