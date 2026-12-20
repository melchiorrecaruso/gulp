{ Description: Main library unit.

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

unit gulplibrary;

{$mode objfpc}
{$H+}

interface

uses
  {$IFDEF LINUX}
  baseunix,
  {$ENDIF}
  classes,
  gulpcommon,
  gulpfixes,
  gulplist,
  gulpstream,
  {$IFDEF MSWINDOWS}
  windows,
  {$ENDIF}
  sha1,
  sysutils;

const
  GulpVersion = '0.5';

type
  EGulpCancelled = class(Exception);
  TGulpProgress = procedure(const Phase: String; Current, Total: Int64) of object;

  { gulp list }

  tgulplist = specialize tgenericlist<pgulpitem>;

  { gulp library }

  tgulplibrary = class(tgulpinterface)
  protected
    flastversion: longword;
    FOnCancel: TGulpTerminate;
    FOnProgress: TGulpProgress;
    procedure CheckCancelled;
    procedure Progress(const Phase: String; Current, Total: Int64);
    function  libmove   (instrm,  outstrm: tstream; size: int64): tsha1digest;
    function  librestore(instrm:  tstream; p:    pgulpitem): boolean;
    procedure librestore(                  p:    pgulpitem);
    procedure libwrite  (outstrm: tstream; p:    pgulpitem);
    procedure libwrite  (outstrm: tstream; list: tgulplist);
    function  libread   (instrm:  tstream; p:    pgulpitem): pgulpitem;
    procedure libread   (instrm:  tstream; list: tgulplist);
    procedure libread   (instrm:  tstream; list: tgulplist; untilversion: longword);
    function  libnew1   (const filename: rawbytestring; stimeutc: tdatetime): pgulpitem;
    function  libnew2   (const filename: rawbytestring; stimeutc: tdatetime): pgulpitem;
    procedure libappend (list: tgulplist; p: pgulpitem);
    function  libfind   (list: tgulplist; const filename: rawbytestring): longint;
    procedure libclear  (list: tgulplist);
    function  libchanged(const filename: rawbytestring; p: pgulpitem): boolean;
  end;

  { gulp application }

  tgulpapplication = class(tgulplibrary)
  private
    fexclude: trawbytestringlist;
    fexcludeattr: longword;
    fexcludemode: longword;
    finclude: trawbytestringlist;
    FRestoreSelection: TRawByteStringList;
    fforcepath: boolean;
    fnodelete: boolean;
    fonlyversion: longword;
    fpipe: tmemorystream;
    FViewLimit: Int64;
    fstimeutc: tdatetime;
    fterminated: boolean;
    funtilversion: longword;
    function isexcluded(const item: pgulpitem): boolean; overload;
    function isincluded(const item: pgulpitem): boolean; overload;
    function isexcluded(const filename: rawbytestring): boolean; overload;
    function isincluded(const filename: rawbytestring): boolean; overload;
    function isarchiveddir(list: tgulplist; const filename: rawbytestring): boolean;
  public
    constructor create;
    destructor destroy; override;
    procedure sync(const filename: rawbytestring);
    procedure restore(const filename: rawbytestring);
    procedure check(const filename: rawbytestring);
    procedure fix(const filename: rawbytestring);
    procedure purge(const filename: rawbytestring);
    procedure list(const filename: rawbytestring);
    procedure view(const filename: rawbytestring);
    procedure reset;
  public
    property exclude: trawbytestringlist read fexclude;
    property excludeattr: longword read fexcludeattr write fexcludeattr;
    property excludemode: longword read fexcludemode write fexcludemode;
    property include: trawbytestringlist read finclude;
    // Nonempty: restore literal browser selections instead of include patterns.
    property RestoreSelection: TRawByteStringList read FRestoreSelection;
    property lastversion: longword read flastversion;
    property OnCancel: TGulpTerminate read FOnCancel write FOnCancel;
    property OnProgress: TGulpProgress read FOnProgress write FOnProgress;
    // Zero means unlimited, preserving the library's existing behavior.
    property ViewLimit: Int64 read FViewLimit write FViewLimit;
    property forcepath: boolean read fforcepath write fforcepath;
    property nodelete: boolean read fnodelete write fnodelete;
    property onlyversion: longword read fonlyversion write fonlyversion;
    property pipe: tmemorystream read fpipe write fpipe;
    property terminated: boolean read fterminated;
    property untilversion: longword read funtilversion write funtilversion;
  end;


implementation

uses
  dateutils,
  gulpmessages,
  gulpscanner;

const
  gulpmarker : tsha1digest = (106,144,157,18,207,10,
    68,233,72,6,60,107,74,16,223,55,134,75,20,207);

  nullmarker : tsha1digest = (0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);

  gulpdescription =
    'GULP v' + GulpVersion + ' journaling archiver, copyright (c) 2014-2026 Melchiorre Caruso.'
    + lineending +
    'GULP archiver for user-level incremental backups with rollback capability.';

{ internal routines }

function itemclear(p: pgulpitem): pgulpitem;
begin
  p^.name      := '';
  p^.flags     := [];
  p^.mtime     := 0.0;
  p^.stime     := 0.0;
  p^.attr      := [];
  p^.mode      := [];
  p^.size      := 0;
  p^.linkname  := '';
  p^.userid    := 0;
  p^.groupid   := 0;
  p^.username  := '';
  p^.groupname := '';
  p^.comment   := '';
  p^.offset1   := 0;
  p^.offset2   := 0;
  p^.checksum1 := nullmarker;
  p^.checksum2 := nullmarker;
  p^.version   := 0;
  result       := p;
end;

function itemgetdigest(p: pgulpitem): tsha1digest;
var
  context: tsha1context;
begin
  sha1init  (context);
  sha1update(context, pointer(p^.name)^, length(p^.name));

  sha1update(context, p^.flags, sizeof(p^.flags));
  sha1update(context, p^.mtime, sizeof(p^.mtime));
  sha1update(context, p^.stime, sizeof(p^.stime));
  sha1update(context, p^.attr,  sizeof(p^.attr));
  sha1update(context, p^.mode,  sizeof(p^.mode));
  sha1update(context, p^.size,  sizeof(p^.size));

  sha1update(context, pointer(p^.linkname)^, length(p^.linkname));

  sha1update(context, p^.userid,  sizeof(p^.userid));
  sha1update(context, p^.groupid, sizeof(p^.groupid));

  sha1update(context, pointer(p^.username)^,  length(p^.username));
  sha1update(context, pointer(p^.groupname)^, length(p^.groupname));
  sha1update(context, pointer(p^.comment)^,   length(p^.comment));

  sha1update(context, p^.offset1,   sizeof(p^.offset1));
  sha1update(context, p^.offset2,   sizeof(p^.offset2));
//sha1update(context, p^.checksum1, sizeof(p^.checksum1));
//sha1update(context, p^.checksum2, sizeof(p^.checksum2));

  sha1final (context, result);
end;

function itemgetsize(p: pgulpitem): int64;
begin
  result :=   sizeof(tsha1digest);

  inc(result, sizeof(longint) + length(p^.name));

  inc(result, sizeof(p^.flags));
  inc(result, sizeof(p^.mtime));
  inc(result, sizeof(p^.stime));
  inc(result, sizeof(p^.attr));
  inc(result, sizeof(p^.mode));
  inc(result, sizeof(p^.size));

  inc(result, sizeof(longint) + length(p^.linkname));

  inc(result, sizeof(p^.userid));
  inc(result, sizeof(p^.groupid));

  inc(result, sizeof(longint) + length(p^.username));
  inc(result, sizeof(longint) + length(p^.groupname));
  inc(result, sizeof(longint) + length(p^.comment));

  inc(result, sizeof(p^.offset1));
  inc(result, sizeof(p^.offset2));
  inc(result, sizeof(p^.checksum1));
  inc(result, sizeof(p^.checksum2));
end;

function compare40(p1, p2: pgulpitem): longint;
begin
  {$IFDEF LINUX}
  result := comparestr(p1^.name, p2^.name);
  {$ELSE}
  {$IFDEF MSWINDOWS}
  result := comparetext(p1^.name, p2^.name);
  {$ELSE}
  ...
  {$ENDIF}
  {$ENDIF}
end;

function compare41(p1, p2: pgulpitem): longint;
begin
  result := compare40(p1, p2);

  if result = 0 then
    if p1^.version < p2^.version then
      result := -1
    else
    if p1^.version > p2^.version then
      result := 1;

  if result = 0 then
    if (gfdelete in p1^.flags) and (gfadd in p2^.flags) then
      result := -1
    else
    if (gfdelete in p2^.flags) and (gfadd in p1^.flags) then
      result := 1;
end;

function compare42(p1, p2: pgulpitem): longint;
begin
  result := compare40(p1, p2);

  if result = 0 then
    if (gfdelete in p1^.flags) and (gfadd in p2^.flags) then
      result := -1
    else
    if (gfdelete in p2^.flags) and (gfadd in p1^.flags) then
      result := 1;
end;

function isreadable(const filename: rawbytestring): boolean;
var
  strm: tstream;
begin
  result := true;
  if isregular(filename) then
    try
      strm := tfilestream.create(filename, fmopenread or fmsharedenywrite);
      strm.destroy;
    except
      result := false;
    end;
end;

procedure replacefile(const tmpname, filename: rawbytestring);
{$IFNDEF UNIX}
var
  bakname: rawbytestring;
{$ENDIF}
begin
  {$IFDEF UNIX}
  // rename(2) atomically replaces the destination
  if renamefile(tmpname, filename) = false then
  begin
    sysutils.deletefile(tmpname);
    raiseexception(gerenamefile, tmpname);
  end;
  {$ELSE}
  // the destination cannot be overwritten: move the original aside first
  // and put it back if the new archive cannot take its place
  bakname := gettempfilename(extractfiledir(expandfilename(filename)), '');
  if renamefile(filename, bakname) = false then
  begin
    sysutils.deletefile(tmpname);
    raiseexception(gerenamefile, filename);
  end;
  if renamefile(tmpname, filename) = false then
  begin
    renamefile(bakname, filename);
    sysutils.deletefile(tmpname);
    raiseexception(gerenamefile, tmpname);
  end;
  sysutils.deletefile(bakname);
  {$ENDIF}
end;

{ gulp library class }

procedure TGulpLibrary.CheckCancelled;
begin
  if Assigned(FOnCancel) then
    if FOnCancel() then
      raise EGulpCancelled.Create('Operation cancelled.');
end;

procedure TGulpLibrary.Progress(const Phase: String; Current, Total: Int64);
begin
  CheckCancelled;
  if Assigned(FOnProgress) then FOnProgress(Phase, Current, Total);
  CheckCancelled;
end;

function tgulplibrary.libmove(instrm, outstrm: tstream; size: int64): tsha1digest;
var
  buffer:  array[0..$FFFF] of byte;
  context: tsha1context;
  readed:  longint;
  total: Int64;
begin
  total := size;
  sha1init(context);
  while size > 0 do
  begin
    Progress('Processing file data', total - size, total);
    readed := instrm.read(buffer, min(sizeof(buffer), size));
    if readed = 0 then
      raiseexception(gereadstream, '003012');
    sha1update(context, buffer, readed);
    outstrm.write(buffer, readed);
    dec(size, readed);
  end;
  sha1final(context, result);
  Progress('Processing file data', total, total);
end;

function tgulplibrary.librestore(instrm: tstream; p: pgulpitem): boolean;
var
  outpath: rawbytestring;
  outsize: int64;

  // The data is written to a temporary file in the same directory, which
  // replaces the existing item only when the checksum matches: on failure
  // the existing item is left untouched and no partial file remains.
  function librestorefile(instrm: tstream; p: pgulpitem): boolean; inline;
  var
    outstrm: tstream;
    tmpname: rawbytestring;
  begin
    result := false;
    instrm.seek(p^.offset1, sobeginning);
    tmpname := gettempfilename(extractfiledir(expandfilename(p^.name)), '');
    try
      outstrm := tfilestream.create(tmpname, fmcreate);
    except
      showwarning(format(geopenstream, [p^.name]));
      outstrm := nil;
    end;

    if assigned(outstrm) then
    begin
      try
        try
          outsize := p^.offset2 - p^.offset1;
          if not sha1match(p^.checksum2, libmove(instrm, outstrm, outsize)) then
            raiseexception(gechecksum, '003016');
        finally
          outstrm.destroy;
        end;
      except
        sysutils.deletefile(tmpname);
        raise;
      end;

      gulpscanner.deleteany(p^.name);
      if renamefile(tmpname, p^.name) then
        result := true
      else
      begin
        sysutils.deletefile(tmpname);
        showwarning(format(geopenstream, [p^.name]));
      end;
    end;
  end;

begin
  result  := true;
  outpath := extractfiledir(p^.name);
  if (outpath <> '') and (forcedirectories(outpath) = false) then
    raiseexception(gecreatepath, outpath);

  if issymlink(p^.attr) then
  begin
    {$IFDEF LINUX}
    gulpscanner.deleteany(p^.name);
    if setsymlink(p^.name, p^.linkname) <> 0 then
    begin
      showwarning(format(gerestorelink, [p^.name]));
      result := false;
    end;
    {$ELSE}
    {$IFDEF MSWINDOWS}
    result := librestorefile(instrm, p);
    {$ELSE}
    ...
    {$ENDIF}
    {$ENDIF}
  end else
  if isdirectory(p^.attr) then
  begin
    if issymlink(p^.name) then
      gulpscanner.deleteany(p^.name);

    if isdirectory(p^.name) = false then
    begin
      gulpscanner.deleteany(p^.name);
      if createdir(p^.name) = false then
      begin
        showwarning(format(gerestoredir, [p^.name]));
        result := false;
      end;
    end else
    begin
      {$IFDEF LINUX}
      if setmode(p^.name, s_irwxo or s_irwxg or s_irwxu) <> 0 then
        showwarning(format(gesetmode, [p^.name]));
      {$ELSE}
      {$IFDEF MSWINDOWS}
      if setattr(p^.name, l2sattr(p^.attr)) = -1 then
        showwarning(format(gesetmode, [p^.name]));
      {$ELSE}
      ...
      {$ENDIF}
      {$ENDIF}
    end;

  end else
  begin
    result := librestorefile(instrm, p);
  end;
end;

procedure tgulplibrary.librestore(p: pgulpitem);
begin
  {$IFDEF LINUX}
  if setuserid(p^.name, p^.userid) <> 0 then
    showwarning(format(gesetuserid, [p^.name]));

  if setgroupid(p^.name, p^.groupid) <> 0 then
    showwarning(format(gesetgroupid, [p^.name]));

  if settimeutc(p^.name, p^.mtime) <> 0 then
    showwarning(format(gesetdatetime, [p^.name]));

  // permissions of a symbolic link are not used on Linux
  if issymlink(p^.attr) = false then
    if setmode(p^.name, l2smode(p^.mode)) <> 0 then
      showwarning(format(gesetmode, [p^.name]));
  {$ELSE}
  {$IFDEF MSWINDOWS}
  if setattr(p^.name, l2sattr(p^.attr)) <> 0 then
    showwarning(format(gesetattributes, [p^.name]));

  if settimeutc(p^.name, p^.mtime) <> 0 then
    showwarning(format(gesetdatetime, [p^.name]));
  {$ELSE}
  ...
  {$ENDIF}
  {$ENDIF}
end;

procedure tgulplibrary.libwrite(outstrm: tstream; p: pgulpitem);
begin
  outstrm.write(gulpmarker, sizeof(gulpmarker));

  outstrm.writeansistring(p^.name);

  outstrm.write(p^.flags, sizeof(p^.flags));
  outstrm.write(p^.mtime, sizeof(p^.mtime));
  outstrm.write(p^.stime, sizeof(p^.stime));
  outstrm.write(p^.attr,  sizeof(p^.attr));
  outstrm.write(p^.mode,  sizeof(p^.mode));
  outstrm.write(p^.size,  sizeof(p^.size));

  outstrm.writeansistring(p^.linkname);

  outstrm.write(p^.userid,  sizeof(p^.userid));
  outstrm.write(p^.groupid, sizeof(p^.groupid));

  outstrm.writeansistring(p^.username);
  outstrm.writeansistring(p^.groupname);
  outstrm.writeansistring(p^.comment);

  outstrm.write(p^.offset1,   sizeof(p^.offset1));
  outstrm.write(p^.offset2,   sizeof(p^.offset2));
  outstrm.write(p^.checksum1, sizeof(p^.checksum1));
  outstrm.write(p^.checksum2, sizeof(p^.checksum2));
end;

procedure tgulplibrary.libwrite(outstrm: tstream; list: tgulplist);
var
  i:      longint;
  instrm: tstream;
  size:   int64;
begin
  if list.count > 0 then
  begin
    size := outstrm.seek(0, soend);
    try
    for i := 0 to list.count - 1 do
    begin
      Progress('Writing archive headers', i, list.count);
      libwrite(outstrm, list[i]);
    end;

    for i := 0 to list.count - 1 do
      if gfadd in list[i]^.flags then
      begin
        {$IFDEF LINUX}
        if issymlink(list[i]^.attr) = false then
          if isdirectory(list[i]^.attr) = false then
        {$ELSE}
        {$IFDEF MSWINDOWS}
          if isdirectory(list[i]^.attr) = false then
        {$ELSE}
        ...
        {$ENDIF}
        {$ENDIF}
        begin
          list[i]^.offset1 := outstrm.position;
          try
            instrm := tfilestream.create(list[i]^.name, fmopenread or fmsharedenywrite);
          except
            raiseexception(geopenstream, list[i]^.name);
          end;
          try
            list[i]^.checksum2 := libmove(instrm, outstrm, list[i]^.size);
          finally
            instrm.destroy;
          end;
          list[i]^.offset2 := outstrm.position;
        end;
      end;

    outstrm.seek(size, sobeginning);
    include(list[list.count - 1]^.flags, gfclose);
    for i := 0 to list.count - 1 do
    begin
      Progress('Finalizing archive headers', i, list.count);
      list[i]^.checksum1 := itemgetdigest(list[i]);
      libwrite(outstrm, list[i]);
    end;
    outstrm.seek(0, soend);
    except
      // rollback: drop the incomplete update
      outstrm.size := size;
      outstrm.seek(size, sobeginning);
      raise;
    end;
  end;
end;

function tgulplibrary.libread(instrm: tstream; p: pgulpitem): pgulpitem;
var
  marker: tsha1digest;
begin
  result := itemclear(p);
  marker := nullmarker;
  instrm.read(marker, sizeof(marker));
  if not sha1match(marker, gulpmarker)then
    raiseexception(gewrongmarker, '003002');

  p^.name := instrm.readansistring;

  instrm.read(p^.flags, sizeof(p^.flags));
  instrm.read(p^.mtime, sizeof(p^.mtime));
  instrm.read(p^.stime, sizeof(p^.stime));
  instrm.read(p^.attr,  sizeof(p^.attr));
  instrm.read(p^.mode,  sizeof(p^.mode));
  instrm.read(p^.size,  sizeof(p^.size));

  p^.linkname := instrm.readansistring;

  instrm.read(p^.userid,  sizeof(p^.userid));
  instrm.read(p^.groupid, sizeof(p^.groupid));

  p^.username  := instrm.readansistring;
  p^.groupname := instrm.readansistring;
  p^.comment   := instrm.readansistring;

  instrm.read(p^.offset1,   sizeof(p^.offset1));
  instrm.read(p^.offset2,   sizeof(p^.offset2));
  instrm.read(p^.checksum1, sizeof(p^.checksum1));
  instrm.read(p^.checksum2, sizeof(p^.checksum2));

  if not sha1match(p^.checksum1, itemgetdigest(p)) then
    raiseexception(gebrokenarchive, '003007');

  if (([] = p^.flags)) or (([gfclose] = p^.flags)) then
    raiseexception(gewrongflag, '004001');
  if ((gfdelete in p^.flags)) and ((gfadd in p^.flags)) then
    raiseexception(gewrongflag, '003003');
  //if (p^.offset2 - p^.offset1 <> p^.size) then
  //  raiseexception(gebrokenarchive, '003004');

  dodirseparators(p^.linkname);
  dodirseparators(p^.name);
end;

procedure tgulplibrary.libread(instrm: tstream; list: tgulplist);
var
  p:       pgulpitem;
  offset:  int64    = 0;
  size:    int64    = 0;
  version: longword = 1;
begin
  size := instrm.size;
          instrm.seek(0, sobeginning);
  p    := new(pgulpitem);
  while offset < size do
  begin
    libread(instrm, p)^.version := version;
    inc(offset, itemgetsize(p));
    inc(offset, p^.offset2 - p^.offset1);

    if gfclose in p^.flags then
    begin
      if instrm.seek(offset, sobeginning) <> offset then
        raiseexception(gereadarchive, '003008');
      inc(version);
    end;

    if list.add(p) = -1 then
      raiseexception(geduplicates, '003009');
    p := new(pgulpitem);
  end;
  dispose(p);
  // number of complete updates in the archive
  flastversion := version - 1;
  if offset <> size then
    raiseexception(gebrokenarchive, '003011');
  Progress('Reading archive', size, size);
end;

procedure tgulplibrary.libread(instrm: tstream; list: tgulplist; untilversion: longword);
var
  i:       longint;
  p:       pgulpitem;
  offset:  int64    = 0;
  size:    int64    = 0;
  version: longword = 1;
begin
  size := instrm.size;
          instrm.seek(0, sobeginning);
  p    := new(pgulpitem);
  while offset < size do
  begin
    libread(instrm, p)^.version := version;
    inc(offset, itemgetsize(p));
    inc(offset, p^.offset2 - p^.offset1);

    if gfclose in p^.flags then
    begin
      if instrm.seek(offset, sobeginning) <> offset then
        raiseexception(gereadarchive, '003018');
      inc(version);
    end;

    if p^.version <= untilversion then
    begin

      if (gfdelete in p^.flags) or
         (gfadd    in p^.flags) then
      begin
        i := list.find(p);
        if i <> -1 then
        begin
          dispose(list[i]);
          list.delete(i);
        end;
      end;

      if (gfadd in p^.flags) then
      begin
        if list.add(p) = -1 then
          raiseexception(geduplicates, '003010');
        p := new(pgulpitem);
      end;

    end;
  end;
  dispose(p);
  // number of complete updates in the archive
  flastversion := version - 1;
  if offset <> size then
    raiseexception(gebrokenarchive, '003014');
  Progress('Reading archive', size, size);
end;

function tgulplibrary.libnew1(const filename: rawbytestring; stimeutc: tdatetime): pgulpitem;
begin
  result        := itemclear(new(pgulpitem));
  result^.name  := filename;
  result^.flags := [gfdelete];
  result^.stime := stimeutc;
end;

function tgulplibrary.libnew2(const filename: rawbytestring; stimeutc: tdatetime): pgulpitem;
begin
  result           := itemclear(new(pgulpitem));
  result^.name     := filename;
  result^.flags    := [gfadd];
  result^.stime    := stimeutc;
  result^.mtime    := gettimeutc(filename);
  result^.attr     := s2lattr(getattr(filename));
  result^.mode     := s2lmode(getmode(filename));
  {$IFDEF LINUX}
  if issymlink(result^.attr) then
    result^.linkname := getsymlink(result^.name)
  else
    if isdirectory(result^.attr) then
      result^.size := 0
    else
      result^.size := getsize(filename);
  {$ELSE}
  {$IFDEF MSWINDOWS}
  if isdirectory(result^.attr) then
    result^.size   := 0
  else
    result^.size   := getsize(filename);
  {$ELSE}
  ...
  {$ENDIF}
  {$ENDIF}
  result^.userid   := getuserid(filename);
  result^.groupid  := getgroupid(filename);
end;

procedure tgulplibrary.libappend(list: tgulplist; p: pgulpitem);
begin
  if list.add(p) = -1 then
    raiseexception(geduplicates, '003019');
end;

function tgulplibrary.libfind(list: tgulplist; const filename: rawbytestring): longint;
var
  p: pgulpitem;
begin
  p        := itemclear(new(pgulpitem));
  p^.name  := filename;
  p^.flags := [gfdelete];
  result   := list.find(p);
  dispose(p);
end;

// True if the item on disk differs from the archived one: type,
// last-modified date, size, permissions or symbolic link target.
function tgulplibrary.libchanged(const filename: rawbytestring; p: pgulpitem): boolean;
var
  attr: longint;
begin
  attr := getattr(filename);
  result := (issymlink(attr)   <> issymlink(p^.attr))   or
            (isdirectory(attr) <> isdirectory(p^.attr)) or
            (comparedatetime(gettimeutc(filename), p^.mtime) <> 0);

  if (result = false) and isregular(attr) then
    result := getsize(filename) <> p^.size;
  {$IFDEF LINUX}
  if (result = false) then
    result := s2lmode(getmode(filename)) <> p^.mode;
  if (result = false) and issymlink(attr) then
    result := getsymlink(filename) <> p^.linkname;
  {$ELSE}
  {$IFDEF MSWINDOWS}
  if (result = false) then
    result := s2lattr(attr) <> p^.attr;
  {$ELSE}
  ...
  {$ENDIF}
  {$ENDIF}
end;

procedure tgulplibrary.libclear(list: tgulplist);
begin
  while list.count > 0 do
  begin
    dispose(list[0]);
    list.delete(0);
  end;
end;

{ tgulpapplication class }

constructor tgulpapplication.create;
begin
  inherited create;
  fexclude := trawbytestringlist.create;
  finclude := trawbytestringlist.create;
  FRestoreSelection := TRawByteStringList.Create;
  reset;
end;

destructor tgulpapplication.destroy;
begin
  reset;
  fexclude.destroy;
  finclude.destroy;
  FRestoreSelection.Free;
  inherited destroy;
end;

procedure tgulpapplication.reset;
begin
  fexclude.clear;
  fexcludeattr  := 0;
  fexcludemode  := 0;
  finclude.clear;
  FRestoreSelection.Clear;
  fforcepath    := false;
  fnodelete     := false;
  fonlyversion  := 0;
  FViewLimit    := 0;
  if assigned(fpipe) then
    fpipe.clear;
  fstimeutc     := recodemillisecond(utcnow, 0);
  fterminated   := true;
  funtilversion := $ffffffff;
end;

procedure tgulpapplication.sync(const filename: rawbytestring);
var
  i, j:  longint;
  list1: tgulplist;
  list2: tgulplist;
  scan:  tscanner;
  size:  int64 = 0;
  strm:  tstream;
  archivepath: rawbytestring;
begin
  fterminated := false;
  list1 := nil;
  list2 := nil;
  scan := nil;
  strm := nil;
  try
    showmessage1(gulpdescription);
    showmessage1(format(gmsync, [filename]));

    if fileexists(filename) = TRUE then
      strm := tfilestream.create(filename, fmopenreadwrite or fmsharedenywrite)
    else
      strm := tfilestream.create(filename, fmcreate);
    list1 := tgulplist.create(@compare40);
    libread(strm, list1, $ffffffff);
    size := strm.seek(0, soend);

    scan := tscanner.create;
    // a directory pattern includes its content, also when the directory
    // exists only in the archive (so its deletion is fully recorded)
    for i := finclude.count - 1 downto 0 do
      if isarchiveddir(list1, finclude[i]) then
        finclude.add(includetrailingpathdelimiter(finclude[i]) + '*');
    if finclude.count = 0 then
      finclude.add('*');
    for i := finclude.count - 1 downto 0 do
    begin
      if (fforcepath = FALSE) and (isabsolutepath(finclude[i]) = TRUE) then
        raiseexception(geabsolutepath, '003021');
      Progress('Scanning source paths', finclude.count - 1 - i, finclude.count);
      scan.add(finclude[i]);
    end;

    for i := fexclude.count - 1 downto 0 do
      if isarchiveddir(list1, fexclude[i]) then
        fexclude.add(includetrailingpathdelimiter(fexclude[i]) + '*');
    fexclude.add(filename);
    // never archive the archive itself, whatever form its path was given in
    archivepath := expandfilename(filename);
    for i := scan.count - 1 downto 0 do
      if isexcluded(scan[i]) or (expandfilename(scan[i]) = archivepath) then
        scan.delete(i);

    list2 := tgulplist.create(@compare42);
    if fnodelete = false then
      for i := 0 to list1.count - 1 do
        // only items within the include patterns and not excluded can be
        // marked as deleted
        if isincluded(list1[i]) and (isexcluded(list1[i]) = false) and
           (scan.find(list1[i]^.name) = -1) then
        begin
          showmessage2(format(gmdeleteitem, [list1[i]^.name]));
          libappend(list2, libnew1(list1[i]^.name, fstimeutc));
        end;

    for i := 0 to scan.count - 1 do
    begin
      Progress('Comparing source files', i, scan.count);
      // skip unreadable files: they will be retried at the next sync
      if isreadable(scan[i]) = false then
      begin
        showwarning(format(geopenstream, [scan[i]]));
        continue;
      end;

      j := libfind(list1, scan[i]);
      if j = -1 then
      begin;
        showmessage2(format(gmsyncitem, [scan[i]]));
        libappend(list2, libnew2(scan[i], fstimeutc));
      end else
      if libchanged(scan[i], list1[j]) then
      begin
        showmessage2(format(gmsyncitem, [scan[i]]));
        libappend(list2, libnew1(scan[i], fstimeutc));
        libappend(list2, libnew2(scan[i], fstimeutc));
      end;
    end;
    CheckCancelled;
    libwrite(strm, list2);

  finally
    if assigned(list1) then libclear(list1);
    if assigned(list2) then libclear(list2);
    freeandnil(list1);
    freeandnil(list2);
    freeandnil(scan);
    freeandnil(strm);
    fterminated := true;
  end;

  showmessage1(format(gmsyncfinish, [getsize(filename) - size]));
  fterminated := true;
end;

procedure tgulpapplication.restore(const filename: rawbytestring);
var
  i, j:  longint;
  list1: tgulplist;
  list2: tgulplist;
  p:     pgulpitem;
  scan:  tscanner;
  archivepath: rawbytestring;
  itempath:    rawbytestring;
  size:  int64 = 0;
  strm:  tstream;
  SelectedNames, SelectedDirs: TRawByteStringList;

  function InRestoreScope(const Name: RawByteString): Boolean;
  var
    Path, Parent: RawByteString;
  begin
    if SelectedNames = nil then Exit(isincluded(Name));
    if SelectedNames.Find(Name) >= 0 then Exit(True);
    Path := Name;
    repeat
      Parent := ExtractFileDir(Path);
      if (Parent = '') or (Parent = Path) then Break;
      if SelectedDirs.Find(Parent) >= 0 then Exit(True);
      Path := Parent;
    until False;
    Result := False;
  end;
begin
  SelectedNames := nil;
  SelectedDirs := nil;
  fterminated := false;
  list1 := nil;
  list2 := nil;
  scan := nil;
  strm := nil;
  try
    showmessage1(gulpdescription);
    showmessage1(format(gmrestore, [filename]));

    strm  := tfilestream.create(filename, fmopenread or fmsharedenywrite);
    archivepath := expandfilename(filename);
    list1 := tgulplist.create(@compare40);
    list2 := tgulplist.create(@compare40);
    if funtilversion = 0 then
      funtilversion := $ffffffff;
    libread(strm, list1, funtilversion);

    scan := tscanner.create;
    scan.add('*');
    if FRestoreSelection.Count > 0 then
    begin
      // Resolve against this snapshot before deleting anything. An empty
      // resolved set still means selective restore, never a full restore.
      SelectedNames := TRawByteStringList.Create;
      SelectedDirs := TRawByteStringList.Create;
      for i := 0 to FRestoreSelection.Count - 1 do
      begin
        j := libfind(list1, FRestoreSelection[i]);
        if j < 0 then Continue;
        SelectedNames.Add(list1[j]^.name);
        if isdirectory(list1[j]^.attr) then SelectedDirs.Add(list1[j]^.name);
      end;
    end else
    begin
      for i := finclude.count - 1 downto 0 do
      begin
        j := libfind(list1, finclude[i]);
        if j <> -1 then
          if isdirectory(list1[j]^.attr) then
            finclude.add(includetrailingpathdelimiter(finclude[i]) + '*');
      end;
      if finclude.count = 0 then finclude.add('*');
    end;

    for i := fexclude.count - 1 downto 0 do
    begin
      j := libfind(list1, fexclude[i]);
      if j <> -1 then
        if isdirectory(list1[j]^.attr) then
          fexclude.add(includetrailingpathdelimiter(fexclude[i]) + '*');
    end;
    fexclude.add(filename);

    if fnodelete = false then
      for i := scan.count - 1 downto 0 do
      begin
        Progress('Checking destination deletions', scan.count - 1 - i, scan.count);
        // never delete the archive, a directory containing it, or excluded paths
        itempath := expandfilename(scan[i]);
        if (itempath = archivepath) or
           (pos(includetrailingpathdelimiter(itempath), archivepath) = 1) or
           filenamematch(scan[i], fexclude) then continue;

        // only paths within the requested include patterns are candidates
        if not InRestoreScope(scan[i]) then continue;

        j := libfind(list1, scan[i]);
        if (j = -1) then
        begin
          showmessage2(format(gmdeleteitem, [scan[i]]));
          deleteany(scan[i]);
        end;
      end;

    for i := 0 to list1.count - 1 do
    begin
      Progress('Restoring entries', i, list1.count);
      p := list1[i];
      if InRestoreScope(p^.name) and (isexcluded(p) = false) then
      begin
        j := scan.find(p^.name);
        if (j = -1) or libchanged(scan[j], p) then
        begin
          showmessage2(format(gmrestoreitem, [p^.name]));
          // apply metadata only to items that have been actually restored
          if librestore(strm, p) then
          begin
            inc(size, p^.offset2 - p^.offset1);
            list2.add(p);
          end;
        end;
      end;
    end;

  finally
    SelectedDirs.Free;
    SelectedNames.Free;
    // Complete metadata for already restored entries even after cancellation.
    if Assigned(list2) then
      while list2.count > 0 do
      begin
        librestore(list2[0]);
        list2.delete(0);
      end;
    if assigned(list1) then libclear(list1);
    freeandnil(list1);
    freeandnil(list2);
    freeandnil(scan);
    freeandnil(strm);
    fterminated := true;
  end;

  showmessage1(format(gmrestorefinish, [size]));
  fterminated := true;
end;

procedure tgulpapplication.check(const filename: rawbytestring);
var
  i:        longint;
  list1:    tgulplist;
  null:     tstream;
  strm:     tstream;
  strmsize: int64;
begin
  fterminated := false;
  list1 := nil;
  null := nil;
  strm := nil;
  try
    showmessage1(gulpdescription);
    showmessage1(format(gmcheck, [filename]));

    strm  := tfilestream.create(filename, fmopenread or fmsharedenywrite);
    list1 := tgulplist.create(@compare41);
    libread(strm, list1);

    null := tnullstream.create;
    for i := 0 to list1.count - 1 do
    begin
      Progress('Checking archive entries', i, list1.count);
      showmessage2(format(gmcheckitem, [list1[i]^.name]));
      if (list1[i]^.offset2 > list1[i]^.offset1) then
      begin
        strm.seek  (list1[i]^.offset1, sobeginning);
        strmsize := list1[i]^.offset2 - list1[i]^.offset1;

        if not sha1match(list1[i]^.checksum2, libmove(strm, null, strmsize)) then
          raiseexception(gechecksum, '004050');
      end;
    end;

  finally
    if assigned(list1) then libclear(list1);
    freeandnil(list1);
    freeandnil(null);
    freeandnil(strm);
    fterminated := true;
  end;

  showmessage1(format(gmcheckfinish, [getsize(filename)]));
  fterminated := true;
end;

procedure tgulpapplication.fix(const filename: rawbytestring);
var
  p:      pgulpitem;
  offset: int64 = 0;
  size:   int64 = 0;
  strm:   tstream;
begin
  fterminated := false;
  strm := nil;
  try
    showmessage1(gulpdescription);
    showmessage1(format(gmfix, [filename]));

    strm := tfilestream.create(filename, fmopenreadwrite or fmsharedenywrite);
    p := new(pgulpitem);
    try
      while true do
      begin
        libread(strm, p);
        inc(offset, itemgetsize(p));
        inc(offset, p^.offset2 - p^.offset1);

        showmessage2(format(gmfixitem, [p^.name]));
        if gfclose in p^.flags then
        begin
          if strm.seek(offset, sobeginning) <> offset then
            raiseexception(gereadarchive, '003020');
          size := offset;
        end;
      end;
    except
    end;
    dispose(p);
    // The scan catches malformed input; cancellation must not be swallowed by it.
    Progress('Repairing archive', size, strm.size);
    strm.seek(0, soend);
    offset := strm.size - size;

    if size > 0 then
      strm.size := size
    else
      raise exception.createfmt(gereadarchive, ['003015']);
  finally
    freeandnil(strm);
    fterminated := true;
  end;

  showmessage1(format(gmfixfinish, [offset]));
  fterminated := true;
end;

procedure tgulpapplication.purge(const filename: rawbytestring);
var
  i:       longint;
  list1:   tgulplist;
  p:       pgulpitem;
  size:    int64;
  instrm:  tstream;
  outstrm: tstream;
  outname: rawbytestring;
begin
  fterminated := false;
  showmessage1(gulpdescription);
  showmessage1(format(gmpurge, [filename]));

  instrm  := nil;
  list1   := nil;
  outstrm := nil;
  try
    instrm := tfilestream.create(filename, fmopenread or fmsharedenywrite);
    list1  := tgulplist.create(@compare40);
    libread(instrm, list1, $ffffffff);

    // the temporary file must be in the same directory as the archive, so it
    // can be renamed over it (extractfiledir('') would select the system temp)
    outname := gettempfilename(extractfiledir(expandfilename(filename)), '');
    outstrm := tfilestream.create(outname, fmcreate);
    try
    if list1.count > 0 then
    begin
      for i := 0 to list1.count - 1 do
        libwrite(outstrm, list1[i]);

      for i := 0 to list1.count - 1 do
      begin
        Progress('Compacting archive entries', i, list1.count);
        p := list1[i];
        system.exclude(p^.flags, gfclose);
        if (p^.offset2 > p^.offset1) then
        begin
          showmessage2(format(gmmoveitem, [p^.name]));
          instrm.seek(p^.offset1, sobeginning);
          size := p^.offset2 - p^.offset1;

          p^.offset1 := outstrm.position;
          libmove(instrm, outstrm, size);
          p^.offset2 := outstrm.position;
        end;
      end;

      outstrm.seek(0, sobeginning);
      system.include(list1[list1.count - 1]^.flags, gfclose);
      for i := 0 to list1.count - 1 do
      begin
        list1[i]^.checksum1 := itemgetdigest(list1[i]);
        libwrite(outstrm, list1[i]);
      end;
      outstrm.seek(0, soend);
    end;
    size := instrm.size - outstrm.size;
    CheckCancelled;
    except
      // keep the original archive untouched and remove the temporary file
      freeandnil(outstrm);
      sysutils.deletefile(outname);
      raise;
    end;

    libclear  (list1);
    freeandnil(list1);
    freeandnil(instrm);
    freeandnil(outstrm);
    replacefile(outname, filename);
  finally
    if assigned(list1) then libclear(list1);
    freeandnil(list1);
    freeandnil(instrm);
    freeandnil(outstrm);
    fterminated := true;
  end;

  showmessage1(format(gmpurgefinish, [size]));
  fterminated := true;
end;

procedure tgulpapplication.list(const filename: rawbytestring);
var
  c:     longint = 0;
  i, j:  longint;
  list1: tgulplist;
  p:     pgulpitem;
  strm:  tstream;
begin
  fterminated := false;
  list1 := nil;
  strm := nil;
  try
    showmessage1(gulpdescription);
    showmessage1(format(gmlist, [filename]));

    strm := tfilestream.create(filename, fmopenread or fmsharedenywrite);
    if fonlyversion > 0 then
    begin
      list1 := tgulplist.create(@compare41);
      libread(strm, list1);
    end else
      if funtilversion > 0 then
      begin
        list1 := tgulplist.create(@compare40);
        libread(strm, list1, funtilversion);
      end else
      begin
        list1 := tgulplist.create(@compare41);
        libread(strm, list1);
      end;

    for i := finclude.count - 1 downto 0 do
    begin
      j := libfind(list1, finclude[i]);
      if j <> -1 then
        if isdirectory(list1[j]^.attr) then
          finclude.add(includetrailingpathdelimiter(finclude[i]) + '*');
    end;
    if finclude.count = 0 then
      finclude.add('*');

    for i := fexclude.count - 1 downto 0 do
    begin
      j := libfind(list1, fexclude[i]);
      if j <> -1 then
        if isdirectory(list1[j]^.attr) then
          fexclude.add(includetrailingpathdelimiter(fexclude[i]) + '*');
    end;

    c := 0;
    j := 0;
    for i := 0 to list1.count - 1 do
    begin
      p := list1[i];
      if isincluded(p) and (isexcluded(p) = false) then
        if fonlyversion = 0 then
        begin
          showitem(tobject(p));
          inc(c);
        end else
          // Keep the change history for --only, but also respect --until.
          // Zero retains its existing meaning of unrestricted history.
          if (p^.version = fonlyversion) and
             ((funtilversion = 0) or (p^.version <= funtilversion)) then
          begin
            showitem(p);
            inc(c);
          end;
    end;

  finally
    if assigned(list1) then libclear(list1);
    freeandnil(list1);
    freeandnil(strm);
    fterminated := true;
  end;

  showmessage1(format(gmlistfinish, [c]));
  showmessage1(format(gmlistlastversion, [flastversion]));
  fterminated := true;
end;

procedure tgulpapplication.view(const filename: rawbytestring);
var
  c:     longint = 0;
  i, j:  longint;
  list1: tgulplist;
  p:     pgulpitem;
  strm:  tstream;
begin
  fterminated := false;
  list1 := nil;
  strm := nil;
  try
    showmessage1(gulpdescription);
    showmessage1(format(gmview, [filename]));

    strm := tfilestream.create(filename, fmopenread or fmsharedenywrite);
    if fonlyversion > 0 then
    begin
      list1 := tgulplist.create(@compare41);
      libread(strm, list1);
    end else
      if funtilversion > 0 then
      begin
        list1 := tgulplist.create(@compare40);
        libread(strm, list1, funtilversion);
      end else
      begin
        list1 := tgulplist.create(@compare41);
        libread(strm, list1);
      end;

    for i := finclude.count - 1 downto 0 do
    begin
      j := libfind(list1, finclude[i]);
      if j <> -1 then
        if isdirectory(list1[j]^.attr) then
          finclude.add(includetrailingpathdelimiter(finclude[i]) + '*');
    end;
    if finclude.count = 0 then
      finclude.add('*');

    for i := fexclude.count - 1 downto 0 do
    begin
      j := libfind(list1, fexclude[i]);
      if j <> -1 then
        if isdirectory(list1[j]^.attr) then
          fexclude.add(includetrailingpathdelimiter(fexclude[i]) + '*');
    end;

    c := 0;
    j := 0;
    for i := 0 to list1.count - 1 do
    begin
      p := list1[i];
      if isincluded(p) and (isexcluded(p) = false) then
        if fonlyversion = 0 then
        begin

          strm.seek(p^.offset1, sobeginning);
          if assigned(fpipe) and (p^.offset2 > p^.offset1) then
          begin
            if (FViewLimit > 0) and
               (p^.offset2 - p^.offset1 > FViewLimit - fpipe.Size) then
              raise Exception.Create('Preview exceeds the size limit. Restore the file instead.');
            libmove(strm, fpipe, p^.offset2 - p^.offset1);
          end;

          inc(c);
        end else
          if p^.version = fonlyversion then
          begin

           strm.seek(p^.offset1, sobeginning);
           if assigned(fpipe) and (p^.offset2 > p^.offset1) then
           begin
             if (FViewLimit > 0) and
                (p^.offset2 - p^.offset1 > FViewLimit - fpipe.Size) then
               raise Exception.Create('Preview exceeds the size limit. Restore the file instead.');
             libmove(strm, fpipe, p^.offset2 - p^.offset1);
           end;

            inc(c);
          end;
    end;

  finally
    if assigned(list1) then libclear(list1);
    freeandnil(list1);
    freeandnil(strm);
    fterminated := true;
  end;

  showmessage1(format(gmlistfinish, [c]));
  showmessage1(format(gmlistlastversion, [flastversion]));
  fterminated := true;
end;

function tgulpapplication.isarchiveddir(list: tgulplist; const filename: rawbytestring): boolean;
var
  j: longint;
begin
  result := directoryexists(filename);
  if result = false then
  begin
    j := libfind(list, filename);
    result := (j <> -1) and isdirectory(list[j]^.attr);
  end;
end;

function tgulpapplication.isincluded(const filename: rawbytestring): boolean;
begin
  result := filenamematch(filename, finclude);
end;

function tgulpapplication.isincluded(const item: pgulpitem): boolean;
begin
  result := filenamematch(item^.name, finclude);
end;

function tgulpapplication.isexcluded(const item: pgulpitem): boolean;
begin
  result := filenamematch(item^.name, fexclude);
  if result = false then
  begin
    result := (l2sattr(item^.attr) and fexcludeattr <> 0) or
              (l2smode(item^.mode) and fexcludemode <> 0);
  end;
end;

function tgulpapplication.isexcluded(const filename: rawbytestring): boolean;
begin
  result := filenamematch(filename, fexclude);
  if result = false then
  begin
   result := (getattr(filename) and fexcludeattr <> 0) or
             (getmode(filename) and fexcludemode <> 0);
  end;

end;

end.
