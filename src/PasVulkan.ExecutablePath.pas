(******************************************************************************
 *                                 PasVulkan                                  *
 ******************************************************************************
 *                       Version see PasVulkan.Framework.pas                  *
 ******************************************************************************
 *                                zlib license                                *
 *============================================================================*
 *                                                                            *
 * Copyright (C) 2016-2027, Benjamin Rosseaux (benjamin@rosseaux.de)          *
 *                                                                            *
 * This software is provided 'as-is', without any express or implied          *
 * warranty. In no event will the authors be held liable for any damages      *
 * arising from the use of this software.                                     *
 *                                                                            *
 * Permission is granted to anyone to use this software for any purpose,      *
 * including commercial applications, and to alter it and redistribute it     *
 * freely, subject to the following restrictions:                             *
 *                                                                            *
 * 1. The origin of this software must not be misrepresented; you must not    *
 *    claim that you wrote the original software. If you use this software    *
 *    in a product, an acknowledgement in the product documentation would be  *
 *    appreciated but is not required.                                        *
 * 2. Altered source versions must be plainly marked as such, and must not be *
 *    misrepresented as being the original software.                          *
 * 3. This notice may not be removed or altered from any source distribution. *
 *                                                                            *
 ******************************************************************************
 *                  General guidelines for code contributors                  *
 *============================================================================*
 *                                                                            *
 * 1. Make sure you are legally allowed to make a contribution under the zlib *
 *    license.                                                                *
 * 2. The zlib license header goes at the top of each source file, with       *
 *    appropriate copyright notice.                                           *
 * 3. This PasVulkan wrapper may be used only with the PasVulkan-own Vulkan   *
 *    Pascal header.                                                          *
 * 4. After a pull request, check the status of your pull request on          *
      http://github.com/BeRo1985/pasvulkan                                    *
 * 5. Write code which's compatible with Delphi >= 2009 and FreePascal >=     *
 *    3.1.1                                                                   *
 * 6. Don't use Delphi-only, FreePascal-only or Lazarus-only libraries/units, *
 *    but if needed, make it out-ifdef-able.                                  *
 * 7. No use of third-party libraries/units as possible, but if needed, make  *
 *    it out-ifdef-able.                                                      *
 * 8. Try to use const when possible.                                         *
 * 9. Make sure to comment out writeln, used while debugging.                 *
 * 10. Make sure the code compiles on 32-bit and 64-bit platforms (x86-32,    *
 *     x86-64, ARM, ARM64, etc.).                                             *
 * 11. Make sure the code runs on all platforms with Vulkan support           *
 *                                                                            *
 ******************************************************************************)
// On Linux use the file backing this program's code, also when the dynamic loader was run directly.
// Neither argv[0] nor PATH establishes where the program may load a library from. Remember the path before
// any worker starts, and do not resolve it again in the crash reporter.
(*
// The file name of the running program, for everything found beside it (assets, libraries, crash logs). On Unix
// ParamStr(0) is what /proc/self/exe points to, and that is the dynamic loader itself where the program was started
// through it (for example "/lib64/ld-linux-x86-64.so.2 ./program", or a loader that stands in for another C library):
// then the program is taken from argv[0] instead, as the loader passes it on, relative to the current directory or
// searched along PATH, with its symbolic links resolved like those of /proc/self/exe. Everywhere else ParamStr(0).
*)
unit PasVulkan.ExecutablePath;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

interface

uses {$if defined(fpc) and defined(Unix)}
      BaseUnix,
     {$ifend}
     SysUtils,
     Classes,
     PasVulkan.Types;

// Recognizes common loader names. The name alone cannot identify the executable.
(*
// Whether the name (with or without its path) is that of a dynamic loader: "ld-" and then ".so" somewhere later, as in
// ld-linux-x86-64.so.2, ld-linux-aarch64.so.1, ld-linux.so.2 or ld-musl-x86_64.so.1
*)
function pvIsDynamicLoaderFileName(const aFileName:String):Boolean;

// A program argument as argv[0] has it, made into a file name: with a path delimiter relative to aCurrentDirectory
// (where it is not absolute), without one searched in the directories of aSearchPath (separated by the path
// separator, an empty entry is the current directory); empty where it is found nowhere
function pvResolveProgramArgument(const aArgument,aCurrentDirectory,aSearchPath:String):String;

// The file name of the running program (see the unit comment)
function pvExecutableFileName:String;

implementation

function pvIsDynamicLoaderFileName(const aFileName:String):Boolean;
(*
var Name:String;
    Position:TpvSizeInt;
begin
 Name:=ExtractFileName(aFileName);
 result:=false;
 if (length(Name)>3) and (Copy(Name,1,3)='ld-') then begin
  Position:=Pos('.so',Name);
  result:=Position>3;
 end;
end;
*)
var Name,Stem:String;
    Position:TpvSizeInt;

 function Version(const aText:String):Boolean;
 var Index:TpvSizeInt;
 begin
  result:=false;
  for Index:=1 to length(aText) do begin
   if aText[Index] in ['0'..'9'] then begin
    result:=true;
   end else if (aText[Index]='.') and result then begin
    result:=false;
   end else begin
    result:=false;
    exit;
   end;
  end;
 end;

begin
 result:=false;
 Name:=ExtractFileName(aFileName);
 Position:=Pos('.so',Name);
 if (Position<3) or ((Position+2<length(Name)) and
    ((Name[Position+3]<>'.') or not Version(Copy(Name,Position+4,length(Name))))) then begin
  exit;
 end;
 Stem:=Copy(Name,1,Position-1);
 result:=(Stem='ld') or (Stem='ld64') or (Stem='ld-linux') or (Stem='ld-elf') or (Stem='ld-elf32') or
         (Stem='ld-uClibc') or ((length(Stem)>9) and (Copy(Stem,1,9)='ld-linux-')) or
         ((length(Stem)>8) and (Copy(Stem,1,8)='ld-musl-')) or
         ((Copy(Stem,1,3)='ld-') and Version(Copy(Stem,4,length(Stem))));
end;

{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
function ResolveSymbolicLinks(const aFileName:String):String; forward;
{$ifend}

function pvResolveProgramArgument(const aArgument,aCurrentDirectory,aSearchPath:String):String;
var Directory,Candidate,Rest:String;
    Position:TpvSizeInt;

 function ResolveCandidate(const aName:String):String;
{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
 var Info:Stat;
 begin
  // The kernel must see the links before any '..' following them is interpreted.
  result:='';
  if (fpStat(RawByteString(aName),Info)=0) and fpS_ISREG(Info.st_mode) then begin
   if aName[1]='/' then begin
    result:=ResolveSymbolicLinks(aName);
   end else begin
    result:=ResolveSymbolicLinks(IncludeTrailingPathDelimiter(GetCurrentDir)+aName);
   end;
  end;
 end;
{$else}
 begin
  result:=ExpandFileName(aName);
 end;
{$ifend}

begin
 result:='';
 if length(aArgument)=0 then begin
  exit;
 end;
 if Pos(PathDelim,aArgument)>0 then begin
  if aArgument[1]=PathDelim then begin
// result:=ExpandFileName(aArgument);
   result:=ResolveCandidate(aArgument);
  end else begin
// result:=ExpandFileName(IncludeTrailingPathDelimiter(aCurrentDirectory)+aArgument);
   result:=ResolveCandidate(IncludeTrailingPathDelimiter(aCurrentDirectory)+aArgument);
  end;
 end else begin
  Rest:=aSearchPath;
  while true do begin
   Position:=Pos(PathSep,Rest);
   if Position>0 then begin
    Directory:=Copy(Rest,1,Position-1);
    Delete(Rest,1,Position);
   end else begin
    Directory:=Rest;
    Rest:='';
   end;
   if length(Directory)=0 then begin
    Directory:=aCurrentDirectory;
   end else if Directory[1]<>PathDelim then begin
    Directory:=IncludeTrailingPathDelimiter(aCurrentDirectory)+Directory;
   end;
// Candidate:=ExpandFileName(IncludeTrailingPathDelimiter(Directory)+aArgument);
   Candidate:=ResolveCandidate(IncludeTrailingPathDelimiter(Directory)+aArgument);
   if FileExists(Candidate) then begin
    result:=Candidate;
    exit;
   end;
   if Position=0 then begin
    break;
   end;
  end;
 end;
end;

{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
// An absolute file name with every symbolic link in it resolved, as /proc/self/exe gives it; the name as it is where a
// link cannot be read
function ResolveSymbolicLinks(const aFileName:String):String;
const MaximumLinks=64;
var Pending,Component,Target:RawByteString;
    Position,CountLinks:TpvSizeInt;
    Info:Stat;
begin
 result:='';
 Pending:=RawByteString(aFileName);
 CountLinks:=0;
 while length(Pending)>0 do begin
  // The next component of what is left
  while (length(Pending)>0) and (Pending[1]='/') do begin
   Delete(Pending,1,1);
  end;
  if length(Pending)=0 then begin
   break;
  end;
  Position:=Pos('/',Pending);
  if Position>0 then begin
   Component:=Copy(Pending,1,Position-1);
   Delete(Pending,1,Position-1);
  end else begin
   Component:=Pending;
   Pending:='';
  end;
  if Component='.' then begin
   continue;
  end;
  if Component='..' then begin
   Position:=LastDelimiter('/',result);
   if Position>0 then begin
    result:=Copy(result,1,Position-1);
   end;
   continue;
  end;
  result:=result+'/'+String(Component);
  if (fpLStat(RawByteString(result),Info)=0) and fpS_ISLNK(Info.st_mode) then begin
   inc(CountLinks);
   Target:=fpReadLink(RawByteString(result));
   if (CountLinks>MaximumLinks) or (length(Target)=0) then begin
    result:=aFileName;
    exit;
   end;
   // The link in place of its component: an absolute target starts again at the root, a relative one goes on from
   // the directory the link is in
   Position:=LastDelimiter('/',result);
   result:=Copy(result,1,Position-1);
   if Target[1]='/' then begin
    result:='';
   end;
   Pending:=Target+'/'+Pending;
  end;
 end;
 if length(result)=0 then begin
  result:='/';
 end;
end;
{$ifend}

{$if defined(fpc) and defined(Linux) and not defined(Android)}
// /proc/self/exe can name the interpreter. The address of this unit in the program identifies the right
// file even if the interpreter has been renamed. A library must not report itself as the program.
function LinuxProgramFileName:String;
var Handle:THandle;
    Buffer:array[0..4095] of AnsiChar;
    Count,Index,Start:TpvSizeInt;
    Line,Chunk:RawByteString;
    Address:TpvUInt64;

 function ContainsAddress(const aLine:RawByteString):Boolean;
 var Dash,Space:TpvSizeInt;
     First,Limit:TpvUInt64;
     Code:TpvInt32;
 begin
  result:=false;
  Dash:=Pos('-',aLine);
  Space:=Pos(' ',aLine);
  if (Dash<2) or (Space<=(Dash+1)) then begin
   exit;
  end;
  Val('$'+Copy(aLine,1,Dash-1),First,Code);
  if (Code<>0) or (Address<First) then begin
   exit;
  end;
  Val('$'+Copy(aLine,Dash+1,Space-Dash-1),Limit,Code);
  result:=(Code=0) and (Address<Limit);
 end;

begin
 // The string overload reads up to PATH_MAX. ParamStr(0) in the Linux RTL holds only 255 bytes.
 result:=String(fpReadLink('/proc/self/exe'));
 if length(result)=0 then begin
  result:=ParamStr(0);
 end;
 if IsLibrary then begin
  exit;
 end;
 Address:=TpvPtrUInt(@pvExecutableFileName);
 Handle:=FileOpen('/proc/self/maps',fmOpenRead or fmShareDenyNone);
 if Handle<>THandle(-1) then begin
  try
   Line:='';
   repeat
    Count:=FileRead(Handle,Buffer[0],SizeOf(Buffer));
    Start:=0;
    for Index:=0 to Count-1 do begin
     if Buffer[Index]=#10 then begin
      SetString(Chunk,@Buffer[Start],Index-Start);
      Line:=Line+Chunk;
      if ContainsAddress(Line) then begin
       Start:=Pos('/',Line);
       // maps escapes a newline as \012, indistinguishable from that literal sequence.
       if (Start>0) and (Pos('\012',Line)=0) then begin
        result:=String(Copy(Line,Start,length(Line)));
       end;
       exit;
      end;
      Start:=Index+1;
      Line:='';
     end;
    end;
    if Start<Count then begin
     SetString(Chunk,@Buffer[Start],Count-Start);
     Line:=Line+Chunk;
    end;
   until Count<=0;
  finally
   FileClose(Handle);
  end;
 end;
end;

var ProgramFileNameAtStartup:String;
{$ifend}

function pvExecutableFileName:String;
{$if defined(fpc) and defined(Linux) and not defined(Android)}
begin
 result:=ProgramFileNameAtStartup;
end;

initialization
 ProgramFileNameAtStartup:=LinuxProgramFileName;
{$else}
{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
var Argument,Resolved:String;
{$ifend}
begin
 result:=ParamStr(0);
{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
 // Started through the dynamic loader: the program is the one the loader was given, which it passes on as argv[0]
 if pvIsDynamicLoaderFileName(result) and (argc>0) and assigned(argv) and assigned(argv[0]) then begin
  Argument:=String(RawByteString(argv[0]));
//if not pvIsDynamicLoaderFileName(Argument) then begin
  if (fpGetUID=fpGetEUID) and (fpGetGID=fpGetEGID) and (not pvIsDynamicLoaderFileName(Argument)) then begin
   Resolved:=pvResolveProgramArgument(Argument,GetCurrentDir,GetEnvironmentVariable('PATH'));
// if length(Resolved)>0 then begin
//  result:=ResolveSymbolicLinks(Resolved);
   if (length(Resolved)>0) and (fpAccess(PAnsiChar(Resolved),X_OK)=0) then begin
    result:=Resolved;
   end;
  end;
 end;
{$ifend}
end;
{$ifend}

end.
