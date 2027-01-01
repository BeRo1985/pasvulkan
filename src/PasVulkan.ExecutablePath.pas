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
// The file name of the running program, for everything found beside it (assets, libraries, crash logs). On Unix
// ParamStr(0) is what /proc/self/exe points to, and that is the dynamic loader itself where the program was started
// through it (for example "/lib64/ld-linux-x86-64.so.2 ./program", or a loader that stands in for another C library):
// then the program is taken from argv[0] instead, as the loader passes it on, relative to the current directory or
// searched along PATH, with its symbolic links resolved like those of /proc/self/exe. Everywhere else ParamStr(0).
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

// Whether the name (with or without its path) is that of a dynamic loader: "ld-" and then ".so" somewhere later, as in
// ld-linux-x86-64.so.2, ld-linux-aarch64.so.1, ld-linux.so.2 or ld-musl-x86_64.so.1
function pvIsDynamicLoaderFileName(const aFileName:String):Boolean;

// A program argument as argv[0] has it, made into a file name: with a path delimiter relative to aCurrentDirectory
// (where it is not absolute), without one searched in the directories of aSearchPath (separated by the path
// separator, an empty entry is the current directory); empty where it is found nowhere
function pvResolveProgramArgument(const aArgument,aCurrentDirectory,aSearchPath:String):String;

// The file name of the running program (see the unit comment)
function pvExecutableFileName:String;

implementation

function pvIsDynamicLoaderFileName(const aFileName:String):Boolean;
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

function pvResolveProgramArgument(const aArgument,aCurrentDirectory,aSearchPath:String):String;
var Directory,Candidate,Rest:String;
    Position:TpvSizeInt;
begin
 result:='';
 if length(aArgument)=0 then begin
  exit;
 end;
 if Pos(PathDelim,aArgument)>0 then begin
  if aArgument[1]=PathDelim then begin
   result:=ExpandFileName(aArgument);
  end else begin
   result:=ExpandFileName(IncludeTrailingPathDelimiter(aCurrentDirectory)+aArgument);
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
   Candidate:=ExpandFileName(IncludeTrailingPathDelimiter(Directory)+aArgument);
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

function pvExecutableFileName:String;
{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
var Argument,Resolved:String;
{$ifend}
begin
 result:=ParamStr(0);
{$if defined(fpc) and defined(Unix) and not (defined(Darwin) or defined(Android))}
 // Started through the dynamic loader: the program is the one the loader was given, which it passes on as argv[0]
 if pvIsDynamicLoaderFileName(result) and (argc>0) and assigned(argv) and assigned(argv[0]) then begin
  Argument:=String(RawByteString(argv[0]));
  if not pvIsDynamicLoaderFileName(Argument) then begin
   Resolved:=pvResolveProgramArgument(Argument,GetCurrentDir,GetEnvironmentVariable('PATH'));
   if length(Resolved)>0 then begin
    result:=ResolveSymbolicLinks(Resolved);
   end;
  end;
 end;
{$ifend}
end;

end.
