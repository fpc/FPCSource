{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2005 by Florian Klaempfl,
    member of the Free Pascal development team.

    libc based wide string support

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
 **********************************************************************}

{$mode objfpc}
{$modeswitch unicodestrings-}
{$h-}
{$inline on}
{$implicitexceptions off}

{$IFNDEF FPC_DOTTEDUNITS}
unit cwstring;
{$ENDIF FPC_DOTTEDUNITS}

interface

procedure SetCWidestringManager;

implementation

{$linklib c}

// Linux (and maybe glibc platforms in general), have iconv in glibc.
{$if defined(linux) or defined(solaris)}
  {$define iconv_is_in_libc}
{$endif}

{$ifdef netbsd}
  {$ifndef DISABLE_ICONV_LIBC}
    {$define iconv_is_in_libc}
  {$endif}
{$endif}

{$ifdef dragonfly}
  { iconv function are included inside libc for DragonFly version 6.3 }
  { See https://man.dragonflybsd.org/?command=iconv&section=3 }
  {$ifndef DISABLE_ICONV_LIBC}
    {$define iconv_is_in_libc}
  {$endif}
{$endif}

{ Modern FreeBSD releases also claim to have iconv
  function inside libc, at least
  this is stated explicitly in iconv(3) man
  of FreeBSD from 10.0 release
  PM 2023-05-05 }
{$ifdef freebsd}
  {$ifndef DISABLE_ICONV_LIBC}
    {$define iconv_is_in_libc}
  {$endif}
{$endif}

{$ifndef iconv_is_in_libc}
 {$if defined(haiku)}
   {$linklib textencoding}
 {$else}
   {$linklib iconv}
 {$endif}
 {$define useiconv}
{$endif not iconv_is_in_libc}

{$i rtldefs.inc}

{$IFDEF FPC_DOTTEDUNITS}
Uses
  UnixApi.Base,
  System.CTypes,
  UnixApi.Unix,
  UnixApi.Types,
  System.InitC,
  System.DynLibs,
  UnixApi.CP,
  System.CompareOpts;
{$ELSE FPC_DOTTEDUNITS}
Uses
  BaseUnix,
  ctypes,
  unix,
  unixtype,
  initc,
  dynlibs,
  unixcp,
  compareopts;
{$ENDIF FPC_DOTTEDUNITS}

Const
{$ifndef useiconv}
    libiconvname='c';  // is in libc under Linux.
    libprefix='lib';
{$else}
  {$ifdef haiku}
    libiconvname='textencoding';  // is in libtextencoding under Haiku
    libprefix='lib';
  {$else}
    {$if defined(darwin) or defined(aix)}
      libiconvname='libiconv';
      libprefix='';
    {$else}
      libiconvname='iconv';
      libprefix='lib';
    {$endif}
  {$endif}
{$endif}

{ helper functions from libc }
function towlower(__wc:wint_t):wint_t;cdecl;external clib name 'towlower';
function towupper(__wc:wint_t):wint_t;cdecl;external clib name 'towupper';

function wcscoll (__s1:pwchar_t; __s2:pwchar_t):cint;cdecl;external clib name 'wcscoll';
function iswpunct(__wc:wint_t):cint;cdecl;external clib name 'iswpunct';
function iswspace(__wc:wint_t):cint;cdecl;external clib name 'iswspace';
function strcoll (__s1:PAnsiChar; __s2:PAnsiChar):cint;cdecl;external clib name 'strcoll';
{$ifdef netbsd}
  { NetBSD has a new setlocale function defined in /usr/include/locale.h
    that should be used }
function setlocale(category: cint; locale: PAnsiChar): PAnsiChar; cdecl; external clib name '__setlocale50';
{$else}
function setlocale(category: cint; locale: PAnsiChar): PAnsiChar; cdecl; external clib name 'setlocale';
{$endif}
{$if defined(linux) or defined(darwin) or defined(freebsd)}
  {$define HAS_USELOCALE}
function newlocale(category_mask: cint; locale: PAnsiChar; base: pointer): pointer; cdecl; external clib name 'newlocale';
function uselocale(newloc: pointer): pointer; cdecl; external clib name 'uselocale';
procedure freelocale(locobj: pointer); cdecl; external clib name 'freelocale';
{$endif}
{$if not(defined(beos) and not defined(haiku))}
function mbrtowc(pwc: pwchar_t; const s: PAnsiChar; n: size_t; ps: pmbstate_t): size_t; cdecl; external clib name 'mbrtowc';
function wcrtomb(s: PAnsiChar; wc: wchar_t; ps: pmbstate_t): size_t; cdecl; external clib name 'wcrtomb';
function mbrlen(const s: PAnsiChar; n: size_t; ps: pmbstate_t): size_t; cdecl; external clib name 'mbrlen';
{$else beos}
function mbtowc(pwc: pwchar_t; const s: PAnsiChar; n: size_t): size_t; cdecl; external clib name 'mbtowc';
function wctomb(s: PAnsiChar; wc: wchar_t): size_t; cdecl; external clib name 'wctomb';
function mblen(const s: PAnsiChar; n: size_t): size_t; cdecl; external clib name 'mblen';
{$endif beos}


const
{$if defined(linux)}
  __LC_CTYPE = 0;
  LC_ALL = 6;
  _NL_CTYPE_CLASS = (__LC_CTYPE shl 16);
  _NL_CTYPE_CODESET_NAME = (_NL_CTYPE_CLASS)+14;
  CODESET = _NL_CTYPE_CODESET_NAME;
{$elseif defined(darwin)}
  CODESET = 0;
  LC_ALL = 0;
{$elseif defined(FreeBSD)} // actually FreeBSD5. internationalisation is afaik not default on 4.
  __LC_CTYPE = 0;
  LC_ALL = 0;
  _NL_CTYPE_CLASS = (__LC_CTYPE shl 16);
  _NL_CTYPE_CODESET_NAME = (_NL_CTYPE_CLASS)+14;
  CODESET = 0; // _NL_CTYPE_CODESET_NAME;
{$elseif defined(solaris)}
  {$define ACCEPT_646}
  CODESET=49;
  LC_ALL = 6;
{$elseif defined(beos)}
  {$ifdef haiku}
  CODESET= 0; // Checked for Haiku
  LC_ALL = 0; // Checked for Haiku
  {$else}
  {$warning check correct value for BeOS}
  CODESET=49;
  LC_ALL = 6; // Checked for BeOS
  {$endif}
  ESysEILSEQ = EILSEQ;
{$elseif defined(OpenBSD)}
  {$define ACCEPT_646}
  CODESET = 51;
  LC_ALL = 0;
{$elseif defined(NetBSD)}
  {$define ACCEPT_646}
  CODESET = 51;
  LC_ALL = 0;
{$elseif defined(aix)}
  CODESET = 49;
  LC_ALL = -1;
{$elseif defined(dragonfly)}
  CODESET = 0;
  LC_ALL = 0;
  __LC_CTYPE = 0;
  _NL_CTYPE_CLASS = (__LC_CTYPE shl 16);
  _NL_CTYPE_CODESET_NAME = (_NL_CTYPE_CLASS)+14;
{$else not aix}
{$error lookup the value of CODESET in /usr/include/langinfo.h, and the value of LC_ALL in /usr/include/locale.h for your OS }
// and while doing it, check if iconv is in libc, and if the symbols are prefixed with iconv_ or libiconv_
{$endif}

{$ifdef HAS_USELOCALE}
  { LC_CTYPE_MASK and LC_COLLATE_MASK }
  LC_TEXT_MASK = {$ifdef linux}1 or 8{$else}2 or 1{$endif};
{$endif HAS_USELOCALE}

{ unicode encoding name }
{$ifdef FPC_LITTLE_ENDIAN}
  unicode_encoding2 = 'UTF-16LE';
  unicode_encoding4 = 'UCS-4LE';
{$else  FPC_LITTLE_ENDIAN}
{$ifdef AIX}
  unicode_encoding2 = 'UTF-16';
{$else AIX}
  unicode_encoding2 = 'UTF-16BE';
  unicode_encoding4 = 'UCS-4BE';
{$endif AIX}
{$endif  FPC_LITTLE_ENDIAN}

{ en_US.UTF-8 needs maximally 6 chars, UCS-4/UTF-32 needs 4   }
{ -> 10 should be enough? Should actually use MB_CUR_MAX, but }
{ that's a libc macro mapped to internal functions/variables  }
{ and thus not a stable external API on systems where libc    }
{ breaks backwards compatibility every now and then           }
  MB_CUR_MAX = 10;

{ Requests for iconvctl }
  ICONV_TRIVIALP          = 0; // int *argument
  ICONV_GET_TRANSLITERATE = 1; // int *argument
  ICONV_SET_TRANSLITERATE = 2; // const int *argument
  ICONV_GET_DISCARD_ILSEQ = 3; // int *argument
  ICONV_SET_DISCARD_ILSEQ = 4; // const int *argument
  ICONV_SET_HOOKS         = 5; // const struct iconv_hooks *argument
  ICONV_SET_FALLBACKS     = 6; // const struct iconv_fallbacks *argument

type
  piconv_t = ^iconv_t;
  iconv_t = pointer;
  nl_item = cint;

{$ifdef haiku}
  function nl_langinfo(__item:nl_item):PAnsiChar;cdecl;external 'root' name 'nl_langinfo';
{$else}
  {$ifndef beos}
  function nl_langinfo(__item:nl_item):PAnsiChar;cdecl;external libiconvname name 'nl_langinfo';
  {$endif}
{$endif}

{$if (not defined(bsd) and not defined(beos)) or defined(iconv_is_in_libc) or (defined(darwin) and not defined(cpupowerpc32))}
function iconv_open(__tocode:PAnsiChar; __fromcode:PAnsiChar):iconv_t;cdecl;external libiconvname name 'iconv_open';
function iconv(__cd:iconv_t; __inbuf:PPAnsiChar; __inbytesleft:psize_t; __outbuf:PPAnsiChar; __outbytesleft:psize_t):size_t;cdecl;external libiconvname name 'iconv';
function iconv_close(__cd:iconv_t):cint;cdecl;external libiconvname name 'iconv_close';
const
  iconvctlname='iconvctl';
{$else}
function iconv_open(__tocode:PAnsiChar; __fromcode:PAnsiChar):iconv_t;cdecl;external libiconvname name 'libiconv_open';
function iconv(__cd:iconv_t; __inbuf:PPAnsiChar; __inbytesleft:psize_t; __outbuf:PPAnsiChar; __outbytesleft:psize_t):size_t;cdecl;external libiconvname name 'libiconv';
function iconv_close(__cd:iconv_t):cint;cdecl;external libiconvname name 'libiconv_close';
const
  iconvctlname='libiconvctl';
{$endif}
var
  iconvctl:function(__cd:iconv_t; __request:cint; __argument:pointer):cint;cdecl;

procedure fpc_rangeerror; [external name 'FPC_RANGEERROR'];

Const
  UTF8Name : ShortString = 'UTF-8';
  TransLitname : ShortString ='//TRANSLIT';

threadvar
  iconv_ansi2wide,
  iconv_wide2ansi : iconv_t;
  { UTF-16 to DefaultSystemCodePage without transliteration, opened on first use }
  iconv_wide2ansi_exact : iconv_t;
  { since we cache the iconv_t converters, we have to do the same
    for the DefaultSystemCodePage variable since if it changes, we
    have to re-initialize the converters too. We can't do that via
    a callback in the widestring manager because DefaultSystemCodePage
    is not a threadvar and we can't automatically change this in all
    threads }
  current_DefaultSystemCodePage: TSystemCodePage;


{ the locale of the user, if the locale of the process has to stay as it is }
var
  userlocale: pointer;

{ Makes userlocale the locale of this thread for the following calls of the C library }
function enterlocale: pointer; inline;
begin
  enterlocale:=nil;
{$ifdef HAS_USELOCALE}
  if assigned(userlocale) then
    enterlocale:=uselocale(userlocale);
{$endif HAS_USELOCALE}
end;


procedure leavelocale(oldlocale: pointer); inline;
begin
{$ifdef HAS_USELOCALE}
  if assigned(oldlocale) then
    uselocale(oldlocale);
{$endif HAS_USELOCALE}
end;


procedure InitThread;
var
  transliterate: cint;
  iconvindex: longint;
  iconvname, toencoding: shortstring;
  named: boolean;
begin
  current_DefaultSystemCodePage:=DefaultSystemCodePage;
  iconvindex:=GetCodepageData(DefaultSystemCodePage);
  named:=iconvindex<>-1;
  if named then
    iconvname:=UnixCpMap[iconvindex].name
  else
    { default to UTF-8 on Unix platforms }
    iconvname:=UTF8Name;
  toencoding:=iconvname;
  if not assigned(iconvctl) then
    toencoding:=toencoding+TransLitName+#0
  else
    toencoding:=toencoding+#0;
  iconvname:=iconvname+#0;
  iconv_wide2ansi:=iconv_open(PAnsiChar(@toencoding[1]),unicode_encoding2);
  { an iconv that refuses the //TRANSLIT suffix (musl's) refuses every name with it, so the plain
    name is opened instead; not for UTF-8, which Wide2AnsiMove encodes itself when there is no
    converter, nor for a code page this unit has no name for }
  if (iconv_wide2ansi=iconv_t(-1)) and
     not assigned(iconvctl) and
     named and
     (DefaultSystemCodePage<>CP_UTF8) then
    iconv_wide2ansi:=iconv_open(PAnsiChar(@iconvname[1]),unicode_encoding2);
  iconv_ansi2wide:=iconv_open(unicode_encoding2,PAnsiChar(@iconvname[1]));
  if assigned(iconvctl) and
     (iconv_wide2ansi<>iconv_t(-1)) then
  begin
    transliterate:=1;
    iconvctl(iconv_wide2ansi,ICONV_SET_TRANSLITERATE,@transliterate);
  end;
end;


procedure FiniThread;
begin
  if (iconv_wide2ansi <> iconv_t(-1)) then
    iconv_close(iconv_wide2ansi);
  if (iconv_ansi2wide <> iconv_t(-1)) then
    iconv_close(iconv_ansi2wide);
  if (iconv_wide2ansi_exact <> nil) and (iconv_wide2ansi_exact <> iconv_t(-1)) then
    iconv_close(iconv_wide2ansi_exact);
  iconv_wide2ansi_exact:=nil;
end;


{$if defined(beos) and not defined(haiku)}
function nl_langinfo(__item:nl_item):PAnsiChar;
begin
  {$warning TODO BeOS nl_langinfo or more uptodate port of iconv...}
  // Now implement the minimum required to correctly initialize WideString support
  case __item of
    CODESET : Result := 'UTF-8'; // BeOS use UTF-8
    else
    begin
      Assert(False, 'nl_langinfo was called with an unknown nl_item value');
      Result := '';
    end;
  end;
end;
{$endif}


function open_iconv_for_cps(cp: TSystemCodePage; const otherencoding: PAnsiChar; cp_is_from: boolean): iconv_t;
  var
    iconvindex, firstindex: longint;
    toencoding: rawbytestring;
    transliterate: cint;
  begin
    { TODO: add caching (then we also don't need separate code for
      the default system page and other ones)

      -- typecasting an ansistring function result to PAnsiChar is
        unsafe normally, but these are constant strings -> no
        problem }
    open_iconv_for_cps:=iconv_t(-1);
    iconvindex:=GetCodepageData(cp);
    if iconvindex=-1 then
      exit;
    firstindex:=iconvindex;
    repeat
      if cp_is_from then
        open_iconv_for_cps:=iconv_open(otherencoding,PAnsiChar(UnixCpMap[iconvindex].name))
      else
      begin
        toencoding:=UnixCpMap[iconvindex].name;
        if not assigned(iconvctl) then
          toencoding:=toencoding+'//TRANSLIT';
        open_iconv_for_cps:=iconv_open(PAnsiChar(toencoding),otherencoding);
      end;
      inc(iconvindex);
    until (open_iconv_for_cps<>iconv_t(-1)) or
          (iconvindex>high(UnixCpMap)) or
          (UnixCpMap[iconvindex].cp<>cp);
    { as in InitThread, the plain names, after every name with the suffix }
    if (open_iconv_for_cps=iconv_t(-1)) and
       not cp_is_from and
       not assigned(iconvctl) and
       (cp<>CP_UTF8) then
    begin
      iconvindex:=firstindex;
      repeat
        open_iconv_for_cps:=iconv_open(PAnsiChar(UnixCpMap[iconvindex].name),otherencoding);
        inc(iconvindex);
      until (open_iconv_for_cps<>iconv_t(-1)) or
            (iconvindex>high(UnixCpMap)) or
            (UnixCpMap[iconvindex].cp<>cp);
    end;
    if not cp_is_from and
      (open_iconv_for_cps<>iconv_t(-1)) and
      assigned(iconvctl) then
    begin
      transliterate:=1;
      iconvctl(open_iconv_for_cps,ICONV_SET_TRANSLITERATE,@transliterate);
    end;
  end;


{$ifdef aix}
{$i cwstraix.inc}
{$endif aix}

{ Converts len UTF-16 characters at source to UTF-8 without iconv }
procedure Wide2Utf8Move(source:pwidechar; var dest:RawByteString; len:SizeInt);

  var
    lcount: SizeUInt;
  begin
    if len<=0 then
      begin
        dest:='';
        exit;
      end;
    { UnicodeToUtf8 counts the terminating #0 }
    lcount:=UnicodeToUtf8(nil,0,source,len)-1;
    setlength(dest,lcount);
    if lcount>0 then
      UnicodeToUtf8(PAnsiChar(dest),lcount+1,source,len);
    SetCodePage(dest,CP_UTF8,false);
  end;


{ Converts len UTF-8 bytes at source to UTF-16 without iconv }
procedure Utf82WideMove(source:PAnsiChar; var dest:widestring; len:SizeInt);

  var
    lcount: SizeUInt;
  begin
    if len<=0 then
      begin
        dest:='';
        exit;
      end;
    { Utf8ToUnicode counts the terminating #0 }
    lcount:=Utf8ToUnicode(nil,0,source,len,true)-1;
    setlength(dest,lcount);
    if lcount>0 then
      Utf8ToUnicode(PUnicodeChar(dest),lcount+1,source,len,true);
  end;


procedure Wide2AnsiMove(source:pwidechar; var dest:RawByteString; cp:TSystemCodePage; len:SizeInt);
  var
    outlength,
    outoffset,
    srclen,
    outleft : size_t;
    use_iconv: iconv_t;
    srcpos : pwidechar;
    destpos: PAnsiChar;
    err : longint;
    transliterate: cint;
    free_iconv: boolean;
{$ifdef aix}
    intermediate: rawbytestring;
{$endif aix}

  { the transliteration of the C library depends on the locale }
  function convert(inbuf: PPAnsiChar; inleft: psize_t; out error: longint): boolean;
    var
      oldlocale: pointer;
    begin
      oldlocale:=enterlocale;
      convert:=iconv(use_iconv,inbuf,inleft,@destpos,@outleft)<>size_t(-1);
      error:=0;
      if not convert then
        error:=fpgetCerrno;
      leavelocale(oldlocale);
    end;

  procedure extend;
    begin
      outoffset:=destpos-PAnsiChar(dest);
      { room for a shift sequence too }
      setlength(dest,outlength+len*3+8);
      inc(outleft,len*3+8);
      inc(outlength,len*3+8);
      { string could have been moved }
      destpos:=PAnsiChar(dest)+outoffset;
    end;

  { writes the shift sequence that returns a stateful encoding to its initial
    state }
  procedure finishstate;
    var
      error: longint;
    begin
      while not convert(nil,nil,error) do
        if error=ESysE2BIG then
          extend
        else
          runerror(231);
    end;

  begin
{$ifdef aix}
    { AIX libiconv does not support converting cp866 to anything else except
      for iso-8859-5 -> always first convert to iso-8859-5, then to UTF-16 }
    if cp=866 then
      begin
        Wide2AnsiMove(source,intermediate,28595,len);
        if handle_aix_intermediate(PAnsiChar(intermediate),28595,cp,dest,len) then
          exit;
      end;
{$endif aix}
    if (cp=DefaultSystemCodePage) then
      begin
        { update iconv converter in case the DefaultSystemCodePage has been
          changed }
        if current_DefaultSystemCodePage<>DefaultSystemCodePage then
          begin
            FiniThread;
            InitThread;
          end;
        use_iconv:=iconv_wide2ansi;
        free_iconv:=false;
      end
    else
      begin
        use_iconv:=open_iconv_for_cps(cp,unicode_encoding2,false);
        if (use_iconv<>iconv_t(-1)) and
           assigned(iconvctl) then
        begin
          transliterate:=1;
          iconvctl(use_iconv,ICONV_SET_TRANSLITERATE,@transliterate);
        end;
        free_iconv:=true;
      end;
    { unsupported encoding -> default move }
    if use_iconv=iconv_t(-1) then
      begin
        if cp=CP_UTF8 then
          Wide2Utf8Move(source,dest,len)
        else
          DefaultUnicode2AnsiMove(source,dest,DefaultSystemCodePage,len);
        exit;
      end;
    { rought estimation }
    setlength(dest,len*3);
    outlength:=len*3;
    srclen:=len*2;
    srcpos:=source;
    destpos:=PAnsiChar(dest);
    outleft:=outlength;
    while not convert(PPAnsiChar(@srcpos),@srclen,err) do
      begin
        case err of
          { last character is incomplete sequence }
          ESysEINVAL,
          { incomplete sequence in the middle }
          ESysEILSEQ:
            begin
              { skip and set to '?', in the initial state }
              inc(srcpos);
              dec(srclen,2);
              finishstate;
              if outleft=0 then
                extend;
              destpos^:='?';
              inc(destpos);
              dec(outleft);
              if err=ESysEINVAL then
                break;
            end;
          ESysE2BIG:
            extend;
          else
            runerror(231);
        end;
      end;
    { the next string starts in the initial state; UTF-8 has no other, and an
      empty string stays empty, where an encoding has a header to write }
    if (len>0) and (cp<>CP_UTF8) then
      finishstate;
    // truncate string
    setlength(dest,length(dest)-outleft);
    SetCodePage(dest,cp,false);
    if free_iconv then
      iconv_close(use_iconv);
  end;


{ macOS' iconv reads a '-' that ends an encoded part of UTF-7 text as a character
  when it is the last byte; the end of the text ends that part too (RFC 2152), so
  the '-' is left out there. At the start of an encoded part, '+-' is a '+'. }
{$if defined(darwin) and not (defined(ios) or defined(iphonesim))}
  {$define ICONV_READS_UTF7_END_DASH}
{$endif}

{$ifdef ICONV_READS_UTF7_END_DASH}
function utf7_len_for_iconv(source: PAnsiChar; len: SizeInt): SizeInt;
  var
    i, runlen: SizeInt;
    inrun: boolean;
  begin
    utf7_len_for_iconv:=len;
    if (len<=0) or (source[len-1]<>'-') then
      exit;
    inrun:=false;
    runlen:=0;
    for i:=0 to len-2 do
      if inrun then
        begin
          if source[i] in ['A'..'Z','a'..'z','0'..'9','+','/'] then
            inc(runlen)
          else
            inrun:=false;
        end
      else if source[i]='+' then
        begin
          inrun:=true;
          runlen:=0;
        end;
    if inrun and (runlen>0) then
      utf7_len_for_iconv:=len-1;
  end;
{$endif ICONV_READS_UTF7_END_DASH}


procedure Ansi2WideMove(source:PAnsiChar; cp:TSystemCodePage; var dest:widestring; len:SizeInt);
  var
    outlength,
    outoffset,
    outleft : size_t;
    use_iconv: iconv_t;
    srcpos,
    destpos: PAnsiChar;
    mynil : PAnsiChar;
    my0 : size_t;
    err: cint;
    iconvindex: longint;
    free_iconv: boolean;
{$ifdef aix}
    intermediate: rawbytestring;
{$endif aix}
  begin
{$ifdef aix}
    { AIX libiconv does not support converting cp866 to anything else except
      for iso-8859-5 -> always first convert to iso-8859-5, then to UTF-16 }
    if cp=866 then
      begin
        if handle_aix_intermediate(source,cp,cp,intermediate,len) then
          source:=PAnsiChar(intermediate);
      end;
{$endif aix}
    if (cp=DefaultSystemCodePage) then
      begin
        { update iconv converter in case the DefaultSystemCodePage has been
          changed }
        if current_DefaultSystemCodePage<>DefaultSystemCodePage then
          begin
            FiniThread;
            InitThread;
          end;
        use_iconv:=iconv_ansi2wide;
        free_iconv:=false;
        // Using Unicode RTL, we can end up here when iconv_ansi2wide is not yet initialized
        if (use_iconv=Nil) then
          begin
          if cp=CP_UTF8 then
            Utf82WideMove(source,dest,len)
          else
            DefaultAnsi2UnicodeMove(source,DefaultSystemCodePage,dest,len);
          exit;
          end;
      end
    else
      begin
        { TODO: add caching (then we also don't need separate code for
          the default system page and other ones)

          -- typecasting an ansistring function result to PAnsiChar is
            unsafe normally, but these are constant strings -> no
            problem }
        use_iconv:=open_iconv_for_cps(cp,unicode_encoding2,true);
        free_iconv:=true;
      end;
    { unsupported encoding -> default move }
    if use_iconv=iconv_t(-1) then
      begin
        if cp=CP_UTF8 then
          Utf82WideMove(source,dest,len)
        else
          DefaultAnsi2UnicodeMove(source,DefaultSystemCodePage,dest,len);
        exit;
      end;
    mynil:=nil;
    my0:=0;
{$ifdef ICONV_READS_UTF7_END_DASH}
    if cp=CP_UTF7 then
      begin
        { the converter kept for the system code page can still be in an
          encoded part: the previous text did not end it }
        iconv(use_iconv,@mynil,@my0,@mynil,@my0);
        len:=utf7_len_for_iconv(source,len);
      end;
{$endif ICONV_READS_UTF7_END_DASH}
    // extra space
    outlength:=len+1;
    setlength(dest,outlength);
    srcpos:=source;
    destpos:=PAnsiChar(dest);
    outleft:=outlength*2;
    while iconv(use_iconv,@srcpos,psize(@len),@destpos,@outleft)=size_t(-1) do
      begin
        err:=fpgetCerrno;
        case err of
         ESysEINVAL,
         ESysEILSEQ:
            begin
              { skip and set to '?' }
              inc(srcpos);
              dec(len);
              pwidechar(destpos)^:='?';
              inc(destpos,2);
              dec(outleft,2);
              { reset }
              iconv(use_iconv,@mynil,@my0,@mynil,@my0);
              if err=ESysEINVAL then
                break;
            end;
          ESysE2BIG:
            begin
              outoffset:=destpos-PAnsiChar(dest);
              { extend }
              setlength(dest,outlength+len);
              inc(outleft,len*2);
              inc(outlength,len);
              { string could have been moved }
              destpos:=PAnsiChar(dest)+outoffset;
            end;
          else
            runerror(231);
        end;
      end;
    // truncate string
    setlength(dest,length(dest)-outleft div 2);
    if free_iconv then
      iconv_close(use_iconv);
  end;


{ Opens a converter from UTF-16 to cp without transliteration, iconv_t(-1) if there is none. }
function open_exact_iconv_from_unicode(cp: TSystemCodePage): iconv_t;
  var
    lIndex: longint;
  begin
    Result:=iconv_t(-1);
    lIndex:=GetCodepageData(cp);
    if lIndex=-1 then
      begin
        if cp=CP_UTF8 then
          Result:=iconv_open('UTF-8',unicode_encoding2);
        exit;
      end;
    repeat
      Result:=iconv_open(PAnsiChar(UnixCpMap[lIndex].name),unicode_encoding2);
      inc(lIndex);
    until (Result<>iconv_t(-1)) or
          (lIndex>high(UnixCpMap)) or
          (UnixCpMap[lIndex].cp<>cp);
  end;


{ Returns the converter between cp and UTF-16 used by the buffer procs, iconv_t(-1) if there is none.
  aFree is set when the caller has to close it. }
function buffer_iconv(cp: TSystemCodePage; aToUnicode: boolean; out aFree: boolean): iconv_t;
  begin
    aFree:=false;
    if cp=DefaultSystemCodePage then
      begin
        if current_DefaultSystemCodePage<>DefaultSystemCodePage then
          begin
            FiniThread;
            InitThread;
          end;
        if aToUnicode then
          begin
            Result:=iconv_ansi2wide;
            if Result=nil then
              Result:=iconv_t(-1);
          end
        else
          begin
            if iconv_wide2ansi_exact=nil then
              iconv_wide2ansi_exact:=open_exact_iconv_from_unicode(cp);
            Result:=iconv_wide2ansi_exact;
          end;
        exit;
      end;
    aFree:=true;
    if aToUnicode then
      Result:=open_iconv_for_cps(cp,unicode_encoding2,true)
    else
      Result:=open_exact_iconv_from_unicode(cp);
  end;


{ Ansi2UnicodeBufProc of the widestring manager. }
function Ansi2UnicodeBuf(Source: PAnsiChar; SourceLen: SizeInt; CodePage: TSystemCodePage; Flags: Cardinal;
  Dest: PUnicodeChar; DestLen: SizeInt): SizeInt;
  var
    lIconv: iconv_t;
    lFree, lOk: boolean;
    lScratch: array[0..255] of UnicodeChar;
    lStart, lSrc, lOut, lNil: PAnsiChar;
    lSrcLeft, lOutLeft, l0: size_t;
    lCounted: SizeInt;
    lErr: cint;

  { Empties the scratch buffer when counting; false when writing to Dest. }
  function MakeRoom: boolean;
    begin
      Result:=DestLen=0;
      if Result then
        begin
          inc(lCounted,lOut-lStart);
          lOut:=lStart;
          lOutLeft:=SizeOf(lScratch);
        end;
    end;

  begin
    lIconv:=buffer_iconv(CodePage,true,lFree);
    if lIconv=iconv_t(-1) then
      exit(-1);
    lNil:=nil;
    l0:=0;
    iconv(lIconv,@lNil,@l0,@lNil,@l0);
    lCounted:=0;
    if DestLen=0 then
      begin
        lStart:=PAnsiChar(@lScratch[0]);
        lOutLeft:=SizeOf(lScratch);
      end
    else
      begin
        lStart:=PAnsiChar(Dest);
        lOutLeft:=DestLen*SizeOf(UnicodeChar);
      end;
    lOut:=lStart;
    lSrc:=Source;
{$ifdef ICONV_READS_UTF7_END_DASH}
    if CodePage=CP_UTF7 then
      SourceLen:=utf7_len_for_iconv(Source,SourceLen);
{$endif ICONV_READS_UTF7_END_DASH}
    lSrcLeft:=SourceLen;
    lOk:=true;
    while lOk and (iconv(lIconv,@lSrc,@lSrcLeft,@lOut,@lOutLeft)=size_t(-1)) do
      begin
        lErr:=fpgetCerrno;
        case lErr of
          ESysE2BIG:
            lOk:=MakeRoom;
          ESysEINVAL,
          ESysEILSEQ:
            begin
              if (lOutLeft<SizeOf(UnicodeChar)) and not MakeRoom then
                lOk:=false
              else
                begin
                  PUnicodeChar(lOut)^:='?';
                  inc(lOut,SizeOf(UnicodeChar));
                  dec(lOutLeft,SizeOf(UnicodeChar));
                  inc(lSrc);
                  dec(lSrcLeft);
                  iconv(lIconv,@lNil,@l0,@lNil,@l0);
                  if lErr=ESysEINVAL then
                    break;
                end;
            end;
          else
            lOk:=false;
        end;
      end;
    if lOk then
      Result:=(lCounted+(lOut-lStart)) div SizeOf(UnicodeChar)
    else
      Result:=0;
    if lFree then
      iconv_close(lIconv);
  end;


{ Unicode2AnsiBufProc of the widestring manager. }
function Unicode2AnsiBuf(Source: PUnicodeChar; SourceLen: SizeInt; CodePage: TSystemCodePage; Flags: Cardinal;
  Dest: PAnsiChar; DestLen: SizeInt; DefaultChar: PAnsiChar; UsedDefaultChar: PLongBool): SizeInt;
  var
    lIconv: iconv_t;
    lFree, lOk, lUsed: boolean;
    lScratch: array[0..1023] of AnsiChar;
    lStart, lSrc, lOut, lNil: PAnsiChar;
    lSrcLeft, lOutLeft, l0: size_t;
    lCounted: SizeInt;
    lErr: cint;

  { Empties the scratch buffer when counting; false when writing to Dest. }
  function MakeRoom: boolean;
    begin
      Result:=DestLen=0;
      if Result then
        begin
          inc(lCounted,lOut-lStart);
          lOut:=lStart;
          lOutLeft:=SizeOf(lScratch);
        end;
    end;

  begin
    lIconv:=buffer_iconv(CodePage,false,lFree);
    if lIconv=iconv_t(-1) then
      exit(-1);
    lNil:=nil;
    l0:=0;
    iconv(lIconv,@lNil,@l0,@lNil,@l0);
    lCounted:=0;
    if DestLen=0 then
      begin
        lStart:=@lScratch[0];
        lOutLeft:=SizeOf(lScratch);
      end
    else
      begin
        lStart:=Dest;
        lOutLeft:=DestLen;
      end;
    lOut:=lStart;
    lSrc:=PAnsiChar(Source);
    lSrcLeft:=SourceLen*SizeOf(UnicodeChar);
    lOk:=true;
    lUsed:=false;
    while lOk and (iconv(lIconv,@lSrc,@lSrcLeft,@lOut,@lOutLeft)=size_t(-1)) do
      begin
        lErr:=fpgetCerrno;
        case lErr of
          ESysE2BIG:
            lOk:=MakeRoom;
          ESysEINVAL,
          ESysEILSEQ:
            begin
              if (lOutLeft<1) and not MakeRoom then
                lOk:=false
              else
                begin
                  if assigned(DefaultChar) then
                    lOut^:=DefaultChar^
                  else
                    lOut^:='?';
                  inc(lOut);
                  dec(lOutLeft);
                  lUsed:=true;
                  inc(lSrc,SizeOf(UnicodeChar));
                  dec(lSrcLeft,SizeOf(UnicodeChar));
                  iconv(lIconv,@lNil,@l0,@lNil,@l0);
                  if lErr=ESysEINVAL then
                    break;
                end;
            end;
          else
            lOk:=false;
        end;
      end;
    { write the shift sequence that returns a stateful encoding to its initial state }
    while lOk and (iconv(lIconv,nil,nil,@lOut,@lOutLeft)=size_t(-1)) do
      lOk:=(fpgetCerrno=ESysE2BIG) and MakeRoom;
    if lOk then
      Result:=lCounted+(lOut-lStart)
    else
      Result:=0;
    if assigned(UsedDefaultChar) then
      UsedDefaultChar^:=lUsed;
    if lFree then
      iconv_close(lIconv);
  end;


type
  TWideCaseFunc = function(__wc:wint_t):wint_t;cdecl;

function CaseWideString(const s : WideString; casefunc : TWideCaseFunc) : WideString;
  var
    i, len : SizeInt;
    c : wint_t;
    oldlocale : pointer;
  begin
    len:=length(s);
    SetLength(result,len);
    i:=0;
    oldlocale:=enterlocale;
    while i<len do
      begin
        c:=wint_t(s[i+1]);
{$ifdef linux}
        { the C libraries of Linux hold every wchar_t as a Unicode code point, so a
          surrogate pair is cased as one; a result outside the supplementary planes
          leaves the pair as it was }
        if (c>=$d800) and (c<=$dbff) and (i+1<len) and
           (s[i+2]>=#$dc00) and (s[i+2]<=#$dfff) then
          begin
            c:=casefunc(((c-$d800) shl 10)+(wint_t(s[i+2])-$dc00)+$10000);
            if (c>=$10000) and (c<=$10ffff) then
              begin
                pwidechar(result)[i]:=WideChar($d800+((c-$10000) shr 10));
                pwidechar(result)[i+1]:=WideChar($dc00+((c-$10000) and $3ff));
              end
            else
              begin
                pwidechar(result)[i]:=s[i+1];
                pwidechar(result)[i+1]:=s[i+2];
              end;
            inc(i,2);
          end
        else
{$endif linux}
          begin
            pwidechar(result)[i]:=WideChar(casefunc(c));
            inc(i);
          end;
      end;
    leavelocale(oldlocale);
  end;


function LowerWideString(const s : WideString) : WideString;
  begin
    result:=CaseWideString(s,@towlower);
  end;


function UpperWideString(const s : WideString) : WideString;
  begin
    result:=CaseWideString(s,@towupper);
  end;


procedure EnsureAnsiLen(var S: AnsiString; const len: SizeInt); inline;
begin
  if (len>length(s)) then
    if (length(s) < 10*256) then
      setlength(s,length(s)+10)
    else
      setlength(s,length(s)+length(s) shr 8);
end;


procedure ConcatCharToAnsiStr(const c: AnsiChar; var S: AnsiString; var index: SizeInt);
begin
  EnsureAnsiLen(s,index);
  PAnsiChar(@s[index])^:=c;
  inc(index);
end;


{ concatenates an utf-32 Char to a ansistring. S *must* be unique when entering. }
{$if not(defined(beos) and not defined(haiku))}
procedure ConcatUTF32ToAnsiStr(const nc: wint_t; var S: AnsiString; var index: SizeInt; var mbstate: mbstate_t);
{$else not beos}
procedure ConcatUTF32ToAnsiStr(const nc: wint_t; var S: AnsiString; var index: SizeInt);
{$endif beos}
var
  p     : PAnsiChar;
  mblen : size_t;
begin
  if (nc<=127) then
    ConcatCharToAnsiStr(AnsiChar(nc),s,index)
  else
    begin
      EnsureAnsiLen(s,index+MB_CUR_MAX);
      { we know that s is unique -> avoid uniquestring calls}
      p:=@s[index];
{$if not(defined(beos) and not defined(haiku))}
      mblen:=wcrtomb(p,wchar_t(nc),@mbstate);
{$else not beos}
      mblen:=wctomb(p,wchar_t(nc));
{$endif not beos}
      if (mblen<>size_t(-1)) then
        inc(index,mblen)
      else
        begin
          { invalid wide AnsiChar }
          p^:='?';
          inc(index);
        end;
    end;
end;


function LowerAnsiString(const s : AnsiString) : AnsiString;
  var
    i, slen,
    resindex : SizeInt;
    mblen    : size_t;
{$if not(defined(beos) and not defined(haiku))}
    ombstate,
    nmbstate : mbstate_t;
{$endif beos}
    wc       : wchar_t;
    oldlocale : pointer;
  begin
{$if not(defined(beos) and not defined(haiku))}
    fillchar(ombstate,sizeof(ombstate),0);
    fillchar(nmbstate,sizeof(nmbstate),0);
{$endif beos}
    slen:=length(s);
    SetLength(result,slen+10);
    i:=1;
    resindex:=1;
    oldlocale:=enterlocale;
    while (i<=slen) do
      begin
        if (s[i]<=#127) then
          begin
            wc:=wchar_t(s[i]);
            mblen:= 1;
          end
        else
{$if not(defined(beos) and not defined(haiku))}
          mblen:=mbrtowc(@wc, PAnsiChar(@s[i]), slen-i+1, @ombstate);
{$else not beos}
          mblen:=mbtowc(@wc, PAnsiChar(@s[i]), slen-i+1);
{$endif not beos}
        case mblen of
          size_t(-2):
            begin
              { partial invalid character, copy literally }
              while (i<=slen) do
                begin
                  ConcatCharToAnsiStr(s[i],result,resindex);
                  inc(i);
                end;
            end;
          size_t(-1), 0:
            begin
              { invalid or null character }
              ConcatCharToAnsiStr(s[i],result,resindex);
              inc(i);
            end;
          else
            begin
              { a valid sequence }
              { even if mblen = 1, the lowercase version may have a }
              { different length                                     }
              { We can't do anything special if wchar_t is 16 bit... }
{$if not(defined(beos) and not defined(haiku))}
              ConcatUTF32ToAnsiStr(towlower(wint_t(wc)),result,resindex,nmbstate);
{$else not beos}
              ConcatUTF32ToAnsiStr(towlower(wint_t(wc)),result,resindex);
{$endif not beos}
              inc(i,mblen);
            end;
          end;
      end;
    leavelocale(oldlocale);
    SetLength(result,resindex-1);
  end;


function UpperAnsiString(const s : AnsiString) : AnsiString;
  var
    i, slen,
    resindex : SizeInt;
    mblen    : size_t;
{$if not(defined(beos) and not defined(haiku))}
    ombstate,
    nmbstate : mbstate_t;
{$endif beos}
    wc       : wchar_t;
    oldlocale : pointer;
  begin
{$if not(defined(beos) and not defined(haiku))}
    fillchar(ombstate,sizeof(ombstate),0);
    fillchar(nmbstate,sizeof(nmbstate),0);
{$endif beos}
    slen:=length(s);
    SetLength(result,slen+10);
    i:=1;
    resindex:=1;
    oldlocale:=enterlocale;
    while (i<=slen) do
      begin
        if (s[i]<=#127) then
          begin
            wc:=wchar_t(s[i]);
            mblen:= 1;
          end
        else
{$if not(defined(beos) and not defined(haiku))}
          mblen:=mbrtowc(@wc, PAnsiChar(@s[i]), slen-i+1, @ombstate);
{$else not beos}
          mblen:=mbtowc(@wc, PAnsiChar(@s[i]), slen-i+1);
{$endif beos}
        case mblen of
          size_t(-2):
            begin
              { partial invalid character, copy literally }
              while (i<=slen) do
                begin
                  ConcatCharToAnsiStr(s[i],result,resindex);
                  inc(i);
                end;
            end;
          size_t(-1), 0:
            begin
              { invalid or null character }
              ConcatCharToAnsiStr(s[i],result,resindex);
              inc(i);
            end;
          else
            begin
              { a valid sequence }
              { even if mblen = 1, the uppercase version may have a }
              { different length                                     }
              { We can't do anything special if wchar_t is 16 bit... }
{$if not(defined(beos) and not defined(haiku))}
              ConcatUTF32ToAnsiStr(towupper(wint_t(wc)),result,resindex,nmbstate);
{$else not beos}
              ConcatUTF32ToAnsiStr(towupper(wint_t(wc)),result,resindex);
{$endif not beos}
              inc(i,mblen);
            end;
          end;
      end;
    leavelocale(oldlocale);
    SetLength(result,resindex-1);
  end;

function WideStringToUCS4StringNoNulls(const s : WideString) : UCS4String;
  var
    i, slen,
    destindex : SizeInt;
    uch       : UCS4Char;
  begin
    slen:=length(s);
    setlength(result,slen+1);
    i:=1;
    destindex:=0;
    while (i<=slen) do
      begin
        uch:=UCS4Char(s[i]);
        if (uch=0) then
          result[destindex]:=32
        else if (uch<=$d7ff) or (uch>=$e000) then
          result[destindex]:=uch
        else if (uch<=$dbff) and
          (i<slen) and
          (s[i+1]>=#$dc00) and
          (s[i+1]<=#$dfff) then
          begin
            result[destindex]:=(UCS4Char(uch-$d7c0) shl 10)+(UCS4Char(s[i+1]) xor $dc00);
            inc(i);
          end
        else { invalid surrogate pair }
          result[destindex]:=uch;
        inc(i);
        inc(destindex);
      end;
    result[destindex]:=UCS4Char(0);
    { Trimming length in this particular case is just a waste of time,
      because result will be interpreted as null-terminated and discarded
      almost immediately }
  end;


{$i cwnonspc.inc}

// True if aChar is in a range of NonSpaceMarks
function IsNonSpaceMark(aChar : Word) : Boolean;

var
  lLow, lHigh, lMid : Integer;

begin
  lLow:=Low(NonSpaceMarks);
  lHigh:=High(NonSpaceMarks);
  while lLow<=lHigh do
    begin
    lMid:=(lLow+lHigh) div 2;
    if aChar<NonSpaceMarks[lMid,0] then
      lHigh:=lMid-1
    else if aChar>NonSpaceMarks[lMid,1] then
      lLow:=lMid+1
    else
      Exit(True);
    end;
  Result:=False;
end;


// Base letter of aChar according to NonSpaceBase, aChar itself if it has none
function NonSpaceBaseOf(aChar : Word) : Word;

var
  lLow, lHigh, lMid : Integer;

begin
  Result:=aChar;
  if aChar<NonSpaceBase[Low(NonSpaceBase),0] then
    Exit;
  lLow:=Low(NonSpaceBase);
  lHigh:=High(NonSpaceBase);
  while lLow<=lHigh do
    begin
    lMid:=(lLow+lHigh) div 2;
    if aChar<NonSpaceBase[lMid,0] then
      lHigh:=lMid-1
    else if aChar>NonSpaceBase[lMid,0] then
      lLow:=lMid+1
    else
      Exit(NonSpaceBase[lMid,1]);
    end;
end;


{ Apply coIgnoreWidth, coIgnoreKanaType, coIgnoreNonSpace, coLingIgnoreDiacritic and
  coIgnoreSymbols of aOptions to aText; the other options are left to the caller. }
function ApplyCompareOptions(const aText : WideString; aOptions : TCompareOptions) : WideString;

var
  i, lLen : SizeInt;
  lChar : Word;
  lIgnoreNonSpace : Boolean;
  lOldLocale : Pointer;

begin
  if aOptions*[coIgnoreWidth,coIgnoreKanaType,coIgnoreNonSpace,coLingIgnoreDiacritic,coIgnoreSymbols]=[] then
    Exit(aText);
  lIgnoreNonSpace:=aOptions*[coIgnoreNonSpace,coLingIgnoreDiacritic]<>[];
  SetLength(Result,Length(aText));
  lLen:=0;
  lOldLocale:=enterlocale;
  for i:=1 to Length(aText) do
    begin
    lChar:=Word(aText[i]);
    if coIgnoreWidth in aOptions then
      lChar:=Word(NormalWidthChar(WideChar(lChar)));
    if coIgnoreKanaType in aOptions then
      lChar:=Word(HiraganaChar(WideChar(lChar)));
    if lIgnoreNonSpace then
      begin
      if IsNonSpaceMark(lChar) then
        Continue;
      lChar:=NonSpaceBaseOf(Word(StrokelessChar(WideChar(lChar))));
      end;
    if (coIgnoreSymbols in aOptions) and ((iswpunct(wint_t(lChar))<>0) or (iswspace(wint_t(lChar))<>0)) then
      Continue;
    Inc(lLen);
    Result[lLen]:=WideChar(lChar);
    end;
  leavelocale(lOldLocale);
  SetLength(Result,lLen);
end;


// Compare s1 and s2 with wcscoll
function CollateWideString(const s1, s2 : WideString) : PtrInt;
{$if not(defined (aix) and defined(cpupowerpc32))}
  var
    hs1,hs2 : UCS4String;
    oldlocale : pointer;

  begin
    { wcscoll interprets null chars as end-of-string -> filter out }
    hs1:=WideStringToUCS4StringNoNulls(s1);
    hs2:=WideStringToUCS4StringNoNulls(s2);
    oldlocale:=enterlocale;
    result:=wcscoll(pwchar_t(hs1),pwchar_t(hs2));
    leavelocale(oldlocale);
  end;
{$else}
  { AIX/PPC32 has a 16 bit wchar_t }
  var
    i, len: longint;
    us1,us2 : WideString;
    hs1, hs2: array of widechar;
  begin
    us1:=s1;
    us2:=s2;
    len:=length(us1);
    setlength(hs1,len+1);
    for i:=1 to len do
      if us1[i]<>#0 then
        hs1[i-1]:=us1[i]
      else
        hs1[i-1]:=#32;
    hs1[len]:=#0;

    len:=length(us2);
    setlength(hs2,len+1);
    for i:=1 to len do
      if us2[i]<>#0 then
        hs2[i-1]:=us2[i]
      else
        hs2[i-1]:=#32;
    hs2[len]:=#0;
    result:=wcscoll(pwchar_t(hs1),pwchar_t(hs2));
  end;
{$endif}


{ coLingCasing and coStringSort are ignored: towupper already follows the locale
  and wcscoll has no string sort. }
function CompareWideString(const s1, s2 : WideString; Options : TCompareOptions) : PtrInt;

var
  us1,us2 : WideString;

begin
  us1:=ApplyCompareOptions(s1,Options);
  us2:=ApplyCompareOptions(s2,Options);
  if Options*[coIgnoreCase,coLingIgnoreCase]<>[] then
    begin
    us1:=UpperWideString(us1);
    us2:=UpperWideString(us2);
    end;
  if coDigitAsNumbers in Options then
    Result:=CompareDigitsAsNumbers(us1,us2,@CollateWideString)
  else
    Result:=CollateWideString(us1,us2);
end;



{ return value: number of code points in the string. Whenever an invalid
  code point is encountered, all characters part of this invalid code point
  are considered to form one "character" and the next character is
  considered to be the start of a new (possibly also invalid) code point }
function CharLengthPChar(const Str: PAnsiChar): PtrInt;
  var
    nextlen: ptrint;
    s: PAnsiChar;
    oldlocale: pointer;
{$if not(defined(beos) and not defined(haiku))}
    mbstate: mbstate_t;
{$endif not beos}
  begin
    result:=0;
    s:=str;
    oldlocale:=enterlocale;
{$if not(defined(beos) and not defined(haiku))}
    fillchar(mbstate,sizeof(mbstate),0);
{$endif not beos}
    repeat
{$if defined(beos) and not defined(haiku)}
      nextlen:=ptrint(mblen(s,MB_CUR_MAX));
{$else beos}
      nextlen:=ptrint(mbrlen(s,MB_CUR_MAX,@mbstate));
{$endif beos}
      { skip invalid/incomplete sequences }
      if (nextlen<0) then
        nextlen:=1;
      inc(result,1);
      inc(s,nextlen);
    until (nextlen=0);
    leavelocale(oldlocale);
  end;


function CodePointLength(const Str: PAnsiChar; maxlookahead: ptrint): PtrInt;
{$if not(defined(beos) and not defined(haiku))}
  var
    mbstate: mbstate_t;
    oldlocale: pointer;
{$endif not beos}
  begin
{$if defined(beos) and not defined(haiku)}
    result:=ptrint(mblen(str,maxlookahead));
{$else beos}
    fillchar(mbstate,sizeof(mbstate),0);
    oldlocale:=enterlocale;
    result:=ptrint(mbrlen(str,maxlookahead,@mbstate));
    leavelocale(oldlocale);
    { mbrlen can also return -2 for "incomplete but potentially valid character
      and data has been processed" }
    if result<0 then
      result:=-1;
{$endif beos}
  end;


function StrCompAnsi(s1,s2 : PAnsiChar): PtrInt;
  var
    oldlocale: pointer;
  begin
    oldlocale:=enterlocale;
    result:=strcoll(s1,s2);
    leavelocale(oldlocale);
  end;


function StrCompAnsiIntern(s1,s2 : PAnsiChar; len1, len2: PtrInt; canmodifys1, canmodifys2: boolean): PtrInt;
  var
    a,b: PAnsiChar;
    i: PtrInt;
  begin
    if not(canmodifys1) then
      getmem(a,len1+1)
    else
      a:=s1;
    for i:=0 to len1-1 do
      if s1[i]<>#0 then
        a[i]:=s1[i]
      else
        a[i]:=#32;
    a[len1]:=#0;

    if not(canmodifys2) then
      getmem(b,len2+1)
    else
      b:=s2;
    for i:=0 to len2-1 do
      if s2[i]<>#0 then
        b[i]:=s2[i]
      else
        b[i]:=#32;
    b[len2]:=#0;
    result:=StrCompAnsi(a,b);
    if not(canmodifys1) then
      freemem(a);
    if not(canmodifys2) then
      freemem(b);
  end;


function CompareStrAnsiString(const s1, s2: ansistring): PtrInt;
  begin
    { only #0 characters have to be replaced, in a copy }
    if (IndexByte(PAnsiChar(s1)^,length(s1),0)<0) and
       (IndexByte(PAnsiChar(s2)^,length(s2),0)<0) then
      result:=StrCompAnsi(PAnsiChar(s1),PAnsiChar(s2))
    else
      result:=StrCompAnsiIntern(PAnsiChar(s1),PAnsiChar(s2),length(s1),length(s2),false,false);
  end;


function AnsiCompareText(const S1, S2: ansistring): PtrInt;
  var
    a, b: AnsiString;
  begin
    a:=UpperAnsistring(s1);
    b:=UpperAnsistring(s2);
    result:=StrCompAnsiIntern(PAnsiChar(a),PAnsiChar(b),length(a),length(b),true,true);
  end;


function AnsiStrIComp(S1, S2: PAnsiChar): PtrInt;
  begin
    result:=AnsiCompareText(ansistring(s1),ansistring(s2));
  end;


function AnsiStrLComp(S1, S2: PAnsiChar; MaxLen: PtrUInt): PtrInt;
  var
    a, b: PAnsiChar;
begin
  if (maxlen=0) then
    exit(0);
  if (s1[maxlen]<>#0) then
    begin
      getmem(a,maxlen+1);
      move(s1^,a^,maxlen);
      a[maxlen]:=#0;
    end
  else
    a:=s1;
  if (s2[maxlen]<>#0) then
    begin
      getmem(b,maxlen+1);
      move(s2^,b^,maxlen);
      b[maxlen]:=#0;
    end
  else
    b:=s2;
  result:=StrCompAnsiIntern(a,b,maxlen,maxlen,a<>s1,b<>s2);
  if (a<>s1) then
    freemem(a);
  if (b<>s2) then
    freemem(b);
end;


function AnsiStrLIComp(S1, S2: PAnsiChar; MaxLen: PtrUInt): PtrInt;
  var
    a, b: ansistring;
begin
  if (maxlen=0) then
    exit(0);
  setlength(a,maxlen);
  move(s1^,a[1],maxlen);
  setlength(b,maxlen);
  move(s2^,b[1],maxlen);
  result:=AnsiCompareText(a,b);
end;


procedure ansi2pchar(const s: ansistring; const orgp: PAnsiChar; out p: PAnsiChar);
var
  newlen: sizeint;
begin
  newlen:=length(s);
  if newlen>strlen(orgp) then
    fpc_rangeerror;
  p:=orgp;
  if (newlen>0) then
    move(s[1],p[0],newlen);
  p[newlen]:=#0;
end;


function AnsiStrLower(Str: PAnsiChar): PAnsiChar;
var
  temp: ansistring;
begin
  temp:=loweransistring(str);
  ansi2pchar(temp,str,result);
end;


function AnsiStrUpper(Str: PAnsiChar): PAnsiChar;
var
  temp: ansistring;
begin
  temp:=upperansistring(str);
  ansi2pchar(temp,str,result);
end;


function envvarset(const varname: PAnsiChar): boolean;
var
  varval: PAnsiChar;
begin
  varval:=fpgetenv(varname);
  result:=
    assigned(varval) and
    (varval[0]<>#0);
end;


function GetStandardCodePage(const stdcp: TStandardCodePageEnum): TSystemCodePage;
var
  langinfo: PAnsiChar;
  oldlocale: pointer;
begin
{$ifdef FPCRTL_FILESYSTEM_UTF8}
  if stdcp=scpFileSystemSingleByte then
    begin
      result:=CP_UTF8;
      exit;
    end;
{$endif}
{$if defined(ios) or defined(iphonesim)}
  { Unix locale settings are ignored on iPhoneOS/iPhoneSimulator }
  result:=CP_UTF8;
{$else}
  { if none of the relevant LC_* environment variables are set, fall back to
    UTF-8 (this happens under some versions of OS X for GUI applications, which
    otherwise get CP_ASCII) }
  if envvarset('LC_ALL') or
     envvarset('LC_CTYPE') or
     envvarset('LANG') then
    begin
      oldlocale:=enterlocale;
      langinfo:=nl_langinfo(CODESET);
      leavelocale(oldlocale);
      { there's a bug in the Mac OS X 10.5 libc (based on FreeBSD's)
        that causes it to return an empty string of UTF-8 locales
        -> patch up (and in general, UTF-8 is a good default on
        Unix platforms) }
      if not assigned(langinfo) or
         (langinfo^=#0) then
        langinfo:='UTF-8';
      Result:=GetCodepageByName(ansistring(langinfo));
    end
  else
    Result:={$IFDEF FPC_DOTTEDUNITS}UnixApi.CP{$ELSE}unixcp{$ENDIF}.GetSystemCodepage;
{$endif}
end;

procedure SetStdIOCodePage(var T: Text); inline;
begin
  case TextRec(T).Mode of
    fmInput:TextRec(T).CodePage:=GetStandardCodePage(scpConsoleInput);
    fmOutput:TextRec(T).CodePage:=GetStandardCodePage(scpConsoleOutput);
  end;
end;

procedure SetStdIOCodePages; inline;
begin
  SetStdIOCodePage(Input);
  SetStdIOCodePage(Output);
  SetStdIOCodePage(ErrOutput);
  SetStdIOCodePage(StdOut);
  SetStdIOCodePage(StdErr);
end;

var
  OrgWideStringManager: TUnicodeStringManager;

Procedure SetCWideStringManager;
Var
  CWideStringManager : TUnicodeStringManager;
begin
  GetUnicodeStringManager(OrgWideStringManager);
  CWideStringManager:=OrgWideStringManager;
  With CWideStringManager do
    begin
      Wide2AnsiMoveProc:=@Wide2AnsiMove;
      Ansi2WideMoveProc:=@Ansi2WideMove;

      UpperWideStringProc:=@UpperWideString;
      LowerWideStringProc:=@LowerWideString;

      CompareWideStringProc:=@CompareWideString;
//      CompareTextWideStringProc:=@CompareTextWideString;

      CharLengthPCharProc:=@CharLengthPChar;
      CodePointLengthProc:=@CodePointLength;

      UpperAnsiStringProc:=@UpperAnsiString;
      LowerAnsiStringProc:=@LowerAnsiString;
      CompareStrAnsiStringProc:=@CompareStrAnsiString;
      CompareTextAnsiStringProc:=@AnsiCompareText;
      StrCompAnsiStringProc:=@StrCompAnsi;
      StrICompAnsiStringProc:=@AnsiStrIComp;
      StrLCompAnsiStringProc:=@AnsiStrLComp;
      StrLICompAnsiStringProc:=@AnsiStrLIComp;
      StrLowerAnsiStringProc:=@AnsiStrLower;
      StrUpperAnsiStringProc:=@AnsiStrUpper;
      ThreadInitProc:=@InitThread;
      ThreadFiniProc:=@FiniThread;
      { Unicode }
      Unicode2AnsiMoveProc:=@Wide2AnsiMove;
      Ansi2UnicodeMoveProc:=@Ansi2WideMove;
      UpperUnicodeStringProc:=@UpperWideString;
      LowerUnicodeStringProc:=@LowerWideString;
      CompareUnicodeStringProc:=@CompareWideString;
      { CodePage }
      GetStandardCodePageProc:=@GetStandardCodePage;
      Ansi2UnicodeBufProc:=@Ansi2UnicodeBuf;
      Unicode2AnsiBufProc:=@Unicode2AnsiBuf;
    end;
  SetUnicodeStringManager(CWideStringManager);
end;

var
  iconvlib:TLibHandle;

initialization
  SetCWideStringManager;

  { you have to call setlocale(LC_ALL,'') to initialise the langinfo stuff  }
  { with the information from the environment variables according to POSIX  }
  { (some OSes do this automatically, but e.g. Darwin and Solaris don't)    }
{$ifdef HAS_USELOCALE}
  { a library does not change the locale of the program that loads it }
  if IsLibrary then
    userlocale:=newlocale(LC_TEXT_MASK,'',nil)
  else
{$endif HAS_USELOCALE}
    setlocale(LC_ALL,'');

  { load iconv library and iconvctl function }
  iconvlib:=LoadLibrary(libprefix+libiconvname+'.'+SharedSuffix);
  if iconvlib=0 then
    iconvlib:=LoadLibrary(libprefix+libiconvname+'.'+SharedSuffix+'.6');
  if iconvlib<>0 then
    pointer(iconvctl):=GetProcAddress(iconvlib,iconvctlname);

  { set the DefaultSystemCodePage }
  DefaultSystemCodePage:=GetStandardCodePage(scpAnsi);
  DefaultFileSystemCodePage:=GetStandardCodePage(scpFileSystemSingleByte);
  DefaultRTLFileSystemCodePage:=DefaultFileSystemCodePage;

  SetStdIOCodePages;

  { init conversion tables for main program }
  InitThread;
finalization
  { fini conversion tables for main program }
  FiniThread;
  { unload iconv library }
  if iconvlib<>0 then
    FreeLibrary(iconvlib);
  { restore previous (probably default) widestring manager so that subsequent calls
    into the widestring manager won't trigger the finalized functionality }
  SetWideStringManager(OrgWideStringManager);
{$ifdef HAS_USELOCALE}
  if assigned(userlocale) then
    freelocale(userlocale);
{$endif HAS_USELOCALE}
end.
