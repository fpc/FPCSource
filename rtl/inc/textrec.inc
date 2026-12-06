{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by the Free Pascal development team

    Textrec record definition

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{
  This file contains the definition of the textrec record.
  It is put separately, so it is available outside the system
  unit without sacrificing TP compatibility.
}

const
{$ifdef CPUAVR}
  TextRecNameLength = 16;
  TextRecBufSize    = 16;
{$else CPUAVR}
  TextRecNameLength = 256;
  TextRecBufSize    = 256;
{$endif CPUAVR}
type
  TLineEndStr = string [3];
  TextBuf = array[0..TextRecBufSize-1] of ansichar;
  TTextBuf = TextBuf;

  { using packed makes the compiler to generate ugly code on some CPUs, further
    using packed causes the compiler to handle arrays of text wrongly, see  see tw0754 e.g. on arm  }
  TextRec = Record
    Handle    : THandle;
{$if defined(CPU8) or defined(CPU16)}
    Mode      : Word;
{$else}
    Mode      : longint;
{$endif}
    bufsize   : SizeInt;
    _private  : SizeInt;
    bufpos,
    bufend    : SizeInt;
    bufptr    : ^textbuf;
    openfunc,
    inoutfunc,
    flushfunc,
    closefunc : codepointer;
    UserData  : array[1..32] of byte;
    name      : array[0..textrecnamelength-1] of TFileTextRecChar;
    LineEnd   : TLineEndStr;
    buffer    : textbuf;
    CodePage  : TSystemCodePage;
{$ifdef FPC_HAS_FEATURE_UNICODESTRINGS}
    FullName  : Pointer;
{$endif FPC_HAS_FEATURE_UNICODESTRINGS}

    { These pointers are set in SetTextCodePage (which can explicitly enable UTF-16),
      to avoid linking the functions if the application doesn’t call SetTextCodePage at all. }
{$ifdef FPC_HAS_FEATURE_ANSISTRINGS}
    ReadUTF16Buf: procedure(var t: TextRec);
    WriteUTF16Buf: procedure(var t: TextRec; aFinal: Boolean);
    { Incomplete UTF-16 character read from a CP_UTF16 or CP_UTF16BE file: byte count in [0], bytes in [1..3] }
    UTF16Rest : array[0..3] of byte;
{$endif FPC_HAS_FEATURE_ANSISTRINGS}
  End;

