{ %PUNIT }
{ %TARGET=linux,freebsd,openbsd,netbsd,dragonfly,darwin,solaris,haiku,aix,android,win32,win64 }
{ Unit tests of fcl-base }
program testfclbase;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}
  cthreads,
  {$ENDIf}
  resstrfinal, // finalized after gettext and sysutils
  punit,
  utcbasenenc,
  utcascii85,
  utcExprParsOps,
  utcExprParsAggr,
  utcExprBuiltin,
  utcExprParsParser,
  utcExprParsScanner,
  utcFPHashObjectList,
  utcFPTemplate,
  utcIniFile,
  utclzw,
  utcObjectList,
  utcMaskUtils,
  utcObjectStack,
  utcQueue,
  utcOrderedList,
  utcObjectQueue,
  utcStack,
  utcCSVDocument,
  utcCSVReadWrite,
  utcBufferedFileStream,
  utcClassList,
  utcComponentList,
  utcFPObjectList,
  utcFPStringHashTable,
  utcFPObjectHashTable,
  utcExprParsNodes,
  utcInterlocked,
  utcCountdownEvent,
  utcSynchroObject,
  utcConditionVariable,
  utcLightweight,
  utcDirwatch,
  utcThreadPool,
  utcEventLog,
  utcCustApp,
  utcFPTimer,
  utcGetText,
  utcSingleInstance,
  utcURIParser,
  utcFPHashList,
  utcBucketList,
  utcNullStream,
  utcBinaryStreams
  ;

var
  lSuite : PSuite;

begin
  utcFPObjectList.RegisterTests;
  utcObjectList.RegisterTests;
  utcComponentList.RegisterTests;
  utcClassList.RegisterTests;
  utcOrderedList.RegisterTests;
  utcStack.RegisterTests;
  utcObjectStack.RegisterTests;
  utcQueue.RegisterTests;
  utcObjectQueue.RegisterTests;
  utcFPHashObjectList.RegisterTests;
  utcFPStringHashTable.RegisterTests;
  utcFPObjectHashTable.RegisterTests;
  utcBufferedFileStream.RegisterTests;
  utcIniFile.RegisterTests;
  utcCSVReadWrite.RegisterTests;
  utcMaskUtils.RegisterTests;
  utcCSVDocument.RegisterTests;
  utcfptemplate.RegisterTests;
  utcbasenenc.RegisterTests;
  utcascii85.RegisterTests;
  utclzw.RegisterTests;
  lSuite:=AddSuite('ExpressionParser');
  utcExprParsScanner.RegisterTests(lSuite);
  utcExprParsNodes.RegisterTests(lSuite);
  utcExprParsOps.RegisterTests(lSuite);
  utcExprParsAggr.RegisterTests(lSuite);
  utcExprBuiltin.RegisterTests(lSuite);
  utcInterlocked.RegisterTests;
  utcCountdownEvent.RegisterTests;
  utcSynchroObject.RegisterTests;
  utcConditionVariable.RegisterTests;
  utcLightweight.RegisterTests;
  utcDirwatch.RegisterTests;
  utcThreadPool.RegisterTests;
  utcEventLog.RegisterTests;
  utcCustApp.RegisterTests;
  utcFPTimer.RegisterTests;
  utcGetText.RegisterTests;
  utcSingleInstance.RegisterTests;
  utcURIParser.RegisterTests;
  utcFPHashList.RegisterTests;
  utcBucketList.RegisterTests;
  utcNullStream.RegisterTests;
  utcBinaryStreams.RegisterTests;
  RunAllSysTests;
end.

