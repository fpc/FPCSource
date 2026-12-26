
// general purpose unix routines for syscall based *nix system unit.

{$ifndef FPC_USE_LIBC}
Function fpgetenv(name:pansichar):pansichar;[public, alias : 'FPC_SYSC_FPGETENVPCHAR'];

var
  p     : ppansichar;
  np,cp : pansichar;
  len,i : longint;
Begin
  p:=CurrentEnvP;
  if (name=nil) or (p=NIL) Then
   exit(NIL);
  np:=name;
  while (np^<>#0) and (np^<>'=') DO
   inc(np);
  len:=np-name;
  while (p^<>NIL) DO
   Begin
    cp:=p^;
    np:=name;
    i:=len;
    while (i<>0) and (cp^<>#0) DO
      Begin
        if cp^<>np^ Then
          Begin
           inc(cp); inc(np);
           break;
         End;
        inc(cp); inc(np);
        dec(i)
      End;
    if (i=0) and (cp^='=') Then
        exit(cp+1);
   inc(p);
  end;
 fpgetenv:=nil;
End;
{$ENDIF}

