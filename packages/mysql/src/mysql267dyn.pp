{
  Contains the MySQL calls for MySQL 26.7 and newer
}

{$IFNDEF FPC_DOTTEDUNITS}
unit mysql267dyn;
{$ENDIF FPC_DOTTEDUNITS}

{$DEFINE LinkDynamically}
{$DEFINE MYSQL267}

{$i mysql.inc}

end.
