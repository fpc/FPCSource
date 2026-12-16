{
  Contains the MySQL calls for MySQL 8.3
  (MYSQL_FIELD of 8.3.0 has no def and def_length)
}

{$IFNDEF FPC_DOTTEDUNITS}
unit mysql83dyn;
{$ENDIF FPC_DOTTEDUNITS}

{$DEFINE LinkDynamically}
{$DEFINE MYSQL83}

{$i mysql.inc}

end.
