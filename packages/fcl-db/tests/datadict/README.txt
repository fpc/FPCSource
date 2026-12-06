Data dictionary test fixtures
=============================

Files
-----
fixture-<engine>.sql        creates the fixture schema and a few sample rows
fixture-<engine>-drop.sql   removes it again; run before the create script
v1-sample.fpd               version 1 ini dictionary (model tests)

<engine> is firebird, postgresql, sqlite, mysql, mssql or oracle. The test
helper DDFixtureName (testddutils.pp) maps the TSQLServerType of the current
connection to this name.

The scripts are run by RunDDScriptFile in testddutils.pp through TSQLScript:
- statements end with ';' ;
- procedural bodies are wrapped in SET TERM ^ ; ... SET TERM ; ^ for every
  engine except PostgreSQL, which uses $$ quoting. SET TERM is handled by
  TSQLScript, so apart from the Firebird script (isql-fb accepts it) these
  scripts are not meant for the native command-line clients;
- every statement is committed on its own;
- errors in a drop script are ignored, so it can run on an empty database.

All objects are named in lower case without quotes and start with dd_, so
they do not collide with other tests that use the same database. Firebird and
Oracle store the names in upper case.

Cross-engine test
-----------------
testddcrossengine.pp loads the fixture of the current connection, imports it,
translates the dictionary with TDDDictionaryTranslator (fpddtranslate.pp) to
the dialect of a second server, runs the generated script in a scratch
database there (TDDScratchDatabase), imports that database again and compares
it with the translated dictionary. The second server is the database.ini
section named by the CrossTarget key of the [datadict] section:

  [datadict]
  CrossTarget=postgresql

The section must use connectorparams interbase, postgresql, sqlite3 or mssql, and
must differ from the current section; otherwise the test is ignored. Run the
interbase section with CrossTarget=postgresql and the postgresql section with
CrossTarget=interbase to test both directions. Procedures, triggers and
exceptions are not translated: the translator reports them and the script
contains them as comment blocks, so they are left out of the comparison, as
are roles and grants. The offline part of the test generates scripts from
the reference dictionary of every server type for every registered dialect.

Reference dictionary
--------------------
BuildDDReference(DD, ServerType) in testddutils.pp fills a TFPDataDictionary
with the schema below as seen on one server type; ssUnknown gives the logical
schema with every feature. DDFixtureFeatures tells which parts a server has.
Conventions of the reference:
- FieldType/Size/Precision are the portable type (NUMERIC(p,s) is ftBCD with
  Size=s, Precision=p); DBTypeName is only set for the PostgreSQL enum column
  and the MySQL ENUM column;
- Required and DBDefault are the values declared on the column; a column
  based on a domain has DomainName and inherits NOT NULL and the default
  from the domain (FieldIsRequired gives the effective value);
- the primary key is an index with ixPrimary whose IndexName and
  ConstraintName are the constraint name (PRIMARY on MySQL); indexes created
  implicitly for unique constraints and foreign keys are not in the reference;
- MySQL does not tell unique indexes from unique constraints, so its
  reference has ux_dd_product_description as a unique constraint; its
  triggers have Position 1 and the function its declared return type;
- identity columns use IdentityKind/IdentityStart/IdentityIncrement;
- procedure and trigger bodies are only filled for Firebird and ssUnknown;
  view result columns (TDDViewDef.Fields) are left empty.
TDDDictionaryComparer.AddImportIgnores(ServerType) sets up the comparer for
checking an import against the reference.

Validated server versions: Firebird 4.0.5, PostgreSQL 16, SQLite 3.45,
Oracle 23ai Free (23.26), MySQL 8.0.46. The MySQL script targets 8.0.16 or
later and the SQL Server script 2016 or later.


Logical schema
==============
The list below is the reference for import assertions. "Not on X" means the
engine has no such feature and the object or property is left out.

Schemas
-------
dd_extra       second schema, holds dd_audit_log. PostgreSQL and SQL Server
               (CREATE SCHEMA), MySQL (CREATE DATABASE). Elsewhere
               dd_audit_log is in the default schema.

Domains
-------
dd_d_code      VARCHAR(10) NOT NULL, CHECK (VALUE = UPPER(VALUE));
               Firebird with CHARACTER SET UTF8
dd_d_amount    NUMERIC(15,2) DEFAULT 0, CHECK (VALUE >= 0)
dd_d_flag      SMALLINT DEFAULT 0 NOT NULL, CHECK (VALUE IN (0, 1))
               Firebird and PostgreSQL: CREATE DOMAIN.
               SQL Server: alias types (CREATE TYPE ... FROM) with base type
               and nullability only; defaults and checks are on the columns.
               SQLite, MySQL, Oracle: no domains; the columns use the base
               type and the checks become table check constraints named
               ck_dd_customer_code, ck_dd_customer_credit_limit,
               ck_dd_customer_is_vip and ck_dd_order_total.

User types
----------
dd_t_status    PostgreSQL ENUM ('new', 'paid', 'shipped', 'cancelled').
               MySQL: inline ENUM column type on dd_order.status.
               Others: VARCHAR(10) with check constraint ck_dd_order_status.

Sequences
---------
dd_seq_invoice START WITH 1000 INCREMENT BY 10
dd_seq_ticket  START WITH 1 INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999 CYCLE
               CACHE 5 (PostgreSQL: AS integer, SQL Server: AS int; the
               reference has DataType ftInteger there, bigint is ftUnknown).
               Firebird: plain sequence, it has no min/max/cycle/cache.
               Not on SQLite or MySQL.
               Oracle: MINVALUE 1 is the default and does not show in the
               import; the start value is the next value of the sequence.

Exceptions
----------
dd_e_negative_stock  'Stock cannot become negative'. Firebird only; the
               other engines raise the same text in dd_tr_product_stock.

Tables
------
dd_audit_log (dd_extra.dd_audit_log where schemas exist)
  id           BIGINT identity, GENERATED ALWAYS, START WITH 1000
               INCREMENT BY 5. SQL Server IDENTITY(1000, 5); MySQL
               AUTO_INCREMENT with table option AUTO_INCREMENT = 1000;
               SQLite INTEGER PRIMARY KEY AUTOINCREMENT (no start/increment);
               Oracle NUMBER(19)
  table_name   VARCHAR(63) NOT NULL
  operation    CHAR(1) NOT NULL
  logged_at    TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL (SQL Server
               datetime2 DEFAULT SYSDATETIME())
  pk_dd_audit_log            PRIMARY KEY (id) (SQLite: unnamed, part of id)
  ck_dd_audit_log_operation  CHECK (operation IN ('I', 'U', 'D'))

dd_customer
  id           INTEGER identity, GENERATED BY DEFAULT (SQL Server
               IDENTITY(1, 1), MySQL AUTO_INCREMENT, SQLite INTEGER PRIMARY
               KEY AUTOINCREMENT, Oracle NUMBER(10))
  code         dd_d_code
  name         VARCHAR(100) NOT NULL with a collation:
               Firebird CHARACTER SET UTF8 COLLATE UNICODE_CI,
               PostgreSQL COLLATE "C", SQLite COLLATE NOCASE,
               MySQL CHARACTER SET utf8mb4 COLLATE utf8mb4_bin,
               SQL Server nvarchar(100) COLLATE Latin1_General_CS_AS,
               Oracle VARCHAR2(100 CHAR) without collation
               (needs MAX_STRING_SIZE=EXTENDED)
  email        VARCHAR(200) NULL
  credit_limit dd_d_amount
  is_active    BOOLEAN DEFAULT TRUE NOT NULL (SQL Server bit DEFAULT 1;
               MySQL BOOLEAN is TINYINT(1))
  is_vip       dd_d_flag
  created_at   TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL (MySQL DATETIME,
               SQL Server datetime2 DEFAULT SYSDATETIME())
  updated_at   TIMESTAMP WITH TIME ZONE NULL (PostgreSQL timestamptz,
               SQL Server datetimeoffset; MySQL and SQLite plain TIMESTAMP)
  notes        text blob (Firebird BLOB SUB_TYPE TEXT CHARACTER SET UTF8,
               PostgreSQL/SQLite/MySQL TEXT, SQL Server nvarchar(max),
               Oracle CLOB)
  pk_dd_customer       PRIMARY KEY (id) (SQLite: unnamed, part of id)
  uq_dd_customer_code  UNIQUE (code)
  comment on table: 'Customers'
  comment on column name: 'Customer display name'
  (SQL Server: MS_Description extended properties; MySQL: inline COMMENT;
  not on SQLite)

dd_product
  product_code   CHAR(8) NOT NULL
  description    VARCHAR(200) NOT NULL
  legacy_code    CHAR(4) with a character set where supported: Firebird
                 ISO8859_1, MySQL latin1, SQL Server COLLATE
                 Latin1_General_CI_AS
  price          NUMERIC(12,4) NOT NULL
  price_incl     computed column price * 1.21: Firebird COMPUTED BY,
                 PostgreSQL NUMERIC(16,4) GENERATED ALWAYS ... STORED,
                 SQL Server AS (...) PERSISTED, MySQL/SQLite/Oracle
                 NUMERIC(16,4) GENERATED ALWAYS ... VIRTUAL
  weight         DOUBLE PRECISION (MySQL DOUBLE, SQL Server float,
                 Oracle BINARY_DOUBLE)
  weight_ratio   single precision float (FLOAT, REAL, Oracle BINARY_FLOAT)
  qty_small      SMALLINT (Oracle NUMBER(5))
  stock          INTEGER DEFAULT 0 NOT NULL (Oracle NUMBER(10))
  total_sold     BIGINT DEFAULT 0 (Oracle NUMBER(19))
  available_from DATE
  available_time TIME; not on Oracle
  photo          binary blob (BLOB SUB_TYPE BINARY, bytea, BLOB,
                 varbinary(max))
  pk_dd_product        PRIMARY KEY (product_code)
  ck_dd_product_price  CHECK (price >= 0)

dd_order
  order_year   SMALLINT NOT NULL (Oracle NUMBER(5))
  order_no     INTEGER NOT NULL (Oracle NUMBER(10))
  customer_id  INTEGER NOT NULL
  order_date   DATE DEFAULT CURRENT_DATE NOT NULL (MySQL DEFAULT
               (CURRENT_DATE), SQL Server CAST(GETDATE() AS date),
               Oracle TRUNC(SYSDATE))
  status       dd_t_status DEFAULT 'new' NOT NULL (see User types)
  invoice_no   BIGINT NULL
  total        dd_d_amount
  pk_dd_order           PRIMARY KEY (order_year, order_no), composite PK
  fk_dd_order_customer  FOREIGN KEY (customer_id) REFERENCES dd_customer (id)
                        ON UPDATE CASCADE (Oracle: no ON UPDATE)
  ck_dd_order_status    see User types

dd_order_line
  order_year   SMALLINT NOT NULL
  order_no     INTEGER NOT NULL
  line_no      SMALLINT NOT NULL
  product_code CHAR(8) NULL
  quantity     INTEGER NOT NULL
  unit_price   NUMERIC(12,4) NOT NULL
  discount     NUMERIC(5,2) DEFAULT 0 NOT NULL
  pk_dd_order_line          PRIMARY KEY (order_year, order_no, line_no)
  fk_dd_order_line_order    FOREIGN KEY (order_year, order_no)
                            REFERENCES dd_order (order_year, order_no)
                            ON DELETE CASCADE ON UPDATE CASCADE,
                            composite FK (Oracle: ON DELETE CASCADE only)
  fk_dd_order_line_product  FOREIGN KEY (product_code)
                            REFERENCES dd_product (product_code)
                            ON DELETE SET NULL ON UPDATE CASCADE
                            (Oracle: ON DELETE SET NULL only)
  ck_dd_order_line_quantity  CHECK (quantity > 0)
  ck_dd_order_line_discount  CHECK (discount >= 0 AND discount <= 100)

Indexes
-------
ix_dd_customer_name         dd_customer (name)
ix_dd_customer_email_lower  expression index on LOWER(email): Firebird
                            COMPUTED BY, MySQL ((LOWER(email))); not on
                            SQL Server
ix_dd_order_date_desc       dd_order (order_date DESC); Firebird CREATE
                            DESCENDING INDEX
ix_dd_order_customer_date   dd_order (customer_id, order_date)
ix_dd_order_open            partial index dd_order (customer_id)
                            WHERE status <> 'cancelled': PostgreSQL, SQLite,
                            SQL Server (filtered index) only
ux_dd_product_description   UNIQUE dd_product (description)
ix_dd_product_legacy_hash   PostgreSQL only: USING hash (legacy_code)
Indexes created implicitly for primary keys, unique constraints and (MySQL)
foreign keys come in addition to these.

Views
-----
dd_v_order_total (order_year, order_no, customer_id, line_total)
  SELECT o.order_year, o.order_no, o.customer_id, SUM(l.quantity * l.unit_price)
  FROM dd_order o JOIN dd_order_line l ON l.order_year = o.order_year
  AND l.order_no = o.order_no GROUP BY o.order_year, o.order_no, o.customer_id
dd_v_customer_total (id, code, name, total), a view on a view
  SELECT c.id, c.code, c.name, SUM(t.line_total)
  FROM dd_customer c JOIN dd_v_order_total t ON t.customer_id = c.id
  GROUP BY c.id, c.code, c.name
  comment: 'Order totals per customer' (not on MySQL or SQLite)

Routines (not on SQLite)
--------
dd_p_add_line (a_order_year SMALLINT, a_order_no INTEGER,
               a_product_code CHAR(8), a_quantity INTEGER)
  procedure; inserts the next line of an order with the product price.
  SQL Server parameters are @a_...; Oracle parameters are IN NUMBER/CHAR.
dd_f_order_total (a_order_year SMALLINT, a_order_no INTEGER)
               RETURNS NUMERIC(15,2)
  function; sum of quantity * unit_price of an order.
  PostgreSQL: LANGUAGE sql STABLE (Volatility volStable); MySQL: READS SQL DATA
  (DataAccess dacReadsSQLData); Oracle: RETURN NUMBER.
PostgreSQL also has the trigger functions dd_tf_order_line_audit and
dd_tf_product_stock (RETURNS trigger, plpgsql).

Triggers
--------
dd_tr_order_line_audit  on dd_order_line, AFTER INSERT OR UPDATE OR DELETE,
                        for each row; writes ('dd_order_line', 'I'|'U'|'D')
                        to dd_audit_log. Firebird POSITION 10.
                        MySQL and SQLite: AFTER INSERT only (one event per
                        trigger). SQL Server: statement trigger
                        AFTER INSERT, UPDATE, DELETE writing one row per
                        affected row.
dd_tr_product_stock     on dd_product, BEFORE UPDATE, for each row; fails
                        when NEW.stock < 0. Firebird POSITION 0 raising
                        dd_e_negative_stock; Oracle WHEN (NEW.stock < 0);
                        SQLite BEFORE UPDATE OF stock ... WHEN; SQL Server
                        AFTER UPDATE with THROW (no BEFORE triggers).

Roles and grants (not on SQLite)
----------------
dd_r_reader   role
  GRANT SELECT ON dd_customer TO dd_r_reader
  GRANT SELECT ON dd_v_customer_total TO dd_r_reader
  GRANT EXECUTE ON PROCEDURE dd_p_add_line TO dd_r_reader
  PostgreSQL also: GRANT USAGE ON SCHEMA dd_extra TO dd_r_reader.
  Roles are server-wide on PostgreSQL and MySQL.

Sample data
-----------
dd_customer   ('ACME', 'Acme Corporation', 'Sales@Acme.example')
dd_product    ('P0000001', 'Widget', price 10, stock 100)
              ('P0000002', 'Gadget', price 5.5, stock 50)
dd_order      (2024, 1) for ACME
dd_order_line two lines of quantity 3 added with dd_p_add_line (SQLite:
              plain inserts); dd_v_customer_total.total for ACME is 46.5 and
              dd_audit_log has 2 rows.
