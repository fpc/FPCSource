/*
  Data dictionary fixture for Microsoft SQL Server 2016 and later.
  Logical schema: see README.txt in this directory.
  Run fixture-mssql-drop.sql first; module bodies are terminated with ^ after SET TERM.
*/

SET ANSI_NULLS ON;
SET ANSI_PADDING ON;
SET ANSI_WARNINGS ON;
SET ARITHABORT ON;
SET CONCAT_NULL_YIELDS_NULL ON;
SET QUOTED_IDENTIFIER ON;

CREATE SCHEMA dd_extra;

CREATE TYPE dd_d_code FROM varchar(10) NOT NULL;
CREATE TYPE dd_d_amount FROM numeric(15,2) NULL;
CREATE TYPE dd_d_flag FROM smallint NOT NULL;

CREATE SEQUENCE dd_seq_invoice AS bigint START WITH 1000 INCREMENT BY 10;
CREATE SEQUENCE dd_seq_ticket AS int START WITH 1 INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999 CYCLE CACHE 5;

CREATE TABLE dd_extra.dd_audit_log (
  id bigint IDENTITY(1000, 5) NOT NULL,
  table_name varchar(63) NOT NULL,
  operation char(1) NOT NULL,
  logged_at datetime2 DEFAULT SYSDATETIME() NOT NULL,
  CONSTRAINT pk_dd_audit_log PRIMARY KEY (id),
  CONSTRAINT ck_dd_audit_log_operation CHECK (operation IN ('I', 'U', 'D'))
);

CREATE TABLE dd_customer (
  id int IDENTITY(1, 1) NOT NULL,
  code dd_d_code,
  name nvarchar(100) COLLATE Latin1_General_CS_AS NOT NULL,
  email varchar(200) NULL,
  credit_limit dd_d_amount DEFAULT 0,
  is_active bit DEFAULT 1 NOT NULL,
  is_vip dd_d_flag DEFAULT 0,
  created_at datetime2 DEFAULT SYSDATETIME() NOT NULL,
  updated_at datetimeoffset NULL,
  notes nvarchar(max) NULL,
  CONSTRAINT pk_dd_customer PRIMARY KEY (id),
  CONSTRAINT uq_dd_customer_code UNIQUE (code),
  CONSTRAINT ck_dd_customer_code CHECK (code = UPPER(code)),
  CONSTRAINT ck_dd_customer_credit_limit CHECK (credit_limit >= 0),
  CONSTRAINT ck_dd_customer_is_vip CHECK (is_vip IN (0, 1))
);

CREATE TABLE dd_product (
  product_code char(8) NOT NULL,
  description varchar(200) NOT NULL,
  legacy_code char(4) COLLATE Latin1_General_CI_AS NULL,
  price numeric(12,4) NOT NULL,
  price_incl AS (price * 1.21) PERSISTED,
  weight float NULL,
  weight_ratio real NULL,
  qty_small smallint NULL,
  stock int DEFAULT 0 NOT NULL,
  total_sold bigint DEFAULT 0 NULL,
  available_from date NULL,
  available_time time NULL,
  photo varbinary(max) NULL,
  CONSTRAINT pk_dd_product PRIMARY KEY (product_code),
  CONSTRAINT ck_dd_product_price CHECK (price >= 0)
);

CREATE TABLE dd_order (
  order_year smallint NOT NULL,
  order_no int NOT NULL,
  customer_id int NOT NULL,
  order_date date DEFAULT CAST(GETDATE() AS date) NOT NULL,
  status varchar(10) DEFAULT 'new' NOT NULL,
  invoice_no bigint NULL,
  total dd_d_amount DEFAULT 0,
  CONSTRAINT pk_dd_order PRIMARY KEY (order_year, order_no),
  CONSTRAINT fk_dd_order_customer FOREIGN KEY (customer_id)
    REFERENCES dd_customer (id) ON UPDATE CASCADE,
  CONSTRAINT ck_dd_order_status CHECK (status IN ('new', 'paid', 'shipped', 'cancelled')),
  CONSTRAINT ck_dd_order_total CHECK (total >= 0)
);

CREATE TABLE dd_order_line (
  order_year smallint NOT NULL,
  order_no int NOT NULL,
  line_no smallint NOT NULL,
  product_code char(8) NULL,
  quantity int NOT NULL,
  unit_price numeric(12,4) NOT NULL,
  discount numeric(5,2) DEFAULT 0 NOT NULL,
  CONSTRAINT pk_dd_order_line PRIMARY KEY (order_year, order_no, line_no),
  CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)
    REFERENCES dd_order (order_year, order_no) ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT fk_dd_order_line_product FOREIGN KEY (product_code)
    REFERENCES dd_product (product_code) ON DELETE SET NULL ON UPDATE CASCADE,
  CONSTRAINT ck_dd_order_line_quantity CHECK (quantity > 0),
  CONSTRAINT ck_dd_order_line_discount CHECK (discount >= 0 AND discount <= 100)
);

CREATE INDEX ix_dd_customer_name ON dd_customer (name);
CREATE INDEX ix_dd_order_date_desc ON dd_order (order_date DESC);
CREATE INDEX ix_dd_order_customer_date ON dd_order (customer_id, order_date);
CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE status <> 'cancelled';
CREATE UNIQUE INDEX ux_dd_product_description ON dd_product (description);

CREATE VIEW dd_v_order_total (order_year, order_no, customer_id, line_total) AS
  SELECT o.order_year, o.order_no, o.customer_id, SUM(l.quantity * l.unit_price)
  FROM dd_order o
  JOIN dd_order_line l ON l.order_year = o.order_year AND l.order_no = o.order_no
  GROUP BY o.order_year, o.order_no, o.customer_id;

CREATE VIEW dd_v_customer_total (id, code, name, total) AS
  SELECT c.id, c.code, c.name, SUM(t.line_total)
  FROM dd_customer c
  JOIN dd_v_order_total t ON t.customer_id = c.id
  GROUP BY c.id, c.code, c.name;

SET TERM ^ ;

CREATE PROCEDURE dd_p_add_line @a_order_year smallint, @a_order_no int, @a_product_code char(8), @a_quantity int
AS
BEGIN
  SET NOCOUNT ON;
  DECLARE @v_line_no smallint;
  SELECT @v_line_no = COALESCE(MAX(line_no), 0) + 1 FROM dd_order_line
    WHERE order_year = @a_order_year AND order_no = @a_order_no;
  INSERT INTO dd_order_line (order_year, order_no, line_no, product_code, quantity, unit_price)
    SELECT @a_order_year, @a_order_no, @v_line_no, product_code, @a_quantity, price
    FROM dd_product WHERE product_code = @a_product_code;
END^

CREATE FUNCTION dd_f_order_total (@a_order_year smallint, @a_order_no int) RETURNS numeric(15,2)
AS
BEGIN
  RETURN (SELECT COALESCE(SUM(quantity * unit_price), 0) FROM dbo.dd_order_line
          WHERE order_year = @a_order_year AND order_no = @a_order_no);
END^

CREATE TRIGGER dd_tr_order_line_audit ON dd_order_line AFTER INSERT, UPDATE, DELETE
AS
BEGIN
  SET NOCOUNT ON;
  INSERT INTO dd_extra.dd_audit_log (table_name, operation)
    SELECT 'dd_order_line', CASE WHEN EXISTS (SELECT 1 FROM deleted) THEN 'U' ELSE 'I' END FROM inserted
    UNION ALL
    SELECT 'dd_order_line', 'D' FROM deleted WHERE NOT EXISTS (SELECT 1 FROM inserted);
END^

CREATE TRIGGER dd_tr_product_stock ON dd_product AFTER UPDATE
AS
BEGIN
  SET NOCOUNT ON;
  IF EXISTS (SELECT 1 FROM inserted WHERE stock < 0)
    THROW 50001, 'Stock cannot become negative', 1;
END^

SET TERM ; ^

EXEC sp_addextendedproperty @name = N'MS_Description', @value = N'Customers',
  @level0type = N'SCHEMA', @level0name = N'dbo', @level1type = N'TABLE', @level1name = N'dd_customer';
EXEC sp_addextendedproperty @name = N'MS_Description', @value = N'Customer display name',
  @level0type = N'SCHEMA', @level0name = N'dbo', @level1type = N'TABLE', @level1name = N'dd_customer',
  @level2type = N'COLUMN', @level2name = N'name';
EXEC sp_addextendedproperty @name = N'MS_Description', @value = N'Order totals per customer',
  @level0type = N'SCHEMA', @level0name = N'dbo', @level1type = N'VIEW', @level1name = N'dd_v_customer_total';

CREATE ROLE dd_r_reader;
GRANT SELECT ON dd_customer TO dd_r_reader;
GRANT SELECT ON dd_v_customer_total TO dd_r_reader;
GRANT EXECUTE ON dd_p_add_line TO dd_r_reader;

INSERT INTO dd_customer (code, name, email) VALUES ('ACME', 'Acme Corporation', 'Sales@Acme.example');
INSERT INTO dd_product (product_code, description, price, stock) VALUES ('P0000001', 'Widget', 10, 100);
INSERT INTO dd_product (product_code, description, price, stock) VALUES ('P0000002', 'Gadget', 5.5, 50);
INSERT INTO dd_order (order_year, order_no, customer_id) SELECT 2024, 1, id FROM dd_customer WHERE code = 'ACME';
EXEC dd_p_add_line 2024, 1, 'P0000001', 3;
EXEC dd_p_add_line 2024, 1, 'P0000002', 3;

SET ANSI_WARNINGS OFF;
