/*
  Data dictionary fixture for SQLite 3.31 and later.
  Logical schema: see README.txt in this directory.
  Run fixture-sqlite-drop.sql first; trigger bodies are terminated with ^ after SET TERM.
*/

CREATE TABLE dd_audit_log (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  table_name VARCHAR(63) NOT NULL,
  operation CHAR(1) NOT NULL,
  logged_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
  CONSTRAINT ck_dd_audit_log_operation CHECK (operation IN ('I', 'U', 'D'))
);

CREATE TABLE dd_customer (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  code VARCHAR(10) NOT NULL,
  name VARCHAR(100) NOT NULL COLLATE NOCASE,
  email VARCHAR(200),
  credit_limit NUMERIC(15,2) DEFAULT 0,
  is_active BOOLEAN DEFAULT TRUE NOT NULL,
  is_vip SMALLINT DEFAULT 0 NOT NULL,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
  updated_at TIMESTAMP,
  notes TEXT,
  CONSTRAINT uq_dd_customer_code UNIQUE (code),
  CONSTRAINT ck_dd_customer_code CHECK (code = UPPER(code)),
  CONSTRAINT ck_dd_customer_credit_limit CHECK (credit_limit >= 0),
  CONSTRAINT ck_dd_customer_is_vip CHECK (is_vip IN (0, 1))
);

CREATE TABLE dd_product (
  product_code CHAR(8) NOT NULL,
  description VARCHAR(200) NOT NULL,
  legacy_code CHAR(4),
  price NUMERIC(12,4) NOT NULL,
  price_incl NUMERIC(16,4) GENERATED ALWAYS AS (price * 1.21) VIRTUAL,
  weight DOUBLE PRECISION,
  weight_ratio REAL,
  qty_small SMALLINT,
  stock INTEGER DEFAULT 0 NOT NULL,
  total_sold BIGINT DEFAULT 0,
  available_from DATE,
  available_time TIME,
  photo BLOB,
  CONSTRAINT pk_dd_product PRIMARY KEY (product_code),
  CONSTRAINT ck_dd_product_price CHECK (price >= 0)
);

CREATE TABLE dd_order (
  order_year SMALLINT NOT NULL,
  order_no INTEGER NOT NULL,
  customer_id INTEGER NOT NULL,
  order_date DATE DEFAULT CURRENT_DATE NOT NULL,
  status VARCHAR(10) DEFAULT 'new' NOT NULL,
  invoice_no BIGINT,
  total NUMERIC(15,2) DEFAULT 0,
  CONSTRAINT pk_dd_order PRIMARY KEY (order_year, order_no),
  CONSTRAINT fk_dd_order_customer FOREIGN KEY (customer_id)
    REFERENCES dd_customer (id) ON UPDATE CASCADE,
  CONSTRAINT ck_dd_order_status CHECK (status IN ('new', 'paid', 'shipped', 'cancelled')),
  CONSTRAINT ck_dd_order_total CHECK (total >= 0)
);

CREATE TABLE dd_order_line (
  order_year SMALLINT NOT NULL,
  order_no INTEGER NOT NULL,
  line_no SMALLINT NOT NULL,
  product_code CHAR(8),
  quantity INTEGER NOT NULL,
  unit_price NUMERIC(12,4) NOT NULL,
  discount NUMERIC(5,2) DEFAULT 0 NOT NULL,
  CONSTRAINT pk_dd_order_line PRIMARY KEY (order_year, order_no, line_no),
  CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)
    REFERENCES dd_order (order_year, order_no) ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT fk_dd_order_line_product FOREIGN KEY (product_code)
    REFERENCES dd_product (product_code) ON DELETE SET NULL ON UPDATE CASCADE,
  CONSTRAINT ck_dd_order_line_quantity CHECK (quantity > 0),
  CONSTRAINT ck_dd_order_line_discount CHECK (discount >= 0 AND discount <= 100)
);

CREATE INDEX ix_dd_customer_name ON dd_customer (name);
CREATE INDEX ix_dd_customer_email_lower ON dd_customer (lower(email));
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

CREATE TRIGGER dd_tr_order_line_audit AFTER INSERT ON dd_order_line
FOR EACH ROW
BEGIN
  INSERT INTO dd_audit_log (table_name, operation) VALUES ('dd_order_line', 'I');
END^

CREATE TRIGGER dd_tr_product_stock BEFORE UPDATE OF stock ON dd_product
FOR EACH ROW WHEN NEW.stock < 0
BEGIN
  SELECT RAISE(ABORT, 'Stock cannot become negative');
END^

SET TERM ; ^

INSERT INTO dd_customer (code, name, email) VALUES ('ACME', 'Acme Corporation', 'Sales@Acme.example');
INSERT INTO dd_product (product_code, description, price, stock) VALUES ('P0000001', 'Widget', 10, 100);
INSERT INTO dd_product (product_code, description, price, stock) VALUES ('P0000002', 'Gadget', 5.5, 50);
INSERT INTO dd_order (order_year, order_no, customer_id) SELECT 2024, 1, id FROM dd_customer WHERE code = 'ACME';
INSERT INTO dd_order_line (order_year, order_no, line_no, product_code, quantity, unit_price)
  SELECT 2024, 1, 1, product_code, 3, price FROM dd_product WHERE product_code = 'P0000001';
INSERT INTO dd_order_line (order_year, order_no, line_no, product_code, quantity, unit_price)
  SELECT 2024, 1, 2, product_code, 3, price FROM dd_product WHERE product_code = 'P0000002';
