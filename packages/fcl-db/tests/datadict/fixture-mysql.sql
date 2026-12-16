/*
  Data dictionary fixture for MySQL 8.0.16 and later.
  Logical schema: see README.txt in this directory.
  Run fixture-mysql-drop.sql first; routine bodies are terminated with ^ after SET TERM.
*/

CREATE DATABASE dd_extra;

CREATE TABLE dd_extra.dd_audit_log (
  id BIGINT NOT NULL AUTO_INCREMENT,
  table_name VARCHAR(63) NOT NULL,
  operation CHAR(1) NOT NULL,
  logged_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
  CONSTRAINT pk_dd_audit_log PRIMARY KEY (id),
  CONSTRAINT ck_dd_audit_log_operation CHECK (operation IN ('I', 'U', 'D'))
) AUTO_INCREMENT = 1000;

CREATE TABLE dd_customer (
  id INT NOT NULL AUTO_INCREMENT,
  code VARCHAR(10) NOT NULL,
  name VARCHAR(100) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL COMMENT 'Customer display name',
  email VARCHAR(200),
  credit_limit DECIMAL(15,2) DEFAULT 0,
  is_active BOOLEAN DEFAULT TRUE NOT NULL,
  is_vip SMALLINT DEFAULT 0 NOT NULL,
  created_at DATETIME DEFAULT CURRENT_TIMESTAMP NOT NULL,
  updated_at TIMESTAMP NULL,
  notes TEXT,
  CONSTRAINT pk_dd_customer PRIMARY KEY (id),
  CONSTRAINT uq_dd_customer_code UNIQUE (code),
  CONSTRAINT ck_dd_customer_code CHECK (code = UPPER(code)),
  CONSTRAINT ck_dd_customer_credit_limit CHECK (credit_limit >= 0),
  CONSTRAINT ck_dd_customer_is_vip CHECK (is_vip IN (0, 1))
) COMMENT = 'Customers';

CREATE TABLE dd_product (
  product_code CHAR(8) NOT NULL,
  description VARCHAR(200) NOT NULL,
  legacy_code CHAR(4) CHARACTER SET latin1,
  price DECIMAL(12,4) NOT NULL,
  price_incl DECIMAL(16,4) GENERATED ALWAYS AS (price * 1.21) VIRTUAL,
  weight DOUBLE,
  weight_ratio FLOAT,
  qty_small SMALLINT,
  stock INT DEFAULT 0 NOT NULL,
  total_sold BIGINT DEFAULT 0,
  available_from DATE,
  available_time TIME,
  photo BLOB,
  CONSTRAINT pk_dd_product PRIMARY KEY (product_code),
  CONSTRAINT ck_dd_product_price CHECK (price >= 0)
);

CREATE TABLE dd_order (
  order_year SMALLINT NOT NULL,
  order_no INT NOT NULL,
  customer_id INT NOT NULL,
  order_date DATE DEFAULT (CURRENT_DATE) NOT NULL,
  status ENUM('new', 'paid', 'shipped', 'cancelled') DEFAULT 'new' NOT NULL,
  invoice_no BIGINT,
  total DECIMAL(15,2) DEFAULT 0,
  CONSTRAINT pk_dd_order PRIMARY KEY (order_year, order_no),
  CONSTRAINT fk_dd_order_customer FOREIGN KEY (customer_id)
    REFERENCES dd_customer (id) ON UPDATE CASCADE,
  CONSTRAINT ck_dd_order_total CHECK (total >= 0)
);

CREATE TABLE dd_order_line (
  order_year SMALLINT NOT NULL,
  order_no INT NOT NULL,
  line_no SMALLINT NOT NULL,
  product_code CHAR(8),
  quantity INT NOT NULL,
  unit_price DECIMAL(12,4) NOT NULL,
  discount DECIMAL(5,2) DEFAULT 0 NOT NULL,
  CONSTRAINT pk_dd_order_line PRIMARY KEY (order_year, order_no, line_no),
  CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)
    REFERENCES dd_order (order_year, order_no) ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT fk_dd_order_line_product FOREIGN KEY (product_code)
    REFERENCES dd_product (product_code) ON DELETE SET NULL ON UPDATE CASCADE,
  CONSTRAINT ck_dd_order_line_quantity CHECK (quantity > 0),
  CONSTRAINT ck_dd_order_line_discount CHECK (discount >= 0 AND discount <= 100)
);

CREATE INDEX ix_dd_customer_name ON dd_customer (name);
CREATE INDEX ix_dd_customer_email_lower ON dd_customer ((LOWER(email)));
CREATE INDEX ix_dd_order_date_desc ON dd_order (order_date DESC);
CREATE INDEX ix_dd_order_customer_date ON dd_order (customer_id, order_date);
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

CREATE PROCEDURE dd_p_add_line (IN a_order_year SMALLINT, IN a_order_no INT, IN a_product_code CHAR(8), IN a_quantity INT)
BEGIN
  DECLARE v_line_no SMALLINT;
  SELECT COALESCE(MAX(line_no), 0) + 1 INTO v_line_no FROM dd_order_line
    WHERE order_year = a_order_year AND order_no = a_order_no;
  INSERT INTO dd_order_line (order_year, order_no, line_no, product_code, quantity, unit_price)
    SELECT a_order_year, a_order_no, v_line_no, product_code, a_quantity, price
    FROM dd_product WHERE product_code = a_product_code;
END^

CREATE FUNCTION dd_f_order_total (a_order_year SMALLINT, a_order_no INT) RETURNS DECIMAL(15,2)
READS SQL DATA
BEGIN
  RETURN (SELECT COALESCE(SUM(quantity * unit_price), 0) FROM dd_order_line
          WHERE order_year = a_order_year AND order_no = a_order_no);
END^

CREATE TRIGGER dd_tr_order_line_audit AFTER INSERT ON dd_order_line
FOR EACH ROW
  INSERT INTO dd_extra.dd_audit_log (table_name, operation) VALUES ('dd_order_line', 'I')^

CREATE TRIGGER dd_tr_product_stock BEFORE UPDATE ON dd_product
FOR EACH ROW
BEGIN
  IF NEW.stock < 0 THEN
    SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT = 'Stock cannot become negative';
  END IF;
END^

SET TERM ; ^

CREATE ROLE dd_r_reader;
GRANT SELECT ON dd_customer TO dd_r_reader;
GRANT SELECT ON dd_v_customer_total TO dd_r_reader;
GRANT EXECUTE ON PROCEDURE dd_p_add_line TO dd_r_reader;

INSERT INTO dd_customer (code, name, email) VALUES ('ACME', 'Acme Corporation', 'Sales@Acme.example');
INSERT INTO dd_product (product_code, description, price, stock) VALUES ('P0000001', 'Widget', 10, 100);
INSERT INTO dd_product (product_code, description, price, stock) VALUES ('P0000002', 'Gadget', 5.5, 50);
INSERT INTO dd_order (order_year, order_no, customer_id) SELECT 2024, 1, id FROM dd_customer WHERE code = 'ACME';
CALL dd_p_add_line (2024, 1, 'P0000001', 3);
CALL dd_p_add_line (2024, 1, 'P0000002', 3);
