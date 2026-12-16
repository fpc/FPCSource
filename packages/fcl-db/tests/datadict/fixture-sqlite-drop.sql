/*
  Removes the SQLite data dictionary fixture.
  The loader ignores errors in this script.
*/

DROP VIEW IF EXISTS dd_v_customer_total;
DROP VIEW IF EXISTS dd_v_order_total;
DROP TABLE IF EXISTS dd_order_line;
DROP TABLE IF EXISTS dd_order;
DROP TABLE IF EXISTS dd_product;
DROP TABLE IF EXISTS dd_customer;
DROP TABLE IF EXISTS dd_audit_log;
