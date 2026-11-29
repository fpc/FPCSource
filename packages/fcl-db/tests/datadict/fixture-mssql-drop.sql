/*
  Removes the SQL Server data dictionary fixture.
  The loader ignores errors in this script.
*/

DROP VIEW IF EXISTS dd_v_customer_total;
DROP VIEW IF EXISTS dd_v_order_total;
DROP PROCEDURE IF EXISTS dd_p_add_line;
DROP FUNCTION IF EXISTS dd_f_order_total;
DROP TABLE IF EXISTS dd_order_line;
DROP TABLE IF EXISTS dd_order;
DROP TABLE IF EXISTS dd_product;
DROP TABLE IF EXISTS dd_customer;
DROP TABLE IF EXISTS dd_extra.dd_audit_log;
DROP SEQUENCE IF EXISTS dd_seq_invoice;
DROP SEQUENCE IF EXISTS dd_seq_ticket;
DROP TYPE IF EXISTS dd_d_code;
DROP TYPE IF EXISTS dd_d_amount;
DROP TYPE IF EXISTS dd_d_flag;
DROP SCHEMA IF EXISTS dd_extra;
DROP ROLE IF EXISTS dd_r_reader;
