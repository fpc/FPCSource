/*
  Removes the PostgreSQL data dictionary fixture.
  The loader ignores errors in this script.
*/

DROP VIEW IF EXISTS dd_v_customer_total;
DROP VIEW IF EXISTS dd_v_order_total;
DROP TABLE IF EXISTS dd_order_line;
DROP TABLE IF EXISTS dd_order;
DROP TABLE IF EXISTS dd_product;
DROP TABLE IF EXISTS dd_customer;
DROP PROCEDURE IF EXISTS dd_p_add_line (smallint, integer, char, integer);
DROP FUNCTION IF EXISTS dd_f_order_total (smallint, integer);
DROP FUNCTION IF EXISTS dd_tf_order_line_audit ();
DROP FUNCTION IF EXISTS dd_tf_product_stock ();
DROP SEQUENCE IF EXISTS dd_seq_invoice;
DROP SEQUENCE IF EXISTS dd_seq_ticket;
DROP TYPE IF EXISTS dd_t_status;
DROP DOMAIN IF EXISTS dd_d_code;
DROP DOMAIN IF EXISTS dd_d_amount;
DROP DOMAIN IF EXISTS dd_d_flag;
DROP SCHEMA IF EXISTS dd_extra CASCADE;
DROP ROLE IF EXISTS dd_r_reader;
