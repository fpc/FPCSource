/*
  Removes the Firebird data dictionary fixture.
  Objects may be missing: the loader ignores errors in this script.
*/

DROP TRIGGER dd_tr_order_line_audit;
DROP TRIGGER dd_tr_product_stock;
DROP PROCEDURE dd_p_add_line;
DROP FUNCTION dd_f_order_total;
DROP VIEW dd_v_customer_total;
DROP VIEW dd_v_order_total;
DROP TABLE dd_order_line;
DROP TABLE dd_order;
DROP TABLE dd_product;
DROP TABLE dd_customer;
DROP TABLE dd_audit_log;
DROP EXCEPTION dd_e_negative_stock;
DROP SEQUENCE dd_seq_invoice;
DROP SEQUENCE dd_seq_ticket;
DROP DOMAIN dd_d_code;
DROP DOMAIN dd_d_amount;
DROP DOMAIN dd_d_flag;
DROP ROLE dd_r_reader;
