# This code was run once and is here for archival purposes.
#
source("tests/testthat/helper-connection.R")
# devtools::install_github("majazaloznik/UMARimportR")
#
# start_db_capturing()
# con_test <- make_test_connection()
# out <- prepare_source_table(con = con_test, schema = "platform")
# UMARimportR::insert_new_source(con_test, out, "platform")
# stop_db_capturing()

#
# start_db_capturing()
# con <- make_connection()
# result1 <- get_px_list("i_36_6as")
# result2 <- get_px_metadata("i_36_6as", con)
# result3 <- get_px_dim_levels("i_36_6as")
# result4 <- get_px_data("i_36_6as")
# stop_db_capturing()
#
# start_db_capturing()
# con <- make_connection()
# out <- prepare_category_table_table("i_32_6ms", con, "platform")
# stop_db_capturing()
# #
# start_db_capturing()
# con <- make_connection()
# prepare_table_table("i_36_6as", con = con)
# stop_db_capturing()

# start_db_capturing()
# con <- make_connection()
# prepare_category_relationship_table("i_36_6as", con)
# stop_db_capturing()
#
start_db_capturing()
con_test <- make_test_connection()
table_table <- prepare_table_table("i_36_6as", con = con_test, schema = "platform")
UMARimportR::insert_new_table_table(con_test, table_table, schema = "platform")
prepare_category_table_table("i_36_6as", con_test, "platform")
stop_db_capturing()
#
# start_db_capturing()
# con <- make_connection()
# prepare_table_dimensions_table("F2_Q1S", con_test, "platform")
# stop_db_capturing()
#
#
# start_db_capturing()
# con <- make_connection()
# out <- prepare_dimension_levels_table("F2_Q1S", con, "platform")
# stop_db_capturing()
#
#
# start_db_capturing()
# con <- make_connection()
# out <- prepare_series_table("I1_4PS", con, "platform")
# stop_db_capturing()
#
#
# start_db_capturing()
# con <- make_connection()
# out <- prepare_series_levels_table("I1_4PS", con, "platform")
# stop_db_capturing()
#
# start_db_capturing()
# con_test <- make_test_connection()
# result <- BS_import_structure("F2_Q1S", con_test, schema = "test_platform")
# stop_db_capturing()
#
start_db_capturing()
save_px_snapshot("I2_4_4AS")
con <- make_test_connection()
x <- prepare_vintage_table("I2_4_4AS", con, schema = "platform")
x <- prepare_bs_data_for_insert("I2_4_4AS", con, schema = "platform")
stop_db_capturing()

save_px_snapshot("I1_5AAS")

UMARimportR::delete_table(con, 563)

options(dittodb.debug = TRUE)
save_px_snapshot("i_36_6as")
start_db_capturing()
con <- make_test_connection()
withr::with_timezone("UTC", {
  result <- BS_import_structure("i_36_6as", con, schema = "platform")
  x <- BS_import_data_points("i_36_6as", con, schema = "platform")
})
stop_db_capturing()

con <- make_test_connection()
UMARimportR::delete_table(con, 564)   # remove I2_4_4AS from production_backup first
start_db_capturing()
con <- make_test_connection()
withr::with_timezone("UTC", {
  result <- BS_import_structure("I2_4_4AS", con, schema = "platform")
  x <- BS_import_data_points("I2_4_4AS", con, schema = "platform")
})
stop_db_capturing()

