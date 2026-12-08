test_that("mock tests table prep without db access", {
  local_px_snapshots()
  # table never published before, so the vintages are always new
  local_mocked_bindings(sql_get_last_publication_date_from_table_id = function(...) NULL,
                        .package = "UMARaccessR")
  dittodb::with_mock_db({
    con <- make_test_connection()
    x <- prepare_vintage_table("I2_4_4AS", con, schema = "platform")
    expect_equal(dim(x) , c(102,2))
    expect_true(all(names(x) == c("series_id", "published")))
    x <- prepare_bs_data_for_insert("I2_4_4AS", con, "platform")
    expect_true(is.list(x))
    expect_true(length(x) == 6)
    expect_true(all(names(x) == c("data", "table_id", "time_dimension",
                                  "interval_id", "dimension_ids", "dimension_names")))
    expect_equal(names(x$data), c("Frekvenca",
                                       "Postavke", "Datum",
                                       "value", "time", "flag", "interval_id"))
    expect_true(is.character(x$data$Postavke))
    expect_true(all(x$data$flag == ""))
  })
})
test_that("prepare_vintage_table raises bs_not_new when publication date is unchanged", {
  ts <- as.POSIXct("2026-01-15 10:00:00", tz = "UTC")
  local_mocked_bindings(get_px_metadata = function(...) data.frame(updated = ts))
  local_mocked_bindings(
    sql_get_table_id_from_table_code = function(...) 1,
    sql_get_last_publication_date_from_table_id = function(...) ts,
    .package = "UMARaccessR")
  expect_error(prepare_vintage_table("X", con = NULL), class = "bs_not_new")
})

test_that("check_px_dimensions passes on same dimensions in any order", {
  expect_true(check_px_dimensions("X", c("B", "A", "Datum", "value"), c("A", "B")))
  expect_true(check_px_dimensions("X", c("FIN.INSTRUM", "Datum", "value"), "FIN INSTRUM"))
})

test_that("check_px_dimensions reports renamed, added and dropped dimensions", {
  expect_error(check_px_dimensions("X", c("A", "C", "Datum", "value"), c("A", "B")),
               "In database but not in px: B\\. In px but not in database: C\\.")
  expect_error(check_px_dimensions("X", c("A", "Datum", "value"), c("A", "B")),
               "In database but not in px: B\\. BS has changed")
  expect_error(check_px_dimensions("X", c("A", "B", "Datum", "value"), "A"),
               "^X: .*In px but not in database: B\\.")
})
