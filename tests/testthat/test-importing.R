
test_that("EUROSTAT_import_structure returns correct structure", {
  dittodb::with_mock_db({
    con_test <- make_test_connection()

    # Match what we recorded
    result <- EUROSTAT_import_structure(con_test, "teiet215", all_levels = TRUE)

    expect_type(result, "list")
    expect_true(all(c("table", "category", "category_relationship", "category_table",
                      "table_dimensions", "dimension_levels", "series", "series_levels") %in% names(result)))
  })
})


test_that("EUROSTAT_import_data_points works correctly", {
  with_mock_db({
    con <- make_test_connection()
    result <- EUROSTAT_import_data_points("teicp270", con, schema = "platform")
    expect_named(result, c("new_vintages", "new_datapoints"))
    expect_equal(result$new_datapoints, 12)
  })
})


test_that("EUROSTAT_import_data_points works correctly", {
  with_mock_db({
    con <- make_test_connection()
    expect_message(
      result <- EUROSTAT_import_data_points("teimf040", con, schema = "platform"),
      "No new data for teimf040"
    )
    expect_equal(result, list(new_vintages = 0L, new_datapoints = 0L))
  })
})




test_that("EUROSTAT_import_data_points raises other vintage errors", {
  local_mocked_bindings(prepare_vintage_table = function(...) stop("toc missing"))
  expect_error(EUROSTAT_import_data_points("X", con = NULL, toc = data.frame()), "toc missing")
})

test_that("EUROSTAT_import_data_points removes empty vintages when the data insert fails", {
  removed <- FALSE
  local_mocked_bindings(
    prepare_vintage_table = function(...) data.frame(series_id = 1, published = Sys.Date()),
    prepare_eurostat_data_for_insert = function(...) stop("boom"))
  local_mocked_bindings(
    insert_new_vintage = function(...) data.frame(count = 1L),
    remove_empty_vintages = function(...) removed <<- TRUE,
    .package = "UMARimportR")
  expect_error(EUROSTAT_import_data_points("X", con = NULL, toc = data.frame()),
               "X: data import failed \\(boom\\); empty vintages removed")
  expect_true(removed)
})

test_that("prepare_vintage_table fails clearly for a code missing from the toc", {
  local_mocked_bindings(
    sql_get_table_id_from_table_code = function(...) 1,
    .package = "UMARaccessR")
  toc <- data.frame(code = "other", last.update.of.data = "01.12.2026")
  expect_error(prepare_vintage_table("X", con = NULL, toc), "No last update date for X")
})


test_that("EUROSTAT_import_data_points treats an empty insert as a failure", {
  removed <- FALSE
  local_mocked_bindings(
    prepare_vintage_table = function(...) data.frame(series_id = 1, published = Sys.Date()),
    prepare_eurostat_data_for_insert = function(...) list(data = data.frame()))
  local_mocked_bindings(
    insert_new_vintage = function(...) data.frame(count = 1L),
    insert_prepared_data_points = function(...) list(datapoints_inserted = 0),
    remove_empty_vintages = function(...) removed <<- TRUE,
    .package = "UMARimportR")
  expect_error(EUROSTAT_import_data_points("X", con = NULL, toc = data.frame()),
               "no data points inserted")
  expect_true(removed)
})
