#' Prepare table to insert into `vintage` table
#'
#' Helper function that populates the vintage table with the new vintages. It gets
#' the series id's from the database and adds the publication date from the px.
#'
#' Returns table ready to insert into the `vintage`table with the
#' UMARimportr::insert family of functions.
#'
#' @param px_code the original BS code (e.g. i_36_6as)
#' @param con a connection to the database
#' @param schema the schema to use for the connection, default is "platform"
#'
#' @return a dataframe with the `series_id` and `published` columns
#' for all the series in this table.
#' @export
#'
prepare_vintage_table <- function(px_code, con, schema = "platform"){
  tbl_id <- UMARaccessR::sql_get_table_id_from_table_code(con, px_code, schema)
  published <- get_px_metadata(px_code)$updated
  last_published <- UMARaccessR::sql_get_last_publication_date_from_table_id(tbl_id, con, schema)
  if(!is.null(last_published) && published == last_published) {
    stop(structure(
      class = c("bs_not_new", "error", "condition"),
      list(message = paste0("These vintages for table ", px_code,
                            " are not new, they will not be inserted again."),
           call = NULL)))
  } else {
    series_ids <- UMARaccessR::sql_get_series_ids_from_table_id(tbl_id, con, schema)
    if (nrow(series_ids) == 0) stop("No series in the database for table ", px_code, call. = FALSE)
    data.frame(series_ids, published) |>
      dplyr::rename(series_id = id)
  }
}


#' Prepare BS data table for insertion
#'
#' Processes raw BS data into a format ready for database insertion,
#' handling BS-specific quirks like flags in time periods.
#'
#' @param px_code the original BS code (e.g. i_36_6as)
#' @param con Database connection
#' @param schema the schema to use for the connection, default is "platform"
#'
#' @return A list containing:
#'  - data: The processed data frame
#'  - table_id: The table ID
#'  - time_dimension: The name of the time dimension
#'  - interval_id: The interval ID
#'  - dimension_ids: The non-time dimension IDs
#'  - dimension_names: The names of the dimensions
#' @export
prepare_bs_data_for_insert <- function(px_code, con, schema = "platform") {
  # Get raw data
  tbl_id <- UMARaccessR::sql_get_table_id_from_table_code(con, px_code, schema)
  time_dim <- UMARaccessR::sql_get_time_dimension_from_table_code(px_code, con, schema)
  df <- get_px_data(px_code)
  dim_ids <- UMARaccessR::sql_get_non_time_dimensions_from_table_id(tbl_id, con, schema)
  check_px_dimensions(px_code, names(df), dim_ids$dimension)
  dim_levels <- prepare_dimension_levels_table(px_code, con, schema)
  dim_levels_in_db <- UMARaccessR::sql_get_dimension_levels_from_table_id(tbl_id, con, schema)

  # existing check: same code -> same text
  mismatches_code <- dplyr::inner_join(dim_levels, dim_levels_in_db,
                                       by = c("tab_dim_id", "level_value")) |>
    dplyr::filter(level_text.x != level_text.y)

  # new check: same text -> same code
  mismatches_text <- dplyr::inner_join(dim_levels, dim_levels_in_db,
                                       by = c("tab_dim_id", "level_text")) |>
    dplyr::filter(level_value.x != level_value.y)

  if (nrow(mismatches_code) > 0 || nrow(mismatches_text) > 0) {
    stop("Dimension level mismatch for ", px_code,
         ". Code conflicts: ", paste(mismatches_code$level_value, collapse = ", "),
         ". Shifted texts: ", paste(mismatches_text$level_text, collapse = ", "))
  }

  dims_to_recode <- unique(dim_levels$dimension)
  # Get non-dimension columns
  non_dim_cols <- setdiff(names(df), dims_to_recode)
  # Process all dimensions at once
  df <- dims_to_recode |>
    purrr::map_dfc(function(dim) {
      # Create lookup vector
      lookup <- dim_levels |>
        dplyr::filter(dimension == dim) |>
        dplyr::select(level_text, level_value) |>
        tibble::deframe()
      dplyr::tibble(!!dim := unname(lookup[as.character(df[[dim]])]))
    })  |>
    # Add back non-dimension columns
    dplyr::bind_cols(df[, non_dim_cols, drop = FALSE]) |>
    dplyr::mutate(
      across(-value, as.character),  # Convert all columns except "value" to character
      value = as.numeric(value),     # Ensure value is numeric
      time = Datum,
      flag = "") # empty flag


  # remove levels that we are not tracking
  dim_levels_in_db <- UMARaccessR::sql_get_dimension_levels_from_table_id(tbl_id, con, schema)
  dim_list <- split(dim_levels_in_db$level_value, dim_levels_in_db$dimension)
  names(dim_list)<- make.names(names(dim_list))
  dim_cols <- names(dim_list)
  keep_rows <- rep(TRUE, nrow(df))
  for (col in dim_cols) {
    keep_rows <- keep_rows & df[[col]] %in% dim_list[[col]]
  }
  df <- df[keep_rows, ]

  # Get metadata
  interval_id <- get_interval_id_from_px(px_code)

  df <- df |> dplyr::mutate(interval_id = !!interval_id)


  # Return structured result
  list(
    data = df,
    table_id = tbl_id,
    time_dimension = time_dim,
    interval_id = interval_id,
    dimension_ids = dim_ids$id,
    dimension_names = dim_ids$dimension
  )
}


#' Check that the px file has the same dimensions as the database table
#'
#' Dimensions are matched by name, so a dimension renamed, added or dropped by
#' BS would otherwise silently drop all rows or duplicate series. Order does
#' not matter. Names are compared after [make.names()], as in the data frame.
#'
#' @param px_code the original BS code, for the error message.
#' @param px_cols column names of the px data frame (from [get_px_data()]).
#' @param db_dims non-time dimension names of the table in the database.
#'
#' @return `TRUE` invisibly, or an error listing the differences.
#' @keywords internal
check_px_dimensions <- function(px_code, px_cols, db_dims) {
  px_dims <- make.names(setdiff(px_cols, c("Datum", "value")))
  db_dims <- make.names(db_dims)
  missing <- setdiff(db_dims, px_dims)
  added <- setdiff(px_dims, db_dims)
  if (length(missing) + length(added) > 0) {
    stop(px_code, ": dimensions in the px file differ from the database. ",
         if (length(missing)) paste0("In database but not in px: ", toString(missing), ". "),
         if (length(added)) paste0("In px but not in database: ", toString(added), ". "),
         "BS has changed the table structure; archive it and reimport.",
         call. = FALSE)
  }
  invisible(TRUE)
}
