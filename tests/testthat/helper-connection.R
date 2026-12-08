library(testthat)
library(dittodb)
make_connection <- function() {
  con <- DBI::dbConnect(RPostgres::Postgres(),
                        dbname = "platform",
                        host = "192.168.38.21",
                        port = 5432,
                        user = "postgres",
                        password = Sys.getenv("PG_PG_PSW"),
                        client_encoding = "utf8")

}

make_test_connection <- function() {
  con <- DBI::dbConnect(RPostgres::Postgres(),
                        dbname = "production_backup",
                        host = "192.168.38.21",
                        port = 5432,
                        user = "postgres",
                        password = Sys.getenv("PG_PG_PSW"),
                        client_encoding = "utf8")

}

# Serve saved px files instead of downloading from BS, so px and dittodb
# fixtures stay in step. Record a snapshot with save_px_snapshot() at the
# same time as the db fixtures.
px_snapshot_path <- function(px_code) {
  testthat::test_path("testdata", "px", paste0(px_code, ".rds"))
}

local_px_snapshots <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    get_px_list = function(px_code) {
      f <- px_snapshot_path(px_code)
      if (!file.exists(f)) stop("No px snapshot for ", px_code,
                                "; record one with save_px_snapshot()", call. = FALSE)
      readRDS(f)
    },
    .env = env)
}

save_px_snapshot <- function(px_code) {
  dir.create(dirname(px_snapshot_path(px_code)), showWarnings = FALSE, recursive = TRUE)
  saveRDS(get_px_list(px_code), px_snapshot_path(px_code))
}
