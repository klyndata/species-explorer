# Loaded automatically by testthat before the test files.
# Tests run from tests/testthat, so paths are relative to there.
app_root <- normalizePath(file.path("..", ".."))
for (f in c("db.R", "utils.R", "mod_timeline.R")) source(file.path(app_root, "R", f))

test_con <- function(env = parent.frame()) {
  con <- db_connect(file.path(app_root, "data", "my_database.duckdb"))
  withr::defer(db_disconnect(con), envir = env)
  con
}
