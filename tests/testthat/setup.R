# tests/testthat/setup.R
library(testthat)
library(DBI)
library(pool)
library(withr)

# 1. Helper to find project root directory
find_project_root <- function() {
  if (file.exists("global.R")) {
    return(getwd())
  } else if (file.exists("../../global.R")) {
    return(normalizePath("../.."))
  }
  stop("Could not locate project root containing global.R")
}

proj_root <- find_project_root()

# 2. Check if a pool exists AND is open/valid
is_pool_active <- function() {
  if (!exists("pool", envir = .GlobalEnv)) return(FALSE)
  p <- get("pool", envir = .GlobalEnv)
  if (is.null(p) || !inherits(p, "Pool")) return(FALSE)
  tryCatch(pool::dbIsValid(p), error = function(e) FALSE)
}

# 3. Source global.R safely (gracefully degrades on CI runners without DB credentials)
withr::with_dir(proj_root, {
  if (!is_pool_active()) {
    message("Attempting to initialize database connection pool from global.R...")
    tryCatch(
      source("global.R", local = FALSE),
      error = function(e) {
        message("Live PostgreSQL connection unavailable (CI/offline mode): ", e$message)
        assign("pool", NULL, envir = .GlobalEnv)
      }
    )
  }
  if (file.exists("modules/upload.R")) {
    tryCatch(source("modules/upload.R", local = FALSE), error = function(e) NULL)
  }
})

# 4. Helper for isolated transaction rollbacks
with_test_transaction <- function(code) {
  skip_if(
    !is_pool_active(),
    "Database pool is not available or closed. Skipping live DB write tests."
  )

  pool_obj <- get("pool", envir = .GlobalEnv)
  con <- pool::poolCheckout(pool_obj)
  withr::defer(pool::poolReturn(con), envir = parent.frame())

  schema <- Sys.getenv("DB_SCHEMA", "stressor_responses")
  DBI::dbExecute(con, sprintf("SET search_path TO %s, public", schema))

  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con), envir = parent.frame())

  force(code(con))
}
