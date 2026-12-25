run_test <- function() {
  test_dir <- tempfile("store-reset-test-")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  CARTELLA_DATI <- test_dir
  parse_busta_paga <- function(path) data.frame()
  source(file.path("R", "storage", "store.R"), local = environment())

  stopifnot(file.create(STORE_FILE))
  resetta_store()
  stopifnot(!file.exists(STORE_FILE))
  stopifnot(is.null(resetta_store()))
}

run_test()
