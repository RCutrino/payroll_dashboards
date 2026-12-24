run_test <- function() {
  library(arrow)

  test_dir <- tempfile("store-cache-test-")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  CARTELLA_DATI <- test_dir
  parse_busta_paga <- function(path) data.frame(file = basename(path))
  source(file.path("R", "etl", "canonical.R"), local = environment())
  source(file.path("R", "log", "log.R"), local = environment())
  source(file.path("R", "storage", "store.R"), local = environment())

  detection_calls <- 0L
  parse_calls <- c(parser_a = 0L, parser_b = 0L)
  parser_signatures <- c(parser_a = "a-v1", parser_b = "b-v1")
  detector_signature <- "detector-v1"

  rileva_software <- function(path) {
    detection_calls <<- detection_calls + 1L
    if (basename(path) == "a.pdf") "parser_a" else "parser_b"
  }
  .fingerprint_parser <- function(software) parser_signatures[[software]]
  .fingerprint_detector <- function() detector_signature

  PARSER_MAP <- list(
    parser_a = function(path) {
      parse_calls[["parser_a"]] <<- parse_calls[["parser_a"]] + 1L
      data.frame(file = basename(path), netto = 100)
    },
    parser_b = function(path) {
      parse_calls[["parser_b"]] <<- parse_calls[["parser_b"]] + 1L
      data.frame(file = basename(path), netto = 200)
    }
  )

  files <- file.path(test_dir, c("a.pdf", "b.pdf"))
  file.create(files)

  sincronizza_store(files)
  stopifnot(detection_calls == 2L)
  stopifnot(identical(parse_calls, c(parser_a = 1L, parser_b = 1L)))

  sincronizza_store(files)
  stopifnot(detection_calls == 2L)
  stopifnot(identical(parse_calls, c(parser_a = 1L, parser_b = 1L)))

  parser_signatures[["parser_b"]] <- "b-v2"
  sincronizza_store(files)
  stopifnot(detection_calls == 2L)
  stopifnot(identical(parse_calls, c(parser_a = 1L, parser_b = 2L)))

  detector_signature <- "detector-v2"
  sincronizza_store(files)
  stopifnot(detection_calls == 4L)
  stopifnot(identical(parse_calls, c(parser_a = 1L, parser_b = 2L)))

  sincronizza_store(files)
  stopifnot(detection_calls == 4L)
  stopifnot(identical(parse_calls, c(parser_a = 1L, parser_b = 2L)))
}

run_test()
