CARTELLA_DATI <- tempdir()
parse_busta_paga <- function(path) data.frame()
source(file.path("R", "storage", "store.R"))

parser_a <- tempfile("parser-a-", fileext = ".R")
parser_b <- tempfile("parser-b-", fileext = ".R")
pdf_file <- tempfile(fileext = ".pdf")
writeLines("parse <- 1", parser_a)
writeLines("parse <- 1", parser_b)
writeBin(as.raw(c(1, 2, 3)), pdf_file)

fingerprint_a <- .fingerprint_parser("parser_a", parser_a)
fingerprint_b <- .fingerprint_parser("parser_b", parser_b)
key_a_before <- .chiave(pdf_file, "parser_a", fingerprint_a)
key_b_before <- .chiave(pdf_file, "parser_b", fingerprint_b)

writeLines("parse <- 2", parser_b)
key_a_after <- .chiave(pdf_file, "parser_a", .fingerprint_parser("parser_a", parser_a))
key_b_after <- .chiave(pdf_file, "parser_b", .fingerprint_parser("parser_b", parser_b))

stopifnot(identical(key_a_before, key_a_after))
stopifnot(!identical(key_b_before, key_b_after))
unlink(c(parser_a, parser_b, pdf_file))
