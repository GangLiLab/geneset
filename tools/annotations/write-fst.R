args <- commandArgs(trailingOnly = TRUE)
if (args[[2L]] %in% c("wiki_org", "reactome_org")) {
  env <- new.env()
  load(file.path(args[[1L]], "data", paste0(args[[2L]], ".rda")), envir = env)
  writeLines(env[[args[[2L]]]]$latin_full_name)
} else {
  input <- args[[1L]]
  output <- args[[2L]]
  tables <- list.files(input, "\\.tsv$", recursive = TRUE)
  stopifnot(length(tables) > 0L)
  for (path in tables) {
    data <- utils::read.delim(file.path(input, path), colClasses = "character",
                              comment.char = "", na.strings = NULL,
                              check.names = FALSE, fileEncoding = "UTF-8")
    stopifnot(nrow(data) > 0L, ncol(data) == 2L)
    dest <- file.path(output, sub("\\.tsv$", ".fst", path))
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    fst::write.fst(data, dest)
  }
}
