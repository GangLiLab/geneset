test_that("GO uses a verified release and falls back as a complete set", {
  cache <- withr::local_tempdir()
  remote <- withr::local_tempdir()
  withr::local_options(geneset.annotation_url = NULL)

  paths <- c("mf/human_mf_geneset.fst", "mf/human_mf_geneset_name.fst")
  dir.create(file.path(remote, "mf"))
  table <- data.frame(id = "GO:0003674", gene = "TP53")
  names <- data.frame(id = "GO:0003674", name = "molecular function")
  fst::write.fst(table, file.path(remote, paths[[1L]]))
  fst::write.fst(names, file.path(remote, paths[[2L]]))
  index <- list(schema_version = 1L, source = "go", date = "2026-12-01",
                version = "0123456789ab", files = as.list(stats::setNames(
                  vapply(file.path(remote, paths), annotation_sha256, character(1)), paths)))
  current <- index
  index_url <- NULL
  local_mocked_bindings(
    fetch_annotation_index = function(url, source) {
      index_url <<- url
      current
    },
    geneset_download = function(url, destfile, data_dir, ...) {
      relative <- sub("^.*/releases/[^/]+/", "", url)
      file.copy(file.path(remote, relative), destfile)
    }
  )

  expect_message(found <- getGO("human", "mf", data_dir = cache), "2026-12-01-0123456789ab")
  expect_identical(index_url, paste0(
    "https://genekitr-china.oss-accelerate.aliyuncs.com/",
    "anno/geneset/v1/staging/go/latest.json"
  ))
  expect_identical(found$geneset, table)
  expect_identical(found$geneset_name, names)
  expect_identical(found$type, "mf")
  expect_identical(attr(found, "annotation")$date, "2026-12-01")

  current$date <- "2027-01-01"
  current$version <- "a123456789ab"
  new_table <- data.frame(id = "GO:0003674", gene = "BRCA")
  fst::write.fst(new_table, file.path(remote, paths[[1L]]))
  current$files[[1L]] <- annotation_sha256(file.path(remote, paths[[1L]]))
  current$files[[2L]] <- paste(rep("0", 64L), collapse = "")
  expect_message(fallback <- getGO("human", "mf", data_dir = cache), "2026-12-01-0123456789ab")
  expect_identical(fallback$geneset, table)
  expect_identical(fallback$geneset_name, names)

  current <- NULL
  withr::local_options(geneset.annotation_versions = c(go = "2026-12-01-0123456789ab"))
  expect_message(pinned <- getGO("human", "mf", data_dir = cache), "2026-12-01-0123456789ab")
  expect_identical(pinned$geneset, table)
  withr::local_options(geneset.annotation_versions = c(go = "2027-01-01-a123456789ab"))
  expect_error(getGO("human", "mf", data_dir = cache), "Pinned go annotation")
})
