annotation_indexes <- new.env(parent = emptyenv())
managed_annotations <- c("go", "reactome", "wikipathway", "hpo")

annotation_sha256 <- function(path) {
  digest::digest(path, algo = "sha256", file = TRUE)
}

annotation_release_id <- function(index) {
  paste(index$date, index$version, sep = "-")
}

parse_annotation_index <- function(json, source) {
  index <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  valid_string <- function(value, pattern) {
    is.character(value) && length(value) == 1L && !is.na(value) && grepl(pattern, value)
  }
  if (!identical(index$schema_version, 1L) || !identical(index$source, source) ||
      !valid_string(index$date, "^\\d{4}-\\d{2}-\\d{2}$") ||
      !identical(as.character(as.Date(index$date, format = "%Y-%m-%d")), index$date) ||
      !valid_string(index$version, "^[0-9a-f]{12}$") ||
      !is.list(index$files) || !length(index$files) || anyDuplicated(names(index$files))) {
    stop("Invalid geneset annotation manifest.", call. = FALSE)
  }
  index
}

fetch_annotation_index <- function(url, source) {
  if (exists(url, envir = annotation_indexes, inherits = FALSE)) {
    return(annotation_indexes[[url]])
  }
  tryCatch({
    json <- RCurl::getURL(url, followlocation = TRUE, failonerror = TRUE,
                         connecttimeout = 5L, timeout = 15L)
    index <- parse_annotation_index(json, source)
    annotation_indexes[[url]] <- index
    index
  }, error = function(e) NULL)
}

read_annotation_release <- function(index, paths, base_url, cache_dir, method,
                                    download = TRUE) {
  if (is.null(index) || !all(paths %in% names(index$files))) {
    return(NULL)
  }

  release <- annotation_release_id(index)
  root <- file.path(cache_dir, "releases", release)
  tables <- lapply(paths, function(path) {
    sha256 <- index$files[[path]]
    if (!is.character(sha256) || length(sha256) != 1L || is.na(sha256) ||
        !grepl("^[0-9a-f]{64}$", sha256)) {
      stop("Invalid geneset annotation checksum.", call. = FALSE)
    }

    file <- file.path(root, path)
    valid <- function(path) file.exists(path) && identical(annotation_sha256(path), sha256)
    if (!valid(file)) {
      if (!download) {
        stop("Verified annotation file is unavailable in the local cache.", call. = FALSE)
      }
      make_dir(dirname(file))
      staged <- tempfile(tmpdir = dirname(file))
      on.exit(unlink(staged), add = TRUE)
      url <- paste(base_url, "releases", release, path, sep = "/")
      if (!geneset_download(url, staged, dirname(file), method = method) || !valid(staged)) {
        stop("Annotation download failed verification: ", url, call. = FALSE)
      }
      if (!file.rename(staged, file) && !valid(file)) {
        stop("Could not cache the verified annotation: ", file, call. = FALSE)
      }
    }
    if (identical(index$source, "hpo")) {
      utils::read.delim(file, colClasses = "character", na.strings = NULL,
                        quote = "", check.names = FALSE)
    } else {
      fst::read.fst(file)
    }
  })
  if (identical(index$source, "hpo")) {
    raw <- tables[[1L]]
    tables <- list(
      geneset = unique(data.frame(id = raw$hpo_id, gene = raw$ncbi_gene_id, stringsAsFactors = FALSE)),
      geneset_name = unique(data.frame(id = raw$hpo_id, name = raw$hpo_name, stringsAsFactors = FALSE))
    )
  }

  attr(tables, "annotation") <- index[c("source", "date", "version", "upstream", "license")]
  tables
}

versioned_gene_sets <- function(source, paths, data_dir, method) {
  if (!source %in% managed_annotations) return(NULL)
  endpoint <- getOption("geneset.annotation_url", paste0(web.url(), "/anno/geneset/v1/staging"))
  if (!is.character(endpoint) || length(endpoint) != 1L || is.na(endpoint) ||
      !grepl("^https://[^/?#[:space:]]+(/[^?#[:space:]]*)?$", endpoint)) {
    stop("'geneset.annotation_url' must be an HTTPS base URL.", call. = FALSE)
  }
  base_url <- paste(sub("/+$", "", endpoint), source, sep = "/")
  cache_dir <- file.path(data_dir, "annotations",
                         digest::digest(base_url, algo = "sha256", serialize = FALSE))
  set_id <- digest::digest(paths, algo = "sha256")
  # Retain each verified index separately so another process cannot replace it
  # with the manifest of an earlier or only partially downloaded release.
  indexes <- file.path(cache_dir, "indexes", set_id)
  pins <- getOption("geneset.annotation_versions")
  pin <- if (source %in% names(pins)) pins[[source]] else NULL
  if (!is.null(pin) && (!is.character(pin) || length(pin) != 1L || is.na(pin) ||
      !grepl("^\\d{4}-\\d{2}-\\d{2}-[0-9a-f]{12}$", pin))) {
    stop("Invalid pinned annotation version for ", source, ".", call. = FALSE)
  }

  index_path <- if (is.null(pin)) "latest.json" else paste0("releases/", pin, "/manifest.json")
  index <- fetch_annotation_index(paste(base_url, index_path, sep = "/"), source)
  if (!is.null(index) && !is.null(pin) && annotation_release_id(index) != pin) index <- NULL
  result <- tryCatch(read_annotation_release(index, paths, base_url, cache_dir, method),
                     error = function(e) NULL)
  if (!is.null(result)) {
    make_dir(indexes)
    staged <- tempfile(tmpdir = indexes)
    on.exit(unlink(staged), add = TRUE)
    jsonlite::write_json(index, staged, auto_unbox = TRUE)
    target <- file.path(indexes, paste0(annotation_release_id(index), ".json"))
    if (!file.exists(target)) invisible(file.rename(staged, target))
    return(result)
  }

  saved <- if (is.null(pin)) {
    sort(list.files(indexes, pattern = "\\.json$", full.names = TRUE), decreasing = TRUE)
  } else {
    file.path(indexes, paste0(pin, ".json"))
  }
  for (file in saved[file.exists(saved)]) {
    result <- tryCatch({
      cached <- parse_annotation_index(file, source)
      if (!identical(basename(file), paste0(annotation_release_id(cached), ".json"))) {
        stop("Cached manifest does not match its release.")
      }
      read_annotation_release(cached, paths, base_url, cache_dir, method, download = FALSE)
    }, error = function(e) NULL)
    if (!is.null(result)) return(result)
  }
  if (!is.null(pin)) {
    stop("Pinned ", source, " annotation ", pin, " is unavailable.", call. = FALSE)
  }
  NULL
}

read_gene_sets <- function(source, stem, data_dir, method,
                           parts = c("geneset", "geneset_name"),
                           name_stem = stem, legacy_stem = stem,
                           legacy_name_stem = legacy_stem) {
  if (is.null(data_dir)) data_dir <- tools::R_user_dir("geneset", which = "data")

  stems <- c(geneset = stem, geneset_name = name_stem)
  paths <- stats::setNames(paste0(stems[parts], "_", parts, ".fst"), parts)
  if (source == "hpo") paths <- "genes_to_phenotype.txt"
  result <- versioned_gene_sets(source, paths, data_dir, method)
  if (!is.null(result)) {
    annotation <- attr(result, "annotation")
    if (isTRUE(getOption("geneset.annotation_message", TRUE))) {
      message("geneset ", source, " annotation ", annotation_release_id(annotation))
      if (source == "hpo") {
        message("Uses Human Phenotype Ontology ", annotation$upstream$version,
                " (K\u00f6hler et al., doi:10.1093/nar/gkt1026).")
      }
    }
    return(result)
  }
  if (source == "hpo") {
    stop("No published or verified cached HPO annotation is available.", call. = FALSE)
  }

  legacy_root <- file.path(data_dir, "anno", source)
  old_stems <- c(geneset = legacy_stem, geneset_name = legacy_name_stem)
  result <- lapply(parts, function(part) {
    remote <- paste0(web.url(), "/anno/", source, "/", paths[[part]])
    file <- file.path(legacy_root, paste0(old_stems[[part]], "_", part, ".fst"))
    # WikiPathways and Reactome used title-cased species names in earlier clients.
    if (source %in% c("wikipathway", "reactome") && !file.exists(file)) {
      old_file <- file.path(legacy_root, paste0(stringr::str_to_title(stem), "_", part, ".fst"))
      if (file.exists(old_file)) file <- old_file
    }
    geneset_download(remote, file, dirname(file), method = method,
                     web_f_size = check_web_size(remote), local_f_size = file.size(file))
    if (!file.exists(file)) {
      stop("Annotation file is unavailable: ", remote, call. = FALSE)
    }
    suppressWarnings(fst::read.fst(file))
  })
  names(result) <- parts
  if (!"geneset_name" %in% parts) result$geneset_name <- NA
  attr(result, "annotation") <- list(source = source, date = NA_character_, version = NA_character_)
  if (isTRUE(getOption("geneset.annotation_message", TRUE))) {
    message("geneset ", source, " annotation from legacy OSS (date and version unavailable)")
  }
  result
}
