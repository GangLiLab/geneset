#' Get EnrichrDB geneset and geneset_name
#' Geneset is a data.frame of 2 columns with term id and gene id
#'
#' @param org Organism from 'human','fly','yeast','worm','zebrafish'.
#' @param library Choose one library name from `enrichr_metadata`.
#' @param download.method "auto" (as default if NULL), "wininet" (for windows)
#' @param data_dir data saving location, default is the package data directory
#' @importFrom dplyr %>% filter pull
#'
#' @return A list including geneset and geneset name.
#' @export
#' @examples
#' x = getEnrichrdb(org = "human", library = "COVID-19_Related_Gene_Sets",
#' data_dir = tempdir())

getEnrichrdb <- function(org = c('human','fly','yeast','worm','zebrafish'),
                         library = NULL,
                         download.method = NULL,
                         data_dir = NULL) {

  #--- args ---#
  # org <- match.arg(org)
  if(is.null(library)) stop('Please choose gene set library from: `enrichr_metadata`')

  org <- map_enrichrdb_org(org)

  libs <- geneset::enrichr_metadata %>% dplyr::filter(organism %in% org) %>%
    dplyr::pull(library)
  if(! library %in% libs) stop('Please choose gene set library from: `enrichr_metadata`')

  res <- read_gene_sets("enrichrdb", file.path(org, library), data_dir, download.method,
                        legacy_stem = paste0(org, "_", library), parts = "geneset")

  res[['geneset_name']] <- NA

  #--- add org for other use ---#
  ensOrg_name <- ensOrg_name_data()
  rm(ensOrg_name, envir = .genesetEnv)
  add_org <- ensOrg_name %>%
    dplyr::filter(tolower(common_name) %in% org) %>%
    dplyr::pull(latin_short_name)
  if(length(add_org)==0) add_org = NA

  res$organism <- add_org

  res$type <- 'enrichrdb'

  invisible(res)
}

utils::globalVariables(c("enrichr_metadata","organism","latin_short_name","ensOrg_name"))
