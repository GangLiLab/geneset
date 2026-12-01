#' Get HgDisease geneset and geneset_name
#' Human disease gene sets from Disease Ontology (DO),DisGeNET,
#' Network of Cancer Genes (NCG) versions 6 and 7, COVID-19, and the Human Phenotype Ontology (HPO).
#' Geneset is a data.frame of 2 columns with term id and gene id;
#' Geneset_name is a data.frame of 2 columns with term id and term description
#'
#' @param source Choose from 'do','ncg_v7','ncg_v6','disgenet','covid19','hpo'.
#' @param download.method "auto" (as default if NULL), "wininet" (for windows)
#' @param data_dir data saving location, default is the package data directory
#' @importFrom dplyr %>% filter pull
#'
#' @return A list.
#' @export
#' @examples
#' \donttest{
#' x = getHgDisease(source = "do", data_dir = tempdir())
#' }
getHgDisease <- function(source = c('do','disgenet','ncg_v7','ncg_v6','covid19','hpo'),
                         download.method = NULL,
                         data_dir = NULL) {

  #--- args ---#
  source <- match.arg(source)

  parts <- if (source %in% c("do", "disgenet", "hpo")) {
    c("geneset", "geneset_name")
  } else {
    "geneset"
  }
  family <- if (source == "hpo") "hpo" else "hgdisease"
  stem <- if (source == "hpo") "human" else file.path(source, "human")
  res <- read_gene_sets(family, stem, data_dir, download.method, parts = parts)

  #--- add org for other use ---#
  res$organism <- 'hsapiens'

  res$type <- source

  invisible(res)
}

