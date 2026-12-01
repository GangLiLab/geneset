#' Get GO geneset and geneset_name
#' Geneset is a data.frame of 2 columns with term id and gene id;
#' Geneset_name is a data.frame of 2 columns with term id and term description
#'
#' @param org Organism name from `go_org`.
#' @param ont One of "bp","cc" or "mf" ontology.
#' @param download.method "auto" (as default if NULL), "wininet" (for windows)
#' @param data_dir data saving location, default is the package data directory
#' @importFrom dplyr %>% filter pull
#'
#' @return A list including geneset and geneset name.
#' @export
#' @examples
#' \donttest{
#' x = getGO(org = "human",ont = "mf", data_dir = tempdir())
#' }
getGO <- function(org = "human",
                  ont = c("bp","cc","mf"),
                  download.method = NULL,
                  data_dir = NULL) {

  #--- args ---#
  ont <- match.arg(ont)
  # ont <- tolower(ont)
  # if(! ont%in% c('bp','cc','mf'))
  #   stop('Please choose "ont" from "bp", "cc" or "mf".')
  org <- map_go_org(org)

  res <- read_gene_sets("go", file.path(ont, paste0(org, "_", ont)), data_dir, download.method,
                        legacy_stem = paste0(org, "_", ont))

  #--- add org for other use ---#
  ensOrg_name <- ensOrg_name_data()
  rm(ensOrg_name, envir = .genesetEnv)
  org2 <- geneset::go_org %>%
    dplyr::filter(common_name %in% org) %>%
    dplyr::pull(latin_full_name)
  add_org <- ensOrg_name %>%
    dplyr::filter(latin_full_name %in% org2) %>%
    dplyr::pull(latin_short_name)
  if(length(add_org)==0){
    add_org = org
  }

  res$organism <- add_org

  res$type <- ont

  invisible(res)
}


utils::globalVariables(c("common_name", "go_org", "latin_full_name","latin_short_name"))

