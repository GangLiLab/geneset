#' Get KEGG geneset and geneset_name
#' Geneset is a data.frame of 2 columns with term id and gene id;
#' Geneset_name is a data.frame of 2 columns with term id and term description
#'
#' @param org Organism name from `kegg_org`.
#' @param category Choose one category from "pathway","module", "enzyme",
#' 'disease' (human only),'drug' (human only) or 'network' (human only)
#' @param download.method "auto" (as default if NULL), "wininet" (for windows)
#' @param data_dir data saving location, default is the package data directory
#' @importFrom dplyr %>% filter pull
#'
#' @return A list including geneset and geneset name.
#' @export
#' @examples
#' \donttest{
#' x = getKEGG(org = "hsa",category = "pathway", data_dir = tempdir())
#' }
getKEGG <- function(org = 'hsa',
                    category = c('pathway','module','enzyme','disease','drug','network'),
                    download.method = NULL,
                    data_dir = NULL) {

  #--- args ---#
  category <- match.arg(category)
  org <- map_kegg_org(org)

  # category <- tolower(category)
  if(category %in% c('disease','drug','network') & org != 'hsa'){
    stop(paste0('The categoty "',category, '" only support human...'))
  }

  res <- read_gene_sets("kegg", file.path(category, org), data_dir, download.method,
                        legacy_stem = org)

  #--- add org for other use ---#
  ensOrg_name <- ensOrg_name_data()
  rm(ensOrg_name, envir = .genesetEnv)
  org2 <- geneset::kegg_org %>%
    dplyr::filter(kegg_name %in% org) %>%
    dplyr::pull(latin_full_name)

  add_org <- ensOrg_name %>%
    dplyr::filter(latin_full_name %in% org2) %>%
    dplyr::pull(latin_short_name)
  if(length(add_org)==0) add_org = org

  res$organism <- add_org

  res$type <- 'kegg'

  invisible(res)
}

utils::globalVariables(c("kegg_name", "kegg_org","latin_short_name"))

