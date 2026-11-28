#' @title write a keywords template file
#'
#' @description \code{write_keywords} writes a keywords.yaml template for
#' supplying dataset keywords. The template includes the CAPLTER Keyword Set
#' List keywords that belong in every CAP LTER data package, an example LTER
#' controlled vocabulary keyword, and empty LTER core areas, CAP LTER IRT, and
#' Creator Defined Keyword Set entries to fill. keywords.yaml is read by
#' \code{\link{create_keywordSet}} (via \code{\link{create_dataset}}).
#'
#' @details Keywords are written in YAML only. The function refuses to write if
#' keywords.yaml exists (unless \code{overwrite = TRUE}) or if a legacy
#' keywords.csv exists (see \code{\link{convert_keywords}}).
#'
#' @param path
#'  (character) Path to where the file will be written. Defaults to the current
#'  directory.
#' @param overwrite
#'  (logical) Indicates to overwrite an existing keywords.yaml.
#'
#' @return (invisible) Path to the keywords.yaml file written.
#'
#' @examples
#'
#'  # write_keywords()
#'  # write_keywords(overwrite = TRUE)
#'
#' @export

write_keywords <- function(
  path      = ".",
  overwrite = FALSE
  ) {

  yaml_file <- file.path(path, "keywords.yaml")
  csv_file  <- file.path(path, "keywords.csv")

  if (file.exists(csv_file)) {
    stop(csv_file, " exists; use convert_keywords() to migrate it to keywords.yaml")
  }

  if (file.exists(yaml_file) && !isTRUE(overwrite)) {
    stop(yaml_file, " already exists (use overwrite)")
  }

  keyword_table <- dplyr::bind_rows(
    tibble::tibble(
      thesaurus = "LTER controlled vocabulary",
      keyword   = "urban",
      type      = "theme"
    ),
    caplter_keyword_boilerplate()
  )

  write_keywords_yaml(
    keyword_table  = keyword_table,
    file           = yaml_file,
    empty_thesauri = c("LTER core areas", "CAP LTER IRT", "Creator Defined Keyword Set")
  )

  invisible(yaml_file)

}
