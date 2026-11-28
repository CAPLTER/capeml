#' @title CAP LTER keyword boilerplate
#'
#' @description The CAPLTER Keyword Set List keywords that are included in
#' every CAP LTER data package.
#'
#' @return A tibble with columns thesaurus, keyword, and type.
#'
#' @noRd
#'
caplter_keyword_boilerplate <- function() {

  tibble::tibble(
    thesaurus = "CAPLTER Keyword Set List",
    keyword   = c(
      "cap lter",
      "cap",
      "caplter",
      "central arizona phoenix long term ecological research",
      "arizona",
      "az",
      "arid land"
    ),
    type      = c("theme", "theme", "theme", "theme", "place", "place", "theme")
  )

}


#' @title locate the keywords file of a data package
#'
#' @description Returns the path of the package keywords file:
#' \code{keywords.yaml} (preferred format) or \code{keywords.csv} (legacy).
#' Stops if neither or both exist.
#'
#' @param path (character) Directory to search. Defaults to the working
#' directory.
#'
#' @return (character) Path to the keywords file.
#'
#' @noRd
#'
find_keywords_file <- function(path = ".") {

  yaml_file <- file.path(path, "keywords.yaml")
  csv_file  <- file.path(path, "keywords.csv")

  has_yaml <- file.exists(yaml_file)
  has_csv  <- file.exists(csv_file)

  if (has_yaml && has_csv) {

    stop(
      "both keywords.yaml and keywords.csv exist; keep one ",
      "(see convert_keywords() to migrate keywords.csv to keywords.yaml)"
    )

  }

  if (!has_yaml && !has_csv) {

    stop("no keywords file found (expected keywords.yaml or keywords.csv)")

  }

  if (has_yaml) yaml_file else csv_file

}


#' @title read a keywords file to a table
#'
#' @description Reads a keywords file in YAML (current) or CSV (legacy)
#' format to a table with columns thesaurus, keyword, and type. Entries with
#' an empty keyword are dropped; thesaurus and keyword order are preserved.
#'
#' @details The YAML format is a list of thesauri, each with a
#' \code{thesaurus} name and a list of \code{keywords}; each keyword is a
#' mapping with \code{keyword} and an optional \code{type} (e.g., theme,
#' place), or a bare string:
#'
#' \preformatted{
#' - thesaurus: LTER controlled vocabulary
#'   keywords:
#'   - keyword: urban
#'     type: theme
#' }
#'
#' The CSV format has the columns thesaurus, keyword, and type.
#'
#' @param file (character) Path to a .yaml/.yml or .csv keywords file.
#'
#' @return A tibble with columns thesaurus, keyword, and type.
#'
#' @noRd
#'
read_keywords <- function(file) {

  if (!file.exists(file)) {
    stop("keywords file not found: ", file)
  }

  extension <- tolower(tools::file_ext(file))

  if (extension %in% c("yaml", "yml")) {

    keyword_table <- keywords_yaml_to_table(yaml::read_yaml(file), file)

  } else if (extension == "csv") {

    keyword_table <- suppressMessages(
      readr::read_csv(file, col_types = readr::cols(.default = readr::col_character()))
    )

    missing_columns <- setdiff(c("thesaurus", "keyword"), names(keyword_table))

    if (length(missing_columns) > 0) {
      stop(file, " is missing column(s): ", paste(missing_columns, collapse = ", "))
    }

    if (!"type" %in% names(keyword_table)) {
      keyword_table$type <- NA_character_
    }

    keyword_table <- keyword_table[, c("thesaurus", "keyword", "type")]

  } else {

    stop("keywords file must be .yaml, .yml, or .csv: ", file)

  }

  keep <- !is.na(keyword_table$keyword) & nzchar(trimws(keyword_table$keyword))

  keyword_table <- keyword_table[keep, , drop = FALSE]
  keyword_table$type[!is.na(keyword_table$type) & !nzchar(trimws(keyword_table$type))] <- NA_character_

  tibble::as_tibble(keyword_table)

}


#' @noRd
#'
keywords_yaml_to_table <- function(keyword_yaml, file = "keywords.yaml") {

  if (is.null(keyword_yaml)) {
    return(tibble::tibble(thesaurus = character(), keyword = character(), type = character()))
  }

  if (!is.list(keyword_yaml) || !is.null(names(keyword_yaml))) {
    stop(file, " must be a list of thesauri (each with `thesaurus` and `keywords`)")
  }

  purrr::map(keyword_yaml, function(set) {

    thesaurus <- set[["thesaurus"]]

    if (is.null(thesaurus) || length(thesaurus) != 1 || !nzchar(trimws(thesaurus))) {
      stop(file, ": every entry needs a `thesaurus` name")
    }

    keywords <- set[["keywords"]]

    if (is.null(keywords) || length(keywords) == 0) {
      return(NULL)
    }

    purrr::map(keywords, function(entry) {

      if (is.character(entry) && length(entry) == 1) {
        entry <- list(keyword = entry)
      }

      if (!is.list(entry) || is.null(entry[["keyword"]])) {
        stop(file, ": each keyword under '", thesaurus, "' needs a `keyword` value")
      }

      tibble::tibble(
        thesaurus = as.character(thesaurus),
        keyword   = as.character(entry[["keyword"]]),
        type      = if (is.null(entry[["type"]])) NA_character_ else as.character(entry[["type"]])
      )

    }) |>
      purrr::list_rbind()

  }) |>
    purrr::list_rbind() |>
    (\(x) if (is.null(x) || nrow(x) == 0) {
      tibble::tibble(thesaurus = character(), keyword = character(), type = character())
    } else {
      x
    })()

}


#' @title write a keyword table as YAML
#'
#' @description Groups a keyword table by thesaurus (in order of first
#' appearance) and writes it in the keywords.yaml format. Thesauri listed in
#' \code{empty_thesauri} are written with an empty keyword list as prompts.
#'
#' @noRd
#'
write_keywords_yaml <- function(keyword_table, file, empty_thesauri = character()) {

  thesauri <- unique(c(keyword_table$thesaurus, empty_thesauri))

  keyword_sets <- purrr::map(thesauri, function(this_thesaurus) {

    rows <- keyword_table[keyword_table$thesaurus == this_thesaurus, , drop = FALSE]

    keywords <- purrr::map(seq_len(nrow(rows)), function(i) {
      entry <- list(keyword = rows$keyword[[i]])
      if (!is.na(rows$type[[i]])) {
        entry$type <- rows$type[[i]]
      }
      entry
    })

    list(thesaurus = this_thesaurus, keywords = keywords)

  })

  yaml::write_yaml(keyword_sets, file)

  invisible(file)

}


#' @title check for the CAP LTER keyword boilerplate
#'
#' @description Warns if any of the CAPLTER Keyword Set List keywords that
#' belong in every CAP LTER data package are missing from a keyword table.
#'
#' @noRd
#'
check_keyword_boilerplate <- function(keyword_table) {

  boilerplate <- caplter_keyword_boilerplate()

  present <- paste(keyword_table$thesaurus, keyword_table$keyword, sep = "|")
  needed  <- paste(boilerplate$thesaurus, boilerplate$keyword, sep = "|")
  missing <- boilerplate$keyword[!needed %in% present]

  if (length(missing) > 0) {
    warning(
      "keywords are missing CAPLTER Keyword Set List term(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(length(missing) == 0)

}


#' @title convert a keywords.csv file to keywords.yaml
#'
#' @description \code{convert_keywords} migrates a legacy keywords.csv
#' (columns thesaurus, keyword, type) to the keywords.yaml format, verifies
#' that both files yield identical keywords, and renames the CSV to
#' keywords.csv.bak so that only the YAML file is used.
#'
#' @param file (character) Path to the keywords CSV. Defaults to
#' "keywords.csv" in the working directory.
#'
#' @return (invisible) Path to the keywords.yaml file written.
#'
#' @examples
#' \dontrun{
#' convert_keywords("keywords.csv")
#' }
#'
#' @export
#'
convert_keywords <- function(file = "keywords.csv") {

  if (!file.exists(file)) {
    stop("keywords file not found: ", file)
  }

  yaml_file <- file.path(dirname(file), "keywords.yaml")
  bak_file  <- paste0(file, ".bak")

  if (file.exists(yaml_file)) {
    stop(yaml_file, " already exists; not overwriting")
  }

  if (file.exists(bak_file)) {
    stop(bak_file, " already exists; not overwriting")
  }

  csv_keywords <- read_keywords(file)

  write_keywords_yaml(csv_keywords, yaml_file)

  yaml_keywords <- read_keywords(yaml_file)

  if (!identical(as.data.frame(csv_keywords), as.data.frame(yaml_keywords))) {
    file.remove(yaml_file)
    stop("conversion check failed: keywords.yaml does not match ", file, "; nothing changed")
  }

  file.rename(file, bak_file)

  message("wrote ", yaml_file, "; renamed ", file, " to ", bak_file)

  invisible(yaml_file)

}


#' @title write keywords.yaml from an investigator metadata template
#'
#' @description \code{write_template_keywords} reads the keywords sheet of a
#' CAP LTER investigator metadata template (xlsx) and writes keywords.yaml,
#' appending the CAPLTER Keyword Set List boilerplate.
#'
#' @details The sheet columns keyword, thesaurus, and keyword_type are used
#' (keyword_type becomes type); other columns (e.g., guidance text) and rows
#' without a keyword are dropped. Thesaurus labels are written as supplied,
#' in order of first appearance; reviewing them against the controlled
#' vocabularies is left to the information manager. The function refuses to
#' write if keywords.yaml or keywords.csv already exists.
#'
#' @param template_path (character) Path to the metadata template (xlsx).
#' @param sheet (character) Name of the keywords sheet. Defaults to
#' "keywords".
#' @param path (character) Directory to which keywords.yaml is written.
#' Defaults to the working directory.
#'
#' @return (invisible) Path to the keywords.yaml file written.
#'
#' @examples
#' \dontrun{
#' write_template_keywords("metadata_template_project.xlsx")
#' }
#'
#' @export
#'
write_template_keywords <- function(
  template_path,
  sheet = "keywords",
  path  = "."
  ) {

  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("package readxl is required to read the metadata template")
  }

  assert_no_keywords_file(path)

  sheet_data <- suppressMessages(
    readxl::read_excel(template_path, sheet = sheet, col_types = "text")
  )

  names(sheet_data) <- tolower(trimws(names(sheet_data)))

  missing_columns <- setdiff(c("keyword", "thesaurus"), names(sheet_data))

  if (length(missing_columns) > 0) {
    stop("keywords sheet is missing column(s): ", paste(missing_columns, collapse = ", "))
  }

  if (!"keyword_type" %in% names(sheet_data)) {
    sheet_data$keyword_type <- NA_character_
  }

  keyword_table <- tibble::tibble(
    thesaurus = trimws(sheet_data$thesaurus),
    keyword   = trimws(sheet_data$keyword),
    type      = trimws(sheet_data$keyword_type)
  )

  keyword_table <- keyword_table[!is.na(keyword_table$keyword) & nzchar(keyword_table$keyword), , drop = FALSE]
  keyword_table$thesaurus[is.na(keyword_table$thesaurus) | !nzchar(keyword_table$thesaurus)] <- "Creator Defined Keyword Set"
  keyword_table$type[!is.na(keyword_table$type) & !nzchar(keyword_table$type)] <- NA_character_

  keyword_table <- dplyr::bind_rows(
    keyword_table,
    dplyr::anti_join(
      caplter_keyword_boilerplate(),
      keyword_table,
      by = c("thesaurus", "keyword")
    )
  )

  yaml_file <- file.path(path, "keywords.yaml")

  write_keywords_yaml(keyword_table, yaml_file)

  message("wrote ", yaml_file)

  invisible(yaml_file)

}


#' @noRd
#'
assert_no_keywords_file <- function(path) {

  existing <- file.path(path, c("keywords.yaml", "keywords.csv"))
  existing <- existing[file.exists(existing)]

  if (length(existing) > 0) {
    stop(
      paste(existing, collapse = " and "),
      " already exists; not writing a new keywords file"
    )
  }

}
