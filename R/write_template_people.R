#' @title write people.yaml from an investigator metadata template
#'
#' @description \code{write_template_people} reads the personnel sheet of a
#' CAP LTER investigator metadata template (xlsx) and writes people.yaml with
#' one entry per person per role.
#'
#' @details
#' \itemize{
#'   \item Each role is a separate entry: a person listed as
#'   "creator, metadata_provider" becomes one \code{creator} entry and one
#'   \code{metadataProvider} entry. Role spellings are normalized
#'   (\code{creator}, \code{metadataProvider}, \code{associatedParty}).
#'   \item A person found exactly once in the personnel directory
#'   (\code{people_source} in config.yaml; matched as \code{get_people} does,
#'   by case-insensitive partial last then first name) is written with only
#'   first name, last name, role, and \code{data_source: config}; their
#'   details come from the directory.
#'   \item A person not found (or found more than once) is written with the
#'   details from the template (middle name, organization, email, ORCiD) and
#'   no \code{data_source}, and is reported in a message so that they can be
#'   added to the directory.
#'   \item \code{associatedParty} entries get a placeholder \code{project_role}
#'   to edit.
#' }
#' The function refuses to overwrite an existing output file.
#'
#' @param template_path (character) Path to the metadata template (xlsx).
#' @param sheet (character) Name of the personnel sheet. Defaults to
#' "personnel".
#' @param path (character) Package directory (with config.yaml). Defaults to
#' the working directory.
#' @param file (character) Output file, relative to \code{path}. Defaults to
#' "people.yaml"; a different name (e.g., "review/people.proposed.yaml")
#' drafts a proposal without touching people.yaml.
#'
#' @return (invisible) Path to the people.yaml file written.
#'
#' @seealso \code{\link{write_people_template}} writes an empty people.yaml
#' skeleton when there is no investigator template.
#'
#' @examples
#' \dontrun{
#' write_template_people("metadata_template_project.xlsx")
#' }
#'
#' @export
#'
write_template_people <- function(
  template_path,
  sheet = "personnel",
  path  = ".",
  file  = "people.yaml"
  ) {

  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("package readxl is required to read the metadata template")
  }

  people_file <- file.path(path, file)

  if (file.exists(people_file)) {
    stop(people_file, " already exists; not overwriting")
  }

  people_source <- withr::with_dir(
    path,
    read_package_configuration()[["people_source"]]
  )

  directory <- if (!is.null(people_source) && file.exists(path.expand(people_source))) {
    suppressMessages(
      readr::read_csv(
        path.expand(people_source),
        col_types = readr::cols(.default = readr::col_character())
      )
    )
  } else {
    NULL
  }

  sheet_data <- suppressMessages(
    readxl::read_excel(template_path, sheet = sheet, col_types = "text")
  )

  names(sheet_data) <- gsub("[^a-z0-9]+", "_", tolower(trimws(names(sheet_data))))
  sheet_data <- sheet_data[!is.na(sheet_data$last_name), , drop = FALSE]

  value <- function(row, field) {
    v <- row[[field]]
    if (is.null(v) || is.na(v) || !nzchar(trimws(v))) NULL else trimws(v)
  }

  normalize_role <- function(role) {
    key <- gsub("[^a-z]", "", tolower(role))
    dplyr::case_when(
      key %in% c("creator", "author") ~ "creator",
      key == "metadataprovider"       ~ "metadataProvider",
      key == "associatedparty"        ~ "associatedParty",
      TRUE                            ~ trimws(role)
    )
  }

  directory_matches <- function(last_name, first_name) {
    if (is.null(directory)) return(NA_integer_)
    hits <- directory[grepl(last_name, directory$last_name, ignore.case = TRUE), , drop = FALSE]
    if (!is.null(first_name)) {
      hits <- hits[grepl(first_name, hits$first_name, ignore.case = TRUE), , drop = FALSE]
    }
    nrow(hits)
  }

  not_in_directory <- character()

  entries <- purrr::map(seq_len(nrow(sheet_data)), function(i) {

    row        <- sheet_data[i, ]
    last_name  <- value(row, "last_name")
    first_name <- value(row, "first_name")
    roles      <- value(row, "role")
    if (is.null(roles)) roles <- "creator"
    roles      <- unique(normalize_role(strsplit(roles, "\\s*[,;]\\s*|\\s+and\\s+")[[1]]))
    matches    <- directory_matches(last_name, first_name)

    if (!identical(matches, 1L)) {
      not_in_directory <<- c(not_in_directory, paste(first_name, last_name))
    }

    purrr::map(roles, function(role) {

      if (identical(matches, 1L)) {
        entry <- list(
          last_name   = last_name,
          first_name  = first_name,
          role_type   = role,
          data_source = "config"
        )
      } else {
        entry <- list(
          last_name    = last_name,
          first_name   = first_name,
          middle_name  = if (!is.null(value(row, "middle_initial"))) value(row, "middle_initial") else value(row, "middle_name"),
          role_type    = role,
          organization = value(row, "organization"),
          email        = value(row, "email"),
          orcid        = value(row, "orcid")
        )
      }

      if (role == "associatedParty") {
        entry$project_role <- "project role"
      }

      entry[!vapply(entry, is.null, logical(1))]

    })

  }) |>
    purrr::list_flatten()

  yaml::write_yaml(entries, people_file)

  message("wrote ", people_file, " (", length(entries), " entries)")

  if (length(not_in_directory) > 0) {
    message(
      "not found exactly once in the personnel directory (details written from the template; ",
      "add to the directory or keep inline): ",
      paste(unique(not_in_directory), collapse = ", ")
    )
  }

  invisible(people_file)

}
