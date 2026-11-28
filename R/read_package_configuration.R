#' @title Read information from project configuration file ("config.yaml")
#'
#' @description The read_package_configuration function reads the project
#' configuration details from the config.yaml file that must exist in the
#' working directory. This is a internal, convenience function intended mostly
#' for the utility of other capeml functions but read_package_configuration can
#' be run independenty.
#'
#' @note This function if a bit of overkill in the sense that other capeml
#' functions (e.g., create_dataTable) could eaisily access the configuration
#' details by reading the config.yaml file. The purpose here is mostly to
#' accommodate the evolving structure of the config.yaml structure. For
#' example, capeml formerly took a projectIdentifier that featured scope +
#' dataset number + version. Logic is included here to accommodate older and
#' newer config.yaml styles; this logic is better encapsulated into this single
#' function rather than every place configuration details are accessed.
#'
#' @details An optional \code{version} key in config.yaml hard-codes the data
#' package version (e.g., \code{version: 3}). When present, capeml functions
#' that construct the package name (\code{\link{create_dataset}},
#' \code{\link{create_eml}}, \code{\link{write_cap_eml}}) use that value and
#' do not query the EDI repository with \code{\link{get_next_version}}. This
#' is useful where the EDI API is slow or unavailable (e.g., on ASU SOL). The
#' value must be a positive whole number and is not updated automatically:
#' increment it for each new revision of the package. Omit the key to have
#' capeml determine the next version from the EDI repository.
#'
#' @importFrom yaml yaml.load_file yaml.load
#' @importFrom stringr str_extract
#'
#' @return A list of configuration details. The \code{version} element is an
#' integer when \code{version} is set in config.yaml and \code{NULL}
#' otherwise. \code{people_source} (the personnel directory CSV used by
#' people.yaml entries with \code{data_source: config}) is \code{NULL} when
#' not set.
#'
#' @export
#'
read_package_configuration <- function() {

  # do not proceed if config.yaml is not present

  if (!file.exists("config.yaml")) {

    stop("config.yaml not found")

  }


  # load configuration details

  configurations <- yaml::yaml.load_file("config.yaml")


  # package scope

  if (exists("packageIdent", configurations)) {

    scope <- stringr::str_extract(
      string  = configurations[["packageIdent"]],
      pattern = "^[^\\.]*"
    )

  } else if (exists("scope", configurations)) {

    scope <- configurations[["scope"]]

  } else {

    stop("could not resolve package scope")

  }


  #  package identifier (number)

  if (exists("packageNum", configurations)) {

    identifier <- stringr::str_extract(
      string  = configurations[["packageNum"]],
      pattern = "[0-9]+"
    )

  } else if (exists("identifier", configurations)) {

    identifier <- configurations[["identifier"]]

  } else {

    stop("could not resolve package identifier (number)")

  }

  identifier <- as.integer(identifier)


  # package version (optional): when provided, callers skip the EDI API lookup

  version <- configurations[["version"]]

  if (!is.null(version)) {

    if (
      length(version) != 1 ||
        !is.numeric(version) ||
        is.na(version) ||
        version < 1 ||
        version != round(version)
    ) {

      stop("config.yaml version must be a positive whole number (e.g., 3)")

    }

    version <- as.integer(version)

  }


  # baseURL | project | title | maintenance

  fileURL     <- configurations[["baseURL"]]
  title       <- configurations[["title"]]
  project     <- configurations[["project"]]
  maintenance <- configurations[["maintenance"]]


  # geographic description

  if (exists("geographicCoverage", configurations)) {

    geographic_description  <- configurations[["geographicCoverage"]][["geographicDescription"]]

  } else {

    geographic_description  <- configurations[["geographic_description"]]

  }


  # personnel directory (optional): used by people.yaml entries that set
  # data_source: config

  people_source <- configurations[["people_source"]]


  # return

  list(
    scope                  = scope,
    identifier             = identifier,
    version                = version,
    fileURL                = fileURL,
    title                  = title,
    project                = project,
    maintenance            = maintenance,
    geographic_description = geographic_description,
    people_source          = people_source
  )

}
