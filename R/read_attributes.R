#' @title Read entity attribute information from attributes and factors
#' metadata files, and document missing value codes
#'
#' @description The \code{read_attributes} function reads an entity's attribute
#' details from a "entity name"_attrs.yaml or "entity name"_attrs.csv file in
#' the working directory - the details of which are incorporated into the EML
#' metadata for that entity. If present in the working directory, factor
#' metadata in a "entity name"_factors.yaml or "entity name"_factors.csv are
#' read and incorporated into attribute metadata. NA, NaN, and user-provided
#' missing value codes are documented for each variable if they exist.
#'
#' @details The \code{read_attributes} function reads an entity's attribute
#' details from a "entity name"_attrs.yaml or "entity name"_attrs.csv file in
#' the working directory - the details of which are incorporated into the EML
#' metadata for that entity. If present in the working directory, factor
#' metadata in a "entity name"_factors.yaml or "entity name"_factors.csv are
#' read and incorporated into attribute metadata. NA, NaN, and user-provided
#' missing value codes are documented for each variable if they exist.
#'
#' @note The \code{read_attributes} function is specific to all data types
#' _except_ rasters. A sister function \code{read_raster_attributes} addresses
#' similar functionality for raster data.

#' @note Recent versions of the capeml package generate attribute and factor
#' metadata files in yaml format; the \code{read_attributes} function will look
#' also for attributes files in csv format to accommodate older projects.
#' CSV templates are legacy, read-only input: capeml writes templates only in
#' yaml.
#'
#' @note The \code{read_attributes} function is intended primarily as a helper
#' to other functions in the capeml ecosystem so is not meant to be called
#' directly (but can be).
#'
#' @note Missing value codes are not documented for geometry columns of spatial
#' (sf) objects.
#'
#' @param entity_name
#' (character) The quoted name of the data entity.
#' @param missing_value_code (optional)
#' (character) \code{read_attributes} will automatically document the presence
#' of NA and NaN entries as missing values in the EML output. The user has the
#' ability to identify an additional indicator of missing values (e.g.,
#' "-9999", "missing") if present.
#' @param entity_id
#' (character) Quoted identifier of the data object that is being described,
#' this will usually be the name or hash of the data table (or otherwise) of
#' which the attribute is associated.
#' @param metadata_path
#' (character) Directory of metadata templates. Defaults to
#' \code{metadata_path} in config.yaml, else the working directory.
#'
#' @importFrom yaml yaml.load_file yaml.load
#' @importFrom utils read.csv
#' @importFrom tidyr unnest_wider unnest_longer
#' @importFrom tibble tibble enframe
#' @importFrom dplyr select 
#' @importFrom EML set_attributes
#' @importFrom purrr map_df
#' @importFrom rlang get_expr is_expression
#'
#' @return A entity of type EML attributes or list of attributes (for testing
#' and debugging)
#'
#' @export
#'
read_attributes <- function(
  entity_name,
  missing_value_code = NULL,
  entity_id          = "data_entity",
  metadata_path      = NULL
  ) {

  # establish references to the data entity and entity name

  if (rlang::is_expression(entity_name)) {

    string_pointer <- rlang::get_expr(entity_name)
    object_pointer <- get(x = entity_name, envir = globalenv())

  } else {

    string_pointer <- deparse(substitute(entity_name))
    object_pointer <- entity_name

  }


  # attributes ----------------------------------------------------------------

  attrs <- capeml::read_attributes_file(
    string_pointer,
    entity_id,
    metadata_path
  )

  # factors -------------------------------------------------------------------

  fcts <- read_factors_file(
    string_pointer = string_pointer,
    metadata_path  = metadata_path
  )


  # missing value coding ------------------------------------------------------

  # drop geometry columns from consideration if simple features
  object_pointer <- drop_geometry(object_pointer)

  # Ensure MVC is character; warn and coerce if not
  if (!is.null(missing_value_code) && !is.character(missing_value_code)) {
    warning("missing_value_code is not character; coercing to character: ",
            paste0(missing_value_code, collapse = ","))
    missing_value_code <- as.character(missing_value_code)
  }

  # Seed empty tibble with correct column types
  missing_value_frame <- tibble::tibble(
    attributeName = as.character(),
    code          = as.character(),
    definition    = as.character()
  )

  # Build per-column missing values with consistent character types
  mvframe <- purrr::map_df(
    .x = colnames(object_pointer),
    .f = function(.col) {
      out <- capeml::write_missing_values(
        .col,
        storage    = missing_value_frame,
        dataObject = object_pointer,
        MVC        = missing_value_code
      )
      if (is.null(out)) {
        out <- missing_value_frame
      } else if (nrow(out) > 0) {
        out$attributeName <- as.character(out$attributeName)
        out$code          <- as.character(out$code)
        out$definition    <- as.character(out$definition)
      }
      out
    }
  )

  if (nrow(mvframe) == 0) {
    mvframe <- NULL
  }

  # return --------------------------------------------------------------------
  attr_list <- EML::set_attributes(
    attributes    = attrs[["attrs"]],
    factors       = fcts,
    col_classes   = attrs[["classes"]],
    missingValues = mvframe
  )

  attrs[["columnClasses"]] <- attrs[["classes"]]

  return(
    list(
      eml   = attr_list,
      table = attrs[["attrs"]]
    )
  )

}


#' @title Load factor metadata from a entity factors yaml or csv file
#'
#' @description \code{read_factors_file} reads the code definitions of an
#' entity's factors from a "entity name"_factors.yaml or "entity
#' name"_factors.csv file in \code{metadata_path}, the working directory, or
#' any directories passed to \code{also}. Yaml files may be in the block
#' scalar format written by \code{write_factors} or plain yaml.
#'
#' @return A data frame of attributeName, code, and definition, or NULL if a
#' factors file is not found.
#'
#' @noRd
#'
read_factors_file <- function(
  string_pointer,
  metadata_path = NULL,
  also          = NULL
  ) {

  fcts <- NULL

  factors_path <- find_template(
    name          = string_pointer,
    type          = "factors",
    metadata_path = metadata_path,
    also          = also
  )

  # load factor metadata from yaml or csv (default to yaml)
  if (!is.null(factors_path) && tools::file_ext(factors_path) == "yaml") {

    yaml_path <- factors_path

    # Parse YAML file with informative errors
    raw_fcts <- tryCatch(
      yaml::yaml.load_file(yaml_path),
      error = function(e) {
        stop(paste0(
          "Failed to parse YAML file '", yaml_path, "'. ",
          e$message,
          "\nHint: Check indentation and quoting. If the first non-empty line is '|',",
          " the file is a literal block and will be parsed again as YAML text."
        ))
      }
    )

    # Parse again if literal block
    if (is.character(raw_fcts) && length(raw_fcts) == 1) {
      raw_text <- raw_fcts
      raw_fcts <- tryCatch(
        yaml::yaml.load(raw_text),
        error = function(e) {
          stop(paste0(
            "Failed to parse YAML literal-block content in '", yaml_path, "'. ",
            e$message,
            "\nHint: Apostrophes in single-quoted strings (e.g., bachelor's, master's) cause parse errors.",
            " Switch those values to double quotes."
          ))
        }
      )
    }

    # Validate expected structure: sequence of entries each with 'attribute' mapping
    if (!is.list(raw_fcts)) {
      stop(paste0(
        "YAML content in '", yaml_path, "' did not produce a sequence of factor entries.\n",
        "Expected a list of items like '- attribute: { attributeName, levels: [...] }'."
      ))
    }

    # Flatten to a tibble: attributeName, code, definition
    fcts <- tryCatch(
      purrr::map_df(raw_fcts, function(item) {
        if (is.null(item$attribute) || !is.list(item$attribute)) {
          stop("Each factor item must contain an 'attribute' mapping.")
        }
        an <- item$attribute$attributeName
        lv <- item$attribute$levels
        if (is.null(an) || is.null(lv)) {
          stop("Factor item missing 'attributeName' or 'levels'.")
        }
        purrr::map_df(lv, function(l) {
          tibble::tibble(
            attributeName = as.character(an),
            code          = as.character(l$code),
            definition    = as.character(l$definition)
          )
        })
      }),
      error = function(e) {
        stop(paste0(
          "Failed to convert factors from '", yaml_path, "'. ",
          e$message,
          "\nHint: Ensure each level has 'code' and 'definition'."
        ))
      }
    )

  } else if (!is.null(factors_path)) {

    fcts <- utils::read.csv(factors_path)

  }

  return(fcts)

}
