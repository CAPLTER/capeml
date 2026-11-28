#' @title create_keywordSet
#'
#' @description create_keywordSet generates a list of keywords and attributes
#'   that is suitable for passing to the keywordSet parameter of a eml$dataset
#'
#' @details A keywordSet entity is created from a keywords file in YAML
#'   (keywords.yaml, the current format written by \code{write_keywords}) or
#'   CSV (keywords.csv, legacy; columns thesaurus, keyword, type). One
#'   keywordSet is created per thesaurus, in order of first appearance;
#'   \code{type} (e.g., theme, place) is an optional attribute of each keyword.
#'   Keywords that are empty are dropped. See \code{\link{convert_keywords}} to
#'   migrate a CSV file to YAML.
#'
#' @param keywordsFile The quoted path and name of the keywords file (.yaml,
#'   .yml, or .csv).
#'
#' @import EML
#' @importFrom purrr map map2
#'
#' @return list of keywords and attributes that is suitable for passing to the
#'   keywordSet parameter of a eml$dataset
#'
#' @examples
#'
#' # keywords <- create_keywordSet("keywords.yaml")
#' # dataset  <- EML::eml$dataset(keywordSet = keywords)
#'
#' @export
#'
create_keywordSet <- function(keywordsFile) {

  keyword_table <- read_keywords(keywordsFile)

  keywordSet <- purrr::map(
    unique(keyword_table[["thesaurus"]]),
    create_keywordList,
    keywordsFile = keyword_table
  )

  return(keywordSet)

}

# create keyword function: helper function in the create_keywordSet workflow.
# Generates a EML keyword with or without an attribute
create_keyword <- function(datasetKeyword, keywordAttribute = NA) {

  # require function input: keyword
  if (missing(datasetKeyword)) { stop("keyword required")}

  # generate keyword sans attribute
  if (is.na(keywordAttribute) || keywordAttribute == '') {

    emlKeyword <- datasetKeyword

  } else {

    # generate keyword with attribute
    emlKeyword <- EML::eml$keyword(keywordType = keywordAttribute)
    emlKeyword$keyword <- datasetKeyword

  }

  return(emlKeyword)

}

# create keyword list function: helper function in the create_keywordSet
# workflow. Generates a list of keywords for a given thesaurus
create_keywordList <- function(category, keywordsFile) {

  thesaurusSubset <- keywordsFile[keywordsFile[["thesaurus"]] == category, , drop = FALSE]

  keywordSubset <- purrr::map2(.x = thesaurusSubset$keyword, .y = thesaurusSubset$type, .f = create_keyword)

  emlKeywordList <- list(
    keyword          = keywordSubset,
    keywordThesaurus = category
  )

  return(emlKeywordList)

}
