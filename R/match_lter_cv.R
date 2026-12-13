#' @title match terms to the LTER Controlled Vocabulary
#'
#' @description \code{match_lter_cv} looks up terms in \code{\link{lter_cv}},
#' capeml's snapshot of the LTER Controlled Vocabulary, and reports whether
#' each term is a preferred label, an alternative (non-preferred) label, or
#' not in the vocabulary. No network connection is needed.
#'
#' @details Matching ignores case and surrounding whitespace, and otherwise
#' requires the whole term to match ("stream" does not match "streams").
#' Partial matching is deliberately not done: a keyword listed under the "LTER
#' controlled vocabulary" thesaurus should be a vocabulary term exactly.
#'
#' \code{create_dataset} uses this function to check the keywords listed under
#' the "LTER controlled vocabulary" thesaurus in \code{keywords.yaml}.
#'
#' @param terms
#'  (character) Terms to look up, e.g. keywords.
#'
#' @return A data frame with one row per term, in the order given, and the
#' columns:
#' \describe{
#'  \item{term}{the term as supplied}
#'  \item{status}{\code{"preferred"} (the term is a preferred label),
#'    \code{"alternative"} (the term is an alternative label; use
#'    \code{preferred_label} instead), or \code{"none"} (not in the
#'    vocabulary)}
#'  \item{preferred_label}{the preferred label to use as the keyword, spelled
#'    as in the vocabulary; \code{NA} when \code{status} is \code{"none"}}
#'  \item{concept_id}{the matching concept identifier(s), separated by "; "
#'    when a label belongs to more than one concept; \code{NA} when
#'    \code{status} is \code{"none"}}
#' }
#'
#' @seealso \code{\link{lter_cv}}
#'
#' @examples
#' match_lter_cv(c("estuaries", "Estuary", "urban", "turtles"))
#'
#' @export
#'
match_lter_cv <- function(terms) {

  if (!is.character(terms)) {
    stop("terms must be a character vector")
  }

  lookup <- lter_cv_lookup_table()
  keys   <- tolower(trimws(terms))

  rows <- purrr::map(keys, function(key) {

    hits <- lookup[!is.na(key) & lookup$key == key, , drop = FALSE]

    if (nrow(hits) == 0) {
      return(list(status = "none", preferred_label = NA_character_, concept_id = NA_character_))
    }

    # a label is either preferred or alternative throughout the vocabulary
    status <- if (any(hits$status == "preferred")) "preferred" else "alternative"
    hits   <- hits[hits$status == status, , drop = FALSE]

    list(
      status          = status,
      preferred_label = paste(unique(hits$preferred_label), collapse = "; "),
      concept_id      = paste(sort(unique(hits$concept_id)), collapse = "; ")
    )

  })

  data.frame(
    term            = terms,
    status          = vapply(rows, `[[`, character(1), "status"),
    preferred_label = vapply(rows, `[[`, character(1), "preferred_label"),
    concept_id      = vapply(rows, `[[`, character(1), "concept_id"),
    stringsAsFactors = FALSE
  )

}


#' @title lookup table of LTER Controlled Vocabulary labels
#'
#' @description One row per label (preferred and alternative) of
#' \code{lter_cv}, keyed by the lowercase label.
#'
#' @noRd
#'
lter_cv_lookup_table <- function() {

  vocabulary <- capeml::lter_cv

  preferred <- data.frame(
    key             = tolower(vocabulary$preferred_label),
    status          = "preferred",
    preferred_label = vocabulary$preferred_label,
    concept_id      = vocabulary$concept_id,
    stringsAsFactors = FALSE
  )

  has_alternative <- !is.na(vocabulary$alternative_labels)
  alternative     <- strsplit(vocabulary$alternative_labels[has_alternative], "; ", fixed = TRUE)

  alternative <- data.frame(
    key             = tolower(trimws(unlist(alternative))),
    status          = "alternative",
    preferred_label = rep(vocabulary$preferred_label[has_alternative], lengths(alternative)),
    concept_id      = rep(vocabulary$concept_id[has_alternative], lengths(alternative)),
    stringsAsFactors = FALSE
  )

  rbind(preferred, alternative)

}


#' @title check keywords against the LTER Controlled Vocabulary
#'
#' @description Checks the keywords of a keyword table that are listed under
#' the "LTER controlled vocabulary" thesaurus (case-insensitive) against
#' \code{lter_cv}. Warns for keywords that are not in the vocabulary, and for
#' alternative labels (naming the preferred label to use instead).
#'
#' @return (invisible) The result of \code{match_lter_cv} for the checked
#' keywords.
#'
#' @noRd
#'
check_lter_cv_keywords <- function(keyword_table) {

  cv_rows  <- tolower(trimws(keyword_table$thesaurus)) == "lter controlled vocabulary"
  keywords <- unique(keyword_table$keyword[cv_rows & !is.na(keyword_table$keyword)])

  if (length(keywords) == 0) {
    return(invisible(match_lter_cv(character())))
  }

  matches <- match_lter_cv(keywords)

  absent <- matches$term[matches$status == "none"]

  if (length(absent) > 0) {
    warning(
      "keyword(s) listed under 'LTER controlled vocabulary' are not in the ",
      "vocabulary (capeml::lter_cv): ", paste(absent, collapse = ", "),
      "; move them to another thesaurus or use a vocabulary term",
      call. = FALSE
    )
  }

  alternative <- matches[matches$status == "alternative", , drop = FALSE]

  if (nrow(alternative) > 0) {
    warning(
      "keyword(s) listed under 'LTER controlled vocabulary' are non-preferred ",
      "terms; use the preferred term: ",
      paste0(alternative$term, " -> ", alternative$preferred_label, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(matches)

}
