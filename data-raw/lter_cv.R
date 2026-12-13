## code to prepare the `lter_cv` dataset
##
## Source: the LTER Controlled Vocabulary as SKOS (RDF/XML), the archived copy
## on BioPortal (https://bioportal.bioontology.org/ontologies/LTER-CV), which
## duplicates the vocabulary formerly served at
## https://vocab.lternet.edu/vocab/vocab/. That server became unavailable in
## November 2026, possibly indefinitely, so capeml ships a snapshot.
##
## BioPortal serves downloads only to logged-in users (or with a BioPortal API
## key), so the file is downloaded by hand and kept in this directory:
##
##   data-raw/lter_cv/lter-controlled-vocabulary.rdf
##   ConceptScheme dc:date 2018-09-19; 702 concepts
##   sha256 b025fd97f52dd344b3c7039de9b6381599af325a537c28757f2f45070c46c8df
##   downloaded 2026-12-13
##
## To refresh: replace the file with a newer SKOS (RDF/XML) export, update the
## notes and checksum above and the version details in R/lter_cv.R, rerun
## this script, and record the change in NEWS.md.

source_file <- file.path("data-raw", "lter_cv", "lter-controlled-vocabulary.rdf")

expected_sha256 <- "b025fd97f52dd344b3c7039de9b6381599af325a537c28757f2f45070c46c8df"

actual_sha256 <- digest::digest(source_file, algo = "sha256", file = TRUE)

if (!identical(actual_sha256, expected_sha256)) {
  stop(
    source_file, " does not match the recorded checksum; update the notes ",
    "at the top of this script if the source was replaced on purpose"
  )
}

skos <- rdflib::rdf_parse(doc = source_file, format = "rdfxml")

query <- function(where) {
  rdflib::rdf_query(
    skos,
    paste0(
      "PREFIX skos: <http://www.w3.org/2004/02/skos/core#>\n",
      "SELECT * WHERE { ", where, " }"
    )
  )
}

preferred   <- query("?concept a skos:Concept ; skos:prefLabel ?label")
alternative <- query("?concept skos:altLabel ?label")
definition  <- query("?concept skos:definition ?definition")
broader     <- query("?concept skos:broader ?broader")

# one string per concept for multi-valued properties, in a stable order
collapse_by_concept <- function(df, value) {
  df |>
    dplyr::arrange(.data$concept, .data[[value]]) |>
    dplyr::summarise(
      "{value}" := paste(unique(.data[[value]]), collapse = "; "),
      .by = "concept"
    )
}

broader_labels <- broader |>
  dplyr::left_join(
    dplyr::rename(preferred, broader = "concept", broader_label = "label"),
    by = "broader"
  ) |>
  dplyr::select("concept", "broader_label")

lter_cv <- preferred |>
  dplyr::rename(preferred_label = "label") |>
  dplyr::left_join(
    collapse_by_concept(dplyr::rename(alternative, alternative_labels = "label"), "alternative_labels"),
    by = "concept"
  ) |>
  dplyr::left_join(
    collapse_by_concept(broader_labels, "broader_label"),
    by = "concept"
  ) |>
  dplyr::left_join(definition, by = "concept") |>
  dplyr::transmute(
    concept_id         = as.integer(sub(".*/", "", .data$concept)),
    concept_uri        = .data$concept,
    preferred_label    = trimws(.data$preferred_label),
    alternative_labels = .data$alternative_labels,
    broader            = .data$broader_label,
    definition         = trimws(.data$definition)
  ) |>
  dplyr::arrange(.data$concept_id) |>
  as.data.frame()

stopifnot(
  nrow(lter_cv) == 702,
  !anyDuplicated(lter_cv$concept_id),
  !anyNA(lter_cv$preferred_label)
)

usethis::use_data(lter_cv, overwrite = TRUE)
