#' @title lter_cv: the LTER Controlled Vocabulary (snapshot)
#'
#' @description \code{lter_cv} is a snapshot of the LTER Controlled Vocabulary,
#' the keyword vocabulary maintained by the LTER Information Management
#' community for describing ecological datasets. capeml uses it to check
#' keywords listed under the "LTER controlled vocabulary" thesaurus in
#' \code{keywords.yaml} (see \code{\link{match_lter_cv}}).
#'
#' @details The vocabulary was served at
#' \url{https://vocab.lternet.edu/vocab/vocab/}. That server became unavailable
#' in November 2026 and may remain so until the vocabulary has a new
#' maintainer, so capeml ships a copy that works without a network
#' connection. The copy is built from the SKOS (RDF/XML) export archived on
#' BioPortal (\url{https://bioportal.bioontology.org/ontologies/LTER-CV}),
#' which duplicates the vocabulary server.
#'
#' Snapshot details:
#' \itemize{
#'   \item vocabulary version (ConceptScheme \code{dc:date}): 2018-09-19
#'   \item downloaded from BioPortal: 2026-12-13
#'   \item 702 concepts; 183 of them have one or more alternative labels
#'     (196 in all) and 308 have a definition
#' }
#'
#' The source file and the script that builds this table are in the capeml
#' source repository under \code{data-raw/} (\code{data-raw/lter_cv.R}, which
#' also records the file's checksum and how to refresh the snapshot). The
#' vocabulary is included with the permission of the LTER Information
#' Management community; the SKOS file itself declares no license
#' (\code{dc:rights} is empty).
#'
#' Labels are mostly lowercase; abbreviations and chemical symbols keep their
#' case (e.g., "LiDAR", "N", "NDVI"). Two preferred labels each belong to two
#' concepts ("eddy covariance" and "genomics"), as in the source.
#'
#' @note A keyword should use a concept's \code{preferred_label}. An
#' \code{alternative_labels} value (a SKOS \code{altLabel}, shown as "use for"
#' in the vocabulary browser) is a non-preferred synonym that points to the
#' preferred label: "estuary" is an alternative label of the preferred label
#' "estuaries".
#'
#' @note \code{definition} is reproduced as it appears in the source. Some
#' entries are editorial notes rather than definitions.
#'
#' @format A data frame with 702 rows (one per concept) and 6 columns:
#' \describe{
#'  \item{concept_id}{(integer) the concept's identifier in the vocabulary}
#'  \item{concept_uri}{(character) the concept's SKOS URI}
#'  \item{preferred_label}{(character) the preferred term (SKOS
#'    \code{prefLabel}); use this as the keyword}
#'  \item{alternative_labels}{(character) non-preferred synonyms (SKOS
#'    \code{altLabel}), separated by "; "; \code{NA} if none}
#'  \item{broader}{(character) preferred labels of the broader concepts,
#'    separated by "; "; \code{NA} for top-level concepts}
#'  \item{definition}{(character) definition or scope note (SKOS
#'    \code{definition}); \code{NA} if none}
#' }
#'
#' @source LTER Information Management community, LTER Controlled Vocabulary,
#' SKOS export dated 2018-09-19, archived at
#' \url{https://bioportal.bioontology.org/ontologies/LTER-CV}.
#'
#' @seealso \code{\link{match_lter_cv}}
#'
#' @examples
#' head(lter_cv[, c("preferred_label", "alternative_labels", "broader")])
#'
#' # concepts whose broader concept is "aquatic ecosystems"
#' lter_cv[grepl("aquatic ecosystems", lter_cv$broader), "preferred_label"]
#'
"lter_cv"
