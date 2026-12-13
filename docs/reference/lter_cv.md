# lter_cv: the LTER Controlled Vocabulary (snapshot)

`lter_cv` is a snapshot of the LTER Controlled Vocabulary, the keyword
vocabulary maintained by the LTER Information Management community for
describing ecological datasets. capeml uses it to check keywords listed
under the "LTER controlled vocabulary" thesaurus in `keywords.yaml` (see
[`match_lter_cv`](https://caplter.github.io/capeml/reference/match_lter_cv.md)).

## Usage

``` r
lter_cv
```

## Format

A data frame with 702 rows (one per concept) and 6 columns:

- concept_id:

  (integer) the concept's identifier in the vocabulary

- concept_uri:

  (character) the concept's SKOS URI

- preferred_label:

  (character) the preferred term (SKOS `prefLabel`); use this as the
  keyword

- alternative_labels:

  (character) non-preferred synonyms (SKOS `altLabel`), separated by ";
  "; `NA` if none

- broader:

  (character) preferred labels of the broader concepts, separated by ";
  "; `NA` for top-level concepts

- definition:

  (character) definition or scope note (SKOS `definition`); `NA` if none

## Source

LTER Information Management community, LTER Controlled Vocabulary, SKOS
export dated 2018-09-19, archived at
<https://bioportal.bioontology.org/ontologies/LTER-CV>.

## Details

The vocabulary was served at <https://vocab.lternet.edu/vocab/vocab/>.
That server became unavailable in November 2026 and may remain so until
the vocabulary has a new maintainer, so capeml ships a copy that works
without a network connection. The copy is built from the SKOS (RDF/XML)
export archived on BioPortal
(<https://bioportal.bioontology.org/ontologies/LTER-CV>), which
duplicates the vocabulary server.

Snapshot details:

- vocabulary version (ConceptScheme `dc:date`): 2018-09-19

- downloaded from BioPortal: 2026-12-13

- 702 concepts; 183 of them have one or more alternative labels (196 in
  all) and 308 have a definition

The source file and the script that builds this table are in the capeml
source repository under `data-raw/` (`data-raw/lter_cv.R`, which also
records the file's checksum and how to refresh the snapshot). The
vocabulary is included with the permission of the LTER Information
Management community; the SKOS file itself declares no license
(`dc:rights` is empty).

Labels are mostly lowercase; abbreviations and chemical symbols keep
their case (e.g., "LiDAR", "N", "NDVI"). Two preferred labels each
belong to two concepts ("eddy covariance" and "genomics"), as in the
source.

## Note

A keyword should use a concept's `preferred_label`. An
`alternative_labels` value (a SKOS `altLabel`, shown as "use for" in the
vocabulary browser) is a non-preferred synonym that points to the
preferred label: "estuary" is an alternative label of the preferred
label "estuaries".

`definition` is reproduced as it appears in the source. Some entries are
editorial notes rather than definitions.

## See also

[`match_lter_cv`](https://caplter.github.io/capeml/reference/match_lter_cv.md)

## Examples

``` r
head(lter_cv[, c("preferred_label", "alternative_labels", "broader")])
#>          preferred_label alternative_labels                             broader
#> 1                  trees               tree                     vascular plants
#> 2                forests             forest                   forest ecosystems
#> 3    aboveground biomass               <NA>                             biomass
#> 4 aboveground production               <NA>                          production
#> 5              abundance               <NA> population and community properties
#> 6              accretion               <NA>                geological processes

# concepts whose broader concept is "aquatic ecosystems"
lter_cv[grepl("aquatic ecosystems", lter_cv$broader), "preferred_label"]
#> [1] "estuaries"  "lakes"      "rivers"     "streams"    "oceans"    
#> [6] "intertidal" "reefs"      "ponds"     
```
