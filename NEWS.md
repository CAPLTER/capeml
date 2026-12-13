# capeml 2.13.0

capeml now includes the LTER Controlled Vocabulary, so keywords can be checked
against it without the vocabulary server (vocab.lternet.edu), which has been
unavailable since November 2026.

## New features

* `lter_cv`: a snapshot of the LTER Controlled Vocabulary (702 concepts,
  vocabulary version 2018-09-19), built from the SKOS export archived on
  BioPortal (<https://bioportal.bioontology.org/ontologies/LTER-CV>). One row
  per concept: identifier, URI, preferred label, alternative labels, broader
  concepts, and definition. The source file and the build script
  (`data-raw/lter_cv.R`, with the file's checksum and how to refresh it) are
  in the source repository. Included with the permission of the LTER
  Information Management community.
* `match_lter_cv()` reports whether each term is a preferred label, an
  alternative (non-preferred) label, or not in the vocabulary, and gives the
  preferred label to use. Matching ignores case but requires the whole term.

## Changes

* `create_dataset()` checks the keywords listed under the
  "LTER controlled vocabulary" thesaurus against `lter_cv` and warns about
  keywords that are not vocabulary terms, and about alternative terms (naming
  the preferred term).

# capeml 2.12.0

Keywords move to YAML, personnel can be resolved from a directory named in
config.yaml, and metadata can be drafted from an investigator's metadata
template (xlsx). These changes support the optional
[capemlAI](https://github.com/CAPLTER/capemlAI) agent skills but are complete
without them.

## Breaking changes

* `write_keywords()` writes `keywords.yaml`, not `keywords.csv`, and stops if
  a `keywords.csv` already exists.
* `create_dataset()` stops if a package has both a CSV and a YAML keywords
  file (or neither).

## New features

* `keywords.yaml`: keywords grouped by thesaurus, each with an optional type.
  `create_keywordSet()` reads YAML or legacy CSV and drops empty keywords.
* `convert_keywords()` migrates a legacy `keywords.csv` to `keywords.yaml`,
  verifies that the keywords are unchanged, and renames the CSV to
  `keywords.csv.bak`.
* `write_template_keywords()` drafts `keywords.yaml` from the keywords sheet
  of an investigator's metadata template and adds the CAP LTER boilerplate.
* `write_template_people()` drafts `people.yaml` from the personnel sheet of
  an investigator's metadata template: one entry per person per role,
  `data_source: config` for people found in the personnel directory, the
  template's values for anyone else.
* `people_source` in config.yaml names the personnel directory CSV;
  people.yaml entries with `data_source: config` are resolved against it.
  `write_config()` gains a `people_source` argument (default `NULL`: the key
  is not written), and `read_package_configuration()` returns it.
* The template work flow (`write_template()`) is rewritten: optional chunks
  that draft people and keywords from an investigator template, coverage from
  the template's dataset sheet (handles Excel serial dates), a section per
  data entity, taxonomic coverage when `taxa_map.csv` exists, and a
  post-build section that is run by hand (no automatic `create_package()`).

## Changes

* `create_dataset()` warns if the CAP LTER boilerplate keywords (CAPLTER
  Keyword Set List) are missing.
* An empty or `NA` `data_source` in people.yaml now means the entry's own
  values are used, as an absent `data_source` already did.
* readxl and openxlsx are suggested (not imported) packages, needed only for
  investigator templates.
* Attribute and factor templates are written only as YAML; CSV templates
  remain readable as legacy input.

# capeml 2.11.1

* QUDT unit tables (`qudt_table`, `qudt_table_en_us`, `qudt_table_en_uk`)
  updated.
* Numeric minimum and maximum values in attribute templates use the fewest
  significant digits (15, else 17) that reproduce the value exactly, e.g.
  `26.17` rather than `26.170000000000002`.

# capeml 2.11.0

## Breaking changes

* `pg_local_connect()` is removed, and DBI/RPostgres are no longer
  dependencies, so installing capeml never requires libpq. Connect with
  `DBI::dbConnect(RPostgres::Postgres(), ...)` directly.

## New features

* A `version` key in config.yaml hard-codes the package version, so
  `create_dataset()`, `create_eml()`, and `write_cap_eml()` make no EDI API
  calls to determine it. `write_config(version = )` writes the key.
* otherEntity objects can have attribute and factor metadata:
  `write_other_attributes()` and `write_other_factors()` write templates that
  `create_otherEntity()` reads.

# capeml 2.10.0

## New features

* `metadata_path` and `data_path` in config.yaml place attribute and factor
  templates, and data files, outside the working directory. See
  `get_locations()`, `find_template()`, and `find_data_file()`.
* Numeric bounds are computed from finite values only; columns with no finite
  values get empty bounds that are omitted from the EML. Logical columns are
  handled in attribute metadata.

# capeml 2.9.1 and earlier

See the git log.
