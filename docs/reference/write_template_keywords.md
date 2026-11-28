# write keywords.yaml from an investigator metadata template

`write_template_keywords` reads the keywords sheet of a CAP LTER
investigator metadata template (xlsx) and writes keywords.yaml,
appending the CAPLTER Keyword Set List boilerplate.

## Usage

``` r
write_template_keywords(template_path, sheet = "keywords", path = ".")
```

## Arguments

- template_path:

  (character) Path to the metadata template (xlsx).

- sheet:

  (character) Name of the keywords sheet. Defaults to "keywords".

- path:

  (character) Directory to which keywords.yaml is written. Defaults to
  the working directory.

## Value

(invisible) Path to the keywords.yaml file written.

## Details

The sheet columns keyword, thesaurus, and keyword_type are used
(keyword_type becomes type); other columns (e.g., guidance text) and
rows without a keyword are dropped. Thesaurus labels are written as
supplied, in order of first appearance; reviewing them against the
controlled vocabularies is left to the information manager. The function
refuses to write if keywords.yaml or keywords.csv already exists.

## Examples

``` r
if (FALSE) { # \dontrun{
write_template_keywords("metadata_template_project.xlsx")
} # }
```
