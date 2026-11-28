# create_keywordSet

create_keywordSet generates a list of keywords and attributes that is
suitable for passing to the keywordSet parameter of a eml\$dataset

## Usage

``` r
create_keywordSet(keywordsFile)
```

## Arguments

- keywordsFile:

  The quoted path and name of the keywords file (.yaml, .yml, or .csv).

## Value

list of keywords and attributes that is suitable for passing to the
keywordSet parameter of a eml\$dataset

## Details

A keywordSet entity is created from a keywords file in YAML
(keywords.yaml, the current format written by `write_keywords`) or CSV
(keywords.csv, legacy; columns thesaurus, keyword, type). One keywordSet
is created per thesaurus, in order of first appearance; `type` (e.g.,
theme, place) is an optional attribute of each keyword. Keywords that
are empty are dropped. See
[`convert_keywords`](https://caplter.github.io/capeml/reference/convert_keywords.md)
to migrate a CSV file to YAML.

## Examples

``` r
# keywords <- create_keywordSet("keywords.yaml")
# dataset  <- EML::eml$dataset(keywordSet = keywords)
```
