# convert a keywords.csv file to keywords.yaml

`convert_keywords` migrates a legacy keywords.csv (columns thesaurus,
keyword, type) to the keywords.yaml format, verifies that both files
yield identical keywords, and renames the CSV to keywords.csv.bak so
that only the YAML file is used.

## Usage

``` r
convert_keywords(file = "keywords.csv")
```

## Arguments

- file:

  (character) Path to the keywords CSV. Defaults to "keywords.csv" in
  the working directory.

## Value

(invisible) Path to the keywords.yaml file written.

## Examples

``` r
if (FALSE) { # \dontrun{
convert_keywords("keywords.csv")
} # }
```
