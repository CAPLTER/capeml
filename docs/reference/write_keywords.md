# write a keywords template file

`write_keywords` writes a keywords.yaml template for supplying dataset
keywords. The template includes the CAPLTER Keyword Set List keywords
that belong in every CAP LTER data package, an example LTER controlled
vocabulary keyword, and empty LTER core areas, CAP LTER IRT, and Creator
Defined Keyword Set entries to fill. keywords.yaml is read by
[`create_keywordSet`](https://caplter.github.io/capeml/reference/create_keywordSet.md)
(via
[`create_dataset`](https://caplter.github.io/capeml/reference/create_dataset.md)).

## Usage

``` r
write_keywords(path = ".", overwrite = FALSE)
```

## Arguments

- path:

  (character) Path to where the file will be written. Defaults to the
  current directory.

- overwrite:

  (logical) Indicates to overwrite an existing keywords.yaml.

## Value

(invisible) Path to the keywords.yaml file written.

## Details

Keywords are written in YAML only. The function refuses to write if
keywords.yaml exists (unless `overwrite = TRUE`) or if a legacy
keywords.csv exists (see
[`convert_keywords`](https://caplter.github.io/capeml/reference/convert_keywords.md)).

## Examples

``` r
 # write_keywords()
 # write_keywords(overwrite = TRUE)
```
