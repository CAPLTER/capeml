# match terms to the LTER Controlled Vocabulary

`match_lter_cv` looks up terms in
[`lter_cv`](https://caplter.github.io/capeml/reference/lter_cv.md),
capeml's snapshot of the LTER Controlled Vocabulary, and reports whether
each term is a preferred label, an alternative (non-preferred) label, or
not in the vocabulary. No network connection is needed.

## Usage

``` r
match_lter_cv(terms)
```

## Arguments

- terms:

  (character) Terms to look up, e.g. keywords.

## Value

A data frame with one row per term, in the order given, and the columns:

- term:

  the term as supplied

- status:

  `"preferred"` (the term is a preferred label), `"alternative"` (the
  term is an alternative label; use `preferred_label` instead), or
  `"none"` (not in the vocabulary)

- preferred_label:

  the preferred label to use as the keyword, spelled as in the
  vocabulary; `NA` when `status` is `"none"`

- concept_id:

  the matching concept identifier(s), separated by "; " when a label
  belongs to more than one concept; `NA` when `status` is `"none"`

## Details

Matching ignores case and surrounding whitespace, and otherwise requires
the whole term to match ("stream" does not match "streams"). Partial
matching is deliberately not done: a keyword listed under the "LTER
controlled vocabulary" thesaurus should be a vocabulary term exactly.

`create_dataset` uses this function to check the keywords listed under
the "LTER controlled vocabulary" thesaurus in `keywords.yaml`.

## See also

[`lter_cv`](https://caplter.github.io/capeml/reference/lter_cv.md)

## Examples

``` r
match_lter_cv(c("estuaries", "Estuary", "urban", "turtles"))
#>        term      status preferred_label concept_id
#> 1 estuaries   preferred       estuaries        182
#> 2   Estuary alternative       estuaries        182
#> 3     urban   preferred           urban        609
#> 4   turtles        none            <NA>       <NA>
```
