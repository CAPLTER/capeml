# translate personnel metadata to eml

`get_people` harvests metadata pertaining to deataset personnel (people)
documented in a \`people.yaml\` file and translates those metadata to a
lists appropriate for inclusion in a EML \<dataset\> as
\`EML::eml\$creator\`, \`EML::eml\$metadataProvider\`, and
\`EML::eml\$associatedParty\` as relevant.

## Usage

``` r
get_people()
```

## Value

lists of data personnel appropriate for inclusion in a EML \<dataset\>
as \`EML::eml\$creator\`, \`EML::eml\$metadataProvider\`, and
\`EML::eml\$associatedParty\` as relevant

## Details

Each people.yaml entry's `data_source` sets where the person's details
come from: `config` looks the person up (by last, then first name) in
the personnel directory named by `people_source` in config.yaml; any
other value is a path to such a directory CSV; empty or absent means the
entry's own values are used. A directory lookup must match exactly one
person. Draft people.yaml from an investigator template with
[`write_template_people`](https://caplter.github.io/capeml/reference/write_template_people.md).
