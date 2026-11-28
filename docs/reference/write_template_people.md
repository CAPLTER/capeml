# write people.yaml from an investigator metadata template

`write_template_people` reads the personnel sheet of a CAP LTER
investigator metadata template (xlsx) and writes people.yaml with one
entry per person per role.

## Usage

``` r
write_template_people(
  template_path,
  sheet = "personnel",
  path = ".",
  file = "people.yaml"
)
```

## Arguments

- template_path:

  (character) Path to the metadata template (xlsx).

- sheet:

  (character) Name of the personnel sheet. Defaults to "personnel".

- path:

  (character) Package directory (with config.yaml). Defaults to the
  working directory.

- file:

  (character) Output file, relative to `path`. Defaults to
  "people.yaml"; a different name (e.g., "review/people.proposed.yaml")
  drafts a proposal without touching people.yaml.

## Value

(invisible) Path to the people.yaml file written.

## Details

- Each role is a separate entry: a person listed as "creator,
  metadata_provider" becomes one `creator` entry and one
  `metadataProvider` entry. Role spellings are normalized (`creator`,
  `metadataProvider`, `associatedParty`).

- A person found exactly once in the personnel directory
  (`people_source` in config.yaml; matched as `get_people` does, by
  case-insensitive partial last then first name) is written with only
  first name, last name, role, and `data_source: config`; their details
  come from the directory.

- A person not found (or found more than once) is written with the
  details from the template (middle name, organization, email, ORCiD)
  and no `data_source`, and is reported in a message so that they can be
  added to the directory.

- `associatedParty` entries get a placeholder `project_role` to edit.

The function refuses to overwrite an existing output file.

## See also

[`write_people_template`](https://caplter.github.io/capeml/reference/write_people_template.md)
writes an empty people.yaml skeleton when there is no investigator
template.

## Examples

``` r
if (FALSE) { # \dontrun{
write_template_people("metadata_template_project.xlsx")
} # }
```
