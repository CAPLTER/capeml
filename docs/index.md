  
  

### capeml: tools to aid the generation of EML metadata

### overview

This package contains tools to aid the generation of EML metadata with
intent to publish a dataset (data + metadata) in the Environmental Data
Initiative (EDI) data repository. Functions and a template work flow are
included that allow for the creation of metadata at the dataset level,
and individual data entities (e.g., other entities, data tables).

Helper functions for the creation of dataset metadata for dataTable and
otherEntity objects using the [EML](https://docs.ropensci.org/EML/)
package are supported. The package can be extended with companion
packages for spatial data:
[capemlVector](https://github.com/CAPLTER/capemlVector) for
`spatialVector` (KML, GeoJSON, shapefile) metadata, and
[capemlGIS](https://github.com/CAPLTER/capemlGIS) for `spatialRaster`
metadata.

A template work flow is available as part of this package. The template
is automatically generated if a new project is created with
`write_directory`, which also generates a `config.yaml` file and new
directory, or with the `write_template` function.

Changes between versions are summarized in
[NEWS.md](https://caplter.github.io/capeml/NEWS.md).

### installation

Install from GitHub with [pak](https://pak.r-lib.org/):

``` r
pak::pak("CAPLTER/capeml")
```

Drafting metadata from an investigator’s metadata template (xlsx)
additionally requires the [readxl](https://readxl.tidyverse.org/)
package.

### AI-assisted workflow (optional): capemlAI

capeml is complete on its own; nothing in it requires AI tools.
[capemlAI](https://github.com/CAPLTER/capemlAI) is an optional
companion: a set of narrow agent skills for Claude Code or Codex that
help the information manager (IM) with the parts of a capeml workflow
that are tedious or easy to get wrong:

| skill | helps with | capeml input |
|----|----|----|
| `capeml-qc` | profiling raw data; comparing raw with cleaned CSVs | your cleaning code |
| `capeml-attributes` | filling attribute definitions, units, and codes from the investigator’s template | `*_attrs.yaml`, `*_factors.yaml` |
| `capeml-data-objects` | drafting and checking entity entries | `data_objects.yaml` |
| `capeml-people` | drafting people and checking them against the personnel directory | `people.yaml` |
| `capeml-keywords` | LTER controlled vocabulary, core areas, CAP IRTs | `keywords.yaml` |
| `capeml-coverage` | temporal, geographic, and taxonomic coverage from the data | coverage chunk, `taxa_map.csv` |

The skills run only when called by name, base every finding on code
output saved in a `review/` directory, write drafts there for the IM to
accept, and never edit submitted files, render the workflow, build EML,
or contact EDI. The IM remains responsible for everything published. See
the capemlAI README for installation and use.

### options

#### EML version

This package defaults to the current version of EML. Users can switch to
the previous version with `emld::eml_version("eml-2.1.1")`.

#### project naming

Most EML-generating functions in the capeml ecosystem will create both
physical objects and EML references to those objects. By default, the
package will name output files with the format
`identifier`\_`object-name`.`file-extension` (e.g., *664_site_map.png*).
The target object (e.g., my_map.png) is renamed with the additional
metadata and this object name is referenced in the EML metadata. Project
naming can be disabled by setting the `projectNaming` flag to `FALSE`.
When set to FALSE, the object name is not changed, and the name of the
data object as read into the R environment is written to file and
referenced in the EML. Note that the package identifier (number) is not
passed as an argument, and must exist in `config.yaml` (as
`identifier`).

### getting started

#### new projects

For new projects, `write_directory` will create a project directory at
the current (default) or specified path. The package scope and number
(e.g., “edi”, 521) are passed as arguments, with the package name (i.e.,
scope + identifier) becoming the directory name. Within the newly
created directory, a template work flow as a Quarto (qmd) file with the
package scope and number as the file name is generated. Additional files
include a `config.yaml` for providing project-level metadata, a
`people.yaml` for providing project personnel details (see below), and a
`keywords.yaml` file for providing project keywords. In `config.yaml`,
the provided scope and package identifier are generated as parameters.
Note that each of these template files can be generated outside of
`write_directory` with package functions (see below).

Creating a new project from the command line (*sensu* below) then
opening it with R is a convenient approach.

*create project from command line*

``` r
R --vanilla -e 'capeml::write_directory(scope = "knb-lter-cap", identifier = 716)'
```

#### existing projects

For existing projects, we can generate any of the needed configuration
files with package functions:

- `write_config` generates `config.yaml` with the package scope and
  identifier (e.g., “edi”, 521) passed as an argument to the function. A
  version number can optionally be passed as a separate argument to
  hard-code the package version (see below).
- `write_template` generates a template work flow as a Quarto (qmd) file
  named with the package scope and identifier.
- `write_people_template` generates a template yaml file for providing
  metadata regarding project personnel.
- `write_keywords` generates a template yaml file (`keywords.yaml`) for
  providing metadata regarding project keywords.

When the investigator supplied a metadata template (xlsx),
`write_template_people` and `write_template_keywords` draft
`people.yaml` and `keywords.yaml` from its personnel and keywords sheets
(see the template work flow). Neither overwrites an existing file.

#### config.yaml

| key | purpose |
|----|----|
| `scope`, `identifier` | package name (e.g., knb-lter-cap.716); required |
| `version` | optional; hard-codes the package version (see below) |
| `title`, `maintenance`, `geographic_description` | dataset title, maintenance status, and default geographic description |
| `metadata_path` | optional; directory for attribute and factor templates (default: working directory) |
| `data_path` | optional; one or more directories searched for data files |
| `people_source` | optional; path to the personnel directory CSV used by `data_source: config` in `people.yaml` |

### construct a dataset

#### project details: dataset package number and package identifier

Package details, including scope and identifier are read from
config.yaml. The appropriate version is determined by identifying the
highest version currently in the production environment of the EDI
repository (1 for new packages).

##### hard-coding the package version

Determining the version requires calls to the EDI API (and an
`EDI_API_KEY`), which can be slow or unavailable in remote environments
such as ASU SOL. To skip the API entirely, add a `version` key to
`config.yaml`:

``` yaml
scope: knb-lter-cap
identifier: 716
version: 3
```

When `version` is present, `create_dataset`, `create_eml`, and
`write_cap_eml` use that value, print a message noting that the EDI
repository was not queried, and make no API calls. The value must be a
positive whole number. It is not updated automatically: increment it for
each new revision of the package, or remove the key to return to
determining the version from EDI. `write_config(..., version = 3)`
writes the key when creating a new `config.yaml`.

#### title

The dataset title is read from the `title` parameter of `config.yaml`.
The title can be quoted or unquoted but must be quoted if the title
contains a colon.

#### maintenance

The maintenance status of a project is read from the `maintenance`
parameter of `config.yaml`. Standardized language is provided for either
`none` (updates not anticipated) or `regular` (approximately annual
updates are anticipated) maintenance regimes. `NULL` or text other than
`none` or `regular` will omit the `maintenance` element from the
resulting EML.

#### abstract

The `create_dataset` function will look for a `abstract.md` file in the
working directory or at the path provided if specified. `abstract.md`
must be a markdown file.

#### keywords

Keywords are provided in `keywords.yaml`: a list of thesauri, each with
its keywords and an optional keyword type (e.g., theme, place).
`write_keywords` creates a template that includes the CAP LTER
boilerplate keywords (CAPLTER Keyword Set List);
`write_template_keywords` drafts the file from the keywords sheet of an
investigator’s metadata template.

``` yaml
- thesaurus: LTER controlled vocabulary
  keywords:
  - keyword: urban
    type: theme
- thesaurus: CAPLTER Keyword Set List
  keywords:
  - keyword: cap lter
    type: theme
```

`create_dataset` reads `keywords.yaml` (or `keywords.yml`). Packages
from earlier versions may still use `keywords.csv`, which is read as
before;
[`convert_keywords()`](https://caplter.github.io/capeml/reference/convert_keywords.md)
migrates a CSV to `keywords.yaml` (and renames the CSV to
`keywords.csv.bak`). Having both a CSV and a YAML keywords file is an
error, and `create_dataset` warns if the CAP LTER boilerplate keywords
are missing.

##### the LTER Controlled Vocabulary

Where possible, describe ecological topics with terms from the [LTER
Controlled
Vocabulary](https://bioportal.bioontology.org/ontologies/LTER-CV) and
list them under the `LTER controlled vocabulary` thesaurus. The
vocabulary server (vocab.lternet.edu) has been unavailable since
November 2026, so capeml includes a snapshot of the vocabulary,
`lter_cv` (702 concepts, vocabulary version 2018-09-19), that works
without a network connection:

``` r
# is a term in the vocabulary, and is it the preferred term?
capeml::match_lter_cv(c("estuaries", "estuary", "turtles"))
#>        term      status preferred_label concept_id
#> 1 estuaries   preferred       estuaries        182
#> 2   estuary alternative       estuaries        182
#> 3   turtles        none            <NA>       <NA>

# browse the vocabulary, e.g. terms under "aquatic ecosystems"
lter_cv <- capeml::lter_cv
lter_cv[grepl("aquatic ecosystems", lter_cv$broader), "preferred_label"]
```

Use a concept’s preferred term as the keyword: an alternative term
(e.g., “estuary”) is a synonym that points to the preferred one
(“estuaries”). Matching ignores case but otherwise requires the whole
term. When it builds the dataset, `create_dataset` checks the keywords
listed under `LTER controlled vocabulary` and warns about any that are
not vocabulary terms, or that are alternative terms (naming the
preferred term to use). Move other keywords to another thesaurus, such
as `Creator Defined Keyword Set`. See
[`?lter_cv`](https://caplter.github.io/capeml/reference/lter_cv.md) for
the snapshot’s source and how it is refreshed.

#### methods

The `create_dataset` function will look for a `methods.md` file in the
working directory or at the path provided if specified (`methods.md`
must be a markdown file).

Alternatively, the work flow below is an approach of developing methods
if provenance data are required or there are multiple methods files.

EDI API requests require an API key. Store the key as `EDI_API_KEY` in
`~/.Renviron`, restart R, and keep the key out of scripts and version
control.

``` r
capeml::edi_login()

# methods from file tagged as markdown
main <- list(description = capeml::read_markdown("methods.md"))

# provenance: naip
naip            <- emld::as_emld(EDIutils::get_provenance_metadata("knb-lter-cap.623.1"))
naip$`@context` <- NULL
naip$`@type`    <- NULL

# provenance: lst
landSurfaceTemp            <- emld::as_emld(EDIutils::get_provenance_metadata("knb-lter-cap.677.1"))
landSurfaceTemp$`@context` <- NULL
landSurfaceTemp$`@type`    <- NULL

rich_methods <- EML::eml$methods(
  methodStep = list(
    main,
    naip,
    landSurfaceTemp
  )
)
```

#### coverages

*Geographic* and *temporal* coverages are straightforward and documented
in the work flow, but creating a *taxonomic* coverage is a bit more
involved.

##### when do you need capemlTaxa?

| Scenario | Package(s) needed |
|----|----|
| You have `taxa_map.csv` from a previous run and taxa have not changed | `capeml` only |
| You are building EML from an already-curated taxonomy table | `capeml` only |
| You need to query ITIS to map raw taxon names for the first time | `capeml` + `capemlTaxa` |
| Taxa have changed and `taxa_map.csv` must be refreshed | `capeml` + `capemlTaxa` |

Taxonomic metadata assembly (`create_taxonomicCoverage`) always stays in
`capeml`; only the initial lookup step (`write_taxa_map`) lives in
`capemlTaxa`.

A sample work flow for creating a taxonomic coverage:

Install capemlTaxa only when you need to generate or refresh
`taxa_map.csv`:

``` r
pak::pak("caplter/capemlTaxa")
```

``` r
# Example - draw taxonomic information from existing resource:

taxa <- dplyr::bind_rows(
  annuals["vegetation_scientific_name"],
  shrubs_surveys["vegetation_scientific_name"],
  trees["vegetation_scientific_name"],
  number_perennials["vegetation_scientific_name"],
  hedges["vegetation_scientific_name"],
  arthropods |>
    dplyr::distinct(arthropod_scientific_name) |>
    dplyr::rename(vegetation_scientific_name = arthropod_scientific_name)
) |>
  dplyr::rename(scientific_name = vegetation_scientific_name) |>
  dplyr::distinct(scientific_name) |>
  as.data.frame()

capemlTaxa::write_taxa_map(
  taxa_df  = taxa,
  taxa_col = scientific_name
)

taxaCoverage <- capeml::create_taxonomicCoverage()

coverage$taxonomicCoverage <- taxaCoverage


# Example - construct taxonomic resource:

gambelQuail <- tibble::tibble(taxName = "Callipepla gambelii")

capemlTaxa::write_taxa_map(
  taxa_df  = gambelQuail,
  taxa_col = taxName 
)

taxaCoverage <- capeml::create_taxonomicCoverage()

coverage$taxonomicCoverage <- taxaCoverage
```

#### people

Project personnel metadata in the form of `<creator>`,
`<metadataProvider>`, and `<associatedParty>` are provided via the
`people.yaml` configuration file. The following example illustrates
personnel metadata for two `<creators>`, and one each
`<metadataProvider>` and `<associatedParty>`.

``` yaml
- last_name: Gannon
  first_name: Richard
  middle_name: ~
  role_type: creator
  email: rgannon@cardinals.usfl
  orcid: 1111-1111-11x1-1111
  data_source: ~
- last_name: Carrol
  first_name: Pete
  middle_name: ~
  role_type: creator
  email: pcarroll@seahawks.usfl
  orcid: 2222-2x22-2222-2222
  data_source: ~
- last_name: Payton
  first_name: Sean
  middle_name: ~
  role_type: metadataProvider
  email: spayton@broncos.usfl
  orcid: ~
  data_source: ~
- last_name: Jim
  first_name: Harbaugh
  middle_name: ~
  role_type: associatedParty
  project_role: "head coach"
  email: jharbaugh@chargers.usfl
  orcid: 3x33-3333-3333-2222
  data_source: ~
```

If personnel are involved with many or repeated projects, it may be
easier to keep personnel metadata in a file that `people.yaml` can
reference. Below is an example of the same personnel metadata but
drawing from a tabular csv file of personnel metadata. In this case, the
tabular csv file contains most of the details (e.g., email, orcid) so we
do not have to include those details in the yaml, and partial matching
is supported so we do not have to pass the full names. We pass the
location of the personnel tabular metadata file with `data_source`. We
can also mix and match providing metadata via yaml and drawing from a
tabular file. For example metadata pertaining to Pete Carrol are passed
via yaml whereas metadata for all other personnel are drawn from the
tabular file, with the presence of a `data_source` providing the
indication to generate EML metadata from the details provided in the
yaml or draw them from a tabular file.

``` yaml
- last_name: Ganon
  first_name: Ri
  middle_name: ~
  role_type: creator
  email: ~
  orcid: ~
  data_source: "path/file.csv"
- last_name: Carrol
  first_name: Pete
  middle_name: ~
  role_type: creator
  email: pcarroll@seahawks.nfl
  orcid: 2222-2x22-2222-2222
  data_source: ~
- last_name: Payt
  first_name: Se
  middle_name: ~
  role_type: 
  email: ~
  orcid: ~
  data_source: "path/file.csv"
- last_name: Harbaugh
  first_name: Jim
  middle_name: ~
  role_type: associatedParty
  project_role: "head coach"
  email: ~
  orcid: ~
  data_source: "path/file.csv"
```

Rather than repeating the directory path in each entry, set
`people_source` in `config.yaml` once and use `data_source: config`:

``` yaml
# config.yaml
people_source: ~/path/to/personnel_directory.csv

# people.yaml
- last_name: Payton
  first_name: Sean
  role_type: creator, metadataProvider
  data_source: config
```

A directory lookup (by last, then first name; case-insensitive, partial)
must match exactly one person, otherwise `create_dataset` stops. An
empty `data_source` means the entry’s own values are used. Give each
person one entry per role (a creator who is also the metadata provider
has two entries). `write_template_people` drafts `people.yaml` from an
investigator’s metadata template, using `data_source: config` for people
found in the directory and the template’s values for anyone else.

If employing a tabular csv file to generate personnel metadata, it must
have the following structure:

| last_name | first_name | middle_name | organization | email | orcid |
|----|----|----|----|----|----|
| Gannon | Richard | NA | Phoenix Cardinals | <rgannon@cardinals.usfl> | 1111-1111-11x1-1111 |
| Payton | Sean | NA | Colorado Broncos | <spayton@broncos.usfl> | NA |
| Harbaugh | Jim | NA | California Chargers | <jharbaugh@chargers.usfl> | 3x33-3333-3333-2222 |

#### data objects

**overview: create a EML dataTable**

There are (up to) three resources that we use to provide metadata about
our EML dataTable data objects. The workflow goes like this:

1.  Load the data into the R environment and process as appropriate.

2.  Generate a yaml template specific to that data object to document
    entity attributes.

`write_attributes(data_entity)` will generate a template as a yaml file
in the working directory based on properties of the data entity such
that metadata properties (e.g., attributeDefinition, units, annotations)
can be added via a editor.

3.  If relevant, generate a yaml template specific to that data object
    to document entity attributes that are factors (categorical).

`write_factors(data_entity)` will generate a template as a yaml file in
the working directory based on columns of the data entity that are
factors such that details of factor levels can be added via a editor.

4.  Add the data entity details (e.g., data object name, description) to
    the `data_objects.yaml` file in the project directory. An entry for
    a dataTable where the data object in the R environment is titled
    `datasonde_record` might look like the following:

``` yaml
datasonde_record:
  type: table
  dfname: datasonde_record
  description: "record of datasonde readings in the Tempe Town Lake, Tempe, Arizona, USA"
  dateRangeField: ~
  overwrite: TRUE
  projectNaming: TRUE
  missingValueCode: ~
  additional_information: ~
```

5.  when the dataset is created, any numeric attributes that had custom
    (i.e., not in the EML schemas) will be listed in a
    `custom_units.yaml` template file where a description can be
    provided.

*A special case of updating existing datasets:*

A common need with long-term, ongoing research to update existing
metadata. A challenge is that we do not want to have to rebuild from
scratch the attribute metadata for a data entity that we constructed
with
[`write_attributes()`](https://caplter.github.io/capeml/reference/write_attributes.md)
at each update. In terms of attribute metadata, definitions, units, etc.
are relatively static but what often change are the minimum and maximum
values for numeric variables as the observation record grows. We could
ascertain the minimum and maximum values for numeric variables then
manually update existing attribute metadata but this is tedious,
error-prone, and can be time consuming when dealing with many variables.
The `update_attributes` function takes care of this for us by reading
the existing attribute metadata for a given data entity and updating
those metadata with the minimum and maximum values for any numeric
variables for said data entity.

Under the hood, `capeml` is using the `create_dataTable` function to
build the dataTable metadata in EML format for each tabular data
resource listed in `data_objects.yaml`. This function provides many
services for given a rectangular data matrix of type dataframe or tibble
in the R environment:

- the data entity is written to file as a csv in the working directory
  with the file name: identifier_data-entity-name.csv (or
  data-entity-name.csv if project naming is not invoked).
- metadata provided in the attributes and factors (if relevant)
  templates are ingested
- a EML object of type dataTable that reflects metadata detailed in the
  attributes and factors files noted above is returned
- units that are outside the EML standard unit library (e.g., custom,
  QUDT) are added to a `custom_units.yaml` file in the project directory

We can invoke `create_dataTable` outside of building a dataset, which
can be helpful for previewing dataTable EML metadata before it goes into
a xml file or debugging. A workflow around `create_dataTable` might look
like this:

``` r
my_table <- import / generate...process...

# Note: the `try` block facilitates knitting the entire document even if the
# attributes and factors yaml files already exist since they will not be
# overwritten unless the overwrite flag is set, thus aborting the knit.

try({
  capeml::write_attributes(my_table, overwrite = FALSE)
  capeml::write_factors(my_table, overwrite = FALSE)
})

my_table_desc <- "description of the table"

# create_dataTable() accepts additionalInfo but is not required

my_additional_info <- "more metadata""

my_table_DT <- capeml::create_dataTable(
  dfname                  = my_table,
  description             = my_table_desc,
  dateRangeField          = "my_date_field",
  additional_information  = my_additional_info
)
```

**overview: create a EML otherEntity**

A EML object of type otherEntity is created from a single file. To
document a directory (e.g., the files that constitute a shapefile), zip
the directory first and pass the zip file to the
target_file_or_directory argument; a zip file that contains a shapefile
is documented with the format “Esri Shapefile (zipped)”.

With project naming, a renamed copy of the file is written to the
working directory. If that renamed copy already exists,
[`create_otherEntity()`](https://caplter.github.io/capeml/reference/create_otherEntity.md)
will stop unless the overwrite argument is set to TRUE.

As with all objects created with the capeml package, the resulting
object is named with convention: projectid_object-name.file extension by
default but this functionality can be turned off by setting
projectNaming to FALSE.

As with
[`create_dataTable()`](https://caplter.github.io/capeml/reference/create_dataTable.md),
[`create_otherEntity()`](https://caplter.github.io/capeml/reference/create_otherEntity.md)
can also take advantage of the
[`write_attributes()`](https://caplter.github.io/capeml/reference/write_attributes.md)
and
[`write_factors()`](https://caplter.github.io/capeml/reference/write_factors.md)
services of capeml. An example of where you might want to use these
features would be when documenting a spatial resource that cannot be
documented as type `spatialRaster` or `spatialVector` (e.g., because the
resource is projected in a coordinate reference system that is not part
of the EML schema). To use these services with a zipped directory,
create an object in R with the same name as the zip file (sans
extension), then pass that object to
[`write_attributes()`](https://caplter.github.io/capeml/reference/write_attributes.md)
and
[`write_factors()`](https://caplter.github.io/capeml/reference/write_factors.md) -
capeml will look for the resulting attribute and factor (if relevant)
yaml files and match them to the zip file name (see following for an
example).

*example: create a EML otherEntity with attribute metadata for a file
that cannot be read into R*

Some files cannot be read into R, or are too large to read, so
[`write_attributes()`](https://caplter.github.io/capeml/reference/write_attributes.md)
and
[`write_factors()`](https://caplter.github.io/capeml/reference/write_factors.md)
cannot construct templates from them. An example is a zip file of LiDAR
point clouds in LAZ format: each point record has fields such as X, Y,
Z, and Classification that should be documented as attributes, but the
archive cannot be read as a table. Instead,
[`write_other_attributes()`](https://caplter.github.io/capeml/reference/write_other_attributes.md)
and
[`write_other_factors()`](https://caplter.github.io/capeml/reference/write_other_factors.md)
construct blank templates from attribute names and classes that we
provide. The EML schema permits attribute metadata for any otherEntity
regardless of file format.

``` r
# point record fields of the LiDAR point clouds (LAZ) in lidar_tiles.zip
capeml::write_other_attributes(
  target_file    = "lidar_tiles.zip",
  attributes     = c("X", "Y", "Z", "Classification", "GpsTime"),
  column_classes = c("numeric", "numeric", "numeric", "factor", "numeric")
)

# codes of categorical attributes (use character(0) if not yet known)
capeml::write_other_factors(
  target_file = "lidar_tiles.zip",
  factors     = list(Classification = c("1", "2", "3", "4", "5", "6", "7", "17"))
)
```

This yields `lidar_tiles_attrs.yaml` and `lidar_tiles_factors.yaml` (in
`metadata_path`, if set in `config.yaml`) that we annotate:

- every attribute requires an `attributeDefinition`
- numeric attributes require a `unit` and a `numberType` (natural,
  whole, integer, or real); `minimum` and `maximum` are optional and
  must be entered manually
- Date attributes require a `formatString` (e.g., YYYY-MM-DD)
- every factor code requires a `definition`, and every attribute of
  class factor requires codes

Attributes must describe variables that exist within the file. Details
about the file itself (e.g., author, number of files in an archive,
version) are not attributes; provide those in the `description` or
`additional_information`. Missing value codes are not supported in these
templates.
[`create_otherEntity()`](https://caplter.github.io/capeml/reference/create_otherEntity.md)
reads the annotated templates (as part of `data_objects.yaml` or called
directly) and stops with a list of any required fields that are blank.
See
[`?write_other_attributes`](https://caplter.github.io/capeml/reference/write_other_attributes.md)
for details.

*example: create a EML otherEntity for a vector data object*

In this example, we will generate EML otherEntity metadata for a ESRI
shapefile titled UEI_Features_CAPLTER_2010_2017_JAB.shp (plus *.dbf,*
.prj, and other shapefile files) that is in a directory of the same
name, which we have zipped to UEI_Features_CAPLTER_2010_2017_JAB.zip.

``` r
# Read the data into R, here a shapefile using the sf package being careful to
# name the resulting object in the R environment with the same name of the
# directory housing the shapefiles (i.e., UEI_Features_CAPLTER_2010_2017_JAB).

UEI_Features_CAPLTER_2010_2017_JAB <- sf::st_read(
  dsn   = "/path/UEI_Features_CAPLTER_2010_2017_JAB/",
  layer = "UEI_Features_CAPLTER_2010_2017_JAB"
)

# add factors if and as appropriate

UEI_Features_CAPLTER_2010_2017_JAB <- UEI_Features_CAPLTER_2010_2017_JAB |>
  dplyr::mutate(UEI_type = as.factor(UEI_type))

# Generate yaml files of both the attributes and factors (if relevant) from the
# shapefile that we read into R; these will be written to the project directory
# with the name of the object that we created in the R environment in the first
# step - again, this must correspond to the name of the zip file (sans
# extension).

capeml::write_attributes(UEI_Features_CAPLTER_2010_2017_JAB, overwrite = TRUE)
capeml::write_factors(UEI_Features_CAPLTER_2010_2017_JAB, overwrite = TRUE)
```

As with a dataTable, we add the otherEntity details to the
`data_objects.yaml` file.

``` yaml
UEI_Features_CAPLTER_2010_2017_JAB:
  type: other
  target_file_or_directory: UEI_Features_CAPLTER_2010_2017_JAB.zip
  description: "compilation of pre-existing..."
  overwrite: FALSE
  projectNaming: FALSE
  additional_information: "This is a spatial data object..."
```

As with `create_dataTable`, we can call `create_otherEntity` outside of
`data_objects.yaml` for previewing and debugging:

``` r
uei_features_other <- capeml::create_otherEntity(
  target_file_or_directory = "data/UEI_Features_CAPLTER_2010_2017_JAB.zip",
  description              = "compilation of pre-existing..."
  additional_information   = "This is a spatial data object..."
)
```

*example create a EML otherEntity for a raster data object*

If the raster data are not categorical, we can simply pass raster value
details to the `entity_value_description` parameter and add the raster
file details to the `data_objects.yaml.`

``` yaml
well_water_use:
  type: other
  target_file_or_directory: "well_water_use.img"
  description: "Change of groundwater usage..."
  overwrite: FALSE
  projectNaming: FALSE
  additional_information: "This is a spatial data object..."
  entity_value_description: "acre-feet"
```

If the raster data are categorical, we can construct a template to
provide metadata about the factor levels using the
`write_raster_factors()` tool from the capemlGIS package.
`write_raster_factors()` works similarly to capeml’s
[`write_factors()`](https://caplter.github.io/capeml/reference/write_factors.md)
but accommodates the matrix structure and single data type of raster
data. In the example below, the well_water_use raster features changes
in water level - the changes are in units of acre-feet but the changes
are binned in ranges such that the values are categorical. We can use
the `capemlGIS::write_raster_factors` function to generate a metadata
template (well_water_use.yaml) in the working directory that we can use
do document the details of the categories, which will be read when the
otherEntity EML is generated.

``` r
well_water_use <- read raster data "well_water_use.img"

capemlGIS::write_raster_factors(
  raster_entity = well_water_use,
  value_name    = "acre-feet"
)
```

``` yaml
well_water_use:
  type: other
  target_file_or_directory: "well_water_use.img"
  description: "Change of groundwater usage..."
  overwrite: FALSE
  projectNaming: FALSE
  additional_information: "This is a spatial data object..."
  entity_value_description: ~
```

**annotations**

`capeml` supports adding semantic annotations to attributes. This is
facilitated by adding *propertyURI*, *propertyLabel*, *valueURI*, and
*valueLabel* details to the `_attrs.yaml` file for a data object.
*Example, add semantic annotation (and other) metadata to the datetime
field of a data object…*

``` yaml
datetime:
  attributeName: datetime
  attributeDefinition: 'date and time (UTC-7) of data capture'
  propertyURI: 'http://ecoinformatics.org/oboe/oboe.1.2/oboe-core.owl#containsMeasurementsOfType'
  propertyLabel: 'contains measurements of type'
  valueURI: 'http://purl.dataone.org/odo/ECSO_00002043'
  valueLabel: 'date and time of measurement'
  columnClasses: Date
  formatString: YYYY-MM-DD
```

**units**

`capeml` supports the following unit types: (1) units in the EML
standard library, (2) custom units, and (3) units documented by QUDT.
QUDT is the preferred form of units, and the example below for the
*Temp_deg_C* variable illustrates adding Celsius unit metadata.

``` yaml
Temp_deg_C:
  attributeName: Temp_deg_C
  attributeDefinition: 'temperature as measured by the sensor'
  propertyURI: ~
  propertyLabel: ~
  valueURI: ~
  valueLabel: ~
  unit: 'DEG_C'
  numberType: real
  minimum: 0.0
  maximum: 44.88
  columnClasses: numeric
```

Both custom and QUDT units are documented in a `custom_units.yaml` file
that is written when the EML dataset is generated. In the case of QUDT
units, they are listed only for schema compliance. For custom units,
however, there is a description field for each custom units in
`custom_units.yaml` where a description should be provided.

In the case of QUDT units, these are documented also in a
`annotations.yaml` file that is read when the EML eml is generated (this
file does not need to be edited).

#### citations

Below are sample work flows that use `capeml`’s `create_citation`
function to generate citations by passing a resource DOI to crossref.
Citations can be added to EML `literatureCited` and `usageCitation`
elements. The work flow capitalizes on EML version 2.2 that accepts the
BibTex format for references.

[`create_dataset()`](https://caplter.github.io/capeml/reference/create_dataset.md)
will look for citation entities at the time of dataset construction so
desired citation entities must exist in the R environment.
`literatureCited` entities must be in a list named `citations`, and
`usageCitation` entities must be a list named `usages`.

Note that, unlike a `literatureCited` citation, a `usageCitation` is
**not** wrapped in a citation tag.

**literature cited**

``` r
cook    <- capeml::create_citation("https://doi.org/10.1016/j.envpol.2018.04.013")
sartory <- capeml::create_citation("https://doi.org/10.1007/BF00031869")

citations <- list(
  citation = list(
    cook,
    sartory
  ) # close list of citations
) # close citation
```

**usage citations**

``` r
brown <- capeml::create_citation("https://doi.org/10.3389/fevo.2020.569730")

usages <- list(brown) # close usages

dataset$usageCitation <- usages
```

**citations that do not have a DOI**

Though a DOI makes documenting references easy, we can add citations
that do not have a DOI. There are many ways to address this but likely
easiest is to get or create a citation for the reference in bibtex
format. [bibutils](http://sourceforge.net/p/bibutils/home/Bibutils/) is
a helpful utility that can convert other citation formats, such as .ris,
to bibtex. With bibutils, we can convert ris to an intermediate xml
format and then to bibtex.

``` sh
wget -O ~/Desktop/tellman_dissertation.ris https://repository.asu.edu/items/53734.ris
cat tellman_dissertation.ris | ris2xml | xml2bib >> tellman_dissertation.bib
```

Once we have the citation in bibtex format, we can add it along with
other citations as in the example below where we added the citation for
the Tellman dissertation to a suite of citations generated with capeml’s
`create_citiation` function.

``` r
tellman_2021 <- capeml::create_citation("https://doi.org/10.1016/j.worlddev.2020.105374")
lerner_2018  <- capeml::create_citation("https://doi.org/10.1016/j.cities.2018.06.009")
eakin_2019   <- capeml::create_citation("https://doi.org/10.5751/ES-11030-240315")

tellman_dissertation <- "
@phdthesis{Tellman_2019,
author={Tellman, Elizabeth
and Turner II, Billie L.
and Eakin, Hallie
and Janssen, Marco
and de Alba, Felipe
and Jain, Meha},
title={Mapping and Modeling Illicit and Clandestine Drivers of Land Use Change: Urban Expansion in Mexico City and Deforestation in Central America},
publisher={Arizona State University},
keywords={Geography; Urban planning; Land use planning; Central America; Clientelism; Institutions; Mexico; Narcotrafficking; Urbanization},
note={Doctoral Dissertation Geography 2019},
url={http://hdl.handle.net/2286/R.I.53734}
}"


bib_citation <- function() {

  eml_citation        <- EML::eml$citation(id = "http://hdl.handle.net/2286/R.I.53734")
  eml_citation$bibtex <- tellman_dissertation

  return(eml_citation)

}

tellman_2019 <- bib_citation()

usages <- list(
  tellman_2021,
  goldblatt_2018,
  lerner_2018,
  eakin_2019,
  tellman_2019 
)
```
