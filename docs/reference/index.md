# Package index

## Project setup and configuration

- [`write_directory()`](https://caplter.github.io/capeml/reference/write_directory.md)
  : construct campel supporting files in a data package directory
- [`write_config()`](https://caplter.github.io/capeml/reference/write_config.md)
  : write a project config.yaml file
- [`write_template()`](https://caplter.github.io/capeml/reference/write_template.md)
  : Construct a template capeml workflow
- [`read_package_configuration()`](https://caplter.github.io/capeml/reference/read_package_configuration.md)
  : Read information from project configuration file ("config.yaml")
- [`get_locations()`](https://caplter.github.io/capeml/reference/get_locations.md)
  : Resolve data and metadata locations for a project
- [`find_template()`](https://caplter.github.io/capeml/reference/find_template.md)
  : Locate an attribute or factor metadata template
- [`find_data_file()`](https://caplter.github.io/capeml/reference/find_data_file.md)
  : Locate a data file or directory
- [`configure_caplter_project()`](https://caplter.github.io/capeml/reference/configure_caplter_project.md)
  : Configure CAP LTER project details for a EML project entity
- [`configure_ltreb_project()`](https://caplter.github.io/capeml/reference/configure_ltreb_project.md)
  : Configure LTREB project details for a EML project entity
- [`configure_som_project()`](https://caplter.github.io/capeml/reference/configure_som_project.md)
  : Configure SOM project details for a EML project entity
- [`configure_urex_project()`](https://caplter.github.io/capeml/reference/configure_urex_project.md)
  : Configure UREx project details for a EML project entity

## Attributes, factors, and units

- [`write_attributes()`](https://caplter.github.io/capeml/reference/write_attributes.md)
  : Create a template yaml file for supplying attribute metadata for a
  tabular data object
- [`write_factors()`](https://caplter.github.io/capeml/reference/write_factors.md)
  : Generate a template yaml file to detail metadata for attributes that
  are factors
- [`update_attributes()`](https://caplter.github.io/capeml/reference/update_attributes.md)
  : Update minimum and maximum values of numeric variables in existing
  attribute metadata
- [`write_other_attributes()`](https://caplter.github.io/capeml/reference/write_other_attributes.md)
  : Create a template yaml file for supplying attribute metadata for a
  data object that cannot be read into R
- [`write_other_factors()`](https://caplter.github.io/capeml/reference/write_other_factors.md)
  : Create a template yaml file for supplying factor metadata for a data
  object that cannot be read into R
- [`read_attributes()`](https://caplter.github.io/capeml/reference/read_attributes.md)
  : Read entity attribute information from attributes and factors
  metadata files, and document missing value codes
- [`read_attributes_file()`](https://caplter.github.io/capeml/reference/read_attributes_file.md)
  : Load attribute information from a entity attribute yaml or csv file
- [`read_raster_attributes()`](https://caplter.github.io/capeml/reference/read_raster_attributes.md)
  : Read raster attribute information from attributes metadata file
- [`write_missing_values()`](https://caplter.github.io/capeml/reference/write_missing_values.md)
  : Construct table of missing values codes and their meaning
- [`write_units()`](https://caplter.github.io/capeml/reference/write_units.md)
  : Create template yaml file(s) for supplying attribute unit metadata
- [`get_custom_units()`](https://caplter.github.io/capeml/reference/get_custom_units.md)
  : translate custom and QUDT unit metadata to eml
- [`get_unit_type()`](https://caplter.github.io/capeml/reference/get_unit_type.md)
  : get the reference to a unit
- [`get_annotations()`](https://caplter.github.io/capeml/reference/get_annotations.md)
  : translate annotations metadata to eml
- [`qudt_table`](https://caplter.github.io/capeml/reference/qudt_table.md)
  : qudt_table: reference table of QUDT units
- [`qudt_table_en_uk`](https://caplter.github.io/capeml/reference/qudt_table_en_uk.md)
  : qudt_table: reference table of QUDT units in english (UK)
- [`qudt_table_en_us`](https://caplter.github.io/capeml/reference/qudt_table_en_us.md)
  : qudt_table: reference table of QUDT units in english (US)

## Data entities

- [`create_dataTable()`](https://caplter.github.io/capeml/reference/create_dataTable.md)
  : Construct a csv tabular data file and create metadata of type
  dataTable
- [`create_otherEntity()`](https://caplter.github.io/capeml/reference/create_otherEntity.md)
  : create EML entity of type otherEntity
- [`create_entities_from_yaml()`](https://caplter.github.io/capeml/reference/create_entities_from_yaml.md)
  : create EML and data entities from a data resources yaml file
- [`harvest_dataTable()`](https://caplter.github.io/capeml/reference/harvest_dataTable.md)
  : Create metadata of type EML dataTable from existing dataTable
  metadata in an xml file
- [`create_distribution()`](https://caplter.github.io/capeml/reference/create_distribution.md)
  : create_distribution

## People

- [`write_people_template()`](https://caplter.github.io/capeml/reference/write_people_template.md)
  : write a template yaml file for adding personnel (people) metadata
- [`write_template_people()`](https://caplter.github.io/capeml/reference/write_template_people.md)
  : write people.yaml from an investigator metadata template
- [`get_people()`](https://caplter.github.io/capeml/reference/get_people.md)
  : translate personnel metadata to eml

## Keywords

- [`write_keywords()`](https://caplter.github.io/capeml/reference/write_keywords.md)
  : write a keywords template file
- [`write_template_keywords()`](https://caplter.github.io/capeml/reference/write_template_keywords.md)
  : write keywords.yaml from an investigator metadata template
- [`convert_keywords()`](https://caplter.github.io/capeml/reference/convert_keywords.md)
  : convert a keywords.csv file to keywords.yaml
- [`create_keywordSet()`](https://caplter.github.io/capeml/reference/create_keywordSet.md)
  : create_keywordSet
- [`lter_cv`](https://caplter.github.io/capeml/reference/lter_cv.md) :
  lter_cv: the LTER Controlled Vocabulary (snapshot)
- [`match_lter_cv()`](https://caplter.github.io/capeml/reference/match_lter_cv.md)
  : match terms to the LTER Controlled Vocabulary

## Coverage and citations

- [`create_geographic_coverage()`](https://caplter.github.io/capeml/reference/create_geographic_coverage.md)
  : Generate geographic coverage element(s) for one or more locations
  from a simple features object
- [`create_taxonomicCoverage()`](https://caplter.github.io/capeml/reference/create_taxonomicCoverage.md)
  : Create taxonomicCoverage EML node from taxonomic data
- [`create_taxa_list()`](https://caplter.github.io/capeml/reference/create_taxa_list.md)
  : Create a list of taxonomic classifications
- [`create_citation()`](https://caplter.github.io/capeml/reference/create_citation.md)
  : create EML entity of type bibtex citation

## Build the dataset and EML

- [`create_dataset()`](https://caplter.github.io/capeml/reference/create_dataset.md)
  : create a EML entity of type dataset
- [`create_eml()`](https://caplter.github.io/capeml/reference/create_eml.md)
  : create a EML entity of type EML
- [`write_cap_eml()`](https://caplter.github.io/capeml/reference/write_cap_eml.md)
  : write eml to file
- [`read_markdown()`](https://caplter.github.io/capeml/reference/read_markdown.md)
  : Read a markdown file with proper formatting for inclusion in a EML
  document

## EDI repository

- [`edi_login()`](https://caplter.github.io/capeml/reference/edi_login.md)
  : Configure EDI API key authentication
- [`get_next_version()`](https://caplter.github.io/capeml/reference/get_next_version.md)
  : get the next version of a data package
- [`get_package_evaluation()`](https://caplter.github.io/capeml/reference/get_package_evaluation.md)
  : evaluate data package with EDI API
- [`create_package()`](https://caplter.github.io/capeml/reference/create_package.md)
  : create or update data package with EDI API

## CAP LTER boilerplate

- [`cap_ror`](https://caplter.github.io/capeml/reference/cap_ror.md) :
  CAP LTER ROR
- [`capAddress`](https://caplter.github.io/capeml/reference/capAddress.md)
  : default CAP LTER address
- [`capContact`](https://caplter.github.io/capeml/reference/capContact.md)
  : default CAP LTER contact as EML::contact
- [`capPublisher`](https://caplter.github.io/capeml/reference/capPublisher.md)
  : default CAP LTER publisher as EML::publisher
- [`capRights`](https://caplter.github.io/capeml/reference/capRights.md)
  : capRights: default intellectual rights statement passed to
  EML-generating workflow
- [`giosAddress`](https://caplter.github.io/capeml/reference/giosAddress.md)
  : configure_caplter
- [`giosContact`](https://caplter.github.io/capeml/reference/giosContact.md)
  : default GIOS contact as EML::contact
- [`giosLanguage`](https://caplter.github.io/capeml/reference/giosLanguage.md)
  : giosLanguage: default language (english) passed to EML-generating
  workflow
- [`giosPublisher`](https://caplter.github.io/capeml/reference/giosPublisher.md)
  : default GIOS publisher as EML::publisher
- [`lterAccess`](https://caplter.github.io/capeml/reference/lterAccess.md)
  : default CAP LTER / GIOS access as EML::access
