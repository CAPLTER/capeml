# Package index

## Project setup and configuration

- [`write_directory()`](write_directory.md) : construct campel
  supporting files in a data package directory
- [`write_config()`](write_config.md) : write a project config.yaml file
- [`write_template()`](write_template.md) : Construct a template capeml
  workflow
- [`read_package_configuration()`](read_package_configuration.md) : Read
  information from project configuration file ("config.yaml")
- [`get_locations()`](get_locations.md) : Resolve data and metadata
  locations for a project
- [`find_template()`](find_template.md) : Locate an attribute or factor
  metadata template
- [`find_data_file()`](find_data_file.md) : Locate a data file or
  directory
- [`configure_caplter_project()`](configure_caplter_project.md) :
  Configure CAP LTER project details for a EML project entity
- [`configure_ltreb_project()`](configure_ltreb_project.md) : Configure
  LTREB project details for a EML project entity
- [`configure_som_project()`](configure_som_project.md) : Configure SOM
  project details for a EML project entity
- [`configure_urex_project()`](configure_urex_project.md) : Configure
  UREx project details for a EML project entity

## Attributes, factors, and units

- [`write_attributes()`](write_attributes.md) : Create a template yaml
  file for supplying attribute metadata for a tabular data object
- [`write_factors()`](write_factors.md) : Generate a template yaml file
  to detail metadata for attributes that are factors
- [`update_attributes()`](update_attributes.md) : Update minimum and
  maximum values of numeric variables in existing attribute metadata
- [`write_other_attributes()`](write_other_attributes.md) : Create a
  template yaml file for supplying attribute metadata for a data object
  that cannot be read into R
- [`write_other_factors()`](write_other_factors.md) : Create a template
  yaml file for supplying factor metadata for a data object that cannot
  be read into R
- [`read_attributes()`](read_attributes.md) : Read entity attribute
  information from attributes and factors metadata files, and document
  missing value codes
- [`read_attributes_file()`](read_attributes_file.md) : Load attribute
  information from a entity attribute yaml or csv file
- [`read_raster_attributes()`](read_raster_attributes.md) : Read raster
  attribute information from attributes metadata file
- [`write_missing_values()`](write_missing_values.md) : Construct table
  of missing values codes and their meaning
- [`write_units()`](write_units.md) : Create template yaml file(s) for
  supplying attribute unit metadata
- [`get_custom_units()`](get_custom_units.md) : translate custom and
  QUDT unit metadata to eml
- [`get_unit_type()`](get_unit_type.md) : get the reference to a unit
- [`get_annotations()`](get_annotations.md) : translate annotations
  metadata to eml
- [`qudt_table`](qudt_table.md) : qudt_table: reference table of QUDT
  units
- [`qudt_table_en_uk`](qudt_table_en_uk.md) : qudt_table: reference
  table of QUDT units in english (UK)
- [`qudt_table_en_us`](qudt_table_en_us.md) : qudt_table: reference
  table of QUDT units in english (US)

## Data entities

- [`create_dataTable()`](create_dataTable.md) : Construct a csv tabular
  data file and create metadata of type dataTable
- [`create_otherEntity()`](create_otherEntity.md) : create EML entity of
  type otherEntity
- [`create_entities_from_yaml()`](create_entities_from_yaml.md) : create
  EML and data entities from a data resources yaml file
- [`harvest_dataTable()`](harvest_dataTable.md) : Create metadata of
  type EML dataTable from existing dataTable metadata in an xml file
- [`create_distribution()`](create_distribution.md) :
  create_distribution

## People

- [`write_people_template()`](write_people_template.md) : write a
  template yaml file for adding personnel (people) metadata
- [`write_template_people()`](write_template_people.md) : write
  people.yaml from an investigator metadata template
- [`get_people()`](get_people.md) : translate personnel metadata to eml

## Keywords

- [`write_keywords()`](write_keywords.md) : write a keywords template
  file
- [`write_template_keywords()`](write_template_keywords.md) : write
  keywords.yaml from an investigator metadata template
- [`convert_keywords()`](convert_keywords.md) : convert a keywords.csv
  file to keywords.yaml
- [`create_keywordSet()`](create_keywordSet.md) : create_keywordSet

## Coverage and citations

- [`create_geographic_coverage()`](create_geographic_coverage.md) :
  Generate geographic coverage element(s) for one or more locations from
  a simple features object
- [`create_taxonomicCoverage()`](create_taxonomicCoverage.md) : Create
  taxonomicCoverage EML node from taxonomic data
- [`create_taxa_list()`](create_taxa_list.md) : Create a list of
  taxonomic classifications
- [`create_citation()`](create_citation.md) : create EML entity of type
  bibtex citation

## Build the dataset and EML

- [`create_dataset()`](create_dataset.md) : create a EML entity of type
  dataset
- [`create_eml()`](create_eml.md) : create a EML entity of type EML
- [`write_cap_eml()`](write_cap_eml.md) : write eml to file
- [`read_markdown()`](read_markdown.md) : Read a markdown file with
  proper formatting for inclusion in a EML document

## EDI repository

- [`edi_login()`](edi_login.md) : Configure EDI API key authentication
- [`get_next_version()`](get_next_version.md) : get the next version of
  a data package
- [`get_package_evaluation()`](get_package_evaluation.md) : evaluate
  data package with EDI API
- [`create_package()`](create_package.md) : create or update data
  package with EDI API

## CAP LTER boilerplate

- [`cap_ror`](cap_ror.md) : CAP LTER ROR
- [`capAddress`](capAddress.md) : default CAP LTER address
- [`capContact`](capContact.md) : default CAP LTER contact as
  EML::contact
- [`capPublisher`](capPublisher.md) : default CAP LTER publisher as
  EML::publisher
- [`capRights`](capRights.md) : capRights: default intellectual rights
  statement passed to EML-generating workflow
- [`giosAddress`](giosAddress.md) : configure_caplter
- [`giosContact`](giosContact.md) : default GIOS contact as EML::contact
- [`giosLanguage`](giosLanguage.md) : giosLanguage: default language
  (english) passed to EML-generating workflow
- [`giosPublisher`](giosPublisher.md) : default GIOS publisher as
  EML::publisher
- [`lterAccess`](lterAccess.md) : default CAP LTER / GIOS access as
  EML::access
