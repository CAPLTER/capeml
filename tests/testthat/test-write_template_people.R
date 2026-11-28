library(capeml)

testthat::test_that(
  desc = "write_template_people: one entry per role; directory people get names only",
  code = {

    testthat::skip_if_not_installed("readxl")
    testthat::skip_if_not_installed("openxlsx")

    tmp_dir <- withr::local_tempdir()

    directory <- data.frame(
      last_name = c("Doe", "Roe"), first_name = c("Jane", "Rick"),
      middle_name = NA, organization = "Org", email = "x@example.org", orcid = NA
    )
    utils::write.csv(directory, file.path(tmp_dir, "directory.csv"), row.names = FALSE)

    yaml::write_yaml(
      list(scope = "knb-lter-cap", identifier = 999L,
           people_source = file.path(tmp_dir, "directory.csv")),
      file.path(tmp_dir, "config.yaml")
    )

    sheet <- data.frame(
      role           = c("creator, metadata_provider", "associated_party", "Creator"),
      first_name     = c("Jane", "Rick", "Pat"),
      middle_initial = c("Q", NA, "Z"),
      last_name      = c("Doe", "Roe", "Newperson"),
      ORCiD          = c("0000-0000-0000-0001", NA, "0000-0000-0000-0002"),
      organization   = c("Template Org", "Template Org", "Template Org"),
      email          = NA
    )
    xlsx <- file.path(tmp_dir, "template.xlsx")
    openxlsx::write.xlsx(list(personnel = sheet), xlsx)

    testthat::expect_message(
      capeml::write_template_people(xlsx, path = tmp_dir),
      "Pat Newperson"
    )

    people <- yaml::read_yaml(file.path(tmp_dir, "people.yaml"))

    roles <- vapply(people, `[[`, character(1), "role_type")
    testthat::expect_identical(roles, c("creator", "metadataProvider", "associatedParty", "creator"))

    # directory people: names, role, data_source only (plus project_role)
    testthat::expect_identical(
      names(people[[1]]),
      c("last_name", "first_name", "role_type", "data_source")
    )
    testthat::expect_identical(people[[2]]$data_source, "config")
    testthat::expect_identical(people[[3]]$project_role, "project role")

    # not in directory: template details inline, no data_source
    testthat::expect_null(people[[4]]$data_source)
    testthat::expect_identical(people[[4]]$orcid, "0000-0000-0000-0002")
    testthat::expect_identical(people[[4]]$middle_name, "Z")

    testthat::expect_error(
      capeml::write_template_people(xlsx, path = tmp_dir),
      "already exists"
    )

  }
)
