library(capeml)

testthat::test_that(
  desc = "get_person_attributes fails clearly for ambiguous and missing matches",
  code = {

    people_lookup <- data.frame(
      last_name    = c("Khan", "Khan", "Buo"),
      first_name   = c("Waqar", "Waqar Hassan", "Isaac"),
      middle_name  = c("H", NA, NA),
      organization = c("Arizona State University", "Arizona State University", "Arizona State University"),
      email        = c("wkhan17@asu.edu", "wkhan17@asu.edu", "ibuo1@asu.edu"),
      orcid        = c("0000-0003-0785-2508", "0000-0003-0785-2508", "0000-0002-6211-4957")
    )

    csv_path <- tempfile(fileext = ".csv")
    utils::write.csv(
      x         = people_lookup,
      file      = csv_path,
      row.names = FALSE,
      quote     = TRUE
    )

    testthat::expect_error(
      object = capeml:::get_person_attributes(
        this_last_name   = "khan",
        this_first_name  = "waq",
        this_data_source = csv_path
      ),
      regexp = "ambiguous person match in data source: last_name='khan', first_name='waq'; matched 2 records",
      fixed  = FALSE
    )

    testthat::expect_error(
      object = capeml:::get_person_attributes(
        this_last_name   = "middel",
        this_first_name  = "ari",
        this_data_source = csv_path
      ),
      regexp = "person not found in data source: last_name='middel', first_name='ari'",
      fixed  = FALSE
    )

  }
)

testthat::test_that(
  desc = "create_role resolves data_source: absent/empty (inline), path, config",
  code = {

    directory <- data.frame(
      last_name    = "Bateman",
      first_name   = "Heather",
      middle_name  = "L",
      organization = "Directory University",
      email        = "directory@example.org",
      orcid        = "0000-0002-3573-3824"
    )

    tmp_dir  <- withr::local_tempdir()
    csv_path <- file.path(tmp_dir, "people_directory.csv")
    utils::write.csv(directory, csv_path, row.names = FALSE)

    inline <- list(
      last_name    = "Bateman",
      first_name   = "Heather",
      role_type    = "creator",
      organization = "Inline University",
      email        = "inline@example.org"
    )

    # absent, NULL, and empty data_source: inline details are used
    for (source in list(NULL, NA, "")) {
      person <- inline
      person["data_source"] <- list(source)
      role <- capeml:::create_role(person)
      testthat::expect_identical(role$organizationName, "Inline University")
      testthat::expect_identical(role$electronicMailAddress, "inline@example.org")
    }

    # explicit path: directory details replace inline details
    person <- c(inline, data_source = csv_path)
    role   <- capeml:::create_role(person)
    testthat::expect_identical(role$organizationName, "Directory University")
    testthat::expect_identical(role$electronicMailAddress, "directory@example.org")

    # data_source: config resolves people_source from config.yaml
    withr::local_dir(tmp_dir)
    yaml::write_yaml(
      list(scope = "knb-lter-cap", identifier = 999L, people_source = csv_path),
      "config.yaml"
    )
    person <- c(inline, data_source = "config")
    role   <- capeml:::create_role(person)
    testthat::expect_identical(role$organizationName, "Directory University")
    testthat::expect_identical(role$userId$userId, "0000-0002-3573-3824")

    # data_source: config without people_source in config.yaml is an error
    yaml::write_yaml(
      list(scope = "knb-lter-cap", identifier = 999L),
      "config.yaml"
    )
    testthat::expect_error(
      capeml:::create_role(person),
      regexp = "does not set people_source"
    )

  }
)
