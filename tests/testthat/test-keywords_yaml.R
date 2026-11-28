library(capeml)

keywords_csv_fixture <- function(file) {
  utils::write.csv(
    data.frame(
      thesaurus = c(
        "LTER controlled vocabulary", "LTER controlled vocabulary",
        "LTER core areas", "Creator Defined Keyword Set",
        "CAPLTER Keyword Set List", "CAPLTER Keyword Set List",
        "CAPLTER Keyword Set List", "CAPLTER Keyword Set List",
        "CAPLTER Keyword Set List", "CAPLTER Keyword Set List",
        "CAPLTER Keyword Set List"
      ),
      keyword = c(
        "urban", "wetlands", "Population Studies", NA,
        "cap lter", "cap", "caplter",
        "central arizona phoenix long term ecological research",
        "arizona", "az", "arid land"
      ),
      type = c(
        "theme", "theme", "theme", NA,
        "theme", "theme", "theme", "theme", "place", "place", "theme"
      )
    ),
    file,
    row.names = FALSE,
    na = ""
  )
}

testthat::test_that(
  desc = "find_keywords_file handles yaml only, csv only, both, and neither",
  code = {

    tmp_dir <- withr::local_tempdir()

    testthat::expect_error(capeml:::find_keywords_file(tmp_dir), "no keywords file")

    keywords_csv_fixture(file.path(tmp_dir, "keywords.csv"))
    testthat::expect_identical(
      capeml:::find_keywords_file(tmp_dir),
      file.path(tmp_dir, "keywords.csv")
    )

    file.copy(file.path(tmp_dir, "keywords.csv"), file.path(tmp_dir, "k.csv"))
    capeml::convert_keywords(file.path(tmp_dir, "keywords.csv"))
    testthat::expect_identical(
      capeml:::find_keywords_file(tmp_dir),
      file.path(tmp_dir, "keywords.yaml")
    )

    file.copy(file.path(tmp_dir, "k.csv"), file.path(tmp_dir, "keywords.csv"))
    testthat::expect_error(capeml:::find_keywords_file(tmp_dir), "both keywords.yaml and keywords.csv")

  }
)

testthat::test_that(
  desc = "csv and converted yaml produce identical keywordSets; empty keywords dropped",
  code = {

    tmp_dir  <- withr::local_tempdir()
    csv_file <- file.path(tmp_dir, "keywords.csv")
    keywords_csv_fixture(csv_file)

    from_csv  <- capeml::create_keywordSet(csv_file)
    yaml_file <- capeml::convert_keywords(csv_file)
    from_yaml <- capeml::create_keywordSet(yaml_file)

    testthat::expect_identical(from_csv, from_yaml)
    testthat::expect_true(file.exists(paste0(csv_file, ".bak")))
    testthat::expect_false(file.exists(csv_file))

    thesauri <- purrr::map_chr(from_yaml, "keywordThesaurus")
    testthat::expect_identical(
      thesauri,
      c("LTER controlled vocabulary", "LTER core areas", "CAPLTER Keyword Set List")
    )

    testthat::expect_error(capeml::convert_keywords(paste0(csv_file, ".bak")), "already exists")

  }
)

testthat::test_that(
  desc = "write_keywords writes yaml with the boilerplate and refuses to clobber",
  code = {

    tmp_dir <- withr::local_tempdir()

    yaml_file <- capeml::write_keywords(path = tmp_dir)
    testthat::expect_true(file.exists(yaml_file))
    testthat::expect_false(file.exists(file.path(tmp_dir, "keywords.csv")))

    keyword_table <- capeml:::read_keywords(yaml_file)
    testthat::expect_true(capeml:::check_keyword_boilerplate(keyword_table))

    testthat::expect_error(capeml::write_keywords(path = tmp_dir), "already exists")

    file.remove(yaml_file)
    keywords_csv_fixture(file.path(tmp_dir, "keywords.csv"))
    testthat::expect_error(capeml::write_keywords(path = tmp_dir), "convert_keywords")

  }
)

testthat::test_that(
  desc = "check_keyword_boilerplate warns on missing CAPLTER keywords",
  code = {

    partial <- tibble::tibble(
      thesaurus = "CAPLTER Keyword Set List",
      keyword   = c("cap lter", "cap"),
      type      = "theme"
    )

    testthat::expect_warning(
      capeml:::check_keyword_boilerplate(partial),
      "caplter, central arizona phoenix long term ecological research, arizona, az, arid land"
    )

  }
)

testthat::test_that(
  desc = "write_template_keywords maps the template keywords sheet to yaml",
  code = {

    testthat::skip_if_not_installed("readxl")
    testthat::skip_if_not_installed("openxlsx")

    tmp_dir  <- withr::local_tempdir()
    xlsx     <- file.path(tmp_dir, "metadata_template_fixture.xlsx")

    # structure of the CAP LTER investigator template keywords sheet: guidance
    # columns (input, term, definition) and an unnamed column beside the data
    sheet <- data.frame(
      keyword      = c("urban", "reptiles", "Phoenix", NA, "turtles"),
      thesaurus    = c("LTER controlled vocabulary", "LTER controlled vocabulary",
                       "Geographic Names Information System", NA, NA),
      keyword_type = c("theme", "taxonomic", "place", NA, NA),
      blank        = NA,
      input        = c("guidance", NA, NA, NA, NA),
      term         = c("guidance", NA, NA, NA, NA),
      definition   = c("guidance", NA, NA, NA, NA)
    )
    names(sheet)[4] <- ""
    openxlsx::write.xlsx(list(keywords = sheet), xlsx)

    yaml_file <- capeml::write_template_keywords(xlsx, path = tmp_dir)
    keyword_table <- capeml:::read_keywords(yaml_file)

    testthat::expect_identical(
      keyword_table$keyword[1:4],
      c("urban", "reptiles", "Phoenix", "turtles")
    )
    testthat::expect_identical(keyword_table$type[1:4], c("theme", "taxonomic", "place", NA))
    testthat::expect_identical(keyword_table$thesaurus[4], "Creator Defined Keyword Set")
    testthat::expect_false(any(keyword_table$keyword == "guidance"))
    testthat::expect_true(capeml:::check_keyword_boilerplate(keyword_table))

    testthat::expect_error(
      capeml::write_template_keywords(xlsx, path = tmp_dir),
      "already exists"
    )

  }
)
